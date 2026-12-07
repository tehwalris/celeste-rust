//! A KERNEL'S RECIPE: what tracing, lowering and building one (shape,
//! region) of a start room's set makes (`Traced`), as plain data. The kernel
//! cache keeps recipes and code; whoever runs a kernel (the search crate)
//! makes the rest, alike for a fresh build and a cached one.
//!
//! This crate and those it depends on are all a recipe is a function of
//! (with `lua/`, `cart/` and the walk's start, `trace::start`): the kernel
//! cache's key (`celeste-rust`'s build.rs, `compiled::cache`).

use std::collections::HashMap;

use anyhow::{Context, Result};
use celeste_core::arith::{Arithmetic, Fixed, Float};
use celeste_core::room::Room;
use celeste_engine::runtime2::{Col, ColRepr, Rt2, Template, AV};

use crate::settings::Run;
use crate::trace::lower::{LoweredFrame, Walked};
use crate::trace::start::Start;
use crate::trace::walk::Region;
use crate::transpile::asm::{Compiled, PartSize, Root, SYM};
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{NodeId, Ty};
use crate::transpile::kernel::OutField;

/// An arithmetic whose kernels this crate builds: the generic build
/// compiled here, once for each (a storage edit does not compile it again).
pub trait Traced: GraphArith {
    /// `run`'s start (`trace::start`): all that its kernels are a function of.
    fn start(run: &Run) -> Result<Start<Self>>;
    /// The walk from `start`, every frame traced and bound (`trace::walk`),
    /// on `threads` workers.
    fn walk(start: &Start<Self>, threads: usize) -> Result<Walked<Self>>;
    /// A walk's frames lowered (`trace::lower`).
    fn lower(walked: Walked<Self>, threads: usize) -> Result<Vec<LoweredFrame<Self>>>;
    /// The kernels of `frames` (with their places in the set) as ONE FUNCTION
    /// (`transpile::share`): their recipes, the code's fields still to come
    /// (`Compiled::built`), and its IR, cut into parts by `cut`.
    fn emit(frames: &[(usize, &LoweredFrame<Self>)], cut: PartSize) -> Result<(Vec<Recipe<Self>>, String)>;
}

macro_rules! traced {
    ($($N:ty),*) => {$(
        impl Traced for $N {
            fn start(run: &Run) -> Result<Start<Self>> {
                Start::of(run)
            }
            fn walk(start: &Start<Self>, threads: usize) -> Result<Walked<Self>> {
                Walked::of(crate::trace::walk::room_constant_lattice(start, threads)?)
            }
            fn lower(walked: Walked<Self>, threads: usize) -> Result<Vec<LoweredFrame<Self>>> {
                crate::trace::lower::lower(walked, threads)
            }
            fn emit(frames: &[(usize, &LoweredFrame<Self>)], cut: PartSize) -> Result<(Vec<Recipe<Self>>, String)> {
                emit_function(frames, cut)
            }
        }
    )*};
}
traced!(Fixed, Float);

/// The column a field of type `ty` makes (`ColRepr::{Num, Ival, Bool}`).
fn typed<N: Arithmetic>(ty: Ty) -> ColRepr<N> {
    match ty {
        Ty::Num => ColRepr::Num,
        Ty::Ival => ColRepr::Ival,
        Ty::Bool | Ty::UBool => ColRepr::Bool,
    }
}

/// A KERNEL AS ITS BUILD LEFT IT: what tracing, lowering and assembling
/// one (shape, region) made, as plain data; `AsmKernel::of` makes the
/// rest, alike for a fresh build and a cached one (`compiled::cache`).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Recipe<N: Arithmetic> {
    pub shape: u64,
    pub region: Option<Region>,
    pub compiled: Compiled,
    pub forks: u8,
    pub fused_nodes: usize,
    /// Per root slot: does it read the canonical output unknown
    /// (`AsmField::may_unknown`)?
    pub may_unknown: Vec<bool>,
    pub bodies: Vec<BodySlots>,
    /// Per outcome, its rows' template (`AccTemplate::own`).
    pub outcomes: Vec<Outcome<N>>,
}

/// A fused body's roots as output slots (`Compiled::root_offsets`'
/// indices).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct BodySlots {
    pub outcome: usize,
    pub splits: Vec<u8>,
    /// Per stored field, its cell and slot.
    pub fields: Vec<(u32, u32)>,
    pub error: u32,
    pub live: u32,
    /// The transfer roots' slots (`ArcRoots::nodes`' order), and `fin`.
    pub arc: ([u32; 2 * crate::transpile::kernel::AxisRoots::N], bool),
}

/// An outcome's rows' template as a recipe keeps it (`Template` but its
/// shape as cells and globals, interned when loaded, and its room the
/// kernel's): per cell a column, a field's typed, or uniform where every row
/// holds one value (`OutField::uniform`, the buttons' unknown), a non-value
/// cell's the traced outcome's.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Outcome<N: Arithmetic> {
    cells: Vec<celeste_engine::shape::Cell>,
    globals: Vec<u32>,
    cols: Vec<ColRepr<N>>,
}

impl<N: Arithmetic> Outcome<N> {
    /// A traced outcome's, but for its fields. (Canonical: `block::skeleton`
    /// ends in `Rt2::canonicalize_ids`. A pointer is the shape's, every other
    /// value the fields'.)
    pub fn of(out: &Rt2<N>) -> Outcome<N> {
        let cols = out.cols.iter().map(|c| ColRepr::Uniform(if let Col::U(AV::Ptr(t)) = c { AV::Ptr(*t) } else { AV::Nil })).collect();
        Outcome { cells: out.cells().to_vec(), globals: out.shape.globals().to_vec(), cols }
    }

    /// With the outcome's `fields`, and the cells it leaves an unknown boolean in.
    pub fn with(&self, fields: &[OutField<N>], unknown: &[u32]) -> Outcome<N> where N: GraphArith {
        let mut o = self.clone();
        for f in fields {
            o.cols[f.cell as usize] = match f.uniform {
                Some(av) => ColRepr::Uniform(av),
                None => typed(f.ty),
            };
        }
        for &cell in unknown {
            o.cols[cell as usize] = ColRepr::Uniform(AV::UBool);
        }
        o
    }

    /// The template, in `room`.
    pub fn template(&self, room: &'static Room) -> Template<N> {
        let shape = celeste_engine::shape::Shape::intern(self.cells.clone(), self.globals.clone());
        Template { shape, strings: celeste_engine::runtime2::static_strings(), room, cols: self.cols.clone().into_boxed_slice() }
    }
}

/// A lowered frame's OUTPUT SLOTS: one per DISTINCT root node of its
/// bodies, numbered by first appearance in their roots in the kernel's
/// order (`Roots::flat`); and each root's slot. A node no row holds (a
/// `live` or `error` alone) is read where it MAY hold (`asm_kernel`).
pub fn root_slots(bodies: &[crate::transpile::kernel::Body]) -> (Vec<Root>, HashMap<NodeId, u32>) {
    let in_rows: std::collections::HashSet<NodeId> = bodies.iter().flat_map(|b| b.roots.row()).collect();
    let mut flat_roots = Vec::new();
    let mut slot_of = HashMap::new();
    for n in bodies.iter().flat_map(|b| b.roots.flat()) {
        slot_of.entry(n).or_insert_with(|| {
            flat_roots.push(Root { node: n, may: !in_rows.contains(&n) });
            flat_roots.len() as u32 - 1
        });
    }
    (flat_roots, slot_of)
}

/// The name of the kernel of shape `shape` built from the set's `si`-th
/// lowered frame (a shape's region kernels are several frames).
pub fn kernel_name(shape: u64, si: usize) -> String {
    format!("kernel_k{shape:016x}_{si}")
}

/// THE KERNELS OF `frames` AS ONE FUNCTION: their recipes and its IR. It
/// stores every root any of them has; each recipe's slots are its own roots',
/// where the function puts them.
fn emit_function<N: GraphArith>(frames: &[(usize, &LoweredFrame<N>)], cut: PartSize) -> Result<(Vec<Recipe<N>>, String)> {
    let (graph, maps) = crate::transpile::share::one_graph(&frames.iter().map(|f| f.1).collect::<Vec<_>>())?;
    let slots: Vec<_> = frames.iter().map(|(_, f)| root_slots(&f.bodies)).collect();
    let mut roots: Vec<Root> = Vec::new();
    let mut at: HashMap<NodeId, usize> = HashMap::new();
    for ((own, _), map) in slots.iter().zip(&maps) {
        for r in own {
            let node = map[r.node as usize];
            let i = *at.entry(node).or_insert(roots.len());
            match roots.get_mut(i) {
                Some(root) => root.may &= r.may,
                None => roots.push(Root { node, may: r.may }),
            }
        }
    }
    let (compiled, ll) = crate::transpile::asm::compile_cut(&graph, &roots, SYM, cut).with_context(|| {
        let whose: Vec<String> = frames.iter().map(|(si, f)| format!("{si} (hash {:#x}, region {:?}: {} fused nodes, {} bodies)", f.node.0, f.node.1, f.fused.len(), f.bodies.len())).collect();
        format!("assembling shape {}", whose.join(" and shape "))
    })?;
    // Which nodes read the canonical output unknown (`may_unknown`).
    let mut reads_unknown_output = vec![false; graph.len()];
    for n in 0..graph.len() {
        let node = graph.get(n as NodeId);
        reads_unknown_output[n] = node.op == crate::transpile::graph::Op::UnknownBool(crate::transpile::graph::Unknown::Output) || node.args.iter().any(|a| reads_unknown_output[*a as usize]);
    }
    let mut recipes = Vec::with_capacity(frames.len());
    for ((&(si, f), (own, slot_of)), map) in frames.iter().zip(&slots).zip(&maps) {
        let (shape, region) = f.node;
        let slot = |n: NodeId| slot_of[&n];
        let mut bodies = Vec::with_capacity(f.bodies.len());
        for b in &f.bodies {
            let cells = &f.outcomes[b.outcome].0;
            anyhow::ensure!(cells.len() == b.roots.fields.len(), "shape {si} outcome {}: {} outputs vs {} field roots", b.outcome, cells.len(), b.roots.fields.len());
            // Every body computes its transfer (the rotation graph needs it).
            let a = b.roots.arc.ok_or_else(|| anyhow::anyhow!("shape {si} outcome {}: no transfer roots", b.outcome))?;
            bodies.push(BodySlots {
                outcome: b.outcome,
                splits: b.splits.clone(),
                fields: cells.iter().zip(&b.roots.fields).map(|(&cell, &n)| (cell, slot(n))).collect(),
                error: slot(b.roots.error),
                live: slot(b.roots.live),
                arc: (a.nodes().map(slot), a.fin),
            });
        }
        let nodes: Vec<NodeId> = own.iter().map(|r| map[r.node as usize]).collect();
        recipes.push(Recipe {
            shape,
            region,
            compiled: Compiled { name: kernel_name(shape, si), ..compiled.with_roots(nodes.iter().map(|n| at[n])) },
            forks: f.forks,
            fused_nodes: f.fused.len(),
            may_unknown: nodes.iter().map(|n| reads_unknown_output[*n as usize]).collect(),
            bodies,
            outcomes: f.outcomes.iter().map(|o| o.1.clone()).collect(),
        });
    }
    Ok((recipes, ll))
}
