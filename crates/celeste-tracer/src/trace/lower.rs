//! Binding a TRACED frame to the engine's numbering (`bind`: paths to the
//! canonical cell ids an `Rt2` has), the walk's frames as plain data
//! (`Walked`), and lowering them as the kernel registry takes them (`lower`).
//!
//! Inputs and outputs are two numbering spaces: an outcome that allocates
//! or frees an object shifts every canonical id after the change, so its
//! output cells are ids in ITS structure, not the input block's.

use std::collections::BTreeMap;

use anyhow::Result;
use celeste_engine::runtime2::AV;

use crate::recipe::Outcome;
use crate::transpile::garith::GraphArith;
use crate::transpile::gates::{Gates, Plane};
use crate::transpile::graph::{Graph, NodeId, Op};
use crate::transpile::kernel::{Body, OutField, Roots};

use super::frame::Frame;
use super::heap::Value;
use super::iface::{self, Conc, Path, Step};
use super::state::State;
use super::walk::{LatticeWalk, ShapeKey, WalkNode};

/// One output shape of a traced frame: its stored fields, and what it
/// computes (`roots`, over the engine's cells; `roots.fields` parallel to
/// `fields`).
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct FrameOutcome<A: GraphArith> {
    pub shape: ShapeKey,
    pub fields: Vec<OutField<A>>,
    pub roots: Roots,
    /// The cells it leaves an unknown boolean in (`FrameOut::ubool`).
    pub unknown: Vec<u32>,
    /// Which of `fields` are `room`'s x and y, and its player's, if any.
    pub room: Option<[usize; 2]>,
    pub player: Option<[usize; 2]>,
    pub berries: Vec<usize>,
}

/// A traced frame in the ENGINE's numbering: everything `lower_frame` needs.
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Bound<A: GraphArith> {
    /// The frame's graph over the engine's cells, each cell typed
    /// (`Graph::cell_kind`: its input layout).
    pub graph: Graph<A>,
    pub forks: u8,
    pub outcomes: Vec<FrameOutcome<A>>,
}

/// A WALK AS PLAIN DATA: what its kernels are lowered from, and what level -1
/// reads (`search::level_minus_one`). The kernel cache keeps the exact
/// level's, so one walk serves both, whatever the category.
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Walked<A: GraphArith> {
    room: (i16, i16),
    pub start: ShapeKey,
    /// The start's own intervals (`LatticeWalk::start_ivals`).
    pub start_ivals: Vec<(Path, Option<(A::Lit, A::Lit)>)>,
    /// The shapes a frame starts in.
    pub shapes: BTreeMap<ShapeKey, Input<A>>,
    /// The shapes an outcome has: its rows' template but for its fields.
    outcomes: BTreeMap<ShapeKey, Outcome<A>>,
    pub frames: Vec<(WalkNode, Bound<A>)>,
}

/// A shape as a frame's input.
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Input<A: GraphArith> {
    /// Each input slot: its path, what its representative holds, its cell.
    pub slots: Vec<(Path, Conc<A>, u32)>,
    /// The JOINT field's cells (`shape::JOINT`).
    pub joint: Vec<u32>,
    pub player: Option<Path>,
    pub berries: Vec<usize>,
}

/// The rooms whose berry is taken in `st` (by level index): where `got_fruit`
/// has a boolean.
fn berries<A: GraphArith>(st: &State<super::domain::Symbolic<A>>) -> Vec<usize> {
    let Some(Value::Table(t)) = st.global("got_fruit") else { return Vec::new() };
    let taken = st.heap.tables[t].arr.iter().enumerate().filter(|(_, v)| matches!(v, Value::Bool(_)));
    taken.map(|(i, _)| i).collect()
}

impl<A: GraphArith> Walked<A> {
    /// A walk's; an error where a frame did not bind.
    pub fn of(lw: LatticeWalk<A>) -> Result<Walked<A>> {
        let mut w = Walked { room: lw.room, start: lw.start_key, start_ivals: lw.start_ivals.into_iter().collect(), shapes: BTreeMap::new(), outcomes: BTreeMap::new(), frames: Vec::new() };
        for (node, f) in lw.frames {
            let bound = f.bound.map_err(|e| anyhow::anyhow!("the walk's frame of shape {} region {:?} did not bind: {e}", node.0, node.1))?;
            w.shapes.entry(node.0).or_insert_with(|| {
                let rep = &lw.reps[&node.0];
                let slots = f.frame.iface.slots.into_iter().zip(f.frame.iface.init).zip(f.frame.in_cells).map(|((p, c), cell)| (p, c, cell)).collect();
                Input { slots, joint: celeste_engine::shape::JOINT.cells(&f.frame.in_rt2), player: super::shapes::player_path(rep), berries: berries(rep) }
            });
            for o in &f.frame.outs {
                w.outcomes.entry(o.rt2.shape_hash()).or_insert_with(|| Outcome::of(&o.rt2));
            }
            w.frames.push((node, bound));
        }
        Ok(w)
    }

    /// The start room's tiles.
    pub fn room(&self) -> &'static celeste_core::room::Room {
        celeste_core::room::Room::of(self.room)
    }
}

/// Resolve a traced frame against the engine's numbering: the whole arena
/// `g` (frames traced through one interpreter share it) renumbered and the
/// frame's roots remapped.
pub fn bind<A: GraphArith>(f: &Frame<A>, g: &Graph<A>) -> Result<Bound<A>> {
    let flat: Vec<NodeId> = f.outs.iter().flat_map(|o| o.roots().flat()).collect();
    let (mut graph, map) = super::bind::renumber_cells(g, &f.in_cells, &flat)?;
    graph.reset_forks();
    for (d, w) in (0..).zip(&f.fork_ways) {
        graph.set_fork_ways(d, *w);
    }
    // THE UNKNOWN NUMBER never reaches a kernel: a field holding it is stored
    // as the uniform `AV::UNum` (its root gets a literal placeholder), and
    // any other root that reads one is refused.
    let unknown = |g: &Graph<A>, n: NodeId| matches!(g.get(n).op, Op::UnknownNum { .. });
    let zero = A::lit(A::from_i16(0));
    let placeholder = graph.leaf(Op::Const(zero, zero));
    let mut outcomes = Vec::with_capacity(f.outs.len());
    for o in &f.outs {
        let mut roots = o.roots().map(|n| map[n as usize]);
        let mut fields: Vec<OutField<A>> = o.fields.iter().zip(&o.cells).map(|((_, _, ty), cell)| OutField { cell: *cell, ty: *ty, uniform: None }).collect();
        for (r, f) in roots.fields.iter_mut().zip(&mut fields) {
            if unknown(&graph, *r) {
                *r = placeholder;
                // Uniform, off the per-lane key fold (unknown BOOLEANS are stored
                // uniform by `frame::out_fields`; a widening that stores a
                // constant is the lowering's `konst_fields`).
                f.uniform = Some(AV::UNum);
            }
        }
        let at = |p: &[Step]| o.fields.iter().position(|(q, _, _)| q == p);
        let xy = |p: &[Step]| Some([at(&[p, &[iface::key(super::game::AXES[0])]].concat())?, at(&[p, &[iface::key(super::game::AXES[1])]].concat())?]);
        outcomes.push(FrameOutcome {
            shape: o.rt2.shape_hash(),
            fields,
            roots,
            unknown: o.ubool_cells.clone(),
            room: xy(&[iface::key(super::game::ROOM)]),
            player: super::shapes::player_path(&o.st).map(|p| xy(&p).ok_or_else(|| anyhow::anyhow!("an outcome's player has no x and y"))).transpose()?,
            berries: berries(&o.st),
        });
    }
    let roots: Vec<NodeId> = outcomes.iter().flat_map(|o| o.roots.flat()).collect();
    if graph.cone(&roots).iter().any(|n| unknown(&graph, *n)) {
        let names = f.outs.iter().flat_map(|o| o.fields.iter().map(|(p, _, _)| iface::show(p)).chain(["error".into(), "guard".into()]).chain(o.arc.iter().flat_map(|a| a.nodes().map(|_| "transfer".into()))));
        let reads: Vec<String> = names.zip(&roots).filter(|(_, r)| graph.cone(&[**r]).iter().any(|n| unknown(&graph, *n))).map(|(what, r)| format!("{what}: {}", crate::transpile::why::Explain::of(&graph).tree(*r, 4))).collect();
        anyhow::bail!("an unknown number reaches the kernel, read by its outcomes'\n{}", reads.join("\n"))
    }
    Ok(Bound { graph, forks: f.forks, outcomes })
}

/// One walked frame, lowered: what the kernel registry assembles.
pub struct LoweredFrame<A: GraphArith> {
    pub node: WalkNode,
    pub forks: u8,
    /// The frame specialized (`lower::specialize_frame`): the fused graph and
    /// its bodies.
    pub fused: Graph<A>,
    pub bodies: Vec<Body>,
    /// Where a lane is in error on one of them.
    pub error: Gates<(NodeId, Plane)>,
    /// Per outcome, its stored fields' cells and its rows' template.
    pub outcomes: Vec<(Vec<u32>, Outcome<A>)>,
}

impl<A: GraphArith> LoweredFrame<A> {
    /// What its kernel computes: its bodies' rows and lives, and what their
    /// error is logic of.
    pub fn roots(&self) -> Vec<NodeId> {
        let bodies = self.bodies.iter().flat_map(|b| b.roots.row().into_iter().chain([b.roots.live]));
        bodies.chain(self.error.leaves.iter().map(|l| l.0)).collect()
    }
}

/// Lower a walk's frames in order, on `threads` workers: each with ALL of its
/// output shapes together, so the part of the frame before outcomes diverge
/// is emitted once, and each field given the constant every body stores,
/// where one does (`lower::konst_fields`).
pub fn lower<A: GraphArith>(mut walked: Walked<A>, threads: usize) -> Result<Vec<LoweredFrame<A>>> {
    let (room, templates) = (walked.room(), walked.outcomes);
    // The largest graphs first (the tail).
    crate::par::Pool::new(threads).stack(128 << 20).map_mut(&mut walked.frames, |(_, b)| b.graph.len() as u64, |_, (node, bound)| {
        let roots: Vec<Roots> = bound.outcomes.iter().map(|o| o.roots.clone()).collect();
        let (fused, bodies) = crate::transpile::lower::specialize_frame(&std::mem::take(&mut bound.graph), &roots, bound.forks, Some(room));
        let outcomes = bound.outcomes.iter_mut().enumerate().map(|(oi, o)| {
            crate::transpile::lower::konst_fields(&fused, &bodies, oi, &mut o.fields);
            (o.fields.iter().map(|f| f.cell).collect(), templates[&o.shape].with(&o.fields, &o.unknown))
        });
        Ok(LoweredFrame { node: *node, forks: bound.forks, outcomes: outcomes.collect(), error: Gates::of(&fused, &bodies), fused, bodies })
    })
}
