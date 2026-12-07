//! A TRACED frame on its own (`bind`: the graph of what it computes, over its
//! input block's cells), the walk's frames as plain data (`Walked`), and
//! lowering them as the kernel registry takes them (`lower`).
//!
//! Inputs and outputs are two numbering spaces: an outcome that allocates
//! or frees an object shifts every cell after the change, so its output cells
//! are ITS block's, not the input block's.

use std::collections::{btree_map, BTreeMap};

use anyhow::{anyhow, Result};
use celeste_engine::runtime2::{Rt2, AV};
use celeste_engine::shape::{Anchors, Cell};

use crate::recipe::Outcome;
use crate::transpile::garith::GraphArith;
use crate::transpile::gates::{Gates, Plane};
use crate::transpile::graph::{Graph, NodeId, Op, Ty};
use crate::transpile::kernel::{Body, OutField, Roots};

use super::frame::Frame;
use super::walk::{ShapeKey, WalkNode};

/// One output shape of a traced frame: its stored fields, and what it
/// computes (`roots`, over the engine's cells; `roots.fields` parallel to
/// `fields`).
#[derive(serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct FrameOutcome<A: GraphArith> {
    pub shape: ShapeKey,
    pub fields: Vec<OutField<A>>,
    pub roots: Roots,
    /// The cells it leaves an unknown boolean in (`End::unknown`).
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
    /// The start state's own intervals (its `rnd` draws) by cell, the literal
    /// or `None`: its shape's representative holds a blanked point there, and
    /// the start's value at every other cell.
    pub start_ivals: BTreeMap<u32, Option<(A::Lit, A::Lit)>>,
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
    /// Each input cell, and what its representative holds there.
    pub cells: Vec<(u32, AV<A>)>,
    /// The JOINT field's cells (`shape::JOINT`), and the global `freeze`'s.
    pub joint: Vec<u32>,
    pub freeze: Option<u32>,
    /// Its player's x and y, if any.
    pub player: Option<[u32; 2]>,
    pub berries: Vec<usize>,
}

impl<A: GraphArith> Input<A> {
    fn of(rep: &Rt2<A>, cells: &[u32]) -> Result<Input<A>> {
        Ok(Input {
            cells: cells.iter().map(|&c| (c, rep.cols[c as usize].at(0))).collect(),
            joint: celeste_engine::shape::JOINT.cells(rep),
            freeze: rep.slot(None, &["freeze"]),
            player: super::shapes::player_xy(rep)?,
            berries: berries(rep),
        })
    }
}

/// The rooms whose berry is taken in `b` (by level index): where `got_fruit`
/// has a boolean.
fn berries<A: GraphArith>(b: &Rt2<A>) -> Vec<usize> {
    let Some(Cell::Arr(items)) = b.global_target(celeste_names::global("got_fruit")).map(|t| &b.cells()[t as usize]) else { return Vec::new() };
    (0..items.len()).filter(|i| matches!(b.cols[items[*i] as usize].at(0), AV::Bool(_))).collect()
}

impl<A: GraphArith> Walked<A> {
    /// Of no frame yet (`add`).
    pub(super) fn new(room: (i16, i16), start: ShapeKey, start_ivals: BTreeMap<u32, Option<(A::Lit, A::Lit)>>) -> Walked<A> {
        Walked { room, start, start_ivals, shapes: BTreeMap::new(), outcomes: BTreeMap::new(), frames: Vec::new() }
    }

    /// Node `node`'s frame, traced from its shape's representative `rep`.
    pub(super) fn add(&mut self, node: WalkNode, rep: &Rt2<A>, frame: &Frame<A>, bound: Bound<A>) -> Result<()> {
        if let btree_map::Entry::Vacant(v) = self.shapes.entry(node.0) {
            v.insert(Input::of(rep, &frame.inputs)?);
        }
        for o in &frame.outs {
            self.outcomes.entry(o.end.block.shape_hash()).or_insert_with(|| Outcome::of(&o.end.block));
        }
        self.frames.push((node, bound));
        Ok(())
    }

    /// The start room's tiles.
    pub fn room(&self) -> &'static celeste_core::room::Room {
        celeste_core::room::Room::of(self.room)
    }
}

/// A traced frame on its own: what its outcomes compute of the arena `g`
/// (frames traced through one interpreter share it), its leaves the cells of
/// its input block.
pub fn bind<A: GraphArith>(f: &Frame<A>, g: &Graph<A>) -> Result<Bound<A>> {
    let flat: Vec<NodeId> = f.outs.iter().flat_map(|o| o.roots().flat()).collect();
    // Only what the outcomes reach: an `Op::Cell` off it is another frame's.
    let live = g.reachable(&flat);
    let mut graph = g.like();
    let kinds: Vec<(u32, Ty)> = g.cell_kinds().filter_map(|(i, k)| Some((*f.inputs.get(i as usize)?, k))).collect();
    graph.set_cell_kinds(kinds);
    let map = g.rebuild_into(Some(&live), &mut graph, |_, node, _, out| match node.op {
        Op::Cell(i) => Some(out.leaf(Op::Cell(f.inputs[i as usize]))),
        _ => None,
    });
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
        let end = &o.end;
        let mut fields: Vec<OutField<A>> = end.fields.iter().map(|(cell, _, ty)| OutField { cell: *cell, ty: *ty, uniform: None }).collect();
        for (r, f) in roots.fields.iter_mut().zip(&mut fields) {
            if unknown(&graph, *r) {
                *r = placeholder;
                // Uniform, off the per-lane key fold (unknown BOOLEANS are stored
                // uniform by `frame::out_fields`; a widening that stores a
                // constant is the lowering's `konst_fields`).
                f.uniform = Some(AV::UNum);
            }
        }
        let at = |cells: [u32; 2]| match cells.map(|c| end.fields.iter().position(|f| f.0 == c)) {
            [Some(x), Some(y)] => Some([x, y]),
            _ => None,
        };
        outcomes.push(FrameOutcome {
            shape: end.block.shape_hash(),
            fields,
            roots,
            unknown: end.unknown.clone(),
            room: Anchors::room_of(&end.block).and_then(at),
            player: super::shapes::player_xy(&end.block)?.map(|xy| at(xy).ok_or_else(|| anyhow!("an outcome's player has no x and y"))).transpose()?,
            berries: berries(&end.block),
        });
    }
    let roots: Vec<NodeId> = outcomes.iter().flat_map(|o| o.roots.flat()).collect();
    if graph.cone(&roots).iter().any(|n| unknown(&graph, *n)) {
        let names = f.outs.iter().flat_map(|o| o.end.fields.iter().map(|f| o.end.block.name_of(f.0)).chain(["error".into(), "guard".into()]).chain(o.arc.iter().flat_map(|a| a.nodes().map(|_| "transfer".into()))));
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
