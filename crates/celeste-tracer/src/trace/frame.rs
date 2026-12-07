//! Tracing ONE frame as a kernel (`Tracer::trace`). A trace is a FUNCTION
//! from a block: input cells in, per outcome a block with a node at each of
//! its cells, plus a `guard` (when it applies) and a derived `error` (where
//! its row is undefined). The interpreter's heap lives only in here. The
//! split pass (`split`) makes it executable under abstract inputs.

use std::collections::BTreeMap;
use std::sync::Arc;

use anyhow::{anyhow, bail, ensure, Result};
use celeste_core::room::Room;
use celeste_engine::runtime2::{Rt2, AV};
use celeste_engine::widening::{Input, Stored};

use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{NodeId, Op, Pinned, Ty};
use crate::transpile::kernel::{ArcRoots, AxisRoots, Roots};

use super::block::{to_rt2, Base, Slots};
use super::cart::Chunks;
use super::domain::{Domain, Symbolic};
use super::heap::Value;
use super::interp::{Flow, Interp};
use super::shapes;
use super::state::{ArcAxis, State};

/// A frame's END STATE as it was traced (before the split pass): its block
/// (a number or boolean that is no constant 0 or false in it).
pub struct End<A: GraphArith> {
    pub block: Rt2<A>,
    /// Every scalar (`shapes::scalars`' order) but the `unknown`: its cell, its
    /// node, and the KIND the tracer knows (not re-derivable: a `Cell` or
    /// `Sel` can be either).
    pub fields: Vec<(u32, NodeId, Ty)>,
    /// The cells DEAD at the frame boundary: the six buttons' and the shared
    /// output unknown's. The tracer runs `__reset_button_states()` at the START
    /// (production at the end), so recording these dead makes the boundaries
    /// agree and lets lanes dedup. CLAIMED, not proven: the differential check
    /// would catch a `btn` read outliving the reset.
    pub unknown: Vec<u32>,
}

impl<A: GraphArith> End<A> {
    /// The node at cell `c`.
    pub fn node(&self, c: u32) -> Option<NodeId> {
        self.fields.iter().find(|f| f.0 == c).map(|f| f.1)
    }

    /// Do two ends differ in their nodes alone?
    pub fn alike(&self, o: &End<A>) -> bool {
        let kinds = |e: &End<A>| e.fields.iter().map(|f| (f.0, f.2.is_bool())).collect::<Vec<_>>();
        self.block.shape == o.block.shape && self.unknown == o.unknown && kinds(self) == kinds(o)
    }
}

#[derive(Clone)]
pub struct FrameOut<A: GraphArith> {
    pub end: Arc<End<A>>,
    /// `end.fields`' nodes, as the split pass left them.
    pub fields: Vec<NodeId>,
    pub guard: NodeId,
    /// Where this outcome's row is undefined (`trace::error`); live lanes on
    /// which it holds decline. Derived, never carried.
    pub error: NodeId,
    /// THE TRANSFER ROOTS (`search::rem::decode`, level-0 traces only).
    /// Never stored in the row.
    pub arc: Option<ArcRoots>,
}

impl<A: GraphArith> FrameOut<A> {
    /// What the outcome computes: its stored fields, guard (`live`), error
    /// and transfer roots.
    pub fn roots(&self) -> Roots {
        Roots { fields: self.fields.clone(), live: self.guard, error: self.error, arc: self.arc }
    }
}

pub struct Frame<A: GraphArith> {
    pub forks: u8,
    /// The forks' arities AS TRACED (a later frame overwrites the arena's;
    /// `lower::bind` installs these).
    pub fork_ways: Vec<u8>,
    pub outs: Vec<FrameOut<A>>,
    /// THE RAISE ROW's liveness: the OR of the path guards at every
    /// `Interp::poison` site (`false` where nothing raises). Not in `outs`: a
    /// raise has no field values, and `outs` consumers index positionally.
    pub raise: NodeId,
    /// The input block's cell each `Op::Cell(i)` is (the arena, shared between
    /// frames, numbers each frame's inputs densely: `TraceSpec::inputs`).
    pub inputs: Vec<u32>,
}

pub struct TraceSpec<'s, A: GraphArith> {
    /// The input cells, each a fresh `Op::Cell` leaf. Only these: the tracer's
    /// leverage is the rest staying concrete (`btn(k_left)` indexes with a
    /// global).
    pub inputs: &'s [u32],
    /// Inputs the body reads as a constant: the trace folds through it, the
    /// leaf is read only by its check (`Op::Pin`, `error::pins_hold`).
    pub pin: &'s BTreeMap<u32, AV<A>>,
    /// Inputs a lane may hold widened: a number's cell an interval, a
    /// boolean's unknown.
    pub ival: &'s [u32],
    /// Inputs BOUNDED to a range (literals, inclusive), read through
    /// `Op::Restrict`; outside it is the restriction's own error.
    pub bounds: &'s [(u32, (A::Lit, A::Lit))],
    /// Inputs NO MERGE SELECTS ON: a condition that reads one makes two
    /// successors (a respawn's exploration, `walk::explore_no_player`).
    pub merge_refused_on: &'s [u32],
    /// A concrete check's trace: no boundary widening inside the frame (a
    /// row hashes on what it stores) and no arc capture.
    pub concrete: bool,
    /// The level traced, where not the tracer's own.
    pub level: Option<crate::abstraction::Level>,
}

impl<'s, A: GraphArith> TraceSpec<'s, A> {
    pub fn new(inputs: &'s [u32], pin: &'s BTreeMap<u32, AV<A>>) -> Self {
        TraceSpec { inputs, pin, ival: &[], bounds: &[], merge_refused_on: &[], concrete: false, level: None }
    }
}

/// What traces a program's frames.
#[derive(Clone)]
pub struct Tracer<A: GraphArith> {
    pub it: Interp<Symbolic<A>>,
    pub chunks: Chunks<A>,
    pub base: Arc<Base<A>>,
}

impl<A: GraphArith> Tracer<A> {
    /// One frame from `block` (one lane) as `spec` says, the buttons free: the
    /// program's reset, then its frame.
    pub fn trace(&mut self, block: &Rt2<A>, spec: &TraceSpec<A>) -> Result<Frame<A>> {
        let level = self.it.d.level;
        self.it.d.level = spec.level.unwrap_or(level);
        let f = trace(&mut self.it, &self.chunks, &self.base, block, spec);
        self.it.d.level = level;
        f
    }
}

/// `st`'s input cells made leaves (or pinned constants), its bounded ones
/// read through their restrictions.
fn symbolize<A: GraphArith>(d: &mut Symbolic<A>, st: &mut State<Symbolic<A>>, slots: &Slots<A>, spec: &TraceSpec<A>) -> Result<()> {
    let kind = |c: &u32| match (slots.get(st, *c), spec.ival.contains(c)) {
        (Some(Value::Num(_)), false) => Ok(Ty::Num),
        (Some(Value::Num(_)), true) => Ok(Ty::Ival),
        (Some(Value::Bool(_)), false) => Ok(Ty::Bool),
        (Some(Value::Bool(_)), true) => Ok(Ty::UBool),
        (other, _) => Err(anyhow!("the input {} is {other:?}, not a scalar", slots.name(*c))),
    };
    let kinds = spec.inputs.iter().map(kind).collect::<Result<Vec<Ty>>>()?;
    d.graph.set_cell_kinds((0..).zip(kinds.iter().copied()));
    for ((i, &c), ty) in (0..).zip(spec.inputs).zip(kinds) {
        let cell = d.graph.leaf(Op::Cell(i));
        let v = match (spec.pin.get(&c), ty.is_bool()) {
            (None, false) => Value::Num(cell),
            (None, true) => Value::Bool(cell),
            (Some(AV::Num(v)), false) => Value::Num(d.num(*v)),
            (Some(AV::Bool(v)), true) => Value::Bool(d.boolean(*v)),
            (Some(v), _) => bail!("{}: pinned {v:?}, but a {ty:?}", slots.name(c)),
        };
        slots.set(st, c, v);
    }
    d.forget_intervals();
    let leaf_of = |c: u32| spec.inputs.iter().position(|q| *q == c).map(|i| i as u32).ok_or_else(|| anyhow!("{} is not an input", slots.name(c)));
    d.set_merge_refused(spec.merge_refused_on.iter().map(|c| leaf_of(*c)).collect::<Result<Vec<u32>>>()?);
    // The lattice's pins (their slots read the constants; the raw cells feed
    // only these checks).
    for (i, c) in (0..).zip(spec.inputs) {
        let Some(v) = spec.pin.get(c) else { continue };
        let cell = d.graph.leaf(Op::Cell(i));
        d.pin(cell, match *v {
            AV::Num(v) => Pinned::Num(A::lit(v), A::lit(v)),
            AV::Bool(b) => Pinned::Bool(b),
            _ => unreachable!("pinned above"),
        });
    }
    // The BOUNDED inputs (the region's square, speed and remainder; the
    // no-player phase's hulls), each read through its restriction. Nothing
    // seeds the raw cell, so nothing folds the check away.
    for &(c, (lo, hi)) in spec.bounds {
        let cell = d.graph.leaf(Op::Cell(leaf_of(c)?));
        let held = slots.num(st, c)?;
        if held != cell {
            // Pinned: the pin guard checks the lane, the range the pin.
            let v = d.as_const(&held).ok_or_else(|| anyhow!("bounded {} is neither its cell nor pinned", slots.name(c)))?;
            let (l, h) = (A::from_lit(lo), A::from_lit(hi));
            ensure!(A::le(l, v) && A::le(v, h), "bounded {} is pinned to {}, outside [{}, {}]", slots.name(c), A::hex(v), A::hex(l), A::hex(h));
            continue;
        }
        let r = d.restrict(cell, lo, hi);
        slots.set(st, c, Value::Num(r));
    }
    Ok(())
}

fn trace<A: GraphArith>(it: &mut Interp<Symbolic<A>>, chunks: &Chunks<A>, base: &Base<A>, block: &Rt2<A>, spec: &TraceSpec<A>) -> Result<Frame<A>> {
    let widen = !spec.concrete;
    let Some(room) = it.room else { bail!("tracing a frame needs the room's tiles") };
    let (mut st, slots) = base.load(&mut it.d, block, 0)?;
    it.trace_start_nodes = it.d.node_count();
    // A fresh frame: nothing an earlier trace (one that failed part-way
    // included) accumulated survives.
    it.d.frame = Default::default();
    it.d.graph.reset_forks();
    it.raised.clear();
    it.arc_capture = widen;
    symbolize(&mut it.d, &mut st, &slots, spec)?;
    // The level's widened slots read as the table says, before any read.
    let level = it.d.level;
    super::widen::read_inputs(&mut st, &slots, &mut it.d, level)?;
    // THE KERNEL'S ADMISSIBLE INPUTS: every pin holds; a lane outside is an
    // error of the whole frame.
    let admissible = super::error::pins_hold(&mut it.d);
    st.arc = widen.then(|| Box::new([ArcAxis::none(&mut it.d), ArcAxis::none(&mut it.d)]));
    let st = super::cart::run_one(it, chunks.reset, st)?;
    let finished = it.exec_block(chunks.frame, st)?;
    // The whole frame's error (inputs this kernel was not built for), OR-ed
    // into every outcome's.
    let global = it.d.not(&admissible);
    let mut outs = Vec::new();
    for (s, f) in finished {
        ensure!(!matches!(f, Flow::Break), "break at frame toplevel");
        outs.push(finish_outcome(it, s, widen, global, room)?);
    }
    // Split selects on conditions a lane can hold undecided, until none is.
    outs = super::split::split_undecided_selects(&mut it.d, outs)?;
    // The conditions operators were EVALUATED under are read by the error
    // derivation: three-valued, like the guards (unknown reads as error).
    super::split::three_valued_evaluated(&mut it.d, &outs);
    // ERROR, DERIVED once the graph is final (`trace::error`), of everything
    // an outcome computes: its stored fields, guard and transfer roots (the
    // remainder before the widening stores no field, and an overflow there
    // would be a wrong transfer).
    let roots: Vec<Vec<NodeId>> = outs.iter().map(|o| o.roots().flat()).collect();
    let derived = super::error::for_outcomes(&mut it.d, &roots);
    // A PIN DISCONNECTS its input: nothing the outcomes compute - values,
    // guards, transfers, derived errors - may read a pinned input; only the
    // pin's own check does (`error::pins_hold`, in `global`).
    {
        let pinned: Vec<NodeId> = it.d.frame.assumptions.iter().filter(|a| matches!(it.d.graph.get(**a).op, Op::Pin(_))).map(|a| it.d.graph.get(*a).args[0]).collect();
        if !pinned.is_empty() {
            let mut reads: Vec<NodeId> = derived.clone();
            for o in &outs {
                reads.extend(o.fields.iter().copied().chain([o.guard]).chain(o.arc.iter().flat_map(ArcRoots::nodes)));
            }
            let reach = it.d.graph.reachable(&reads);
            for x in pinned {
                ensure!(!reach[x as usize], "a pinned input (node {x}, {:?}) is read past its pin", it.d.graph.get(x).op);
            }
        }
    }
    for (o, e) in outs.iter_mut().zip(derived) {
        o.error = it.d.graph.fold(Op::Or, vec![o.error, e]);
    }
    let fork_ways: Vec<u8> = (0..it.d.frame.forks).map(|d| it.d.graph.fork_ways(d)).collect();
    let mut raise = it.d.boolean(false);
    for (g, _) in &it.raised {
        raise = it.d.or(&raise, g);
    }
    Ok(Frame { forks: it.d.frame.forks, fork_ways, outs, raise, inputs: spec.inputs.to_vec() })
}

/// A finished path of the frame as an outcome: its absent-as-zero fields
/// written, its transfer roots read, its block made, widened, its fields
/// typed; its error the frame's (`global`), where its model ended, and what
/// its widenings owe.
fn finish_outcome<A: GraphArith>(it: &mut Interp<Symbolic<A>>, mut s: State<Symbolic<A>>, widen: bool, global: NodeId, room: &'static Room) -> Result<FrameOut<A>> {
    s.gc();
    let d = &mut it.d;
    // Absent-as-zero fields: shape, not precision, so every level.
    super::widen::materialize_absent_fields(&mut s, d, |d| d.int(0))?;
    // The transfer roots: the remainder read BEFORE the widenings.
    let arc = match s.arc.as_deref() {
        None => None,
        Some(axes) => {
            let fins = super::state::arc_fins(&s)?;
            let zero = A::lit(A::from_i16(0));
            let [fx, fy] = fins.unwrap_or_else(|| [d.graph.leaf(Op::Const(zero, zero)); 2]);
            let axis = |a: &ArcAxis<Symbolic<A>>, fin| AxisRoots { took: a.took, pre: a.pre, frag: a.frag, ox: a.ox, fin };
            Some(ArcRoots { axes: [axis(&axes[0], fx), axis(&axes[1], fy)], fin: fins.is_some() })
        }
    };
    let (block, at) = to_rt2(&s, room, |n| Ok(AV::Num(d.as_const(n).unwrap_or_default())), |b| Ok(AV::Bool(d.decide(b) == Some(true))))?;
    let slots = Slots::new(&block, at);
    let owed = if widen { super::widen::widen(&mut s, &slots, d)? } else { Vec::new() };
    let (mut fields, mut unknown) = (Vec::new(), Vec::new());
    // A near level's floor `state`s, an interval on some lanes and exact on
    // others, are an interval column in every outcome.
    let ival_always = block.slots_where(d.level, |s| s.input == Input::Hook && matches!(s.stored, Stored::Range { .. }));
    for c in shapes::scalars(&block) {
        match slots.get(&s, c) {
            // The canonical output unknown: the same uniform `AV::UBool` in every
            // body, so no root.
            Some(Value::Bool(b)) if shapes::is_button(&block, c) || d.is_unknown_output(*b) => unknown.push(c),
            Some(Value::Bool(b)) => fields.push((c, *b, Ty::Bool)),
            // The column's engine TYPE, asked of the graph: writing an interval as
            // a number would be an unchecked narrowing.
            Some(Value::Num(n)) => fields.push((c, *n, if d.is_interval(n) || ival_always.contains(&c) { Ty::Ival } else { Ty::Num })),
            other => bail!("{}: {other:?}, not a scalar", slots.name(c)),
        }
    }
    // Owed beyond its operators: the frame's, where the model ended, and the
    // widenings'.
    let error = owed
        .iter()
        .filter(|(c, _)| fields.iter().any(|f| f.0 == *c))
        .fold(d.graph.fold(Op::Or, vec![global, s.ended]), |e, (_, w)| d.graph.fold(Op::Or, vec![e, *w]));
    let nodes = fields.iter().map(|f| f.1).collect();
    Ok(FrameOut { fields: nodes, guard: s.guard, error, arc, end: Arc::new(End { block, fields, unknown }) })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::trace::{ast, cart};
    use celeste_core::arith::Fixed;

    /// The native `tile_flag_at` (the precomputed maps and the scan) answers what
    /// the CART'S OWN Lua `tile_flag_at` answers - its loop with a fractional
    /// limit - at every box near the room's edges, outside it included, in every
    /// room (a box wholly left of or above the room scans nothing): positions
    /// -24..8 and 120..152 on each axis, the mapped boxes (`room::MAPPED`) and
    /// two the scan answers.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: every room's map through the Lua, ~20 CPU-s"]
    fn native_tile_flag_at_answers_the_carts_lua_loop() {
        let keep = ast::parse("lua_tile_flag_at = tile_flag_at").expect("parse");
        let probe = ast::parse(
            "
hits = 0
boxes = { {1, 1, 0}, {6, 5, 0}, {8, 8, 0}, {3, 10, 0}, {6, 5, 4} }
for xi=0,65 do
  local x = xi - 24
  if xi > 32 then x = xi + 87 end
  for yi=0,65 do
    local y = yi - 24
    if yi > 32 then y = yi + 87 end
    for k=1,5 do
      local b = boxes[k]
      local lua = lua_tile_flag_at(x, y, b[1], b[2], b[3])
      if lua then hits = hits + 1 end
      if lua ~= tile_flag_at(x, y, b[1], b[2], b[3]) then bad = {x = x, y = y, box = k} end
    end
  end
end
",
        )
        .expect("parse probe");
        let hits = crate::par::Pool::new(16).stack(64 << 20).map(32, |r| {
            let s = crate::settings::Settings { room: (r as i16 % 8, r as i16 / 8), ..Default::default() };
            let chunks = cart::Chunks::parse(&s)?;
            let mut it: Interp<Symbolic<Fixed>> = Interp::new(Symbolic::default());
            it.room = Some(celeste_core::room::Room::of(s.room));
            // `cart::boot`, with the Lua `tile_flag_at` kept under another name.
            let mut st = cart::fresh_state(&mut it.d);
            for chunk in [chunks.top, keep] {
                st = cart::run_one(&mut it, chunk, st)?;
            }
            cart::inject_tile_flag_at(&mut st);
            for chunk in [chunks.start, probe] {
                st = cart::run_one(&mut it, chunk, st)?;
            }
            let num = |p: &[&str]| match st.at(st.globals, p) {
                Some(Value::Num(n)) => it.d.as_const(n).and_then(|v| v.as_i16()),
                _ => None,
            };
            assert!(st.global("bad").is_none(), "room {:?}: the native tile_flag_at disagrees with the cart's loop at box {:?} at ({:?}, {:?})", s.room, num(&["bad", "box"]), num(&["bad", "x"]), num(&["bad", "y"]));
            Ok(num(&["hits"]).expect("a constant"))
        });
        assert!(hits.expect("every room").iter().any(|h| *h > 0), "some box finds a flagged tile");
    }
}
