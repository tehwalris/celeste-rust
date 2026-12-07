//! Tracing ONE frame as a kernel (`trace_frame`). A trace is a FUNCTION:
//! input cells in, output cells out, plus per outcome a `guard` (when it
//! applies) and a derived `error` (where its row is undefined). The split
//! pass (`split`) makes it executable under abstract inputs.

use anyhow::{anyhow, bail, Result};

use crate::transpile::graph::NodeId;
use crate::transpile::kernel::{ArcRoots, AxisRoots, Roots};
use crate::transpile::graph::Ty;

use super::domain::{Domain, Symbolic};
use crate::transpile::garith::GraphArith;
use super::heap::Value;
use super::iface::{self, Conc, Iface, Path};
use super::interp::{Flow, Interp};
use super::state::State;

pub struct FrameOut<A: GraphArith> {
    pub guard: NodeId,
    /// Where this outcome's row is undefined (`trace::error`); live lanes on
    /// which it holds decline. Derived, never carried.
    pub error: NodeId,
    /// Every scalar reachable from the globals, by path, with the KIND the
    /// tracer knows (not re-derivable: a `Cell` or `Sel` can be either).
    pub fields: Vec<(Path, NodeId, Ty)>,
    /// Slots DEAD at the frame boundary: the six button cells and the shared
    /// output unknown. The tracer runs `__reset_button_states()` at the START
    /// (production at the end), so recording these dead makes the boundaries
    /// agree and lets lanes dedup. CLAIMED, not proven: the differential check
    /// would catch a `btn` read outliving the reset.
    pub ubool: Vec<Path>,
    /// What kept this outcome from merging with its siblings (only shape can).
    pub shape: super::heap::Shape,
    /// The ENGINE structure of this outcome's end state, and the cell each of
    /// `fields`/`ubool` lands on: NOT comparable with `Frame::in_cells` unless
    /// the shape was kept.
    pub rt2: celeste_engine::runtime2::Rt2<A>,
    pub cells: Vec<u32>,
    pub ubool_cells: Vec<u32>,
    /// The state itself, so a shape walk can step forward from it.
    pub st: State<Symbolic<A>>,
    /// THE TRANSFER ROOTS (`search::rem::decode`, level-0 traces only).
    /// Never stored in the row.
    pub arc: Option<ArcRoots>,
}

impl<A: GraphArith> FrameOut<A> {
    /// What the outcome computes: its stored fields, guard (`live`), error
    /// and transfer roots.
    pub fn roots(&self) -> Roots {
        Roots { fields: self.fields.iter().map(|f| f.1).collect(), live: self.guard, error: self.error, arc: self.arc }
    }
}

impl<A: GraphArith> Clone for FrameOut<A> {
    /// For `split_undecided_selects`: `Rt2::clone_block` shares the cart.
    fn clone(&self) -> Self {
        FrameOut {
            guard: self.guard,
            error: self.error,
            fields: self.fields.clone(),
            ubool: self.ubool.clone(),
            shape: self.shape.clone(),
            rt2: self.rt2.clone_block(),
            cells: self.cells.clone(),
            ubool_cells: self.ubool_cells.clone(),
            st: self.st.clone(),
            arc: self.arc,
        }
    }
}

pub struct Frame<A: GraphArith> {
    pub iface: Iface<A>,
    pub forks: u8,
    /// The forks' arities AS TRACED (a later frame overwrites the arena's;
    /// `lower::bind` installs these).
    pub fork_ways: Vec<u8>,
    pub outs: Vec<FrameOut<A>>,
    /// THE RAISE ROW's liveness: the OR of the path guards at every
    /// `Interp::poison` site (`false` where nothing raises). Not in `outs`: a
    /// raise has no field values, and `outs` consumers index positionally.
    pub raise: NodeId,
    /// The canonical cell each `Iface` slot names in the START state: the
    /// engine's numbering for `Op::Cell(i)`.
    pub in_cells: Vec<u32>,
    /// The engine structure of that state, the block shape a kernel runs on.
    pub in_rt2: celeste_engine::runtime2::Rt2<A>,
}

/// Every scalar the frame ends with, as graph nodes, split into data and the
/// dead slots (`FrameOut::ubool`).
fn out_fields<A: GraphArith>(
    st: &State<Symbolic<A>>,
    d: &Symbolic<A>,
) -> Result<(Vec<(Path, NodeId, Ty)>, Vec<Path>)> {
    let mut out = Vec::new();
    let mut ubool = Vec::new();
    // A near level's floor `state`s are an interval column in every outcome.
    let ival_always: Vec<Path> = super::widen::near_floor_states(st, d.level);
    for p in iface::scalars(st, &[])? {
        if p.first() == Some(&iface::key(super::game::BUTTONS)) {
            ubool.push(p);
            continue;
        }
        // The canonical output unknown: the same uniform `AV::UBool` in every
        // body, so no root.
        if let Some(Value::Bool(b)) = iface::get(st, &p) {
            if d.is_unknown_output(b) {
                ubool.push(p);
                continue;
            }
        }
        // The column's engine TYPE, asked of the graph: writing an interval as
        // a number would be an unchecked narrowing.
        let (n, ty) = match iface::get(st, &p).unwrap() {
            Value::Num(n) => {
                let ty = if d.is_interval(&n) || ival_always.contains(&p) { Ty::Ival } else { Ty::Num };
                (n, ty)
            }
            Value::Bool(n) => (n, Ty::Bool),
            _ => unreachable!("scalars only yields scalars"),
        };
        out.push((p, n, ty));
    }
    Ok((out, ubool))
}

pub struct TraceSpec<'s, A: GraphArith> {
    /// The input slots: every scalar under them is a cell.
    pub roots: &'s [Path],
    /// Slots the body reads as a constant (`Op::Pin`).
    pub pin: &'s [(Path, Conc<A>)],
    /// Slots the boundary WIDENS to an interval (`rem`).
    pub ival: &'s [Path],
    /// Input slots BOUNDED to a range (literals, inclusive), read through
    /// `Op::Restrict`; outside it is the restriction's own error.
    pub bounds: &'s [(Path, (A::Lit, A::Lit))],
    /// Input slots NO MERGE SELECTS ON: a condition that reads one makes two
    /// successors (a respawn's exploration, `walk::explore_no_player`).
    pub merge_refused_on: &'s [Path],
    /// A concrete check's trace: no boundary widening inside the frame (a
    /// row hashes on what it stores) and no arc capture.
    pub concrete: bool,
    /// The level traced, where not the tracer's own.
    pub level: Option<crate::abstraction::Level>,
}

impl<A: GraphArith> Default for TraceSpec<'_, A> {
    fn default() -> Self {
        TraceSpec { roots: &[], pin: &[], ival: &[], bounds: &[], merge_refused_on: &[], concrete: false, level: None }
    }
}

/// Symbolize `spec.roots`, free the buttons, and trace one frame (`chunks`'
/// reset, then its frame), the tracer's level as `spec` says and restored
/// after.
pub fn trace_frame<A: GraphArith>(it: &mut Interp<Symbolic<A>>, chunks: &super::cart::Chunks<A>, st: State<Symbolic<A>>, spec: &TraceSpec<A>) -> Result<Frame<A>> {
    let saved = it.d.level;
    if let Some(level) = spec.level {
        it.d.level = level;
    }
    let f = trace(it, chunks, st, spec);
    it.d.level = saved;
    f
}

fn trace<A: GraphArith>(it: &mut Interp<Symbolic<A>>, chunks: &super::cart::Chunks<A>, st: State<Symbolic<A>>, spec: &TraceSpec<A>) -> Result<Frame<A>> {
    let TraceSpec { roots, pin, ival, bounds, merge_refused_on, .. } = *spec;
    let widen = !spec.concrete;
    it.trace_start_nodes = it.d.node_count();
    let mut st = st;
    // A fresh frame: nothing an earlier trace (one that failed part-way
    // included) accumulated survives.
    it.d.frame = Default::default();
    it.d.graph.reset_forks();
    it.raised.clear();
    it.arc_capture = widen;
    let iface = iface::symbolize(&mut it.d, &mut st, roots, pin, ival)?;
    let refused = merge_refused_on
        .iter()
        .map(|p| iface.slots.iter().position(|q| q == p).map(|i| i as u32).ok_or_else(|| anyhow!("merge-refused {} is not an input slot", iface::show(p))))
        .collect::<Result<Vec<u32>>>()?;
    it.d.set_merge_refused(refused);
    // The lattice's pins (their slots read the constants; the raw cells feed
    // only these checks).
    for (i, c) in &iface.pins {
        let cell = it.d.graph.leaf(crate::transpile::graph::Op::Cell(*i as u32));
        let c = match *c {
            iface::Conc::Num(v) => crate::transpile::graph::Pinned::Num(A::lit(v), A::lit(v)),
            iface::Conc::Bool(b) => crate::transpile::graph::Pinned::Bool(b),
        };
        it.d.pin(cell, c);
    }
    // The BOUNDED inputs (the region's square, speed and remainder; the
    // no-player phase's hulls), each read through its restriction. Nothing
    // seeds the raw cell, so nothing folds the check away.
    for (p, (lo, hi)) in bounds {
        let i = iface.slots.iter().position(|q| q == p).ok_or_else(|| anyhow!("bounded {} is not an input slot", iface::show(p)))?;
        let cell = it.d.graph.leaf(crate::transpile::graph::Op::Cell(i as u32));
        let held = match iface::get(&st, p) {
            Some(Value::Num(n)) => n,
            other => bail!("bounded {} holds {other:?}, not a number", iface::show(p)),
        };
        if held != cell {
            // Pinned: the pin guard checks the lane, the range the pin.
            let v = it.d.as_const(&held).ok_or_else(|| anyhow!("bounded {} is neither its cell nor pinned", iface::show(p)))?;
            let (l, h) = (A::from_lit(*lo), A::from_lit(*hi));
            anyhow::ensure!(A::le(l, v) && A::le(v, h), "bounded {} is pinned to {}, outside [{}, {}]", iface::show(p), A::hex(v), A::hex(l), A::hex(h));
            continue;
        }
        let r = it.d.restrict(cell, *lo, *hi);
        iface::set(&mut st, p, Value::Num(r))?;
    }
    // The engine numbering for the INPUT shape.
    let Some(room) = it.room else { bail!("tracing a frame needs the room's tiles") };
    // The canonical cell of each `Op::Cell(i)`. Inputs only: outputs bind
    // against their own shape.
    let (in_rt2, in_cells) = super::block::skeleton_bound(&st, room, &iface.slots)?;
    let mut st = st;
    // The level's widened slots read as the table says, after the input
    // shape, before any read.
    let level = it.d.level;
    super::widen::read_inputs(&mut st, &mut it.d, level)?;
    // THE KERNEL'S ADMISSIBLE INPUTS: every pin holds; a lane outside is an
    // error of the whole frame.
    let admissible = super::error::pins_hold(&mut it.d);
    // The arc capture is per FRAME; drop a representative's old one.
    st.arc = if it.arc_capture {
        let (x, y) = (super::state::ArcAxis::none(&mut it.d), super::state::ArcAxis::none(&mut it.d));
        Some(Box::new([x, y]))
    } else {
        None
    };
    let st = super::cart::run_one(it, chunks.reset, st)?;
    let finished = it.exec_block(chunks.frame, st)?;
    // The whole frame's error (inputs this kernel was not built for), OR-ed
    // into every outcome's.
    let global = it.d.not(&admissible);
    let mut outs = Vec::new();
    for (s, f) in finished {
        anyhow::ensure!(!matches!(f, Flow::Break), "break at frame toplevel");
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
        let pinned: Vec<NodeId> = it.d.frame.assumptions.iter().filter(|a| matches!(it.d.graph.get(**a).op, crate::transpile::graph::Op::Pin(_))).map(|a| it.d.graph.get(*a).args[0]).collect();
        if !pinned.is_empty() {
            let mut reads: Vec<NodeId> = derived.clone();
            for o in &outs {
                reads.extend(o.fields.iter().map(|(_, n, _)| *n).chain([o.guard]).chain(o.arc.iter().flat_map(ArcRoots::nodes)));
            }
            let reach = it.d.graph.reachable(&reads);
            for x in pinned {
                anyhow::ensure!(!reach[x as usize], "a pinned input (node {x}, {:?}) is read past its pin", it.d.graph.get(x).op);
            }
        }
    }
    for (o, e) in outs.iter_mut().zip(derived) {
        o.error = it.d.graph.fold(crate::transpile::graph::Op::Or, vec![o.error, e]);
    }
    let fork_ways: Vec<u8> = (0..it.d.frame.forks).map(|d| it.d.graph.fork_ways(d)).collect();
    let mut raise = it.d.boolean(false);
    for (g, _) in &it.raised {
        raise = it.d.or(&raise, g);
    }
    Ok(Frame { iface, forks: it.d.frame.forks, fork_ways, outs, raise, in_cells, in_rt2 })
}

/// A finished path of the frame as an outcome: its absent-as-zero fields
/// written, its transfer roots read, widened, its fields typed and bound;
/// its error the frame's (`global`), where its model ended, and what its
/// widenings owe.
fn finish_outcome<A: GraphArith>(
    it: &mut Interp<Symbolic<A>>,
    mut s: State<Symbolic<A>>,
    widen: bool,
    global: NodeId,
    room: &'static celeste_core::room::Room,
) -> Result<FrameOut<A>> {
    s.gc();
    // Integer keys as a block holds them: a state traced from the outcome's
    // block names its slots alike.
    super::block::dense_ints(&mut s)?;
    // Absent-as-zero fields: shape, not precision, so every level.
    super::widen::materialize_absent_fields(&mut s, &mut it.d)?;
    // The transfer roots: the remainder read BEFORE the widenings.
    let arc = match s.arc.as_deref() {
        None => None,
        Some(axes) => {
            let fins = super::state::arc_fins(&s)?;
            let zero = A::lit(A::from_i16(0));
            let [fx, fy] = fins.unwrap_or_else(|| [it.d.graph.leaf(crate::transpile::graph::Op::Const(zero, zero)); 2]);
            let axis = |a: &super::state::ArcAxis<Symbolic<A>>, fin| AxisRoots { took: a.took, pre: a.pre, frag: a.frag, ox: a.ox, fin };
            Some(ArcRoots { axes: [axis(&axes[0], fx), axis(&axes[1], fy)], fin: fins.is_some() })
        }
    };
    // THE WIDENINGS: before `out_fields` (reads the state), after `gc`.
    let owed = if widen { super::widen::widen(&mut s, &mut it.d)? } else { Vec::new() };
    let (fields, ubool) = out_fields(&s, &it.d)?;
    // Owed beyond its operators: the frame's, where the model ended, and the
    // widenings'.
    let error = owed
        .iter()
        .filter(|(p, _)| fields.iter().any(|(q, _, _)| q == p))
        .fold(it.d.graph.fold(crate::transpile::graph::Op::Or, vec![global, s.ended]), |e, (_, w)| it.d.graph.fold(crate::transpile::graph::Op::Or, vec![e, *w]));
    let paths: Vec<Path> =
        fields.iter().map(|(p, _, _)| p.clone()).chain(ubool.iter().cloned()).collect();
    let (rt2, all) = super::block::skeleton_bound(&s, room, &paths)?;
    let (cells, ubool_cells) = all.split_at(fields.len());
    let (guard, shape) = (s.guard.clone(), s.shape());
    Ok(FrameOut {
        guard,
        error,
        fields,
        ubool,
        shape,
        rt2,
        cells: cells.to_vec(),
        ubool_cells: ubool_cells.to_vec(),
        st: s,
        arc,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;
    use crate::trace::{ast, cart};

    /// The native `tile_flag_at` (the precomputed maps and the scan) answers what
    /// the CART'S OWN Lua `tile_flag_at` answers - its loop with a fractional
    /// limit - at every box near the room's edges, outside it included, in every
    /// room (a box wholly left of or above the room scans nothing).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: every room's map through the Lua, ~20 CPU-s"]
    fn native_tile_flag_at_answers_the_carts_lua_loop() {
        let s = crate::settings::Settings::default();
        let chunks = cart::Chunks::parse(&s).expect("chunks");
        let keep = ast::parse("lua_tile_flag_at = tile_flag_at").expect("parse");
        // Positions -24..8 and 120..152 on each axis, five boxes: the
        // mapped ones (`room::MAPPED`) and two the scan answers.
        let probe = ast::parse(
            "
boxes = { {1, 1, 0}, {6, 5, 0}, {8, 8, 0}, {3, 10, 0}, {6, 5, 4} }
tfa_bad = 0
tfa_hits = 0
tfa_x = 0
tfa_y = 0
tfa_k = 0
for xi=0,65 do
  local x = xi - 24
  if xi > 32 then x = xi + 87 end
  for yi=0,65 do
    local y = yi - 24
    if yi > 32 then y = yi + 87 end
    for k=1,5 do
      local b = boxes[k]
      local lua = lua_tile_flag_at(x, y, b[1], b[2], b[3])
      local native = tile_flag_at(x, y, b[1], b[2], b[3])
      if lua then tfa_hits = tfa_hits + 1 end
      if (lua and not native) or (native and not lua) then
        if tfa_bad == 0 then
          tfa_x = x
          tfa_y = y
          tfa_k = k
        end
        tfa_bad = tfa_bad + 1
      end
    end
  end
end
",
        )
        .expect("parse probe");
        let mut it: Interp<Symbolic<Fixed>> = Interp::new(Symbolic::default());
        it.room = Some(celeste_core::room::Room::of(s.room));
        // `cart::boot`, with the Lua `tile_flag_at` kept under another name.
        let st = cart::fresh_state::<Symbolic<Fixed>>(&mut it.d);
        let st = cart::run_one(&mut it, chunks.top, st).expect("toplevel");
        let mut st = cart::run_one(&mut it, keep, st).expect("keep the Lua tile_flag_at");
        cart::inject_tile_flag_at(&mut st);
        let st = cart::run_one(&mut it, chunks.start, st).expect("the start");
        let rooms: Vec<(i16, i16)> = (0..8i16).flat_map(|rx| (0..4i16).map(move |ry| (rx, ry))).collect();
        let base = std::sync::Mutex::new((it, st));
        let hits: u64 = crate::par::Pool::new(16)
            .stack(64 << 20)
            .map_with(
                rooms.len(),
                || {
                    let b = base.lock().expect("the base interpreter");
                    Ok((b.0.clone(), b.1.clone()))
                },
                |(it, st), r| {
                    let (rx, ry) = rooms[r];
                    it.room = Some(celeste_core::room::Room::of((rx, ry)));
                    let mut o = st.clone();
                    for (k, v) in [("x", rx), ("y", ry)] {
                        let n = it.d.num(crate::pico8_num::Pico8Num::from_i16(v));
                        iface::set(&mut o, &[iface::key("room"), iface::key(k)], Value::Num(n))?;
                    }
                    let s = cart::run_one(it, probe, o)?;
                    let num = |name: &str| -> i32 {
                        let Some(Value::Num(n)) = iface::get(&s, &[iface::key(name)]) else { panic!("{name} is not a number") };
                        it.d.as_const(&n).and_then(|v| v.as_i16()).unwrap_or_else(|| panic!("{name} is not a constant integer")) as i32
                    };
                    assert_eq!(
                        num("tfa_bad"),
                        0,
                        "room ({rx},{ry}): the native tile_flag_at disagrees with the cart's loop, first at box {} at ({}, {})",
                        num("tfa_k"),
                        num("tfa_x"),
                        num("tfa_y")
                    );
                    Ok(num("tfa_hits") as u64)
                },
            )
            .expect("every room")
            .into_iter()
            .sum();
        assert!(hits > 0, "some box finds a flagged tile");
    }
}
