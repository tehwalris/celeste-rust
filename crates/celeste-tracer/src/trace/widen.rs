//! The WIDENING TABLE (`celeste_engine::widening::TABLE`) in the traced
//! graph: at the frame's end every entry of the tracer's level becomes graph
//! ops writing what it stores, the containment it owes being the widening's
//! own per-lane error (`SlotErrors`); at the frame's start (`read_inputs`)
//! every entry's slots are read as its `Input` says. The block side
//! (`Rt2::widen_to`) interprets the same table; nothing here may widen what
//! the table does not name.

use anyhow::{anyhow, bail, ensure, Result};

use celeste_engine::runtime2::Rt2;
use celeste_engine::widening::{range, widen_level, Holds, Lit, Widener, TABLE};
use celeste_engine::widening::{floor_player_window, Entry, Hook, Input, Level, Slot, Stored, FLOOR_HITBOX, PLAYER_HITBOX};

use super::block::Slots;
use super::domain::{Domain, Symbolic};
use super::heap::Value;
use super::name::Name;
use super::state::State;
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{NodeId, Op};

/// Write every `Stored::AbsentAsZero` field an object lacks as `zero` makes
/// it: the number 0, in every frame's outcome, widened or not (it is heap
/// shape).
pub fn materialize_absent_fields<D: Domain>(st: &mut State<D>, d: &mut D, zero: impl Fn(&mut D) -> D::Num) -> Result<()> {
    for (ty, f) in celeste_engine::widening::absent_as_zero() {
        let f = Name::of(f);
        for t in st.objects_of_type(ty) {
            match st.heap.tables[&t].hash.get(&f) {
                None | Some(Value::Nil) => {
                    let zero = Value::Num(zero(d));
                    st.heap.tables.get_mut(&t).expect("a live table").hash.insert(f, zero);
                }
                Some(Value::Num(_)) => {}
                Some(other) => bail!("a {ty}'s {f} holds {other:?}, not a number"),
            }
        }
    }
    Ok(())
}

/// Does a slot store something other than one value per state (so it is
/// never a compile-time constant of a shape, whatever a trace computes)?
pub fn stores_widened(s: &Slot) -> bool {
    !matches!(s.stored, Stored::Num(_) | Stored::Bool(_) | Stored::AtLeast(_) | Stored::FullPeriod(_) | Stored::AbsentAsZero)
}

/// Is a slot an INTERVAL input cell (a number slot holding an interval, a
/// boolean slot a lane may hold unknown), read as stored?
pub fn interval_input(s: &Slot) -> bool {
    matches!(s.input, Input::Stored | Input::Literal | Input::Hook)
        && matches!(s.stored, Stored::Range { .. } | Stored::Band { .. } | Stored::Phase { .. } | Stored::UnknownBool)
}

/// A table RANGE `[lo, hi]` (raw 16.16) as one graph literal, as the block
/// side stores it (`widening::range`: `REM` is half-open).
fn ival<A: GraphArith>(d: &mut Symbolic<A>, lo: i32, hi: i32) -> NodeId {
    let (lo, hi) = range::<A>(lo, hi);
    d.graph.leaf(Op::Const(A::lit(lo), A::lit(hi)))
}

/// What the output widenings OWE: per widened slot (its cell), the condition
/// that the replaced value was inside what it wrote; a lane where one fails
/// declines.
pub type SlotErrors = Vec<(u32, NodeId)>;

/// A state between the two steps of a split frame (`__phase` holds a table).
pub fn mid_frame<D: Domain>(st: &State<D>) -> bool {
    st.global("__phase").is_some()
}

/// Apply the tracer's level's entries (`TABLE`, in order) to `st` at the
/// frame's end (`widening::widen_level`, the block side's interpreter): each
/// slot written as its entry stores it, the containment it owes returned per
/// slot. `AbsentAsZero` is `materialize_absent_fields`'.
pub fn widen<A: GraphArith>(st: &mut State<Symbolic<A>>, slots: &Slots<A>, d: &mut Symbolic<A>) -> Result<SlotErrors> {
    let (level, mid) = (d.level, mid_frame(st));
    let mut out = Out { st, slots, d, errs: SlotErrors::new(), mid };
    widen_level(&mut out, level)?;
    Ok(out.errs)
}

/// The tracer as `widen_level`'s target: a value is the tracer's, what a
/// widening owes the node of its per-lane condition (`SlotErrors`).
struct Out<'a, A: GraphArith> {
    st: &'a mut State<Symbolic<A>>,
    slots: &'a Slots<'a, A>,
    d: &'a mut Symbolic<A>,
    errs: SlotErrors,
    /// Mid split frame (`mid_frame`).
    mid: bool,
}

impl<A: GraphArith> Out<'_, A> {
    fn num(&self, c: u32) -> Result<NodeId> {
        self.slots.num(self.st, c)
    }

    fn owe(&mut self, c: u32, holds: NodeId) {
        let e = self.d.not(&holds);
        self.errs.push((c, e));
    }
}

impl<A: GraphArith> Widener for Out<'_, A> {
    type Val = Value<Symbolic<A>>;
    type N = A;

    fn block(&self) -> &Rt2<A> {
        self.slots.block
    }
    fn write(&mut self, c: u32, v: Value<Symbolic<A>>) {
        self.slots.set(self.st, c, v);
    }
    fn check(&mut self, _: usize, c: u32, holds: Holds) -> Result<()> {
        match holds {
            Holds::Number | Holds::NumberOrUnknown => self.num(c).map(drop),
            Holds::Boolean => self.slots.boolean(self.st, c).map(drop),
        }
    }
    fn value(&mut self, v: Lit<A>) -> Value<Symbolic<A>> {
        match v {
            Lit::Ival(lo, hi) => Value::Num(self.d.graph.leaf(Op::Const(A::lit(lo), A::lit(hi)))),
            Lit::Num(n) => Value::Num(self.d.num(n)),
            Lit::Bool(b) => Value::Bool(self.d.boolean(b)),
            Lit::UnknownNum { countdown } => Value::Num(self.d.unknown_num(countdown)),
            Lit::UnknownBool => Value::Bool(self.d.unknown_bool_output()),
        }
    }
    fn at_least(&mut self, _: usize, c: u32, m: A) -> Result<Value<Symbolic<A>>> {
        let v = self.num(c)?;
        let m = self.d.num(m);
        Ok(Value::Num(self.d.arith(super::domain::Arith::Max, &v, &m)?))
    }
    fn owe_inside(&mut self, _: usize, c: u32, lo: A, hi: A) -> Result<()> {
        let v = self.num(c)?;
        if let Some(h) = contain(self.d, v, (lo, hi)) {
            self.owe(c, h);
        }
        Ok(())
    }
    /// The centre a shape's constant: the band a literal.
    fn band(&mut self, ei: usize, c: u32, around: u32, r: A) -> Result<Value<Symbolic<A>>> {
        let s = constant(self.st, self.slots, self.d, around)?;
        // As the block side: `s - radius`, `s + radius` in the arithmetic.
        let (Some(lo), Some(hi)) = (A::sub(s, r), A::add(s, r)) else { bail!("{}: the band {s:?} +- {r:?} leaves {}", self.slots.name(c), A::RANGE_NOTE) };
        self.owe_inside(ei, c, lo, hi)?;
        Ok(self.value(Lit::Ival(lo, hi)))
    }
    fn exact(&mut self, _: usize, c: u32) -> Result<bool> {
        let v = self.num(c)?;
        Ok(!self.d.is_interval(&v))
    }
    fn owe_width(&mut self, _: usize, c: u32, period: A) -> Result<()> {
        let v = self.num(c)?;
        let g = &mut self.d.graph;
        let (lo, hi) = (g.fold(Op::Lo, vec![v]), g.fold(Op::Hi, vec![v]));
        let width = g.fold(Op::Sub, vec![hi, lo]);
        let k = A::lit(period);
        let full_period = g.leaf(Op::Const(k, k));
        let full = g.fold(Op::Ge, vec![width, full_period]);
        self.owe(c, full);
        Ok(())
    }
    fn near_floors(&mut self, ei: usize) -> Result<()> {
        self.widen_near_floors(ei)
    }
}

fn bounds_inside<A: GraphArith>(d: &mut Symbolic<A>, v: NodeId, lo: A, hi: A) -> NodeId {
    let (lo, hi) = (A::lit(lo), A::lit(hi));
    let (klo, khi) = (d.graph.leaf(Op::Const(lo, lo)), d.graph.leaf(Op::Const(hi, hi)));
    let (vlo, vhi) = (d.graph.fold(Op::Lo, vec![v]), d.graph.fold(Op::Hi, vec![v]));
    let above = d.graph.fold(Op::Ge, vec![vlo, klo]);
    let below = d.graph.fold(Op::Le, vec![vhi, khi]);
    d.graph.fold(Op::And, vec![above, below])
}

/// `v` in `[lo, hi]`: `None` if proved statically (`within`), else the
/// per-lane condition.
fn contain<A: GraphArith>(d: &mut Symbolic<A>, v: NodeId, (lo, hi): (A, A)) -> Option<NodeId> {
    if d.within(v, lo, hi) {
        return None;
    }
    Some(bounds_inside(d, v, lo, hi))
}

/// THE INPUT SIDE: every entry of `level` read as its slots' `Input` says,
/// in table order, before the frame reads anything: by the kernels, and so
/// by the reference engine at a level (`Domain::read_unknown` ..).
pub fn read_inputs<D: Domain>(st: &mut State<D>, slots: &Slots<D::A>, d: &mut D, level: Level) -> Result<()> {
    read_entries(st, slots, d, level, |_| true)
}

/// `read_inputs` of the entries `keep` picks.
pub fn read_entries<D: Domain>(st: &mut State<D>, slots: &Slots<D::A>, d: &mut D, level: Level, keep: impl Fn(&Entry) -> bool) -> Result<()> {
    let mid = mid_frame(st);
    // A near level reads an absent countdown as the unknown number too: the
    // absent field is 0 (`Stored::AbsentAsZero`), which the unknown holds.
    // Mid split frame the countdowns stay as the first step left them.
    if level.floors_near && !mid {
        materialize_absent_fields(st, d, |d| d.read_unknown(true))?;
    }
    for (ei, e) in level.entries().filter(|(_, e)| keep(e)) {
        match e.hook {
            Some(Hook::NearFloor) => read_near_floors(st, slots, d, ei, mid)?,
            None => {
                for (s, c) in slots.block.entry_cells(ei).iter().flat_map(|(_, cells)| e.slots.iter().zip(cells)) {
                    match c {
                        Some(c) => read_slot(st, slots, d, s, *c).map_err(|err| err.context(format!("widening {:?}", e.name)))?,
                        None => ensure!(s.optional || s.input == Input::Stored, "widening {:?}: no `{}`", e.name, s.field.join(".")),
                    }
                }
            }
        }
    }
    Ok(())
}

fn read_slot<D: Domain>(st: &mut State<D>, slots: &Slots<D::A>, d: &mut D, s: &Slot, c: u32) -> Result<()> {
    let new = match s.input {
        Input::Stored => return Ok(()),
        Input::Hook => bail!("{}: read in a hook its widening does not have", slots.name(c)),
        Input::BothWays => slots.boolean(st, c).map(|_| Value::Bool(d.unknown_bool()))?,
        Input::Atom => slots.boolean(st, c).map(|_| Value::Bool(d.undecided_atom()))?,
        Input::Unknown => slots.num(st, c).map(|_| Value::Num(d.read_unknown(matches!(s.stored, Stored::UnknownNum { countdown: true }))))?,
        Input::Literal => {
            let Stored::Range { lo, hi, .. } = s.stored else { bail!("{}: a literal input reads a range", slots.name(c)) };
            let (lo, hi) = range::<D::A>(lo, hi);
            Value::Num(d.read_literal(&slots.num(st, c)?, lo, hi).map_err(|err| err.context(slots.name(c)))?)
        }
    };
    slots.set(st, c, new);
    Ok(())
}

/// The shape's constant at cell `c`.
fn constant<A: GraphArith>(st: &State<Symbolic<A>>, slots: &Slots<A>, d: &Symbolic<A>, c: u32) -> Result<A> {
    d.as_const(&slots.num(st, c)?).ok_or_else(|| anyhow!("{}: not a constant", slots.name(c)))
}

/// `Hook::NearFloor`, INPUT: a floor's `state` as stored, read by cases
/// (`Domain::read_by_cases`), `collideable` DERIVED as `state ~= 2`
/// (the cart keeps them in step; an independent unknown `collideable` would
/// admit players inside solid floors). Mid split frame a lane may hold an
/// unknown `collideable`: the cell where the lane knows it, else a fork of
/// both values (`Domain::read_known_else_both`).
fn read_near_floors<D: Domain>(st: &mut State<D>, slots: &Slots<D::A>, d: &mut D, ei: usize, mid: bool) -> Result<()> {
    let two = if mid { None } else { Some(d.int(2)) };
    for (_, cells) in slots.block.entry_cells(ei) {
        let [Some(cs), Some(cc)] = cells[..] else { bail!("a fall floor without `state` and `collideable`") };
        match &two {
            None => {
                let v = d.read_known_else_both(&slots.boolean(st, cc)?)?;
                slots.set(st, cc, Value::Bool(v));
            }
            Some(two) => {
                let state = d.read_by_cases(&slots.num(st, cs)?)?;
                let hidden = d.compare(super::domain::Cmp::Eq, &state, two)?;
                let solid = d.not(&hidden);
                slots.set(st, cs, Value::Num(state));
                slots.set(st, cc, Value::Bool(solid));
            }
        }
    }
    Ok(())
}

/// How far `player.update` probes a fall floor (`is_solid(ox, oy)`, `ox` in
/// -3..=3, `oy` in 0..=1), as offsets to the overlap window's ends.
pub const PLAYER_PROBE: [(i16, i16); 2] = [(-3, 3), (-1, 0)];

impl<A: GraphArith> Out<'_, A> {
    /// The hitbox `floor_player_window` assumes, checked on the state.
    fn check_hitbox(&self, obj: u32, want: [i16; 4]) -> Result<()> {
        for (f, w) in ["x", "y", "w", "h"].into_iter().zip(want) {
            let c = self.slots.below(obj, &["hitbox", f])?;
            let got = constant(self.st, self.slots, self.d, c)?;
            ensure!(got == A::from_i16(w), "{}: {got:?}, the near widening assumes {w}", self.slots.name(c));
        }
        Ok(())
    }

    /// `Hook::NearFloor`, OUTPUT: every fall floor stores its slots (`state` the
    /// range, `collideable` unknown), EXCEPT where the player overlaps it;
    /// countdowns are widened regardless (unread while inside). An overlapped
    /// floor stores the CART'S INVARIANT (hidden: `state` 2, `collideable`
    /// false, the player cannot be inside a solid floor), with the computed
    /// value owed (storing the computed value makes the split resolve every
    /// floor the player MIGHT overlap: 30x the outcomes). Mid split frame (`mid`),
    /// `collideable` also stays computed in the `PLAYER_PROBE` window: widening
    /// there would let the second step reach states the unsplit frame does not.
    /// `Rt2::widen_to` agrees.
    fn widen_near_floors(&mut self, ei: usize) -> Result<()> {
        use super::domain::Cmp;
        let (slots, mid) = (self.slots, self.mid);
        let mut players = Vec::new();
        for obj in slots.block.player_objects() {
            self.check_hitbox(obj, PLAYER_HITBOX)?;
            players.push((self.num(slots.below(obj, &["x"])?)?, self.num(slots.below(obj, &["y"])?)?));
        }
        let Stored::Range { lo: slo, hi: shi, .. } = TABLE[ei].slots[0].stored else { bail!("the near floors' `state` stores a range") };
        for (obj, cells) in slots.block.entry_cells(ei) {
            let (Some(obj), &[Some(cs), Some(cc)]) = (obj, &cells[..]) else { bail!("a fall floor without `state` and `collideable`") };
            self.check_hitbox(obj, FLOOR_HITBOX)?;
            // (Constants: floors never move.)
            let pos = |f: &str| constant(self.st, slots, self.d, slots.below(obj, &[f])?);
            let at = (pos("x")?, pos("y")?);
            let left = |what: String| anyhow!("{}: {what} leaves the arithmetic's range", slots.name(obj));
            let [(xlo, xhi), (ylo, yhi)] = floor_player_window(at).ok_or_else(|| left(format!("the window of a fall floor at {at:?}")))?;
            let d = &mut *self.d;
            // `lo < v < hi` for every value a lane may hold (straddling is no
            // overlap, the safe side), as `widening::player_overlaps_floor`.
            let inside = |d: &mut Symbolic<A>, v: NodeId, lo: A, hi: A| -> Result<NodeId> {
                let (a, b) = if d.is_interval(&v) { (d.graph.fold(Op::Lo, vec![v]), d.graph.fold(Op::Hi, vec![v])) } else { (v, v) };
                let (klo, khi) = (d.num(lo), d.num(hi));
                let above = d.compare(Cmp::Gt, &a, &klo)?;
                let below = d.compare(Cmp::Lt, &b, &khi)?;
                Ok(d.and(&above, &below))
            };
            let mut overlap = d.boolean(false);
            // Where the player's update may read the floor (mid-frame only).
            let mut probe = d.boolean(false);
            for &(px, py) in &players {
                let x = inside(d, px, xlo, xhi)?;
                let y = inside(d, py, ylo, yhi)?;
                let both = d.and(&x, &y);
                overlap = d.or(&overlap, &both);
                if mid {
                    let [(dxlo, dxhi), (dylo, dyhi)] = PLAYER_PROBE;
                    let shift = |v: A, by: i16| A::add(v, A::from_i16(by)).ok_or_else(|| left(format!("the probe window {v:?} + {by}")));
                    let x = inside(d, px, shift(xlo, dxlo)?, shift(xhi, dxhi)?)?;
                    let y = inside(d, py, shift(ylo, dylo)?, shift(yhi, dyhi)?)?;
                    let both = d.and(&x, &y);
                    probe = d.or(&probe, &both);
                }
            }
            let state = slots.num(self.st, cs)?;
            if let Some(holds) = contain(self.d, state, range::<A>(slo, shi)) {
                let held = self.d.or(&overlap, &holds);
                self.owe(cs, held);
            }
            // Overlapped: hidden, owed as `collideable` false, which carries
            // `state` 2 too. Do not owe `state == 2` separately: a shaking floor's
            // `sel(delay - 1 <= 0, 2, 1)` is undecided and would decline the lane.
            let apart = self.d.not(&overlap);
            let two = self.d.int(2);
            let range = ival(self.d, slo, shi);
            let state = self.d.sel_num(&overlap, &two, &range);
            slots.set(self.st, cs, Value::Num(state));
            let coll = slots.boolean(self.st, cc)?;
            // Owed at the frame's END only: mid-frame the shaking floor's
            // `delay - 1 <= 0` is not split yet and would decline valid lanes.
            if !mid {
                let passable = self.d.not(&coll);
                let held = self.d.or(&apart, &passable);
                self.owe(cc, held);
            }
            let (unknown, absent) = (self.d.unknown_bool_output(), self.d.boolean(false));
            // Mid-frame, in the probe window: the computed `collideable`, kept.
            let unread = if mid { self.d.sel_bool(&probe, &coll, &unknown) } else { unknown };
            let coll = self.d.sel_bool(&overlap, &absent, &unread);
            slots.set(self.st, cc, Value::Bool(coll));
        }
        Ok(())
    }
}
