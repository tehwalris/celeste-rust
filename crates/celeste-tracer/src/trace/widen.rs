//! The WIDENING TABLE (`celeste_engine::widening::TABLE`) in the traced
//! graph: at the frame's end every entry of the tracer's level becomes graph
//! ops writing what it stores, the containment it owes being the widening's
//! own per-lane error (`SlotErrors`); at the frame's start (`read_inputs`)
//! every entry's slots are read as its `Input` says. The block side
//! (`Rt2::widen_to`) interprets the same table; nothing here may widen what
//! the table does not name.

use anyhow::{anyhow, bail, Result};

use celeste_engine::widening::{range, widen_level, Holds, Lit, Widener, TABLE};
use celeste_engine::widening::{floor_player_window, Entry, Hook, Input, Level, Slot, Stored, Target, FLOOR_HITBOX, PLAYER_HITBOX};

use super::domain::{Domain, Symbolic};
use super::heap::Value;
use super::iface::{self, Path, Step};
use super::name::Name;
use super::state::State;
use crate::transpile::eval::within;
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{NodeId, Op};

/// Write every `Stored::AbsentAsZero` field an object lacks as the number 0
/// (every frame's outcome, widened or not: it is heap shape).
pub fn materialize_absent_fields<D: Domain>(st: &mut State<D>, d: &mut D) -> Result<()> {
    for (ty, f) in celeste_engine::widening::absent_as_zero() {
        for obj in objects_of_type(st, ty) {
            let Some(Value::Table(t)) = iface::get(st, &obj) else { bail!("{}: not a table", iface::show(&obj)) };
            let f = Name::of(f);
            match st.heap.tables[&t].hash.get(&f) {
                None | Some(Value::Nil) => {
                    let zero = Value::Num(d.int(0));
                    st.heap.tables.get_mut(&t).unwrap().hash.insert(f, zero);
                }
                Some(Value::Num(_)) => {}
                Some(other) => bail!("{}.{f} holds {other:?}, not a number", iface::show(&obj)),
            }
        }
    }
    Ok(())
}

/// Objects whose `type` is the global `name` (not a list position: which
/// object is the player changes).
pub fn objects_of_type<D: Domain>(st: &State<D>, name: &str) -> Vec<Path> {
    let Some(Value::Table(want)) = iface::get(st, &[iface::key(name)]) else {
        return Vec::new();
    };
    let Some(Value::Table(objects)) = iface::get(st, &[iface::key("objects")]) else {
        return Vec::new();
    };
    let n = st.heap.tables[&objects].arr.len();
    let mut out = Vec::new();
    for i in 0..n {
        let base = vec![iface::key("objects"), Step::Idx(i)];
        let mut ty = base.clone();
        ty.push(iface::key("type"));
        if iface::get(st, &ty) == Some(Value::Table(want)) {
            out.push(base);
        }
    }
    out
}

pub fn field(base: &Path, names: &[&str]) -> Path {
    let mut p = base.clone();
    for n in names {
        p.push(iface::key(n));
    }
    p
}

/// Entry `e`'s slots in `st`: per instance, the path of each slot in the
/// entry's slot order.
pub fn entry_paths<D: Domain>(st: &State<D>, e: &Entry) -> Vec<Vec<Path>> {
    let bases = match e.target {
        Target::Objects(ty) => objects_of_type(st, ty),
        Target::Globals => vec![Vec::new()],
    };
    bases.iter().map(|b| e.slots.iter().map(|s| field(b, s.field)).collect()).collect()
}

/// The slots of `st` that `level`'s entries name and `pred` picks (present
/// ones; an optional slot may be absent), entry by entry.
pub fn slots_where<D: Domain>(st: &State<D>, level: Level, pred: impl Fn(&Slot) -> bool) -> Vec<Path> {
    let mut out = Vec::new();
    for e in level.entries() {
        for paths in entry_paths(st, e) {
            for (s, p) in e.slots.iter().zip(paths) {
                if pred(s) && iface::get(st, &p).is_some() {
                    out.push(p);
                }
            }
        }
    }
    out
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

/// What the output widenings OWE: per widened slot, the condition that the
/// replaced value was inside what it wrote; a lane where one fails declines.
pub type SlotErrors = Vec<(Path, NodeId)>;

fn owe<A: GraphArith>(errs: &mut SlotErrors, d: &mut Symbolic<A>, p: &Path, holds: NodeId) {
    let e = d.not(&holds);
    errs.push((p.clone(), e));
}

/// A state between the two steps of a split frame (`__phase` holds a table).
pub fn mid_frame<D: Domain>(st: &State<D>) -> bool {
    st.global("__phase").is_some()
}

/// Apply the tracer's level's entries (`TABLE`, in order) to `st` at the
/// frame's end (`widening::widen_level`, the block side's interpreter): each
/// slot written as its entry stores it, the containment it owes returned per
/// slot. `AbsentAsZero` is `materialize_absent_fields`'.
pub fn widen<A: GraphArith>(st: &mut State<Symbolic<A>>, d: &mut Symbolic<A>) -> Result<SlotErrors> {
    let (level, mid) = (d.level, mid_frame(st));
    let mut out = Out { st, d, errs: SlotErrors::new(), mid };
    widen_level(&mut out, level)?;
    Ok(out.errs)
}

/// The tracer as `widen_level`'s target: a slot is a path of the state, a
/// value the tracer's, what a widening owes the node of its per-lane
/// condition (`SlotErrors`).
struct Out<'a, A: GraphArith> {
    st: &'a mut State<Symbolic<A>>,
    d: &'a mut Symbolic<A>,
    errs: SlotErrors,
    /// Mid split frame (`mid_frame`).
    mid: bool,
}

impl<A: GraphArith> Out<'_, A> {
    fn num(&self, ei: usize, p: &Path) -> Result<NodeId> {
        match iface::get(self.st, p) {
            Some(Value::Num(n)) => Ok(n),
            _ => bail!("{}: not a number (widening {:?})", iface::show(p), TABLE[ei].name),
        }
    }
}

impl<A: GraphArith> Widener for Out<'_, A> {
    type Instance = Path;
    type Place = Path;
    type Val = Value<Symbolic<A>>;
    type N = A;

    fn instances(&mut self, ei: usize) -> Result<Vec<Path>> {
        Ok(match TABLE[ei].target {
            Target::Objects(ty) => objects_of_type(self.st, ty),
            Target::Globals => vec![Vec::new()],
        })
    }
    fn slot(&mut self, ei: usize, at: &Path, k: usize) -> Result<Option<Path>> {
        let p = field(at, TABLE[ei].slots[k].field);
        Ok(iface::get(self.st, &p).is_some().then_some(p))
    }
    fn write(&mut self, p: &Path, v: Value<Symbolic<A>>) -> Result<()> {
        iface::set(self.st, p, v)
    }
    fn check(&mut self, ei: usize, p: &Path, holds: Holds) -> Result<()> {
        match holds {
            Holds::Number | Holds::NumberOrUnknown => self.num(ei, p).map(|_| ()),
            Holds::Boolean => match iface::get(self.st, p) {
                Some(Value::Bool(_)) => Ok(()),
                _ => bail!("{}: not a boolean (widening {:?})", iface::show(p), TABLE[ei].name),
            },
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
    fn at_least(&mut self, ei: usize, p: &Path, m: A) -> Result<Value<Symbolic<A>>> {
        let v = self.num(ei, p)?;
        let m = self.d.num(m);
        Ok(Value::Num(self.d.fun2(super::domain::Fun2::Max, &v, &m)?))
    }
    fn owe_inside(&mut self, ei: usize, p: &Path, lo: A, hi: A) -> Result<()> {
        let v = self.num(ei, p)?;
        if let Some(h) = contain(self.d, v, (lo, hi)) {
            owe(&mut self.errs, self.d, p, h);
        }
        Ok(())
    }
    /// The centre a shape's constant: the band a literal.
    fn band(&mut self, ei: usize, k: usize, at: &Path, p: &Path, r: A) -> Result<Value<Symbolic<A>>> {
        let Stored::Band { around, .. } = TABLE[ei].slots[k].stored else { bail!("widening {:?}: slot {k} is not a band", TABLE[ei].name) };
        let sp = field(at, &[around]);
        let Some(Value::Num(centre)) = iface::get(self.st, &sp) else { bail!("{}: not a number", iface::show(&sp)) };
        let Some(c) = self.d.as_const(&centre) else { bail!("{}: not a constant", iface::show(&sp)) };
        // As the block side: `s - radius`, `s + radius` in the arithmetic.
        let (Some(lo), Some(hi)) = (A::sub(c, r), A::add(c, r)) else { bail!("{}: the band {c:?} +- {r:?} leaves {}", iface::show(p), A::RANGE_NOTE) };
        self.owe_inside(ei, p, lo, hi)?;
        Ok(self.value(Lit::Ival(lo, hi)))
    }
    fn exact(&mut self, ei: usize, p: &Path) -> Result<bool> {
        let v = self.num(ei, p)?;
        Ok(!self.d.is_interval(&v))
    }
    fn owe_width(&mut self, ei: usize, p: &Path, period: A) -> Result<()> {
        let v = self.num(ei, p)?;
        let g = &mut self.d.graph;
        let (lo, hi) = (g.fold(Op::Lo, vec![v]), g.fold(Op::Hi, vec![v]));
        let width = g.fold(Op::Sub, vec![hi, lo]);
        let k = A::lit(period);
        let full_period = g.leaf(Op::Const(k, k));
        let full = g.fold(Op::Ge, vec![width, full_period]);
        owe(&mut self.errs, self.d, p, full);
        Ok(())
    }
    fn near_floors(&mut self, ei: usize) -> Result<()> {
        widen_near_floors(self.st, self.d, &TABLE[ei], &mut self.errs, self.mid)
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
    if within(&d.graph, v, lo, hi) {
        return None;
    }
    Some(bounds_inside(d, v, lo, hi))
}

/// THE INPUT SIDE: every entry of `level` read as its slots' `Input` says,
/// in table order, before the frame reads anything: by the kernels, and so
/// by the reference engine at a level (`Domain::read_both_ways` ..).
pub fn read_inputs<D: Domain>(st: &mut State<D>, d: &mut D, level: Level) -> Result<()> {
    read_entries(st, d, level, |_| true)
}

/// `read_inputs` of the entries `keep` picks.
pub fn read_entries<D: Domain>(st: &mut State<D>, d: &mut D, level: Level, keep: impl Fn(&Entry) -> bool) -> Result<()> {
    let mid = mid_frame(st);
    // A near level reads an absent countdown as the unknown number too: the
    // absent field is 0 (`Stored::AbsentAsZero`), which the unknown holds.
    // Mid split frame the countdowns stay as the first step left them.
    if level.floors_near && !mid {
        materialize_absent_fields(st, d)?;
    }
    for e in level.entries().filter(|e| keep(e)) {
        match e.hook {
            Some(Hook::NearFloor) => read_near_floors(st, d, e, mid)?,
            None => {
                for paths in entry_paths(st, e) {
                    for (s, p) in e.slots.iter().zip(&paths) {
                        read_slot(st, d, e, s, p)?;
                    }
                }
            }
        }
    }
    Ok(())
}

fn read_slot<D: Domain>(st: &mut State<D>, d: &mut D, e: &Entry, s: &Slot, p: &Path) -> Result<()> {
    let what = |kind: &str| anyhow::anyhow!("{}: not a {kind} (widening {:?})", iface::show(p), e.name);
    let new = match (s.input, iface::get(st, p)) {
        (Input::Stored, _) => return Ok(()),
        (Input::Hook, _) => bail!("{}: widening {:?} reads it in a hook it does not have", iface::show(p), e.name),
        (_, None) if s.optional => return Ok(()),
        (Input::BothWays, Some(Value::Bool(_))) => Value::Bool(d.read_both_ways(s.field.last().expect("a field"))?),
        (Input::Atom, Some(Value::Bool(_))) => Value::Bool(d.read_atom()?),
        (Input::BothWays | Input::Atom, _) => return Err(what("boolean")),
        (Input::Unknown, Some(Value::Num(_))) => Value::Num(d.read_unknown(matches!(s.stored, Stored::UnknownNum { countdown: true }))),
        (Input::Literal, Some(Value::Num(v))) => {
            let Stored::Range { lo, hi, .. } = s.stored else { bail!("{}: a literal input reads a range", iface::show(p)) };
            let (lo, hi) = range::<D::A>(lo, hi);
            Value::Num(d.read_literal(&v, lo, hi).map_err(|err| err.context(format!("{} (widening {:?})", iface::show(p), e.name)))?)
        }
        (Input::Unknown | Input::Literal, _) => return Err(what("number")),
    };
    iface::set(st, p, new)
}

/// An object's `(x, y)`: constants, floors and springs never move.
fn position<A: GraphArith>(st: &State<Symbolic<A>>, d: &Symbolic<A>, obj: &Path) -> Result<(A, A)> {
    let get = |f: &str| -> Result<A> {
        let p = field(obj, &[f]);
        match iface::get(st, &p) {
            Some(Value::Num(v)) => d.as_const(&v).ok_or_else(|| anyhow::anyhow!("{}: not a constant", iface::show(&p))),
            _ => bail!("{}: not a number", iface::show(&p)),
        }
    };
    Ok((get("x")?, get("y")?))
}

/// The slots a hook stores as an interval on some lanes and exact on others
/// (a near floor's `state`): an interval column in every outcome.
pub fn near_floor_states<A: GraphArith>(st: &State<Symbolic<A>>, level: Level) -> Vec<Path> {
    level.entries().filter(|e| e.hook == Some(Hook::NearFloor)).flat_map(|e| entry_paths(st, e)).map(|paths| paths[0].clone()).collect()
}

/// `Hook::NearFloor`, INPUT: a floor's `state` as stored, read by cases
/// (`Domain::read_by_cases`), `collideable` DERIVED as `state ~= 2`
/// (the cart keeps them in step; an independent unknown `collideable` would
/// admit players inside solid floors). Mid split frame a lane may hold an
/// unknown `collideable`: the cell where the lane knows it, else a fork of
/// both values (`Domain::read_known_else_both`).
fn read_near_floors<D: Domain>(st: &mut State<D>, d: &mut D, e: &Entry, mid: bool) -> Result<()> {
    use super::domain::Cmp;
    let two = if mid { None } else { Some(d.int(2)) };
    for paths in entry_paths(st, e) {
        let [ps, pc] = &paths[..] else { bail!("the near floors' entry has two slots") };
        match &two {
            None => {
                let Some(Value::Bool(c)) = iface::get(st, pc) else { bail!("{}: not a boolean", iface::show(pc)) };
                let v = d.read_known_else_both(&c, &format!("{} unknown", iface::show(pc)))?;
                iface::set(st, pc, Value::Bool(v))?;
            }
            Some(two) => {
                let Some(Value::Num(state)) = iface::get(st, ps) else { bail!("{}: not a number", iface::show(ps)) };
                let state = d.read_by_cases(&state)?;
                let hidden = d.compare(Cmp::Eq, &state, two)?;
                let solid = d.not(&hidden);
                iface::set(st, ps, Value::Num(state))?;
                iface::set(st, pc, Value::Bool(solid))?;
            }
        }
    }
    Ok(())
}

/// How far `player.update` probes a fall floor (`is_solid(ox, oy)`, `ox` in
/// -3..=3, `oy` in 0..=1), as offsets to the overlap window's ends.
pub const PLAYER_PROBE: [(i16, i16); 2] = [(-3, 3), (-1, 0)];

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
fn widen_near_floors<A: GraphArith>(st: &mut State<Symbolic<A>>, d: &mut Symbolic<A>, e: &Entry, errs: &mut SlotErrors, mid: bool) -> Result<()> {
    use super::domain::Cmp;
    // The hitboxes `floor_player_window` assumes, checked on the state.
    let hitbox = |st: &State<Symbolic<A>>, d: &Symbolic<A>, obj: &Path, want: [i16; 4]| -> Result<()> {
        for (f, w) in ["x", "y", "w", "h"].iter().zip(want) {
            let p = field(obj, &["hitbox", f]);
            let got = match iface::get(st, &p) {
                Some(Value::Num(v)) => d.as_const(&v),
                _ => None,
            };
            anyhow::ensure!(got == Some(A::from_i16(w)), "{}: {got:?}, the near widening assumes {w}", iface::show(&p));
        }
        Ok(())
    };
    let mut players = Vec::new();
    for obj in objects_of_type(st, super::game::PLAYER) {
        hitbox(st, d, &obj, PLAYER_HITBOX)?;
        let coord = |f: &str| -> Result<NodeId> {
            let p = field(&obj, &[f]);
            match iface::get(st, &p) {
                Some(Value::Num(v)) => Ok(v),
                _ => bail!("{}: not a number", iface::show(&p)),
            }
        };
        players.push((coord("x")?, coord("y")?));
    }
    let Stored::Range { lo: slo, hi: shi, .. } = e.slots[0].stored else { bail!("the near floors' `state` stores a range") };
    let Target::Objects(ty) = e.target else { bail!("the near floors are objects") };
    for (obj, paths) in objects_of_type(st, ty).into_iter().zip(entry_paths(st, e)) {
        let [ps, pc] = &paths[..] else { bail!("the near floors' entry has two slots") };
        hitbox(st, d, &obj, FLOOR_HITBOX)?;
        let at = position(st, d, &obj)?;
        let [(xlo, xhi), (ylo, yhi)] = floor_player_window(at).ok_or_else(|| anyhow!("{}: a fall floor at {at:?}: its window leaves the arithmetic's range", iface::show(&obj)))?;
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
                let shift = |v: A, by: i16| A::add(v, A::from_i16(by)).ok_or_else(|| anyhow!("{}: the probe window {v:?} + {by} leaves the arithmetic's range", iface::show(&obj)));
                let x = inside(d, px, shift(xlo, dxlo)?, shift(xhi, dxhi)?)?;
                let y = inside(d, py, shift(ylo, dylo)?, shift(yhi, dyhi)?)?;
                let both = d.and(&x, &y);
                probe = d.or(&probe, &both);
            }
        }
        let Some(Value::Num(state)) = iface::get(st, ps) else { bail!("{}: not a number", iface::show(ps)) };
        if let Some(holds) = contain(d, state, range::<A>(slo, shi)) {
            let held = d.or(&overlap, &holds);
            owe(errs, d, ps, held);
        }
        // Overlapped: hidden, owed as `collideable` false, which carries
        // `state` 2 too. Do not owe `state == 2` separately: a shaking floor's
        // `sel(delay - 1 <= 0, 2, 1)` is undecided and would decline the lane.
        let apart = d.not(&overlap);
        let two = d.int(2);
        let range = ival(d, slo, shi);
        let state = d.sel_num(&overlap, &two, &range);
        iface::set(st, ps, Value::Num(state))?;
        let Some(Value::Bool(coll)) = iface::get(st, pc) else { bail!("{}: not a boolean", iface::show(pc)) };
        // Owed at the frame's END only: mid-frame the shaking floor's
        // `delay - 1 <= 0` is not split yet and would decline valid lanes.
        if !mid {
            let passable = d.not(&coll);
            let held = d.or(&apart, &passable);
            owe(errs, d, pc, held);
        }
        let (unknown, absent) = (d.unknown_bool_output(), d.boolean(false));
        // Mid-frame, in the probe window: the computed `collideable`, kept.
        let unread = if mid { d.sel_bool(&probe, &coll, &unknown) } else { unknown };
        let coll = d.sel_bool(&overlap, &absent, &unread);
        iface::set(st, pc, Value::Bool(coll))?;
    }
    Ok(())
}
