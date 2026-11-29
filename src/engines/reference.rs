//! THE REFERENCE ENGINE: the tracer's interpreter over `RefDomain` as a
//! frame step on blocks. One lane in, every fork leaf out as a keyed one-row
//! block, so a reference successor keys like a kernel row. Slow by design.
//! `run_frame_all` enumerates the fork tree depth-first by re-execution (run
//! to a leaf, record it, `cursor.advance()`, re-run): the cursor is the only
//! state carried across reruns, the input cloned per path. A lane becomes a
//! state, and a leaf a block, through the one converter (`trace::block`).

use anyhow::{bail, ensure, Result};
use celeste_core::arith::Arithmetic;
use celeste_engine::runtime2::{Rt2, AV};
use full_moon::ast;

use crate::abstraction::Level;
use crate::search::rem::{Capture, Pair, Rem};
use crate::trace::block::{self, fn_info_of, FnInfo};
use crate::trace::game::{BUTTONS, PLAYER, PLAYER_SPAWN};
use crate::trace::heap::{TableId, Value};
use crate::trace::iface;
use crate::trace::interp::Interp;
use crate::trace::refdomain::{Cursor, RefDomain};
use crate::trace::state::{ArcAxis, State};
use crate::trace::widen::{field, objects_of_type};

/// The reference engine of arithmetic `A`: `ReferenceEngine<Fixed>` is the
/// real game's (16.16), the oracle of the kernels; `ReferenceEngine<Float>`
/// the float tools' (UniversalClassicTas, Celia), the float oracle
/// (plans/float.md).
pub struct ReferenceEngine<A: Arithmetic> {
    it: Interp<'static, RefDomain<A>>,
    /// `__reset_button_states();_update();_draw()`: the buttons are forks.
    body: &'static ast::Ast,
    /// `_update();_draw()` with no reset: the caller has set the buttons.
    body_concrete: &'static ast::Ast,
    /// The post-`_init` state: the room's start, and what a block does not carry.
    base: State<RefDomain<A>>,
    fn_info: FnInfo,
    path_cap: usize,
    /// The level `run_lane` (the engine as a `FrameStep`) reads a row at
    /// (`widen::read_inputs`): `Level::EXACT` unless `at_level`.
    level: Level,
    settings: std::sync::Arc<crate::settings::Settings>,
}

impl<A: Arithmetic> ReferenceEngine<A> {
    /// Parse the cart, run its toplevel and `_init` for the start room of
    /// settings `s`.
    pub fn new(s: &crate::settings::Settings) -> Result<Self> {
        let chunks = crate::trace::cart::Chunks::parse(s)?.leak();
        let body: &'static ast::Ast = Box::leak(Box::new(full_moon::parse(&format!("__reset_button_states()\n{}", crate::trace::cart::FRAME_CODE))?));
        let mut it = Interp::new(RefDomain::new());
        let base = crate::trace::cart::boot(&mut it, chunks, s.room)?;
        let fn_info = fn_info_of(&base)?;
        Ok(ReferenceEngine { it, body, body_concrete: &chunks.frame, base, fn_info, path_cap: 1_000_000, level: Level::EXACT, settings: std::sync::Arc::new(s.clone()) })
    }

    pub fn at_level(mut self, level: Level) -> Self {
        self.level = level;
        self
    }

    /// At most `cap` fork paths a frame, else `TooManyPaths`
    /// (default 1M): a sampled check's bound on one step's time and memory.
    pub fn set_path_cap(&mut self, cap: usize) {
        self.path_cap = cap;
    }

    pub fn start_state(&self) -> &State<RefDomain<A>> {
        &self.base
    }

    /// The start room (`cart::boot` loaded it).
    pub fn room(&self) -> &'static celeste_core::room::Room {
        self.it.room.expect("boot loads the room")
    }

    /// One whole GAME frame of a CONCRETE state under input `byte` (bit 0
    /// left, ... 5 dash): every leaf (it forks only where no input decides,
    /// `rnd`), over the split frame's two steps where it is on.
    pub fn frame_states(&mut self, st: &State<RefDomain<A>>, byte: u8) -> Result<Vec<State<RefDomain<A>>>> {
        let mut out = vec![st.clone()];
        for _ in 0..self.settings.clock().per_frame {
            let mut next = Vec::new();
            for st in &out {
                let mut st = st.clone();
                set_buttons(&mut st, byte)?;
                next.extend(run_frame_all(&mut self.it, self.body_concrete, &st, &|_, _| Ok(()), self.path_cap)?);
            }
            out = next;
        }
        Ok(out)
    }
}

impl<A: Arithmetic> ReferenceEngine<A> {
    /// The room's start as a one-row block, without keys.
    pub fn initial(&self) -> Result<Rt2<A>> {
        to_block(&self.base, self.room())
    }

    /// One CONCRETE frame of row 0 of `row` under input `byte`: every leaf,
    /// keyed. It forks only where no input decides (`rnd`); the row is read
    /// as it is (an unknown boolean as its placeholder), at no level.
    pub fn step(&mut self, row: &Rt2<A>, byte: u8) -> Result<Vec<Rt2<A>>> {
        Ok(self.step_reads(row, byte)?.0)
    }

    /// `step`, and the mask of the buttons it READ (`Interp::button_reads`,
    /// over every fork path). The successors are a function of the row and
    /// of the buttons read alone - the output writes every button `UBool`
    /// (`block::to_rt2`) - so an input that agrees with `byte` on the mask has
    /// the same successors.
    fn step_reads(&mut self, row: &Rt2<A>, byte: u8) -> Result<(Vec<Rt2<A>>, u8)> {
        use celeste_engine::stages::{time, St};
        let mut st = time(St::from_block, || from_block(row, 0, &self.fn_info, &self.base))?;
        let (leaves, mask) = self.under_buttons(&mut st, byte, &|_, _| Ok(()))?;
        let out = self.blocks(&leaves)?;
        time(St::drop_leaves, || drop(leaves));
        time(St::drop_state, || drop(st));
        Ok((out, mask))
    }

    /// One frame of `st` under input `byte`, each path's state first `read`
    /// (`run_frame_all`): every leaf, and the buttons the frame read.
    fn under_buttons(&mut self, st: &mut State<RefDomain<A>>, byte: u8, read: &Reading<'_, A>) -> Result<(Vec<State<RefDomain<A>>>, u8)> {
        let buttons = set_buttons(st, byte)?;
        self.it.button_reads = Some((buttons, 0));
        let leaves = run_frame_all(&mut self.it, self.body_concrete, st, read, self.path_cap);
        let (_, mask) = self.it.button_reads.take().expect("set above");
        Ok((leaves.map_err(|e| e.context(ran_from(st, Some(byte))))?, mask))
    }

    fn blocks(&self, leaves: &[State<RefDomain<A>>]) -> Result<Vec<Rt2<A>>> {
        leaves.iter().map(|l| to_block(l, self.room())).collect()
    }

    /// One whole GAME frame: `step` once, or under the split frame
    /// (`Settings::clock`) its two parts, both under `byte` (the
    /// buttons are the frame's; part a reads none). Every leaf of both.
    pub fn frame(&mut self, row: &Rt2<A>, byte: u8) -> Result<Vec<Rt2<A>>> {
        Ok(self.frame_reads(row, byte)?.0)
    }

    /// `frame`, and the buttons it read (`step_reads`; the union over its
    /// steps and their leaves): every input that agrees with `byte` there
    /// has the same successors, so the concrete search runs one of them.
    pub fn frame_reads(&mut self, row: &Rt2<A>, byte: u8) -> Result<(Vec<Rt2<A>>, u8)> {
        let (mut out, mut mask) = self.step_reads(row, byte)?;
        for _ in 1..self.settings.clock().per_frame {
            let mut next = Vec::new();
            for b in &out {
                let (o, m) = self.step_reads(b, byte)?;
                next.extend(o);
                mask |= m;
            }
            out = next;
        }
        Ok((out, mask))
    }

    /// `step` at an abstract `level` (`rewrite arc-check`): the row read as
    /// the level's kernels read it (`widen::read_inputs`: each widened
    /// boolean both ways, a near floor's `state` per value, a comparison
    /// that reads an unknown number or a straddling range both ways), so the
    /// leaves PROJECTED onto `level` are every successor the level's kernels
    /// can make of the row under `byte`, not only its placeholder's. Also
    /// the buttons read (`step_reads`).
    ///
    /// Two pins, exact for a projected successor, keep the paths few: at a
    /// fruit level the fly fruit's `spd.y` and `rem.y` are 0
    /// (`pin_fly_fruit_motion`), at a near level a floor isolated from the
    /// player is in state 0 (`pin_isolated_floors`).
    pub fn step_at(&mut self, row: &Rt2<A>, byte: u8, level: Level) -> Result<(Vec<Rt2<A>>, u8)> {
        self.step_at_pinned(row, byte, level, true, &|_| true)
    }

    /// `step_at`, the pins (`pin_fly_fruit_motion`, `pin_isolated_floors`)
    /// optional, and only the table's entries `keep` picks read as the
    /// level's (the others as the row holds them): the test compares pinned
    /// and unpinned with the buttons' memory as a route has it.
    fn step_at_pinned(&mut self, row: &Rt2<A>, byte: u8, level: Level, pin: bool, keep: &dyn Fn(&celeste_engine::widening::Entry) -> bool) -> Result<(Vec<Rt2<A>>, u8)> {
        let mut st = from_block(row, 0, &self.fn_info, &self.base)?;
        let pinned_floors = pin && level.floors_near && pin_isolated_floors(&mut st)?;
        let fruit = pin && level.fruit;
        // The fruit's pin after the reading, which reads the literal ranges.
        let read = |st: &mut State<RefDomain<A>>, d: &mut RefDomain<A>| -> Result<()> {
            crate::trace::widen::read_entries(st, d, level, keep)?;
            if fruit {
                pin_fly_fruit_motion(st)?;
            }
            Ok(())
        };
        let (leaves, mask) = self.under_buttons(&mut st, byte, &read)?;
        if pinned_floors {
            // What the floors' pin assumes: no player went far this frame.
            let before = players(&st)?;
            for leaf in &leaves {
                for (x, y) in players(leaf)? {
                    ensure!(
                        before.iter().any(|&(bx, by)| within::<A>(x, bx, PLAYER_STEP) && within::<A>(y, by, PLAYER_STEP)),
                        "pinned floors: a player at ({x:?}, {y:?}) is more than {PLAYER_STEP} px from every player of the input {before:?}"
                    );
                }
            }
        }
        Ok((self.blocks(&leaves)?, mask))
    }

    /// `step` where the frame must not fork.
    pub fn step_one(&mut self, row: &Rt2<A>, byte: u8) -> Result<Rt2<A>> {
        let mut out = self.step(row, byte)?;
        ensure!(out.len() == 1, "concrete frame produced {} leaves (expected exactly 1)", out.len());
        Ok(out.remove(0))
    }
}

impl<A: Arithmetic> ReferenceEngine<A>
where
    A: Rem,
{
    /// One frame of lane `lane` at the engine's level: every fork leaf (the
    /// buttons, and the row read as the level's kernels read it per path:
    /// `widen::read_inputs`), each with
    /// its remainder TRANSFER - the interpreter's arc capture, as the tracer
    /// captures it for the kernels, decoded by the arithmetic's decoder
    /// (`Rem::transfer`; a refusal is fatal, as theirs).
    pub fn run_lane(&mut self, block: &Rt2<A>, lane: usize) -> Result<Vec<(Rt2<A>, Pair<A>)>> {
        let mut st = from_block(block, lane, &self.fn_info, &self.base)?;
        st.arc = Some(Box::new([ArcAxis::none(&mut self.it.d), ArcAxis::none(&mut self.it.d)]));
        self.it.arc_capture = true;
        let level = self.level;
        let leaves = run_frame_all(&mut self.it, self.body, &st, &|st, d| crate::trace::widen::read_inputs(st, d, level), self.path_cap);
        self.it.arc_capture = false;
        let leaves = leaves.map_err(|e| e.context(ran_from(&st, None)))?;
        leaves
            .iter()
            .map(|l| {
                let pair = transfer_of::<A>(l).map_err(|e| e.context(ran_from(&st, None)))?;
                Ok((to_block(l, self.room())?, pair))
            })
            .collect()
    }
}

impl<A: crate::transpile::garith::GraphArith> ReferenceEngine<A> {
    /// The one converter agrees across the two sides on every lane of `row`.
    pub fn check_agreement(&self, row: &Rt2<A>) -> Result<()> {
        check_agreement::<A>(row, &self.fn_info, &self.base)
    }
}

/// A leaf's remainder transfer: its arc capture and the player's remainder
/// at the frame's end (before any widening), decoded (`rem::decode`).
fn transfer_of<N: Rem>(leaf: &State<RefDomain<N>>) -> Result<Pair<N>> {
    let axes = leaf.arc.as_deref().ok_or_else(|| anyhow::anyhow!("arc capture: a leaf without one"))?;
    let fins = crate::trace::state::arc_fins(leaf)?;
    let ends = |v: &N::Ival| N::bounds(*v);
    let axis = |k: usize| {
        let a = &axes[k];
        Capture { took: a.took, pre: ends(&a.pre), frag: ends(&a.frag), ox: ends(&a.ox), fin: fins.map(|f| ends(&f[k])) }
    };
    crate::search::rem::decode(&axis(0), &axis(1)).map_err(|e| anyhow::anyhow!("the reference's transfer is refused: {e}"))
}

/// A fly fruit's `spd.y` and `rem.y` (at a fruit level the ranges
/// `FLY_FRUIT_SPD_Y` and `REM`) as the point 0, inside both. Exact
/// for a successor projected onto the level: the two decide only whether
/// `move` runs (`spd ~= 0`) and its `y` amount, added to `y` (the unknown
/// number, which stays unknown under any addition: `RefDomain::arith`), and
/// the fruit's own next `spd.y`/`rem.y`, which the projection widens to the
/// ranges again (`y` and `step` must be the unknown number, checked). Over the
/// ranges the reference forks `move`'s `__split_by_flr` five ways and
/// `appr`'s comparison two for successors that project the same (room (6,2)
/// 100% f27: ~140 leaves a step); the test
/// `pinning_the_fly_fruits_motion_keeps_the_projected_successors` checks the
/// sets agree.
fn pin_fly_fruit_motion<A: Arithmetic>(st: &mut State<RefDomain<A>>) -> Result<()> {
    use celeste_engine::widening::{Flag, Stored, TABLE};
    for e in TABLE.iter().filter(|e| e.flag == Flag::Fruit) {
        for paths in crate::trace::widen::entry_paths(st, e) {
            for (s, p) in e.slots.iter().zip(&paths) {
                match s.stored {
                    Stored::UnknownNum { .. } => ensure!(
                        matches!(iface::get(st, p), Some(Value::Num(v)) if v == A::unknown()),
                        "pinning the fly fruit's motion: {} is not the unknown number",
                        iface::show(p)
                    ),
                    Stored::Range { .. } => iface::set(st, p, Value::Num(A::point(A::from_i16(0))))?,
                    _ => {}
                }
            }
        }
    }
    Ok(())
}

/// How far a player (or its spawn) moves in one frame at most, per axis, in
/// pixels (the dash's 5 and the remainder's carry; a spring's snap stays
/// inside it), checked on every leaf of a step that pinned floors
/// (`step_at_pinned`).
const PLAYER_STEP: f64 = 8.0;
/// A floor is ISOLATED from a player at least this far (Chebyshev) at the
/// frame's start: through the frame it stays 12 away, and the player's box
/// (x+1..x+7, y+3..y+8) probed 3 to a side and 1 up or down
/// (`widen::PLAYER_PROBE`, the floor's own `check(player, +-1)`) reaches a
/// floor's 8x8 only within 10 across and 9 down or 6 up.
const PLAYER_FAR: f64 = 20.0;
/// ... and with no object but floors (and the fly fruit) closer than this
/// (a spring on it reads its `collideable` and breaks with it).
const OTHERS_FAR: f64 = 16.0;

/// `|a - b|` against `d` EXACTLY: the difference as the rounded `s` and its
/// error `e` (Knuth's TwoSum; `s + e` is the difference exactly). 16.16's
/// values are doubles whose differences are exact (`e = 0`), so this is
/// its raw comparison.
fn distance_cmp<A: Arithmetic>(a: A, b: A, d: f64) -> std::cmp::Ordering
where
    A: Arithmetic,
{
    let (x, y) = (a.to_f64(), b.to_f64());
    let (x, y) = if x >= y { (x, y) } else { (y, x) };
    // `s + e == x - y` exactly, `s >= 0`.
    let s = x - y;
    let bb = s - x;
    let e = (x - (s - bb)) + (-y - bb);
    match s.partial_cmp(&d).expect("finite coordinates") {
        std::cmp::Ordering::Equal => e.partial_cmp(&0.0).expect("finite"),
        o => o,
    }
}

/// `|a - b| >= d`, exactly.
fn far<A: Arithmetic>(a: A, b: A, d: f64) -> bool
where
    A: Arithmetic,
{
    distance_cmp::<A>(a, b, d) != std::cmp::Ordering::Less
}

/// `|a - b| <= d`, exactly.
fn within<A: Arithmetic>(a: A, b: A, d: f64) -> bool
where
    A: Arithmetic,
{
    distance_cmp::<A>(a, b, d) != std::cmp::Ordering::Greater
}

/// What a reference frame ran from, for its error: the input and where every
/// player and player spawn was.
fn ran_from<A: Arithmetic>(st: &State<RefDomain<A>>, byte: Option<u8>) -> String {
    let at: Vec<String> = [PLAYER, PLAYER_SPAWN]
        .iter()
        .flat_map(|ty| objects_of_type(st, ty))
        .map(|o| {
            let n = |f: &str| match iface::get(st, &field(&o, &[f])) {
                Some(Value::Num(v)) => crate::trace::refdomain::show::<A>(&v),
                other => format!("{other:?}"),
            };
            format!("{} at ({}, {})", iface::show(&o), n("x"), n("y"))
        })
        .collect();
    let input = byte.map_or("every input".to_string(), |b| format!("input {b:#04x}"));
    format!("the reference frame under {input} from a state with {}", if at.is_empty() { "no player".to_string() } else { at.join(", ") })
}

/// The positions of every player and player spawn, concrete.
fn players<A: Arithmetic>(st: &State<RefDomain<A>>) -> Result<Vec<(A, A)>> {
    let mut out = Vec::new();
    for ty in [PLAYER, PLAYER_SPAWN] {
        for o in objects_of_type(st, ty) {
            out.push(position(st, &o)?.ok_or_else(|| anyhow::anyhow!("{}: a player position that is not a point", iface::show(&o)))?);
        }
    }
    Ok(out)
}

/// An object's `(x, y)`, when both are points.
fn position<A: Arithmetic>(st: &State<RefDomain<A>>, obj: &iface::Path) -> Result<Option<(A, A)>> {
    let num = |f: &str| match iface::get(st, &field(obj, &[f])) {
        Some(Value::Num(v)) => Ok(A::as_point(v)),
        other => Err(anyhow::anyhow!("{}.{f}: not a number: {other:?}", iface::show(obj))),
    };
    Ok(num("x")?.zip(num("y")?))
}

/// At a near level, every widened fall floor (`state` a range) ISOLATED -
/// every player and spawn `PLAYER_FAR` away, no other object but floors and
/// the fly fruit within `OTHERS_FAR` - pinned to `state` 0 (`collideable`
/// true, as the near floors' input side derives it). Exact for a successor
/// projected onto the level: such a floor's update writes only its own fields
/// (`check(player)` misses, so it never breaks itself or a spring), which
/// the projection widens again (no player overlaps it at the end); the
/// others read only its `collideable` in `collide`, whose position test
/// then misses (only the player moves among solid objects, and a spring
/// would sit within `OTHERS_FAR`). Unpinned, the reference enumerates each
/// such floor's three states as a PRODUCT (room (3,0), 12 floors: over 1M
/// paths a step). Whether any floor was pinned; the caller checks
/// `PLAYER_STEP` on the leaves.
fn pin_isolated_floors<A: Arithmetic>(st: &mut State<RefDomain<A>>) -> Result<bool>
where
    A: Arithmetic,
{
    let ppos = players(st)?;
    let floors = objects_of_type(st, "fall_floor");
    // The fly fruit is not solid and collides with the player alone (its `y`
    // is unknown at a fruit level).
    let fly_fruits = objects_of_type(st, "fly_fruit");
    let Some(Value::Table(objects)) = iface::get(st, &[iface::key("objects")]) else { return Ok(false) };
    let n = st.heap.tables[&objects].arr.len();
    let mut others = Vec::new();
    for i in 0..n {
        let o = vec![iface::key("objects"), iface::Step::Idx(i)];
        // (A destroyed object's slot is nil until `del` closes it.)
        let live = matches!(iface::get(st, &o), Some(Value::Table(_)));
        if live && !floors.contains(&o) && !fly_fruits.contains(&o) {
            // An object not at a point is near everything.
            others.push(position(st, &o)?);
        }
    }
    let apart = |a: (A, A), b: (A, A), d: f64| far::<A>(a.0, b.0, d) || far::<A>(a.1, b.1, d);
    let mut any = false;
    for f in &floors {
        let ps = field(f, &["state"]);
        let Some(Value::Num(state)) = iface::get(st, &ps) else { anyhow::bail!("{}: not a number", iface::show(&ps)) };
        let Some(at) = position(st, f)? else { continue };
        if A::as_point(state).is_some()
            || !ppos.iter().all(|&p| apart(p, at, PLAYER_FAR))
            || !others.iter().all(|o| o.is_some_and(|o| ppos.contains(&o) || apart(o, at, OTHERS_FAR)))
        {
            continue;
        }
        iface::set(st, &ps, Value::Num(A::point(A::from_i16(0))))?;
        iface::set(st, &field(f, &["collideable"]), Value::Bool(true))?;
        any = true;
    }
    Ok(any)
}

/// THE REFERENCE ENGINE AS THE FORWARD'S `FrameStep` (`rewrite forward
/// --reference`): one engine a worker, every fork leaf one row with its
/// source lane's cell and its transfer - so its tree is the kernels'. Both
/// sides of the level's widening are the widening table's block side
/// (`Rt2::widen_to`): a row is READ widened (the kernels read a widened
/// slot as the level's input says - an unknown, an atom, the stored range -
/// whatever the row holds: the start's, stored as the engine made it,
/// differs) and its successors STORED widened, as the kernels store them.
pub struct RefFrameStep<N: Rem> {
    engines: Vec<std::sync::Mutex<ReferenceEngine<N>>>,
    run: crate::settings::Run,
    /// The level rows are read and stored widened at: the run's.
    widening: crate::abstraction::Level,
}

impl<N: Rem> RefFrameStep<N> {
    /// `run`'s threads' worth of engines at its level. Refused at a near
    /// level under the split frame: the block side's near floors are not the
    /// kernels' mid-frame ones (`widening::Hook::NearFloor`), so its rows
    /// could not be stored as theirs.
    pub fn new(run: &crate::settings::Run) -> Result<Self> {
        let s = &*run.settings;
        ensure!(
            !(s.split_frame && run.level.floors_near),
            "the reference forward stores its rows by the widening table's block side, whose near floors are not the kernels' mid split frame (`Hook::NearFloor`): no reference forward at {} under --split-frame",
            run.level
        );
        let engines = (0..s.threads().max(1)).map(|_| Ok(std::sync::Mutex::new(ReferenceEngine::<N>::new(s)?.at_level(run.level)))).collect::<Result<_>>()?;
        Ok(RefFrameStep { engines, run: run.clone(), widening: run.level })
    }

    /// TESTS ONLY, A FAULT: rows read and stored widened at `level` instead
    /// (a check of the reference against the kernels must catch it).
    #[cfg(test)]
    pub(crate) fn widened_at(mut self, level: crate::abstraction::Level) -> Self {
        self.widening = level;
        self
    }

    /// An engine no other worker holds (there are as many as workers; a
    /// caller past them waits on one).
    fn engine(&self) -> std::sync::MutexGuard<'_, ReferenceEngine<N>> {
        let start = {
            use std::hash::{Hash, Hasher};
            let mut h = rustc_hash::FxHasher::default();
            std::thread::current().id().hash(&mut h);
            h.finish() as usize
        };
        let n = self.engines.len();
        (0..n)
            .find_map(|i| self.engines[(start + i) % n].try_lock().ok())
            .unwrap_or_else(|| self.engines[start % n].lock().expect("reference engine lock"))
    }
}

impl<N: Rem> crate::frame::FrameStep<N> for RefFrameStep<N> {
    fn step(
        &self,
        block: &Rt2<N>,
        _cell_in: &[u32],
        lanes: &[usize],
        sink: &mut crate::storage::unit::UnitSink<N>,
    ) -> Result<()> {
        // The rows as the kernels read them.
        let mut wide = block.clone_block();
        wide.widen_to(self.widening);
        let block = &wide;
        // The lanes in parallel, each on an engine of the pool, emitted in order a
        // chunk at a time (a lane's leaves are hundreds of rows: a whole unit's at
        // once would be gigabytes).
        let n = self.engines.len();
        for chunk in lanes.chunks(4 * n) {
            let rows = crate::par::map(chunk, n, |&lane| self.engine().run_lane(block, lane));
            for (&lane, rows) in chunk.iter().zip(rows) {
                for (b, pair) in rows? {
                    sink.emit_row(&b, self.widening, lane, crate::storage::cells::block_cells(&b)?[0], pair)?;
                }
            }
        }
        Ok(())
    }

    fn run(&self) -> &crate::settings::Run {
        &self.run
    }
}

/// How a path reads its input state first: nothing (a concrete step), or
/// a level's input side (`widen::read_inputs`) on the path's cursor.
pub type Reading<'r, A> = dyn Fn(&mut State<RefDomain<A>>, &mut RefDomain<A>) -> Result<()> + 'r;

/// One frame of `body` from `input` along every fork path, one output state
/// per leaf (a game frame's `body` resets the buttons: they are forks too).
/// `it` must have the cart's functions registered; its `d.cursor` is the DFS
/// state. Each path's copy of `input` is `read` first, its choices the
/// path's first. A path that REFUSES (a fork premise a lane cannot satisfy)
/// is an error; a path that RAISES has no successor. More than `cap` paths
/// is `TooManyPaths` (every path's output is held: the cap bounds the memory).
pub fn run_frame_all<'a, A: Arithmetic>(
    it: &mut Interp<'a, RefDomain<A>>,
    body: &'a ast::Ast,
    input: &State<RefDomain<A>>,
    read: &Reading<'_, A>,
    cap: usize,
) -> Result<Vec<State<RefDomain<A>>>> {
    it.d.cursor = Cursor::new();
    let mut outputs = Vec::new();
    let mut paths = 0usize;
    loop {
        it.d.cursor.reset();
        it.prints.clear();
        use celeste_engine::stages::{count, time, St};
        let mut st = time(St::path_clone, || input.clone());
        read(&mut st, &mut it.d)?;
        // A path that RAISES (`Interp::poison`) ends in no state, and only then.
        it.raised.clear();
        count(St::n_paths, 1);
        let ended = time(St::exec, || it.exec_block(body.nodes(), st)).map_err(|e| e.context(format!("fork path {}", paths + 1)))?;
        match ended.len() {
            0 => {
                count(St::n_raised_paths, 1);
                anyhow::ensure!(!it.raised.is_empty(), "a frame path ended in no state without a raise")
            }
            1 => {
                let (mut out, flow) = ended.into_iter().next().expect("one state");
                anyhow::ensure!(!matches!(flow, crate::trace::interp::Flow::Break), "break at chunk toplevel");
                // The absent-as-zero fields, as `trace_frame` writes them.
                time(St::materialize, || crate::trace::widen::materialize_absent_fields(&mut out, &mut it.d))?;
                outputs.push(out);
            }
            n => bail!("a frame path ended in {n} states (expected one, or none after a raise)"),
        }
        paths += 1;
        if paths > cap {
            return Err(TooManyPaths(cap).into());
        }
        if !it.d.cursor.advance() {
            break;
        }
    }
    Ok(outputs)
}

/// `run_frame_all` stopped at its path cap.
#[derive(Debug)]
pub struct TooManyPaths(pub usize);

impl std::fmt::Display for TooManyPaths {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "run_frame_all: more than {} fork paths in one frame", self.0)
    }
}

impl std::error::Error for TooManyPaths {}

/// Lane `lane` of a block as a reference state of the block's arithmetic
/// (plus the base state's builtins: `block::from_block`).
pub fn from_block<N: Arithmetic>(rt2: &Rt2<N>, lane: usize, fn_info: &FnInfo, base: &State<RefDomain<N>>) -> Result<State<RefDomain<N>>> {
    block::from_block(&mut RefDomain::<N>::new(), rt2, lane, fn_info, base)
}

/// Set the six buttons of a reference state from an input byte (bit 0 left,
/// 1 right, 2 up, 3 down, 4 jump, 5 dash). Returns the button table.
pub fn set_buttons<A: celeste_core::arith::Arithmetic>(st: &mut State<RefDomain<A>>, byte: u8) -> Result<TableId> {
    let Some(Value::Table(t)) = st.heap.tables[&st.globals].hash.get(BUTTONS).cloned() else {
        bail!("no {BUTTONS} table")
    };
    let arr = &mut st.heap.tables.get_mut(&t).expect("a live table").arr;
    for (i, b) in arr.iter_mut().enumerate() {
        *b = Value::Bool(byte >> i & 1 == 1);
    }
    Ok(t)
}

/// A reference state as a one-lane block (no row keys) in a search from
/// `room`, CANONICAL by construction: `block::to_rt2` makes it through
/// `Rt2::canonical_of` (`canonical_ids` and the shape's interning) and
/// changes only string ids after it, which `canonical_ids` does not read;
/// and `canonical_ids` is idempotent - its objects' fields come out sorted
/// by name, its BFS from the globals rediscovers its own numbering (every
/// cell it keeps is reachable, children in their order), its columns come
/// out compressed and collapsed. So `canonicalized()` on it is the identity
/// (`a_blocks_canonical_form_is_to_blocks_own`).
pub fn to_block<N: Arithmetic>(st: &State<RefDomain<N>>, room: &'static celeste_core::room::Room) -> Result<Rt2<N>> {
    block::to_rt2(
        st,
        room,
        |iv| {
            Ok(match N::as_point(*iv) {
                Some(n) => AV::Num(n),
                None => {
                    let (lo, hi) = N::bounds(*iv);
                    AV::Ival(lo, hi)
                }
            })
        },
        |b| Ok(AV::Bool(*b)),
    )
}

/// THE TWO SIDES AGREE on a block: every lane of `rt2`, read into the
/// reference's domain and into the tracer's, converts back to ONE block -
/// the same structure, shape, values and exact key - and the tracer's
/// skeleton of it (what its kernels bind) has that shape.
fn check_agreement<A: crate::transpile::garith::GraphArith>(rt2: &Rt2<A>, fn_info: &FnInfo, base: &State<RefDomain<A>>) -> Result<()> {
    use crate::trace::block::{skeleton, to_rt2};
    use crate::trace::domain::Symbolic;
    use crate::transpile::graph::{NodeId, Op};
    use celeste_engine::exact::exact_rows;
    use celeste_engine::runtime2::Col;
    for lane in 0..rt2.width {
        let reference = from_block(rt2, lane, fn_info, base)?;
        let mut a: Rt2<A> = to_block(&reference, rt2.room)?;
        let mut d = Symbolic::<A>::default();
        let traced = block::from_block(&mut d, rt2, lane, fn_info, base)?;
        let g = &d.graph;
        let num = |n: &NodeId| match g.get(*n).op {
            Op::Const(lo, hi) if lo == hi => Ok(AV::Num(A::from_lit(lo))),
            Op::Const(lo, hi) => Ok(AV::Ival(A::from_lit(lo), A::from_lit(hi))),
            ref other => bail!("lane {lane}: a traced number {other:?}, not a constant"),
        };
        let boolean = |b: &NodeId| match g.get(*b).op {
            Op::ConstBool(v) => Ok(AV::Bool(v)),
            ref other => bail!("lane {lane}: a traced boolean {other:?}, not a constant"),
        };
        let mut b = to_rt2(&traced, rt2.room, num, boolean)?;
        let s = skeleton::<_, A>(&traced, rt2.room)?;
        let first = |x: &Rt2<A>, y: &Rt2<A>| (0..x.cells().len().max(y.cells().len())).find(|&c| x.cells().get(c) != y.cells().get(c) || x.cols.get(c) != y.cols.get(c));
        ensure!(
            a.cells() == b.cells() && a.cols == b.cols && a.shape.globals() == b.shape.globals() && a.strings == b.strings,
            "lane {lane}: the reference's block and the tracer's differ, first at cell {:?}",
            first(&a, &b)
        );
        let pointers = |x: &Rt2<A>| -> Vec<Option<AV<A>>> { x.cols.iter().map(|c| matches!(c, Col::U(AV::Ptr(_))).then(|| c.at(0))).collect() };
        ensure!(
            s.cells() == a.cells() && s.shape.globals() == a.shape.globals() && pointers(&s) == pointers(&a) && s.shape_hash() == a.shape_hash(),
            "lane {lane}: the tracer's skeleton is not the reference block's shape"
        );
        a.canonical();
        b.canonical();
        ensure!(exact_rows(&a) == exact_rows(&b), "lane {lane}: the reference's block and the tracer's key differently");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use celeste_core::arith::Fixed;
    /// The pins' distance tests are EXACT in doubles, where `a - b` rounds:
    /// TwoSum's error decides a rounded difference equal to the bound.
    #[test]
    fn distances_compare_exactly_in_doubles() {
        use celeste_core::arith::{Fixed, Float};
        use celeste_core::lua_f64::LuaF64;
        use celeste_core::pico8_num::Pico8Num as P8;
        let f = |v: f64| LuaF64::new(v).expect("finite");
        // 8 + 2^-49 is 8 apart from 0 by a hair: not within 8, far by 8.
        let a = f(8.0 + 2f64.powi(-49));
        assert!(!super::within::<Float>(a, f(0.0), 8.0) && super::far::<Float>(a, f(0.0), 8.0));
        // 2^53 - 0.5 rounds to 2^53: the exact difference is below it.
        let (x, y) = (f(2f64.powi(53)), f(0.5));
        assert_eq!(x.value() - y.value(), 2f64.powi(53), "the rounded difference");
        assert!(super::within::<Float>(x, y, 2f64.powi(53)) && !super::far::<Float>(x, y, 2f64.powi(53)));
        assert!(super::within::<Float>(y, x, 2f64.powi(53)), "symmetric");
        // 16.16: the raw comparison.
        let (p, q) = (P8::from_raw(8 << 16), P8::from_raw(-1));
        assert!(!super::within::<Fixed>(p, q, 8.0) && super::far::<Fixed>(p, q, 8.0));
        assert!(super::within::<Fixed>(p, P8::from_raw(0), 8.0) && super::far::<Fixed>(p, P8::from_raw(0), 8.0));
    }

    use super::*;

    /// A BUILTIN HELD IN SEVERAL SLOTS is a `Bi` cell at each, on both
    /// sides, or such a state keys differently as a kernel row and as a
    /// reference row.
    #[test]
    fn a_builtin_in_several_slots_converts_alike_on_both_sides() {
        use celeste_engine::runtime2::{Col, AV};
        use celeste_engine::shape::Cell;
        let eng = ReferenceEngine::<Fixed>::new(&Default::default()).expect("ref engine");
        let mut st = eng.base.clone();
        let g = st.globals;
        // `abs` also in the global `flr` and in `room.x`.
        let globals = &mut st.heap.tables.get_mut(&g).expect("globals").hash;
        globals.insert("flr".to_string(), Value::Builtin("abs"));
        let Some(Value::Table(room)) = globals.get("room").cloned() else { panic!("no room table") };
        st.heap.tables.get_mut(&room).expect("room").hash.insert("x".to_string(), Value::Builtin("abs"));
        let row = to_block(&st, eng.room()).expect("block");
        let abs = crate::builtins::BUILTIN_NAMES.iter().position(|n| *n == "abs").expect("abs") as u32;
        assert_eq!(row.cells().iter().filter(|c| **c == Cell::Bi(abs)).count(), 3, "a Bi cell at each of the three slots");
        let points_at_builtin = |c: &Col<Fixed>| matches!(c, Col::U(AV::Ptr(p)) if matches!(row.cells()[*p as usize], Cell::Bi(_)));
        assert!(!row.cols.iter().any(points_at_builtin), "no slot points at a builtin's cell");
        eng.check_agreement(&row).expect("both sides convert it alike");
    }

    /// The concrete search runs one input per class of `frame_reads`
    /// (`search::concrete::Covered`): every input that agrees with a run
    /// input on the buttons that run read must make the same successors,
    /// exactly. Checked for all 64 inputs at states along room (1,0)'s
    /// 99-frame exit.
    /// `to_block`'s block is already canonical (its doc says why), so the
    /// reference step takes it as it is: every successor along two routes
    /// (one through objects, platforms and `rnd` forks), one input a class.
    #[test]
    fn a_blocks_canonical_form_is_to_blocks_own() {
        let mut checked = 0;
        for (settings, route) in [(crate::settings::Settings::default(), "tas/room_1_0_exit_frame_99.txt"), (crate::settings::Settings { room: (1, 2), ..Default::default() }, "tas/room_1_2_exit_frame_103.txt")] {
            let inputs = crate::concrete::read_inputs(route).expect("the route's inputs");
            let mut eng = ReferenceEngine::<Fixed>::new(&settings).expect("ref engine");
            let mut row = eng.initial().expect("initial state");
            for (f, &byte) in inputs.iter().enumerate() {
                if f % 8 == 0 {
                    let mut ran = crate::search::concrete::Covered::default();
                    for b in 0..64u8 {
                        if ran.covers(b) {
                            continue;
                        }
                        let (succ, read) = eng.frame_reads(&row, b).expect("frame");
                        ran.push(b, read);
                        for s in succ {
                            let c = s.clone_block().canonicalized();
                            assert!(c.shape_hash() == s.shape_hash() && c.cols == s.cols && c.strings == s.strings, "{route} f{f} input {b}: canonicalizing to_block's block changed it");
                            checked += 1;
                        }
                    }
                }
                let Some(next) = eng.frame(&row, byte).expect("frame").into_iter().next() else { break };
                row = next;
            }
        }
        assert!(checked > 100, "{checked} successors checked");
    }

    #[test]
    fn inputs_agreeing_on_the_buttons_read_make_the_same_successors() {
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the exit's inputs");
        let mut eng = ReferenceEngine::<Fixed>::new(&Default::default()).expect("ref engine");
        let exact = |bs: Vec<Rt2<Fixed>>| -> Vec<(celeste_engine::exact::ExactRow, u32)> { bs.iter().map(|b| (celeste_engine::exact::exact_rows(b).swap_remove(0), crate::storage::cells::block_cells(&b).expect("cells")[0])).collect() };
        let mut row = eng.initial().expect("initial state");
        let (mut runs, mut checked) = (0, 0);
        for (f, &byte) in inputs.iter().enumerate() {
            if f % 4 == 0 {
                let mut ran: Vec<(u8, u8, Vec<(celeste_engine::exact::ExactRow, u32)>)> = Vec::new();
                for b in 0..64u8 {
                    let (succ, read) = eng.frame_reads(&row, b).expect("frame");
                    let succ = exact(succ);
                    if let Some((r, _, s)) = ran.iter().find(|(r, m, _)| (r ^ b) & m == 0) {
                        assert_eq!(&succ, s, "f{f}: input {b} agrees with input {r} on the buttons read, but not in its successors");
                        checked += 1;
                    } else {
                        ran.push((b, read, succ));
                    }
                }
                runs += ran.len();
            }
            row = eng.step_one(&row, byte).expect("frame");
        }
        // The point of it: most inputs are repeats (the spawn and freeze
        // frames read no button; up/down only matter where a dash starts).
        eprintln!("{runs} inputs run, {checked} covered");
        assert!(checked > 2 * runs, "{checked} inputs covered, {runs} run");
    }

    /// Along a route, every `stride`-th state projected onto `level` (but its
    /// buttons' memory) makes the same successors projected onto it, for
    /// every input (`all_inputs`, else the route's own), with `step_at`'s pins
    /// as without them. Returns (states with a `what`, leaves pinned, leaves
    /// without).
    fn pins_keep_the_projected_successors(settings: crate::settings::Settings, route: &str, stride: usize, all_inputs: bool, level: &str, what: &str) -> (usize, usize, usize) {
        let level = Level::parse(level).expect("level");
        let inputs = crate::concrete::read_inputs(route).expect("the route's inputs");
        let mut eng = ReferenceEngine::<Fixed>::new(&settings).expect("ref engine");
        // The projections compared EXACTLY (their canonical bytes).
        let projected = |bs: &[Rt2<Fixed>]| -> std::collections::BTreeSet<(celeste_engine::exact::ExactRow, u32)> {
            bs.iter()
                .map(|b| {
                    let mut w = b.clone_block();
                    w.widen_to(level);
                    w.canonical();
                    (celeste_engine::exact::exact_rows(&w).swap_remove(0), crate::storage::cells::block_cells(&w).expect("cells")[0])
                })
                .collect()
        };
        // The route's sampled states (concrete steps, cheap), then each
        // checked on its own engine (the unpinned steps are the cost).
        let mut row = eng.initial().expect("initial state");
        let mut with = 0;
        let mut sampled: Vec<(usize, Rt2<Fixed>)> = Vec::new();
        for (f, &byte) in inputs.iter().enumerate() {
            if f % stride == 0 {
                let mut abs = row.clone_block();
                abs.widen_to(level);
                // The buttons' memory as the route has it: the objects are
                // the subject, and the jump buffer's forks would multiply the
                // unpinned leaves past any memory (room (1,1): over 40 GB).
                for p in row.player_objects() {
                    for f in ["p_jump", "p_dash", "jbuffer"] {
                        if let Some(c) = row.obj_field_cell(p, celeste_names::field(f)) {
                            abs.cols[c as usize] = row.cols[c as usize].clone();
                        }
                    }
                }
                if !objects_of_type(&from_block(&abs, 0, &eng.fn_info, &eng.base).expect("state"), what).is_empty() {
                    with += 1;
                }
                sampled.push((f, abs));
            }
            row = eng.step_one(&row, byte).expect("frame");
        }
        // The buttons' memory read as the route holds it, the rest as the level's.
        let held_as_route = |e: &celeste_engine::widening::Entry| e.name != "held buttons";
        let (leaves_pinned, leaves_full) = crate::par::Pool::new(16)
            .map_with(
                sampled.len(),
                || ReferenceEngine::<Fixed>::new(&settings),
                |eng, k| {
                    let (f, abs) = &sampled[k];
                    let (mut pinned_n, mut full_n) = (0, 0);
                    let mut ran: Vec<(u8, u8)> = Vec::new();
                    for b in if all_inputs { 0..64u8 } else { inputs[*f]..inputs[*f] + 1 } {
                        if ran.iter().any(|(r, m)| (r ^ b) & m == 0) {
                            continue;
                        }
                        let (pinned, read) = eng.step_at_pinned(abs, b, level, true, &held_as_route)?;
                        let (full, read_full) = eng.step_at_pinned(abs, b, level, false, &held_as_route)?;
                        assert_eq!(projected(&pinned), projected(&full), "f{f} input {b}: the pins changed the projected successors");
                        ran.push((b, read | read_full));
                        pinned_n += pinned.len();
                        full_n += full.len();
                    }
                    Ok((pinned_n, full_n))
                },
            )
            .expect("every sampled state")
            .into_iter()
            .fold((0, 0), |a, b| (a.0 + b.0, a.1 + b.1));
        eprintln!("{with} sampled states with a {what}; {leaves_pinned} leaves pinned, {leaves_full} without");
        (with, leaves_pinned, leaves_full)
    }

    /// `pin_fly_fruit_motion`, along room (6,2)'s 100% route (the fly fruit
    /// waits, takes off at the dash and is collected) at `r0sxf` - and it
    /// saves most of the reference's paths, which is its point.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: the reference along room (6,2)'s route, ~30 CPU-s"]
    fn pinning_the_fly_fruits_motion_keeps_the_projected_successors() {
        let settings = crate::settings::Settings { room: (6, 2), category: crate::settings::Category::Hundred, loading_jank: Some(2), ..Default::default() };
        let (with, pinned, full) = pins_keep_the_projected_successors(settings, "tas/room_6_2_hundred_frame_93.txt", 5, true, "r0sxf", "fly_fruit");
        assert!(with >= 8, "only {with} sampled states have the fly fruit");
        assert!(4 * pinned < full, "pinning saved little: {pinned} leaves against {full}");
    }

    /// `pin_isolated_floors`, along room (1,1)'s exit (four fall floors, the
    /// route passes by them) at `r0sxn`, under the route's inputs (unpinned,
    /// the four floors fork every step: 26,957 leaves against 181 pinned).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: the reference along room (1,1)'s route, ~30 CPU-s"]
    fn pinning_isolated_floors_keeps_the_projected_successors() {
        let (with, pinned, full) = pins_keep_the_projected_successors(crate::settings::Settings { room: (1, 1), ..Default::default() }, "tas/room_1_1_exit_frame_94.txt", 4, false, "r0sxn", "fall_floor");
        assert!(with >= 20, "only {with} sampled states have a fall floor");
        assert!(10 * pinned < full, "pinning saved little: {pinned} leaves against {full}");
    }
}
