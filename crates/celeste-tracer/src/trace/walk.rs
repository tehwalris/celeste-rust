//! The constant-lattice WALK over a room's (shape, region) nodes: every frame
//! a kernel is built from (`lower` binds and lowers them),
//! with the no-player phase's ranges and the region key.

use std::collections::{BTreeMap, BTreeSet};

use anyhow::{bail, ensure, Result};

use celeste_core::arith::Arithmetic;
use celeste_core::room::Room;
use celeste_engine::runtime2::{Rt2, AV};

use super::cart::Chunks;
use super::domain::{Domain, Symbolic};
use super::frame::{trace_frame, Frame, TraceSpec};
use super::heap::Value;
use super::iface::{self, Conc, Path};
use super::interp::Interp;
use super::lower::Bound;
use super::start::Start;
use super::{game, shapes, widen};
use crate::abstraction::Level;
use crate::transpile::garith::GraphArith;

type State<A> = super::state::State<Symbolic<A>>;

/// A state's constants by path (`shapes::field_constants`).
type Consts<A> = BTreeMap<Path, Conc<A>>;

/// THE REGION KEY: a kernel is specialized on the player's whole-pixel
/// position in one `px`-pixel grid square and speed in `[-speed, speed]`, so
/// the range analysis folds away far-off collision tests. Each bound is an
/// `Op::Restrict` on its input cell, whose own error is the per-lane check:
/// `x`/`y` hold by the dispatch, speed and remainder only by that check.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug, serde::Serialize, serde::Deserialize)]
pub struct Region {
    pub ix: i16,
    pub iy: i16,
}

/// The side of a STORAGE region, in pixels (`storage::cells::SIDE`): a kernel
/// region holds whole ones.
pub const STORAGE_REGION: i32 = 8;

/// The grid a region key is taken on (`--region "px,S"`, `off` for none,
/// default 16 px / speed 6). `S <= 7` because the move loop unrolls for
/// `abs(amount) <= 8` and `amount = flr(rem + spd + 0.5)`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct RegionGrid {
    pub px: i32,
    pub speed: i32,
}

impl RegionGrid {
    pub fn of(&self, x: i32, y: i32) -> Region {
        Region { ix: x.div_euclid(self.px) as i16, iy: y.div_euclid(self.px) as i16 }
    }

    /// The bounds a region's kernel is traced under, by path under `pl` (16.16
    /// constants, exact in every arithmetic).
    fn bounds<A: GraphArith>(&self, pl: &Path, r: Region) -> InputRanges<A> {
        const ONE: i32 = 1 << 16;
        let lit = |raw: i32| A::lit(A::from_fixed_raw(raw));
        let (rlo, rhi) = celeste_engine::widening::range::<A>(celeste_engine::widening::REM.0, celeste_engine::widening::REM.1);
        let rem = (A::lit(rlo), A::lit(rhi));
        let field = |fs: &[&str]| widen::field(pl, fs);
        let (x0, y0) = (r.ix as i32 * self.px, r.iy as i32 * self.px);
        vec![
            (field(&["x"]), (lit(x0 * ONE), lit((x0 + self.px - 1) * ONE))),
            (field(&["y"]), (lit(y0 * ONE), lit((y0 + self.px - 1) * ONE))),
            (field(&["spd", "x"]), (lit(-self.speed * ONE), lit(self.speed * ONE))),
            (field(&["spd", "y"]), (lit(-self.speed * ONE), lit(self.speed * ONE))),
            // `move` leaves `rem` in `[-0.5, 0.5)`; bounding it bounds the move.
            (field(&[game::REM, "x"]), rem),
            (field(&[game::REM, "y"]), rem),
        ]
    }
}

pub type InputRanges<A> = Vec<(Path, (<A as Arithmetic>::Lit, <A as Arithmetic>::Lit))>;

/// A walk SHAPE: its block's shape hash (`Rt2::shape_hash`), what the
/// kernels are keyed by.
pub type ShapeKey = u64;

pub type WalkNode = (ShapeKey, Option<Region>);

/// The shape key of a state (its skeleton's shape hash).
pub fn shape_key<A: GraphArith>(st: &State<A>, room: &'static Room) -> Result<ShapeKey> {
    Ok(super::block::skeleton::<_, A>(st, room)?.shape_hash())
}

/// The walk's REPRESENTATIVES: a shape's state as a one-lane block
/// (`block::to_rt2`), every scalar a constant, the state's own (what a trace
/// symbolizes) blanked but at the start. A block is the same state in every
/// arena: a trace starts from its `from_block`, the heap the reference engine
/// reads.
struct Reps<A: GraphArith> {
    fn_info: super::block::FnInfo<A>,
    /// The boot state: the builtins a block drops.
    base: State<A>,
    room: &'static Room,
    blocks: BTreeMap<ShapeKey, Rt2<A>>,
}

impl<A: GraphArith> Reps<A> {
    fn new(start: &State<A>, room: &'static Room) -> Result<Self> {
        Ok(Reps { fn_info: super::block::fn_info_of(start)?, base: start.clone(), room, blocks: Default::default() })
    }

    /// `st` as a representative (`blanked`: its state paths 0 or false).
    fn block(&self, st: &State<A>, d: &mut Symbolic<A>, blanked: bool) -> Result<Rt2<A>> {
        let mut st = st.clone();
        if blanked {
            shapes::blank(&mut st, d)?;
        }
        let d = &*d;
        super::block::to_rt2(
            &st,
            self.room,
            |n| d.as_const(n).map(AV::Num).ok_or_else(|| anyhow::anyhow!("a representative holds a number that is no constant")),
            |b| d.decide(b).map(AV::Bool).ok_or_else(|| anyhow::anyhow!("a representative holds a boolean that is no constant")),
        )
    }

    /// A representative as a state in `d`'s arena.
    fn state(&self, rep: &Rt2<A>, d: &mut Symbolic<A>) -> Result<State<A>> {
        super::block::from_block(d, rep, 0, &self.fn_info, &self.base)
    }
}

/// The regions a state's rows can be in (`None` without a grid or player):
/// every region the hull of the player's `x`/`y` touches, clamped to the
/// screen plus one region. Over-covering only adds kernels.
fn successor_regions<A: GraphArith>(st: &State<A>, d: &mut Symbolic<A>, grid: Option<RegionGrid>) -> Result<Vec<Option<Region>>> {
    let (Some(g), Some(pl)) = (grid, shapes::player_path(st)) else { return Ok(vec![None]) };
    let window = (-(g.px as i64), 128 + g.px as i64 - 1);
    let mut hull = [(0i64, 0i64); 2];
    for (axis, name) in game::AXES.into_iter().enumerate() {
        let p = widen::field(&pl, &[name]);
        let Some(Value::Num(n)) = iface::get(st, &p) else { bail!("{}: not a number", iface::show(&p)) };
        hull[axis] = match d.range_of(n).map(A::floor_hull) {
            Some((lo, hi)) => (lo.max(window.0), hi.min(window.1)),
            None => window,
        };
        ensure!(hull[axis].0 <= hull[axis].1, "{}: its range lies outside the screen window {window:?}", iface::show(&p));
    }
    let (a, b) = (g.of(hull[0].0 as i32, hull[1].0 as i32), g.of(hull[0].1 as i32, hull[1].1 as i32));
    Ok((a.iy..=b.iy).flat_map(|iy| (a.ix..=b.ix).map(move |ix| Some(Region { ix, iy }))).collect())
}

/// THE NO-PLAYER PHASE'S RANGES. One trace covers a whole stretch of the
/// spawn, so a field varying over it would be an unbounded input. No input
/// matters before the player exists, so run the phase fully pinned and bound
/// each numeric field to the hull it took, PER SHAPE (a later spawn shape
/// traced unbounded makes every fall floor "near"). The chain runs the fly
/// fruit exact; at the level's widenings the phase reaches shapes the chain
/// never takes, so the start and every respawn the walk reaches are also
/// explored (`explore_no_player`) into the same hulls. A shape no explored
/// state has gets the spawn object's hull by type (`NoPlayer::bounds`). A
/// lane outside declines.
fn no_player_ranges<A: GraphArith>(it: &mut Interp<Symbolic<A>>, chunks: &Chunks<A>, reps: &Reps<A>, start: &State<A>, opts: Level) -> Result<NoPlayer<A>> {
    if shapes::player_path(start).is_some() {
        return Ok(NoPlayer::default());
    }
    let mut np = NoPlayer::default();
    // The chain runs with the fly fruit EXACT (unknown, its `fly` and `y` fork
    // every frame into outcomes); the fruit's fields bound nothing then.
    let fruit = it.d.level.fruit;
    let chain_opts = Level { fruit: false, ..opts };
    let chain_level = Level { fruit: false, ..it.d.level };
    // Only a phase run to its END, concretely, bounds anything. Two things
    // stop that and end the chain bounding nothing (said in the log): a start
    // holding an `rnd` draw (a balloon's `offset` without `--balloon-seeds`)
    // and a frame whose unpinned fields (the level's widened ones) fork it.
    // Every other refusal is an error.
    let run = (|| -> Result<bool> {
        let drawn = shapes::state_paths(start)?.into_iter().find(|p| match iface::get(start, p) {
            Some(Value::Num(n)) => it.d.as_const(&n).is_none(),
            Some(Value::Bool(b)) => it.d.decide(&b).is_none(),
            _ => false,
        });
        if let Some(p) = drawn {
            eprintln!("[walk] the start holds an `rnd` draw ({}): its no-player phase cannot run concretely, no hull bounds it", iface::show(&p));
            return Ok(false);
        }
        let mut st = start.clone();
        let mut key = shape_key(start, reps.room)?;
        // Read before the representative blanks them; the next trace pins them back.
        let mut consts = shapes::field_constants(start, &it.d, &chain_opts)?;
        for k in 0..NO_PLAYER_FRAMES {
            np.note(key, &st, &consts, fruit)?;
            let roots = shapes::state_paths(&st)?;
            let pin = pins_of(&consts, &roots);
            let spec = TraceSpec { roots: &roots, pin: &pin, level: Some(chain_level), ..Default::default() };
            let f = trace_frame(it, chunks, st.clone(), &spec).map_err(|e| e.context(format!("the start's no-player chain, frame {k}")))?;
            let o = match f.outs.as_slice() {
                [o] => o,
                [] => bail!("the start's no-player chain, frame {k}: the frame has no outcome"),
                outs => {
                    eprintln!("[walk] the start's no-player chain forks into {} outcomes at frame {k}: no hull bounds its phase", outs.len());
                    return Ok(false);
                }
            };
            if shapes::player_path(&o.st).is_some() {
                return Ok(true);
            }
            (key, st, consts) = next_entry(reps, &mut it.d, &o.st, &chain_opts)?;
        }
        bail!("the start's no-player phase did not reach the player within {NO_PLAYER_FRAMES} frames")
    })();
    if !run? {
        return Ok(NoPlayer::default());
    }
    np.on = true;
    let c = shapes::field_constants(start, &it.d, &opts)?;
    let key = shape_key(start, reps.room)?;
    let (n, followed, ended) = explore_no_player(it, chunks, reps, (key, start.clone(), c), opts, &mut np, "the start's")?;
    eprintln!("[walk] the start explored: {n} states explored, {followed} outcomes followed, {ended} reach the player");
    Ok(np)
}

/// Frames a no-player phase may last; past them it is FATAL.
const NO_PLAYER_FRAMES: usize = 240;

/// THE NO-PLAYER EXPLORATION: from an entry of the no-player phase (the
/// start, or a respawn: the room reloaded after a death), every outcome of
/// every frame up to the player's appearance, AT THE LEVEL'S OWN WIDENINGS
/// (`opts`), into `np`'s hulls. Fields the entry holds unknown (a respawn's
/// `freeze` and `delay_restart`, the level's widened fields) stay unknown
/// inputs. No merge selects on the state's OWN unknowns: `if freeze>0 then
/// ... return end` would merge the frozen branch into the spawn's fields
/// (`y = Sel(freeze > 0, 124, 120)`), and none would be a constant. A state
/// is its shape and its constants (what the trace pins), so a repeated one is
/// explored once. FATAL (`what`: whose phase): a state still without the
/// player after `NO_PLAYER_FRAMES` frames, a state that does not trace.
/// Returns the states explored, the outcomes followed and those where the
/// player appears.
fn explore_no_player<A: GraphArith>(
    it: &mut Interp<Symbolic<A>>,
    chunks: &Chunks<A>,
    reps: &Reps<A>,
    entry: Entry<A>,
    opts: Level,
    np: &mut NoPlayer<A>,
    what: &str,
) -> Result<(usize, usize, usize)> {
    let fruit = it.d.level.fruit;
    let mut seen: BTreeSet<StateId> = Default::default();
    let (key, st, consts) = entry;
    let mut todo = vec![(key, st, consts, 0usize)];
    let (mut states, mut followed, mut ended) = (0usize, 0usize, 0usize);
    while let Some((key, st, consts, depth)) = todo.pop() {
        if !seen.insert(state_id(key, &consts)) {
            continue;
        }
        states += 1;
        np.note(key, &st, &consts, fruit)?;
        ensure!(depth < NO_PLAYER_FRAMES, "{what} no-player phase did not reach the player within {NO_PLAYER_FRAMES} frames");
        let roots = shapes::state_paths(&st)?;
        let pin = pins_of(&consts, &roots);
        // The state's own unknowns (not the level's widened fields, not the
        // buttons the frame resets): no merge selects on them.
        let widened = widen::slots_where(&st, opts, widen::stores_widened);
        let buttons = iface::key(game::BUTTONS);
        let unknown: Vec<Path> = roots.iter().filter(|p| !consts.contains_key(*p) && !widened.contains(*p) && p.first() != Some(&buttons)).cloned().collect();
        let spec = TraceSpec { roots: &roots, pin: &pin, merge_refused_on: &unknown, ..Default::default() };
        let f = trace_frame(it, chunks, st, &spec).map_err(|e| e.context(format!("{what} no-player state {depth} frames after its entry did not trace")))?;
        for o in &f.outs {
            followed += 1;
            if shapes::player_path(&o.st).is_some() {
                ended += 1;
                continue;
            }
            let (k, next, c) = next_entry(reps, &mut it.d, &o.st, &opts)?;
            todo.push((k, next, c, depth + 1));
        }
    }
    Ok((states, followed, ended))
}

/// The constants of `consts` at input slots of `roots`: a trace's pins.
fn pins_of<A: GraphArith>(consts: &Consts<A>, roots: &[Path]) -> Vec<(Path, Conc<A>)> {
    consts.iter().filter(|(p, _)| roots.contains(p)).map(|(p, c)| (p.clone(), *c)).collect()
}

/// A no-player state to explore: its shape, the state, its constants.
type Entry<A> = (ShapeKey, State<A>, Consts<A>);

/// A no-player state's IDENTITY: its shape and every constant, by path and
/// exact bits (a double's -0 and 0, equal to the cart's `==`, are two states).
type StateId = (ShapeKey, Vec<(Path, (bool, u64))>);

fn state_id<A: GraphArith>(shape: ShapeKey, consts: &Consts<A>) -> StateId {
    let bits = |c: &Conc<A>| match *c {
        Conc::Num(n) => (true, A::bits(n)),
        Conc::Bool(b) => (false, b as u64),
    };
    (shape, consts.iter().map(|(p, c)| (p.clone(), bits(c))).collect())
}

/// The next frame's entry from outcome `st`: its constants at `opts` (read
/// before the representative blanks them) and its representative's state.
fn next_entry<A: GraphArith>(reps: &Reps<A>, d: &mut Symbolic<A>, st: &State<A>, opts: &Level) -> Result<Entry<A>> {
    let consts = shapes::field_constants(st, d, opts)?;
    let rep = reps.block(st, d, true)?;
    Ok((rep.shape_hash(), reps.state(&rep, d)?, consts))
}

/// Each numeric field's hull (inclusive) over the explored states where it
/// was a constant, by path; the fields some state held unknown.
type Hulls<A> = (BTreeMap<Path, (A, A)>, BTreeSet<Path>);

/// The no-player phase's hulls over every state explored (the start's chain
/// and each respawn's exploration), per shape and the spawn object's. A
/// field bounds its shape where its hull is not one value and every
/// explored state of the shape holds it a constant.
#[derive(Default)]
struct NoPlayer<A: GraphArith> {
    /// The start's chain reached the player: the hulls bound.
    on: bool,
    shapes: BTreeMap<ShapeKey, Hulls<A>>,
    /// The spawn object's fields (by the path below it).
    spawn: Hulls<A>,
    entries: BTreeSet<StateId>,
}

impl<A: GraphArith> NoPlayer<A> {
    /// An explored state into the hulls (`fruit`: the level widens the fly
    /// fruit, whose fields bound nothing).
    fn note(&mut self, shape: ShapeKey, st: &State<A>, consts: &Consts<A>, fruit: bool) -> Result<()> {
        let fruit_objs = if fruit { widen::objects_of_type(st, "fly_fruit") } else { Vec::new() };
        let spawn_objs = widen::objects_of_type(st, game::PLAYER_SPAWN);
        let of_shape = self.shapes.entry(shape).or_default();
        for p in shapes::state_paths(st)? {
            if !matches!(iface::get(st, &p), Some(Value::Num(_))) || fruit_objs.iter().any(|o| p.starts_with(o)) {
                continue;
            }
            let constant = consts.get(&p);
            let note = |(hull, unknown): &mut Hulls<A>, p: Path| match constant {
                Some(&Conc::Num(r)) => {
                    let e = hull.entry(p).or_insert((r, r));
                    *e = (if A::lt(r, e.0) { r } else { e.0 }, if A::lt(e.1, r) { r } else { e.1 });
                }
                _ => drop(unknown.insert(p)),
            };
            if let Some(o) = spawn_objs.iter().find(|o| p.starts_with(o)) {
                note(&mut self.spawn, p[o.len()..].to_vec());
            }
            note(of_shape, p);
        }
        Ok(())
    }

    /// A no-player state's bounds, by path: its shape's hulls, else the spawn
    /// object's. A varying field some explored state holds unknown bounds
    /// nothing - FATAL for a field of the spawn, the phase the bounds are for.
    fn bounds(&self, shape: ShapeKey, st: &State<A>) -> Result<InputRanges<A>> {
        let spawn_objs = widen::objects_of_type(st, game::PLAYER_SPAWN);
        let varying = |(hull, unknown): &Hulls<A>, spawn: &dyn Fn(&Path) -> bool, what: &str| -> Result<InputRanges<A>> {
            let mut b = InputRanges::<A>::new();
            for (p, &(lo, hi)) in hull.iter().filter(|(_, (lo, hi))| A::lt(*lo, *hi)) {
                if !unknown.contains(p) {
                    b.push((p.clone(), (A::lit(lo), A::lit(hi))));
                } else if spawn(p) {
                    bail!("THE NO-PLAYER BOUNDS: the spawn's {} varies over {what} but an explored state holds it unknown: no hull bounds it", iface::show(p));
                }
            }
            Ok(b)
        };
        if let Some(of_shape) = self.shapes.get(&shape) {
            return varying(of_shape, &|p| spawn_objs.iter().any(|o| p.starts_with(o)), "the explored states of its shape");
        }
        let spawn = varying(&self.spawn, &|_| true, "the explored spawn objects")?;
        Ok(spawn_objs.iter().flat_map(|o| spawn.iter().map(|(below, r)| ([&o[..], below].concat(), *r))).collect())
    }
}

/// The per-shape constant lattice by FIXPOINT over (shape, region) nodes:
/// trace forward from the spawn with each shape's known constants PINNED,
/// INTERSECT each outcome's constants into its shape's lattice, re-trace a
/// shape that shrinks. Monotone (constant -> abstract only), so it
/// terminates. Every frame is traced at the run's level, the kernels'.
pub fn room_constant_lattice<A: GraphArith>(of: &Start<A>, threads: usize) -> Result<LatticeWalk<A>> {
    let opts = of.level;
    let (Tracer { mut it, chunks }, start, base) = of.boot()?;
    let (mut w, mut frontier) = WalkState::start(&mut it, &chunks, &start, &base, of)?;
    // THE ROUNDS: each traces its frontier in parallel against a lattice
    // snapshot; results apply in node order between rounds. Each frame is
    // bound in the worker arena it was traced in. Each worker holds its own
    // copy of the tracer (a `Tracer` is `Send`, not `Sync`).
    let pool = crate::par::Pool::new(threads).stack(128 << 20);
    let mut tracers: Vec<Tracer<A>> = (0..threads).map(|_| Tracer { it: it.clone(), chunks }).collect();
    let (mut traces, mut round) = (0usize, 0usize);
    let t_walk = std::time::Instant::now();
    while !frontier.is_empty() {
        round += 1;
        traces += frontier.len();
        ensure!(traces <= 20000, "constant-lattice fixpoint did not converge");
        let jobs = w.jobs(&frontier)?;
        // Per job a FRESH arena from its worker's copy, so a graph depends
        // on the job, not on the scheduling.
        let traced: Vec<WalkTraced<A>> = pool.map_on(&mut tracers, jobs.len(), |tr, i| walk_trace(&mut tr.clone(), &w.reps, &jobs[i], opts, w.grid, w.room0))?;
        let respawned = w.apply(&mut it, &chunks, &jobs, traced)?;
        if respawned {
            w.respawned()?;
        }
        frontier = w.frontier();
    }
    w.finish(format!("{traces} traces in {round} rounds, {:.1} s ({threads} workers)", t_walk.elapsed().as_secs_f64()))
}

/// THE WALK between its rounds (`room_constant_lattice`).
struct WalkState<A: GraphArith> {
    opts: Level,
    grid: Option<RegionGrid>,
    /// The start's room: an outcome in another is a terminal.
    room0: (i16, i16),
    reps: Reps<A>,
    no_player: NoPlayer<A>,
    start_key: ShapeKey,
    start_ivals: BTreeMap<Path, Option<(A::Lit, A::Lit)>>,
    /// Per shape, the constants every outcome reaching it agreed on.
    lattice: BTreeMap<ShapeKey, Consts<A>>,
    /// Each representative's state in the walk's own arena (what a job's
    /// paths, pins and bounds are read off).
    states: BTreeMap<ShapeKey, State<A>>,
    /// The regions each shape was reached in.
    regions: BTreeMap<ShapeKey, BTreeSet<Option<Region>>>,
    frames: BTreeMap<WalkNode, WalkFrame<A>>,
    refused: BTreeMap<WalkNode, String>,
    /// The nodes with a LIVE raise row (`Frame::raise` did not fold to false):
    /// where a Lua error was not proven unreachable, and the errors.
    raising: BTreeMap<WalkNode, BTreeSet<String>>,
    /// Per shape, input slots a reachable frame wrote an `rnd`-derived interval
    /// to, typed as interval inputs.
    ival_extra: BTreeMap<ShapeKey, BTreeSet<Path>>,
    /// The nodes to trace: reached and never traced; traced under what no
    /// longer holds (a constant dropped, a bound grown). The walk ends when
    /// there are none.
    fresh: BTreeSet<WalkNode>,
    stale: BTreeSet<WalkNode>,
    /// Where a constant last dropped (`frontier` traces it there first).
    probes: BTreeSet<WalkNode>,
}

impl<A: GraphArith> WalkState<A> {
    /// The walk at the start state (its no-player ranges, its own interval
    /// inputs, its shape's representative, constants and regions), and the
    /// first round's frontier: the start's regions.
    fn start(it: &mut Interp<Symbolic<A>>, chunks: &Chunks<A>, start: &State<A>, base: &State<A>, of: &Start<A>) -> Result<(Self, Vec<WalkNode>)> {
        let (grid, opts) = (of.grid, of.level);
        let mut reps = Reps::new(base, it.room.expect("boot loads the room"))?;
        let no_player = match grid {
            Some(_) => no_player_ranges(it, chunks, &reps, start, opts)?,
            None => NoPlayer::default(),
        };
        // The START state's own intervals (an `rnd` draw in `_init`) are interval
        // inputs at every level: no traced frame wrote them. Its representative
        // holds 0 there.
        let mut start_ivals: BTreeMap<Path, Option<(A::Lit, A::Lit)>> = Default::default();
        let mut start_rep = start.clone();
        for r in shapes::state_paths(start)? {
            for p in iface::scalars(start, &r)? {
                let Some(Value::Num(n)) = iface::get(start, &p) else { continue };
                if it.d.as_const(&n).is_some() {
                    continue;
                }
                // Under the loading jank the start's `rnd` draw has had one update (a
                // balloon's `offset += 0.01`, its `y` from `sin(offset)`): a function of a
                // literal. Its static range's hull stands for it, a superset of the
                // start's values, sound for level -1's lower bound.
                let lit = match it.d.graph.get(n).op {
                    crate::transpile::graph::Op::Const(lo, hi) => Some((lo, hi)),
                    _ => it.d.range_of(n).map(|iv| (A::lit(A::bounds(iv).0), A::lit(A::bounds(iv).1))),
                };
                start_ivals.insert(p.clone(), lit);
                let zero = it.d.int(0);
                iface::set(&mut start_rep, &p, Value::Num(zero))?;
            }
        }
        let start_rep = reps.block(&start_rep, &mut it.d, false)?;
        let sk = start_rep.shape_hash();
        let mut ival_extra: BTreeMap<ShapeKey, BTreeSet<Path>> = Default::default();
        if !start_ivals.is_empty() {
            ival_extra.insert(sk, start_ivals.keys().cloned().collect());
        }
        let lattice = BTreeMap::from([(sk, shapes::field_constants(start, &it.d, &opts)?)]);
        let states = BTreeMap::from([(sk, reps.state(&start_rep, &mut it.d)?)]);
        reps.blocks.insert(sk, start_rep);
        let start_regions = successor_regions(start, &mut it.d, grid)?;
        let regions = BTreeMap::from([(sk, start_regions.iter().copied().collect())]);
        let w = WalkState {
            opts,
            grid,
            room0: shapes::room_of(start, &it.d),
            reps,
            no_player,
            start_key: sk,
            start_ivals,
            lattice,
            states,
            regions,
            frames: Default::default(),
            refused: Default::default(),
            raising: Default::default(),
            ival_extra,
            fresh: Default::default(),
            stale: Default::default(),
            probes: Default::default(),
        };
        Ok((w, start_regions.into_iter().map(|r| (sk, r)).collect()))
    }

    /// The round's jobs: each frontier node's paths, pins, interval inputs
    /// and bounds (its region's square, or the no-player hull).
    fn jobs(&self, frontier: &[WalkNode]) -> Result<Vec<WalkJob<A>>> {
        frontier
            .iter()
            .map(|node| -> Result<WalkJob<A>> {
                let st = &self.states[&node.0];
                let roots = shapes::state_paths(st)?;
                let mut ival = widen::slots_where(st, self.opts, widen::interval_input);
                for p in self.ival_extra.get(&node.0).into_iter().flatten() {
                    if !ival.contains(p) {
                        ival.push(p.clone());
                    }
                }
                let pin = pins_of(&self.lattice[&node.0], &roots);
                let bounds = self.bounds(*node, &roots)?;
                let spawn = !widen::objects_of_type(st, game::PLAYER_SPAWN).is_empty();
                Ok(WalkJob { node: *node, roots, pin, ival, bounds, spawn })
            })
            .collect()
    }

    /// A node's bounds on its input slots `roots`: its region's square, or the
    /// no-player hull.
    fn bounds(&self, (k, region): WalkNode, roots: &[Path]) -> Result<InputRanges<A>> {
        let st = &self.states[&k];
        let mut bounds = match (self.grid, region, shapes::player_path(st)) {
            (Some(g), Some(r), Some(pl)) => g.bounds::<A>(&pl, r),
            (None, None, _) => Vec::new(),
            (Some(_), None, None) => self.no_player.bounds(k, st)?,
            (g, r, pl) => bail!("walk node {r:?} of a shape {} a player under grid {g:?}", if pl.is_some() { "with" } else { "without" }),
        };
        bounds.retain(|(p, _)| roots.contains(p));
        Ok(bounds)
    }

    /// The round's results, in node order: each node's frame, and each
    /// outcome into its shape's lattice, interval inputs and regions (a
    /// respawn explored into the no-player hulls). Returns whether a respawn
    /// was explored.
    fn apply(&mut self, it: &mut Interp<Symbolic<A>>, chunks: &Chunks<A>, jobs: &[WalkJob<A>], traced: Vec<WalkTraced<A>>) -> Result<bool> {
        let mut respawned = false;
        for (job, t) in jobs.iter().zip(traced) {
            match t {
                // A node that never traces is a MISSING KERNEL (an error
                // after the fixpoint). Its earlier frame goes too: it
                // was traced under pins since dropped.
                WalkTraced::Refused(e) => {
                    self.refused.insert(job.node, e);
                    self.frames.remove(&job.node);
                }
                WalkTraced::Traced { frame, bound, outs, raised } => {
                    if !raised.is_empty() {
                        self.raising.entry(job.node).or_default().extend(raised);
                    }
                    self.refused.remove(&job.node);
                    for o in outs {
                        respawned |= self.outcome(it, chunks, job.node, o)?;
                    }
                    // The frame binds the block its representative is.
                    let (shape, want) = (frame.in_rt2.shape_hash(), job.node.0);
                    ensure!(shape == want, "{:?}: the traced frame's input block has shape {shape:#x}, not {want:#x}", job.node);
                    self.frames.insert(job.node, WalkFrame { frame, bounds: job.bounds.clone(), bound });
                }
            }
        }
        Ok(respawned)
    }

    /// One live outcome of node `from` (`apply`): its new regions `fresh`,
    /// the nodes of a shape it narrows `stale`. True if it was a respawn
    /// entry, explored.
    fn outcome(&mut self, it: &mut Interp<Symbolic<A>>, chunks: &Chunks<A>, (k, region): WalkNode, o: WalkOutcome<A>) -> Result<bool> {
        let tk = o.key;
        // A RESPAWN entry: its no-player phase explored into the hulls (once
        // per entry); the shapes whose bounds grew are re-traced (`respawned`).
        let respawned = self.no_player.on && o.respawn && self.no_player.entries.insert(state_id(tk, &o.constants));
        if respawned {
            let entry = self.reps.state(&o.rep, &mut it.d)?;
            let (n, followed, ended) = explore_no_player(it, chunks, &self.reps, (tk, entry, o.constants.clone()), self.opts, &mut self.no_player, "a respawn's")?;
            eprintln!("[walk] respawn entry {}: {n} states explored, {followed} outcomes followed, {ended} reach the player", self.no_player.entries.len());
        }
        // Intervals beyond the boundary's widenings: inputs next frame.
        let mut new_ival = false;
        for p in o.ival {
            new_ival |= self.ival_extra.entry(tk).or_default().insert(p);
        }
        let changed = match self.lattice.get_mut(&tk) {
            None => {
                self.lattice.insert(tk, o.constants);
                self.states.insert(tk, self.reps.state(&o.rep, &mut it.d)?);
                self.reps.blocks.insert(tk, o.rep);
                true
            }
            Some(m) => {
                let before = m.len();
                m.retain(|p, v| o.constants.get(p) == Some(v));
                m.len() != before
            }
        };
        let reached = self.regions.entry(tk).or_default();
        if changed || new_ival {
            self.stale.extend(reached.iter().map(|r| (tk, *r)).filter(|n| !self.fresh.contains(n)));
            match tk == k {
                true => self.probes.extend([(k, region)]),
                false => self.probes.extend(o.regions.iter().map(|r| (tk, *r))),
            }
        }
        self.fresh.extend(o.regions.into_iter().filter(|r| reached.insert(*r)).map(|r| (tk, r)));
        Ok(respawned)
    }

    /// The next round's nodes. The order changes what the walk costs, not
    /// where it ends (everything it accumulates only ever narrows, or only
    /// grows): a trace under a constant that drops later is made again, so a
    /// drop is followed up at once, where it costs a trace or two - in the
    /// node it came from, and in the shapes without a player, one node each
    /// (a death, the respawn) - then new nodes are traced, the stale rest last.
    /// (Every room: 3.0 traces a node before this order, 1.1 to 2.7 with it.)
    fn frontier(&mut self) -> Vec<WalkNode> {
        let mut now: BTreeSet<WalkNode> = self.stale.iter().filter(|n| n.1.is_none() || self.probes.contains(n)).copied().collect();
        self.probes.clear();
        match (now.is_empty(), self.fresh.is_empty()) {
            // (With new nodes for the workers such a round leaves idle.)
            (false, _) => now.extend(self.fresh.iter().copied().take(16usize.saturating_sub(now.len()))),
            (true, false) => now = self.fresh.clone(),
            (true, true) => now = self.stale.clone(),
        }
        self.fresh.retain(|n| !now.contains(n));
        self.stale.retain(|n| !now.contains(n));
        now.into_iter().collect()
    }

    /// A respawn grew the no-player hulls: a no-player node traced under
    /// bounds that since changed is stale.
    fn respawned(&mut self) -> Result<()> {
        for (node, wf) in &self.frames {
            let st = &self.states[&node.0];
            if node.1.is_none() && shapes::player_path(st).is_none() && self.bounds(*node, &shapes::state_paths(st)?)? != wf.bounds {
                self.stale.insert(*node);
            }
        }
        Ok(())
    }

    /// The fixpoint reached (`rounds`: what it took, for the log): every
    /// reachable node has its frame, or the walk fails.
    fn finish(self, rounds: String) -> Result<LatticeWalk<A>> {
        // Every reachable node needs a frame, or the gap shows only at runtime.
        let nodes: Vec<WalkNode> = self.regions.iter().flat_map(|(k, rs)| rs.iter().map(move |r| (*k, *r))).collect();
        let missing: Vec<String> = nodes
            .iter()
            .filter(|node| !self.frames.contains_key(*node))
            .map(|node| format!("shape {:#x} region {:?}: {}", node.0, node.1, self.refused.get(node).map(String::as_str).unwrap_or("never traced")))
            .collect();
        if !missing.is_empty() {
            bail!(
                "the constant-lattice fixpoint could not trace {} of {} (shape, region) nodes:\n{}",
                missing.len(),
                nodes.len(),
                missing.join("\n")
            );
        }
        eprintln!("[walk] reached {} shapes in {} (shape, region) nodes: {rounds}", self.lattice.len(), nodes.len());
        if !self.raising.is_empty() {
            let why: BTreeSet<&String> = self.raising.values().flatten().collect();
            eprintln!("[walk] {} of {} (shape, region) nodes have a LIVE raise row (a Lua error the tracer could not rule out): {why:?}", self.raising.len(), nodes.len());
        }
        Ok(LatticeWalk { reps: self.states, frames: self.frames, room: self.room0, start_key: self.start_key, start_ivals: self.start_ivals })
    }
}

struct WalkJob<A: GraphArith> {
    node: WalkNode,
    roots: Vec<Path>,
    pin: Vec<(Path, Conc<A>)>,
    ival: Vec<Path>,
    bounds: InputRanges<A>,
    /// The shape has a `player_spawn`.
    spawn: bool,
}

/// A live outcome of a traced walk node, as the walk reads it.
struct WalkOutcome<A: GraphArith> {
    key: ShapeKey,
    constants: Consts<A>,
    ival: Vec<Path>,
    regions: Vec<Option<Region>>,
    /// The outcome as its shape's representative.
    rep: Rt2<A>,
    /// A RESPAWN entry: a state of the no-player phase from a node outside it
    /// (the room reloaded after a death).
    respawn: bool,
}

enum WalkTraced<A: GraphArith> {
    Refused(String),
    Traced {
        frame: Frame<A>,
        bound: std::result::Result<Bound<A>, String>,
        outs: Vec<WalkOutcome<A>>,
        /// The Lua errors the trace met, where `Frame::raise` did not fold to
        /// `false`.
        raised: Vec<String>,
    },
}

/// A walk node's converged frame, its bounds, and its binding.
pub struct WalkFrame<A: GraphArith> {
    pub frame: Frame<A>,
    pub bounds: InputRanges<A>,
    pub bound: std::result::Result<Bound<A>, String>,
}

fn walk_trace<A: GraphArith>(tr: &mut Tracer<A>, reps: &Reps<A>, job: &WalkJob<A>, opts: Level, grid: Option<RegionGrid>, room0: (i16, i16)) -> Result<WalkTraced<A>> {
    let st = reps.state(&reps.blocks[&job.node.0], &mut tr.it.d)?;
    let spec = TraceSpec { roots: &job.roots, pin: &job.pin, ival: &job.ival, bounds: &job.bounds, ..Default::default() };
    let f = match trace_frame(&mut tr.it, &tr.chunks, st, &spec) {
        Ok(f) => f,
        Err(e) => return Ok(WalkTraced::Refused(format!("{e:#}"))),
    };
    let mut outs = Vec::new();
    for o in &f.outs {
        // A non-constant room (-1) may hold this room's states: an error,
        // not skipped.
        let room = shapes::room_of(&o.st, &tr.it.d);
        ensure!(room.0 >= 0 && room.1 >= 0, "an outcome whose room is not a constant: {room:?}");
        // The room exit is a TERMINAL, recorded and not stepped: the next
        // room's objects belong to its own kernel set.
        if room != room0 {
            continue;
        }
        let constants = shapes::field_constants(&o.st, &tr.it.d, &opts)?;
        // An interval beyond the boundary's widenings came from `rnd`.
        let widened = widen::slots_where(&o.st, opts, |s| widen::interval_input(s) || widen::stores_widened(s));
        let mut ival = shapes::state_paths(&o.st)?;
        ival.retain(|p| !widened.contains(p) && matches!(iface::get(&o.st, p), Some(Value::Num(n)) if tr.it.d.is_interval(&n)));
        let regions = successor_regions(&o.st, &mut tr.it.d, grid)?;
        let spawn_phase = shapes::player_path(&o.st).is_none() && !widen::objects_of_type(&o.st, game::PLAYER_SPAWN).is_empty();
        let respawn = grid.is_some() && spawn_phase && !job.spawn;
        let rep = reps.block(&o.st, &mut tr.it.d, true)?;
        outs.push(WalkOutcome { key: rep.shape_hash(), constants, ival, regions, rep, respawn });
    }
    let bound = super::lower::bind(&f, &tr.it.d.graph).map_err(|e| format!("{e:#}"));
    // Decided HERE: `f.raise` names a node of this worker's arena.
    let can_raise = tr.it.d.decide(&f.raise) != Some(false);
    let raised = if can_raise { tr.it.raised.iter().map(|(_, why)| why.clone()).collect() } else { Vec::new() };
    Ok(WalkTraced::Traced { frame: f, bound, outs, raised })
}

/// A walk's tracer: each of its jobs traces in a copy.
#[derive(Clone)]
pub struct Tracer<A: GraphArith> {
    pub it: Interp<Symbolic<A>>,
    pub chunks: Chunks<A>,
}


pub struct LatticeWalk<A: GraphArith> {
    pub start_key: ShapeKey,
    /// Each shape's representative.
    pub reps: BTreeMap<ShapeKey, State<A>>,
    /// Per (shape, region), its converged frame, bounds and binding.
    pub frames: BTreeMap<WalkNode, WalkFrame<A>>,
    /// The start room.
    pub room: (i16, i16),
    /// The start state's own intervals by path, the literal or `None` (the
    /// representative holds a blanked point there; level -1 seeds from this). A
    /// path absent here holds its start value in the representative.
    pub start_ivals: BTreeMap<Path, Option<(A::Lit, A::Lit)>>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;

    /// The no-player chain ends quietly only at an `rnd` draw or a fork: a
    /// chain frame refused for any other reason (here the graph budget) is an
    /// error, never "no bounds".
    #[test]
    fn a_refused_no_player_chain_frame_is_an_error() {
        let (mut tr, start, base) = Start::<Fixed>::of(&crate::settings::Run::new(&Default::default(), Level::EXACT)).and_then(|s| s.boot()).expect("boot");
        tr.it.max_nodes = 1;
        let reps = Reps::new(&base, tr.it.room.expect("boot loads the room")).expect("the start's functions");
        let e = no_player_ranges(&mut tr.it, &tr.chunks, &reps, &start, Level::EXACT).err().expect("an error");
        assert!(format!("{e:#}").contains("no-player chain, frame 0"), "{e:#}");
    }
}
