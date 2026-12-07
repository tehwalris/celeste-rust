//! The constant-lattice WALK over a room's (shape, region) nodes: every frame
//! a kernel is built from (`lower` binds and lowers them),
//! with the no-player phase's ranges and the region key.

use std::collections::{btree_map, BTreeMap, BTreeSet};
use std::sync::Arc;

use anyhow::{bail, ensure, Result};

use celeste_core::arith::{Arithmetic, Interval};
use celeste_engine::runtime2::{Col, Rt2, AV};
use celeste_engine::shape::Anchors;

use super::domain::{Domain, Symbolic};
use super::frame::{End, Frame, TraceSpec, Tracer};
use super::lower::Bound;
use super::start::Start;
use super::{game, shapes, widen};
use crate::abstraction::Level;
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::Op;

/// A shape's constants, by cell.
type Consts<A> = BTreeMap<u32, AV<A>>;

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

    /// The bounds the kernel of region `r` is traced under, by cell of `b`, whose
    /// player is `pl` (16.16 constants, exact in every arithmetic).
    fn bounds<A: GraphArith>(&self, b: &Rt2<A>, pl: u32, r: Region) -> InputRanges<A> {
        const ONE: i32 = 1 << 16;
        let lit = |raw: i32| A::lit(A::from_fixed_raw(raw));
        let (rlo, rhi) = celeste_engine::widening::range::<A>(celeste_engine::widening::REM.0, celeste_engine::widening::REM.1);
        let rem = (A::lit(rlo), A::lit(rhi));
        let square = |i: i16| (lit(i as i32 * self.px * ONE), lit(((i as i32 + 1) * self.px - 1) * ONE));
        let speed = (lit(-self.speed * ONE), lit(self.speed * ONE));
        let bounds: [(&[&str], _); 6] = [
            (&["x"], square(r.ix)),
            (&["y"], square(r.iy)),
            (&["spd", "x"], speed),
            (&["spd", "y"], speed),
            // `move` leaves `rem` in `[-0.5, 0.5)`; bounding it bounds the move.
            (&[game::REM, "x"], rem),
            (&[game::REM, "y"], rem),
        ];
        bounds.into_iter().filter_map(|(f, range)| Some((b.slot(Some(pl), f)?, range))).collect()
    }
}

/// Input cells bounded to ranges (literals, inclusive).
pub type InputRanges<A> = Vec<(u32, (<A as Arithmetic>::Lit, <A as Arithmetic>::Lit))>;

/// A walk SHAPE: its block's shape hash (`Rt2::shape_hash`), what the
/// kernels are keyed by.
pub type ShapeKey = u64;

pub type WalkNode = (ShapeKey, Option<Region>);

/// A STATE AS THE WALK STEPS IT: a one-lane block, every scalar of it a
/// constant, its own (`state`: what a trace symbolizes) blanked but at the
/// start; and those of them a trace pins. A block is the same state in every
/// arena.
#[derive(Clone)]
struct Entry<A: GraphArith> {
    block: Rt2<A>,
    state: Vec<u32>,
    consts: Consts<A>,
}

impl<A: GraphArith> Entry<A> {
    /// Block `block` (not yet blanked), what cell `c` holds `value(c)`, if a
    /// constant.
    fn new(block: Rt2<A>, opts: Level, value: impl Fn(u32) -> Option<AV<A>>) -> Entry<A> {
        let state = shapes::state_cells(&block);
        // The cells the level's widenings store as other than one value per
        // state are never constants, whatever a trace computes: baked, a widened
        // block would not bind. Nor are the buttons: the start state's `false`
        // is no constant of the shape.
        let widened = block.slots_where(opts, widen::stores_widened);
        let baked = state.iter().filter(|c| !widened.contains(c) && !shapes::is_button(&block, **c));
        let consts = baked.filter_map(|&c| Some((c, value(c)?))).collect();
        Entry { block, state, consts }
    }

    /// The start.
    fn start(of: &Start<A>, opts: Level) -> Entry<A> {
        let drawn = |c: u32| of.draws.iter().any(|d| d.0 == c);
        Entry::new(of.block.clone(), opts, |c| Some(of.block.cols[c as usize].at(0)).filter(|_| !drawn(c)))
    }

    /// A frame's end, its nodes in `d`.
    fn of(end: &End<A>, d: &Symbolic<A>, opts: Level) -> Result<Entry<A>> {
        let mut value = vec![None; end.block.cols.len()];
        for (c, n, ty) in &end.fields {
            value[*c as usize] = if ty.is_bool() { d.decide(n).map(AV::Bool) } else { d.as_const(n).map(AV::Num) };
        }
        let mut e = Entry::new(end.block.clone(), opts, |c| value[c as usize]);
        let mut frozen = end.fields.iter().filter(|f| value[f.0 as usize].is_none() && !e.state.contains(&f.0));
        ensure!(frozen.next().is_none(), "a representative holds a program constant that is none");
        shapes::blank(&mut e.block, &e.state);
        Ok(e)
    }

    fn key(&self) -> ShapeKey {
        self.block.shape_hash()
    }

    /// Its IDENTITY: its shape and every constant, by cell and exact bits (a
    /// double's -0 and 0, equal to the cart's `==`, are two states).
    fn id(&self) -> StateId {
        let bits = |v: &AV<A>| match *v {
            AV::Num(n) => (true, n.raw().into()),
            v => (false, (v == AV::Bool(true)) as u64),
        };
        (self.key(), self.consts.iter().map(|(c, v)| (*c, bits(v))).collect())
    }
}

type StateId = (ShapeKey, Vec<(u32, (bool, u64))>);

/// The regions block `b`'s rows can be in (`None` without a grid or player):
/// every region the hull of the player's `x`/`y` (their `range`s) touches,
/// clamped to the screen plus one region. Over-covering only adds kernels.
fn successor_regions<A: GraphArith>(b: &Rt2<A>, grid: Option<RegionGrid>, mut range: impl FnMut(u32) -> Option<Interval<A>>) -> Result<Vec<Option<Region>>> {
    let (Some(g), Some(xy)) = (grid, shapes::player_xy(b)?) else { return Ok(vec![None]) };
    let window = (-(g.px as i64), 128 + g.px as i64 - 1);
    let mut hull = [(0i64, 0i64); 2];
    for (axis, c) in xy.into_iter().enumerate() {
        hull[axis] = match range(c).map(A::floor_hull) {
            Some((lo, hi)) => (lo.max(window.0), hi.min(window.1)),
            None => window,
        };
        ensure!(hull[axis].0 <= hull[axis].1, "{}: its range lies outside the screen window {window:?}", b.name_of(c));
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
fn no_player_ranges<A: GraphArith>(tr: &mut Tracer<A>, of: &Start<A>, start: &Entry<A>) -> Result<NoPlayer<A>> {
    if !start.block.player_objects().is_empty() {
        return Ok(NoPlayer::default());
    }
    let mut np = NoPlayer::default();
    // The chain runs with the fly fruit EXACT (unknown, its `fly` and `y` fork
    // every frame into outcomes); the fruit's fields bound nothing then.
    let (opts, fruit) = (of.level, of.level.fruit);
    let chain = Level { fruit: false, ..opts };
    // Only a phase run to its END, concretely, bounds anything. Two things
    // stop that and end the chain bounding nothing (said in the log): a start
    // holding an `rnd` draw (a balloon's `offset` without `--balloon-seeds`)
    // and a frame whose unpinned fields (the level's widened ones) fork it.
    // Every other refusal is an error.
    let run = (|| -> Result<bool> {
        if let Some(d) = of.draws.iter().find(|d| start.state.contains(&d.0)) {
            eprintln!("[walk] the start holds an `rnd` draw ({}): its no-player phase cannot run concretely, no hull bounds it", start.block.name_of(d.0));
            return Ok(false);
        }
        let mut e = Entry::start(of, chain);
        for k in 0..NO_PLAYER_FRAMES {
            np.note(&e, fruit);
            let spec = TraceSpec { level: Some(chain), ..TraceSpec::new(&e.state, &e.consts) };
            let f = tr.trace(&e.block, &spec).map_err(|e| e.context(format!("the start's no-player chain, frame {k}")))?;
            let end = match f.outs.as_slice() {
                [o] => &o.end,
                [] => bail!("the start's no-player chain, frame {k}: the frame has no outcome"),
                outs => {
                    eprintln!("[walk] the start's no-player chain forks into {} outcomes at frame {k}: no hull bounds its phase", outs.len());
                    return Ok(false);
                }
            };
            if !end.block.player_objects().is_empty() {
                return Ok(true);
            }
            e = Entry::of(end, &tr.it.d, chain)?;
        }
        bail!("the start's no-player phase did not reach the player within {NO_PLAYER_FRAMES} frames")
    })();
    if !run? {
        return Ok(NoPlayer::default());
    }
    np.on = true;
    let (n, followed, ended) = explore_no_player(tr, start, opts, &mut np, "the start's")?;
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
fn explore_no_player<A: GraphArith>(tr: &mut Tracer<A>, entry: &Entry<A>, opts: Level, np: &mut NoPlayer<A>, what: &str) -> Result<(usize, usize, usize)> {
    let mut seen: BTreeSet<StateId> = Default::default();
    let mut todo = vec![(entry.clone(), 0usize)];
    let (mut states, mut followed, mut ended) = (0usize, 0usize, 0usize);
    while let Some((e, depth)) = todo.pop() {
        if !seen.insert(e.id()) {
            continue;
        }
        states += 1;
        np.note(&e, opts.fruit);
        ensure!(depth < NO_PLAYER_FRAMES, "{what} no-player phase did not reach the player within {NO_PLAYER_FRAMES} frames");
        // The state's own unknowns (not the level's widened fields, not the
        // buttons the frame resets): no merge selects on them.
        let widened = e.block.slots_where(opts, widen::stores_widened);
        let unknown: Vec<u32> = e.state.iter().copied().filter(|c| !e.consts.contains_key(c) && !widened.contains(c) && !shapes::is_button(&e.block, *c)).collect();
        let spec = TraceSpec { merge_refused_on: &unknown, ..TraceSpec::new(&e.state, &e.consts) };
        let f = tr.trace(&e.block, &spec).map_err(|e| e.context(format!("{what} no-player state {depth} frames after its entry did not trace")))?;
        for o in &f.outs {
            followed += 1;
            if !o.end.block.player_objects().is_empty() {
                ended += 1;
                continue;
            }
            todo.push((Entry::of(&o.end, &tr.it.d, opts)?, depth + 1));
        }
    }
    Ok((states, followed, ended))
}

/// Each numeric field's hull (inclusive) over the explored states where it
/// was a constant; the fields some state held unknown.
type Hulls<K, A> = (BTreeMap<K, (A, A)>, BTreeSet<K>);

/// The no-player phase's hulls over every state explored (the start's chain
/// and each respawn's exploration), per shape (by cell) and the spawn
/// object's (`spawn_fields`). A field bounds its shape where its hull is not
/// one value and every explored state of the shape holds it a constant.
#[derive(Default)]
struct NoPlayer<A: GraphArith> {
    /// The start's chain reached the player: the hulls bound.
    on: bool,
    shapes: BTreeMap<ShapeKey, Hulls<u32, A>>,
    spawn: Hulls<String, A>,
    entries: BTreeSet<StateId>,
}

/// The spawn objects' cells, each by its name below its object.
fn spawn_fields<A: GraphArith>(b: &Rt2<A>) -> Vec<(u32, String)> {
    let mut out = Vec::new();
    for obj in b.objects_of_type(celeste_names::global(game::PLAYER_SPAWN)) {
        let own = b.name_of(obj);
        out.extend(shapes::below(b, obj).into_iter().filter_map(|c| Some((c, b.name_of(c).strip_prefix(&own)?.to_string()))));
    }
    out
}

impl<A: GraphArith> NoPlayer<A> {
    /// An explored state into the hulls (`fruit`: the level widens the fly
    /// fruit, whose fields bound nothing).
    fn note(&mut self, e: &Entry<A>, fruit: bool) {
        fn note<K: Ord, A: GraphArith>((hull, unknown): &mut Hulls<K, A>, k: K, constant: Option<&AV<A>>) {
            match constant {
                Some(&AV::Num(r)) => {
                    let e = hull.entry(k).or_insert((r, r));
                    *e = (if A::lt(r, e.0) { r } else { e.0 }, if A::lt(e.1, r) { r } else { e.1 });
                }
                _ => drop(unknown.insert(k)),
            }
        }
        let b = &e.block;
        let fruits = if fruit { b.objects_of_type(celeste_names::global("fly_fruit")) } else { Vec::new() };
        let unbound: Vec<u32> = fruits.into_iter().flat_map(|o| shapes::below(b, o)).collect();
        let spawn: BTreeMap<u32, String> = spawn_fields(b).into_iter().collect();
        let of_shape = self.shapes.entry(e.key()).or_default();
        for &c in e.state.iter().filter(|c| matches!(b.cols[**c as usize], Col::U(AV::Num(_))) && !unbound.contains(c)) {
            if let Some(name) = spawn.get(&c) {
                note(&mut self.spawn, name.clone(), e.consts.get(&c));
            }
            note(of_shape, c, e.consts.get(&c));
        }
    }

    /// A no-player state's bounds: its shape's hulls, else the spawn object's.
    /// A varying field some explored state holds unknown bounds nothing - FATAL
    /// for a field of the spawn, the phase the bounds are for.
    fn bounds(&self, e: &Entry<A>) -> Result<InputRanges<A>> {
        let mut out = InputRanges::<A>::new();
        let mut bound = |c: u32, hull: Option<&(A, A)>, unknown: bool, spawn: bool| -> Result<()> {
            match hull {
                Some(&(lo, hi)) if A::lt(lo, hi) && !unknown => out.push((c, (A::lit(lo), A::lit(hi)))),
                Some(&(lo, hi)) if A::lt(lo, hi) && spawn => bail!("THE NO-PLAYER BOUNDS: the spawn's {} varies over the explored states but one holds it unknown: no hull bounds it", e.block.name_of(c)),
                _ => {}
            }
            Ok(())
        };
        let spawn = spawn_fields(&e.block);
        match self.shapes.get(&e.key()) {
            Some((hull, unknown)) => e.state.iter().try_for_each(|c| bound(*c, hull.get(c), unknown.contains(c), spawn.iter().any(|s| s.0 == *c)))?,
            None => spawn.iter().try_for_each(|(c, name)| bound(*c, self.spawn.0.get(name), self.spawn.1.contains(name), true))?,
        }
        Ok(out)
    }
}

/// The per-shape constant lattice by FIXPOINT over (shape, region) nodes:
/// trace forward from the spawn with each shape's known constants PINNED,
/// INTERSECT each outcome's constants into its shape's lattice, re-trace a
/// shape that shrinks. Monotone (constant -> abstract only), so it
/// terminates. Every frame is traced at the run's level, the kernels'.
pub fn room_constant_lattice<A: GraphArith>(of: &Start<A>, threads: usize) -> Result<LatticeWalk<A>> {
    let mut tr = of.boot()?;
    let (mut w, mut frontier) = WalkState::start(&mut tr, of)?;
    // THE ROUNDS: each traces its frontier in parallel against a lattice
    // snapshot; results apply in node order between rounds. Each frame is
    // bound in the worker arena it was traced in. Each worker holds its own
    // copy of the tracer (a `Tracer` is `Send`, not `Sync`).
    let pool = crate::par::Pool::new(threads).stack(128 << 20);
    let mut tracers: Vec<Tracer<A>> = (0..threads).map(|_| tr.clone()).collect();
    let (mut traces, mut round) = (0usize, 0usize);
    let t_walk = std::time::Instant::now();
    while !frontier.is_empty() {
        round += 1;
        traces += frontier.len();
        ensure!(traces <= 20000, "constant-lattice fixpoint did not converge");
        let jobs = frontier.iter().map(|n| w.job(*n)).collect::<Result<Vec<_>>>()?;
        // Per job a FRESH arena from its worker's copy, so a graph depends
        // on the job, not on the scheduling.
        let traced: Vec<WalkTraced<A>> = pool.map_on(&mut tracers, jobs.len(), |tr, i| w.trace(&mut tr.clone(), &jobs[i]))?;
        let respawned = w.apply(&mut tr, jobs, traced)?;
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
    no_player: NoPlayer<A>,
    start_key: ShapeKey,
    start_ivals: BTreeMap<u32, Option<(A::Lit, A::Lit)>>,
    shapes: BTreeMap<ShapeKey, WalkShape<A>>,
    frames: BTreeMap<WalkNode, WalkFrame<A>>,
    refused: BTreeMap<WalkNode, String>,
    /// The nodes with a LIVE raise row (`Frame::raise` did not fold to false):
    /// where a Lua error was not proven unreachable, and the errors.
    raising: BTreeMap<WalkNode, BTreeSet<String>>,
    /// The nodes to trace: reached and never traced; traced under what no
    /// longer holds (a constant dropped, a bound grown). The walk ends when
    /// there are none.
    fresh: BTreeSet<WalkNode>,
    stale: BTreeSet<WalkNode>,
    /// Where a constant last dropped (`frontier` traces it there first).
    probes: BTreeSet<WalkNode>,
}

/// A shape the walk reached.
struct WalkShape<A: GraphArith> {
    /// Its REPRESENTATIVE: the first state that reached it, its constants those
    /// every outcome since agreed on.
    rep: Entry<A>,
    /// The regions it was reached in.
    regions: BTreeSet<Option<Region>>,
    /// The inputs a reachable frame wrote an `rnd`-derived interval to, typed
    /// as interval inputs.
    ival: BTreeSet<u32>,
}

impl<A: GraphArith> WalkState<A> {
    /// The walk at the start state (its no-player ranges, its own interval
    /// inputs, its shape), and the first round's frontier: the start's regions.
    fn start(tr: &mut Tracer<A>, of: &Start<A>) -> Result<(Self, Vec<WalkNode>)> {
        let (grid, opts) = (of.grid, of.level);
        let start = Entry::start(of, opts);
        let no_player = match grid {
            Some(_) => no_player_ranges(tr, of, &start)?,
            None => NoPlayer::default(),
        };
        // The START state's own intervals (an `rnd` draw in `_init`) are interval
        // inputs at every level: no traced frame wrote them. Its representative
        // holds 0 there.
        let mut start_ivals: BTreeMap<u32, Option<(A::Lit, A::Lit)>> = Default::default();
        for &(c, n) in of.draws.iter().filter(|d| start.state.contains(&d.0)) {
            // Under the loading jank the start's `rnd` draw has had one update (a
            // balloon's `offset += 0.01`, its `y` from `sin(offset)`): a function of a
            // literal. Its static range's hull stands for it, a superset of the
            // start's values, sound for level -1's lower bound.
            let lit = match tr.it.d.graph.get(n).op {
                Op::Const(lo, hi) => Some((lo, hi)),
                _ => tr.it.d.range_of(n).map(|iv| (A::lit(iv.lo), A::lit(iv.hi))),
            };
            start_ivals.insert(c, lit);
        }
        let sk = start.key();
        let regions = successor_regions(&start.block, grid, |c| if let AV::Num(n) = start.block.cols[c as usize].at(0) { Some(Interval::point(n)) } else { None })?;
        let shape = WalkShape { rep: start, regions: regions.iter().copied().collect(), ival: start_ivals.keys().copied().collect() };
        let w = WalkState {
            opts,
            grid,
            room0: of.room,
            no_player,
            start_key: sk,
            start_ivals,
            shapes: BTreeMap::from([(sk, shape)]),
            frames: Default::default(),
            refused: Default::default(),
            raising: Default::default(),
            fresh: Default::default(),
            stale: Default::default(),
            probes: Default::default(),
        };
        Ok((w, regions.into_iter().map(|r| (sk, r)).collect()))
    }

    /// A frontier node's job: its interval inputs and bounds.
    fn job(&self, node: WalkNode) -> Result<WalkJob<A>> {
        let shape = &self.shapes[&node.0];
        let mut ival = shape.rep.block.slots_where(self.opts, widen::interval_input);
        ival.extend(&shape.ival);
        Ok(WalkJob { node, ival, bounds: self.bounds(node)? })
    }

    /// A node's bounds on its inputs: its region's square, or the no-player
    /// hull.
    fn bounds(&self, (k, region): WalkNode) -> Result<InputRanges<A>> {
        let rep = &self.shapes[&k].rep;
        let mut bounds = match (self.grid, region, rep.block.player_objects().first()) {
            (Some(g), Some(r), Some(pl)) => g.bounds(&rep.block, *pl, r),
            (None, None, _) => Vec::new(),
            (Some(_), None, None) => self.no_player.bounds(rep)?,
            (g, r, pl) => bail!("walk node {r:?} of a shape {} a player under grid {g:?}", if pl.is_some() { "with" } else { "without" }),
        };
        bounds.retain(|(c, _)| rep.state.contains(c));
        Ok(bounds)
    }

    /// The round's results, in node order: each node's frame, and each
    /// outcome into its shape's lattice, interval inputs and regions (a
    /// respawn explored into the no-player hulls). Returns whether a respawn
    /// was explored.
    fn apply(&mut self, tr: &mut Tracer<A>, jobs: Vec<WalkJob<A>>, traced: Vec<WalkTraced<A>>) -> Result<bool> {
        let mut respawned = false;
        for (job, t) in jobs.into_iter().zip(traced) {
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
                        respawned |= self.outcome(tr, job.node, o)?;
                    }
                    self.frames.insert(job.node, WalkFrame { frame, bounds: job.bounds, bound });
                }
            }
        }
        Ok(respawned)
    }

    /// One live outcome of node `from` (`apply`): its new regions `fresh`,
    /// the nodes of a shape it narrows `stale`. True if it was a respawn
    /// entry, explored.
    fn outcome(&mut self, tr: &mut Tracer<A>, (k, region): WalkNode, o: WalkOutcome<A>) -> Result<bool> {
        let tk = o.entry.key();
        // A RESPAWN entry: its no-player phase explored into the hulls (once
        // per entry); the shapes whose bounds grew are re-traced (`respawned`).
        let respawned = self.no_player.on && o.respawn && self.no_player.entries.insert(o.entry.id());
        if respawned {
            let (n, followed, ended) = explore_no_player(tr, &o.entry, self.opts, &mut self.no_player, "a respawn's")?;
            eprintln!("[walk] respawn entry {}: {n} states explored, {followed} outcomes followed, {ended} reach the player", self.no_player.entries.len());
        }
        let (changed, reached) = match self.shapes.entry(tk) {
            btree_map::Entry::Vacant(v) => (true, &mut v.insert(WalkShape { rep: o.entry, regions: Default::default(), ival: o.ival }).regions),
            btree_map::Entry::Occupied(s) => {
                let s = s.into_mut();
                let before = (s.rep.consts.len(), s.ival.len());
                s.rep.consts.retain(|c, v| o.entry.consts.get(c) == Some(v));
                // Intervals beyond the boundary's widenings: inputs next frame.
                s.ival.extend(o.ival);
                (before != (s.rep.consts.len(), s.ival.len()), &mut s.regions)
            }
        };
        if changed {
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
            if node.1.is_none() && self.shapes[&node.0].rep.block.player_objects().is_empty() && self.bounds(*node)? != wf.bounds {
                self.stale.insert(*node);
            }
        }
        Ok(())
    }

    /// The fixpoint reached (`rounds`: what it took, for the log): every
    /// reachable node has its frame, or the walk fails.
    fn finish(self, rounds: String) -> Result<LatticeWalk<A>> {
        // Every reachable node needs a frame, or the gap shows only at runtime.
        let nodes: Vec<WalkNode> = self.shapes.iter().flat_map(|(k, s)| s.regions.iter().map(move |r| (*k, *r))).collect();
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
        eprintln!("[walk] reached {} shapes in {} (shape, region) nodes: {rounds}", self.shapes.len(), nodes.len());
        if !self.raising.is_empty() {
            let why: BTreeSet<&String> = self.raising.values().flatten().collect();
            eprintln!("[walk] {} of {} (shape, region) nodes have a LIVE raise row (a Lua error the tracer could not rule out): {why:?}", self.raising.len(), nodes.len());
        }
        let reps = self.shapes.into_iter().map(|(k, s)| (k, s.rep.block)).collect();
        Ok(LatticeWalk { reps, frames: self.frames, room: self.room0, start_key: self.start_key, start_ivals: self.start_ivals })
    }
}

struct WalkJob<A: GraphArith> {
    node: WalkNode,
    ival: Vec<u32>,
    bounds: InputRanges<A>,
}

/// A live outcome of a traced walk node, as the walk reads it.
struct WalkOutcome<A: GraphArith> {
    entry: Entry<A>,
    ival: BTreeSet<u32>,
    regions: Vec<Option<Region>>,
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

impl<A: GraphArith> WalkState<A> {
    /// Trace a job, in `tr`'s arena.
    fn trace(&self, tr: &mut Tracer<A>, job: &WalkJob<A>) -> Result<WalkTraced<A>> {
        let rep = &self.shapes[&job.node.0].rep;
        let spec = TraceSpec { ival: &job.ival, bounds: &job.bounds, ..TraceSpec::new(&rep.state, &rep.consts) };
        let f = match tr.trace(&rep.block, &spec) {
            Ok(f) => f,
            Err(e) => return Ok(WalkTraced::Refused(format!("{e:#}"))),
        };
        // The ends the frame was traced to, each once (the split pass makes
        // several outcomes of one).
        let mut ends: Vec<&Arc<End<A>>> = Vec::new();
        for o in &f.outs {
            if !ends.iter().any(|e| Arc::ptr_eq(e, &o.end)) {
                ends.push(&o.end);
            }
        }
        let spawning = |b: &Rt2<A>| !b.objects_of_type(celeste_names::global(game::PLAYER_SPAWN)).is_empty();
        let mut outs = Vec::new();
        for end in ends {
            // A room that is no constant may be this room's: an error, not
            // skipped.
            let coord = |c: u32| end.node(c).and_then(|n| tr.it.d.as_const(&n)).and_then(A::as_i16);
            let Some([Some(x), Some(y)]) = Anchors::room_of(&end.block).map(|xy| xy.map(coord)) else { bail!("an outcome whose room is not a constant") };
            // The room exit is a TERMINAL, recorded and not stepped: the next
            // room's objects belong to its own kernel set.
            if (x, y) != self.room0 {
                continue;
            }
            let entry = Entry::of(end, &tr.it.d, self.opts)?;
            // An interval beyond the boundary's widenings came from `rnd`.
            let widened = end.block.slots_where(self.opts, |s| widen::interval_input(s) || widen::stores_widened(s));
            let drawn = |c: u32, n, ty: crate::transpile::graph::Ty| !ty.is_bool() && tr.it.d.is_interval(n) && !widened.contains(&c) && entry.state.contains(&c);
            let ival = end.fields.iter().filter(|(c, n, ty)| drawn(*c, n, *ty)).map(|f| f.0).collect();
            let regions = successor_regions(&end.block, self.grid, |c| end.node(c).and_then(|n| tr.it.d.range_of(n)))?;
            let spawn_phase = end.block.player_objects().is_empty() && spawning(&end.block);
            outs.push(WalkOutcome { entry, ival, regions, respawn: self.grid.is_some() && spawn_phase && !spawning(&rep.block) });
        }
        let bound = super::lower::bind(&f, &tr.it.d.graph).map_err(|e| format!("{e:#}"));
        // Decided HERE: `f.raise` names a node of this worker's arena.
        let can_raise = tr.it.d.decide(&f.raise) != Some(false);
        let raised = if can_raise { tr.it.raised.iter().map(|(_, why)| why.clone()).collect() } else { Vec::new() };
        Ok(WalkTraced::Traced { frame: f, bound, outs, raised })
    }
}

pub struct LatticeWalk<A: GraphArith> {
    pub start_key: ShapeKey,
    /// Each shape's representative.
    pub reps: BTreeMap<ShapeKey, Rt2<A>>,
    /// Per (shape, region), its converged frame, bounds and binding.
    pub frames: BTreeMap<WalkNode, WalkFrame<A>>,
    /// The start room.
    pub room: (i16, i16),
    /// The start state's own intervals by cell, the literal or `None` (the
    /// representative holds a blanked point there; level -1 seeds from this). A
    /// cell absent here holds its start value in the representative.
    pub start_ivals: BTreeMap<u32, Option<(A::Lit, A::Lit)>>,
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
        let of = Start::<Fixed>::of(&crate::settings::Run::new(&Default::default(), Level::EXACT)).expect("the start");
        let mut tr = of.boot().expect("boot");
        tr.it.max_nodes = 1;
        let e = no_player_ranges(&mut tr, &of, &Entry::start(&of, Level::EXACT)).err().expect("an error");
        assert!(format!("{e:#}").contains("no-player chain, frame 0"), "{e:#}");
    }
}
