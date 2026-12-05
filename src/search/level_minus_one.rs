//! LEVEL -1 (plans/level-minus-one.md): a POSITION-ONLY cost-to-go table of
//! the start room from the traced frames (`table`, cached on disk): the
//! search's filter (`--level-minus-one H,S`), checked by `probe`.
//!
//! A node is (heap shape, cell of the player or spawn); every other input is
//! a range or unknown per shape (`rem` [-0.5, 0.5), speed [-S, S], the rest
//! discovered). A frame: the shape's traced frame, `move` forks resolved per
//! configuration, evaluated over the ranges (undecided selects JOIN, buttons
//! unknown); an outcome not definitely dead is a successor at the cells its
//! position hull covers, another room the EXIT; `d(node)` is the fewest
//! frames to an exit.
//!
//! It over-approximates the game only under three CHECKED premises:
//! * INDUCTIVE RANGES: successors lie in their shape's ranges and pins; a
//!   range that does not widens, a pin that fails is dropped, and passes
//!   repeat to a fixpoint.
//! * NO `error` on a live outcome (`Known`/`ForkOk` read as true: selects
//!   are joined and fork spans checked directly); anything else is reported.
//! * Every position hull has whole endpoints.
//!
//! Two exact refinements keep what a hull forgets: literal-interval slots
//! (`Shape::lits`) and selects lifted out of the ops above them (`lift`).
//! THE SPAWN is a chain from the start; a DEATH has no edge and costs the
//! respawn (`sound_d`); cells outside `WINDOW` are clipped and counted.
//! `probe` checks a tree's recorded transitions against the table.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::{Path as FsPath, PathBuf};

use anyhow::{anyhow, bail, ensure, Result};

use celeste_core::arith::Arithmetic;

use crate::trace::domain::{Domain, Symbolic};
use crate::trace::heap::Value;
use crate::trace::iface::{self, Conc, Path, Step};
use crate::trace::walk::{LatticeWalk, ShapeKey, Tracer};
use crate::trace::state::State;
use crate::trace::widen::field;
use crate::transpile::garith::{value_box, GraphArith};
use crate::transpile::eval::{eval, Lanes, Val};
use crate::transpile::graph::{Cut, Graph, NodeId, Op};
use celeste_core::room::Room;

/// A report line, to the report and at once to stderr (a run is minutes).
macro_rules! say {
    ($rep:expr, $($a:tt)*) => {{
        let s = format!($($a)*);
        eprintln!("{s}");
        $rep.push_str(&s);
        $rep.push('\n');
        Ok::<(), anyhow::Error>(())
    }};
}

/// An inclusive range in the TOTAL order (a double's `-0` below `0`), so a
/// range holds its lanes' bits, not only their values.
type Range<A> = (A, A);

/// The range every object's `rem` is seeded with and must stay in.
fn rem_range<A: GraphArith>() -> Range<A> {
    celeste_engine::widening::range::<A>(celeste_engine::widening::REM.0, celeste_engine::widening::REM.1)
}

/// `a < b` in the total order (exact: every value is an exact double).
fn below<N: Arithmetic>(a: N, b: N) -> bool {
    a.to_f64().total_cmp(&b.to_f64()).is_lt()
}

fn least<N: Arithmetic>(a: N, b: N) -> N {
    if below(b, a) {
        b
    } else {
        a
    }
}

fn most<N: Arithmetic>(a: N, b: N) -> N {
    if below(a, b) {
        b
    } else {
        a
    }
}

/// A successor box larger than this (cells) is refused as a finding.
const MAX_BOX: i64 = 4096;

/// Violations kept as messages (and reported); the rest are only counted.
const VIOLATIONS_KEPT: usize = 12;

/// The window successor cells are kept in (the room +/- 16 px; a real player
/// stays in x [-1, 121], y [-4, 128]); beyond it is CLIPPED and counted.
const WINDOW: (i64, i64) = (-16, 143);

/// The "no located object" coordinate (a death's countdown).
const NONE: i16 = i16::MIN;

pub struct Opts {
    /// The player's speed range per axis, whole pixels per frame.
    pub spd_px: i32,
    pub level_dir: PathBuf,
    pub ceiling: u32,
    pub from: u32,
    pub to: u32,
    /// The tree's marks at `ceiling`: winning states the table may not call too late.
    pub marks: Option<PathBuf>,
    pub threads: usize,
}

/// What flowed into one input slot of a shape, joined over the edges.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Obs<A: GraphArith> {
    Num(A, A),
    /// A LITERAL interval every lane holds (an `rnd` draw), not a hull.
    Lit(A, A),
    Bool { f: bool, t: bool, u: bool },
}

impl<A: GraphArith> Obs<A> {
    fn of(v: Val<A>) -> Obs<A> {
        match v {
            Val::Num(i) => {
                let (lo, hi) = A::bounds(i);
                Obs::Num(lo, hi)
            }
            Val::Bool(Some(false)) => Obs::Bool { f: true, t: false, u: false },
            Val::Bool(Some(true)) => Obs::Bool { f: false, t: true, u: false },
            Val::Bool(None) => Obs::Bool { f: false, t: false, u: true },
        }
    }
    fn hull(self) -> Obs<A> {
        match self {
            Obs::Lit(a, b) => Obs::Num(a, b),
            o => o,
        }
    }
    fn join(self, o: Obs<A>) -> Result<Obs<A>> {
        Ok(match (self, o) {
            (Obs::Lit(a, b), Obs::Lit(c, d)) if (a, b) == (c, d) => Obs::Lit(a, b),
            (Obs::Num(a, b) | Obs::Lit(a, b), Obs::Num(c, d) | Obs::Lit(c, d)) => Obs::Num(least(a, c), most(b, d)),
            (Obs::Bool { f, t, u }, Obs::Bool { f: g, t: s, u: v }) => Obs::Bool { f: f || g, t: t || s, u: u || v },
            _ => bail!("a slot observed as both a number and a boolean"),
        })
    }
}

fn px<N: Arithmetic>(v: N) -> f64 {
    v.to_f64()
}

/// Widen `seed` to contain `obs`: the hull, or with `jump` (a slot that grew
/// twice) the moved end to the extreme, so unbounded growth converges.
fn widen<A: GraphArith>(seed: Range<A>, obs: Range<A>, jump: bool) -> Range<A> {
    let (min, max) = A::bounds(A::unknown());
    let lo = if below(obs.0, seed.0) { if jump { min } else { obs.0 } } else { seed.0 };
    let hi = if below(seed.1, obs.1) { if jump { max } else { obs.1 } } else { seed.1 };
    (lo, hi)
}

/// Does `st` certainly not hold `room`'s berry (`got_fruit[1 +
/// level_index()]` nil or false)? An unknown may be true: the exit stays.
fn berry_left_behind<A: GraphArith>(st: &State<Symbolic<A>>, d: &Symbolic<A>, room: (i16, i16)) -> bool {
    let Some(Value::Table(t)) = iface::get(st, &[iface::key("got_fruit")]) else { return true };
    let k = 1 + crate::game_runner::level_index(room.0, room.1);
    let tab = &st.heap.tables[&t];
    let v = tab.ints.get(&k).or_else(|| tab.arr.get(k as usize - 1));
    match v {
        None | Some(Value::Nil) => true,
        Some(Value::Bool(b)) => d.decide(b) == Some(false),
        Some(_) => false,
    }
}

/// The player, else the player spawn (`shape::Anchors`' position rule).
fn located_object<A: GraphArith>(st: &State<Symbolic<A>>) -> Option<Path> {
    crate::trace::shapes::player_path(st).or_else(|| crate::trace::widen::objects_of_type(st, "player_spawn").into_iter().next())
}

fn is_rem(p: &Path) -> bool {
    p.len() == 4 && p[0] == iface::key("objects") && p[2] == iface::key("rem")
}

fn motion_paths<A: GraphArith>(st: &State<Symbolic<A>>) -> Vec<Path> {
    let Some(Value::Table(objects)) = iface::get(st, &[iface::key("objects")]) else { return Vec::new() };
    let mut out = Vec::new();
    for i in 0..st.heap.tables[&objects].arr.len() {
        let base = vec![iface::key("objects"), Step::Idx(i)];
        for sub in ["rem", "spd"] {
            for ax in ["x", "y"] {
                let p = field(&base, &[sub, ax]);
                if matches!(iface::get(st, &p), Some(Value::Num(_))) {
                    out.push(p);
                }
            }
        }
    }
    out
}

#[derive(Clone)]
enum Seed<A: GraphArith> {
    Pin(Conc<A>),
    /// The located object's `x` / `y`: the node's pixel, or its lattice pin
    /// (the bits every lane holds; a pixel's value box holds `-0` too).
    X(Option<A>),
    Y(Option<A>),
    Range(Path),
    Unknown,
}

enum Target {
    Exit,
    Shape { id: usize, located: bool },
}

struct OutSpec {
    target: Target,
    /// The observation slot of each output field (`Table::obs_keys`).
    fields: Vec<usize>,
}

struct Roots {
    live: NodeId,
    error: NodeId,
    xy: Option<(NodeId, NodeId)>,
    fields: Vec<NodeId>,
}

/// What a fork splits at: `flr` (`Fork` of the floors or the whole numbers)
/// or `flr(x + 1/2)` (of the rounds, the doubles' `__split_by_round`).
#[derive(Clone, Copy, PartialEq, Debug)]
enum ForkAt {
    Floor,
    Round,
}

struct Config {
    outs: Vec<Roots>,
    operands: Vec<(u8, ForkAt, NodeId)>,
}

struct Spec<A: GraphArith> {
    graph: Graph<A>,
    configs: Vec<Config>,
}

/// A shape's frame before specialization.
struct Cone<A: GraphArith> {
    graph: Graph<A>,
    roots: Vec<Roots>,
    forks: BTreeMap<u8, (ForkAt, NodeId)>,
    /// `(fork, arity)` of every fork in `forks`.
    arities: Vec<(u8, u8)>,
    n_forks: u8,
}

struct Traced<A: GraphArith> {
    seeds: Vec<Seed<A>>,
    outs: Vec<OutSpec>,
    /// The frame as traced, specialized: every node's first evaluation.
    plain: Spec<A>,
    /// The frame with every select LIFTED (~25x larger), built lazily for
    /// nodes whose plain evaluation is in violation (`eval_node`).
    precise: std::sync::OnceLock<Spec<A>>,
    /// Which trace this is (`TRACES`), part of a node's signature (`Table::sig`).
    generation: u64,
    cone: Cone<A>,
    /// The static ranges it was traced under (the arities' source).
    bounds: BTreeMap<Path, Range<A>>,
    pins: BTreeMap<Path, Conc<A>>,
    stats: String,
}

struct Shape<A: GraphArith> {
    key: ShapeKey,
    ranges: BTreeMap<Path, Range<A>>,
    /// `rnd`-derived ranges every lane holds as a LITERAL (`Obs::Lit`), read
    /// as that literal so a lane's own ends stay exact.
    lits: BTreeSet<Path>,
    /// Ranges from a blanked representative (0): the first observation
    /// REPLACES them rather than joining the 0 in.
    unseeded: BTreeSet<Path>,
    demoted: BTreeSet<Path>,
    traced: Option<Traced<A>>,
}

#[derive(Default)]
struct NodeOut {
    /// `(target shape, box)`; `usize::MAX` is the exit.
    succ: Vec<(usize, Option<(i16, i16, i16, i16)>)>,
    clipped: bool,
}

struct Acc<A: GraphArith> {
    obs: Vec<Option<Obs<A>>>,
    /// Successors clipped to `WINDOW`, per target shape.
    clipped: Vec<u64>,
    violations: Vec<String>,
    n_violations: usize,
    /// Nodes answered by the precise frame (`Traced::precise`).
    precise: usize,
}

struct Table<'a, A: GraphArith> {
    lw: &'a LatticeWalk<A>,
    room0: (i16, i16),
    /// 100% (`Category::hundred`): a successor that leaves the berry behind is no exit.
    hundred: bool,
    spd_px: i16,
    shapes: Vec<Shape<A>>,
    by_key: HashMap<ShapeKey, usize>,
    obs_keys: Vec<(usize, Path)>,
    obs_index: BTreeMap<(usize, Path), usize>,
}

impl<A: GraphArith> Table<'_, A> {
    fn shape_id(&mut self, key: ShapeKey) -> Result<usize> {
        if let Some(&i) = self.by_key.get(&key) {
            return Ok(i);
        }
        ensure!(self.lw.reps.contains_key(&key), "an outcome shape the lattice walk never reached: {key:#x}");
        let i = self.shapes.len();
        self.shapes.push(Shape { key, ranges: BTreeMap::new(), lits: BTreeSet::new(), unseeded: BTreeSet::new(), demoted: BTreeSet::new(), traced: None });
        self.by_key.insert(key, i);
        Ok(i)
    }

    /// May slot `p` be a literal (`Shape::lits`)? `rnd`-derived, never motion.
    fn lit_slot(&self, key: ShapeKey, p: &Path) -> bool {
        let motion = p.len() == 4 && p[0] == iface::key("objects") && (p[2] == iface::key("rem") || p[2] == iface::key("spd"));
        !motion && self.lw.ival_extra.get(&key).is_some_and(|s| s.contains(p))
    }

    fn obs_slot(&mut self, shape: usize, p: &Path) -> usize {
        if let Some(&i) = self.obs_index.get(&(shape, p.clone())) {
            return i;
        }
        let i = self.obs_keys.len();
        self.obs_keys.push((shape, p.clone()));
        self.obs_index.insert((shape, p.clone()), i);
        i
    }

    /// Trace shape `id` under its ranges and pins, specialized.
    fn trace(&mut self, tr: &mut Tracer<A>, id: usize) -> Result<()> {
        let t0 = std::time::Instant::now();
        let key = self.shapes[id].key;
        let st = self.lw.reps[&key].clone();
        let roots = crate::trace::shapes::state_paths(&st)?;
        let pins: BTreeMap<Path, Conc<A>> = self.lw.lattice[&key]
            .iter()
            .filter(|(p, _)| roots.iter().any(|r| r == *p) && !self.shapes[id].demoted.contains(*p))
            .map(|(p, c)| (p.clone(), *c))
            .collect();
        let player = crate::trace::shapes::player_path(&st);
        let located = located_object(&st);
        let (xp, yp) = match &located {
            Some(o) => (Some(field(o, &["x"])), Some(field(o, &["y"]))),
            None => (None, None),
        };
        // Seed unpinned numeric slots: an earlier pass's range, else the
        // player's rem/speed bounds, else the representative's value.
        for p in &roots {
            if pins.contains_key(p) || self.shapes[id].ranges.contains_key(p) || Some(p) == xp.as_ref() || Some(p) == yp.as_ref() {
                continue;
            }
            let Some(Value::Num(n)) = iface::get(&st, p) else { continue };
            let is_player = |f: &str| player.as_ref().is_some_and(|pl| *p == field(pl, &[f, "x"]) || *p == field(pl, &[f, "y"]));
            // The start state's OWN interval (its representative holds a
            // blank there). A slot only a later frame writes an interval to
            // (`ival_extra`: a balloon's bob) holds its start value.
            let start_ival = key == self.lw.start_key && self.lw.start_ivals.contains_key(p);
            let r = if start_ival {
                let (lo, hi) = self.lw.start_ivals[p].ok_or_else(|| anyhow!("{key:#x}: the start state's interval {} is not a literal range", iface::show(p)))?;
                ensure!(self.lit_slot(key, p), "{key:#x}: the start state's interval {} is not an `rnd` slot", iface::show(p));
                self.shapes[id].lits.insert(p.clone());
                (A::from_lit(lo), A::from_lit(hi))
            } else if is_player("rem") {
                rem_range::<A>()
            } else if is_player("spd") {
                (A::from_i16(-self.spd_px), A::from_i16(self.spd_px))
            } else {
                let v = tr.it.d.as_const(&n).ok_or_else(|| anyhow!("{key:#x}: {} is not a constant in the representative", iface::show(p)))?;
                if key != self.lw.start_key {
                    self.shapes[id].unseeded.insert(p.clone());
                }
                (v, v)
            };
            self.shapes[id].ranges.insert(p.clone(), r);
        }
        // Interval inputs: unpinned rem and speed (`move` forks), and the boundary's.
        let mut ival: Vec<Path> = Vec::new();
        let mut bounds: BTreeMap<Path, Range<A>> = BTreeMap::new();
        for p in motion_paths(&st) {
            if pins.contains_key(&p) {
                continue;
            }
            bounds.insert(p.clone(), self.shapes[id].ranges[&p]);
            ival.push(p);
        }
        // Every level's interval inputs (the player's `rem`, a live fruit's
        // `y`/`off`), so a kernel expecting `num` binds.
        let always = crate::trace::widen::slots_where(&st, crate::abstraction::Level::EXACT, crate::trace::widen::interval_input);
        for p in always.into_iter().chain(self.lw.ival_extra.get(&key).into_iter().flatten().cloned()) {
            if !pins.contains_key(&p) && !ival.contains(&p) {
                ival.push(p);
            }
        }
        let pin_list: Vec<(Path, Conc<A>)> = pins.iter().map(|(p, c)| (p.clone(), *c)).collect();
        let bound_list: Vec<(Path, (A::Lit, A::Lit))> = bounds.iter().map(|(p, r)| (p.clone(), (A::lit(r.0), A::lit(r.1)))).collect();
        // A fly fruit as the `f` level widens it (exact, it outgrows every range and fork arity):
        // only the player is measured, so that only weakens d; the spawn
        // prefix (no player) stays exact. `level_minus_one`: move forks take
        // the ranges' full width, undecided selects stay selects (joined).
        let fruit = player.is_some() && !crate::trace::widen::objects_of_type(&st, "fly_fruit").is_empty();
        let level = crate::abstraction::Level { fruit, ..tr.it.d.level };
        let spec = crate::trace::frame::TraceSpec { roots: &roots, pin: &pin_list, ival: &ival, bounds: &bound_list, level: Some(level), level_minus_one: true, ..Default::default() };
        let f = match crate::trace::frame::trace_frame(&mut tr.it, tr.chunks, st.clone(), &spec) {
            Ok(f) => f,
            // Refused while tracing, at the fork past the cap (`Symbolic::count_configs`).
            Err(e) => match tr.it.d.frame.over_configs.take() {
                Some((n, arities)) => return Err(too_many_configs(id, n, &arities)),
                None => bail!("level -1 trace of shape {id}: {e:#}"),
            },
        };
        let t_trace = t0.elapsed();
        let n_slots = f.iface.slots.len();
        let seeds: Vec<Seed<A>> = f
            .iface
            .slots
            .iter()
            .zip(&f.iface.init)
            .map(|(p, c)| {
                let pinned = || match pins.get(p) {
                    Some(Conc::Num(v)) => Some(*v),
                    _ => None,
                };
                if Some(p) == xp.as_ref() {
                    Seed::X(pinned())
                } else if Some(p) == yp.as_ref() {
                    Seed::Y(pinned())
                } else if let Some(c) = pins.get(p) {
                    Seed::Pin(*c)
                } else {
                    match c {
                        Conc::Num(_) => Seed::Range(p.clone()),
                        Conc::Bool(_) => Seed::Unknown,
                    }
                }
            })
            .collect();
        ensure!(located.is_none() || seeds.iter().filter(|s| matches!(s, Seed::X(_) | Seed::Y(_))).count() == 2, "shape {id}: the located object's x/y are not input slots");

        let d = &tr.it.d;
        let mut outs: Vec<OutSpec> = Vec::new();
        let mut roots_old: Vec<Roots> = Vec::new();
        for o in &f.outs {
            let room = crate::trace::shapes::room_of(&o.st, d);
            ensure!(room.0 >= 0 && room.1 >= 0, "shape {id}: an outcome whose room is not a constant");
            if room != self.room0 {
                // 100%: an exit that certainly leaves the berry behind wins
                // nothing - the run ends there, no successor.
                if self.hundred && berry_left_behind(&o.st, d, self.room0) {
                    continue;
                }
                outs.push(OutSpec { target: Target::Exit, fields: Vec::new() });
                roots_old.push(Roots { live: o.guard, error: o.error, xy: None, fields: Vec::new() });
                continue;
            }
            let tid = self.shape_id(crate::trace::walk::shape_key(&o.st, self.lw.room)?)?;
            let tloc = located_object(&o.st);
            let node_of = |p: &Path| o.fields.iter().find(|(q, _, _)| q == p).map(|(_, n, _)| *n);
            let xy = match &tloc {
                Some(ob) => Some((
                    node_of(&field(ob, &["x"])).ok_or_else(|| anyhow!("shape {id}: an outcome's located object has no x"))?,
                    node_of(&field(ob, &["y"])).ok_or_else(|| anyhow!("shape {id}: an outcome's located object has no y"))?,
                )),
                None => None,
            };
            let mut fields = Vec::new();
            let mut fnodes = Vec::new();
            for (p, n, _) in &o.fields {
                fields.push(self.obs_slot(tid, p));
                fnodes.push(*n);
            }
            outs.push(OutSpec { target: Target::Shape { id: tid, located: tloc.is_some() }, fields });
            roots_old.push(Roots { live: o.guard, error: o.error, xy, fields: fnodes });
        }

        // The cone: literal forks (buttons) whole, the kernels' premises true,
        // `NoWrap` too: an overflowing lane is a FATAL error in the kernels and
        // the reference, so no successor; the cone's own overflow is TOP.
        let arena = &d.graph;
        let mut rs: Vec<NodeId> = Vec::new();
        for r in &roots_old {
            rs.push(r.live);
            rs.push(r.error);
            if let Some((x, y)) = r.xy {
                rs.push(x);
                rs.push(y);
            }
            rs.extend(&r.fields);
        }
        let need = arena.reachable(&rs);
        let mut cone = arena.like();
        cone.reset_forks();
        for k in 0..f.forks {
            cone.set_fork_ways(k, f.fork_ways[k as usize]);
        }
        let mut cmap: Vec<NodeId> = vec![NodeId::MAX; arena.len()];
        let mut forks: BTreeMap<u8, (ForkAt, NodeId)> = BTreeMap::new();
        // The literal slots' cells (`Shape::lits`), read as their literal.
        let lit_cells: HashMap<u32, (A::Lit, A::Lit)> = f
            .iface
            .slots
            .iter()
            .enumerate()
            .filter(|(_, p)| self.shapes[id].lits.contains(*p))
            .map(|(i, p)| {
                let r = self.shapes[id].ranges[p];
                (i as u32, (A::lit(r.0), A::lit(r.1)))
            })
            .collect();
        let mut lifted: HashMap<(Op<A>, Vec<NodeId>), NodeId> = HashMap::new();
        for i in 0..arena.len() {
            if !need[i] {
                continue;
            }
            let nd = arena.get(i as NodeId);
            let args: Vec<NodeId> = nd.args.iter().map(|a| cmap[*a as usize]).collect();
            cmap[i] = match nd.op {
                _ if arena.is_literal_fork(i as NodeId) => cmap[nd.args[0] as usize],
                Op::Cell(c) if lit_cells.contains_key(&c) => {
                    let (lo, hi) = lit_cells[&c];
                    cone.leaf(Op::Const(lo, hi))
                }
                Op::Known | Op::ForkOk(..) | Op::NoWrap => cone.leaf(Op::ConstBool(true)),
                _ => {
                    match nd.op {
                        Op::Fork(Cut::Floors | Cut::Ints, k) => {
                            forks.entry(k).or_insert((ForkAt::Floor, args[0]));
                        }
                        Op::Fork(Cut::Rounds, k) => {
                            forks.entry(k).or_insert((ForkAt::Round, args[0]));
                        }
                        _ => {}
                    }
                    lift(&mut cone, nd.op.clone(), args, Lift::Ends, &mut lifted)
                }
            };
        }
        // `ForkValid` without its `Fork` in the cone still names a fork.
        for i in 0..arena.len() {
            if need[i] {
                let at = match arena.get(i as NodeId).op {
                    Op::ForkValid(Cut::Floors, k) => (k, ForkAt::Floor),
                    Op::ForkValid(_, k) => (k, ForkAt::Round),
                    _ => continue,
                };
                forks.entry(at.0).or_insert((at.1, cmap[arena.get(i as NodeId).args[0] as usize]));
            }
        }
        // The trace counted its configurations as it went, over the forks it
        // minted to partition lanes; that refusal is this one only if each
        // of them is the cone's (else it counted more than the cone holds).
        let counted = &tr.it.d.frame.configs;
        ensure!(counted.iter().all(|k| forks.contains_key(k)), "shape {id}: forks {counted:?} counted while tracing, but the cone holds {:?}", forks.keys().collect::<Vec<_>>());
        let arities: Vec<(u8, u8)> = forks.keys().map(|k| (*k, f.fork_ways[*k as usize])).collect();
        let n_configs: usize = arities.iter().map(|(_, w)| *w as usize).product();
        if n_configs > crate::trace::domain::MAX_CONFIGS {
            return Err(too_many_configs(id, n_configs, &arities));
        }
        let m = |n: &NodeId| cmap[*n as usize];
        let roots: Vec<Roots> = roots_old.iter().map(|r| Roots { live: m(&r.live), error: m(&r.error), xy: r.xy.map(|(x, y)| (m(&x), m(&y))), fields: r.fields.iter().map(m).collect() }).collect();
        let cone = Cone { graph: cone, roots, forks, arities, n_forks: f.forks };
        let plain = cone.specialize();
        let operands: Vec<String> = cone.forks.iter().map(|(k, (at, op))| format!("fork {k} ({at:?}): {}", crate::transpile::why::Explain::of(&cone.graph).tree(*op, 3))).collect();
        let stats = format!(
            "{} slots ({} pinned, {} interval), {} outcomes, forks {:?}, {} configurations ({} distinct), cone {} nodes, specialized {} nodes, trace {:.1} s, specialize {:.1} s",
            n_slots,
            pins.len(),
            ival.len(),
            outs.len(),
            cone.arities.iter().map(|(_, w)| *w).collect::<Vec<_>>(),
            n_configs,
            plain.configs.len(),
            cone.graph.len(),
            plain.graph.len(),
            t_trace.as_secs_f64(),
            (t0.elapsed() - t_trace).as_secs_f64()
        ) + &operands.iter().map(|o| format!("\n      {o}")).collect::<String>();
        let generation = TRACES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        self.shapes[id].traced = Some(Traced { seeds, outs, plain, precise: std::sync::OnceLock::new(), generation, cone, bounds, pins, stats });
        Ok(())
    }

}

/// Shape `id` refused for its `n` fork configurations (`MAX_CONFIGS`).
fn too_many_configs(id: usize, n: usize, arities: &[(u8, u8)]) -> anyhow::Error {
    anyhow!("shape {id}: {n} fork configurations ({arities:?})")
}

impl<A: GraphArith> Cone<A> {
    /// Every fork configuration in one shared graph, duplicates kept once.
    fn specialize(&self) -> Spec<A> {
        let n_configs: usize = self.arities.iter().map(|(_, w)| *w as usize).product();
        let mut shared = self.graph.like();
        let mut configs: Vec<Config> = Vec::new();
        let mut seen: HashSet<Vec<NodeId>> = HashSet::new();
        // Only what a root or a fork operand reads (`lift` leaves dead nodes).
        let mut roots: Vec<NodeId> = self.forks.values().map(|f| f.1).collect();
        for r in &self.roots {
            roots.extend([r.live, r.error]);
            roots.extend(r.xy.iter().flat_map(|(x, y)| [*x, *y]));
            roots.extend(&r.fields);
        }
        let need = self.graph.reachable(&roots);
        for c in 0..n_configs {
            let mut splits = vec![0u8; self.n_forks as usize];
            let mut rest = c;
            for (k, w) in &self.arities {
                splits[*k as usize] = (rest % *w as usize) as u8;
                rest /= *w as usize;
            }
            let map = self.graph.specialize_subset_into(&splits, Some(&need), &mut shared);
            let m = |n: NodeId| map[n as usize];
            let outs_c: Vec<Roots> = self
                .roots
                .iter()
                .map(|r| Roots { live: m(r.live), error: m(r.error), xy: r.xy.map(|(x, y)| (m(x), m(y))), fields: r.fields.iter().map(|n| m(*n)).collect() })
                .collect();
            let operands: Vec<(u8, ForkAt, NodeId)> = self.forks.iter().map(|(k, (at, op))| (self.graph.fork_ways(*k), *at, map[*op as usize])).collect();
            let mut sig: Vec<NodeId> = Vec::new();
            for r in &outs_c {
                sig.extend([r.live, r.error]);
                if let Some((x, y)) = r.xy {
                    sig.extend([x, y]);
                }
                sig.extend(&r.fields);
            }
            sig.extend(operands.iter().map(|o| o.2));
            if seen.insert(sig) {
                configs.push(Config { outs: outs_c, operands });
            }
        }
        Spec { graph: shared, configs }
    }

    fn precise(&self) -> Spec<A> {
        let g = &self.graph;
        let mut out = g.like();
        let mut memo: HashMap<(Op<A>, Vec<NodeId>), NodeId> = HashMap::new();
        let mut map: Vec<NodeId> = Vec::with_capacity(g.len());
        for i in 0..g.len() {
            let nd = g.get(i as NodeId);
            let args: Vec<NodeId> = nd.args.iter().map(|a| map[*a as usize]).collect();
            map.push(if args.is_empty() { out.leaf(nd.op.clone()) } else { lift(&mut out, nd.op.clone(), args, Lift::All, &mut memo) });
        }
        let m = |n: NodeId| map[n as usize];
        let lifted = Cone {
            graph: out,
            roots: self.roots.iter().map(|r| Roots { live: m(r.live), error: m(r.error), xy: r.xy.map(|(x, y)| (m(x), m(y))), fields: r.fields.iter().map(|n| m(*n)).collect() }).collect(),
            forks: self.forks.iter().map(|(k, (at, n))| (*k, (*at, m(*n)))).collect(),
            arities: self.arities.clone(),
            n_forks: self.n_forks,
        };
        lifted.specialize()
    }
}

/// Traces made so far (`Traced::generation`).
static TRACES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// A literal interval plus/minus a point as the shifted literal, where in
/// range (exact: the op is monotone and rounds monotonically).
fn lit_shift<A: GraphArith>(g: &Graph<A>, op: &Op<A>, args: &[NodeId]) -> Option<(A::Lit, A::Lit)> {
    let c = |n: NodeId| match g.get(n).op {
        Op::Const(lo, hi) => Some((lo != hi, A::ival(A::from_lit(lo), A::from_lit(hi)))),
        _ => None,
    };
    let ((wide_a, a), (wide_b, b)) = (c(*args.first()?)?, c(*args.get(1)?)?);
    let r = match op {
        Op::Add if wide_a && !wide_b => A::ival_add(a, b)?,
        Op::Add if wide_b && !wide_a => A::ival_add(b, a)?,
        Op::Sub if wide_a && !wide_b => A::ival_sub(a, b)?,
        _ => return None,
    };
    let (lo, hi) = A::bounds(r);
    Some((A::lit(lo), A::lit(hi)))
}

#[derive(Clone, Copy)]
enum Lift {
    /// `Lo`, `Hi`, `Sub` only: cheap (`Traced::plain`).
    Ends,
    /// Every pure value op: ~25x the graph (`Traced::precise`).
    All,
}

/// `op(args)` with selects on ONE shared condition lifted out (`op(sel(c,
/// a, b)) = sel(c, op(a), op(b))`, exact per lane), so a joined select keeps
/// its operands' correlation; never across a fork op.
fn lift<A: GraphArith>(g: &mut Graph<A>, op: Op<A>, args: Vec<NodeId>, what: Lift, memo: &mut HashMap<(Op<A>, Vec<NodeId>), NodeId>) -> NodeId {
    let liftable = match what {
        Lift::Ends => matches!(op, Op::Sub | Op::Lo | Op::Hi),
        Lift::All => matches!(
            op,
            Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Rem | Op::Neg | Op::Abs | Op::Flr | Op::Sin | Op::Min | Op::Max
                | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Eq | Op::Not | Op::And | Op::Or | Op::Lo | Op::Hi | Op::TileFlagAt
        ),
    };
    if let Some((lo, hi)) = lit_shift(g, &op, &args) {
        return g.leaf(Op::Const(lo, hi));
    }
    if !liftable {
        return g.fold(op, args);
    }
    let cond = |g: &Graph<A>, a: NodeId| match g.get(a).op {
        Op::Sel => Some(g.get(a).args[0]),
        _ => None,
    };
    let conds: Vec<NodeId> = args.iter().filter_map(|a| cond(g, *a)).collect();
    let Some(&c) = conds.first() else {
        return g.fold(op, args);
    };
    if conds.iter().any(|d| *d != c) {
        return g.fold(op, args);
    }
    if let Some(&r) = memo.get(&(op.clone(), args.clone())) {
        return r;
    }
    let arm = |g: &Graph<A>, k: usize| -> Vec<NodeId> { args.iter().map(|a| if cond(g, *a).is_some() { g.get(*a).args[k] } else { *a }).collect() };
    let (ta, fa) = (arm(g, 1), arm(g, 2));
    let t = lift(g, op.clone(), ta, what, memo);
    let f = lift(g, op.clone(), fa, what, memo);
    let r = g.fold(Op::Sel, vec![c, t, f]);
    memo.insert((op, args), r);
    r
}

/// One node's frame: every configuration over the shape's ranges at cell
/// `xy` (free of the `Table`, whose tracer is not `Sync`).
fn eval_node<A: GraphArith>(shapes: &[Shape<A>], room: &Room, id: usize, xy: (i16, i16), acc: &mut Acc<A>) -> Result<NodeOut> {
    let sh = &shapes[id];
    let t = sh.traced.as_ref().expect("a node's shape is traced before its layer");
    // A pixel, every number of its value (`value_box`: a double's `-0`).
    let pixel = |v: i16| Val::Num(value_box::<A>(A::from_i16(v)));
    let mut cells: HashMap<u32, Val<A>> = HashMap::with_capacity(t.seeds.len());
    for (i, s) in t.seeds.iter().enumerate() {
        let v = match s {
            Seed::Pin(Conc::Num(n)) => Val::exact_num(*n),
            Seed::Pin(Conc::Bool(b)) => Val::Bool(Some(*b)),
            Seed::X(Some(v)) | Seed::Y(Some(v)) => Val::exact_num(*v),
            Seed::X(None) => pixel(xy.0),
            Seed::Y(None) => pixel(xy.1),
            Seed::Range(p) => {
                let r = sh.ranges[p];
                Val::Num(A::ival(r.0, r.1))
            }
            Seed::Unknown => Val::Bool(None),
        };
        cells.insert(i as u32, v);
    }
    // Plain first, precise on violation (both over-approximate: either is sound).
    let vals = eval(&t.plain.graph, &cells, Lanes::One, Some(room));
    let (sp, vals) = if in_violation(&t.plain, &vals) {
        let precise = t.precise.get_or_init(|| {
            let t0 = std::time::Instant::now();
            let p = t.cone.precise();
            eprintln!("  shape {id}: the precise frame, {} nodes, {:.1} s", p.graph.len(), t0.elapsed().as_secs_f64());
            p
        });
        acc.precise += 1;
        (precise, eval(&precise.graph, &cells, Lanes::One, Some(room)))
    } else {
        (&t.plain, vals)
    };
    let mut out = NodeOut::default();
    let violation = |acc: &mut Acc<A>, msg: String| {
        acc.n_violations += 1;
        if acc.violations.len() < VIOLATIONS_KEPT {
            acc.violations.push(msg);
        }
    };
    for (ci, cfg) in sp.configs.iter().enumerate() {
        for &(ways, at, n) in &cfg.operands {
            if let Val::Num(i) = vals[n as usize] {
                match spans::<A>(i, at) {
                    Some(k) if k <= ways as i64 => {}
                    k => violation(acc, format!("shape {id} cell {xy:?} configuration {ci}: a fork operand spans {} {}, arity {ways}", k.map_or("too many".into(), |k| k.to_string()), if at == ForkAt::Round { "rounds" } else { "floors" })),
                }
            }
        }
        for (oi, (spec, r)) in t.outs.iter().zip(&cfg.outs).enumerate() {
            if vals[r.live as usize] == Val::Bool(Some(false)) {
                continue;
            }
            if vals[r.error as usize] != Val::Bool(Some(false)) {
                let why = if acc.violations.len() < VIOLATIONS_KEPT { culprit(&sp.graph, &vals, r.error) } else { String::new() };
                violation(acc, format!("shape {id} cell {xy:?} configuration {ci} outcome {oi}: a live outcome's error is {:?}: {why}", vals[r.error as usize]));
            }
            for (slot, n) in spec.fields.iter().zip(&r.fields) {
                let o = match sp.graph.get(*n).op {
                    Op::Const(lo, hi) if lo != hi => Obs::Lit(A::from_lit(lo), A::from_lit(hi)),
                    _ => Obs::of(vals[*n as usize]),
                };
                acc.obs[*slot] = Some(match acc.obs[*slot] {
                    Some(p) => p.join(o)?,
                    None => o,
                });
            }
            match spec.target {
                Target::Exit => out.succ.push((usize::MAX, None)),
                Target::Shape { id: tid, located } => {
                    let bx = match (located, r.xy) {
                        (true, Some((xn, yn))) => {
                            let what = format!("shape {id} cell {xy:?} configuration {ci} outcome {oi} (to shape {tid})");
                            let ((xl, xh), (yl, yh)) = match (whole::<A>(vals[xn as usize]), whole::<A>(vals[yn as usize])) {
                                (Ok(x), Ok(y)) => (x, y),
                                (Err(e), _) | (_, Err(e)) => {
                                    violation(acc, format!("{what}: a successor position {e}"));
                                    continue;
                                }
                            };
                            let area = (xh - xl + 1) * (yh - yl + 1);
                            if area > MAX_BOX {
                                violation(acc, format!("{what}: a successor box [{xl}, {xh}] x [{yl}, {yh}]"));
                                continue;
                            }
                            let clip = |(l, h): (i64, i64)| (l.max(WINDOW.0), h.min(WINDOW.1));
                            let ((cxl, cxh), (cyl, cyh)) = (clip((xl, xh)), clip((yl, yh)));
                            if (cxl, cxh, cyl, cyh) != (xl, xh, yl, yh) {
                                acc.clipped[tid] += 1;
                                out.clipped = true;
                            }
                            if cxl > cxh || cyl > cyh {
                                continue;
                            }
                            Some((cxl as i16, cxh as i16, cyl as i16, cyh as i16))
                        }
                        _ => None,
                    };
                    out.succ.push((tid, bx));
                }
            }
        }
    }
    Ok(out)
}

/// The fragments a fork at `at` takes over `i`; `None` past 65536.
fn spans<A: GraphArith>(i: A::Ival, at: ForkAt) -> Option<i64> {
    match at {
        ForkAt::Floor => A::floors(i),
        ForkAt::Round => A::rounds(i).ok().flatten(),
    }
    .map(i64::from)
}

/// A position hull as whole pixels, or why not.
fn whole<A: GraphArith>(v: Val<A>) -> std::result::Result<(i64, i64), String> {
    let Val::Num(i) = v else { return Err("not a number".into()) };
    let (lo, hi) = A::bounds(i);
    match (A::as_i16(lo), A::as_i16(hi)) {
        (Some(a), Some(b)) => Ok((a as i64, b as i64)),
        _ => Err(format!("[{}, {}] is not whole pixels", px(lo), px(hi))),
    }
}

/// Would `eval_node` report a violation of this evaluation?
fn in_violation<A: GraphArith>(spec: &Spec<A>, vals: &[Val<A>]) -> bool {
    spec.configs.iter().any(|cfg| {
        cfg.operands.iter().any(|&(ways, at, n)| matches!(vals[n as usize], Val::Num(i) if spans::<A>(i, at).is_none_or(|k| k > ways as i64)))
            || cfg.outs.iter().any(|r| {
                vals[r.live as usize] != Val::Bool(Some(false))
                    && (vals[r.error as usize] != Val::Bool(Some(false))
                        || r.xy.is_some_and(|(x, y)| match (whole(vals[x as usize]), whole(vals[y as usize])) {
                            (Ok((xl, xh)), Ok((yl, yh))) => (xh - xl + 1) * (yh - yl + 1) > MAX_BOX,
                            _ => true,
                        }))
            })
    })
}

/// The node (down `Or`s and selects) that keeps `n` from being false.
fn culprit<A: GraphArith>(g: &Graph<A>, vals: &[Val<A>], mut n: NodeId) -> String {
    loop {
        let nd = g.get(n);
        let not_false = |a: &NodeId| vals[*a as usize] != Val::Bool(Some(false));
        match nd.op {
            Op::Or => {
                if let Some(a) = nd.args.iter().find(|a| not_false(a)) {
                    n = *a;
                    continue;
                }
            }
            Op::Sel => match vals[nd.args[0] as usize] {
                Val::Bool(Some(c)) => {
                    n = nd.args[if c { 1 } else { 2 }];
                    continue;
                }
                _ => {
                    if let Some(a) = nd.args[1..].iter().find(|a| not_false(a)) {
                        n = *a;
                        continue;
                    }
                }
            },
            _ => {}
        }
        return format!("{} = {:?}, operands {:?}", crate::transpile::why::Explain::of(g).tree(n, 4), vals[n as usize], nd.args.iter().map(|a| vals[*a as usize]).collect::<Vec<_>>());
    }
}

/// The table after the passes converged.
struct Graph1 {
    nodes: Vec<(usize, i16, i16)>,
    index: HashMap<(usize, i16, i16), u32>,
    edges: Vec<Vec<u32>>,
    exits: Vec<bool>,
    /// A successor without a located object (a death).
    deaths: Vec<bool>,
    clipped: Vec<bool>,
}

struct Built {
    by_hash: HashMap<u64, usize>,
    g1: Graph1,
    sound: Vec<u32>,
    chain: Vec<(usize, (i16, i16))>,
    start_d: u32,
}

/// A LOWER BOUND on the frames from each node to an exit: a backward
/// shortest path seeded at exits (1) and deaths (1 + `chain_frames` + d of
/// the chain's end, iterated to a fixpoint). A CLIPPED successor is not a
/// seed (no real player is outside `WINDOW`), which `too_late` checks per row.
fn sound_d(g: &Graph1, rev: &[Vec<u32>], chain_frames: u32, end_node: u32) -> Vec<u32> {
    use std::cmp::Reverse;
    let n = g.nodes.len();
    let run = |death: Option<u32>| -> Vec<u32> {
        let mut dist = vec![u32::MAX; n];
        let mut heap = std::collections::BinaryHeap::new();
        for i in 0..n {
            let mut s = if g.exits[i] { 1 } else { u32::MAX };
            if let (true, Some(w)) = (g.deaths[i], death) {
                s = s.min(w.saturating_add(1));
            }
            if s != u32::MAX {
                dist[i] = s;
                heap.push(Reverse((s, i as u32)));
            }
        }
        while let Some(Reverse((dn, i))) = heap.pop() {
            if dn != dist[i as usize] {
                continue;
            }
            for &p in &rev[i as usize] {
                if dn + 1 < dist[p as usize] {
                    dist[p as usize] = dn + 1;
                    heap.push(Reverse((dn + 1, p)));
                }
            }
        }
        dist
    };
    let mut death = None;
    loop {
        let dist = run(death);
        let start = dist[end_node as usize];
        let w = (start != u32::MAX).then(|| start.saturating_add(chain_frames));
        if w == death {
            return dist;
        }
        death = w;
    }
}

/// THE LEVEL -1 FILTER's table (`prune::MinusOne`): per (block shape hash,
/// player cell), a lower bound on the frames to an exit (`sound_d`).
pub struct CostToGo {
    /// Fx, not SipHash: probed per emitted row (`UnitSink::minus_one_drop`).
    /// Every iteration sorts first (`fingerprint`, `save`).
    d: rustc_hash::FxHashMap<(u64, i16, i16), u32>,
    /// The start state's d: no exit is sooner than this.
    pub start_d: u32,
}

impl CostToGo {
    pub(crate) fn of(d: rustc_hash::FxHashMap<(u64, i16, i16), u32>, start_d: u32) -> Self {
        CostToGo { d, start_d }
    }

    pub fn len(&self) -> usize {
        self.d.len()
    }

    /// A hash of every entry and the start's d (equal hashes filter alike):
    /// `mix64` folded over the start's d and the entries in order, stable
    /// across builds and toolchains (a tree records it).
    pub fn fingerprint(&self) -> u64 {
        fingerprint_of(self.start_d, &self.entries())
    }

    /// Its entries `(shape hash, x, y, d)`, sorted.
    pub(crate) fn entries(&self) -> Vec<(u64, i16, i16, u32)> {
        let mut es: Vec<(u64, i16, i16, u32)> = self.d.iter().map(|(&(h, x, y), &v)| (h, x, y, v)).collect();
        es.sort_unstable();
        es
    }

    /// Is a row provably unable to exit by `horizon`? Only table nodes are
    /// refused; a row outside `WINDOW` breaks `sound_d`'s premise and panics.
    pub fn too_late(&self, shape: u64, cell: u32, frame: u32, horizon: u32) -> bool {
        self.admitted_from(shape, cell, frame) > horizon
    }

    /// The smallest horizon at which a row at `frame` is NOT `too_late`:
    /// `frame + d`; 0 off the table (never refused), `u32::MAX` with no exit.
    pub(crate) fn admitted_from(&self, shape: u64, cell: u32, frame: u32) -> u32 {
        let Some((x, y)) = crate::storage::cells::cell_xy(cell) else { return 0 };
        if x >= 128 {
            return 0;
        }
        let (x64, y64) = (x as i64, y as i64);
        assert!(
            x64 >= WINDOW.0 && y64 >= WINDOW.0 && y64 <= WINDOW.1,
            "level -1 filter: a row of shape {shape:#x} at ({x}, {y}), frame {frame}, lies outside the window {WINDOW:?} the table assumes a player never leaves"
        );
        match self.d_of(shape, cell) {
            None => 0,
            Some(d) => frame.saturating_add(d),
        }
    }

    /// A row's d (`u32::MAX`: no exit), `None` where the table has no node
    /// (no player cell, outside the room, a shape or cell never reached).
    pub fn d_of(&self, shape: u64, cell: u32) -> Option<u32> {
        let (x, y) = crate::storage::cells::cell_xy(cell)?;
        if x >= 128 {
            return None;
        }
        self.d.get(&(shape, x as i16, y as i16)).copied()
    }
}

/// THE LEVEL -1 TABLE of the start room at speed bound `speed`, the one
/// builder: built or read from `cache_file` once per process and key, on a
/// big-stack thread; leaked (a process holds 1-2).
pub fn table(speed: i32, s: &crate::settings::Settings) -> Result<&'static CostToGo> {
    type Key = (String, i32);
    static TABLES: std::sync::Mutex<Vec<(Key, &'static CostToGo)>> = std::sync::Mutex::new(Vec::new());
    let key: Key = (s.cart_key(), speed);
    let mut tables = TABLES.lock().unwrap();
    if let Some((_, t)) = tables.iter().find(|(k, _)| *k == key) {
        return Ok(t);
    }
    if speed != 0 {
        measures_the_exit(s)?;
    }
    let threads = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4);
    let t = std::time::Instant::now();
    let owned = s.clone();
    let table = std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(move || cost_to_go(speed, threads, &owned))
        .expect("spawn the level -1 builder")
        .join()
        .map_err(|p| anyhow!("the level -1 builder panicked: {}", p.downcast_ref::<String>().map(String::as_str).or_else(|| p.downcast_ref::<&str>().copied()).unwrap_or("?")))??;
    eprintln!("[level -1] table ready in {:.1} s (S = {speed}): the start state's d = {}", t.elapsed().as_secs_f64(), table.start_d);
    let table: &'static _ = Box::leak(Box::new(table));
    tables.push((key, table));
    Ok(table)
}

/// The table measures the room's EXIT: refused where the win is a position
/// (the summit's flag), where it would be unsound.
fn measures_the_exit(s: &crate::settings::Settings) -> Result<()> {
    ensure!(crate::frame::win_rect(s).is_none(), "level -1: the table measures the room exit; this room's win is a position");
    Ok(())
}

fn cost_to_go(spd_px: i32, threads: usize, s: &crate::settings::Settings) -> Result<CostToGo> {
    // `S = 0`: the table from the traced frames as they are (`l1_box`, branch `l1-simple`).
    if spd_px == 0 {
        return super::l1_box::cost_to_go(s, true);
    }
    let (path, key) = cache_file(spd_px, s)?;
    match CostToGo::load(&path) {
        Ok(Some(t)) => {
            eprintln!("[level -1] table read from {} ({} entries)", path.display(), t.d.len());
            return Ok(t);
        }
        Ok(None) => {}
        Err(e) => eprintln!("[level -1] the cached table {} is unreadable ({e:#}): building it", path.display()),
    }
    let mut rep = String::new();
    let b = build_in(spd_px, threads, &mut rep, s)?;
    let mut d = rustc_hash::FxHashMap::default();
    for (&h, &id) in &b.by_hash {
        for (i, &(sid, x, y)) in b.g1.nodes.iter().enumerate() {
            if sid == id {
                d.insert((h, x, y), b.sound[i]);
            }
        }
    }
    let t = CostToGo { d, start_d: b.start_d };
    match t.save(&path).and_then(|()| Ok(std::fs::write(path.with_extension("txt"), &key)?)) {
        Ok(()) => eprintln!("[level -1] table cached at {}", path.display()),
        Err(e) => eprintln!("[level -1] could not cache the table at {} ({e:#})", path.display()),
    }
    Ok(t)
}

/// The table cache's format (its names' key; a file's own format is the
/// container's: `storage::file`); bump it when what a file holds changes.
const CACHE_FORMAT: u32 = 2;

/// A tree's own table, beside its record (`TreeL1`): the table its
/// frames were filtered by, whatever binary extends or reads the tree.
pub(crate) const TABLE_FILE: &str = "l1-table.bin";

/// The table files' magic (`storage::file`).
const MAGIC: &[u8; 4] = b"C8L1";

/// A table file's header: the start's d, the entries sorted, the
/// fingerprint (`CostToGo::fingerprint`).
#[derive(serde::Serialize, serde::Deserialize)]
struct TableHead {
    start_d: u32,
    entries: Vec<(u64, i16, i16, u32)>,
    fingerprint: u64,
}

fn fingerprint_of(start_d: u32, entries: &[(u64, i16, i16, u32)]) -> u64 {
    use celeste_engine::runtime2::mix64;
    entries.iter().fold(mix64(start_d as u64 ^ (entries.len() as u64) << 32), |h, &(s, x, y, d)| mix64(mix64(h ^ s) ^ (x as u16 as u64) << 48 ^ (y as u16 as u64) << 32 ^ d as u64))
}

/// The tree `dir`'s own table (`TABLE_FILE`), its fingerprint `fp` (the
/// tree record's) checked; once per process and table.
pub(crate) fn tree_table(dir: &FsPath, fp: u64) -> Result<&'static CostToGo> {
    static TABLES: std::sync::Mutex<Vec<(u64, &'static CostToGo)>> = std::sync::Mutex::new(Vec::new());
    let mut tables = TABLES.lock().unwrap();
    if let Some((_, t)) = tables.iter().find(|(f, _)| *f == fp) {
        return Ok(t);
    }
    let path = dir.join(TABLE_FILE);
    let t = CostToGo::load(&path)?.ok_or_else(|| anyhow!("{}: the tree is filtered by level -1 (table {fp:016x}) but holds no table", path.display()))?;
    ensure!(t.fingerprint() == fp, "{}: the table's fingerprint {:016x} is not the tree's {fp:016x}", path.display(), t.fingerprint());
    eprintln!("[level -1] the tree's table: {} ({} entries)", path.display(), t.d.len());
    let t: &'static CostToGo = Box::leak(Box::new(t));
    tables.push((fp, t));
    Ok(t)
}

/// The cache file under /var/tmp/celeste-l1-cache, keyed on what the table
/// is a function of: the binary (its code and the game it embeds), the
/// cart's sources under the settings (`trace::cart::sources`), `spd_px`
/// and `Settings::cart_key`.
fn cache_file(spd_px: i32, s: &crate::settings::Settings) -> Result<(PathBuf, String)> {
    use std::hash::{Hash, Hasher};
    let dir = PathBuf::from("/var/tmp/celeste-l1-cache");
    let exe = std::env::current_exe()?;
    let exe_bytes = std::fs::read(&exe).map_err(|e| anyhow!("reading this binary {}: {e}", exe.display()))?;
    let lua = crate::trace::cart::sources(s)?;
    // Not threads, the filter's horizon or diagnostics.
    let env = s.cart_key();
    let room = s.room;
    // Two 64-bit SipHashes under different prefixes: a 128-bit name.
    let half = |salt: u8| {
        let mut h = std::collections::hash_map::DefaultHasher::new();
        (salt, CACHE_FORMAT, &exe_bytes, &lua, &env, room, spd_px).hash(&mut h);
        h.finish()
    };
    let name = format!("{:016x}{:016x}", half(1), half(2));
    let key = format!(
        "level -1 table cache, format {CACHE_FORMAT}\nroom {room:?}, S = {spd_px}\nbinary {} ({} bytes)\nsettings {env}\n",
        exe.display(),
        exe_bytes.len()
    );
    Ok((dir.join(format!("room{}_{}_s{spd_px}_{name}.bin", room.0, room.1)), key))
}

impl CostToGo {
    /// The table at `path`, `None` when there is none.
    pub(crate) fn load(path: &FsPath) -> Result<Option<CostToGo>> {
        if !path.exists() {
            return Ok(None);
        }
        let m = crate::storage::file::Mapped::open(path, *MAGIC, crate::storage::file::FORMAT_VERSION, "a level -1 table")?;
        m.ends_at(0)?;
        let h: TableHead = m.header()?;
        ensure!(h.entries.windows(2).all(|w| w[0] < w[1]), "{}: the entries are not sorted", path.display());
        ensure!(fingerprint_of(h.start_d, &h.entries) == h.fingerprint, "{}: the fingerprint does not match the entries", path.display());
        let d = h.entries.iter().map(|&(s, x, y, v)| ((s, x, y), v)).collect();
        Ok(Some(CostToGo { d, start_d: h.start_d }))
    }

    /// Write the table to `path`, atomically even beside another process
    /// writing the same cache file (through a name of its own).
    fn save(&self, path: &FsPath) -> Result<()> {
        let entries = self.entries();
        let head = TableHead { start_d: self.start_d, fingerprint: fingerprint_of(self.start_d, &entries), entries };
        let mut own = path.as_os_str().to_owned();
        own.push(format!(".{}", std::process::id()));
        let own = PathBuf::from(own);
        crate::storage::file::write(&own, *MAGIC, crate::storage::file::FORMAT_VERSION, &head, |_| Ok(()))?;
        std::fs::rename(&own, path)?;
        Ok(())
    }

    /// Save it as the tree `dir`'s own (`TABLE_FILE`).
    pub(crate) fn save_in(&self, dir: &FsPath) -> Result<()> {
        self.save(&dir.join(TABLE_FILE))
    }
}

/// A node `(shape, x, y)` as one word: the key of every map the passes keep.
fn pack(k: (usize, i16, i16)) -> u64 {
    debug_assert!(k.0 < 1 << 32);
    (k.0 as u64) << 32 | (k.1 as u16 as u64) << 16 | k.2 as u16 as u64
}

fn unpack(p: u64) -> (usize, i16, i16) {
    ((p >> 32) as usize, (p >> 16) as u16 as i16, p as u16 as i16)
}

/// What a node's frame depends on besides its cell.
#[derive(Clone, PartialEq)]
struct Sig<A: GraphArith> {
    generation: u64,
    ranges: Vec<Range<A>>,
}

impl<A: GraphArith> Table<'_, A> {
    /// The shape's `Sig`, `None` while it is not traced.
    fn sig(&self, id: usize) -> Option<Sig<A>> {
        let sh = &self.shapes[id];
        let t = sh.traced.as_ref()?;
        let ranges = t
            .seeds
            .iter()
            .filter_map(|s| match s {
                Seed::Range(p) => Some(sh.ranges[p]),
                _ => None,
            })
            .collect();
        Some(Sig { generation: t.generation, ranges })
    }
}

/// One node's frame as the passes read it: boxes expanded, plus its counts.
struct NodeEval {
    /// The successor nodes (packed), sorted, each once.
    succ: Vec<u64>,
    exit: bool,
    death: bool,
    n_deaths: u32,
    clipped: bool,
    /// Clipped successor boxes per target shape (nonzero only).
    clipped_by: Vec<(u32, u64)>,
    n_violations: u32,
    violation: Option<String>,
    precise: bool,
}

/// Node answers kept across passes (valid while the shape's `Sig` holds).
/// Observations are the join over exactly the nodes held (`agg`, `count`);
/// a pass that does not reach them all re-observes the reached ones.
struct Memo<A: GraphArith> {
    nodes: rustc_hash::FxHashMap<u64, NodeEval>,
    sig: Vec<Option<Sig<A>>>,
    agg: Vec<Vec<Option<Obs<A>>>>,
    count: Vec<usize>,
}

impl<A: GraphArith> Default for Memo<A> {
    fn default() -> Self {
        Memo { nodes: Default::default(), sig: Vec::new(), agg: Vec::new(), count: Vec::new() }
    }
}

impl<A: GraphArith> Memo<A> {
    /// Forget every shape whose `Sig` is not `sigs`'.
    fn keep(&mut self, sigs: &[Option<Sig<A>>]) {
        self.grow(sigs.len(), 0);
        let stale: Vec<bool> = (0..self.sig.len()).map(|s| self.sig[s].is_none() || self.sig[s] != sigs[s]).collect();
        self.nodes.retain(|k, _| !stale[unpack(*k).0]);
        for (s, st) in stale.iter().enumerate() {
            if *st {
                self.sig[s] = None;
                self.agg[s] = Vec::new();
                self.count[s] = 0;
            }
        }
    }

    fn grow(&mut self, n_shapes: usize, n_obs: usize) {
        if self.sig.len() < n_shapes {
            self.sig.resize(n_shapes, None);
            self.agg.resize(n_shapes, Vec::new());
            self.count.resize(n_shapes, 0);
        }
        for a in &mut self.agg {
            if a.len() < n_obs {
                a.resize(n_obs, None);
            }
        }
    }
}

fn join_obs<A: GraphArith>(into: &mut [Option<Obs<A>>], from: &[Option<Obs<A>>]) -> Result<()> {
    for (a, b) in into.iter_mut().zip(from) {
        if let Some(o) = b {
            *a = Some(match *a {
                Some(p) => p.join(*o)?,
                None => *o,
            });
        }
    }
    Ok(())
}

struct Rec {
    edges: Vec<u32>,
    exit: bool,
    death: bool,
    clipped: bool,
}

/// Evaluate node `k`: its `NodeEval`, its observations joined into `obs`.
fn eval_key<A: GraphArith>(shapes: &[Shape<A>], room: &Room, k: u64, n_obs: usize, obs: &mut [Option<Obs<A>>]) -> Result<NodeEval> {
    let (id, x, y) = unpack(k);
    let mut acc = Acc { obs: vec![None; n_obs], clipped: vec![0; shapes.len()], violations: Vec::new(), n_violations: 0, precise: 0 };
    let out = eval_node(shapes, room, id, (x, y), &mut acc)?;
    join_obs(obs, &acc.obs)?;
    let mut succ: Vec<u64> = Vec::new();
    let (mut exit, mut n_deaths) = (false, 0u32);
    for (tid, bx) in out.succ {
        if tid == usize::MAX {
            exit = true;
            continue;
        }
        // A death: no edge; `sound_d` seeds it with the respawn.
        let Some((xl, xh, yl, yh)) = bx else {
            n_deaths += 1;
            continue;
        };
        for x in xl..=xh {
            for y in yl..=yh {
                succ.push(pack((tid, x, y)));
            }
        }
    }
    succ.sort_unstable();
    succ.dedup();
    Ok(NodeEval {
        succ,
        exit,
        death: n_deaths > 0,
        n_deaths,
        clipped: out.clipped,
        clipped_by: acc.clipped.iter().enumerate().filter(|(_, c)| **c > 0).map(|(t, c)| (t as u32, *c)).collect(),
        n_violations: acc.n_violations as u32,
        violation: acc.violations.into_iter().next(),
        precise: acc.precise > 0,
    })
}

/// The observations of `keys` (nodes of traced shapes), evaluated again.
fn observe<A: GraphArith>(shapes: &[Shape<A>], room: &Room, keys: &[u64], threads: usize, n_obs: usize) -> Result<Vec<Option<Obs<A>>>> {
    let next = std::sync::atomic::AtomicUsize::new(0);
    let results: Vec<Result<Vec<Option<Obs<A>>>>> = std::thread::scope(|scope| {
        let hs: Vec<_> = (0..threads)
            .map(|_| {
                let next = &next;
                scope.spawn(move || -> Result<Vec<Option<Obs<A>>>> {
                    let mut obs = vec![None; n_obs];
                    while let Some(&k) = keys.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)) {
                        eval_key(shapes, room, k, n_obs, &mut obs)?;
                    }
                    Ok(obs)
                })
            })
            .collect();
        hs.into_iter().map(|h| h.join().expect("level -1 worker panicked")).collect()
    });
    let mut obs = vec![None; n_obs];
    for r in results {
        join_obs(&mut obs, &r?)?;
    }
    Ok(obs)
}

struct Queue {
    stack: Vec<(u32, u64)>,
    /// Workers evaluating a node (and so maybe about to push more).
    active: usize,
    pending: Vec<(u32, u64)>,
    failed: bool,
}

/// One pass's parallel walk over the reachable nodes (memo, else `eval_key`);
/// nodes of untraced shapes are set aside in `pending` for the caller.
struct Explore<A: GraphArith> {
    /// Node id -> key, in order of discovery.
    keys: Vec<u64>,
    index: rustc_hash::FxHashMap<u64, u32>,
    recs: Vec<Option<Rec>>,
    stack: Vec<(u32, u64)>,
    pending: Vec<(u32, u64)>,
    fresh: Vec<(u64, NodeEval)>,
    /// Observations of this pass's evaluations, per shape.
    fresh_obs: Vec<Option<Vec<Option<Obs<A>>>>>,
    hits: Vec<usize>,
    n_violations: usize,
    n_precise: usize,
    n_deaths: u64,
    clipped: Vec<u64>,
    violations: Vec<String>,
}

impl<A: GraphArith> Explore<A> {
    fn new(root: u64) -> Explore<A> {
        let mut index: rustc_hash::FxHashMap<u64, u32> = HashMap::default();
        index.insert(root, 0);
        Explore {
            keys: vec![root],
            index,
            recs: Vec::new(),
            stack: vec![(0, root)],
            pending: Vec::new(),
            fresh: Vec::new(),
            fresh_obs: Vec::new(),
            hits: Vec::new(),
            n_violations: 0,
            n_precise: 0,
            n_deaths: 0,
            clipped: Vec::new(),
            violations: Vec::new(),
        }
    }

    /// Answer every node reachable from `stack` through traced shapes.
    fn run(&mut self, shapes: &[Shape<A>], room: &Room, memo: &Memo<A>, threads: usize, n_obs: usize) -> Result<()> {
        use std::sync::{Condvar, Mutex};
        let n_shapes = shapes.len();
        let traced = |k: u64| shapes[unpack(k).0].traced.is_some();
        let (ready, waiting): (Vec<_>, Vec<_>) = std::mem::take(&mut self.stack).into_iter().partition(|(_, k)| traced(*k));
        self.pending.extend(waiting);
        let queue = Mutex::new(Queue { stack: ready, active: 0, pending: Vec::new(), failed: false });
        let wake = Condvar::new();
        let index = Mutex::new((std::mem::take(&mut self.index), std::mem::take(&mut self.keys)));
        struct Done<A: GraphArith> {
            recs: Vec<(u32, Rec)>,
            fresh: Vec<(u64, NodeEval)>,
            obs: Vec<Option<Vec<Option<Obs<A>>>>>,
            hits: Vec<usize>,
            n_violations: usize,
            n_precise: usize,
            n_deaths: u64,
            clipped: Vec<u64>,
            violations: Vec<String>,
        }
        let results: Vec<Result<Done<A>>> = std::thread::scope(|scope| {
            let hs: Vec<_> = (0..threads)
                .map(|_| {
                    let (queue, wake, index, traced) = (&queue, &wake, &index, &traced);
                    scope.spawn(move || -> Result<Done<A>> {
                        // A panicking worker stops the others (else they wait forever).
                        struct OnPanic<'q>(&'q Mutex<Queue>, &'q Condvar);
                        impl Drop for OnPanic<'_> {
                            fn drop(&mut self) {
                                if std::thread::panicking() {
                                    self.0.lock().unwrap_or_else(|e| e.into_inner()).failed = true;
                                    self.1.notify_all();
                                }
                            }
                        }
                        let _on_panic = OnPanic(queue, wake);
                        let mut d = Done { recs: Vec::new(), fresh: Vec::new(), obs: vec![None; n_shapes], hits: vec![0; n_shapes], n_violations: 0, n_precise: 0, n_deaths: 0, clipped: vec![0; n_shapes], violations: Vec::new() };
                        loop {
                            let (n, k) = {
                                let mut q = queue.lock().unwrap();
                                loop {
                                    if q.failed {
                                        return Ok(d);
                                    }
                                    if let Some(item) = q.stack.pop() {
                                        q.active += 1;
                                        break item;
                                    }
                                    if q.active == 0 {
                                        return Ok(d);
                                    }
                                    q = wake.wait(q).unwrap();
                                }
                            };
                            let s = unpack(k).0;
                            let mut fresh_e: Option<NodeEval> = None;
                            let e: &NodeEval = match memo.nodes.get(&k) {
                                Some(e) => {
                                    d.hits[s] += 1;
                                    e
                                }
                                None => {
                                    let obs = d.obs[s].get_or_insert_with(|| vec![None; n_obs]);
                                    match eval_key(shapes, room, k, n_obs, obs) {
                                        Ok(e) => fresh_e.insert(e),
                                        Err(err) => {
                                            let mut q = queue.lock().unwrap();
                                            q.failed = true;
                                            q.active -= 1;
                                            wake.notify_all();
                                            return Err(err);
                                        }
                                    }
                                }
                            };
                            d.n_violations += e.n_violations as usize;
                            d.n_precise += e.precise as usize;
                            d.n_deaths += e.n_deaths as u64;
                            for &(t, c) in &e.clipped_by {
                                d.clipped[t as usize] += c;
                            }
                            if let Some(v) = &e.violation {
                                if d.violations.len() < VIOLATIONS_KEPT {
                                    d.violations.push(v.clone());
                                }
                            }
                            let mut edges = Vec::with_capacity(e.succ.len());
                            let mut new: Vec<(u32, u64)> = Vec::new();
                            {
                                let mut ix = index.lock().unwrap();
                                let (map, keys) = &mut *ix;
                                for &t in &e.succ {
                                    let id = match map.get(&t) {
                                        Some(&id) => id,
                                        None => {
                                            let id = keys.len() as u32;
                                            map.insert(t, id);
                                            keys.push(t);
                                            new.push((id, t));
                                            id
                                        }
                                    };
                                    edges.push(id);
                                }
                            }
                            d.recs.push((n, Rec { edges, exit: e.exit, death: e.death, clipped: e.clipped }));
                            if let Some(f) = fresh_e {
                                d.fresh.push((k, f));
                            }
                            let mut q = queue.lock().unwrap();
                            for item in new {
                                if traced(item.1) {
                                    q.stack.push(item);
                                } else {
                                    q.pending.push(item);
                                }
                            }
                            q.active -= 1;
                            wake.notify_all();
                        }
                    })
                })
                .collect();
            hs.into_iter().map(|h| h.join().expect("level -1 worker panicked")).collect()
        });
        let (index, keys) = index.into_inner().unwrap();
        self.index = index;
        self.keys = keys;
        self.pending.extend(queue.into_inner().unwrap().pending);
        self.recs.resize_with(self.keys.len(), || None);
        self.hits.resize(n_shapes, 0);
        self.fresh_obs.resize_with(n_shapes, || None);
        self.clipped.resize(n_shapes, 0);
        let mut first_err = None;
        for r in results {
            let d = match r {
                Ok(d) => d,
                Err(e) => {
                    first_err.get_or_insert(e);
                    continue;
                }
            };
            for (n, rec) in d.recs {
                self.recs[n as usize] = Some(rec);
            }
            self.fresh.extend(d.fresh);
            for (s, o) in d.obs.into_iter().enumerate() {
                if let Some(o) = o {
                    match &mut self.fresh_obs[s] {
                        Some(a) => {
                            a.resize(n_obs, None);
                            join_obs(a, &o)?;
                        }
                        a @ None => *a = Some(o),
                    }
                }
            }
            for (h, x) in self.hits.iter_mut().zip(&d.hits) {
                *h += x;
            }
            self.n_violations += d.n_violations;
            self.n_precise += d.n_precise;
            self.n_deaths += d.n_deaths;
            for (c, x) in self.clipped.iter_mut().zip(&d.clipped) {
                *c += x;
            }
            for v in d.violations {
                if self.violations.len() < VIOLATIONS_KEPT {
                    self.violations.push(v);
                }
            }
        }
        match first_err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }
}

impl Graph1 {
    /// The pass's graph in KEY order, independent of scheduling.
    fn from_explore(keys: Vec<u64>, recs: Vec<Option<Rec>>) -> Graph1 {
        let mut order: Vec<u32> = (0..keys.len() as u32).collect();
        order.sort_unstable_by_key(|&i| keys[i as usize]);
        let mut renum = vec![0u32; keys.len()];
        for (new, &old) in order.iter().enumerate() {
            renum[old as usize] = new as u32;
        }
        let nodes: Vec<(usize, i16, i16)> = order.iter().map(|&i| unpack(keys[i as usize])).collect();
        let index = nodes.iter().enumerate().map(|(i, k)| (*k, i as u32)).collect();
        let mut recs = recs;
        let mut g = Graph1 { nodes, index, edges: Vec::with_capacity(order.len()), exits: Vec::new(), deaths: Vec::new(), clipped: Vec::new() };
        for &old in &order {
            let r = recs[old as usize].take().expect("every reached node is answered");
            let mut es: Vec<u32> = r.edges.iter().map(|e| renum[*e as usize]).collect();
            es.sort_unstable();
            g.edges.push(es);
            g.exits.push(r.exit);
            g.deaths.push(r.death);
            g.clipped.push(r.clipped);
        }
        g
    }
}

fn build_in(spd_px: i32, threads: usize, rep: &mut String, s: &crate::settings::Settings) -> Result<Built> {
    crate::with_arith!(s.arith, N => build::<N>(spd_px, threads, rep, s))
}

/// The table in the arithmetic `A`: lattice walk, spawn chain, passes to
/// inductive ranges, d.
fn build<A: GraphArith>(spd_px: i32, threads: usize, rep: &mut String, s: &crate::settings::Settings) -> Result<Built> {
    let t_all = std::time::Instant::now();
    let room0 = s.room;
    let spd_px = i16::try_from(spd_px).map_err(|_| anyhow!("the speed bound {spd_px} px is out of range"))?;
    let run = crate::settings::Run::new(s, crate::abstraction::Level::EXACT);
    let lw = crate::trace::walk::room_constant_lattice::<A>(&crate::trace::walk::Walk { run: &run, only: None })?;
    say!(rep, "room {room0:?}: lattice walk {} shapes, {:.1} s", lw.lattice.len(), t_all.elapsed().as_secs_f64())?;
    let mut tr = lw.tracer.clone();
    let mut table = Table {
        lw: &lw,
        room0,
        hundred: s.category.hundred(),
        spd_px,
        shapes: Vec::new(),
        by_key: HashMap::new(),
        obs_keys: Vec::new(),
        obs_index: BTreeMap::new(),
    };
    let start_id = table.shape_id(lw.start_key)?;
    let start_xy = {
        let st = &lw.reps[&lw.start_key];
        let o = located_object(st).ok_or_else(|| anyhow!("the start state has no player or spawn"))?;
        let at = |f: &str| -> Result<i16> {
            let Some(Value::Num(n)) = iface::get(st, &field(&o, &[f])) else { bail!("start object {f} is not a number") };
            let v = lw.tracer.it.d.as_const(&n).ok_or_else(|| anyhow!("start object {f} is not a constant"))?;
            A::as_i16(v).ok_or_else(|| anyhow!("start object {f} is not a whole pixel"))
        };
        (at("x")?, at("y")?)
    };

    // THE SPAWN PREFIX as a CHAIN (as nodes its ranges never converge): one
    // successor cell per frame until a player exists, which seeds the table.
    let t_chain = std::time::Instant::now();
    let mut chain: Vec<(usize, (i16, i16))> = vec![(start_id, start_xy)];
    let (end_id, end_xy) = loop {
        let (id, xy) = *chain.last().expect("the chain starts with the start state");
        ensure!(chain.len() <= 256, "the spawn prefix did not reach a player in 256 frames");
        table.shapes[id].traced = None;
        table.trace(&mut tr, id)?;
        let mut acc = Acc { obs: vec![None; table.obs_keys.len()], clipped: vec![0; table.shapes.len()], violations: Vec::new(), n_violations: 0, precise: 0 };
        let out = eval_node(&table.shapes, table.lw.room, id, xy, &mut acc)?;
        let f = chain.len() - 1;
        ensure!(acc.n_violations == 0 && acc.clipped.iter().all(|c| *c == 0), "the spawn prefix at frame {f} {xy:?}: {:?} (clipped {:?})", acc.violations, acc.clipped);
        let succ: BTreeSet<(usize, Option<(i16, i16, i16, i16)>)> = out.succ.into_iter().collect();
        ensure!(succ.len() == 1, "the spawn prefix at frame {f} {xy:?}: {} successors {succ:?}, not one", succ.len());
        let (tid, bx) = succ.into_iter().next().expect("one successor");
        let Some((xl, _, yl, _)) = bx.filter(|b| b.0 == b.1 && b.2 == b.3) else {
            bail!("the spawn prefix at frame {f} {xy:?}: the successor is not one cell ({tid}, {bx:?})")
        };
        // The successor's values are its seeds.
        let mut ranges: BTreeMap<Path, Range<A>> = BTreeMap::new();
        let mut lits: BTreeSet<Path> = BTreeSet::new();
        let tkey = table.shapes[tid].key;
        for (slot, o) in acc.obs.iter().enumerate() {
            let (sid, p) = &table.obs_keys[slot];
            if *sid != tid {
                continue;
            }
            match o {
                Some(Obs::Lit(lo, hi)) if table.lit_slot(tkey, p) => {
                    ranges.insert(p.clone(), (*lo, *hi));
                    lits.insert(p.clone());
                }
                Some(Obs::Num(lo, hi) | Obs::Lit(lo, hi)) => {
                    ranges.insert(p.clone(), (*lo, *hi));
                }
                _ => {}
            }
        }
        table.shapes[tid].lits = lits;
        chain.push((tid, (xl, yl)));
        if let Some(pl) = crate::trace::shapes::player_path(&lw.reps[&table.shapes[tid].key]) {
            // The player's speed range joins the successor's own speed.
            let (sp, zero) = (A::from_i16(spd_px), A::from_i16(0));
            for ax in ["x", "y"] {
                let q = field(&pl, &["spd", ax]);
                let r = ranges.get(&q).copied().unwrap_or((zero, zero));
                ranges.insert(q, (least(r.0, A::from_i16(-spd_px)), most(r.1, sp)));
            }
            table.shapes[tid].ranges = ranges;
            table.shapes[tid].traced = None;
            break (tid, (xl, yl));
        }
        table.shapes[tid].ranges = ranges;
    };
    say!(rep, "spawn prefix: {} frames, {:?} -> shape {end_id} at {end_xy:?}, {:.1} s", chain.len() - 1, chain.iter().map(|c| c.1).collect::<Vec<_>>(), t_chain.elapsed().as_secs_f64())?;

    let mut pass = 0usize;
    // How often each range has grown (`widen`).
    let mut grown: BTreeMap<(usize, Path), u32> = BTreeMap::new();
    let mut memo = Memo::<A>::default();
    let g1 = loop {
        pass += 1;
        ensure!(pass <= 16, "the level -1 ranges did not converge in 16 passes");
        let t_pass = std::time::Instant::now();
        let mut t_trace = std::time::Duration::ZERO;
        let sigs: Vec<Option<Sig<A>>> = (0..table.shapes.len()).map(|s| table.sig(s)).collect();
        memo.keep(&sigs);
        let mut ex = Explore::new(pack((end_id, end_xy.0, end_xy.1)));
        loop {
            ex.run(&table.shapes, table.lw.room, &memo, threads, table.obs_keys.len())?;
            // Nodes of shapes not traced yet wait for their trace.
            let pending = std::mem::take(&mut ex.pending);
            if pending.is_empty() {
                break;
            }
            let tt = std::time::Instant::now();
            let ids: BTreeSet<usize> = pending.iter().map(|(_, k)| unpack(*k).0).collect();
            for id in ids {
                if table.shapes[id].traced.is_none() {
                    table.trace(&mut tr, id)?;
                    say!(rep, "  pass {pass}: traced shape {id}: {}", table.shapes[id].traced.as_ref().unwrap().stats)?;
                }
            }
            t_trace += tt.elapsed();
            ex.stack = pending;
        }
        let n_obs = table.obs_keys.len();
        let n_shapes = table.shapes.len();
        memo.grow(n_shapes, n_obs);
        // Per shape: the memo's join (if all its nodes were reached) and this pass's.
        let mut obs: Vec<Option<Obs<A>>> = vec![None; n_obs];
        let mut reached: Vec<Vec<u64>> = vec![Vec::new(); n_shapes];
        for &k in &ex.keys {
            reached[unpack(k).0].push(k);
        }
        let mut reobserved = 0usize;
        for s in 0..n_shapes {
            let hits = ex.hits.get(s).copied().unwrap_or(0);
            let mut agg: Vec<Option<Obs<A>>> = if hits == memo.count[s] {
                std::mem::take(&mut memo.agg[s])
            } else {
                // Re-observe the reached memo nodes, forget the rest.
                let again: Vec<u64> = reached[s].iter().copied().filter(|k| memo.nodes.contains_key(k)).collect();
                reobserved += again.len();
                let keep: HashSet<u64> = reached[s].iter().copied().collect();
                memo.nodes.retain(|k, _| unpack(*k).0 != s || keep.contains(k));
                observe(&table.shapes, table.lw.room, &again, threads, n_obs)?
            };
            agg.resize(n_obs, None);
            if let Some(o) = ex.fresh_obs.get_mut(s).and_then(|o| o.take()) {
                join_obs(&mut agg, &o)?;
            }
            join_obs(&mut obs, &agg)?;
            memo.agg[s] = agg;
            memo.count[s] = reached[s].len();
            memo.sig[s] = if reached[s].is_empty() { None } else { table.sig(s) };
        }
        let n_fresh = ex.fresh.len();
        for (k, e) in ex.fresh.drain(..) {
            memo.nodes.insert(k, e);
        }
        let Explore { keys, recs, n_violations, n_precise, n_deaths, mut clipped, violations, .. } = ex;
        clipped.resize(n_shapes, 0);
        let g = Graph1::from_explore(keys, recs);
        let n_edges: usize = g.edges.iter().map(|e| e.len()).sum();
        say!(
            rep,
            "pass {pass}: {} nodes, {} edges, {} exit nodes, {n_deaths} death successors; {:.1} s ({:.1} s tracing); {n_precise} nodes evaluated precisely; {n_violations} violations; {n_fresh} nodes evaluated, {} reused, {reobserved} observed again",
            g.nodes.len(),
            n_edges,
            g.exits.iter().filter(|e| **e).count(),
            t_pass.elapsed().as_secs_f64(),
            t_trace.as_secs_f64(),
            g.nodes.len() - n_fresh
        )?;
        if clipped.iter().any(|c| *c > 0) {
            say!(rep, "  successors clipped to the window, per target shape: {:?}", clipped.iter().enumerate().filter(|(_, c)| **c > 0).collect::<Vec<_>>())?;
        }
        for v in violations.iter().take(VIOLATIONS_KEPT) {
            say!(rep, "  VIOLATION {v}")?;
        }
        // The inductive check.
        let mut changes: Vec<String> = Vec::new();
        for (slot, (id, p)) in table.obs_keys.clone().iter().enumerate() {
            let Some(o) = obs[slot] else { continue };
            let eligible = table.lit_slot(table.shapes[*id].key, p);
            let sh = &mut table.shapes[*id];
            let Some(t) = sh.traced.as_ref() else {
                // A shape with no reached node: nothing to check against.
                continue;
            };
            if let Some(c) = t.pins.get(p) {
                let o = o.hull();
                let holds = match (c, o) {
                    (Conc::Num(v), Obs::Num(lo, hi)) => lo == *v && hi == *v,
                    (Conc::Bool(b), Obs::Bool { f, t, u }) => !u && (if *b { !f } else { !t }),
                    _ => false,
                };
                if !holds {
                    changes.push(format!("shape {id}: pin {} = {c:?} does not hold ({o:?}): dropped", iface::show(p)));
                    if let (Conc::Num(v), Obs::Num(lo, hi)) = (c, o) {
                        sh.ranges.insert(p.clone(), widen::<A>((*v, *v), (lo, hi), false));
                    }
                    sh.demoted.insert(p.clone());
                    sh.traced = None;
                }
                continue;
            }
            // Only the slots seeded from a range (not the enumerated cell).
            if !t.seeds.iter().any(|s| matches!(s, Seed::Range(q) if q == p)) {
                continue;
            }
            // A literal holds while exactly it flows in, else becomes a hull.
            if sh.lits.contains(p) {
                let r = sh.ranges[p];
                if o != Obs::Lit(r.0, r.1) {
                    let Obs::Num(lo, hi) = o.hull() else { bail!("shape {id}: {} observed {o:?}", iface::show(p)) };
                    let w = (least(r.0, lo), most(r.1, hi));
                    changes.push(format!("shape {id}: the literal {} = [{}, {}] observed {o:?}: the range [{}, {}]", iface::show(p), px(r.0), px(r.1), px(w.0), px(w.1)));
                    sh.lits.remove(p);
                    sh.ranges.insert(p.clone(), w);
                    sh.traced = None;
                }
                continue;
            }
            if let (true, Obs::Lit(lo, hi), true) = (eligible, o, sh.unseeded.contains(p)) {
                sh.unseeded.remove(p);
                changes.push(format!("shape {id}: {} first observed the literal [{}, {}]", iface::show(p), px(lo), px(hi)));
                sh.ranges.insert(p.clone(), (lo, hi));
                sh.lits.insert(p.clone());
                sh.traced = None;
                continue;
            }
            if let (Some(r), Obs::Num(lo, hi)) = (sh.ranges.get(p).copied(), o.hull()) {
                if sh.unseeded.remove(p) {
                    if (lo, hi) != r {
                        changes.push(format!("shape {id}: {} first observed [{}, {}]", iface::show(p), px(lo), px(hi)));
                        sh.ranges.insert(p.clone(), (lo, hi));
                        if t.bounds.contains_key(p) {
                            sh.traced = None;
                        }
                    }
                    continue;
                }
                if below(lo, r.0) || below(r.1, hi) {
                    // `move` keeps rem in [-0.5, 0.5): outside is a finding.
                    let rem = rem_range::<A>();
                    ensure!(!is_rem(p) || !(below(lo, rem.0) || below(rem.1, hi)), "shape {id}: {} = [{}, {}] leaves rem's [-0.5, 0.5)", iface::show(p), px(lo), px(hi));
                    let n = grown.entry((*id, p.clone())).or_insert(0);
                    *n += 1;
                    let w = widen::<A>(r, (lo, hi), *n > 2);
                    let w = if is_rem(p) { (most(w.0, rem.0), least(w.1, rem.1)) } else { w };
                    changes.push(format!("shape {id}: {} [{}, {}] observed [{}, {}]: widened to [{}, {}]", iface::show(p), px(r.0), px(r.1), px(lo), px(hi), px(w.0), px(w.1)));
                    sh.ranges.insert(p.clone(), w);
                    if t.bounds.contains_key(p) {
                        sh.traced = None;
                    }
                }
            }
        }
        for c in changes.iter().take(40) {
            say!(rep, "  {c}")?;
        }
        if changes.len() > 40 {
            say!(rep, "  ... {} changes in all", changes.len())?;
        }
        if changes.is_empty() {
            ensure!(n_violations == 0, "the converged table has {n_violations} violations (above): it is not sound");
            break g;
        }
    };

    say!(rep, "\nconverged after {pass} passes; the ranges (px), per shape:")?;
    for (id, sh) in table.shapes.iter().enumerate() {
        let Some(t) = &sh.traced else { continue };
        let n = g1.nodes.iter().filter(|k| k.0 == id).count();
        say!(rep, "shape {id} ({:#x}): {n} nodes; {}", sh.key, t.stats)?;
        let rs: Vec<String> = sh
            .ranges
            .iter()
            .filter(|(p, _)| t.seeds.iter().any(|s| matches!(s, Seed::Range(q) if q == *p)))
            .map(|(p, r)| {
                if r.0 == r.1 {
                    format!("{}={}", iface::show(p), px(r.0))
                } else if sh.lits.contains(p) {
                    format!("{}=literal[{},{}]", iface::show(p), px(r.0), px(r.1))
                } else {
                    format!("{}=[{},{}]", iface::show(p), px(r.0), px(r.1))
                }
            })
            .collect();
        say!(rep, "    {}", rs.join(" "))?;
        if !sh.demoted.is_empty() {
            say!(rep, "    pins dropped: {}", sh.demoted.iter().map(iface::show).collect::<Vec<_>>().join(" "))?;
        }
    }

    let n = g1.nodes.len();
    let mut rev: Vec<Vec<u32>> = vec![Vec::new(); n];
    for (s, es) in g1.edges.iter().enumerate() {
        for &e in es {
            rev[e as usize].push(s as u32);
        }
    }
    let end_node = g1.index[&(end_id, end_xy.0, end_xy.1)];
    let sound = sound_d(&g1, &rev, chain.len() as u32 - 1, end_node);
    let start_d = sound[end_node as usize].saturating_add(chain.len() as u32 - 1);
    say!(
        rep,
        "\nsound d (a death costs a respawn; clipped parts dropped, the window checked on every filtered row): {} of {n} nodes finite, the largest {}; the start state's d = {start_d}; {} clipped and {} death nodes",
        sound.iter().filter(|d| **d != u32::MAX).count(),
        sound.iter().filter(|d| **d != u32::MAX).max().copied().unwrap_or(0),
        g1.clipped.iter().filter(|c| **c).count(),
        g1.deaths.iter().filter(|c| **c).count()
    )?;
    Ok(Built { by_hash: table.by_key, g1, sound, chain, start_d })
}

/// A KNOWN SOLUTION against the table (`rewrite l1 check`): `inputs`
/// replayed (`search::replay`: every `rnd` leaf, the run's seeds), every
/// state checked, and one on a lineage that exits that the table calls too
/// late for the exit `horizon` (a FRAME) makes the table UNSOUND: an error.
/// The replay, the table's d and the forward's filter count search STEPS
/// (two a frame under `--split-frame`: `settings::Clock`), so the horizon
/// is judged in steps, as the forward's filter judges it
/// (`Settings::minus_one`). The report, a line per step.
pub fn check_route<N: crate::search::rem::Rem>(inputs: &[u8], horizon: u32, spd: i32, s: &crate::settings::Settings) -> Result<String> {
    use crate::storage::cells::{block_cells, cell_xy};
    use std::fmt::Write as _;
    let mut rep = String::new();
    let table = table(spd, s)?;
    let clock = s.clock();
    writeln!(rep, "[l1 check] table: {} entries, start d {}, fingerprint {:016x}", table.len(), table.start_d, table.fingerprint())?;
    let run = crate::search::replay::Replay::<N>::of(inputs, None, s)?;
    let (exit, won) = run.exit.as_ref().ok_or_else(|| anyhow!("the inputs never exit the room"))?;
    let on = run.on_a_win();
    let h = clock.steps(horizon);
    let (mut checked, mut unknown, mut late) = (0usize, 0usize, BTreeSet::new());
    for (f, layer) in run.layers.iter().enumerate() {
        let mut line = Vec::new();
        for ((_, b), &on) in layer.iter().zip(&on[f]) {
            let shape = b.shape_hash();
            for cell in block_cells(b)? {
                let at = cell_xy(cell);
                match table.d_of(shape, cell) {
                    None => {
                        unknown += 1;
                        line.push(format!("{at:?} not a table node"));
                    }
                    Some(d) => {
                        checked += 1;
                        let bad = table.too_late(shape, cell, f as u32, h);
                        if bad && on {
                            late.insert(f);
                        }
                        line.push(format!("{at:?} d {}{}", if d == u32::MAX { "inf".to_string() } else { d.to_string() }, if bad { " too late" } else { "" }));
                    }
                }
            }
        }
        writeln!(rep, "[l1 check] step {f} ({}): {}", clock.show(f as u32), line.join(", "))?;
    }
    writeln!(rep, "[l1 check] exit during frame {} (step {exit}; {} winning leaves)", clock.frame_of(*exit), won.len())?;
    writeln!(rep, "[l1 check] {checked} states checked, {unknown} not table nodes; on the exiting lineages TOO LATE for horizon f{horizon} (step {h}) at steps {late:?}")?;
    ensure!(late.is_empty(), "{rep}the level -1 table calls states of a known solution too late at steps {late:?}: UNSOUND");
    Ok(rep)
}

/// The probe of the tree `opts.level_dir` (in its arithmetic `N`, its
/// marks too) against the table built for its settings `s`.
pub fn probe<N: crate::search::rem::Rem>(opts: &Opts, s: &crate::settings::Settings) -> Result<String> {
    measures_the_exit(s)?;
    let mut rep = String::new();
    let t_all = std::time::Instant::now();
    let Built { by_hash, g1, sound, chain, .. } = build_in(opts.spd_px, opts.threads, &mut rep, s)?;

    // Min sound d per 8 px tile (0-9, a-z, '+' above, '*' no path, '.' no node).
    say!(rep, "\nsound d per 8 px tile, the smallest over the table's shapes:")?;
    let mut best: HashMap<(i16, i16), u32> = HashMap::new();
    for (i, &(_, x, y)) in g1.nodes.iter().enumerate() {
        let e = best.entry((x.div_euclid(8), y.div_euclid(8))).or_insert(u32::MAX);
        *e = (*e).min(sound[i]);
    }
    for ty in -2i16..=17 {
        let line: String = (-2i16..=17)
            .map(|tx| match best.get(&(tx, ty)) {
                None => '.',
                Some(&u32::MAX) => '*',
                Some(&d) if d < 10 => (b'0' + d as u8) as char,
                Some(&d) if d < 36 => (b'a' + (d - 10) as u8) as char,
                Some(_) => '+',
            })
            .collect();
        say!(rep, "{:4} {line}", ty as i32 * 8)?;
    }

    // The soundness check against the recorded transitions: every edge of
    // the tree, as (source cell, target cell).
    use crate::storage::cells::{cell_xy, NO_CELL};
    let pairs = recorded_cell_pairs::<N>(&opts.level_dir, opts.threads)?;
    let mut pos_edges: HashSet<(i16, i16, i16, i16)> = HashSet::new();
    let mut exit_src: HashSet<(i16, i16)> = HashSet::new();
    for w in chain.windows(2) {
        pos_edges.insert((w[0].1 .0, w[0].1 .1, w[1].1 .0, w[1].1 .1));
    }
    for (s, es) in g1.edges.iter().enumerate() {
        let (_, sx, sy) = g1.nodes[s];
        for &e in es {
            let (_, dx, dy) = g1.nodes[e as usize];
            pos_edges.insert((sx, sy, dx, dy));
        }
        if g1.exits[s] {
            exit_src.insert((sx, sy));
        }
    }
    let xy_of = |c: u32| -> (i16, i16) { if c == NO_CELL { (NONE, NONE) } else { cell_xy(c).map(|(x, y)| (x as i16, y as i16)).expect("a grid cell") } };
    let (mut checked, mut crossings, mut deaths, mut bad) = (0u64, 0u64, 0u64, Vec::new());
    for &(s, d) in &pairs {
        let ((sx, sy), (dx, dy)) = (xy_of(s), xy_of(d));
        if sx != NONE && sx >= 128 {
            continue;
        }
        // A death or a respawn: not modelled (dead ends).
        if sx == NONE || dx == NONE {
            deaths += 1;
            continue;
        }
        if dx >= 128 {
            crossings += 1;
            if !exit_src.contains(&(sx, sy)) {
                bad.push(format!("({sx}, {sy}) -> exit"));
            }
            continue;
        }
        checked += 1;
        if !pos_edges.contains(&(sx, sy, dx, dy)) {
            bad.push(format!("({sx}, {sy}) -> ({dx}, {dy})"));
        }
    }
    bad.sort();
    say!(rep, "\nsoundness vs {}: {} recorded (source cell, target cell) pairs, {checked} in the room checked, {crossings} crossings checked, {deaths} deaths and respawns not modelled; {} VIOLATIONS", opts.level_dir.display(), pairs.len(), bad.len())?;
    for b in bad.iter().take(20) {
        say!(rep, "  not allowed: {b}")?;
    }

    compare_with_tree::<N>(opts, &by_hash, &g1, &sound, &mut rep)?;
    say!(rep, "\ntotal {:.1} s", t_all.elapsed().as_secs_f64())?;
    Ok(rep)
}

/// Every recorded edge of the tree in `dir` (through its last trusted
/// frame) as a `(source cell, target cell)` pair, once.
fn recorded_cell_pairs<N: crate::search::rem::Rem>(dir: &FsPath, threads: usize) -> Result<Vec<(u32, u32)>> {
    let last = crate::storage::record::done_frame(dir).ok_or_else(|| anyhow!("{}: no finished frame", dir.display()))?;
    let store = crate::storage::edges::EdgeStore::<N>::open(&dir, last)?;
    let mut all: rustc_hash::FxHashSet<(u32, u32)> = Default::default();
    for f in 1..=last {
        all.extend(store.cell_pairs(f, threads)?);
    }
    let mut v: Vec<(u32, u32)> = all.into_iter().collect();
    v.sort_unstable();
    Ok(v)
}

/// `probe`'s comparison with a level-0 tree: per frame, what the filter
/// would drop, and the marked states it calls too late.
fn compare_with_tree<N: Arithmetic>(opts: &Opts, by_hash: &HashMap<u64, usize>, g1: &Graph1, sound: &[u32], rep: &mut String) -> Result<()> {
    use crate::storage::cells::{cell_xy, NO_CELL};
    let xy_of = |c: u32| -> (i16, i16) { if c == NO_CELL { (NONE, NONE) } else { cell_xy(c).map(|(x, y)| (x as i16, y as i16)).expect("a grid cell") } };
    let marks = match &opts.marks {
        Some(p) => {
            // In the tree's arithmetic (its magic says it; another's is refused).
            let v = crate::frame::Visited::<N>::load(p)?;
            say!(rep, "\n{} marked states in {}", v.len(), p.display())?;
            Some(v)
        }
        None => None,
    };
    let tree = crate::storage::layer::Tree::<N>::open(&opts.level_dir, opts.to)?;
    say!(rep, "\nframe | states | too late (f + d > {}) | no exit path | death (kept) | left the room | other shape | not in the table | marked | MARKED TOO LATE", opts.ceiling)?;
    let mut samples: BTreeSet<String> = BTreeSet::new();
    for f in opts.from..=opts.to {
        let (mut states, mut late, mut nopath, mut dead, mut left, mut other, mut missing) = (0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64);
        let (mut marked, mut marked_late) = (0u64, 0u64);
        let mut by_cell: std::collections::BTreeMap<(u64, u32), Vec<(u64, u64)>> = Default::default();
        let (layer, _) = tree.layer(f, None, 1)?;
        for s in layer.states_iter() {
            by_cell.entry((tree.shape_of(s.region)?, s.cell())).or_default().push(s.key);
        }
        let mut shapes: Vec<u64> = by_cell.keys().map(|k| k.0).collect();
        shapes.dedup();
        for shape in shapes {
            let id = by_hash.get(&shape).copied();
            let mut late_cells: rustc_hash::FxHashSet<u32> = Default::default();
            for (&(_, cell), keys) in by_cell.range((shape, 0)..=(shape, u32::MAX)) {
                let rows = keys.len() as u64;
                states += rows;
                if cell == NO_CELL {
                    dead += rows;
                    continue;
                }
                let (x, y) = xy_of(cell);
                if x != NONE && x >= 128 {
                    left += rows;
                    continue;
                }
                let Some(id) = id else {
                    other += rows;
                    if samples.len() < 24 {
                        samples.insert(format!("f{f:03}: {rows} rows of shape {shape:#x} (not a table shape) at ({x}, {y})"));
                    }
                    continue;
                };
                match g1.index.get(&(id, x, y)) {
                    None => {
                        missing += rows;
                        if samples.len() < 24 {
                            samples.insert(format!("f{f:03}: {rows} rows of shape {id} at ({x}, {y}): not a table node"));
                        }
                    }
                    Some(&i) => {
                        let d = sound[i as usize];
                        if d == u32::MAX {
                            nopath += rows;
                            late += rows;
                            late_cells.insert(cell);
                        } else if f + d > opts.ceiling {
                            late += rows;
                            late_cells.insert(cell);
                        }
                    }
                }
            }
            // A marked state wins by the horizon: called too late is a finding.
            if let Some(m) = &marks {
                for (&(_, cell), keys) in by_cell.range((shape, 0)..=(shape, u32::MAX)) {
                    for &key in keys {
                        if m.contains(shape, key, cell) {
                            marked += 1;
                            if late_cells.contains(&cell) {
                                marked_late += 1;
                                if samples.len() < 24 {
                                    let (x, y) = xy_of(cell);
                                    samples.insert(format!("f{f:03}: a MARKED state of shape {shape:#x} at ({x}, {y}) is too late"));
                                }
                            }
                        }
                    }
                }
            }
        }
        let pc = |x: u64| 100.0 * x as f64 / states.max(1) as f64;
        say!(rep, "f{f:03} | {states} | {late} ({:.1}%) | {nopath} | {dead} | {left} | {other} | {missing} | {marked} | {marked_late}", pc(late))?;
    }
    for x in &samples {
        say!(rep, "  {x}")?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::pico8_num::{Pico8Num as P8, Pico8NumInterval};

    /// A table saved in a tree reads back as the tree's (its fingerprint
    /// checked against the record's); its fingerprint is a fixed function
    /// of its entries (pinned: a tree records it, and a toolchain's hasher
    /// must not move it).
    #[test]
    fn a_trees_table_reads_back_under_its_fingerprint() {
        let dir = crate::testutil::TestDir::new("l1-tree");
        let d: rustc_hash::FxHashMap<(u64, i16, i16), u32> = [((7, 3, -4), 12), ((7, 3, 5), u32::MAX), ((0x9e37_79b9_7f4a_7c15, -16, 140), 0)].into_iter().collect();
        let t = CostToGo { d: d.clone(), start_d: 49 };
        assert_eq!(t.fingerprint(), 0x8475_2014_f2ed_1e20);
        assert_ne!(CostToGo { d, start_d: 48 }.fingerprint(), t.fingerprint(), "the start's d counts");
        assert!(tree_table(&dir, t.fingerprint()).is_err(), "no table in the tree");
        t.save_in(&dir).expect("save");
        assert!(tree_table(&dir, t.fingerprint() ^ 1).is_err(), "another fingerprint than the record's");
        let back = tree_table(&dir, t.fingerprint()).expect("the tree's table");
        assert_eq!((&back.d, back.start_d), (&t.d, t.start_d));
    }

    /// THE POSITION OBJECT IS ONE RULE: on every representative of the
    /// lattice walks of room (1,0) and room (4,2), the object level -1
    /// locates (a path in the tracer's state) is the one `shape::Anchors`
    /// names in its block - the player where one is, else the spawn, both
    /// met.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: two rooms' lattice walks, ~20 CPU-s"]
    fn the_located_object_is_the_anchors_position() {
        use celeste_engine::shape::Anchors;
        let (mut players, mut spawns) = (0, 0);
        for s in [crate::settings::Settings::default(), crate::settings::Settings { room: (4, 2), ..Default::default() }] {
            let run = crate::settings::Run::new(&s, crate::abstraction::Level::EXACT);
            let lw = crate::trace::walk::room_constant_lattice::<celeste_core::arith::Fixed>(&crate::trace::walk::Walk { run: &run, only: None }).expect("the walk");
            for st in lw.reps.values() {
                // The located object's slot (its holder's), and the table it points at.
                let (b, slot): (celeste_engine::Rt2<P8>, Vec<u32>) = crate::trace::block::skeleton_bound(st, lw.room, located_object(st).as_slice()).expect("the slot binds");
                let located = slot.first().map(|&c| match b.cols[c as usize] {
                    celeste_engine::Col::U(celeste_engine::AV::Ptr(t)) => t,
                    ref other => panic!("the located slot holds {other:?}, not an object"),
                });
                let anchors = Anchors::of(&b);
                assert_eq!(located, anchors.position.map(|p| p.obj), "room {:?}: level -1 locates another object than the anchors' position", s.room);
                match anchors.player {
                    Some(_) => players += 1,
                    None => spawns += located.is_some() as usize,
                }
            }
        }
        assert!(players > 0 && spawns > 0, "{players} representatives with a player, {spawns} with only a spawn");
    }

    fn num(lo: i32, hi: i32) -> Val<P8> {
        Val::Num(Pico8NumInterval::new(P8::from_raw(lo), P8::from_raw(hi)))
    }

    /// The balloon's full-period premise over a select of two literal phases:
    /// undecided when joined, true once lifted.
    #[test]
    fn a_select_of_literal_phases_keeps_its_full_period_width() {
        let period = 0xffff;
        let build = |what: Option<Lift>| -> (Graph<P8>, NodeId) {
            let mut g = Graph::default();
            let mut memo = HashMap::new();
            let mut mk = |g: &mut Graph<P8>, op: Op<P8>, args: Vec<NodeId>| match what {
                Some(w) => lift(g, op, args, w, &mut memo),
                None => g.fold(op, args),
            };
            let shown = g.leaf(Op::Cell(0));
            let zero = g.leaf(Op::Const(0, 0));
            let c = mk(&mut g, Op::Gt, vec![shown, zero]);
            let phase = g.leaf(Op::Const(0, period));
            let step = g.leaf(Op::Const(655, 655));
            let advanced = mk(&mut g, Op::Add, vec![phase, step]);
            let v = mk(&mut g, Op::Sel, vec![c, advanced, phase]);
            let hi = mk(&mut g, Op::Hi, vec![v]);
            let lo = mk(&mut g, Op::Lo, vec![v]);
            let width = mk(&mut g, Op::Sub, vec![hi, lo]);
            let p = g.leaf(Op::Const(period, period));
            let full = mk(&mut g, Op::Ge, vec![width, p]);
            (g, full)
        };
        let cells: HashMap<u32, Val<P8>> = [(0, num(-0x10000, 0x10000))].into_iter().collect();
        let (g, full) = build(None);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[full as usize], Val::Bool(None), "joined, the width is undecided");
        for w in [Lift::Ends, Lift::All] {
            let (g, full) = build(Some(w));
            assert_eq!(eval(&g, &cells, Lanes::One, None)[full as usize], Val::Bool(Some(true)), "lifted, each arm is a full period");
        }
    }

    /// A tile loop's `start + 2 <= end` over one joined `x`: `Lift::All`
    /// decides it (two tiles per lane), `Lift::Ends` does not.
    #[test]
    fn lifting_keeps_a_tile_loop_over_one_x_two_tiles_wide() {
        let build = |what: Lift| -> (Graph<P8>, NodeId) {
            let mut g = Graph::default();
            let mut memo = HashMap::new();
            let mut mk = |g: &mut Graph<P8>, op: Op<P8>, args: Vec<NodeId>| lift(g, op, args, what, &mut memo);
            let moved = g.leaf(Op::Cell(0));
            let zero = g.leaf(Op::Const(0, 0));
            let c = mk(&mut g, Op::Gt, vec![moved, zero]);
            let (a, b) = (g.leaf(Op::Const(44 << 16, 44 << 16)), g.leaf(Op::Const(52 << 16, 52 << 16)));
            let x = mk(&mut g, Op::Sel, vec![c, a, b]);
            let k = |g: &mut Graph<P8>, v: i32| g.leaf(Op::Const(v << 16, v << 16));
            let (one, five, eight, two) = (k(&mut g, 1), k(&mut g, 5), k(&mut g, 8), k(&mut g, 2));
            let x1 = mk(&mut g, Op::Add, vec![x, one]);
            let sd = mk(&mut g, Op::Div, vec![x1, eight]);
            let start = mk(&mut g, Op::Flr, vec![sd]);
            let xe = mk(&mut g, Op::Add, vec![x1, five]);
            let ed = mk(&mut g, Op::Div, vec![xe, eight]);
            let end = mk(&mut g, Op::Flr, vec![ed]);
            let third = mk(&mut g, Op::Add, vec![start, two]);
            let more = mk(&mut g, Op::Le, vec![third, end]);
            (g, more)
        };
        let cells: HashMap<u32, Val<P8>> = [(0, num(-0x10000, 0x10000))].into_iter().collect();
        let (g, more) = build(Lift::Ends);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[more as usize], Val::Bool(None));
        let (g, more) = build(Lift::All);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[more as usize], Val::Bool(Some(false)), "per lane, no third tile");
    }
}

#[cfg(test)]
mod room_tests {
    /// Room (7,1)'s table builds and passes its own checks (optimum 86).
    #[test]
    #[ignore = "pre-merge, ./check.sh all runs it: a lattice walk and five passes, ~250 CPU-s"]
    fn room_71_table_builds_with_its_balloon() {
        let s = crate::settings::Settings { room: (7, 1), ..Default::default() };
        let t = super::table(5, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert_eq!(t.start_d, 45);
    }

    /// THE KNOWN ROUTE AGAINST A SPLIT TABLE: room (1,0) under
    /// `--split-frame` (the table's d, the replay and the forward's filter
    /// all in steps, two a frame), its any% 99 route judged at its exit
    /// frame. Comparing the steps with the frame horizon called the route
    /// too late from step 57 on (`rewrite l1 check`, before the fix).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s split lattice walk and its passes, ~80 CPU-s"]
    fn a_split_rooms_known_route_is_judged_in_steps() {
        let s = crate::settings::Settings { room: (1, 0), split_frame: true, ..Default::default() };
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = super::check_route::<celeste_core::arith::Fixed>(&inputs, 99, 5, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("exit during frame 99 (step 198;"), "{rep}");
        // One frame earlier is a horizon the route cannot meet: the table
        // must call it too late (the check is live).
        let e = super::check_route::<celeste_core::arith::Fixed>(&inputs, 98, 5, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }

    /// Room (1,0)'s table in FLOAT (Celia's start): start d 44, as fixed's.
    #[test]
    #[ignore = "pre-merge, ./check.sh all runs it: a float lattice walk and its passes, ~110 CPU-s"]
    fn room_10_float_table_builds() {
        let s = crate::settings::Settings { room: (1, 0), arith: crate::settings::Arith::Float(crate::settings::FloatTool::Celia), loading_jank: crate::starts::celia_jank((1, 0)).expect("Celia's J"), ..Default::default() };
        let t = super::table(5, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert_eq!(t.start_d, 44);
    }
}
