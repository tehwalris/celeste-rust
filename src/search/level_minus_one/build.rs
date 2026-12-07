//! THE LEVEL -1 TABLE BUILT from the traced frames AS THEY ARE. The walk
//! traces every (shape, region) frame the kernels are built from
//! (`Walked::frames`: the exact level's, which the kernel cache keeps:
//! `compiled::cache::walk`); its graph, before the lowering duplicates it, is
//! evaluated once per question (`transpile::eval`, nothing forked) over every
//! state at once:
//!
//! - THE RANGES: per shape, the hull of what each input can hold, from the
//!   start state up through every frame to a fixpoint (`settle`);
//! - THE TUPLES, where the room has moving platforms: per shape, the values
//!   its CLOCK (`clocks`: the platforms' cells and `freeze`, which stops them)
//!   can hold by the filter's horizon, as whole tuples, each with where its
//!   states' player can be: from the start's, each tuple exact through every
//!   frame and every other input at its range, to a fixpoint (`settle`). A
//!   carry's `x - last` is a number at a tuple, and a player past the screen's
//!   edge is a frozen frame's, which moves no platform;
//! - THE REACH: per (shape, player cell), that cell exact, the shape's tuples
//!   that can hold a player there exact and every other input at its range:
//!   per successor shape the hull of the cells one frame can put the player
//!   in, and whether it can win or die (`reach`);
//! - THE DISTANCE: breadth first from the wins over those hulls (`distances`).
//!
//! The lanes are CONCRETE states, numbers, not sets (`cone`, its rules
//! tested below). An outcome whose model may end on a lane (a loop past its
//! unrolling, a raise) is a REFUSAL unless a case split on the values it
//! reads rules it out (`never`): nothing is assumed of how Celeste moves.
//! What is assumed, the one premise: a death costs the respawn, the frames
//! and cell of the start's own (`respawn`).

use std::collections::{BTreeMap, BTreeSet, HashMap};

use anyhow::{anyhow, ensure, Result};
use celeste_core::arith::{Arithmetic as _, Fixed, Interval};
use celeste_core::room::Room;
use celeste_engine::runtime2::{Rt2, AV};
use celeste_engine::widening;
use celeste_tracer::recipe::Traced as _;

use super::CostToGo;
use crate::par::Pool;
use crate::settings::Settings;
use crate::trace::walk::{Region, ShapeKey};
use crate::transpile::eval::{eval, eval_forcing, fold, Lanes};
use crate::transpile::garith::GraphArith as _;
use crate::transpile::graph::{NodeId, Op};

// 16.16's alone (`super::table` refuses the doubles).
type Graph = crate::transpile::graph::Graph<Fixed>;
type Val = crate::transpile::eval::Val<Fixed>;
type Walked = crate::trace::lower::Walked<Fixed>;

/// A frame's outcomes as roots of one folded graph.
struct Cone {
    graph: Graph,
    outs: Vec<Vec<NodeId>>,
}

/// `roots` per outcome, read on CONCRETE lanes: a lane holds a number, not
/// a set, so every fork covers it and every condition is known; an overflow
/// is the console's, which the evaluation covers (and an interval's ends,
/// `Lo`/`Hi`, are anywhere in its hull, as `eval` reads them over the
/// lanes). Two facts the evaluation cannot see:
///
/// - THE REMAINDER: `(x - 1/2) - flr(x)` lies in `move`'s `[-1/2, 1/2)`
///   (exactly, where `x - 1/2` cannot wrap);
/// - THE PHASE'S WIDTH: a full-period phase owes its width
///   (`Stored::FullPeriod`: `Hi(v) - Lo(v)` against the period, the only
///   width the frame takes): a fact of the forward's rows, which hold it as
///   a set; a lane's phase is a number the canonical period covers (`sin`
///   is periodic in it), so its width reads as the period.
fn cone(g: &Graph, roots: &[Vec<NodeId>], room: &Room) -> Cone {
    const PERIOD: i32 = widening::BALLOON_PERIOD_RAW;
    let need = g.reachable(&roots.concat());
    let mut lanes = g.like();
    let first = g.rebuild_into(Some(&need), &mut lanes, |i, n, args, out| match n.op {
        Op::Known | Op::ForkOk(..) | Op::NoWrap => Some(out.leaf(Op::ConstBool(true))),
        Op::Sub if is_width(g, i) => Some(out.leaf(Op::Const(PERIOD, PERIOD))),
        Op::Sub => remainder(out, args),
        Op::Sel => select(out, args),
        _ => None,
    });
    let map = |outs: &[Vec<NodeId>], m: &[NodeId]| -> Vec<Vec<NodeId>> { outs.iter().map(|r| r.iter().map(|n| m[*n as usize]).collect()).collect() };
    let mid = map(roots, &first);
    let (graph, second) = fold(&lanes, &mid.concat(), Some(room));
    Cone { outs: map(&mid, &second), graph }
}

/// Is `n` `Hi(v) - Lo(v)`, a value's width?
fn is_width(g: &Graph, n: NodeId) -> bool {
    let node = g.get(n);
    node.op == Op::Sub && g.get(node.args[0]).op == Op::Hi && g.get(node.args[1]).op == Op::Lo && g.get(node.args[0]).args == g.get(node.args[1]).args
}

/// `a - b` (operands of `out`) as THE REMAINDER where it is one (`cone`):
/// `a = x - 1/2`, `b = flr(x)`, restricted to `[-1/2, 1/2)` where `x >=
/// -32767.5` (`x - 1/2` does not wrap).
fn remainder(out: &mut Graph, args: &[NodeId]) -> Option<NodeId> {
    const HALF: i32 = 0x8000;
    const LEAST: i32 = i32::MIN + HALF;
    let (a, b) = (out.get(args[0]).clone(), out.get(args[1]).clone());
    if !(a.op == Op::Sub && b.op == Op::Flr && a.args[0] == b.args[0] && out.point(a.args[1]) == Some(Fixed::from_raw(HALF))) {
        return None;
    }
    let (lo, hi) = widening::range::<Fixed>(widening::REM.0, widening::REM.1);
    let r = out.fold(Op::Sub, args.to_vec());
    let held = out.fold(Op::Restrict(Fixed::lit(lo), Fixed::lit(hi)), vec![r]);
    let least = out.leaf(Op::Const(LEAST, LEAST));
    let no_wrap = out.fold(Op::Ge, vec![a.args[0], least]);
    Some(out.fold(Op::Sel, vec![no_wrap, held, r]))
}

/// `Sel(c, a, b)` (operands of `out`) with each arm held to what it is on
/// the lanes that take it, where `c` compares that arm itself with
/// constants (`held`): `a` where `c` is true, `b` where it is false. The
/// evaluation joins a select's arms each over its whole hull: the draw's `if
/// this.x<-1 or this.x>121 then this.x=clamp(this.x,-1,121) end` leaves `x`
/// in [-1, 121], where the join leaves it the hull it came in with.
fn select(out: &mut Graph, args: &[NodeId]) -> Option<NodeId> {
    let (c, mut arms) = (args[0], [args[1], args[2]]);
    for (v, truth) in arms.iter_mut().zip([true, false]) {
        let (lo, hi) = held(out, c, *v, truth, 8);
        if (lo, hi) != Fixed::unknown().ends() && lo <= hi {
            *v = out.fold(Op::Restrict(Fixed::lit(lo), Fixed::lit(hi)), vec![*v]);
        }
    }
    (arms != args[1..]).then(|| out.fold(Op::Sel, vec![c, arms[0], arms[1]]))
}

/// The interval `v` lies in on the lanes where condition `c` is `truth`, by
/// `c`'s comparisons of `v` itself with constants under `Not`, `And` and `Or`,
/// `depth` deep (every number where nothing bounds it; `v < k` is held to
/// `v <= k`, a step looser; inverted where no lane makes `c` `truth`).
fn held(g: &Graph, c: NodeId, v: NodeId, truth: bool, depth: u32) -> (Fixed, Fixed) {
    let (n, all) = (g.get(c), Fixed::unknown().ends());
    match n.op {
        _ if depth == 0 => all,
        Op::Not => held(g, n.args[0], v, !truth, depth - 1),
        Op::And | Op::Or => {
            let [(xl, xh), (yl, yh)] = [0, 1].map(|i| held(g, n.args[i], v, truth, depth - 1));
            // Both sides (a true And, a false Or), or either.
            if (n.op == Op::And) == truth { (xl.max(yl), xh.min(yh)) } else { (xl.min(yl), xh.max(yh)) }
        }
        Op::Lt | Op::Le | Op::Gt | Op::Ge if n.args.contains(&v) => {
            let left = n.args[0] == v;
            match g.point(n.args[left as usize]) {
                Some(k) if (matches!(n.op, Op::Lt | Op::Le) == left) == truth => (all.0, k),
                Some(k) => (k, all.1),
                None => all,
            }
        }
        _ => all,
    }
}

/// Evaluations a case split may take (`never`).
const CASES: usize = 4000;

/// Is condition `n`, undecided over the lanes, false on each? By cases on
/// the values it reads (a tile loop's `flr(x/8) + 3 <= (x+5)/8` on the moved `x`):
/// false on every unit interval of each one's hull (`budget`: evaluations
/// left).
fn never(g: &Graph, vals: &[Val], n: NodeId, mut budget: usize) -> bool {
    if vals[n as usize] == Val::Bool(Some(false)) {
        return true;
    }
    // `n` down to the values it is made of, each a cell (a select of
    // numbers one: a moved position).
    fn cut(g: &Graph, n: NodeId, out: &mut Graph, made: &mut HashMap<NodeId, NodeId>) -> NodeId {
        if let Some(&m) = made.get(&n) {
            return m;
        }
        let (op, bool) = (&g.get(n).op, g.ty(n).is_bool());
        let arith = matches!(op, Op::Const(..) | Op::ConstBool(_) | Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Neg | Op::Abs | Op::Flr | Op::Min | Op::Max);
        let m = if arith || matches!(op, Op::And | Op::Or | Op::Not | Op::Lt | Op::Le | Op::Gt | Op::Ge) || (bool && *op == Op::Sel) {
            let args: Vec<NodeId> = g.get(n).args.iter().map(|a| cut(g, *a, out, made)).collect();
            out.fold(op.clone(), args)
        } else {
            out.set_cell_kind(n, g.ty(n));
            out.leaf(Op::Cell(n))
        };
        made.insert(n, m);
        m
    }
    let (mut out, mut made) = (g.like(), HashMap::new());
    let root = cut(g, n, &mut out, &mut made);
    let cells = out.cone(&[root]).into_iter().filter_map(|m| if let Op::Cell(c) = out.get(m).op { Some((c, vals[c as usize])) } else { None });
    let mut held: HashMap<u32, Val> = cells.collect();
    cases(&out, root, &mut held, 2, &mut budget)
}

/// Is `root` false by cases on at most `depth` of its numbers `held`
/// (`budget`: evaluations left)?
fn cases(g: &Graph, root: NodeId, held: &mut HashMap<u32, Val>, depth: usize, budget: &mut usize) -> bool {
    if *budget == 0 {
        return false;
    }
    *budget -= 1;
    if eval(g, held, Lanes::Over, None)[root as usize] == Val::Bool(Some(false)) {
        return true;
    }
    if depth == 0 {
        return false;
    }
    let floors = |v: &Val| if let Val::Num(iv) = v { Some(Fixed::floor_hull(*iv)) } else { None };
    let mut on: Vec<(i64, i64, u32, Val)> = held.iter().filter_map(|(c, v)| floors(v).map(|(lo, hi)| (lo, hi, *c, *v))).filter(|(lo, hi, ..)| (1..64).contains(&(hi - lo))).collect();
    on.sort_by_key(|o| (o.1 - o.0, o.2));
    on.into_iter().any(|(lo, hi, c, was)| {
        let all = (lo..=hi).all(|v| {
            let unit = (v as i32) << 16;
            held.insert(c, Val::Num(Interval::new(Fixed::from_raw(unit), Fixed::from_raw(unit | 0xffff))));
            cases(g, root, held, depth - 1, budget)
        });
        held.insert(c, was);
        all
    })
}

/// What each input cell of a shape can hold.
type Ranges = BTreeMap<ShapeKey, HashMap<u32, Val>>;

/// Times a range may grow before it is any value.
const GROWTHS: u32 = 64;

fn join(a: Val, b: Val) -> Val {
    match (a, b) {
        (Val::Num(x), Val::Num(y)) => Val::Num(x.hull(y)),
        (Val::Bool(x), Val::Bool(y)) if x == y => Val::Bool(x),
        _ => Val::Bool(None),
    }
}

fn any(v: Val) -> Val {
    match v {
        Val::Num(_) => Val::Num(Fixed::unknown()),
        Val::Bool(_) => Val::Bool(None),
    }
}

/// A frame's outcomes that stay in the room (another room's shape is the
/// exit, no input of a frame here), as `settle` reads them: one cone of
/// their roots (per outcome its live, then each field) and per outcome its
/// shape, its fields (cell, widened to any number) and its unknown booleans.
struct Flow {
    shape: ShapeKey,
    region: Option<Region>,
    cone: Cone,
    outs: Vec<(ShapeKey, Vec<(u32, bool)>, Vec<u32>)>,
}

/// Every frame's flow, of the fields `keeps` (an outcome's shape, a cell) says.
fn flows(w: &Walked, pool: &Pool, keeps: impl Fn(&ShapeKey, &u32) -> bool + Sync) -> Result<Vec<Flow>> {
    pool.map(w.frames.len(), |i| {
        let ((shape, region), b) = &w.frames[i];
        let (mut roots, mut outs) = (Vec::new(), Vec::new());
        for o in b.outcomes.iter().filter(|o| w.shapes.contains_key(&o.shape)) {
            let kept = || o.fields.iter().zip(&o.roots.fields).filter(|(f, _)| keeps(&o.shape, &f.cell));
            roots.push(std::iter::once(o.roots.live).chain(kept().map(|(_, n)| *n)).collect());
            outs.push((o.shape, kept().map(|(f, _)| (f.cell, f.uniform.is_some())).collect(), o.unknown.iter().copied().filter(|c| keeps(&o.shape, c)).collect()));
        }
        Ok(Flow { shape: *shape, region: *region, cone: cone(&b.graph, &roots, w.room()), outs })
    })
}

/// The start state's input cells: its constants, its `rnd` draws their
/// literals.
fn start_cells(w: &Walked) -> Vec<(u32, Val)> {
    let held = |cell: &u32, v: &AV<Fixed>| match (w.start_ivals.get(cell), v) {
        (Some(Some((lo, hi))), _) => Val::Num(Interval::new(Fixed::from_lit(*lo), Fixed::from_lit(*hi))),
        (Some(None), _) => Val::Num(Fixed::unknown()),
        (None, AV::Num(v)) => Val::exact_num(*v),
        (None, AV::Bool(b)) => Val::Bool(Some(*b)),
        // (A button, which no frame reads before it is reset.)
        (None, _) => Val::Bool(None),
    };
    w.shapes[&w.start].cells.iter().map(|(cell, v)| (*cell, held(cell, v))).collect()
}

/// Per shape its CLOCK's input cells: where it has moving platforms, their
/// JOINT cells (`shape::JOINT`: every platform's `x`, `last`, `spd.x`,
/// `rem.x`) and its GATE last, else none. Which cells are the clock's is a
/// choice of precision: whatever they do, every tuple a state holds is
/// enumerated.
///
/// THE GATE is the global `freeze`, which stops the platforms (a frame that
/// starts with `freeze > 0` updates no object). A player past the screen's
/// edge at a frame's start is a frozen frame's (its `_draw` returned before
/// the clamp to x [-1, 121]), so it rides no platform: a relation the ranges
/// cannot hold, whose joins take a freeze's arms to any number.
type Clocks = BTreeMap<ShapeKey, Vec<u32>>;

fn clocks(w: &Walked) -> Result<Clocks> {
    let clock = |k: &ShapeKey, i: &crate::trace::lower::Input<Fixed>| {
        let gate = if i.joint.is_empty() { None } else { Some(i.freeze.ok_or_else(|| anyhow!("shape {k:#x}: no `freeze`"))?) };
        Ok((*k, i.joint.iter().copied().chain(gate).collect()))
    };
    w.shapes.iter().map(|(k, i)| clock(k, i)).collect()
}

/// A TUPLE: the values of a shape's clock, each a number (raw).
type Tuple = Vec<i32>;

/// A value as a clock's: a number, else `None`.
fn point(v: Val) -> Option<i32> {
    match v {
        Val::Num(iv) => iv.as_point().map(Fixed::lit),
        Val::Bool(_) => None,
    }
}

/// A clock's number as a value.
fn exact(v: i32) -> Val {
    Val::exact_num(Fixed::from_lit(v))
}

/// A NODE of `settle`: states of one shape, the least step one is reached at,
/// and what their cells hold.
struct Node {
    shape: ShapeKey,
    step: u32,
    holds: HashMap<u32, Val>,
}

impl Node {
    /// The floors of where its states' player (its cells `xy`) can be (a cell
    /// it does not hold at its range `at`).
    fn floors(&self, xy: &[u32; 2], at: &Ranges) -> [(i64, i64); 2] {
        xy.map(|c| match self.holds.get(&c).unwrap_or_else(|| &at[&self.shape][&c]) {
            Val::Num(i) => Fixed::floor_hull(*i),
            Val::Bool(_) => (0, -1),
        })
    }
}

/// THE TUPLES' PASS of `settle`: over the `ranges`, to step `step`, the
/// regions' frames `px` wide.
struct Over<'a> {
    ranges: &'a Ranges,
    clocks: &'a Clocks,
    step: u32,
    px: i64,
}

/// Is `c` a cell the tuples' nodes of shape `k` hold: the clock's, or the
/// player's place?
fn of_tuples(w: &Walked, clocks: &Clocks, k: &ShapeKey, c: &u32) -> bool {
    clocks[k].contains(c) || w.shapes[k].player.is_some_and(|p| p.contains(c))
}

/// THE FIXPOINT of both passes (the module doc): from the start state's, each
/// node through every frame of its shape, each live outcome's fields joined
/// into the node they belong to, until none grows.
///
/// - THE RANGES (`over` none): a node a shape, holding all its cells; one
///   that grows GROWTHS times is any value.
/// - THE TUPLES: a node a shape and tuple of its clock reached by a step,
///   holding its clock and its player's place (one that grows GROWTHS times
///   is at its range, as every other cell is), through the frames whose
///   region that place meets. An outcome's clock is split into numbers
///   (`split`), or is an error: nothing here enumerates a set.
fn settle(w: &Walked, flows: &[Flow], over: Option<Over>, pool: &Pool) -> Result<Vec<Node>> {
    let (room, over) = (w.room(), over.as_ref());
    let clock = |k: &ShapeKey| over.map_or(&[][..], |o| &o.clocks[k]);
    let mut nodes: Vec<Node> = Vec::new();
    let (mut index, mut grown): (HashMap<(ShapeKey, Tuple), usize>, HashMap<(usize, u32), u32>) = Default::default();
    // A state seen: its node's key, the step, what its other cells hold.
    let seen = |to: ShapeKey, step: u32, mut holds: Vec<(u32, Val)>| -> Result<((ShapeKey, Tuple), u32, Vec<(u32, Val)>)> {
        let mut key = Tuple::new();
        for c in clock(&to) {
            let v = holds.iter().position(|h| h.0 == *c).map(|i| holds.swap_remove(i).1);
            key.push(v.and_then(point).ok_or_else(|| anyhow!("level -1: a state of shape {to:#x} holds no number in its clock's cell {c}: {v:?}"))?);
        }
        Ok(((to, key), step, holds))
    };
    let start = start_cells(w).into_iter().filter(|(c, _)| over.is_none_or(|o| of_tuples(w, o.clocks, &w.start, c))).collect();
    let mut found = vec![seen(w.start, 0, start)?];
    for round in 0..1000 {
        let mut grew: BTreeMap<ShapeKey, BTreeSet<usize>> = BTreeMap::new();
        for (key, step, holds) in found {
            let to = key.0;
            let n = *index.entry(key).or_insert_with_key(|(_, t)| {
                nodes.push(Node { shape: to, step: u32::MAX, holds: clock(&to).iter().copied().zip(t.iter().map(|v| exact(*v))).collect() });
                nodes.len() - 1
            });
            let node = &mut nodes[n];
            let mut more = step < node.step;
            node.step = node.step.min(step);
            for (c, v) in holds {
                let w = match node.holds.get(&c) {
                    None => v,
                    Some(old) if join(*old, v) == *old => continue,
                    Some(old) => {
                        let t = grown.entry((n, c)).or_insert(0);
                        *t += 1;
                        match over {
                            _ if *t <= GROWTHS => join(*old, v),
                            None => any(*old),
                            Some(o) => join(v, o.ranges[&to][&c]),
                        }
                    }
                };
                node.holds.insert(c, w);
                more = true;
            }
            if more {
                grew.entry(to).or_default().insert(n);
            }
        }
        if grew.is_empty() {
            eprintln!("[level -1] {}: {} nodes, {round} rounds", if over.is_some() { "tuples" } else { "ranges" }, nodes.len());
            return Ok(nodes);
        }
        let meets = |n: &Node, f: &Flow| match (over, f.region, w.shapes[&n.shape].player) {
            (Some(o), Some(r), Some(xy)) => n.floors(&xy, o.ranges).iter().zip([r.ix, r.iy]).all(|((lo, hi), i)| *lo < (i as i64 + 1) * o.px && i as i64 * o.px <= *hi),
            _ => true,
        };
        let due = |n: &usize, f: &Flow| over.is_none_or(|o| nodes[*n].step < o.step) && meets(&nodes[*n], f);
        let jobs: Vec<(usize, &Flow)> = flows.iter().flat_map(|f| grew.get(&f.shape).into_iter().flatten().filter(|n| due(n, f)).map(|n| (*n, f)).collect::<Vec<_>>()).collect();
        let next = pool.map(jobs.len(), |j| {
            let (n, f) = (&nodes[jobs[j].0], jobs[j].1);
            let mut all: HashMap<u32, Val>;
            let held = match over {
                None => &n.holds,
                Some(o) => {
                    all = o.ranges[&n.shape].clone();
                    all.extend(&n.holds);
                    &all
                }
            };
            let vals = eval(&f.cone.graph, held, Lanes::Over, Some(room));
            let mut next = Vec::new();
            for (r, (to, fields, unknown)) in f.cone.outs.iter().zip(&f.outs) {
                let members: Vec<NodeId> = clock(to).iter().filter_map(|c| fields.iter().position(|f| *f == (*c, false))).map(|i| r[1 + i]).collect();
                let mut take = |vals: &[Val]| {
                    let fields = fields.iter().zip(&r[1..]).map(|((c, any), n)| (*c, if *any { Val::Num(Fixed::unknown()) } else { vals[*n as usize] }));
                    next.push(seen(*to, n.step + 1, fields.chain(unknown.iter().map(|c| (*c, Val::Bool(None)))).collect()));
                };
                split(&f.cone.graph, r[0], &members, &vals, &mut Vec::new(), &|forced| eval_forcing(&f.cone.graph, held, forced, Lanes::Over, Some(room)), &mut take);
            }
            next.into_iter().collect::<Result<Vec<_>>>()
        })?;
        found = next.into_iter().flatten().collect();
    }
    Err(anyhow!("level -1: the fixpoint did not settle"))
}

/// Where an outcome is live (its root `live` in `vals`), `take` its values:
/// as they are where its clock's `members` are numbers, else (a select the
/// ranges leave open joins a frame's paths: a dash that starts this frame
/// freezes the clock, one that does not leaves it running) in each case of
/// such a select's condition (`undecided`), each way, and on, at most 8 deep
/// (`forced`: the case so far; `at`: the values in one).
fn split(g: &Graph, live: NodeId, members: &[NodeId], vals: &[Val], forced: &mut Vec<(NodeId, Val)>, at: &dyn Fn(&[(NodeId, Val)]) -> Vec<Val>, take: &mut dyn FnMut(&[Val])) {
    if vals[live as usize] == Val::Bool(Some(false)) {
        return;
    }
    match members.iter().find_map(|m| undecided(g, vals, *m)).filter(|_| forced.len() < 8) {
        None => take(vals),
        Some(c) => {
            for b in [false, true] {
                forced.push((c, Val::Bool(Some(b))));
                split(g, live, members, &at(forced), forced, at, take);
                forced.pop();
            }
        }
    }
}

/// The condition of the first select on `n`'s way down that the values leave
/// open, where `n` is no number.
fn undecided(g: &Graph, vals: &[Val], n: NodeId) -> Option<NodeId> {
    let node = g.get(n);
    match (point(vals[n as usize]), &node.op) {
        (Some(_), _) => None,
        (None, Op::Sel) => match vals[node.args[0] as usize] {
            Val::Bool(Some(true)) => undecided(g, vals, node.args[1]),
            Val::Bool(Some(false)) => undecided(g, vals, node.args[2]),
            _ => Some(node.args[0]),
        },
        (None, _) => node.args.iter().find_map(|a| undecided(g, vals, *a)),
    }
}

/// WHAT THE STATES CAN HOLD, settled: per shape each input's range; per shape
/// with a player its tuples (one of no members without a clock), each with
/// where its states' player can be.
struct Held {
    ranges: Ranges,
    tuples: BTreeMap<ShapeKey, Vec<(Tuple, [(i64, i64); 2])>>,
    /// The step the tuples are enumerated to (`CostToGo::bound`).
    bound: Option<u32>,
}

/// `depth`: the filter's horizon in steps, which a room with a clock needs.
fn states(w: &Walked, clocks: &Clocks, px: i64, depth: Option<u32>, pool: &Pool) -> Result<Held> {
    let nodes = settle(w, &flows(w, pool, |_, _| true)?, None, pool)?;
    let ranges: Ranges = nodes.iter().map(|n| (n.shape, n.holds.clone())).collect();
    // Without a clock the ranges' nodes are the tuples', for every horizon.
    let (nodes, bound) = if clocks.values().all(Vec::is_empty) {
        (nodes, None)
    } else {
        let step = depth.ok_or_else(|| anyhow!("level -1: the room's moving platforms' tuples are enumerated up to the filter's horizon, and none is given (--level-minus-one H)"))?;
        let over = Over { ranges: &ranges, clocks, step, px };
        (settle(w, &flows(w, pool, |k, c| of_tuples(w, clocks, k, c))?, Some(over), pool)?, Some(step))
    };
    let mut tuples: BTreeMap<ShapeKey, Vec<(Tuple, [(i64, i64); 2])>> = BTreeMap::new();
    for n in &nodes {
        if let Some(xy) = w.shapes[&n.shape].player {
            let t = clocks[&n.shape].iter().map(|c| point(n.holds[c]).expect("a clock's number")).collect();
            tuples.entry(n.shape).or_default().push((t, n.floors(&xy, &ranges)));
        }
    }
    Ok(Held { ranges, tuples, bound })
}

/// 100%: is the room's berry among those taken (`berries`)? Every other
/// category: no matter, 1.
fn class_of(berries: &[usize], s: &Settings) -> usize {
    let i = crate::game_runner::level_index(s.room.0, s.room.1) as usize;
    (!s.category.hundred() || berries.contains(&i)) as usize
}

/// What one frame can do from a cell: win, die (per class, `class_of`), and
/// per shape the hull of the cells it can put the player in.
#[derive(Default, Clone, Debug)]
struct Move {
    exit: bool,
    dead: [bool; 2],
    to: BTreeMap<ShapeKey, [i64; 4]>,
}

/// THE REACH (the module doc): per (shape, region) with a player, per cell.
type Reach = Vec<((ShapeKey, Region), Vec<((i32, i32), Move)>)>;

/// The outcomes' errors on concrete lanes that the ranges do not rule out (the
/// model ends: a loop past its unrolling, a raise), counted, and an example.
type Ends = (u64, Option<String>);

/// A frame with a player: its x and y input cells; per outcome its class, its
/// shape and its roots (live, error, room x, room y, the player's x, y if
/// there is one).
struct Frame<'a> {
    node: (ShapeKey, Region),
    graph: &'a Graph,
    xy: [u32; 2],
    outs: Vec<(usize, ShapeKey)>,
    roots: Vec<Vec<NodeId>>,
}

fn frames<'a>(w: &'a Walked, s: &Settings) -> Result<Vec<Frame<'a>>> {
    let mut frames: Vec<Frame> = Vec::new();
    for ((shape, region), b) in &w.frames {
        let (Some(region), Some(xy)) = (region, w.shapes[shape].player) else { continue };
        let mut f = Frame { node: (*shape, *region), graph: &b.graph, xy, outs: Vec::new(), roots: Vec::new() };
        for o in &b.outcomes {
            let room = o.room.ok_or_else(|| anyhow!("an outcome has no room"))?;
            let at = room.into_iter().chain(o.player.into_iter().flatten()).map(|i| o.roots.fields[i]);
            f.roots.push([o.roots.live, o.roots.error].into_iter().chain(at).collect());
            f.outs.push((class_of(&o.berries, s), o.shape));
        }
        frames.push(f);
    }
    Ok(frames)
}

/// A cell's tuples in parts (`Frame::moves`): by the gate's value, a clock's
/// last member, or where they share it each alone.
fn parts(ts: Vec<&Tuple>) -> Vec<Vec<&Tuple>> {
    let mut parts: Vec<Vec<&Tuple>> = Vec::new();
    for t in &ts {
        match parts.iter_mut().find(|p| p[0].last() == t.last()) {
            Some(p) => p.push(t),
            None => parts.push(vec![t]),
        }
    }
    if parts.len() > 1 { parts } else { ts.into_iter().map(|t| vec![t]).collect() }
}

impl Frame<'_> {
    /// Its move from each cell of its region (`px` wide) that a state's
    /// player can be in, and where its model may end.
    fn moves(&self, held: &Held, clock: &[u32], px: i32, room: &Room, s: &Settings) -> Result<(Vec<((i32, i32), Move)>, Ends)> {
        let (mut out, mut ends) = (Vec::new(), Ends::default());
        let (shape, region) = self.node;
        // (None: a shape no state reaches, by the tuples' step.)
        let (Some(tuples), Some(mut cells)) = (held.tuples.get(&shape), held.ranges.get(&shape).cloned()) else { return Ok((out, ends)) };
        let (cone, win) = (cone(self.graph, &self.roots, room), crate::frame::win_rect(s));
        for (y, x) in (0..px * px).map(|k| (region.iy as i32 * px + k / px, region.ix as i32 * px + k % px)) {
            let here: Vec<&Tuple> = tuples.iter().filter(|(_, h)| [x, y].iter().zip(h).all(|(v, (lo, hi))| (*lo..=*hi).contains(&(*v as i64)))).map(|(t, _)| t).collect();
            if here.is_empty() {
                continue;
            }
            for (c, v) in self.xy.iter().zip([x, y]) {
                cells.insert(*c, Val::exact_num(Fixed::from_i16(v as i16)));
            }
            let mut m = Move::default();
            // The tuples here at their hull, which each one's move is in;
            // where an outcome's model may end there (a short look at its
            // cases), their parts instead.
            let mut todo = vec![here];
            while let Some(ts) = todo.pop() {
                for (i, c) in clock.iter().enumerate() {
                    cells.insert(*c, ts.iter().map(|t| exact(t[i])).reduce(join).expect("a tuple"));
                }
                let vals = eval(&cone.graph, &cells, Lanes::Over, Some(room));
                let may = |n: NodeId| vals[n as usize] != Val::Bool(Some(false));
                let int = |n: NodeId| match vals[n as usize] {
                    Val::Num(i) => Fixed::floor_hull(i),
                    _ => (i64::MIN, i64::MAX),
                };
                let live = || cone.outs.iter().zip(&self.outs).filter(|(r, _)| may(r[0]));
                let explain = crate::transpile::why::Explain { g: &cone.graph, vals: Some(&vals) };
                let budget = if ts.len() > 1 { CASES / 64 } else { CASES };
                let mut ended = live().filter(|(r, _)| may(r[1])).filter_map(|(r, _)| explain.disjuncts(r[1]).into_iter().find(|d| !never(&cone.graph, &vals, *d, budget)));
                if ts.len() > 1 && ended.next().is_some() {
                    todo.extend(parts(ts));
                    continue;
                }
                for d in ended {
                    ends.0 += 1;
                    ends.1.get_or_insert_with(|| format!("({x}, {y}), the clock at {:?}: {}", ts[0], explain.tree(d, 8)));
                }
                for (r, &(class, to)) in live() {
                    let (rx, ry) = (int(r[2]), int(r[3]));
                    ensure!(rx.0 == rx.1 && ry.0 == ry.1, "an outcome's room is no constant");
                    if (rx.0, ry.0) != (s.room.0 as i64, s.room.1 as i64) {
                        m.exit |= win.is_none() && class == 1;
                    } else if r.len() == 4 {
                        m.dead[class] = true;
                    } else {
                        let ((x0, x1), (y0, y1)) = (int(r[4]), int(r[5]));
                        m.exit |= win.is_some_and(|(xl, xh, yl, yh)| x0 <= xh as i64 && xl as i64 <= x1 && y0 <= yh as i64 && yl as i64 <= y1);
                        let b = m.to.entry(to).or_insert([x0, x1, y0, y1]);
                        *b = [b[0].min(x0), b[1].max(x1), b[2].min(y0), b[3].max(y1)];
                    }
                }
            }
            out.push(((x, y), m));
        }
        Ok((out, ends))
    }
}

/// THE REACH; an error where a frame's model may end (`Ends`).
fn reach(w: &Walked, held: &Held, clocks: &Clocks, px: i32, s: &Settings, pool: &Pool) -> Result<Reach> {
    let frames = frames(w, s)?;
    let moves = pool.map(frames.len(), |i| frames[i].moves(held, &clocks[&frames[i].node.0], px, w.room(), s))?;
    let (mut reach, mut ends) = (Reach::new(), Ends::default());
    for (f, (cells, (n, why))) in frames.iter().zip(moves) {
        ends = (ends.0 + n, ends.1.or(why));
        reach.push((f.node, cells));
    }
    ensure!(ends.0 == 0, "level -1: a traced frame's model may end on {} outcomes the table cannot rule out, e.g. {}", ends.0, ends.1.unwrap_or_default());
    Ok(reach)
}

/// The grid of the distances: the screen and a margin.
const LO: i64 = -16;
const SIDE: i64 = 160;

/// The window a real player stays in at a frame's end (x in [-1, 121], y in
/// [-4, 128], and a margin): `CostToGo::too_late` panics on an in-room row
/// outside it.
pub(super) const WINDOW: (i64, i64) = (LO, LO + SIDE - 1);

fn at(x: i64, y: i64) -> usize {
    ((y - LO) * SIDE + x - LO) as usize
}

/// THE RESPAWN: the frames from the room's start until the player exists, and
/// its cell then (the reference engine, no button held): what a death costs.
fn respawn(s: &Settings) -> Result<(u32, (i32, i32))> {
    let run = crate::search::replay::Replay::<Fixed>::of(&[0; 120], None, s)?;
    let first = |l: &Vec<(u32, Rt2<Fixed>)>| l.first().filter(|(_, b)| !b.player_objects().is_empty()).map(|(_, b)| crate::storage::cells::block_cells(b));
    let (t, cells) = run.layers.iter().enumerate().find_map(|(t, l)| first(l).map(|c| (t, c))).ok_or_else(|| anyhow!("no player within 120 frames"))?;
    Ok((t as u32, crate::storage::cells::cell_xy(cells?[0]).ok_or_else(|| anyhow!("the player has no cell"))?))
}

/// THE DISTANCE (the module doc), per shape (of class `class`) and cell; a
/// death costs the respawn (`spawn` frames, then `home`'s in a shape of its
/// class).
fn distances(reach: &Reach, class: &BTreeMap<ShapeKey, usize>, (spawn, home): (u32, (i32, i32))) -> BTreeMap<ShapeKey, Vec<u32>> {
    let (n, side, w) = ((SIDE * SIDE) as usize, SIDE as usize, SIDE as usize + 1);
    let home = at(home.0 as i64, home.1 as i64);
    let mut d: BTreeMap<ShapeKey, Vec<u32>> = reach.iter().map(|((k, _), _)| (*k, vec![u32::MAX; n])).collect();
    let (mut step, mut last) = (1, 0);
    while step <= last + spawn + 2 {
        // Per shape the cells within `step - 1` frames, as 2-D prefix sums.
        let sums: BTreeMap<ShapeKey, Vec<u32>> = d
            .iter()
            .map(|(k, d)| {
                let mut s = vec![0u32; w * w];
                for (i, d) in d.iter().enumerate() {
                    let (x, y) = (i % side, i / side);
                    s[(y + 1) * w + x + 1] = (*d != u32::MAX) as u32 + s[y * w + x + 1] + s[(y + 1) * w + x] - s[y * w + x];
                }
                (*k, s)
            })
            .collect();
        let meets = |k: &ShapeKey, b: &[i64; 4]| {
            let c = |v: i64| (v.clamp(LO, LO + SIDE) - LO) as usize;
            let (x0, x1, y0, y1) = (c(b[0]), c(b[1] + 1), c(b[2]), c(b[3] + 1));
            sums.get(k).is_some_and(|s| s[y1 * w + x1] + s[y0 * w + x0] > s[y0 * w + x1] + s[y1 * w + x0])
        };
        let back = [0, 1].map(|c| d.iter().any(|(k, d)| class[k] == c && d[home] != u32::MAX && step > d[home] + spawn));
        for ((shape, _), cells) in reach {
            let d = d.get_mut(shape).expect("a reached shape");
            for ((x, y), v) in cells {
                let d = &mut d[at(*x as i64, *y as i64)];
                if *d == u32::MAX && (v.exit || (0..2).any(|k| v.dead[k] && back[k]) || v.to.iter().any(|(k, b)| meets(k, b))) {
                    *d = step;
                    last = step;
                }
            }
        }
        step += 1;
    }
    d
}

/// THE TABLE of the start room under `s`: every traced (shape with a player,
/// cell) and its distance. An error where it is unproven. A room with moving
/// platforms has its table for its filter's horizon (`depth`, its step: its
/// tuples by then), every other one a table for every horizon.
pub(super) fn build(s: &Settings, depth: Option<u32>) -> Result<CostToGo> {
    let run = crate::settings::Run::new(s, crate::abstraction::Level::EXACT);
    let px = s.region_grid().ok_or_else(|| anyhow!("level -1 reads the regions' frames: not under --region off"))?.px;
    let pool = Pool::new(s.threads());
    let t = std::time::Instant::now();
    let w = crate::compiled::cache::walk::<Fixed>(&Fixed::start(&run)?, s.threads(), &Default::default())?;
    let t_walk = t.elapsed().as_secs_f64();
    let clocks = clocks(&w)?;
    let held = states(&w, &clocks, px as i64, depth, &pool)?;
    let t_states = t.elapsed().as_secs_f64() - t_walk;
    let reach = reach(&w, &held, &clocks, px, s, &pool)?;
    let t_reach = t.elapsed().as_secs_f64() - t_walk - t_states;
    let class: BTreeMap<ShapeKey, usize> = w.shapes.iter().map(|(k, i)| (*k, class_of(&i.berries, s))).collect();
    let (spawn, home) = respawn(s)?;
    let ds = distances(&reach, &class, (spawn, home));
    let win = crate::frame::win_rect(s);
    let mut d = rustc_hash::FxHashMap::default();
    for ((shape, _), cells) in &reach {
        for ((x, y), _) in cells {
            // A cell that wins is never too late (a row may be judged before its win is seen).
            let wins = win.is_some_and(|(xl, xh, yl, yh)| (xl..=xh).contains(&(*x as i16)) && (yl..=yh).contains(&(*y as i16)));
            d.insert((*shape, *x as i16, *y as i16), if wins { 0 } else { ds[shape][at(*x as i64, *y as i64)] });
        }
    }
    let start_d = ds.iter().filter(|(k, _)| !s.category.hundred() || class[k] == 0).map(|(_, d)| d[at(home.0 as i64, home.1 as i64)]).min().unwrap_or(u32::MAX).saturating_add(spawn);
    eprintln!("[level -1] walk {t_walk:.1} s, ranges and tuples {t_states:.2} s, reach {t_reach:.2} s ({} frames, {} workers); the player after {spawn} frames at {home:?}; {} entries", reach.len(), s.threads(), d.len());
    Ok(CostToGo { d, start_d, bound: held.bound })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A graph's root as `cone` reads it, the cells `0..` in `hulls` (raw).
    fn read(hulls: &[(i32, i32)], root: impl Fn(&mut Graph, &[NodeId]) -> NodeId) -> Val {
        let mut g = Graph::default();
        let cells: Vec<NodeId> = (0..hulls.len() as u32).map(|c| g.leaf(Op::Cell(c))).collect();
        let root = root(&mut g, &cells);
        let c = cone(&g, &[vec![root]], Room::of((1, 0)));
        let held = hulls.iter().enumerate().map(|(c, (lo, hi))| (c as u32, Val::Num(Interval::new(Fixed::from_raw(*lo), Fixed::from_raw(*hi))))).collect();
        eval(&c.graph, &held, Lanes::Over, None)[c.outs[0][0] as usize]
    }

    fn hull(v: Val) -> (i32, i32) {
        let Val::Num(i) = v else { panic!("a number") };
        (Fixed::lit(i.lo), Fixed::lit(i.hi))
    }

    fn lit(g: &mut Graph, raw: i32) -> NodeId {
        g.leaf(Op::Const(raw, raw))
    }

    /// THE REMAINDER RULE (`cone`, `remainder`): the identity holds for every
    /// number it is applied to (every raw value of 16.16 but the half step
    /// that wraps), and the rule applies to it alone - not to another
    /// constant, not to another operand's floor, not where `x - 1/2` may wrap.
    #[test]
    fn the_remainder_rule_holds_and_applies_to_the_remainder_alone() {
        let mut raw = i32::MIN as i64 + 0x8000;
        while raw <= i32::MAX as i64 {
            // 16.16 is a raw integer: `flr` clears the fraction (two's complement).
            let r = (raw - 0x8000) - (raw & !0xffff);
            assert!((-0x8000..=0x7fff).contains(&r), "x {raw:#x}: (x - 1/2) - flr(x) = {r:#x}");
            raw += if (-(20i64 << 16)..20 << 16).contains(&raw) { 1 } else { 0x1235 };
        }
        let rem = |half: i32, floored: usize, from: i32| {
            hull(read(&[(from, 11 << 16), (-1 << 16, 1 << 16)], |g, c| {
                let k = lit(g, half);
                let (a, f) = (g.fold(Op::Sub, vec![c[0], k]), g.fold(Op::Flr, vec![c[floored]]));
                g.fold(Op::Sub, vec![a, f])
            }))
        };
        assert_eq!(rem(0x8000, 0, -11 << 16), (-0x8000, 0x7fff), "the remainder is in [-1/2, 1/2)");
        assert!(rem(0x4000, 0, -11 << 16).1 > 0x7fff, "x - 1/4 is no remainder");
        assert!(rem(0x8000, 1, -11 << 16).1 > 0x7fff, "another value's floor is no remainder");
        assert!(rem(0x8000, 0, i32::MIN).1 > 0x7fff, "x - 1/2 may wrap");
    }

    /// A SELECT'S ARM (`cone`, `select`) compared with constants in the
    /// select's own condition is held to what the condition leaves it on
    /// the lanes that take it: the draw's clamp keeps `x` in [-1, 121]
    /// whatever hull it came in with. An arm the condition does not compare
    /// is joined as it is.
    #[test]
    fn a_selects_arm_is_held_by_its_own_condition() {
        let clamped = |arm: usize| {
            hull(read(&[(-16 << 16, 143 << 16); 2], |g, c| {
                let (lo, hi) = (lit(g, -1 << 16), lit(g, 121 << 16));
                let (below, above) = (g.fold(Op::Lt, vec![c[0], lo]), g.fold(Op::Gt, vec![c[0], hi]));
                let (out, m) = (g.fold(Op::Or, vec![below, above]), g.fold(Op::Min, vec![hi, c[0]]));
                let clamp = g.fold(Op::Max, vec![lo, m]);
                g.fold(Op::Sel, vec![out, clamp, c[arm]])
            }))
        };
        assert_eq!(clamped(0), (-1 << 16, 121 << 16), "the clamp's other arm is x where -1 <= x <= 121");
        assert_eq!(clamped(1), (-16 << 16, 143 << 16), "another value's arm is joined as it is");
    }

    /// THE PHASE'S WIDTH (`cone`): the width a full-period phase owes
    /// (`Stored::FullPeriod`: its error is the width BELOW the period) is no
    /// error on a lane, whatever its phase - and only a value's own width
    /// reads as the period: the distance between two values' ends is
    /// evaluated as it is (0 here: both are one point).
    #[test]
    fn the_phase_width_is_owed_by_rows_not_lanes() {
        let short = |of: usize| {
            read(&[(0x1234, 0x1234); 2], |g, c| {
                let (hi, lo) = (g.fold(Op::Hi, vec![c[0]]), g.fold(Op::Lo, vec![c[of]]));
                let (width, k) = (g.fold(Op::Sub, vec![hi, lo]), lit(g, widening::BALLOON_PERIOD_RAW));
                g.fold(Op::Lt, vec![width, k])
            })
        };
        assert_eq!(short(0), Val::Bool(Some(false)), "a phase owes no width on a lane");
        assert_eq!(short(1), Val::Bool(Some(true)), "two values' ends are no width");
    }

    /// A CLOCK'S CASES (`split`): a select the ranges leave open that moves
    /// every member at once (here a freeze, or none) gives whole tuples, each
    /// way, and no mix of the two; one the values decide gives one.
    #[test]
    fn a_clocks_cases_are_whole_tuples() {
        let mut g = Graph::default();
        let (x, rem, freeze) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)), g.leaf(Op::Cell(2)));
        let (zero, one) = (lit(&mut g, 0), lit(&mut g, 1 << 16));
        let frozen = g.fold(Op::Gt, vec![freeze, zero]);
        let (x1, rem1) = (g.fold(Op::Add, vec![x, one]), g.fold(Op::Sub, vec![rem, one]));
        let members = [g.fold(Op::Sel, vec![frozen, x, x1]), g.fold(Op::Sel, vec![frozen, rem, rem1])];
        let live = g.leaf(Op::ConstBool(true));
        let split_at = |lo: i32, hi: i32| {
            let cells: HashMap<u32, Val> = [(0, exact(5 << 16)), (1, exact(0xa666)), (2, Val::Num(Interval::new(Fixed::from_raw(lo << 16), Fixed::from_raw(hi << 16))))].into_iter().collect();
            let at = |forced: &[(NodeId, Val)]| eval_forcing(&g, &cells, forced, Lanes::Over, None);
            let mut ts: Vec<Tuple> = Vec::new();
            split(&g, live, &members, &at(&[]), &mut Vec::new(), &at, &mut |vals| ts.push(members.iter().map(|n| point(vals[*n as usize]).expect("a number")).collect()));
            ts.sort();
            ts
        };
        let (moved, stayed) = (vec![6 << 16, 0xa666 - 0x10000], vec![5 << 16, 0xa666]);
        assert_eq!(split_at(0, 2), vec![stayed.clone(), moved.clone()], "each way, whole");
        assert_eq!(split_at(1, 2), vec![stayed], "frozen");
        assert_eq!(split_at(0, 0), vec![moved], "running");
    }
}
