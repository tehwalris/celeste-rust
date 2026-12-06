//! LEVEL -1 (plans/level-minus-one.md): a lower bound on the frames to a win
//! from each (heap shape, player cell) of the start room, the search's
//! filter (`--level-minus-one H`: a row at step t is dropped where t + d >
//! H), built from the traced frames AS THEY ARE. The walk traces every
//! (shape, region) frame the kernels are built from (`LatticeWalk::frames`);
//! its graph, before the lowering duplicates it, is evaluated once per
//! question (`transpile::eval`, nothing forked) over every state at once:
//!
//! - THE RANGES: per shape, the hull of what each input can hold, from the
//!   start state up through every frame to a fixpoint (`ranges`);
//! - THE TUPLES, where the room has moving platforms: per shape, the values
//!   its CLOCK - the platforms' JOINT cells (`shape::JOINT`: `x`, `last`,
//!   `spd.x`, `rem.x`) and `freeze`, which stops them - can hold by the
//!   filter's horizon, as whole tuples, each with where its states' player
//!   can be: from the start's, each tuple exact through every frame and every
//!   other input at its range, to a fixpoint (`tuples`). A carry's `x - last`
//!   is a number at a tuple, and a player past the screen's edge is a frozen
//!   frame's, which moves no platform;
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
use std::path::{Path as FsPath, PathBuf};

use anyhow::{anyhow, ensure, Result};

use crate::settings::Settings;
use crate::trace::heap::Value;
use crate::trace::iface::{self, Conc};
use crate::trace::walk::{room_constant_lattice, LatticeWalk, Region, ShapeKey, Walk, WalkFrame};
use crate::trace::widen::field;
use celeste_engine::shape::JOINT;
use crate::transpile::eval::{eval, eval_forcing, fold, Lanes, Val};
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{Graph, NodeId, Op};

/// Times a range may grow before it is any value.
const GROWTHS: u32 = 64;

/// A frame's outcomes as roots of one folded graph.
struct Cone<A: GraphArith> {
    graph: Graph<A>,
    outs: Vec<Vec<NodeId>>,
}

/// `roots` per outcome, read on CONCRETE lanes: a lane holds a number, not
/// a set, so every fork covers it and every condition is known; an overflow
/// is the console's, which the evaluation covers (and an interval's ends,
/// `Lo`/`Hi`, are anywhere in its hull, as `eval` reads them over the
/// lanes). Two facts the evaluation cannot see:
///
/// - THE REMAINDER: `(x - 1/2) - flr(x)` lies in `move`'s `[-1/2, 1/2)`
///   (16.16, exactly, where `x - 1/2` cannot wrap);
/// - THE PHASE'S WIDTH: a full-period phase owes its width
///   (`Stored::FullPeriod`: `Hi(v) - Lo(v)` against the period, the only
///   width the frame takes): a fact of the forward's rows, which hold it as
///   a set; a lane's phase is a number the canonical period covers (`sin`
///   is periodic in it), so its width reads as the period.
fn cone<A: GraphArith>(g: &Graph<A>, roots: &[Vec<NodeId>], room: &celeste_core::room::Room) -> Cone<A> {
    let need = g.reachable(&roots.concat());
    let mut lanes = g.like();
    let period = A::from_fixed_raw(celeste_engine::widening::BALLOON_PERIOD_RAW);
    let first = g.rebuild_into(Some(&need), &mut lanes, |i, n, args, out| match n.op {
        Op::Known | Op::ForkOk(..) | Op::NoWrap => Some(out.leaf(Op::ConstBool(true))),
        // A full-period phase's width is the period, as the row holds it.
        Op::Sub if full_width(g, i) => Some(out.leaf(Op::Const(A::lit(period), A::lit(period)))),
        Op::Sub if A::EXACT_ADDITION => remainder(out, args),
        Op::Sel => select(out, args),
        _ => None,
    });
    let map = |outs: &[Vec<NodeId>], m: &[NodeId]| -> Vec<Vec<NodeId>> { outs.iter().map(|r| r.iter().map(|n| m[*n as usize]).collect()).collect() };
    let mid = map(roots, &first);
    let (graph, second) = fold(&lanes, &mid.concat(), Some(room));
    Cone { outs: map(&mid, &second), graph }
}

/// `Sel(c, a, b)` (operands of `out`) with each arm held to what it is on
/// the lanes that take it, where `c` compares that arm itself with
/// constants (`held`): `a` where `c` is true, `b` where it is false. The
/// evaluation joins a select's arms each over its whole hull; on a lane
/// the arm taken is the condition's: the draw's `if this.x<-1 or this.x>121
/// then this.x=clamp(this.x,-1,121) end` leaves `x` in [-1, 121], where
/// the join leaves it the hull it came in with. `None`: neither arm is
/// compared.
fn select<A: GraphArith>(out: &mut Graph<A>, args: &[NodeId]) -> Option<NodeId> {
    let (c, a, b) = (args[0], args[1], args[2]);
    if out.ty(a).is_bool() {
        return None;
    }
    // The arm's bound where it is narrower than every number (none where
    // no lane takes the arm: it stays as it is).
    let any = A::bounds(A::unknown());
    let bound = |v: NodeId, truth: bool| held(out, c, v, truth, 8).filter(|r| *r != any);
    let (ra, rb) = (bound(a, true), bound(b, false));
    if ra.is_none() && rb.is_none() {
        return None;
    }
    let mut to = |v: NodeId, r: Option<(A, A)>| r.map_or(v, |(lo, hi)| out.fold(Op::Restrict(A::lit(lo), A::lit(hi)), vec![v]));
    let (a, b) = (to(a, ra), to(b, rb));
    Some(out.fold(Op::Sel, vec![c, a, b]))
}

/// The interval `v` lies in on the lanes where condition `c` is `truth`, by
/// `c`'s comparisons of `v` itself with constants, through `Not`, `And`,
/// `Or`, selects of conditions (Lua's `a or b` is one) and constant
/// conditions, `depth` deep: every number where nothing bounds it, `None`
/// where no lane makes `c` `truth`. `v > k` is held to `v >= k`: one step
/// looser, as sound.
fn held<A: GraphArith>(g: &Graph<A>, c: NodeId, v: NodeId, truth: bool, depth: u32) -> Option<(A, A)> {
    let n = g.get(c);
    let any = A::bounds(A::unknown());
    let meet = |x: Option<(A, A)>, y: Option<(A, A)>| {
        let ((xl, xh), (yl, yh)) = (x?, y?);
        Some((A::max(xl, yl), A::min(xh, yh))).filter(|(l, h)| A::le(*l, *h))
    };
    let hull = |x: Option<(A, A)>, y: Option<(A, A)>| match (x, y) {
        (Some((xl, xh)), Some((yl, yh))) => Some((A::min(xl, yl), A::max(xh, yh))),
        (x, y) => x.or(y),
    };
    let on = |c: NodeId, truth: bool| if depth == 0 { Some(any) } else { held(g, c, v, truth, depth - 1) };
    match n.op {
        Op::ConstBool(b) => (b == truth).then_some(any),
        Op::Not => on(n.args[0], !truth),
        // Both sides (an And that is true, an Or that is false), or either.
        Op::And | Op::Or if (n.op == Op::And) == truth => meet(on(n.args[0], truth), on(n.args[1], truth)),
        Op::And | Op::Or => hull(on(n.args[0], truth), on(n.args[1], truth)),
        // A select of conditions: its condition and the arm it takes.
        Op::Sel => hull(meet(on(n.args[0], true), on(n.args[1], truth)), meet(on(n.args[0], false), on(n.args[2], truth))),
        Op::Lt | Op::Le | Op::Gt | Op::Ge => {
            // As `v OP k`: mirrored where `v` is the right operand, negated
            // where the comparison is false.
            let mirror = |op: &Op<A>| match op {
                Op::Lt => Op::Gt,
                Op::Le => Op::Ge,
                Op::Gt => Op::Lt,
                _ => Op::Le,
            };
            let negate = |op: &Op<A>| match op {
                Op::Lt => Op::Ge,
                Op::Le => Op::Gt,
                Op::Gt => Op::Le,
                _ => Op::Lt,
            };
            let (k, op) = match (n.args[0] == v, n.args[1] == v, g.point(n.args[0]), g.point(n.args[1])) {
                (true, false, _, Some(k)) => (k, n.op.clone()),
                (false, true, Some(k), _) => (k, mirror(&n.op)),
                _ => return Some(any),
            };
            match if truth { op } else { negate(&op) } {
                Op::Lt => A::below(k).map(|b| (any.0, b)).filter(|(l, h)| A::le(*l, *h)),
                Op::Le => Some((any.0, k)),
                _ => Some((k, any.1)),
            }
        }
        _ => Some(any),
    }
}


/// Is `n` `Hi(v) - Lo(v)`, a value's width?
fn full_width<A: GraphArith>(g: &Graph<A>, n: NodeId) -> bool {
    let node = g.get(n);
    node.op == Op::Sub && g.get(node.args[0]).op == Op::Hi && g.get(node.args[1]).op == Op::Lo && g.get(node.args[0]).args == g.get(node.args[1]).args
}

/// `a - b` (operands of `out`) as THE REMAINDER where it is one (`cone`):
/// `a = x - 1/2`, `b = flr(x)`, restricted to `[-1/2, 1/2)` where `x >=
/// -32767.5` (`x - 1/2` does not wrap).
fn remainder<A: GraphArith>(out: &mut Graph<A>, args: &[NodeId]) -> Option<NodeId> {
    let (a, b) = (out.get(args[0]).clone(), out.get(args[1]).clone());
    let half = A::from_fixed_raw(0x8000);
    if !(a.op == Op::Sub && b.op == Op::Flr && a.args[0] == b.args[0] && out.point(a.args[1]) == Some(half)) {
        return None;
    }
    let (lo, hi) = celeste_engine::widening::range::<A>(celeste_engine::widening::REM.0, celeste_engine::widening::REM.1);
    let r = out.fold(Op::Sub, args.to_vec());
    let held = out.fold(Op::Restrict(A::lit(lo), A::lit(hi)), vec![r]);
    let least = A::lit(A::from_fixed_raw(i32::MIN + 0x8000));
    let least = out.leaf(Op::Const(least, least));
    let no_wrap = out.fold(Op::Ge, vec![a.args[0], least]);
    Some(out.fold(Op::Sel, vec![no_wrap, held, r]))
}

/// Evaluations a case split may take (`never`).
const CASES: usize = 4000;

/// Is condition `n`, undecided over the lanes, false on each? By cases on
/// the values it reads (a tile loop's `flr(x/8) + 3 <= (x+5)/8` on the moved `x`):
/// false on every unit interval of each one's hull (`budget`: evaluations
/// left).
fn never<A: GraphArith>(g: &Graph<A>, vals: &[Val<A>], n: NodeId, mut budget: usize) -> bool {
    if vals[n as usize] == Val::Bool(Some(false)) {
        return true;
    }
    // `n` down to the values it is made of, each a cell (a select of
    // numbers one: a moved position).
    fn cut<A: GraphArith>(g: &Graph<A>, n: NodeId, out: &mut Graph<A>, made: &mut HashMap<NodeId, NodeId>) -> NodeId {
        if let Some(&m) = made.get(&n) {
            return m;
        }
        let (op, bool) = (&g.get(n).op, g.ty(n).is_bool());
        let arith = matches!(op, Op::Const(..) | Op::ConstBool(_) | Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Neg | Op::Abs | Op::Flr | Op::Min | Op::Max);
        let m = if arith || matches!(op, Op::And | Op::Or | Op::Not | Op::Lt | Op::Le | Op::Gt | Op::Ge) || (bool && *op == Op::Sel) {
            let args = g.get(n).args.iter().map(|a| cut(g, *a, out, made)).collect();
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
    let held: BTreeMap<u32, Val<A>> = out.cone(&[root]).iter().filter_map(|m| if let Op::Cell(c) = out.get(*m).op { Some((c, vals[c as usize])) } else { None }).collect();
    cases(&out, root, &mut held.into_iter().collect(), 2, &mut budget)
}

/// Is `root` false by cases on at most `depth` of its numbers `held`
/// (`budget`: evaluations left)?
fn cases<A: GraphArith>(g: &Graph<A>, root: NodeId, held: &mut HashMap<u32, Val<A>>, depth: usize, budget: &mut usize) -> bool {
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
    let mut on: Vec<(i64, i64, u32, Val<A>)> = held.iter().filter_map(|(c, v)| if let Val::Num(iv) = v { Some((A::floor_hull(*iv), *c, *v)) } else { None }).map(|((lo, hi), c, v)| (lo, hi, c, v)).filter(|(lo, hi, ..)| (1..64).contains(&(hi - lo))).collect();
    on.sort_by_key(|o| (o.1 - o.0, o.2));
    on.into_iter().any(|(lo, hi, c, was)| {
        let all = (lo..=hi).all(|v| {
            held.insert(c, Val::Num(A::ival(A::from_i16(v as i16), A::below(A::from_i16(v as i16 + 1)).expect("a number below"))));
            cases(g, root, held, depth - 1, budget)
        });
        held.insert(c, was);
        all
    })
}

/// What each input cell of a shape can hold.
type Ranges<A> = BTreeMap<ShapeKey, HashMap<u32, Val<A>>>;

fn join<A: GraphArith>(a: Val<A>, b: Val<A>) -> Val<A> {
    match (a, b) {
        (Val::Num(x), Val::Num(y)) => {
            let ((xl, xh), (yl, yh)) = (A::bounds(x), A::bounds(y));
            Val::Num(A::ival(A::min(xl, yl), A::max(xh, yh)))
        }
        (Val::Bool(x), Val::Bool(y)) if x == y => Val::Bool(x),
        _ => Val::Bool(None),
    }
}

fn any<A: GraphArith>(v: Val<A>) -> Val<A> {
    match v {
        Val::Num(_) => Val::Num(A::unknown()),
        Val::Bool(_) => Val::Bool(None),
    }
}

/// A frame's outcomes as the ranges and the tuples read them: one cone of
/// their roots (per outcome its live, then each field) and per outcome where
/// they go (`Out`).
struct Flow<A: GraphArith> {
    shape: ShapeKey,
    region: Option<Region>,
    cone: Cone<A>,
    outs: Vec<Out>,
}

/// An outcome's shape, its fields (cell, widened to any number), its unknown
/// booleans, and among its fields its CLOCK's members (`Tuples`) in order
/// (`None` where one is no field of its own or is widened) and its player's
/// x and y (`None`: no player).
struct Out {
    to: ShapeKey,
    fields: Vec<(u32, bool)>,
    unknown: Vec<u32>,
    clock: Option<Vec<usize>>,
    xy: Option<[usize; 2]>,
}

fn flows<A: GraphArith>(lw: &LatticeWalk<A>, pool: &crate::par::Pool) -> Result<Vec<Flow<A>>> {
    let nodes: Vec<((ShapeKey, Option<Region>), &WalkFrame<A>)> = lw.frames.iter().map(|(k, f)| (*k, f)).collect();
    pool.map(nodes.len(), |i| {
        let ((shape, region), f) = nodes[i];
        let b = f.bound.as_ref().map_err(|e| anyhow!("{e}"))?;
        let roots: Vec<Vec<NodeId>> = b.outcomes.iter().map(|o| std::iter::once(o.roots.live).chain(o.roots.fields.iter().copied()).collect()).collect();
        let outs = f
            .frame
            .outs
            .iter()
            .zip(&b.outcomes)
            .map(|(o, b)| {
                let fields: Vec<(u32, bool)> = b.fields.iter().map(|f| (f.cell, f.uniform.is_some())).collect();
                let at = |p: iface::Path| o.fields.iter().position(|(q, _, _)| *q == p).ok_or_else(|| anyhow!("an outcome has no {}", iface::show(&p)));
                let joint = JOINT.cells(&o.rt2);
                let clock = match joint.is_empty() {
                    true => Some(Vec::new()),
                    false => joint.iter().map(|c| fields.iter().position(|f| *f == (*c, false))).chain([Some(at(vec![iface::key(GATE)])?).filter(|g| !fields[*g].1)]).collect(),
                };
                let xy = crate::trace::shapes::player_path(&o.st).map(|p| Ok::<_, anyhow::Error>([at(field(&p, &["x"]))?, at(field(&p, &["y"]))?])).transpose()?;
                Ok(Out { to: o.rt2.shape_hash(), fields, unknown: o.ubool_cells.clone(), clock, xy })
            })
            .collect::<Result<_>>()?;
        Ok(Flow { shape, region, cone: cone(&b.graph, &roots, lw.room), outs })
    })
}

/// The start state's input cells: its constants, its `rnd` draws their
/// literals.
fn start_cells<A: GraphArith>(lw: &LatticeWalk<A>) -> Result<HashMap<u32, Val<A>>> {
    let start = lw.frames.iter().find(|((k, _), _)| *k == lw.start_key).ok_or_else(|| anyhow!("the start's frame is missing"))?.1;
    let mut first: HashMap<u32, Val<A>> = HashMap::new();
    for ((p, c), cell) in start.frame.iface.slots.iter().zip(&start.frame.iface.init).zip(&start.frame.in_cells) {
        let v = match (lw.start_ivals.get(p), c) {
            (Some(Some((lo, hi))), _) => Val::Num(A::ival(A::from_lit(*lo), A::from_lit(*hi))),
            (Some(None), _) => Val::Num(A::unknown()),
            (None, Conc::Num(v)) => Val::exact_num(*v),
            (None, Conc::Bool(b)) => Val::Bool(Some(*b)),
        };
        first.insert(*cell, v);
    }
    Ok(first)
}

/// THE RANGES (the module doc).
fn ranges<A: GraphArith>(lw: &LatticeWalk<A>, flows: &[Flow<A>], pool: &crate::par::Pool) -> Result<Ranges<A>> {
    let mut at: Ranges<A> = BTreeMap::from([(lw.start_key, start_cells(lw)?)]);
    let mut grown: HashMap<(ShapeKey, u32), u32> = HashMap::new();
    for round in 0.. {
        ensure!(round < 1000, "the ranges did not settle");
        let room = lw.room;
        let next = pool.map(flows.len(), |i| {
            let f = &flows[i];
            let Some(cells) = at.get(&f.shape) else { return Ok(Vec::new()) };
            let vals = eval(&f.cone.graph, cells, Lanes::Over, Some(room));
            let live = f.cone.outs.iter().zip(&f.outs).filter(|(r, _)| vals[r[0] as usize] != Val::Bool(Some(false)));
            Ok(live.map(|(r, o)| (o.to, o.fields.iter().zip(&r[1..]).map(|((c, un), n)| (*c, if *un { Val::Num(A::unknown()) } else { vals[*n as usize] })).chain(o.unknown.iter().map(|c| (*c, Val::Bool(None)))).collect::<Vec<_>>())).collect::<Vec<_>>())
        })?;
        let mut grew = false;
        for (to, fields) in next.into_iter().flatten() {
            // Another room's shape is the exit, no input of a frame here.
            if !lw.reps.contains_key(&to) {
                continue;
            }
            let m = at.entry(to).or_default();
            for (c, v) in fields {
                let w = match m.get(&c) {
                    None => v,
                    Some(old) if join(*old, v) == *old => continue,
                    Some(old) => {
                        let n = grown.entry((to, c)).or_insert(0u32);
                        *n += 1;
                        if *n > GROWTHS { any(*old) } else { join(*old, v) }
                    }
                };
                m.insert(c, w);
                grew = true;
            }
        }
        if !grew {
            eprintln!("[level -1] ranges: {} rounds", round + 1);
            return Ok(at);
        }
    }
    unreachable!()
}

/// THE CLOCK's gate: the global that stops the platforms (a frame that
/// starts with `freeze > 0` updates no object). A player past the screen's
/// edge at a frame's start is a frozen frame's (its `_draw` returned before
/// the clamp to x [-1, 121]), so it rides no platform: a relation the ranges
/// cannot hold, whose joins take a freeze's arms to any number.
const GATE: &str = "freeze";

/// A TUPLE of a shape's clock cells (`Tuples::cells`), each a number.
type Tuple<A> = Vec<<A as celeste_core::arith::Arithmetic>::Lit>;

/// Where a player can be: its x and y.
type Hull<A> = [Val<A>; 2];

/// THE TUPLES (the module doc): per shape its CLOCK's cells - where it has
/// moving platforms, their JOINT cells (`shape::JOINT`: every platform's `x`,
/// `last`, `spd.x`, `rem.x`, sorted) and GATE, else none - and the tuples of
/// their values its states can hold by step `depth`, each with the floors of
/// where those states' player can be (no player: the empty hull). Which
/// cells are the clock's is a choice of precision: whatever they do, every
/// tuple a state holds is enumerated. A shape without a clock holds the one
/// empty tuple, its player anywhere in its ranges.
struct Tuples<A: GraphArith> {
    cells: BTreeMap<ShapeKey, Vec<u32>>,
    of: BTreeMap<ShapeKey, Vec<(Tuple<A>, [(i64, i64); 2])>>,
    /// The step they are enumerated to (`None`: no shape has a clock, and
    /// the table serves every horizon).
    depth: Option<u32>,
}

/// A (shape, tuple) reached: its least step, where its states' player can
/// be (`None`: none holds a player), the rounds that grew it and the last.
struct Reached<A: GraphArith> {
    shape: ShapeKey,
    tuple: Tuple<A>,
    step: u32,
    held: Option<Hull<A>>,
    grown: u32,
    grew: usize,
}

/// THE TUPLES, to a fixpoint from the start's to step `depth`: each (shape,
/// tuple) reached, again wherever its step falls or its player's hull grows,
/// through every frame of its shape - the tuple's cells exact, the player in
/// its hull, every other input at its range (`at`). Each live outcome's clock
/// must come out a number in every member (else by cases, `split`, and
/// where those fail an error: nothing here enumerates a set).
fn tuples<A: GraphArith>(lw: &LatticeWalk<A>, flows: &[Flow<A>], at: &Ranges<A>, depth: Option<u32>, px: i32, pool: &crate::par::Pool) -> Result<Tuples<A>> {
    let (mut cells, mut xy): (BTreeMap<ShapeKey, Vec<u32>>, BTreeMap<ShapeKey, [u32; 2]>) = Default::default();
    for ((k, _), wf) in &lw.frames {
        let slot = |p: iface::Path| wf.frame.iface.slots.iter().position(|q| *q == p).map(|i| wf.frame.in_cells[i]).ok_or_else(|| anyhow!("shape {k:#x}: {} is no input", iface::show(&p)));
        let mut c = JOINT.cells(&wf.frame.in_rt2);
        if !c.is_empty() {
            c.push(slot(vec![iface::key(GATE)])?);
        }
        let had = cells.entry(*k).or_insert_with(|| c.clone());
        ensure!(*had == c, "shape {k:#x}: its frames' clock cells differ ({had:?} against {c:?})");
        if let Some(p) = crate::trace::shapes::player_path(&lw.reps[k]) {
            xy.insert(*k, [slot(field(&p, &["x"]))?, slot(field(&p, &["y"]))?]);
        }
    }
    // A shape's player anywhere in its ranges.
    let place = |cells: &HashMap<u32, Val<A>>, k: &ShapeKey| -> Option<Hull<A>> {
        let [x, y] = xy.get(k)?;
        Some([*cells.get(x)?, *cells.get(y)?])
    };
    let anywhere = |k: &ShapeKey| at.get(k).and_then(|c| place(c, k));
    let floors = |h: Option<Hull<A>>| {
        h.map_or([(0, -1); 2], |h| {
            h.map(|v| match v {
                Val::Num(i) => A::floor_hull(i),
                Val::Bool(_) => (0, -1),
            })
        })
    };
    let mut of: BTreeMap<ShapeKey, Vec<(Tuple<A>, [(i64, i64); 2])>> = cells.iter().filter(|(_, c)| c.is_empty()).map(|(k, _)| (*k, vec![(Vec::new(), floors(anywhere(k)))])).collect();
    if of.len() == cells.len() {
        return Ok(Tuples { cells, of, depth: None });
    }
    let depth = depth.ok_or_else(|| anyhow!("level -1: the room's moving platforms' tuples are enumerated up to the filter's horizon, and none is given (--level-minus-one H)"))?;
    let mut by_shape: BTreeMap<ShapeKey, Vec<usize>> = BTreeMap::new();
    for (i, f) in flows.iter().enumerate() {
        by_shape.entry(f.shape).or_default().push(i);
    }
    let (inside, room): (BTreeSet<ShapeKey>, _) = (lw.reps.keys().copied().collect(), lw.room);
    let first = start_cells(lw)?;
    let start: Tuple<A> = cells[&lw.start_key].iter().map(|c| first.get(c).copied().and_then(point::<A>).ok_or_else(|| anyhow!("level -1: the start's clock cell {c} holds no number"))).collect::<Result<_>>()?;
    let held = place(&first, &lw.start_key);
    ensure!(held.is_some() == xy.contains_key(&lw.start_key), "level -1: the start holds a player at no place");
    let mut nodes = vec![Reached { shape: lw.start_key, held, tuple: start.clone(), step: 0, grown: 0, grew: 0 }];
    let mut index: HashMap<(ShapeKey, Tuple<A>), usize> = [((lw.start_key, start), 0)].into_iter().collect();
    let mut dirty: BTreeSet<usize> = [0].into_iter().collect();
    for round in 1.. {
        if dirty.is_empty() {
            break;
        }
        // The frames a node's states can be in: its player's hull meets the
        // frame's region.
        let meets = |n: &Reached<A>, f: &Flow<A>| match (f.region, n.held) {
            (Some(r), Some(h)) => floors(Some(h)).iter().zip([r.ix, r.iy]).all(|((lo, hi), i)| *lo < (i as i64 + 1) * px as i64 && i as i64 * px as i64 <= *hi),
            _ => true,
        };
        let jobs: Vec<(usize, usize)> = std::mem::take(&mut dirty).into_iter().filter(|n| nodes[*n].step < depth).flat_map(|n| by_shape.get(&nodes[n].shape).into_iter().flatten().filter(|f| meets(&nodes[n], &flows[**f])).map(|f| (n, *f)).collect::<Vec<_>>()).collect();
        let found = pool.map(jobs.len(), |j| {
            let (n, f) = (&nodes[jobs[j].0], &flows[jobs[j].1]);
            let mut c = at.get(&n.shape).cloned().ok_or_else(|| anyhow!("level -1: shape {:#x} is outside the ranges", n.shape))?;
            c.extend(cells[&n.shape].iter().copied().zip(n.tuple.iter().map(|v| Val::exact_num(A::from_lit(*v)))));
            if let (Some(xy), Some(h)) = (xy.get(&n.shape), n.held) {
                c.extend(xy.iter().copied().zip(h));
            }
            let vals = eval(&f.cone.graph, &c, Lanes::Over, Some(room));
            let mut next = Vec::new();
            for (r, o) in f.cone.outs.iter().zip(&f.outs) {
                if vals[r[0] as usize] == Val::Bool(Some(false)) || !inside.contains(&o.to) {
                    continue;
                }
                let members = o.clock.as_ref().ok_or_else(|| anyhow!("level -1: an outcome of shape {:#x} into {:#x} lacks a clock member among its fields, or widens one", n.shape, o.to))?;
                let roots = Roots { live: r[0], clock: members.iter().map(|m| r[1 + m]).collect(), xy: o.xy.map(|p| p.map(|m| r[1 + m])) };
                let cases = roots.case(&vals).map(|c| vec![c]).or_else(|| split(&f.cone.graph, &roots, &c, &mut Vec::new(), room, &mut 256)).ok_or_else(|| {
                    let open: Vec<_> = roots.clock.iter().map(|m| vals[*m as usize]).filter(|v| point(*v).is_none()).collect();
                    anyhow!("level -1: from shape {:#x} at its tuple {:?} an outcome into {:#x} holds a clock member that is no number ({open:?}), on no split of the selects' conditions they read", n.shape, n.tuple, o.to)
                })?;
                next.extend(cases.into_iter().map(|(t, h)| (o.to, t, h)));
            }
            Ok(next)
        })?;
        for ((n, _), found) in jobs.into_iter().zip(found) {
            for (to, t, h) in found {
                let step = nodes[n].step + 1;
                ensure!(h.is_some() == xy.contains_key(&to), "level -1: an outcome into shape {to:#x} and the shape disagree on having a player");
                let m = *index.entry((to, t)).or_insert_with_key(|(_, t)| {
                    nodes.push(Reached { shape: to, tuple: t.clone(), step: u32::MAX, held: None, grown: 0, grew: 0 });
                    nodes.len() - 1
                });
                let r = &mut nodes[m];
                let held = match (r.held, h) {
                    (Some(a), Some(b)) => Some([0, 1].map(|i| join(a[i], b[i]))),
                    (a, b) => a.or(b),
                };
                // Grown GROWTHS rounds: anywhere in its shape's ranges.
                let held = match held {
                    Some(h) if held != r.held && r.grown >= GROWTHS => {
                        let a = anywhere(&to).unwrap_or([Val::Num(A::unknown()); 2]);
                        Some([0, 1].map(|i| join(h[i], a[i])))
                    }
                    held => held,
                };
                if held == r.held && step >= r.step {
                    continue;
                }
                if held != r.held && r.grew != round {
                    (r.grown, r.grew) = (r.grown + 1, round);
                }
                (r.held, r.step) = (held, r.step.min(step));
                dirty.insert(m);
            }
        }
    }
    for n in nodes.into_iter().filter(|n| cells.get(&n.shape).is_some_and(|c| !c.is_empty())) {
        of.entry(n.shape).or_default().push((n.tuple, floors(n.held)));
    }
    Ok(Tuples { cells, of, depth: Some(depth) })
}

/// An outcome's roots the tuples read: its live, its clock members, its
/// player's x and y (`None`: no player).
struct Roots {
    live: NodeId,
    clock: Vec<NodeId>,
    xy: Option<[NodeId; 2]>,
}

impl Roots {
    /// The tuple and the player's hulls it leaves under `vals`, where every
    /// member is a number (`None` where one is not).
    fn case<A: GraphArith>(&self, vals: &[Val<A>]) -> Option<(Tuple<A>, Option<Hull<A>>)> {
        let t = self.clock.iter().map(|n| point(vals[*n as usize])).collect::<Option<_>>()?;
        Some((t, self.xy.map(|p| p.map(|n| vals[n as usize]))))
    }
}

/// A value as a clock member's: a number, else `None`.
fn point<A: GraphArith>(v: Val<A>) -> Option<A::Lit> {
    match v {
        Val::Num(iv) => A::as_point(iv).map(A::lit),
        Val::Bool(_) => None,
    }
}

/// The (tuple, player's hulls) an outcome (`roots`) leaves on `cells` where
/// a clock member is no number (a frame's paths joined by a select whose
/// condition the ranges leave open: a dash that starts this frame freezes
/// the clock, one that does not leaves it running): by cases on such a
/// condition (`undecided`), each way, and on (`forced`: the case so far),
/// each case's where it is live (`budget`: evaluations left). `None` where
/// no such cases give numbers.
fn split<A: GraphArith>(g: &Graph<A>, roots: &Roots, cells: &HashMap<u32, Val<A>>, forced: &mut Vec<(NodeId, Val<A>)>, room: &celeste_core::room::Room, budget: &mut usize) -> Option<Vec<(Tuple<A>, Option<Hull<A>>)>> {
    if *budget == 0 {
        return None;
    }
    *budget -= 1;
    let vals = eval_forcing(g, cells, forced, Lanes::Over, Some(room));
    if vals[roots.live as usize] == Val::Bool(Some(false)) {
        return Some(Vec::new());
    }
    if let Some(c) = roots.case(&vals) {
        return Some(vec![c]);
    }
    let c = roots.clock.iter().find_map(|m| undecided(g, &vals, *m))?;
    let mut all = Vec::new();
    for b in [false, true] {
        forced.push((c, Val::Bool(Some(b))));
        let ts = split(g, roots, cells, forced, room, budget);
        forced.pop();
        all.extend(ts?);
    }
    Some(all)
}

/// The condition of the first select on `n`'s way down that the values leave
/// open, where `n` is no number.
fn undecided<A: GraphArith>(g: &Graph<A>, vals: &[Val<A>], n: NodeId) -> Option<NodeId> {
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

/// 100%: is the room's berry taken in `st` (by its shape: the slot is there)?
/// Every other category: no matter, 1.
fn class_of<D: crate::trace::domain::Domain>(st: &crate::trace::state::State<D>, s: &Settings) -> usize {
    let i = crate::game_runner::level_index(s.room.0, s.room.1) as usize;
    (!s.category.hundred() || matches!(iface::get(st, &[iface::key("got_fruit"), iface::Step::Idx(i)]), Some(Value::Bool(_)))) as usize
}

/// What one frame can do from a cell: win, die (per class, `class_of`), and
/// per shape the hull of the cells it can put the player in.
#[derive(Default, Clone, Debug)]
struct Move {
    exit: bool,
    dead: [bool; 2],
    to: BTreeMap<ShapeKey, [i64; 4]>,
}

impl Move {
    /// The cells `b` of shape `to` reached too.
    fn meet(&mut self, to: ShapeKey, b: [i64; 4]) {
        let h = self.to.entry(to).or_insert(b);
        *h = [h[0].min(b[0]), h[1].max(b[1]), h[2].min(b[2]), h[3].max(b[3])];
    }

    /// What `o` can do too.
    fn join(&mut self, o: Move) {
        self.exit |= o.exit;
        self.dead = [0, 1].map(|k| self.dead[k] || o.dead[k]);
        for (to, b) in o.to {
            self.meet(to, b);
        }
    }
}

/// THE REACH (the module doc): per (shape, region) with a player, per cell.
type Reach = Vec<((ShapeKey, Region), Vec<((i32, i32), Move)>)>;

/// An outcome's error on a concrete lane that the ranges do not rule out (the
/// model ends: a loop past its unrolling, a raise), counted with an example.
#[derive(Default)]
struct Ends {
    n: u64,
    why: Vec<String>,
}

impl Ends {
    fn add(&mut self, o: Ends) {
        self.n += o.n;
        if self.why.is_empty() {
            self.why = o.why;
        }
    }
}

struct Level1 {
    reach: Reach,
    class: BTreeMap<ShapeKey, usize>,
    ends: Ends,
    times: String,
    /// The step the platforms' tuples are enumerated to (`Tuples::depth`).
    bound: Option<u32>,
}

/// A frame with a player: its x and y input cells, its outcomes' class and
/// roots (live, error, room x, room y, the player's x, y if there is one).
struct Frame<'a, A: GraphArith> {
    node: (ShapeKey, Region),
    graph: &'a Graph<A>,
    xy: [u32; 2],
    class: Vec<usize>,
    to: Vec<ShapeKey>,
    roots: Vec<Vec<NodeId>>,
}

fn frames<'a, A: GraphArith>(lw: &'a LatticeWalk<A>, s: &Settings) -> Result<Vec<Frame<'a, A>>> {
    let mut frames: Vec<Frame<A>> = Vec::new();
    for ((shape, region), wf) in &lw.frames {
        let (Some(region), Some(p)) = (region, crate::trace::shapes::player_path(&lw.reps[shape])) else { continue };
        let cell = |a: &str| wf.frame.iface.slots.iter().position(|q| *q == field(&p, &[a])).map(|i| wf.frame.in_cells[i]).ok_or_else(|| anyhow!("the player's {a} is no input"));
        let b = wf.bound.as_ref().map_err(|e| anyhow!("{e}"))?;
        let mut f = Frame { node: (*shape, *region), graph: &b.graph, xy: [cell("x")?, cell("y")?], class: Vec::new(), to: Vec::new(), roots: Vec::new() };
        for (o, bo) in wf.frame.outs.iter().zip(&b.outcomes) {
            let at = |p: iface::Path| o.fields.iter().position(|(q, _, _)| *q == p).map(|i| bo.roots.fields[i]).ok_or_else(|| anyhow!("an outcome has no {}", iface::show(&p)));
            let room = |k: &str| at(vec![iface::key(crate::trace::game::ROOM), iface::key(k)]);
            let mut r = vec![bo.roots.live, bo.roots.error, room("x")?, room("y")?];
            if let Some(p) = crate::trace::shapes::player_path(&o.st) {
                r.extend([at(field(&p, &["x"]))?, at(field(&p, &["y"]))?]);
            }
            f.roots.push(r);
            f.class.push(class_of(&o.st, s));
            f.to.push(o.rt2.shape_hash());
        }
        frames.push(f);
    }
    Ok(frames)
}

/// What the states of a cell with the clocks `ts` can do (`judge`): the
/// clock at its tuples' hull, which each tuple's move is in; where that
/// leaves an outcome's model open, its parts' moves joined instead: by
/// `GATE`'s value (a clock's last member), then each tuple alone.
fn refine<A: GraphArith>(ts: &[&Tuple<A>], clock: &[u32], cells: &mut HashMap<u32, Val<A>>, judge: &dyn Fn(&HashMap<u32, Val<A>>, &[&Tuple<A>]) -> Result<(Move, Ends)>) -> Result<(Move, Ends)> {
    for (i, c) in clock.iter().enumerate() {
        cells.insert(*c, ts.iter().map(|t| Val::exact_num(A::from_lit(t[i]))).reduce(join).expect("a tuple"));
    }
    let (m, e) = judge(cells, ts)?;
    if e.n == 0 || ts.len() == 1 {
        return Ok((m, e));
    }
    let mut parts: Vec<Vec<&Tuple<A>>> = Vec::new();
    for t in ts {
        match parts.iter_mut().find(|p| p[0].last() == t.last()) {
            Some(p) => p.push(t),
            None => parts.push(vec![t]),
        }
    }
    if parts.len() == 1 {
        parts = ts.iter().map(|t| vec![*t]).collect();
    }
    let (mut m, mut e) = (Move::default(), Ends::default());
    for p in parts {
        let (mp, ep) = refine(&p, clock, cells, judge)?;
        m.join(mp);
        e.add(ep);
    }
    Ok((m, e))
}

fn reach<A: GraphArith>(run: &crate::settings::Run, depth: Option<u32>) -> Result<Level1> {
    let t = std::time::Instant::now();
    let lw = room_constant_lattice::<A>(&Walk { run, only: None })?;
    let t_walk = t.elapsed().as_secs_f64();
    let s = &*run.settings;
    let pool = crate::par::Pool::new(s.threads());
    let t = std::time::Instant::now();
    let flows = flows(&lw, &pool)?;
    let at = ranges(&lw, &flows, &pool)?;
    let t_ranges = t.elapsed().as_secs_f64();
    let t = std::time::Instant::now();
    let px = s.region_grid().ok_or_else(|| anyhow!("level -1 reads the regions' frames: not under --region off"))?.px;
    let tuples = tuples(&lw, &flows, &at, depth, px, &pool)?;
    let t_tuples = t.elapsed().as_secs_f64();
    drop(flows);
    let win = crate::frame::win_rect(s);
    let class: BTreeMap<ShapeKey, usize> = lw.reps.iter().map(|(k, st)| (*k, class_of(st, s))).collect();
    let frames = frames(&lw, s)?;
    let (room, t) = (lw.room, std::time::Instant::now());
    let per = pool.map(frames.len(), |i| {
        let f = &frames[i];
        let (mut out, mut ends) = (Vec::new(), Ends::default());
        // A shape no state holds by the tuples' step: no cell of it is reached.
        let (clock, of) = (&tuples.cells[&f.node.0], tuples.of.get(&f.node.0).map_or(&[][..], Vec::as_slice));
        let Some(mut cells) = at.get(&f.node.0).cloned().filter(|_| !of.is_empty()) else { return Ok((out, ends)) };
        let c = cone(f.graph, &f.roots, room);
        // One evaluation: its move, and its outcomes whose model may end.
        let judge = |cells: &HashMap<u32, Val<A>>, budget: usize, at: &dyn Fn() -> String| -> Result<(Move, Ends)> {
            let vals = eval(&c.graph, cells, Lanes::Over, Some(room));
            let int = |n: NodeId| match vals[n as usize] {
                Val::Num(i) => A::floor_hull(i),
                _ => (i64::MIN, i64::MAX),
            };
            let (mut m, mut ends) = (Move::default(), Ends::default());
            for ((r, &k), to) in c.outs.iter().zip(&f.class).zip(&f.to) {
                if vals[r[0] as usize] == Val::Bool(Some(false)) {
                    continue;
                }
                if vals[r[1] as usize] != Val::Bool(Some(false)) {
                    let e = crate::transpile::why::Explain { g: &c.graph, vals: Some(&vals) };
                    if let Some(d) = e.disjuncts(r[1]).into_iter().find(|d| !never(&c.graph, &vals, *d, budget)) {
                        ends.n += 1;
                        if ends.why.is_empty() {
                            ends.why.push(format!("{}: {}", at(), e.tree(d, 8)));
                        }
                    }
                }
                let (rx, ry) = (int(r[2]), int(r[3]));
                ensure!(rx.0 == rx.1 && ry.0 == ry.1, "an outcome's room is no constant");
                if (rx.0, ry.0) != (s.room.0 as i64, s.room.1 as i64) {
                    m.exit |= win.is_none() && k == 1;
                } else if r.len() == 4 {
                    m.dead[k] = true;
                } else {
                    let ((x0, x1), (y0, y1)) = (int(r[4]), int(r[5]));
                    m.exit |= win.is_some_and(|(xl, xh, yl, yh)| x0 <= xh as i64 && xl as i64 <= x1 && y0 <= yh as i64 && yl as i64 <= y1);
                    m.meet(*to, [x0, x1, y0, y1]);
                }
            }
            Ok((m, ends))
        };
        for (y, x) in (0..px * px).map(|k| (f.node.1.iy as i32 * px + k / px, f.node.1.ix as i32 * px + k % px)) {
            // The shape's tuples whose states' player can be here.
            let here: Vec<&Tuple<A>> = of.iter().filter(|(_, h)| [x, y].iter().zip(h).all(|(v, (lo, hi))| (*lo..=*hi).contains(&(*v as i64)))).map(|(t, _)| t).collect();
            if here.is_empty() {
                continue;
            }
            for (c, v) in f.xy.iter().zip([x, y]) {
                cells.insert(*c, Val::exact_num(A::from_i16(v as i16)));
            }
            // (A part that stays open goes on to its own parts: a short look
            // at its cases, not `cases` over a hull of platforms.)
            let (m, e) = refine(&here, clock, &mut cells, &|cells, ts| judge(cells, if ts.len() > 1 { CASES / 64 } else { CASES }, &|| if ts.len() > 1 || clock.is_empty() { format!("({x}, {y})") } else { format!("({x}, {y}), its clock at {:?}", ts[0]) }))?;
            ends.add(e);
            out.push(((x, y), m));
        }
        Ok((out, ends))
    })?;
    let mut ends = Ends::default();
    let mut reach: Reach = Vec::new();
    for (f, (cells, e)) in frames.iter().zip(per) {
        ends.add(e);
        reach.push((f.node, cells));
    }
    let n: usize = tuples.of.iter().filter(|(k, _)| !tuples.cells[*k].is_empty()).map(|(_, t)| t.len()).sum();
    let joint = tuples.depth.map_or(String::new(), |d| format!(", tuples {t_tuples:.2} s ({n} by step {d})"));
    let times = format!("walk {t_walk:.1} s, ranges {t_ranges:.2} s{joint}, reach {:.2} s ({} frames, {} workers)", t.elapsed().as_secs_f64(), reach.len(), s.threads());
    Ok(Level1 { reach, class, ends, times, bound: tuples.depth })
}

/// The grid of the distances: the screen and a margin.
const LO: i64 = -16;
const SIDE: i64 = 160;

/// The window a real player stays in at a frame's end (x in [-1, 121], y in
/// [-4, 128], and a margin): `too_late` panics on an in-room row outside it.
const WINDOW: (i64, i64) = (LO, LO + SIDE - 1);

fn at(x: i64, y: i64) -> usize {
    ((y - LO) * SIDE + x - LO) as usize
}

/// THE RESPAWN: the frames from the room's start until the player exists, and
/// its cell then (the reference engine, no button held): what a death costs.
fn respawn<N: super::rem::Rem>(s: &Settings) -> Result<(u32, (i32, i32))> {
    let run = super::replay::Replay::<N>::of(&[0; 120], None, s)?;
    let first = |l: &Vec<(u32, celeste_engine::runtime2::Rt2<N>)>| l.first().filter(|(_, b)| celeste_engine::shape::Anchors::of(b).player.is_some()).map(|(_, b)| crate::storage::cells::block_cells(b));
    let (t, cells) = run.layers.iter().enumerate().find_map(|(t, l)| first(l).map(|c| (t, c))).ok_or_else(|| anyhow!("no player within 120 frames"))?;
    Ok((t as u32, crate::storage::cells::cell_xy(cells?[0]).ok_or_else(|| anyhow!("the player has no cell"))?))
}

/// THE DISTANCE (the module doc), per shape and cell; a death costs the
/// respawn (`spawn` frames, then `home`'s in a shape of its class).
fn distances(l: &Level1, (spawn, home): (u32, (i32, i32))) -> BTreeMap<ShapeKey, Vec<u32>> {
    let (n, side, w) = ((SIDE * SIDE) as usize, SIDE as usize, SIDE as usize + 1);
    let home = at(home.0 as i64, home.1 as i64);
    let mut d: BTreeMap<ShapeKey, Vec<u32>> = l.reach.iter().map(|((k, _), _)| (*k, vec![u32::MAX; n])).collect();
    let (mut step, mut last) = (1, 0);
    while step <= last + spawn + 2 {
        // Per shape the cells within `step - 1` frames, as 2-D prefix sums.
        let sums: BTreeMap<ShapeKey, Vec<u32>> = d
            .iter()
            .map(|(k, d)| {
                let mut s = vec![0u32; w * w];
                for i in 0..n {
                    let (x, y) = (i % side, i / side);
                    s[(y + 1) * w + x + 1] = (d[i] != u32::MAX) as u32 + s[y * w + x + 1] + s[(y + 1) * w + x] - s[y * w + x];
                }
                (*k, s)
            })
            .collect();
        let meets = |k: &ShapeKey, b: &[i64; 4]| {
            let c = |v: i64| (v.clamp(LO, LO + SIDE) - LO) as usize;
            let (x0, x1, y0, y1) = (c(b[0]), c(b[1] + 1), c(b[2]), c(b[3] + 1));
            sums.get(k).is_some_and(|s| s[y1 * w + x1] + s[y0 * w + x0] > s[y0 * w + x1] + s[y1 * w + x0])
        };
        let back = [0, 1].map(|c| d.iter().any(|(k, d)| l.class[k] == c && d[home] != u32::MAX && step > d[home] + spawn));
        for ((shape, _), cells) in &l.reach {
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

/// THE TABLE of the start room under `s`, built: every traced (shape with a
/// player, cell) and its distance. An error where a frame's model may end
/// (`Ends`) or the table is otherwise unproven. A room with moving platforms
/// has its table for its filter's horizon (`--level-minus-one H`: its
/// tuples by that step, `Tuples`), every other one a table for every horizon.
fn build(s: &Settings) -> Result<CostToGo> {
    let run = crate::settings::Run::new(s, crate::abstraction::Level::EXACT);
    let l = crate::with_arith!(s.arith, N => reach::<N>(&run, steps(s)))?;
    ensure!(
        l.ends.n == 0,
        "level -1: a traced frame's model may end on {} outcomes the table cannot rule out, e.g. {}",
        l.ends.n,
        l.ends.why.first().map_or("", String::as_str)
    );
    let (spawn, home) = crate::with_arith!(s.arith, N => respawn::<N>(s))?;
    let ds = distances(&l, (spawn, home));
    let win = crate::frame::win_rect(s);
    let mut d = rustc_hash::FxHashMap::default();
    for ((shape, _), cells) in &l.reach {
        for ((x, y), _) in cells {
            // A cell that wins is never too late (a row may be judged before its win is seen).
            let wins = win.is_some_and(|(xl, xh, yl, yh)| (xl..=xh).contains(&(*x as i16)) && (yl..=yh).contains(&(*y as i16)));
            d.insert((*shape, *x as i16, *y as i16), if wins { 0 } else { ds[shape][at(*x as i64, *y as i64)] });
        }
    }
    let start = ds.iter().filter(|(k, _)| !s.category.hundred() || l.class[k] == 0).map(|(_, d)| d[at(home.0 as i64, home.1 as i64)]).min().unwrap_or(u32::MAX).saturating_add(spawn);
    eprintln!("[level -1] {}; the player after {spawn} frames at {home:?}; {} entries", l.times, d.len());
    Ok(CostToGo { d, start_d: start, bound: l.bound })
}

/// The filter's horizon in search steps (`--level-minus-one H`, `Clock`).
fn steps(s: &Settings) -> Option<u32> {
    s.level_minus_one.map(|h| s.clock().steps(h))
}

/// THE LEVEL -1 FILTER's table (`prune::MinusOne`): per (block shape hash,
/// player cell), a lower bound on the frames to an exit (`sound_d`).
pub struct CostToGo {
    /// Fx, not SipHash: probed per emitted row (`UnitSink::minus_one_drop`).
    /// Every iteration sorts first (`fingerprint`, `save`).
    d: rustc_hash::FxHashMap<(u64, i16, i16), u32>,
    /// The start state's d: no exit is sooner than this.
    pub start_d: u32,
    /// The step its moving platforms' tuples were enumerated to (`Tuples`):
    /// it judges horizons up to that step alone. `None`: every horizon (no
    /// platforms; a tree's own table, judged at the tree's horizon).
    bound: Option<u32>,
}

impl CostToGo {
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
    /// refused; a row outside `WINDOW` breaks `sound_d`'s premise and panics,
    /// as does a horizon past the table's `bound`.
    pub fn too_late(&self, shape: u64, cell: u32, frame: u32, horizon: u32) -> bool {
        if let Some(b) = self.bound {
            assert!(horizon <= b, "level -1: a table built for step {b} judges a row against step {horizon}: its moving platforms' tuples past step {b} were never enumerated");
        }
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

/// THE LEVEL -1 TABLE of the start room, the one builder: built or read
/// from `cache_file` once per process and key, on a big-stack thread;
/// leaked (a process holds 1-2). A room with moving platforms has a table
/// per horizon (`--level-minus-one H`, `build`).
pub fn table(s: &crate::settings::Settings) -> Result<&'static CostToGo> {
    // In doubles `move`'s remainder is not proven to stay in its range: no
    // fact says so (`cone`'s remainder is 16.16's), and the table does not
    // assume it.
    ensure!(
        s.arith == crate::settings::Arith::Fixed,
        "level -1 is built in 16.16 only: in {} the remainder's range is not proven (search without --level-minus-one)",
        s.arith
    );
    type Key = String;
    static TABLES: std::sync::Mutex<Vec<(Key, &'static CostToGo)>> = std::sync::Mutex::new(Vec::new());
    let key: Key = s.cart_key();
    let mut tables = TABLES.lock().unwrap();
    if let Some((_, t)) = tables.iter().find(|(k, t)| *k == key && t.bound.is_none_or(|b| Some(b) == steps(s))) {
        return Ok(t);
    }
    let t = std::time::Instant::now();
    let owned = s.clone();
    let table = std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(move || cost_to_go(&owned))
        .expect("spawn the level -1 builder")
        .join()
        .map_err(|p| anyhow!("the level -1 builder panicked: {}", p.downcast_ref::<String>().map(String::as_str).or_else(|| p.downcast_ref::<&str>().copied()).unwrap_or("?")))??;
    eprintln!("[level -1] table ready in {:.1} s: the start state's d = {}", t.elapsed().as_secs_f64(), table.start_d);
    super::events::record(super::events::Event::LevelMinusOne(t.elapsed().as_secs_f64()));
    let table: &'static _ = Box::leak(Box::new(table));
    tables.push((key, table));
    Ok(table)
}

/// The table under `s`: cached for every horizon, or for this one (a room
/// with moving platforms), else built and cached under the one it serves.
fn cost_to_go(s: &crate::settings::Settings) -> Result<CostToGo> {
    for bound in std::iter::once(None).chain(steps(s).map(Some)) {
        let (path, _) = cache_file(s, bound)?;
        match CostToGo::load(&path) {
            Ok(Some(t)) => {
                eprintln!("[level -1] table read from {} ({} entries)", path.display(), t.d.len());
                super::events::record(super::events::Event::LevelMinusOneRead);
                return Ok(CostToGo { bound, ..t });
            }
            Ok(None) => {}
            Err(e) => eprintln!("[level -1] the cached table {} is unreadable ({e:#}): building it", path.display()),
        }
    }
    let t = build(s)?;
    let (path, key) = cache_file(s, t.bound)?;
    match t.save(&path).and_then(|()| Ok(std::fs::write(path.with_extension("txt"), &key)?)) {
        Ok(()) => eprintln!("[level -1] table cached at {}", path.display()),
        Err(e) => eprintln!("[level -1] could not cache the table at {} ({e:#})", path.display()),
    }
    Ok(t)
}

/// The table cache's format (its names' key; a file's own format is the
/// container's: `storage::file`); bump it when what a file holds changes.
const CACHE_FORMAT: u32 = 3;

/// This file's text (`cache_file`).
const BUILDER: &str = include_str!("level_minus_one.rs");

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

/// The cache file under /var/tmp/celeste-l1-cache, keyed as the kernel
/// cache keys a set (`compiled::cache::key`): on the sources compiled into
/// the binary and its profile (a kernel set's hit is the table's), the
/// cart's sources under the settings (`trace::cart::sources`) and
/// `Settings::cart_key` - and on THIS file, the builder (the kernels' sources
/// are `crates/`'s: without it an edit here would read back the table the
/// last edit built), and a table of one horizon (`CostToGo::bound`) on its
/// step.
fn cache_file(s: &crate::settings::Settings, bound: Option<u32>) -> Result<(PathBuf, String)> {
    use std::hash::{Hash, Hasher};
    let dir = PathBuf::from("/var/tmp/celeste-l1-cache");
    let sources = crate::compiled::cache::SOURCES;
    let lua = crate::trace::cart::sources(s)?;
    // Not threads, the filter's horizon (but a table of one: `bound`) or diagnostics.
    let env = s.cart_key();
    let room = s.room;
    // Two 64-bit SipHashes under different prefixes: a 128-bit name.
    let half = |salt: u8| {
        let mut h = std::collections::hash_map::DefaultHasher::new();
        (salt, CACHE_FORMAT, sources, BUILDER, cfg!(debug_assertions), &lua, &env, room).hash(&mut h);
        bound.hash(&mut h);
        h.finish()
    };
    let name = format!("{:016x}{:016x}", half(1), half(2));
    let step = bound.map_or(String::new(), |b| format!("tuples to step {b}\n"));
    let key = format!("level -1 table cache, format {CACHE_FORMAT}\nroom {room:?}\nsources {sources}, debug assertions {}\nsettings {env}\n{step}", cfg!(debug_assertions));
    let at = bound.map_or(String::new(), |b| format!("s{b}_"));
    Ok((dir.join(format!("room{}_{}_{at}{name}.bin", room.0, room.1)), key))
}

impl CostToGo {
    /// The table at `path`, `None` when there is none; its `bound` the
    /// reader's to set (a file does not record it: its cache name does, a
    /// tree's record its horizon).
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
        Ok(Some(CostToGo { d, start_d: h.start_d, bound: None }))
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


/// A KNOWN SOLUTION against the table (`rewrite l1 check`): `inputs`
/// replayed (`search::replay`: every `rnd` leaf, the run's seeds), every
/// state checked, and one on a lineage that exits that the table calls too
/// late for the exit `horizon` (a FRAME) makes the table UNSOUND: an error.
/// The replay, the table's d and the forward's filter count search STEPS
/// (two a frame under `--split-frame`: `settings::Clock`), so the horizon
/// is judged in steps, as the forward's filter judges it
/// (`Settings::minus_one`). The table is the search's at that horizon
/// (`--level-minus-one H`). The report, a line per step.
pub fn check_route<N: crate::search::rem::Rem>(inputs: &[u8], horizon: u32, s: &crate::settings::Settings) -> Result<String> {
    use crate::storage::cells::{block_cells, cell_xy};
    use std::fmt::Write as _;
    let mut rep = String::new();
    ensure!(s.level_minus_one.is_none_or(|h| h == horizon), "the table is judged at the solution's exit frame {horizon}, not --level-minus-one {:?}", s.level_minus_one);
    let table = table(&crate::settings::Settings { level_minus_one: Some(horizon), ..s.clone() })?;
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

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;
    use celeste_core::pico8_num::{Pico8Num as P8, Pico8NumInterval};

    /// A table saved in a tree reads back as the tree's (its fingerprint
    /// checked against the record's); its fingerprint is a fixed function
    /// of its entries (pinned: a tree records it, and a toolchain's hasher
    /// must not move it).
    #[test]
    fn a_trees_table_reads_back_under_its_fingerprint() {
        let dir = crate::testutil::TestDir::new("l1-tree");
        let d: rustc_hash::FxHashMap<(u64, i16, i16), u32> = [((7, 3, -4), 12), ((7, 3, 5), u32::MAX), ((0x9e37_79b9_7f4a_7c15, -16, 140), 0)].into_iter().collect();
        let t = CostToGo { d: d.clone(), start_d: 49, bound: None };
        assert_eq!(t.fingerprint(), 0x8475_2014_f2ed_1e20);
        assert_ne!(CostToGo { d, start_d: 48, bound: None }.fingerprint(), t.fingerprint(), "the start's d counts");
        assert!(tree_table(&dir, t.fingerprint()).is_err(), "no table in the tree");
        t.save_in(&dir).expect("save");
        assert!(tree_table(&dir, t.fingerprint() ^ 1).is_err(), "another fingerprint than the record's");
        let back = tree_table(&dir, t.fingerprint()).expect("the tree's table");
        assert_eq!((&back.d, back.start_d), (&t.d, t.start_d));
    }


    /// THE REMAINDER RULE (`cone`, `remainder`), 16.16: the identity holds
    /// for every number it is applied to (every raw value of 16.16 but the
    /// half step that wraps), and the rule applies to it alone - not to
    /// another constant, not to another operand's floor, not where `x - 1/2`
    /// may wrap.
    #[test]
    fn the_remainder_rule_holds_and_applies_to_the_remainder_alone() {
        let (lo, hi) = (-0x8000i64, 0x7fffi64);
        let mut raw = i32::MIN as i64 + 0x8000;
        while raw <= i32::MAX as i64 {
            // 16.16 is a raw integer: `flr` clears the fraction (two's complement).
            let r = (raw - 0x8000) - (raw & !0xffff);
            assert!((lo..=hi).contains(&r), "x {raw:#x}: (x - 1/2) - flr(x) = {r:#x}");
            raw += if (-(20i64 << 16)..20 << 16).contains(&raw) { 1 } else { 0x1235 };
        }
        let room = celeste_core::room::Room::of((1, 0));
        let hull = |half: i32, other: bool, from: i32| {
            let mut g: Graph<Fixed> = Graph::default();
            let (x, y) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)));
            let k = g.leaf(Op::Const(half, half));
            let a = g.fold(Op::Sub, vec![x, k]);
            let f = g.fold(Op::Flr, vec![if other { y } else { x }]);
            let r = g.fold(Op::Sub, vec![a, f]);
            let c = cone(&g, &[vec![r]], room);
            let cells: HashMap<u32, Val<Fixed>> = [(0, Val::Num(Pico8NumInterval::new(P8::from_raw(from), P8::from_raw(11 << 16)))), (1, Val::Num(Pico8NumInterval::new(P8::from_raw(-1 << 16), P8::from_raw(1 << 16))))].into_iter().collect();
            let Val::Num(i) = eval(&c.graph, &cells, Lanes::Over, None)[c.outs[0][0] as usize] else { panic!("a number") };
            (i.low.to_bits() as i32, i.high.to_bits() as i32)
        };
        assert_eq!(hull(0x8000, false, -11 << 16), (-0x8000, 0x7fff), "the remainder is in [-1/2, 1/2)");
        assert!(hull(0x4000, false, -11 << 16).1 > 0x7fff, "x - 1/4 is no remainder");
        assert!(hull(0x8000, true, -11 << 16).1 > 0x7fff, "another value's floor is no remainder");
        assert!(hull(0x8000, false, i32::MIN).1 > 0x7fff, "x - 1/2 may wrap");
    }

    /// A SELECT'S ARM (`cone`, `select`) compared with constants in the
    /// select's own condition is held to what the condition leaves it on
    /// the lanes that take it: the draw's clamp keeps `x` in [-1, 121]
    /// whatever hull it came in with. An arm the condition does not compare
    /// is joined as it is.
    #[test]
    fn a_selects_arm_is_held_by_its_own_condition() {
        let room = celeste_core::room::Room::of((1, 0));
        let hull = |compared: bool| {
            let mut g: Graph<Fixed> = Graph::default();
            let (x, y) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)));
            let (lo, hi) = (g.leaf(Op::Const(-1 << 16, -1 << 16)), g.leaf(Op::Const(121 << 16, 121 << 16)));
            let (below, above) = (g.fold(Op::Lt, vec![x, lo]), g.fold(Op::Gt, vec![x, hi]));
            let out = g.fold(Op::Or, vec![below, above]);
            let m = g.fold(Op::Min, vec![hi, x]);
            let clamp = g.fold(Op::Max, vec![lo, m]);
            let s = g.fold(Op::Sel, vec![out, clamp, if compared { x } else { y }]);
            let c = cone(&g, &[vec![s]], room);
            let wide = Val::Num(Pico8NumInterval::new(P8::from_raw(-16 << 16), P8::from_raw(143 << 16)));
            let cells: HashMap<u32, Val<Fixed>> = [(0, wide), (1, wide)].into_iter().collect();
            let Val::Num(i) = eval(&c.graph, &cells, Lanes::Over, None)[c.outs[0][0] as usize] else { panic!("a number") };
            (i.low.to_bits() as i32 >> 16, i.high.to_bits() as i32 >> 16)
        };
        assert_eq!(hull(true), (-1, 121), "the clamp's other arm is x where -1 <= x <= 121");
        assert_eq!(hull(false), (-16, 143), "another value's arm is joined as it is");
    }

    /// THE PHASE'S WIDTH (`cone`): the width a full-period phase owes
    /// (`Stored::FullPeriod`: its error is the width BELOW the period) is no
    /// error on a lane, whatever its phase - and only a value's own width
    /// reads as the period: the distance between two values' ends is
    /// evaluated as it is (0 here: both are one point).
    #[test]
    fn the_phase_width_is_owed_by_rows_not_lanes() {
        let room = celeste_core::room::Room::of((1, 0));
        let period = celeste_engine::widening::BALLOON_PERIOD_RAW;
        let short = |same: bool| {
            let mut g: Graph<Fixed> = Graph::default();
            let (v, w) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)));
            let (hi, lo) = (g.fold(Op::Hi, vec![v]), g.fold(Op::Lo, vec![if same { v } else { w }]));
            let width = g.fold(Op::Sub, vec![hi, lo]);
            let k = g.leaf(Op::Const(period, period));
            let owed = g.fold(Op::Lt, vec![width, k]);
            let c = cone(&g, &[vec![owed]], room);
            let phase = Val::Num(Pico8NumInterval::new(P8::from_raw(0x1234), P8::from_raw(0x1234)));
            let cells: HashMap<u32, Val<Fixed>> = [(0, phase), (1, phase)].into_iter().collect();
            eval(&c.graph, &cells, Lanes::Over, None)[c.outs[0][0] as usize]
        };
        assert_eq!(short(true), Val::Bool(Some(false)), "a phase owes no width on a lane");
        assert_eq!(short(false), Val::Bool(Some(true)), "two values' ends are no width");
    }

    /// A CLOCK'S CASES (`split`): a select the ranges leave open that moves
    /// every member at once (here a freeze, or none) gives whole tuples, each
    /// way, and no mix of the two; one the values decide gives one.
    #[test]
    fn a_clocks_cases_are_whole_tuples() {
        let room = celeste_core::room::Room::of((1, 0));
        let mut g: Graph<Fixed> = Graph::default();
        let (x, rem, freeze) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)), g.leaf(Op::Cell(2)));
        let (zero, one) = (g.leaf(Op::Const(0, 0)), g.leaf(Op::Const(1 << 16, 1 << 16)));
        let frozen = g.fold(Op::Gt, vec![freeze, zero]);
        let (x1, rem1) = (g.fold(Op::Add, vec![x, one]), g.fold(Op::Sub, vec![rem, one]));
        let (xs, rems) = (g.fold(Op::Sel, vec![frozen, x, x1]), g.fold(Op::Sel, vec![frozen, rem, rem1]));
        let roots = Roots { live: g.leaf(Op::ConstBool(true)), clock: vec![xs, rems], xy: None };
        let cells = |lo: i32, hi: i32| -> HashMap<u32, Val<Fixed>> { [(0, Val::exact_num(P8::from_raw(5 << 16))), (1, Val::exact_num(P8::from_raw(0xa666))), (2, Val::Num(Pico8NumInterval::new(P8::from_raw(lo << 16), P8::from_raw(hi << 16))))].into_iter().collect() };
        let split_at = |lo: i32, hi: i32| {
            let c = cells(lo, hi);
            let vals = eval(&g, &c, Lanes::Over, Some(room));
            let mut ts: Vec<Tuple<Fixed>> = roots.case(&vals).map(|c| vec![c]).or_else(|| split(&g, &roots, &c, &mut Vec::new(), room, &mut 256)).expect("numbers").into_iter().map(|(t, _)| t).collect();
            ts.sort();
            ts
        };
        let (moved, stayed) = (vec![6 << 16, 0xa666 - 0x10000], vec![5 << 16, 0xa666]);
        assert_eq!(split_at(0, 2), vec![stayed.clone(), moved.clone()], "each way, whole");
        assert_eq!(split_at(1, 2), vec![stayed], "frozen");
        assert_eq!(split_at(0, 0), vec![moved], "running");
    }

    /// IN DOUBLES THE TABLE IS REFUSED, before anything is traced: no fact
    /// keeps `move`'s remainder in its range there.
    #[test]
    fn a_float_table_is_refused() {
        let s = crate::settings::Settings { arith: crate::settings::Arith::Float(crate::settings::FloatTool::Uct), ..Default::default() };
        let e = table(&s).map(|_| ()).expect_err("a table in doubles");
        assert!(format!("{e:#}").contains("16.16 only"), "{e:#}");
    }

    /// ROOM (1,0)'s TABLE IS PROVEN and admits the known 99: every frame's
    /// model stays whole, the start's d is 44 (the forks' table's), and no
    /// state of the route is too late at f99 - while at f98, a horizon the
    /// route cannot meet, one is (the check is live).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s walk and the table, ~40 CPU-s"]
    fn room_10_table_is_proven_and_admits_its_known_route() {
        let s = crate::settings::Settings::default();
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = check_route::<Fixed>(&inputs, 99, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("start d 44,"), "{rep}");
        let e = check_route::<Fixed>(&inputs, 98, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }

    /// THE KNOWN ROUTE AGAINST A SPLIT TABLE: room (1,0) under
    /// `--split-frame` (the table's d, the replay and the forward's filter
    /// all in steps, two a frame), its any% 99 route judged at its exit frame.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s split walk and table, ~60 CPU-s"]
    fn a_split_rooms_known_route_is_judged_in_steps() {
        let s = crate::settings::Settings { room: (1, 0), split_frame: true, ..Default::default() };
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = check_route::<Fixed>(&inputs, 99, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("exit during frame 99 (step 198;"), "{rep}");
        let e = check_route::<Fixed>(&inputs, 98, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }

    /// A PLATFORM ROOM'S TABLE IS PROVEN FOR ITS HORIZON: room (1,2)'s
    /// carries read `x - last`, a number at each of its platform's tuples
    /// (`tuples`). Without a horizon the table is refused, loudly; at f103
    /// it admits the known 103 (the IL load's) with the start's d pinned;
    /// a horizon past the step its tuples reach panics.
    #[test]
    #[ignore = "pre-merge, ./check.sh all runs it: room (1,2)'s walk, tuples and reach, ~40 CPU-s"]
    fn a_platform_rooms_table_is_proven_for_its_horizon() {
        let s = crate::settings::Settings { room: (1, 2), ..Default::default() };
        let e = table(&s).map(|_| ()).expect_err("room (1,2) without a horizon");
        assert!(format!("{e:#}").contains("none is given"), "{e:#}");
        let inputs = crate::concrete::read_inputs("tas/room_1_2_exit_frame_103.txt").expect("the route");
        let rep = check_route::<Fixed>(&inputs, 103, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("start d 45,"), "{rep}");
        let t = table(&crate::settings::Settings { level_minus_one: Some(103), ..s }).expect("the process's table");
        assert!(std::panic::catch_unwind(|| t.too_late(0, 0, 0, 104)).is_err(), "a horizon past its tuples");
    }

}
