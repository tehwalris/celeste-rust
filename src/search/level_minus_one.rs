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
//! - THE REACH: per (shape, player cell), that cell exact and every other
//!   input at its range: per successor shape the hull of the cells one frame
//!   can put the player in, and whether it can win or die (`reach`);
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
use crate::transpile::eval::{eval, fold, Lanes, Val};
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
        _ => None,
    });
    let map = |outs: &[Vec<NodeId>], m: &[NodeId]| -> Vec<Vec<NodeId>> { outs.iter().map(|r| r.iter().map(|n| m[*n as usize]).collect()).collect() };
    let mid = map(roots, &first);
    let (graph, second) = fold(&lanes, &mid.concat(), Some(room));
    Cone { outs: map(&mid, &second), graph }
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

/// Is condition `n`, undecided over the lanes, false on each? By cases on
/// the values it reads (a tile loop's `flr(x/8) + 3 <= (x+5)/8` on the moved `x`):
/// false on every unit interval of each one's hull.
fn never<A: GraphArith>(g: &Graph<A>, vals: &[Val<A>], n: NodeId) -> bool {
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
    cases(&out, root, &mut held.into_iter().collect(), 2, &mut 4000)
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

/// THE RANGES (the module doc).
fn ranges<A: GraphArith>(lw: &LatticeWalk<A>, threads: usize) -> Result<Ranges<A>> {
    let nodes: Vec<(ShapeKey, &WalkFrame<A>)> = lw.frames.iter().map(|((k, _), f)| (*k, f)).collect();
    let bound = |wf: &WalkFrame<A>| -> Result<()> { wf.bound.as_ref().map(|_| ()).map_err(|e| anyhow!("{e}")) };
    nodes.iter().try_for_each(|(_, f)| bound(f))?;
    // Per frame its outcomes that stay in the room: where each field goes.
    let targets: Vec<Vec<(ShapeKey, Vec<(u32, bool)>, Vec<u32>)>> = nodes
        .iter()
        .map(|(_, f)| f.frame.outs.iter().zip(&f.bound.as_ref().expect("checked").outcomes).map(|(o, b)| (o.rt2.shape_hash(), b.fields.iter().map(|f| (f.cell, f.uniform.is_some())).collect(), o.ubool_cells.clone())).collect())
        .collect();
    let graphs: Vec<(&Graph<A>, Vec<Vec<NodeId>>)> = nodes
        .iter()
        .map(|(_, f)| {
            let b = f.bound.as_ref().expect("checked");
            (&b.graph, b.outcomes.iter().map(|o| std::iter::once(o.roots.live).chain(o.roots.fields.iter().copied()).collect()).collect())
        })
        .collect();
    let pool = crate::par::Pool::new(threads);
    // The start: its constants, its `rnd` draws their literals.
    let start = nodes.iter().find(|(k, _)| *k == lw.start_key).ok_or_else(|| anyhow!("the start's frame is missing"))?.1;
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
    let keys: Vec<ShapeKey> = nodes.iter().map(|n| n.0).collect();
    let cones: Vec<Cone<A>> = pool.map(nodes.len(), |i| Ok(cone(graphs[i].0, &graphs[i].1, lw.room)))?;
    let mut at: Ranges<A> = BTreeMap::from([(lw.start_key, first)]);
    let mut grown: HashMap<(ShapeKey, u32), u32> = HashMap::new();
    for round in 0.. {
        ensure!(round < 1000, "the ranges did not settle");
        let room = lw.room;
        let flows = pool.map(nodes.len(), |i| {
            let Some(cells) = at.get(&keys[i]) else { return Ok(Vec::new()) };
            let vals = eval(&cones[i].graph, cells, Lanes::Over, Some(room));
            let live = cones[i].outs.iter().zip(&targets[i]).filter(|(r, _)| vals[r[0] as usize] != Val::Bool(Some(false)));
            Ok(live.map(|(r, (to, fields, unknown))| (*to, fields.iter().zip(&r[1..]).map(|((c, un), n)| (*c, if *un { Val::Num(A::unknown()) } else { vals[*n as usize] })).chain(unknown.iter().map(|c| (*c, Val::Bool(None)))).collect::<Vec<_>>())).collect::<Vec<_>>())
        })?;
        let mut grew = false;
        for (to, fields) in flows.into_iter().flatten() {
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

/// THE REACH (the module doc): per (shape, region) with a player, per cell.
type Reach = Vec<((ShapeKey, Region), Vec<((i32, i32), Move)>)>;

/// An outcome's error on a concrete lane that the ranges do not rule out (the
/// model ends: a loop past its unrolling, a raise), counted with an example.
#[derive(Default)]
struct Ends {
    n: u64,
    why: Vec<String>,
}

struct Level1 {
    reach: Reach,
    class: BTreeMap<ShapeKey, usize>,
    ends: Ends,
    times: String,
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

fn reach<A: GraphArith>(run: &crate::settings::Run) -> Result<Level1> {
    let t = std::time::Instant::now();
    let lw = room_constant_lattice::<A>(&Walk { run, only: None })?;
    let t_walk = t.elapsed().as_secs_f64();
    let s = &*run.settings;
    let t = std::time::Instant::now();
    let at = ranges(&lw, s.threads())?;
    let t_ranges = t.elapsed().as_secs_f64();
    let win = crate::frame::win_rect(s);
    let px = s.region_grid().ok_or_else(|| anyhow!("level -1 reads the regions' frames: not under --region off"))?.px;
    let class: BTreeMap<ShapeKey, usize> = lw.reps.iter().map(|(k, st)| (*k, class_of(st, s))).collect();
    let frames = frames(&lw, s)?;
    let (room, t) = (lw.room, std::time::Instant::now());
    let per = crate::par::Pool::new(s.threads()).map(frames.len(), |i| {
        let f = &frames[i];
        let c = cone(f.graph, &f.roots, room);
        let (mut out, mut ends) = (Vec::new(), Ends::default());
        let Some(mut cells) = at.get(&f.node.0).cloned() else { return Ok((out, ends)) };
        // The player's own range: outside it no cell is reached.
        let held = f.xy.map(|c| match cells[&c] {
            Val::Num(iv) => A::floor_hull(iv),
            Val::Bool(_) => (0, -1),
        });
        let inside = |x: i32, y: i32| [x, y].iter().zip(&held).all(|(v, (lo, hi))| (*lo..=*hi).contains(&(*v as i64)));
        for (y, x) in (0..px * px).map(|k| (f.node.1.iy as i32 * px + k / px, f.node.1.ix as i32 * px + k % px)).filter(|(y, x)| inside(*x, *y)) {
            for (c, v) in f.xy.iter().zip([x, y]) {
                cells.insert(*c, Val::exact_num(A::from_i16(v as i16)));
            }
            let vals = eval(&c.graph, &cells, Lanes::Over, Some(room));
            let int = |n: NodeId| match vals[n as usize] {
                Val::Num(i) => A::floor_hull(i),
                _ => (i64::MIN, i64::MAX),
            };
            let mut m = Move::default();
            for ((r, &k), to) in c.outs.iter().zip(&f.class).zip(&f.to) {
                if vals[r[0] as usize] == Val::Bool(Some(false)) {
                    continue;
                }
                if vals[r[1] as usize] != Val::Bool(Some(false)) {
                    let e = crate::transpile::why::Explain { g: &c.graph, vals: Some(&vals) };
                    if let Some(d) = e.disjuncts(r[1]).into_iter().find(|d| !never(&c.graph, &vals, *d)) {
                        ends.n += 1;
                        if ends.why.is_empty() {
                            ends.why.push(format!("({x}, {y}): {}", e.tree(d, 8)));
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
                    let b = m.to.entry(*to).or_insert([x0, x1, y0, y1]);
                    *b = [b[0].min(x0), b[1].max(x1), b[2].min(y0), b[3].max(y1)];
                }
            }
            out.push(((x, y), m));
        }
        Ok((out, ends))
    })?;
    let mut ends = Ends::default();
    let mut reach: Reach = Vec::new();
    for (f, (cells, e)) in frames.iter().zip(per) {
        ends.n += e.n;
        ends.why.extend(e.why);
        reach.push((f.node, cells));
    }
    let times = format!("walk {t_walk:.1} s, ranges {t_ranges:.2} s, reach {:.2} s ({} frames, {} workers)", t.elapsed().as_secs_f64(), reach.len(), s.threads());
    Ok(Level1 { reach, class, ends, times })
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
/// (`Ends`) or the table is otherwise unproven.
fn build(s: &Settings) -> Result<CostToGo> {
    let run = crate::settings::Run::new(s, crate::abstraction::Level::EXACT);
    let l = crate::with_arith!(s.arith, N => reach::<N>(&run))?;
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
    Ok(CostToGo { d, start_d: start })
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

/// THE LEVEL -1 TABLE of the start room, the one builder: built or read
/// from `cache_file` once per process and key, on a big-stack thread;
/// leaked (a process holds 1-2).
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
    if let Some((_, t)) = tables.iter().find(|(k, _)| *k == key) {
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

fn cost_to_go(s: &crate::settings::Settings) -> Result<CostToGo> {
    let (path, key) = cache_file(s)?;
    match CostToGo::load(&path) {
        Ok(Some(t)) => {
            eprintln!("[level -1] table read from {} ({} entries)", path.display(), t.d.len());
            super::events::record(super::events::Event::LevelMinusOneRead);
            return Ok(t);
        }
        Ok(None) => {}
        Err(e) => eprintln!("[level -1] the cached table {} is unreadable ({e:#}): building it", path.display()),
    }
    let t = build(s)?;
    match t.save(&path).and_then(|()| Ok(std::fs::write(path.with_extension("txt"), &key)?)) {
        Ok(()) => eprintln!("[level -1] table cached at {}", path.display()),
        Err(e) => eprintln!("[level -1] could not cache the table at {} ({e:#})", path.display()),
    }
    Ok(t)
}

/// The table cache's format (its names' key; a file's own format is the
/// container's: `storage::file`); bump it when what a file holds changes.
const CACHE_FORMAT: u32 = 3;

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
/// `Settings::cart_key`.
fn cache_file(s: &crate::settings::Settings) -> Result<(PathBuf, String)> {
    use std::hash::{Hash, Hasher};
    let dir = PathBuf::from("/var/tmp/celeste-l1-cache");
    let sources = crate::compiled::cache::SOURCES;
    let lua = crate::trace::cart::sources(s)?;
    // Not threads, the filter's horizon or diagnostics.
    let env = s.cart_key();
    let room = s.room;
    // Two 64-bit SipHashes under different prefixes: a 128-bit name.
    let half = |salt: u8| {
        let mut h = std::collections::hash_map::DefaultHasher::new();
        (salt, CACHE_FORMAT, sources, cfg!(debug_assertions), &lua, &env, room).hash(&mut h);
        h.finish()
    };
    let name = format!("{:016x}{:016x}", half(1), half(2));
    let key = format!("level -1 table cache, format {CACHE_FORMAT}\nroom {room:?}\nsources {sources}, debug assertions {}\nsettings {env}\n", cfg!(debug_assertions));
    Ok((dir.join(format!("room{}_{}_{name}.bin", room.0, room.1)), key))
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


/// A KNOWN SOLUTION against the table (`rewrite l1 check`): `inputs`
/// replayed (`search::replay`: every `rnd` leaf, the run's seeds), every
/// state checked, and one on a lineage that exits that the table calls too
/// late for the exit `horizon` (a FRAME) makes the table UNSOUND: an error.
/// The replay, the table's d and the forward's filter count search STEPS
/// (two a frame under `--split-frame`: `settings::Clock`), so the horizon
/// is judged in steps, as the forward's filter judges it
/// (`Settings::minus_one`). The report, a line per step.
pub fn check_route<N: crate::search::rem::Rem>(inputs: &[u8], horizon: u32, s: &crate::settings::Settings) -> Result<String> {
    use crate::storage::cells::{block_cells, cell_xy};
    use std::fmt::Write as _;
    let mut rep = String::new();
    let table = table(s)?;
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
        let t = CostToGo { d: d.clone(), start_d: 49 };
        assert_eq!(t.fingerprint(), 0x8475_2014_f2ed_1e20);
        assert_ne!(CostToGo { d, start_d: 48 }.fingerprint(), t.fingerprint(), "the start's d counts");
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

    /// A PLATFORM ROOM IS REFUSED, loudly: a carry reads `x - last`, and
    /// nothing here knows that `last` is `x` (room (1,2)).
    #[test]
    #[ignore = "pre-merge, ./check.sh all runs it: room (1,2)'s walk and its reach, ~40 CPU-s"]
    fn a_platform_room_is_refused() {
        let s = crate::settings::Settings { room: (1, 2), loading_jank: Some(3), ..Default::default() };
        let e = table(&s).map(|_| ()).expect_err("room (1,2)");
        assert!(format!("{e:#}").contains("model may end"), "{e:#}");
    }

}
