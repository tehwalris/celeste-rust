//! LEVEL -1 FROM THE TRACED FRAMES AS THEY ARE (prototype, branch
//! `l1-simple`; `--level-minus-one H,0` selects it): a lower bound on the
//! frames to a win from each (shape, player cell). The walk traces every
//! (shape, region) frame the kernels are built from (`LatticeWalk::frames`);
//! its graph, before the lowering duplicates it, is evaluated
//! (`transpile::eval`, nothing forked) over every state at once:
//!
//! - THE RANGES: per shape, the hull of what each input can hold, from the
//!   start state up through every frame to a fixpoint (`ranges`);
//! - THE REACH: per (shape, player cell), that cell exact and every other
//!   input at its range: per successor shape the hull of the cells one frame
//!   can put the player in, whether it can win or die (`reach`);
//! - THE DISTANCE: breadth first from the wins over those hulls (`distances`).
//!
//! The lanes are CONCRETE states: a number, not a set (`cone`). An outcome
//! whose model may end (a loop past its unrolling, a raise) is a refusal
//! unless a case split on the values it reads rules it out (`never`). What
//! is ASSUMED, as today's table assumes it: a death costs the respawn, the
//! frames and cell of the start's own (`respawn`). Refused today: the
//! platform rooms, where a carry reads `x - last` and the ranges do not know
//! that `last` is `x`.

use std::collections::{BTreeMap, HashMap};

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

/// `roots` per outcome, read on CONCRETE lanes: a number, not a set, so every
/// fork covers it and every condition is known; an overflow is the console's
/// (the evaluation covers it).
fn cone<A: GraphArith>(g: &Graph<A>, roots: &[Vec<NodeId>], room: &celeste_core::room::Room) -> Cone<A> {
    let need = g.reachable(&roots.concat());
    let mut lanes = g.like();
    let first = g.rebuild_into(Some(&need), &mut lanes, |_, n, args, out| match n.op {
        Op::Known | Op::ForkOk(..) | Op::NoWrap => Some(out.leaf(Op::ConstBool(true))),
        Op::Lo | Op::Hi if !matches!(out.get(args[0]).op, Op::Const(..)) => Some(args[0]),
        // The width a full-period phase owes (`Stored::FullPeriod`): the forward's rows', not a lane's.
        Op::Sub if matches!((&g.get(n.args[0]).op, &g.get(n.args[1]).op), (Op::Hi, Op::Lo)) && g.get(n.args[0]).args == g.get(n.args[1]).args => {
            let p = A::lit(A::from_fixed_raw(celeste_engine::widening::BALLOON_PERIOD_RAW));
            Some(out.leaf(Op::Const(p, p)))
        }
        // A remainder, `(x - 1/2) - flr(x)`: in [-1/2, 1/2) (16.16 exactly).
        Op::Sub => {
            let (a, b) = (out.get(args[0]), out.get(args[1]));
            let rem = a.op == Op::Sub && b.op == Op::Flr && a.args[0] == b.args[0] && out.point(a.args[1]) == Some(A::from_fixed_raw(0x8000));
            rem.then(|| {
                let (lo, hi) = celeste_engine::widening::range::<A>(celeste_engine::widening::REM.0, celeste_engine::widening::REM.1);
                let r = out.fold(Op::Sub, args.to_vec());
                out.fold(Op::Restrict(A::lit(lo), A::lit(hi)), vec![r])
            })
        }
        _ => None,
    });
    let map = |outs: &[Vec<NodeId>], m: &[NodeId]| -> Vec<Vec<NodeId>> { outs.iter().map(|r| r.iter().map(|n| m[*n as usize]).collect()).collect() };
    let mid = map(roots, &first);
    let (graph, second) = fold(&lanes, &mid.concat(), Some(room));
    Cone { outs: map(&mid, &second), graph }
}

/// Is condition `n`, undecided over the lanes, false on each? By cases on
/// the values it reads (a tile loop's `flr(x/8) + 3 <= (x+5)/8` on the moved `x`):
/// false on every unit interval of each one's hull.
fn never<A: GraphArith>(g: &Graph<A>, vals: &[Val<A>], n: NodeId) -> bool {
    if vals[n as usize] == Val::Bool(Some(false)) {
        return true;
    }
    // `n` down to the values it is made of, each a cell.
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
pub type Ranges<A> = BTreeMap<ShapeKey, HashMap<u32, Val<A>>>;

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
pub fn ranges<A: GraphArith>(lw: &LatticeWalk<A>, threads: usize) -> Result<Ranges<A>> {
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
            eprintln!("[l1 box] ranges: {} rounds", round + 1);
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
pub struct Move {
    pub exit: bool,
    pub dead: [bool; 2],
    pub to: BTreeMap<ShapeKey, [i64; 4]>,
}

/// THE REACH (the module doc): per (shape, region) with a player, per cell.
pub type Reach = Vec<((ShapeKey, Region), Vec<((i32, i32), Move)>)>;

/// An outcome's error on a concrete lane that the ranges do not rule out (the
/// model ends: a loop past its unrolling, a raise), counted with an example.
#[derive(Default)]
pub struct Ends {
    pub n: u64,
    pub why: Vec<String>,
}

pub struct Level1 {
    pub reach: Reach,
    pub class: BTreeMap<ShapeKey, usize>,
    pub ends: Ends,
    pub times: String,
}

/// A frame with a player: its x and y input cells, its outcomes' class and
/// roots (live, error, room x, room y, the player's x, y if there is one).
pub struct Frame<'a, A: GraphArith> {
    pub node: (ShapeKey, Region),
    pub graph: &'a Graph<A>,
    pub xy: [u32; 2],
    pub class: Vec<usize>,
    pub to: Vec<ShapeKey>,
    pub roots: Vec<Vec<NodeId>>,
}

pub fn frames<'a, A: GraphArith>(lw: &'a LatticeWalk<A>, s: &Settings) -> Result<Vec<Frame<'a, A>>> {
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

pub fn reach<A: GraphArith>(run: &crate::settings::Run) -> Result<Level1> {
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
pub const LO: i64 = -16;
pub const SIDE: i64 = 160;

pub fn at(x: i64, y: i64) -> usize {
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
pub fn distances(l: &Level1, (spawn, home): (u32, (i32, i32))) -> BTreeMap<ShapeKey, Vec<u32>> {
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

/// The forward's table: every traced (shape with a player, cell). `strict`:
/// an error where a frame's model may end (`Ends`), nothing is assumed.
pub fn cost_to_go(s: &Settings, strict: bool) -> Result<super::level_minus_one::CostToGo> {
    let run = crate::settings::Run::new(s, crate::abstraction::Level::EXACT);
    let l = crate::with_arith!(s.arith, N => reach::<N>(&run))?;
    let (spawn, home) = crate::with_arith!(s.arith, N => respawn::<N>(s))?;
    let ds = distances(&l, (spawn, home));
    let mut d = rustc_hash::FxHashMap::default();
    for ((shape, _), cells) in &l.reach {
        for ((x, y), _) in cells {
            // A cell that wins is never too late (a row may be judged before its win is seen).
            let wins = crate::frame::win_rect(s).is_some_and(|(xl, xh, yl, yh)| (xl..=xh).contains(&(*x as i16)) && (yl..=yh).contains(&(*y as i16)));
            d.insert((*shape, *x as i16, *y as i16), if wins { 0 } else { ds[shape][at(*x as i64, *y as i64)] });
        }
    }
    let start = ds.iter().filter(|(k, _)| !s.category.hundred() || l.class[k] == 0).map(|(_, d)| d[at(home.0 as i64, home.1 as i64)]).min().unwrap_or(u32::MAX).saturating_add(spawn);
    eprintln!("[l1 box] {}; the player after {spawn} frames at {home:?}; {} entries, start d {start}; the model may end on {} outcomes{}", l.times, d.len(), l.ends.n, l.ends.why.iter().step_by(l.ends.why.len() / 5 + 1).map(|w| format!("\n    {w}")).collect::<String>());
    if strict {
        ensure!(l.ends.n == 0, "level -1: a traced frame may leave the model on {} outcomes, e.g. {}", l.ends.n, l.ends.why[0]);
    }
    Ok(super::level_minus_one::CostToGo::of(d, start))
}

#[cfg(test)]
mod tests {
    /// ROOM (1,0)'s TABLE IS PROVEN and admits the known 99: every frame's
    /// model stays whole (`cost_to_go` is strict), the start's d is today's
    /// 44, and no state of the route is too late at f99 - while at f98, a
    /// horizon the route cannot meet, one is (the check is live).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s walk and the table, ~40 CPU-s"]
    fn room_10_table_is_proven_and_admits_its_known_route() {
        let s = crate::settings::Settings::default();
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = super::super::level_minus_one::check_route::<celeste_core::arith::Fixed>(&inputs, 99, 0, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("start d 44,"), "{rep}");
        let e = super::super::level_minus_one::check_route::<celeste_core::arith::Fixed>(&inputs, 98, 0, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }
}
