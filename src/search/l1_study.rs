//! STUDY (branch `l1-simple`): `l1_box`'s reach and distances measured: how
//! far one frame moves the player, against today's tables, and whether the
//! player is ever in a wall.

use std::collections::{BTreeMap, HashMap};

use anyhow::{anyhow, bail, Result};

use super::l1_box::{at, cost_to_go, frames, ranges, reach, LO, SIDE};
use super::level_minus_one::CostToGo;
use crate::settings::{Run, Settings};
use crate::trace::walk::{room_constant_lattice, Walk};
use crate::transpile::eval::{eval, fold, Lanes, Val};
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{Cut, NodeId, Op, Ty};
use celeste_core::room::Room;

fn big_stack<T: Send + 'static>(f: impl FnOnce() -> Result<T> + Send + 'static) -> Result<T> {
    std::thread::Builder::new().stack_size(256 << 20).spawn(f)?.join().map_err(|_| anyhow!("the study panicked"))?
}

/// The player's hitbox at `(x, y)` over a fixed solid tile.
fn solid(room: &Room, x: i32, y: i32) -> bool {
    room.flag_at(x as i16 + 1, y as i16 + 3, 6, 5, 0).unwrap_or(true)
}

/// A cell the player can be at a frame's end: on the screen, in no wall.
fn real(room: &Room, x: i32, y: i32) -> bool {
    (-1..=121).contains(&x) && (-4..=128).contains(&y) && !solid(room, x, y)
}

/// How far one frame moves the player from the real cells.
pub fn displacements(s: &Settings, level: crate::abstraction::Level) -> Result<String> {
    let run = Run::new(s, level);
    let l = big_stack(move || crate::with_arith!(run.settings.arith, N => reach::<N>(&run)))?;
    let room = Room::of(s.room);
    let mut by: [BTreeMap<i64, (u64, (i32, i32))>; 4] = Default::default();
    let (mut exits, mut deaths, mut n) = (BTreeMap::<i32, u64>::new(), 0u64, 0u64);
    for ((x, y), m) in l.reach.iter().flat_map(|(_, c)| c).filter(|((x, y), _)| real(room, *x, *y)) {
        n += 1;
        deaths += (m.dead != [false; 2]) as u64;
        if m.exit {
            *exits.entry(*y).or_default() += 1;
        }
        for t in m.to.values() {
            for (by, v) in by.iter_mut().zip([t[0] - *x as i64, t[1] - *x as i64, t[2] - *y as i64, t[3] - *y as i64]) {
                by.entry(v).or_insert((0, (*x, *y))).0 += 1;
            }
        }
    }
    let mut rep = format!("{}\n{n} real (shape, cell)s, {deaths} may die, exits from y {:?}; the model may end on {} outcomes\n", l.times, exits.keys().next().zip(exits.keys().last()), l.ends.n);
    for w in l.ends.why.iter().step_by(l.ends.why.len() / 5 + 1) {
        rep += &format!("    {w}\n");
    }
    for (name, by) in ["dx min", "dx max", "dy min", "dy max"].iter().zip(&by) {
        rep += &format!("  {name}: {}\n", by.iter().map(|(v, (n, at))| format!("{v}:{n}@{at:?}")).collect::<Vec<_>>().join(" "));
    }
    Ok(rep)
}

/// IS THE PLAYER EVER IN A WALL? From every real cell, one evaluation per pair
/// of whole `move` amounts (the fork's fragment an input), so a successor is
/// exact: those inside a fixed solid tile.
pub fn walls(s: &Settings, level: crate::abstraction::Level) -> Result<String> {
    let run = Run::new(s, level);
    big_stack(move || crate::with_arith!(run.settings.arith, N => walls_in::<N>(&run)))
}

fn walls_in<A: GraphArith>(run: &Run) -> Result<String> {
    const FORK: u32 = 1 << 24;
    let s = &*run.settings;
    let lw = room_constant_lattice::<A>(&Walk { run, only: None })?;
    let held = ranges(&lw, s.threads())?;
    let fs = frames(&lw, s)?;
    let frozen: Vec<Option<u32>> = fs
        .iter()
        .map(|f| {
            let w = &lw.frames[&(f.node.0, Some(f.node.1))].frame;
            w.iface.slots.iter().position(|p| *p == vec![crate::trace::iface::key("freeze")]).map(|i| w.in_cells[i])
        })
        .collect();
    let (room, px, t) = (lw.room, s.region_grid().map_or(16, |g| g.px), std::time::Instant::now());
    let per = crate::par::Pool::new(s.threads()).map(fs.len(), |i| {
        let f = &fs[i];
        let (mut evals, mut widest, mut bad, mut why) = (0u64, 0i64, 0u64, None);
        let Some(mut cells) = held.get(&f.node.0).cloned() else { return Ok((evals, widest, bad, why)) };
        let need = f.graph.reachable(&f.roots.concat());
        let mut g = f.graph.like();
        let mut forks: Vec<(u32, Cut, NodeId)> = Vec::new();
        let mut kinds: Vec<u32> = Vec::new();
        let map = f.graph.rebuild_into(Some(&need), &mut g, |i, n, args, out| match n.op {
            Op::Known | Op::ForkOk(..) | Op::NoWrap => Some(out.leaf(Op::ConstBool(true))),
            Op::Fork(cut, k) if !f.graph.is_literal_fork(i) => {
                let c = FORK + k as u32;
                if !forks.iter().any(|f| f.0 == c) {
                    forks.push((c, cut, args[0]));
                    kinds.push(c);
                }
                out.set_cell_kind(c, Ty::Ival);
                Some(out.leaf(Op::Cell(c)))
            }
            _ => None,
        });
        let roots: Vec<NodeId> = f.roots.concat().iter().map(|n| map[*n as usize]).chain(forks.iter().map(|f| f.2)).collect();
        let (g, m) = fold(&g, &roots, Some(room));
        let mut at = roots.iter().map(|n| m[*n as usize]);
        let outs: Vec<Vec<NodeId>> = f.roots.iter().map(|r| at.by_ref().take(r.len()).collect()).collect();
        let forks: Vec<(u32, Cut, NodeId)> = forks.into_iter().zip(at).map(|((c, cut, _), n)| (c, cut, n)).collect();
        // A frozen frame moves nothing: the others.
        if let Some(c) = frozen[i] {
            cells.insert(c, Val::exact_num(A::from_i16(0)));
        }
        for (y, x) in (0..px * px).map(|k| (f.node.1.iy as i32 * px + k / px, f.node.1.ix as i32 * px + k % px)).filter(|(y, x)| real(room, *x, *y)) {
            for (c, v) in f.xy.iter().zip([x, y]) {
                cells.insert(*c, Val::exact_num(A::from_i16(v as i16)));
            }
            for (c, ..) in &forks {
                cells.insert(*c, Val::Num(A::unknown()));
            }
            // The fragments of each fork's operand, those before it split.
            let mut cases = vec![cells.clone()];
            for (c, cut, n) in &forks {
                let mut next = Vec::new();
                for cells in cases {
                    let Val::Num(iv) = eval(&g, &cells, Lanes::Over, Some(room))[*n as usize] else { bail!("a fork of no number") };
                    let spans = A::cells(*cut, iv);
                    anyhow::ensure!(spans < 64, "shape {:#x} at ({x}, {y}): a fork over {spans} cells", f.node.0);
                    for k in 0..=spans {
                        let mut cells = cells.clone();
                        cells.insert(*c, Val::Num(A::fragment(*cut, iv, k as u8, true)?));
                        next.push(cells);
                    }
                }
                cases = next;
            }
            for cells in cases {
                evals += 1;
                let vals = eval(&g, &cells, Lanes::Over, Some(room));
                let int = |n: NodeId| match vals[n as usize] {
                    Val::Num(i) => A::floor_hull(i),
                    _ => (i64::MIN, i64::MAX),
                };
                for r in outs.iter().filter(|r| r.len() == 6 && vals[r[0] as usize] != Val::Bool(Some(false)) && int(r[2]) == (s.room.0 as i64, s.room.0 as i64) && int(r[3]) == (s.room.1 as i64, s.room.1 as i64)) {
                    let ((x0, x1), (y0, y1)) = (int(r[4]), int(r[5]));
                    widest = widest.max((x1 - x0).saturating_add(1).saturating_mul((y1 - y0).saturating_add(1)));
                    let hit = (x0.max(LO)..=x1.min(LO + SIDE - 1)).flat_map(|x| (y0.max(LO)..=y1.min(LO + SIDE - 1)).map(move |y| (x as i32, y as i32))).find(|(x, y)| solid(room, *x, *y));
                    if let Some(hit) = hit {
                        bad += 1;
                        why.get_or_insert_with(|| format!("({x}, {y}) -> {hit:?} in [{x0}, {x1}] x [{y0}, {y1}]"));
                    }
                }
            }
        }
        Ok((evals, widest, bad, why))
    })?;
    let whys: Vec<&String> = per.iter().filter_map(|p| p.3.as_ref()).collect();
    Ok(format!(
        "{} evaluations in {:.1} s ({} workers); the widest successor hull {} cells; {} successors may lie in a wall, in {} of {} frames{}\n",
        per.iter().map(|p| p.0).sum::<u64>(),
        t.elapsed().as_secs_f64(),
        s.threads(),
        per.iter().map(|p| p.1).max().unwrap_or(0),
        per.iter().map(|p| p.2).sum::<u64>(),
        whys.len(),
        fs.len(),
        whys.iter().step_by(whys.len() / 12 + 1).map(|w| format!("\n    {w}")).collect::<String>()
    ))
}

/// Today's table (cached at `path`) against `l1_box`'s.
pub fn against(path: &std::path::Path, s: &Settings) -> Result<String> {
    let s2 = s.clone();
    let mine = big_stack(move || cost_to_go(&s2, false))?;
    let t = CostToGo::load(path)?.ok_or_else(|| anyhow!("no table"))?;
    let room = Room::of(s.room);
    let mine: HashMap<(u64, i16, i16), u32> = mine.entries().into_iter().map(|(s, x, y, d)| ((s, x, y), d)).collect();
    let (mut by, mut missing, mut larger, mut n, mut sum) = (BTreeMap::<u32, (u64, i64, i64, i64)>::new(), 0u64, 0u64, 0u64, 0i64);
    for (sh, x, y, d) in t.entries().into_iter().filter(|e| real(room, e.1 as i32, e.2 as i32) && e.3 != u32::MAX) {
        let Some(&a) = mine.get(&(sh, x, y)) else {
            missing += 1;
            continue;
        };
        let loss = d as i64 - a.min(999) as i64;
        larger += (loss < 0) as u64;
        let e = by.entry(d / 5).or_insert((0, 0, i64::MIN, i64::MAX));
        *e = (e.0 + 1, e.1 + loss, e.2.max(loss), e.3.min(loss));
        n += 1;
        sum += loss;
    }
    let by: Vec<String> = by.iter().map(|(k, (n, s, m, l))| format!("{}-{}: {:.2} ({l}..{m}, {n})", k * 5, k * 5 + 4, *s as f64 / *n as f64)).collect();
    Ok(format!("{n} entries compared (real cells), {missing} not in mine; today's start d {}; mean loss {:.2}; mine larger at {larger}; by today's d: {}\n", t.start_d, sum as f64 / n.max(1) as f64, by.join("; ")))
}

/// Frames to `seeds` (distance 1) when one frame moves the player anywhere
/// within `s` px on each axis, over the cells `free`.
fn bfs(free: &dyn Fn(i64, i64) -> bool, seeds: &[(i64, i64)], s: i64) -> Vec<u32> {
    let mut d = vec![u32::MAX; (SIDE * SIDE) as usize];
    let mut now = seeds.to_vec();
    seeds.iter().for_each(|&(x, y)| d[at(x, y)] = 1);
    for k in 2.. {
        let mut next = Vec::new();
        for (x, y) in now {
            for yy in (y - s).max(LO)..=(y + s).min(LO + SIDE - 1) {
                for xx in (x - s).max(LO)..=(x + s).min(LO + SIDE - 1) {
                    if d[at(xx, yy)] == u32::MAX && free(xx, yy) {
                        d[at(xx, yy)] = k;
                        next.push((xx, yy));
                    }
                }
            }
        }
        if next.is_empty() {
            break;
        }
        now = next;
    }
    d
}

/// Today's table (cached at `path`) against distances that know less: per
/// alternative, how much smaller, by today's d.
pub fn compare(path: &std::path::Path, room: (i16, i16)) -> Result<String> {
    let t = CostToGo::load(path)?.ok_or_else(|| anyhow!("no table"))?;
    let rm = Room::of(room);
    let es: Vec<(i64, i64, u32)> = t.entries().into_iter().filter(|e| real(rm, e.1 as i32, e.2 as i32) && e.3 != u32::MAX).map(|(_, x, y, d)| (x as i64, y as i64, d)).collect();
    let seeds: Vec<(i64, i64)> = es.iter().filter(|e| e.2 == 1).map(|e| (e.0, e.1)).collect::<std::collections::BTreeSet<_>>().into_iter().collect();
    let mut rep = format!("{} entries (real cells), start d {}, exit from y <= {:?}\n", es.len(), t.start_d, seeds.iter().map(|s| s.1).max());
    for s in [6, 7, 11, 14] {
        for (name, d) in [("float", bfs(&|_, _| true, &seeds, s)), ("walls", bfs(&|x, y| !solid(rm, x as i32, y as i32), &seeds, s))] {
            let losses: Vec<(u32, i64)> = es.iter().map(|&(x, y, today)| (today, today as i64 - d[at(x, y)].min(999) as i64)).collect();
            let mut by: BTreeMap<u32, (i64, i64)> = BTreeMap::new();
            for (today, l) in &losses {
                let e = by.entry(today / 5).or_default();
                *e = (e.0 + 1, e.1 + l);
            }
            let by: Vec<String> = by.iter().map(|(k, (n, s))| format!("{}-{}: {:.1}", k * 5, k * 5 + 4, *s as f64 / *n as f64)).collect();
            rep += &format!("  {name} {s} px: mean loss {:.2}, larger than today's at {} (by at most {}); {}\n", losses.iter().map(|l| l.1).sum::<i64>() as f64 / losses.len().max(1) as f64, losses.iter().filter(|l| l.1 < 0).count(), -losses.iter().map(|l| l.1).min().unwrap_or(0).min(0), by.join("; "));
        }
    }
    Ok(rep)
}
