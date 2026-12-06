//! WHAT A SEARCH TRIED, as two pictures over the room per game frame: the
//! pixels the player can be at by then, and those it can be at and still
//! finish in the record time. From a finished search's trees and marks record:
//! no row decoded, no engine built.

use anyhow::{Context, Result};
use serde::Serialize;
use std::path::Path;

use super::marks::{each_marked, scan_marks, CellRows, MarkedSet, MarksMap};
use crate::search::result::{marks_path, Marks, SearchResult};
use crate::settings::Clock;
use crate::storage::cells::{cell, cell_xy, NO_CELL_SLOT, SLOTS};
use crate::storage::layer::{bits, last_frame, Tree};

/// The screen's side, pixels; a player is at its sprite's middle.
const SIDE: usize = 128;
const MIDDLE: i32 = 4;

/// A room's `heat.json`. Frames count from the room's load, as the replay's.
#[derive(Serialize)]
pub(super) struct Heat {
    /// `super::map`.
    map: String,
    /// The frame the record run leaves the room on.
    pub(super) frames: u32,
    /// Per pixel, row by row: the first frame a player can be there (two hex
    /// digits; `00`: never).
    reached: String,
    /// Where a run as fast as the record can be: x, y, its first and last
    /// frame (two hex digits each).
    on_pace: String,
    /// Per frame: the situations met so far, and those on pace.
    met: Vec<u64>,
    left: Vec<u64>,
}

/// One tree's, or one of its storage regions': per pixel the first frame,
/// per frame its new states and the change in the marked ones, the marked
/// states' spans `(pixel, from, to)`.
struct Layers {
    first: Vec<(usize, u32)>,
    new: Vec<u64>,
    marked: Vec<i64>,
    spans: Vec<(usize, u32, u32)>,
}

impl Layers {
    fn tidy(&mut self) {
        self.first.sort_unstable();
        self.first.dedup_by_key(|p| p.0);
        self.spans.sort_unstable();
        // Spans of one pixel that touch are one.
        self.spans.dedup_by(|b, a| a.0 == b.0 && b.1 <= a.2 + 1 && { a.2 = a.2.max(b.2); true });
    }
}

/// The states of the tree in `dir` (and, of `marks`, the marked ones), whole
/// frames only, the won ones (in the next room) left out.
fn read<N: crate::search::rem::Rem>(dir: &Path, clock: Clock, steps: u32, marks: Option<&MarkedSet>, threads: usize) -> Result<Layers> {
    // (A tree grown for a later horizon goes on past this search's.)
    let last = last_frame(dir).with_context(|| format!("{}: no frames", dir.display()))?;
    let tree = Tree::<N>::open(dir, last.min(steps))?;
    let frames = clock.frame_of(steps) as usize;
    let mut regions: std::collections::BTreeMap<u32, (u64, Vec<(usize, usize)>)> = Default::default();
    for (f, file) in tree.frames.iter().enumerate().filter(|(f, _)| clock.boundary(*f as u32)) {
        for (bi, r) in file.iter().flat_map(|x| x.header.regions.iter().enumerate()).filter(|(_, r)| r.region % SLOTS != NO_CELL_SLOT) {
            let e = regions.entry(r.region).or_default();
            e.0 += u64::from(r.states);
            e.1.push((f, bi));
        }
    }
    let empty = || Layers { first: Vec::new(), new: vec![0; frames + 1], marked: vec![0; frames + 2], spans: Vec::new() };
    let mut regions: Vec<_> = regions.into_iter().collect();
    let parts = crate::par::Pool::new(threads).map_mut(&mut regions, |r| r.1 .0, |_, (region, (_, blocks))| {
        let (slot, mut out) = (*region % SLOTS, empty());
        let pixel = |local: u32| -> Option<usize> {
            let (x, y) = cell_xy(cell(slot, local))?;
            let (x, y) = (usize::try_from(x + MIDDLE).ok()?, usize::try_from(y + MIDDLE).ok()?);
            (x < SIDE && y < SIDE).then_some(y * SIDE + x)
        };
        let rows = marks.map(|m| Ok::<_, anyhow::Error>(CellRows::of(m, tree.shape_of(*region)?, slot, u64::MAX))).transpose()?;
        for &(step, bi) in blocks.iter() {
            let file = tree.frames[step].as_ref().expect("a frame with a region block");
            let mut e = file.region(bi)?;
            file.release_region(bi)?;
            for &(i, won) in &e.wins {
                e.masks[i as usize] &= !won;
            }
            let f = clock.frame_of(step as u32);
            let held = e.masks.iter().fold(0, |a, m| a | m);
            out.first.extend(bits(held).filter_map(|l| Some((pixel(l)?, f))));
            out.new[f as usize] += e.masks.iter().map(|m| u64::from(m.count_ones())).sum::<u64>();
            if let (Some(m), Some(rows)) = (marks, &rows) {
                each_marked(&m.m, rows, &e.keys, &e.masks, |l, row| {
                    let to = (steps - m.m.dist(row)) / clock.per_frame;
                    out.marked[f as usize] += 1;
                    out.marked[to as usize + 1] -= 1;
                    out.spans.extend(pixel(l as u32).map(|p| (p, f, to)));
                });
            }
            out.tidy();
        }
        if let (Some(m), Some(rows)) = (marks, &rows) {
            rows.release(&m.m)?;
        }
        Ok(out)
    })?;
    let mut all = empty();
    for p in parts {
        all.first.extend(p.first);
        all.spans.extend(p.spans);
        all.new.iter_mut().zip(p.new).for_each(|(a, b)| *a += b);
        all.marked.iter_mut().zip(p.marked).for_each(|(a, b)| *a += b);
    }
    all.tidy();
    Ok(all)
}

/// The running sums of `xs`.
fn sums(xs: impl IntoIterator<Item = i64>) -> Vec<u64> {
    let mut at = 0;
    xs.into_iter().map(|x| { at += x; at as u64 }).collect()
}

/// The heat of the search in `dir`, whose horizon is its optimum: what is
/// met is its first level's (the widest), what is on pace its last level's.
pub(super) fn heat(dir: &Path, res: &SearchResult, threads: usize) -> Result<Heat> {
    anyhow::ensure!(res.optimal == Some(res.horizon), "{}: searched to frame {}, its optimum {:?}: what is on pace is the record's only where they are one (search again with --frames OPTIMUM --ceiling)", dir.display(), res.horizon, res.optimal);
    let clock = Clock { per_frame: res.steps_per_frame };
    let steps = clock.steps(res.horizon);
    let (first, last) = (res.levels.first().context("a level")?, res.levels.last().context("a level")?);
    anyhow::ensure!(res.marks.as_ref() == Some(&last.dir), "{}: no marks record of its last level", dir.display());
    let tree = dir.join(&last.dir);
    let arith = crate::settings::recorded_arith(&tree)?;
    let path = marks_path(dir, Marks::Arc);
    let (marks, _) = scan_marks(MarksMap::open(&path, arith)?, &path, threads)?;
    let read = |dir: &Path, marks: Option<&MarkedSet>| crate::with_arith!(arith, N => read::<N>(dir, clock, steps, marks, threads));
    let paced = read(&tree, Some(&marks))?;
    let wide = if first.dir == last.dir { None } else { Some(read(&dir.join(&first.dir), None)?) };
    let wide = wide.as_ref().unwrap_or(&paced);
    let mut reached = vec![0u8; SIDE * SIDE];
    for &(p, f) in &wide.first {
        reached[p] = u8::try_from(f).context("a room of 256 frames")?;
    }
    Ok(Heat {
        map: super::map(),
        frames: res.horizon,
        reached: reached.iter().map(|f| format!("{f:02x}")).collect(),
        on_pace: paced.spans.iter().map(|&(p, a, b)| format!("{:02x}{:02x}{a:02x}{b:02x}", p % SIDE, p / SIDE)).collect(),
        met: sums(wide.new.iter().map(|&n| n as i64)),
        left: sums(paced.marked[..paced.new.len()].iter().copied()),
    })
}
