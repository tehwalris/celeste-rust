//! WHAT A SEARCH TRIED, as three pictures over the room per game frame: how
//! many states each pixel has that the search first met then, that could
//! still finish in the record time as far as whole pixels tell (the
//! remainder left out), and that really can (the remainder exact). From a
//! finished search's trees and marks record: no row decoded, no engine built.

use anyhow::{Context, Result};
use serde::Serialize;
use std::io::Write;
use std::path::Path;

use super::marks::{each_marked, scan_marks, CellRows, MarkedSet, MarksMap};
use crate::search::arcs::{Act, Circle, Seg, Transfer};
use crate::search::backward::{backward, Seeds, BLOCK};
use crate::search::rem::Rem;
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
    /// Per frame: the situations met so far, those that could roughly still
    /// make it, those that really can.
    met: Vec<u64>,
    maybe: Vec<u64>,
    left: Vec<u64>,
}

/// The pixel of a cell (`SIDE * SIDE`: off the screen).
fn pixel(cell: u32) -> usize {
    let on = |v: i32| usize::try_from(v + MIDDLE).ok().filter(|&v| v < SIDE);
    cell_xy(cell).and_then(|(x, y)| Some(on(y)? * SIDE + on(x)?)).unwrap_or(SIDE * SIDE)
}

/// A number per frame and pixel (and off the screen).
struct Grid(Vec<i64>);

impl Grid {
    const FRAME: usize = SIDE * SIDE + 1;

    fn new(frames: usize) -> Self {
        // (A span ends on the frame after its last.)
        Grid(vec![0; (frames + 2) * Self::FRAME])
    }

    /// `n` states at pixel `p` from frame `from` to `to`, as differences.
    fn span(&mut self, p: usize, from: u32, to: u32, n: i64) {
        self.0[from as usize * Self::FRAME + p] += n;
        self.0[(to as usize + 1) * Self::FRAME + p] -= n;
    }

    /// The running sums, frame by frame.
    fn summed(mut self) -> Self {
        for i in Self::FRAME..self.0.len() {
            self.0[i] += self.0[i - Self::FRAME];
        }
        self
    }

    /// Per frame, all pixels' sum.
    fn totals(&self, frames: usize) -> Vec<u64> {
        self.0.chunks(Self::FRAME).take(frames + 1).map(|f| f.iter().sum::<i64>() as u64).collect()
    }

    /// Per pixel and frame the number's bit length, four bits each (15: or
    /// longer), the first one low.
    fn packed(&self, frames: usize, out: &mut Vec<u8>) {
        let bits = |p: usize, f: usize| (64 - self.0[f * Self::FRAME + p].leading_zeros()).min(15) as u8;
        let all: Vec<u8> = (0..SIDE * SIDE).flat_map(|p| (0..=frames).map(move |f| bits(p, f))).collect();
        out.extend(all.chunks(2).map(|c| c[0] | c.get(1).unwrap_or(&0) << 4));
    }
}

/// The states of the tree in `dir` by the frame it first met them (and, of
/// `marks`, the marked ones by the frames they are), whole frames only, the
/// won ones (in the next room) left out.
fn read<N: Rem>(dir: &Path, clock: Clock, steps: u32, marks: Option<&MarkedSet>, threads: usize) -> Result<(Grid, Grid)> {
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
    let mut regions: Vec<_> = regions.into_iter().collect();
    // Per region its states `(pixel, frame, how many)`, and its marked ones
    // `(pixel, from, to)`.
    let parts = crate::par::Pool::new(threads).map_mut(&mut regions, |r| r.1 .0, |_, (region, (_, blocks))| {
        let slot = *region % SLOTS;
        let (mut new, mut spans) = (Vec::new(), Vec::new());
        let rows = marks.map(|m| Ok::<_, anyhow::Error>(CellRows::of(m, tree.shape_of(*region)?, slot, u64::MAX))).transpose()?;
        for &(step, bi) in blocks.iter() {
            let file = tree.frames[step].as_ref().expect("a frame with a region block");
            let mut e = file.region(bi)?;
            file.release_region(bi)?;
            for &(i, won) in &e.wins {
                e.masks[i as usize] &= !won;
            }
            let f = clock.frame_of(step as u32);
            let mut at = [0i64; 64];
            e.masks.iter().for_each(|&m| bits(m).for_each(|l| at[l as usize] += 1));
            new.extend((0..64).filter(|&l| at[l as usize] > 0).map(|l| (pixel(cell(slot, l)), f, at[l as usize])));
            if let (Some(m), Some(rows)) = (marks, &rows) {
                each_marked(&m.m, rows, &e.keys, &e.masks, |l, row| spans.push((pixel(cell(slot, l as u32)), f, (steps - m.m.dist(row)) / clock.per_frame)));
            }
        }
        if let (Some(m), Some(rows)) = (marks, &rows) {
            rows.release(&m.m)?;
        }
        Ok((new, spans))
    })?;
    let (mut met, mut left) = (Grid::new(frames), Grid::new(frames));
    for (new, spans) in parts {
        new.into_iter().for_each(|(p, f, n)| met.0[f as usize * Grid::FRAME + p] += n);
        spans.into_iter().for_each(|(p, a, b)| left.span(p, a, b, 1));
    }
    Ok((met, left.summed()))
}

/// The states of the tree in `dir` that win by step `steps` WHATEVER their
/// remainder: the backward over its edges, each taken by every remainder.
fn roughly<N: Rem>(dir: &Path, clock: Clock, steps: u32, threads: usize) -> Result<Grid> {
    let seeds = Seeds::<N>::load(dir, steps)?;
    // Every set is the whole circle or empty, and a constant pulls the whole
    // to the whole.
    let any = Transfer { guard: Seg { lo: Default::default(), hi: N::C::SIZE }, act: Act::Const(Default::default()) };
    let scratch = dir.join("roughly-scratch");
    let w = backward(&seeds.store, &vec![(any, any); seeds.pairs.len()], &seeds.wins, steps, threads, Some(&scratch))?;
    let wins = seeds.win_ids();
    let mut grid = Grid::new(clock.frame_of(steps) as usize);
    for n in w.nodes_from(0, w.len().next_multiple_of(BLOCK)) {
        // A mid-frame state is on no whole frame; a won one is in the next room.
        if clock.boundary(n.layer) && wins.binary_search(&n.id).is_err() {
            grid.span(pixel(n.id.cell()), clock.frame_of(n.layer), n.last() / clock.per_frame, 1);
        }
    }
    drop(w);
    if scratch.exists() {
        std::fs::remove_dir_all(&scratch)?;
    }
    Ok(grid.summed())
}

/// The heat of the search in `dir`, whose horizon is its optimum, and its
/// pictures (the three `Grid::packed`, gzipped): what is met and roughly
/// possible is its first level's (the widest), what is on pace its last's.
pub(super) fn heat(dir: &Path, res: &SearchResult, threads: usize) -> Result<(Heat, Vec<u8>)> {
    anyhow::ensure!(res.optimal == Some(res.horizon), "{}: searched to frame {}, its optimum {:?}: what is on pace is the record's only where they are one (search again with --frames OPTIMUM --ceiling)", dir.display(), res.horizon, res.optimal);
    let clock = Clock { per_frame: res.steps_per_frame };
    let (steps, frames) = (clock.steps(res.horizon), res.horizon as usize);
    let (first, last) = (res.levels.first().context("a level")?, res.levels.last().context("a level")?);
    anyhow::ensure!(res.marks.as_ref() == Some(&last.dir), "{}: no marks record of its last level", dir.display());
    let (wide, tree) = (dir.join(&first.dir), dir.join(&last.dir));
    let arith = crate::settings::recorded_arith(&tree)?;
    let path = marks_path(dir, Marks::Arc);
    let (marks, _) = scan_marks(MarksMap::open(&path, arith)?, &path, threads)?;
    let (met, maybe, left) = crate::with_arith!(arith, N => {
        let (mut met, left) = read::<N>(&tree, clock, steps, Some(&marks), threads)?;
        if wide != tree {
            met = read::<N>(&wide, clock, steps, None, threads)?.0;
        }
        (met, roughly::<N>(&wide, clock, steps, threads)?, left)
    });
    let mut field = Vec::new();
    [&met, &maybe, &left].iter().for_each(|g| g.packed(frames, &mut field));
    let mut gz = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::best());
    gz.write_all(&field)?;
    let heat = Heat { map: super::map(), frames: res.horizon, met: met.summed().totals(frames), maybe: maybe.totals(frames), left: left.totals(frames) };
    Ok((heat, gz.finish()?))
}
