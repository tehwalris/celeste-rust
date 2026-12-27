//! OTHER RUNS AS FAST: of every optimal run the concrete search knows
//! (`search::runs`), a few hundred that pass through as many places as they
//! can, each played on a real PICO-8.

use anyhow::{ensure, Context, Result};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::Serialize;
use std::path::Path;

use super::code::Route;
use crate::search::result::SearchResult;
use crate::search::runs::{optimal, Runs};
use crate::settings::Settings;
use crate::storage::cells::NO_CELL;
use crate::tools::tasdb::{self, Cat};
use crate::tools::{chain, draws, pico8};

/// The states of a frame followed, and the runs kept.
const STATES: usize = 20_000;
const RUNS: usize = 300;

/// A room's `routes.json`.
#[derive(Serialize)]
pub(super) struct Routes {
    /// `super::map`.
    map: String,
    /// How many ways of moving through the room are as fast, all in all,
    /// where that is known exactly.
    ways: Option<String>,
    /// How many runs `code` holds.
    runs: usize,
    /// The `[seeds]` of every run's TAS file (`tasdb::text`), whose inputs
    /// are in `code`.
    seeds: Vec<String>,
    /// What a frame draws around the player (`look`), each once, and the
    /// runs (`Route`), as their code (`code::routes`, base64).
    code: String,
}

impl Routes {
    pub(super) fn new(map: String, ways: Option<String>, seeds: Vec<String>, scenes: &[String], runs: &[Route]) -> Result<Routes> {
        Ok(Routes { map, ways, runs: runs.len(), seeds, code: super::code::base64(&super::code::routes(scenes, runs)?) })
    }
}

/// A frame's player: where its sprite is drawn (x and y, 64 more than they
/// are), which it is and its hair's colour (each mod 16), 1 where it faces
/// left; none drawn: all 0. And the scene: the other calls, less the sky, the
/// tiles and the smoke.
fn look(calls: &str) -> ([u8; 5], String) {
    let (mut player, mut things, mut inside) = ([0i32; 5], Vec::new(), false);
    for c in calls.split(';').skip(1) {
        let nums: Vec<i32> = c[1..].split(',').filter_map(|v| v.parse().ok()).collect();
        match (c.chars().next(), inside) {
            (Some('<' | '>'), _) => inside = c == "<",
            (Some('p'), true) if player[3] == 0 => player[3] = nums[1],
            (Some('s'), true) => player = [nums[1] + 64, nums[2] + 64, nums[0], player[3], *nums.get(3).unwrap_or(&0)],
            (Some('m'), _) | (_, true) => {}
            (Some('s'), _) if (29..=31).contains(&nums[0]) => {}
            _ => things.push(c),
        }
    }
    let [x, y, sprite, hair, flip] = player.map(|v| v.clamp(0, 255) as u8);
    ([x, y, sprite & 15, hair & 15, flip & 1], things.join(";"))
}

/// Seeded pseudo-random numbers (splitmix64): the same runs every time.
struct Dice(u64);

impl Dice {
    fn roll(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let z = (self.0 ^ (self.0 >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        let z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }

    fn unit(&mut self) -> f64 {
        (self.roll() >> 11) as f64 / (1u64 << 53) as f64
    }
}

/// The cells of the run that goes by `choose(frame, state)`: which of its
/// ways; and its inputs.
fn follow(runs: &Runs, mut choose: impl FnMut(usize, usize) -> usize) -> (Vec<u32>, Vec<u8>) {
    let mut at = 0;
    runs.frames.iter().enumerate().map(|(f, stops)| {
        let stop = &stops[at];
        let (byte, to) = stop.ways[choose(f, at)];
        at = to as usize;
        (stop.cell, byte)
    }).unzip()
}

/// The inputs of the run that moves as `cells` and holds the fewest buttons.
fn tidy(runs: &Runs, cells: &[u32]) -> Vec<u8> {
    let mut least: Vec<Vec<(u32, usize)>> = Vec::new();
    for (f, stops) in runs.frames.iter().enumerate().rev() {
        let after = least.last();
        least.push(stops.iter().map(|s| {
            let of = |w: &(u8, u32)| after.map_or(0, |a| a[w.1 as usize].0).saturating_add(w.0.count_ones());
            let (n, way) = s.ways.iter().enumerate().map(|(i, w)| (of(w), i)).min().expect("a way");
            (if s.cell == cells[f] { n } else { u32::MAX }, way)
        }).collect());
    }
    least.reverse();
    follow(runs, |f, at| least[f][at].1).1
}

/// Several paths can move alike: after the states `set` of frame `f` that one
/// way of moving can be in, the next frame's, by the cell it moves to.
fn moves(runs: &Runs, f: usize, set: &[u32]) -> Vec<(u32, Vec<u32>)> {
    let mut to: Vec<(u32, u32)> = set.iter().flat_map(|&s| &runs.frames[f][s as usize].ways).map(|w| (runs.frames[f + 1][w.1 as usize].cell, w.1)).collect();
    to.sort_unstable();
    to.dedup();
    to.chunk_by(|a, b| a.0 == b.0).map(|same| (same[0].0, same.iter().map(|t| t.1).collect())).collect()
}

/// HOW MANY WAYS of moving (the player's pixel, frame by frame) the runs are,
/// exactly. `None`: too many.
fn ways(runs: &Runs) -> Option<u128> {
    let mut at: FxHashMap<Vec<u32>, u128> = FxHashMap::from_iter([(vec![0], 1)]);
    for f in 0..runs.frames.len() - 1 {
        let mut next: FxHashMap<Vec<u32>, u128> = FxHashMap::default();
        for (set, n) in at {
            for (_, to) in moves(runs, f, &set) {
                let e = next.entry(to).or_default();
                *e = e.checked_add(n)?;
            }
        }
        if next.len() > 1 << 20 {
            return None;
        }
        at = next;
    }
    at.values().try_fold(0u128, |a, &b| a.checked_add(b))
}

/// Every way of moving.
fn every(runs: &Runs) -> Vec<Vec<u32>> {
    let mut at = vec![(vec![0], vec![runs.frames[0][0].cell])];
    for f in 0..runs.frames.len() - 1 {
        at = at.into_iter().flat_map(|(set, cells)| moves(runs, f, &set).into_iter().map(move |(c, to)| (to, [&cells[..], &[c]].concat()))).collect();
    }
    at.into_iter().map(|a| a.1).collect()
}

/// Ways of moving through every place some run is at (frame and cell), the
/// ones through the most new places first; then any at random; at most `RUNS`.
fn some(runs: &Runs, dice: &mut Dice) -> Vec<Vec<u32>> {
    let mut new: FxHashSet<(usize, u32)> = runs.frames.iter().enumerate().flat_map(|(f, s)| s.iter().map(move |s| (f, s.cell))).filter(|p| p.1 != NO_CELL).collect();
    let mut out: Vec<Vec<u32>> = Vec::new();
    while !new.is_empty() && out.len() < RUNS {
        // Per state the most new places from it on, and by which way.
        let mut best: Vec<Vec<(usize, usize)>> = Vec::new();
        for (f, stops) in runs.frames.iter().enumerate().rev() {
            let after = best.last();
            best.push(stops.iter().map(|s| {
                let of = |w: usize| after.map_or(0, |a| a[s.ways[w].1 as usize].0);
                let most = (0..s.ways.len()).map(of).max().expect("a way");
                let ties: Vec<usize> = (0..s.ways.len()).filter(|&w| of(w) == most).collect();
                (most + usize::from(new.contains(&(f, s.cell))), ties[dice.roll() as usize % ties.len()])
            }).collect());
        }
        best.reverse();
        let cells = follow(runs, |f, at| best[f][at].1).0;
        cells.iter().enumerate().for_each(|(f, &c)| { new.remove(&(f, c)); });
        out.push(cells);
    }
    let mut known: FxHashSet<Vec<u32>> = out.iter().cloned().collect();
    // Per state how many paths lead from it to the win: each as likely.
    let mut paths: Vec<Vec<f64>> = Vec::new();
    for stops in runs.frames.iter().rev() {
        let after = paths.last();
        paths.push(stops.iter().map(|s| s.ways.iter().map(|w| after.map_or(1., |a| a[w.1 as usize])).sum()).collect());
    }
    paths.reverse();
    for _ in 0..20 * RUNS {
        if out.len() >= RUNS {
            break;
        }
        let cells = follow(runs, |f, at| {
            let mut x = dice.unit() * paths[f][at];
            let ways = &runs.frames[f][at].ways;
            ways.iter().position(|w| { x -= paths.get(f + 1).map_or(1., |p| p[w.1 as usize]); x < 0. }).unwrap_or(ways.len() - 1)
        }).0;
        if known.insert(cells.clone()) {
            out.push(cells);
        }
    }
    out
}

/// OTHER RUNS AS FAST as the optimum of the search in `dir` (its horizon), to
/// `out`, beside the room's replay: each on a real PICO-8, `jobs` at a time,
/// the room loaded as real play does; what is not the same length there (or
/// lacks the berry) is left out.
pub(super) fn routes(dir: &Path, out: &Path, cfg: &Settings, jobs: usize) -> Result<()> {
    let res = SearchResult::read(dir)?;
    ensure!(res.optimal == Some(res.horizon), "{}: searched to frame {}, its optimum {:?}", dir.display(), res.horizon, res.optimal);
    let tree = dir.join(&res.levels.last().context("a search without a level")?.dir);
    let (cat, level) = (Cat::try_from(crate::settings::of_tree(&tree, cfg)?.settings.category)?, tasdb::level_of(res.room));
    let replay = super::read(&super::path(out, cat.name(), level, "json"))?.context("a room without its replay (`rewrite site replay`)")?;
    // Chance as our own run has it: its file's balloons and chests, as the
    // replays below seed them.
    let seeds = crate::concrete::parse_tas(replay["ours"]["tas"].as_str().context("its file")?)?.0.unwrap_or_default();
    let run = &crate::settings::of_tree(&tree, &Settings { concrete_balloon_seeds: Some(seeds.join(",")), seed_chests: true, ..cfg.clone() })?;
    let s = &*run.settings;
    let (start, length) = (replay["start"].as_u64().context("start")? as usize, replay["ours"]["frames"].as_u64().context("frames")? as usize);
    let runs = crate::with_arith!(s.arith, N => {
        let arcs = crate::search::driver::ArcPhase::<N>::of(&tree, run, s.clock().steps(res.horizon), &tree.join("arc-scratch"))?.arcs;
        optimal::<N>(&arcs, res.horizon, STATES)?
    });
    let ways = runs.all.then(|| ways(&runs)).flatten();
    let picked = if ways.is_some_and(|n| n <= RUNS as u128) { every(&runs) } else { some(&runs, &mut Dice(level as u64)) };
    let picked: Vec<(Vec<u32>, Vec<u8>)> = picked.into_iter().map(|cells| { let inputs = tidy(&runs, &cells); (cells, inputs) }).collect();
    let places = |runs: &[&(Vec<u32>, Vec<u8>)]| runs.iter().flat_map(|r| r.0.iter().enumerate()).filter(|p| *p.1 != NO_CELL).collect::<FxHashSet<_>>().len();
    let all: usize = runs.frames.iter().map(|f| f.iter().map(|s| s.cell).filter(|&c| c != NO_CELL).collect::<FxHashSet<_>>().len()).sum();
    eprintln!("[routes] {cat} {level}: {} states ({}), {} ways of moving; {} runs through {} of {all} places", runs.frames.iter().map(Vec::len).sum::<usize>(), if runs.all { "all" } else { "not all" }, ways.map_or("?".into(), |w| w.to_string()), picked.len(), places(&picked.iter().collect::<Vec<_>>()));
    let played = crate::par::map(&picked, jobs, |(_, inputs)| -> Result<Vec<draws::Frame>> {
        ensure!(inputs[..start].iter().all(|&b| b == 0), "a button before the player's first frame");
        let mut r = pico8::Runner::new(None, None)?;
        r.draws = true;
        let p = super::screens(cat, &chain::single(&r, cat, level, &seeds, &inputs[start..], s.loading_jank, false)?, 1)?;
        ensure!((p.start as usize, p.frames as usize) == (start, length), "{} frames after {}, not {length} after {start}", p.frames, p.start);
        Ok(p.screens)
    });
    let (mut scenes, mut routes, mut kept) = (Vec::new(), Vec::new(), Vec::new());
    let mut scene_of: FxHashMap<String, u32> = FxHashMap::default();
    for (path, frames) in picked.iter().zip(played) {
        let frames = match frames {
            Ok(f) => f,
            Err(e) => {
                eprintln!("[routes] left out: {e:#}: {}", tasdb::text(&seeds, &path.1[start..]));
                continue;
            }
        };
        let (mut route, mut player, mut scene) = (Route { looks: Vec::new(), scenes: Vec::new(), inputs: path.1[start..].to_vec() }, [0; 5], 0);
        for f in &frames {
            // (A frozen frame draws nothing: the screen stays.)
            if !f.calls.is_empty() {
                let (looks, things) = look(&f.calls);
                player = looks;
                scene = *scene_of.entry(things).or_insert_with_key(|t| {
                    scenes.push(t.clone());
                    scenes.len() as u32 - 1
                });
            }
            route.looks.push(player);
            route.scenes.push(scene);
        }
        routes.push(route);
        kept.push(path);
    }
    ensure!(!kept.is_empty(), "none of {} runs is one on a real PICO-8", picked.len());
    eprintln!("[routes] {cat} {level}: {} runs on a real PICO-8, through {} of {all} places", kept.len(), places(&kept));
    // (One the game does not do makes the count doubtful.)
    let ways = ways.filter(|_| kept.len() == picked.len()).map(|w| w.to_string());
    super::write(&super::path(out, cat.name(), level, "routes.json"), &Routes::new(super::map(), ways, seeds, &scenes, &routes)?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::search::runs::Stop;

    #[test]
    fn a_frame_gives_its_player_and_its_scene() {
        assert_eq!(look("r0,0,128,128,0;m4;s11,-4,103;m2;s29,1,2;<;p8,12;c17,124,2,8;s3,16,-8,1;p8,8;>;s28,80,24;m8"), ([0x50, 0x38, 3, 12, 1], "s11,-4,103;s28,80,24".to_string()));
        assert_eq!(look("r0,0,128,128,0;m4;m2").0, [0; 5], "no player");
    }

    /// Two ways of moving out of three paths (two of them move alike): both
    /// counted once, both sampled, every place passed through.
    #[test]
    fn runs_are_counted_and_sampled_by_how_they_move() {
        let stop = |cell: u32, ways: &[(u8, u32)]| Stop { cell, ways: ways.to_vec() };
        let runs = Runs { frames: vec![vec![stop(1, &[(0, 0), (1, 1), (2, 2)])], vec![stop(5, &[(0, 0)]), stop(5, &[(0, 0)]), stop(6, &[(2, 0)])], vec![stop(9, &[(16, 0)])]], all: true };
        assert_eq!(ways(&runs), Some(2));
        let mut got = some(&runs, &mut Dice(1));
        got.sort();
        assert_eq!(got, [[1, 5, 9], [1, 6, 9]]);
        assert_eq!(got, every(&runs));
        assert_eq!(tidy(&runs, &got[0]), [0, 0, 16], "the fewest buttons");
        assert_eq!(tidy(&runs, &got[1]), [2, 2, 16]);
    }
}
