//! EVERY OPTIMAL RUN, as a graph: the concrete search (`concrete`) inside the
//! winning sets of a level whose horizon is its optimum, but to its end and
//! with every way from each state kept, then cut back to what a win is
//! reached from.

use anyhow::{ensure, Result};
use rustc_hash::FxHashMap;

use super::concrete::{Concrete, Covered, Next, Single};
use super::driver::Arcs;
use super::rem::Rem;

/// A state of `Runs`: the player's cell, and its ways on, `(input, the state
/// it leads to on the next frame)`, each state once, by the input with the
/// fewest buttons. (On the last frame, the one way out: state 0.)
pub(crate) struct Stop {
    pub(crate) cell: u32,
    pub(crate) ways: Vec<(u8, u32)>,
}

pub(crate) struct Runs {
    /// Per frame, the start's first, its states; the win's frame left out.
    pub(crate) frames: Vec<Vec<Stop>>,
    /// Whether a path is a run of the game and every run is a path: no state
    /// was left out (`most`), no frame went on by chance (`rnd`).
    pub(crate) all: bool,
}

/// The runs of `arcs` that win in `frames` frames, at most `most` states of a
/// frame followed.
pub(crate) fn optimal<N: Rem>(arcs: &Arcs<N>, frames: u32, most: usize) -> Result<Runs> {
    let side = arcs.side()?;
    let game = Single(&side);
    let mut engines = game.engines(arcs.run.settings.threads().max(1))?;
    let (start, cell) = game.start(&mut engines[0])?;
    // The fewest buttons first: an input `Covered` by one is it with buttons
    // the frame does not read.
    let mut inputs: Vec<u8> = (0..64).collect();
    inputs.sort_by_key(|b: &u8| b.count_ones());
    let (mut out, mut all, mut states) = (vec![vec![Stop { cell, ways: Vec::new() }]], true, vec![start]);
    for k in 1..=frames {
        const CHUNK: usize = 8;
        // Per chunk the states it leads to, each once, its ways `(from,
        // input, which of those; None: the win)`, and whether none was chance.
        let parts = crate::par::Pool::new(engines.len()).map_on(&mut engines, states.len().div_ceil(CHUNK), |eng, c| {
            let (mut seen, mut made, mut ways, mut sure) = (FxHashMap::default(), Vec::new(), Vec::new(), true);
            for (p, st) in states.iter().enumerate().skip(c * CHUNK).take(CHUNK) {
                let mut ran = Covered::default();
                for &byte in &inputs {
                    if ran.covers(byte) {
                        continue;
                    }
                    let mut leaves = 0;
                    let (next, read) = game.successors(eng, st, byte, k, &|_| false, &mut leaves)?;
                    ran.push(byte, read);
                    sure &= next.is_empty() || leaves == 1;
                    for n in next {
                        ways.push((p, byte, match n {
                            Next::Win(..) => None,
                            Next::State(st, key, cell) => Some(*seen.entry(key.clone()).or_insert_with(|| {
                                made.push((st, key, cell));
                                made.len() - 1
                            })),
                        }));
                    }
                }
            }
            Ok((made, ways, sure))
        })?;
        // Each state once; of more than `most`, those at the most cells.
        let mut found = FxHashMap::default();
        let mut next = Vec::new();
        let mut ways = Vec::new();
        for (made, from, sure) in parts {
            all &= sure;
            let place: Vec<u32> = made.into_iter().map(|(st, key, cell)| *found.entry(key).or_insert_with(|| {
                next.push((cell, st));
                next.len() as u32 - 1
            })).collect();
            ways.extend(from.into_iter().map(|(p, byte, to)| (p, byte, to.map(|i| place[i]))));
        }
        let mut kept: Vec<bool> = vec![true; next.len()];
        if next.len() > most {
            all = false;
            let mut at: FxHashMap<u32, usize> = FxHashMap::default();
            let mut turn: Vec<(usize, usize)> = next.iter().enumerate().map(|(i, n)| { let t = at.entry(n.0).or_default(); *t += 1; (*t, i) }).collect();
            turn.sort_unstable();
            turn[most..].iter().for_each(|t| kept[t.1] = false);
        }
        let mut n = 0;
        let place: Vec<Option<u32>> = kept.iter().map(|&k| k.then(|| { n += 1; n - 1 })).collect();
        let here = out.last_mut().expect("a frame");
        for (p, byte, to) in ways {
            ensure!(to.is_some() || k == frames, "a win on frame {k}, before the optimum {frames}");
            // The last frame's way is out: whatever else is inside W.
            let to = to.map_or(Some(0), |i| place[i as usize].filter(|_| k < frames));
            if let Some(to) = to.filter(|&to| !here[p].ways.iter().any(|w| w.1 == to)) {
                here[p].ways.push((byte, to));
            }
        }
        let (cells, left): (Vec<u32>, Vec<_>) = next.into_iter().zip(kept).filter(|n| n.1).map(|n| n.0).unzip();
        let stops = cells.into_iter().map(|cell| Stop { cell, ways: Vec::new() }).collect();
        states = left;
        if k % 16 == 0 || found.len() > most {
            eprintln!("[runs] frame {k}: {} states, {} followed", found.len(), states.len());
        }
        if k < frames {
            out.push(stops);
        }
    }
    // Back from the win: the states with no way on go, the others move up.
    let mut place: Vec<Option<u32>> = vec![Some(0)];
    for f in out.iter_mut().rev() {
        let mut n = 0;
        let mut kept = Vec::new();
        for s in f.iter_mut() {
            s.ways.retain_mut(|w| place[w.1 as usize].map(|to| w.1 = to).is_some());
            kept.push((!s.ways.is_empty()).then(|| { n += 1; n - 1 }));
        }
        f.retain(|s| !s.ways.is_empty());
        place = kept;
    }
    ensure!(out[0].len() == 1, "no run wins on frame {frames}");
    Ok(Runs { frames: out, all })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::search::driver::{run, ArcPhase, SearchSpec};
    use crate::search::replay::Replay;
    use crate::settings::{Run, Settings};
    use celeste_core::arith::Fixed;

    /// Room (1,0) at the arc gate's synthetic win, to its optimum: the runs
    /// hold the search's witness, and any path of theirs wins on that frame.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s kernels and a search, ~20 CPU-s"]
    fn every_path_is_an_optimal_run() {
        let dir = crate::testutil::TestDir::new("runs");
        let s = Settings { win_at: Some((9, 9, 101, 101)), ..Settings::default() };
        let res = run(&SearchSpec { settings: &s, level: "r0sx", horizon: 33, ceiling: true, dir: &dir, bound_only: false, prefer: None, dual: None }).expect("the search");
        let witness = res.witness_path.expect("a witness");
        let tree = dir.join("level00");
        let arcs = ArcPhase::<Fixed>::of(&tree, &Run::new(&s, crate::abstraction::Level::parse("r0sx").unwrap()), 33, &dir.join("scratch")).expect("the arcs").arcs;
        let runs = optimal(&arcs, 33, 10_000).expect("the runs");
        assert!(runs.all && runs.frames.len() == 33);
        // The witness moves as some path does.
        let mut at = vec![0u32];
        for f in 1..33 {
            at = at.iter().flat_map(|&s| &runs.frames[f - 1][s as usize].ways).map(|w| w.1).filter(|&s| runs.frames[f][s as usize].cell == witness[f]).collect();
            assert!(!at.is_empty(), "the witness leaves the runs on frame {f}");
        }
        let mut x = 7u64;
        for _ in 0..40 {
            let mut at = 0;
            let inputs: Vec<u8> = runs.frames.iter().map(|f| { let w = &f[at].ways; let (b, to) = w[crate::testutil::xorshift(&mut x) as usize % w.len()]; at = to as usize; b }).collect();
            let exit = Replay::<Fixed>::of(&inputs, None, &s).expect("a replay").exit_frame(s.clock());
            assert_eq!(exit, Some(33), "{inputs:?}");
        }
    }
}
