//! THE SAMPLES' RUNS: a few frames of a tree (a fixture) from a step,
//! timed per stage (the forward's `--phases`, the frame end's and the
//! checkpoint's walls, the hardware counters), or the same frames untimed
//! with their output fingerprinted by content (the correctness pass).

use anyhow::{ensure, Context, Result};
use std::path::Path;
use std::time::Instant;

use crate::compiled::{KernelLanes, Kernels};
use crate::frame::{FrameStep, ForwardState};
use crate::search::tree::TreeDir;
use crate::storage::bench::{Counters, Scratch};
use crate::storage::stats::Stats;

/// One forward frame of a sample: its statistics (the phases timed), the
/// hardware counts over its step (every thread: user instructions, user
/// cycles, kernel-mode cycles, page faults), its wall.
#[derive(Clone)]
pub struct FrameRun {
    /// The frame it made.
    pub frame: u32,
    pub stats: Stats,
    pub counts: Option<[u64; 4]>,
    pub wall_s: f64,
    /// The 1-minute load average at its start.
    pub load: f64,
    /// Its highest anonymous resident set and live heap (GB, sampled every
    /// 50 ms), and its visited set after it (states, bytes).
    pub peak_gb: (f64, f64),
    pub visited: (u64, u64),
}

/// A forward sample's run: the fixed costs of running it (outside every
/// estimate), the sizes each place started from, its frames.
pub struct ForwardRun {
    /// The kernels' build (a cache hit: their load); per place the tree's
    /// load to its step, the edge files read into the page cache.
    pub kernels_s: f64,
    /// Where the kernels were built cold (a cache miss: the first run after
    /// a source change), their build's wall.
    pub cold_kernels_s: Option<f64>,
    pub load_s: f64,
    pub cache_s: f64,
    /// Per place: its step, the visited set (states, bytes), the frontier's
    /// new states (states, bytes) and grown states at its start.
    pub places: Vec<Place>,
    pub frames: Vec<FrameRun>,
    /// With `check`: every frame's fingerprint lines (`ckhash`'s `f`, `h`,
    /// `e`: its new states, its frontier's hulls, its edges, by content).
    pub lines: String,
}

/// Where a sample's frames start: the tree at a step, its sizes there.
#[derive(Clone, Copy, Debug, serde::Serialize, serde::Deserialize)]
pub struct Place {
    pub step: u32,
    pub visited: (u64, u64),
    pub frontier: (u64, u64),
    pub old: (u64, u64),
}

/// Every file under `dir` read once (into the page cache, as a forward's
/// own just-written files are): its bytes.
fn read_through(dir: &Path) -> Result<u64> {
    use std::io::Read;
    let mut n = 0u64;
    let mut buf = vec![0u8; 1 << 20];
    let Ok(rd) = std::fs::read_dir(dir) else { return Ok(0) };
    for e in rd {
        let p = e?.path();
        if p.is_dir() {
            n += read_through(&p)?;
            continue;
        }
        let mut f = std::fs::File::open(&p).with_context(|| p.display().to_string())?;
        loop {
            let k = f.read(&mut buf)?;
            if k == 0 {
                break;
            }
            n += k as u64;
        }
    }
    Ok(n)
}

/// The forward frames of the tree `t` at its PLACES `(step, frames)`: per
/// place the tree loaded at the step, then `frames` frames, each made from
/// the one before, its edges and checkpoint into a scratch directory, as
/// the forward writes them; timed. With `check`, the frames' lines too
/// (computed after each frame's step, outside its timers).
pub fn forward<N: crate::search::rem::Rem + KernelLanes>(t: &TreeDir, places: &[(u32, u32)], check: bool) -> Result<ForwardRun> {
    for &(from, frames) in places {
        ensure!(frames >= 1 && from + frames <= t.last, "{}: frames {}..={} past the tree's last step {}", t.dir.display(), from + 1, from + frames, t.last);
    }
    let run = &t.run;
    let threads = run.settings.threads();
    let tk = Instant::now();
    let engine = Kernels::<N>::new(run)?;
    engine.warm();
    let kernels_s = tk.elapsed().as_secs_f64();
    let tc = Instant::now();
    read_through(&t.dir.join("edges"))?;
    let cache_s = tc.elapsed().as_secs_f64();
    let scratch = Scratch::new("estimate")?;
    // Open before the frames' threads start (they inherit them).
    let counters = Counters::open().map(crate::storage::bench::count_steps);
    let mut out = ForwardRun { kernels_s, cold_kernels_s: engine.cold_build_s(), load_s: 0.0, cache_s, places: Vec::new(), frames: Vec::new(), lines: String::new() };
    for &(from, frames) in places {
        let tl = Instant::now();
        // A fixture holds a SNAPSHOT of its visited set before each place.
        let snap = snapshot_path(&t.dir, from.saturating_sub(1));
        let base = (from > 0 && snap.exists()).then_some((from - 1, snap.as_path()));
        let mut st = ForwardState::<N>::at_from(&t.dir, from, run, base)?;
        out.load_s += tl.elapsed().as_secs_f64();
        let fr = st.frontier();
        let frontier = (fr.new.states(), (fr.new.alloc_bytes() + fr.hulls.capacity() * std::mem::size_of::<crate::search::hull::HullOf<N>>()) as u64);
        out.places.push(Place { step: from, visited: (st.visited_len() as u64, st.visited().alloc_bytes() as u64), frontier, old: (fr.old_states() as u64, fr.old_bytes() as u64) });
        for k in 1..=frames {
            let frame = from + k;
            // Each frame's files apart (`lines` reads one frame's edge file).
            let dir = scratch.path().join(format!("f{frame:03}"));
            let edges = dir.join("edges");
            let load = crate::storage::bench::load_average();
            crate::metrics::span_start();
            let at = counters.map(|c| c.start());
            let t0 = Instant::now();
            let stats = st.step(&engine, Some(&edges), Some(&dir), None)?;
            let wall_s = t0.elapsed().as_secs_f64();
            let counts = counters.zip(at).map(|(c, at)| c.stop(at));
            let peak_gb = crate::metrics::span_peak_gb();
            st.add_edges(&edges, frame)?;
            if check {
                out.lines += &st.lines(Some(&dir), None, threads)?;
            }
            let visited = (st.visited_len() as u64, st.visited().alloc_bytes() as u64);
            out.frames.push(FrameRun { frame, stats, counts, wall_s, load, peak_gb, visited });
        }
        drop(st);
        let _ = std::fs::remove_dir_all(scratch.path());
        std::fs::create_dir_all(scratch.path())?;
    }
    Ok(out)
}

/// A concrete sample's run: the room's states along a known route, each
/// stepped under every input as the concrete search steps a parent
/// (`Covered` inputs skipped; per successor the win test and its exact
/// identity), on the workers.
pub struct ConcreteRun {
    /// The reference engines' start (one a worker).
    pub engines_s: f64,
    /// The route's states (its frames' starts) and the successors their
    /// steps made (the concrete search's `steps`).
    pub states: u64,
    pub steps: u64,
    /// The steps' worker time (summed) and wall.
    pub work_s: f64,
    pub wall_s: f64,
    /// A step's time on ONE worker (every fourth state, the others idle:
    /// the depth-first try's case).
    pub one_step_s: f64,
    /// With `check`: its fingerprint line (`c STATES STEPS HASH`: per state,
    /// input and successor its exact identity, by content).
    pub lines: String,
}

/// The concrete steps of the room `s` along `route` (the known solution's
/// inputs; a frame forking on `rnd` follows its first leaf), on `threads`
/// workers.
pub fn concrete<N: crate::search::rem::Rem>(s: &crate::settings::Settings, route: &[u8], threads: usize, check: bool) -> Result<ConcreteRun> {
    use crate::search::concrete::{concrete_engines, exact_state, Covered};
    use celeste_engine::runtime2::mix64;
    let te = Instant::now();
    let (mut engines, _) = concrete_engines::<N>(threads.max(1), s)?;
    let engines_s = te.elapsed().as_secs_f64();
    let cs = s.concrete().0;
    // The route's states, its start first.
    let mut path = vec![engines[0].initial()?.canonicalized()];
    for (k, &byte) in route.iter().enumerate() {
        let (next, _) = engines[0].frame_reads(path.last().expect("the start"), byte).with_context(|| format!("the route's frame {}", k + 1))?;
        let Some(n) = next.into_iter().next() else { break };
        if crate::frame::wins_of(&n, &cs)?.iter().any(|&w| w) {
            break;
        }
        path.push(n);
    }
    // One state stepped under every input, as the concrete search steps a
    // parent: (successors, seconds, their identities' hash).
    let expand = |eng: &mut crate::engines::reference::ReferenceEngine<N>, k: usize| -> Result<(u64, f64, u64)> {
        let t = Instant::now();
        let (mut steps, mut ran, mut acc) = (0u64, Covered::default(), 0u64);
        for byte in 0u8..64 {
            if ran.covers(byte) {
                continue;
            }
            let (succ, read) = eng.frame_reads(&path[k], byte)?;
            ran.push(byte, read);
            for b in succ {
                steps += 1;
                let cell = crate::storage::cells::block_cells(&b)?[0];
                let won = crate::frame::wins_of(&b, &cs)?.iter().any(|&w| w);
                let id = if won { None } else { Some(std::hint::black_box(exact_state(&b, cell))) };
                if check {
                    // Per (state, input, successor): its identity, by content.
                    let h = id.as_deref().map_or(1, |x| x.iter().fold(0u64, |h, &c| mix64(h ^ c as u64)));
                    acc = acc.wrapping_add(mix64(h ^ (k as u64) << 32 ^ (byte as u64) << 8));
                }
            }
        }
        Ok((steps, t.elapsed().as_secs_f64(), acc))
    };
    // Every fourth state on ONE worker (the depth-first try's case: no
    // other worker beside it), then every state on all of them.
    let (mut one_steps, mut one_s) = (0u64, 0.0);
    for k in (0..path.len()).step_by(4) {
        let (n, s, _) = expand(&mut engines[0], k)?;
        (one_steps, one_s) = (one_steps + n, one_s + s);
    }
    let t0 = Instant::now();
    let parts: Vec<(u64, f64, u64)> = crate::par::Pool::new(engines.len()).map_on(&mut engines, path.len(), |eng, k| expand(eng, k))?;
    let steps = parts.iter().map(|p| p.0).sum();
    let acc = parts.iter().fold(0u64, |a, p| a.wrapping_add(p.2));
    let lines = if check { format!("c {} {} {acc:016x}\n", path.len(), steps) } else { String::new() };
    Ok(ConcreteRun { engines_s, states: path.len() as u64, steps, work_s: parts.iter().map(|p| p.1).sum(), wall_s: t0.elapsed().as_secs_f64(), one_step_s: one_s / one_steps.max(1) as f64, lines })
}

/// One backward step of a sample (`W_t` from `W_{t+1}`): its counts and
/// walls.
#[derive(Clone, Copy, Debug, serde::Serialize, serde::Deserialize)]
pub struct ArcRun {
    pub t: u32,
    pub changed: f64,
    pub in_edges: f64,
    pub emissions: f64,
    /// The nodes with a set after it.
    pub nodes: f64,
    pub read_s: f64,
    pub pull_s: f64,
    pub merge_s: f64,
}

/// A backward sample's run: the edge files opened (`Seeds::load`), every
/// step from the horizon down, W put together (`finish`).
pub struct BackwardRun {
    pub load_s: f64,
    pub steps: Vec<ArcRun>,
    pub finish_s: f64,
    /// W's nodes and spans.
    pub w: (u64, u64),
    /// With `check`: per step W's fingerprint (`[gate]`'s line: each node's
    /// (shape, key, cell) and set, summed).
    pub lines: String,
}

/// THE BACKWARD of the finished tree `t` for the horizon `horizon`
/// (steps), every step timed, on the tree's workers.
pub fn backward<N: crate::search::rem::Rem>(t: &TreeDir, horizon: u32, check: bool) -> Result<BackwardRun>
where
    N::C: crate::check::gate::GateWord,
{
    use crate::search::backward::{Backward, Seeds, A};
    ensure!(horizon <= t.last, "{}: the horizon {horizon} is past the tree's last step {}", t.dir.display(), t.last);
    let tl = Instant::now();
    let seeds = Seeds::<N>::load(&t.dir, horizon)?;
    let load_s = tl.elapsed().as_secs_f64();
    let content = seeds.space.content_hash();
    let mut b = Backward::new(&seeds.store, &seeds.pairs, &seeds.wins, horizon, t.run.settings.threads());
    let (mut steps, mut lines) = (Vec::new(), String::new());
    for step in (0..horizon).rev() {
        let (before, walls) = (*b.stats(), b.walls());
        b.step(step)?;
        let (after, now) = (b.stats(), b.walls());
        let d = |s: A| (after.get(s) - before.get(s)) as f64;
        let w = |k: usize| (now[k] - walls[k]).as_secs_f64();
        steps.push(ArcRun { t: step, changed: d(A::Changed), in_edges: d(A::InEdges), emissions: d(A::Emissions), nodes: b.nodes() as f64, read_s: w(0), pull_s: w(1), merge_s: w(2) });
        if check {
            let (mut n, mut acc) = (0usize, 0u64);
            for (id, r) in b.current() {
                let (shape, key, cell) = seeds.state(id);
                n += 1;
                acc = acc.wrapping_add(crate::check::gate::w_hash(content.state(shape, key, cell), r));
            }
            lines += &format!("w{step:03} {n} {acc:016x}\n");
        }
    }
    let tf = Instant::now();
    let w = b.finish()?;
    let finish_s = tf.elapsed().as_secs_f64();
    Ok(BackwardRun { load_s, steps, finish_s, w: (w.len() as u64, w.spans as u64), lines })
}

/// Where a fixture holds the snapshot of its visited set at step `k`.
pub fn snapshot_path(dir: &Path, k: u32) -> std::path::PathBuf {
    dir.join("snap").join(format!("v{k:03}.bin"))
}
