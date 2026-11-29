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
use crate::storage::bench::{Counters, Rep, Scratch};

/// One forward frame of a sample: the frame it made, its step as timed
/// (`bench::timed_step`: its statistics with the phases timed, the load,
/// the hardware counts over every thread - user instructions, user
/// cycles, kernel-mode cycles, page faults - its wall, its highest
/// anonymous resident set and live heap), and its visited set after it
/// (states, bytes).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct FrameRun {
    pub frame: u32,
    pub rep: Rep,
    pub wall_s: f64,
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
    let mut n = 0;
    for p in crate::storage::bench::files_under(dir)? {
        n += std::io::copy(&mut std::fs::File::open(&p).with_context(|| p.display().to_string())?, &mut std::io::sink())?;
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
            let timed = crate::storage::bench::timed_step(counters, threads, || st.step(&engine, Some(&edges), Some(&dir), None))?;
            st.add_edges(&edges, frame)?;
            if check {
                out.lines += &st.lines(Some(&dir), None, threads)?;
            }
            let visited = (st.visited_len() as u64, st.visited().alloc_bytes() as u64);
            out.frames.push(FrameRun { frame, rep: timed.rep, wall_s: timed.wall_s, peak_gb: timed.peak_gb, visited });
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
#[derive(Clone, serde::Serialize, serde::Deserialize)]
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
    #[serde(skip)]
    pub lines: String,
}

/// A concrete sample's states: the route's at its frames (`Replay`: to the
/// step before its first win), its start first; where a frame forks on
/// `rnd`, its first leaf's (a layer's first state).
fn route_states<N: crate::search::rem::Rem>(s: &crate::settings::Settings, route: &[u8]) -> Result<Vec<celeste_engine::runtime2::Rt2<N>>> {
    let clock = s.clock();
    let replay = crate::search::replay::Replay::<N>::of(route, None, s)?;
    Ok(replay.layers.into_iter().enumerate().filter(|(k, _)| clock.boundary(*k as u32)).filter_map(|(_, l)| l.into_iter().next().map(|x| x.1)).collect())
}

/// One state stepped under every input class, as the concrete search steps
/// a parent (the reference engine, the win test, the exact identity).
struct Parent {
    /// Successors (the concrete search's `steps`) and input classes run.
    steps: u64,
    classes: u64,
    /// Classes by their successors' count (`rnd` leaves), the last bucket
    /// "or more".
    by_leaves: [u64; 4],
    secs: f64,
    /// With `check`: per (state `k`, input, successor) its identity, by
    /// content, summed.
    acc: u64,
}

fn step_parent<N: crate::search::rem::Rem>(eng: &mut crate::engines::reference::ReferenceEngine<N>, st: &celeste_engine::runtime2::Rt2<N>, k: usize, cs: &crate::settings::Settings, check: bool) -> Result<Parent> {
    use crate::search::concrete::{expand, Covered};
    use celeste_engine::runtime2::mix64;
    let t = Instant::now();
    let (mut p, mut ran) = (Parent { steps: 0, classes: 0, by_leaves: [0; 4], secs: 0.0, acc: 0 }, Covered::default());
    for byte in 0u8..64 {
        if ran.covers(byte) {
            continue;
        }
        let (succ, read) = expand(eng, st, byte, |b| Ok(crate::frame::wins_of(b, cs)?.iter().any(|&w| w)))?;
        ran.push(byte, read);
        p.classes += 1;
        p.by_leaves[succ.len().min(3)] += 1;
        for (_, _, id) in succ {
            p.steps += 1;
            if check {
                let h = id.as_deref().map_or(1, |x| x.iter().fold(0u64, |h, &c| mix64(h ^ c as u64)));
                p.acc = p.acc.wrapping_add(mix64(h ^ (k as u64) << 32 ^ (byte as u64) << 8));
            }
        }
    }
    celeste_engine::stages::flush();
    p.secs = t.elapsed().as_secs_f64();
    Ok(p)
}

/// The concrete steps of the room `s` along `route` (the known solution's
/// inputs; a frame forking on `rnd` follows its first leaf), on `threads`
/// workers.
pub fn concrete<N: crate::search::rem::Rem>(s: &crate::settings::Settings, route: &[u8], threads: usize, check: bool) -> Result<ConcreteRun> {
    use crate::search::concrete::concrete_engines;
    let te = Instant::now();
    let (mut engines, _) = concrete_engines::<N>(threads.max(1), s)?;
    let engines_s = te.elapsed().as_secs_f64();
    let cs = s.concrete().0;
    let path = route_states::<N>(s, route)?;
    // Every fourth state on ONE worker (the depth-first try's case: no
    // other worker beside it), then every state on all of them.
    let (mut one_steps, mut one_s) = (0u64, 0.0);
    for k in (0..path.len()).step_by(4) {
        let p = step_parent(&mut engines[0], &path[k], k, &cs, false)?;
        (one_steps, one_s) = (one_steps + p.steps, one_s + p.secs);
    }
    let t0 = Instant::now();
    let parts: Vec<Parent> = crate::par::Pool::new(engines.len()).map_on(&mut engines, path.len(), |eng, k| step_parent(eng, &path[k], k, &cs, check))?;
    let steps = parts.iter().map(|p| p.steps).sum();
    let acc = parts.iter().fold(0u64, |a, p| a.wrapping_add(p.acc));
    let lines = if check { format!("c {} {} {acc:016x}\n", path.len(), steps) } else { String::new() };
    Ok(ConcreteRun { engines_s, states: path.len() as u64, steps, work_s: parts.iter().map(|p| p.secs).sum(), wall_s: t0.elapsed().as_secs_f64(), one_step_s: one_s / one_steps.max(1) as f64, lines })
}

/// THE CONCRETE STEP, PROBED (`rewrite estimate probe`, what the concrete
/// step and the interpreter are hill-climbed on): a concrete sample's route
/// states each stepped under every input class, `reps` times, on `workers`
/// workers. Prints a step's worker time (as `concrete` measures it), its
/// user instructions and cycles, the classes a parent and the leaves a
/// class, the bytes a state; with `stages` the step's split by stage
/// (`celeste_engine::stages`).
pub fn concrete_probe<N: crate::search::rem::Rem>(s: &crate::settings::Settings, route: &[u8], workers: usize, reps: usize, stages: bool) -> Result<()> {
    use crate::search::concrete::{concrete_engines, exact_state};
    use celeste_engine::runtime2::Col;
    let (mut engines, _) = concrete_engines::<N>(workers.max(1), s)?;
    let cs = s.concrete().0;
    let path = route_states::<N>(s, route)?;
    // A one-row block's columns are all `Col::U` (its own heap: the vector);
    // the shape is interned, shared.
    let n = path.len().max(1) as f64;
    let mean = |f: &dyn Fn(&celeste_engine::runtime2::Rt2<N>) -> Result<usize>| -> Result<f64> { Ok(path.iter().map(f).sum::<Result<usize>>()? as f64 / n) };
    let cells = mean(&|b| Ok(b.cols.len()))?;
    let values = mean(&|b| Ok(b.cells().iter().filter(|c| **c == celeste_engine::Cell::Val).count()))?;
    let uniform = path.iter().all(|b| b.cols.iter().all(|c| matches!(c, Col::U(_))));
    let block = mean(&|b| Ok(std::mem::size_of_val(b) + b.cols.capacity() * std::mem::size_of::<Col<N>>()))?;
    let key = mean(&|b| Ok(exact_state(b, crate::storage::cells::block_cells(b)?[0]).len()))?;
    println!("[probe] {} states: {cells:.0} cells ({values:.0} values), every column uniform {uniform}; a state's block {block:.0} B ({} B a cell), its exact identity {key:.0} B", path.len(), std::mem::size_of::<Col<N>>());
    if stages {
        celeste_engine::stages::enable();
    }
    let counters = Counters::open();
    let at = counters.as_ref().map(Counters::start);
    let mut parts: Vec<Parent> = Vec::new();
    for _ in 0..reps.max(1) {
        parts.extend(crate::par::Pool::new(engines.len()).map_on(&mut engines, path.len(), |eng, k| step_parent(eng, &path[k], k, &cs, false))?);
    }
    let hw = counters.as_ref().zip(at).map(|(c, a)| c.stop(a));
    let sum = |f: &dyn Fn(&Parent) -> u64| parts.iter().map(f).sum::<u64>();
    let (steps, classes) = (sum(&|p| p.steps).max(1), sum(&|p| p.classes).max(1));
    let work: f64 = parts.iter().map(|p| p.secs).sum();
    let by_leaves: Vec<u64> = (0..4).map(|k| sum(&|p| p.by_leaves[k])).collect();
    println!(
        "[probe] {} parents on {} workers: {classes} classes ({:.2} a parent; by successors 0/1/2/3+: {by_leaves:?}), {steps} steps ({:.3} a class); {:.1} us a step (worker time)",
        parts.len(),
        engines.len(),
        classes as f64 / parts.len().max(1) as f64,
        steps as f64 / classes as f64,
        work / steps as f64 * 1e6
    );
    if let Some(c) = hw {
        println!("[probe] a step: {:.0} user instructions, {:.0} user cycles (IPC {:.2})", c[0] as f64 / steps as f64, c[1] as f64 / steps as f64, c[0] as f64 / c[1].max(1) as f64);
    }
    if stages {
        let (ns, calls) = celeste_engine::stages::take();
        let expand = ns[celeste_engine::stages::St::expand as usize].max(1) as f64;
        for (k, name) in celeste_engine::stages::NAMES.iter().enumerate().filter(|&(k, _)| ns[k] != 0 || calls[k] != 0) {
            match ns[k] {
                0 => println!("[probe] {name:<24} {:>10}", calls[k]),
                t => println!("[probe] {name:<24} {:>10} calls {:>8.1} us a step {:>5.1}%", calls[k], t as f64 / 1e3 / steps as f64, 100.0 * t as f64 / expand),
            }
        }
    }
    Ok(())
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
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct BackwardRun {
    pub load_s: f64,
    pub steps: Vec<ArcRun>,
    pub finish_s: f64,
    /// W's nodes and spans.
    pub w: (u64, u64),
    /// With `check`: per step W's fingerprint (`[gate]`'s line: each node's
    /// (shape, key, cell) and set, summed).
    #[serde(skip)]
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
            let (n, acc) = crate::check::gate::w_line(&seeds, &content, &b);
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
