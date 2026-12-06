//! THE SAMPLES: a few forward frames of five rooms, from their FIXTURES (a
//! level's tree, grown once and read-only); run and timed (the estimate), or
//! run and fingerprinted by content (its check, with two whole backwards
//! and two routes' concrete steps).

use anyhow::{ensure, Context, Result};
use std::path::{Path, PathBuf};
use std::time::Instant;

use crate::compiled::{KernelLanes, Kernels};
use crate::engines::reference::ReferenceEngine;
use crate::frame::{ForwardState, FrameStep};
use crate::search::rem::Rem;
use crate::search::tree::TreeDir;
use crate::settings::{Run, Settings};
use crate::storage::bench::{Counters, Scratch};
use crate::storage::stats::Stats;

/// A FORWARD SAMPLE: the level 0 of one room's search, at a few PLACES.
/// Frozen: a place or flag moved is another fixture and another pin.
pub struct Sample {
    /// Its fixture's and its pin's.
    pub name: &'static str,
    /// Its room (`x_y`), as the truth's directories name it.
    pub room: &'static str,
    /// The search its tree is of: its flags (as a search's `[settings]` line:
    /// its kernel set is then the one that search loads), level and horizon
    /// (frames: level -1 and the orb cut are the horizon's).
    flags: &'static str,
    level: &'static str,
    horizon: u32,
    /// `(step, steps)`: the steps run from the tree at `step`, a whole
    /// frame's (a split room's two); a tiny frame, a small one, two big ones.
    places: &'static [(u32, u32)],
    /// Its backward is checked: the tree grown to the horizon.
    pub backward: bool,
}

/// Five rooms: a small one, the two object rooms whose re-pushes and emissions
/// cost most, and the two split-frame ones ((6,0) with the most states).
pub const SAMPLES: &[Sample] = &[
    Sample { name: "any-1_0-l0", room: "1_0", flags: "--loading-jank 2 --concrete-balloon-seeds ", level: "r0sx", horizon: 99, places: &[(1, 1), (35, 1), (37, 1), (81, 1)], backward: true },
    Sample { name: "any-3_0-l0", room: "3_0", flags: "--room 3,0 --region 8,6 --loading-jank 4 --concrete-balloon-seeds ", level: "r0sxfn", horizon: 89, places: &[(1, 1), (31, 1), (55, 1), (68, 1)], backward: true },
    Sample { name: "any-2_1-l0", room: "2_1", flags: "--room 2,1 --loading-jank 5 --concrete-balloon-seeds 0,0.8905", level: "r0sxn", horizon: 81, places: &[(1, 1), (29, 1), (46, 1), (59, 1)], backward: false },
    Sample { name: "any-6_0-l0", room: "6_0", flags: "--room 6,0 --split-frame --loading-jank 2 --concrete-balloon-seeds 0.71395", level: "r0sxf", horizon: 69, places: &[(2, 2), (52, 2), (92, 2), (114, 2)], backward: false },
    Sample { name: "100-6_1-l0", room: "6_1", flags: "--room 6,1 --split-frame --category 100 --loading-jank 4 --level-minus-one 114 --concrete-balloon-seeds 0,1,0", level: "r0sxn", horizon: 114, places: &[(2, 2), (66, 2), (78, 2), (136, 2)], backward: false },
];

/// A CONCRETE SAMPLE (the check's and the probe's): a room's flags, and a
/// route through it - the public community TAS, never a run of ours.
pub struct Route {
    pub name: &'static str,
    flags: &'static str,
    inputs: &'static str,
}

pub const ROUTES: &[Route] = &[
    Route { name: "100-4_3", flags: "--room 4,3 --category 100 --loading-jank 5 --concrete-balloon-seeds 0,0,0", inputs: "gates/real/100_4_3.txt" },
    Route { name: "100-6_1", flags: "--room 6,1 --split-frame --category 100 --loading-jank 4 --concrete-balloon-seeds 0,1,0", inputs: "gates/estimate/100-6_1.txt" },
];

impl Sample {
    fn places_line(&self) -> String {
        format!("places {}", self.places.iter().map(|(a, b)| format!("{a}:{b}")).collect::<Vec<_>>().join(" "))
    }

    /// Its fixture's directory under the store `fixtures`, one per
    /// file-format set (as tools/fixtures.sh names it).
    fn dir(&self, fixtures: &Path) -> PathBuf {
        fixtures.join(format!("c{}-e{}-s{}", crate::storage::file::FORMAT_VERSION, crate::storage::edges::VERSION, crate::settings::VERSION)).join(self.name)
    }

    /// Whether `dir` holds its fixture: one of its places.
    fn built(&self, dir: &Path) -> bool {
        std::fs::read_to_string(dir.join("manifest.txt")).is_ok_and(|m| m.lines().any(|l| l == self.places_line()))
    }

    /// Its settings.
    fn settings(&self, threads: Option<usize>) -> Result<Settings> {
        Ok(Settings { threads, phases: true, ..crate::settings::from_logged(self.flags)? })
    }

    /// Its fixture.
    pub fn open(&self, fixtures: &Path, threads: Option<usize>) -> Result<TreeDir> {
        let dir = self.dir(fixtures);
        ensure!(self.built(&dir), "{}: not the sample's fixture (rewrite estimate fixtures builds it)", dir.display());
        TreeDir::open(&dir, &self.settings(threads)?)
    }

    /// Its horizon in steps.
    pub fn horizon(&self, t: &TreeDir) -> u32 {
        t.run.settings.clock().steps(self.horizon)
    }

    /// BUILD its fixture where it is missing: the level's forward started
    /// for the search's horizon and grown to the last place (or the
    /// horizon, for the backward), with a SNAPSHOT of the forward's own
    /// visited set before each place (so a place loads in one read); then
    /// read-only.
    pub fn build<N: Rem + KernelLanes>(&self, fixtures: &Path, threads: Option<usize>) -> Result<()> {
        let dir = self.dir(fixtures);
        if self.built(&dir) {
            return Ok(());
        }
        if dir.exists() {
            set_writable(&dir, true)?;
            std::fs::remove_dir_all(&dir)?;
        }
        let t = Instant::now();
        let settings = self.settings(threads)?;
        let run = Run::new(&settings, level(self.level)?);
        let tmp = dir.with_extension("tmp");
        if tmp.exists() {
            std::fs::remove_dir_all(&tmp)?;
        }
        std::fs::create_dir_all(tmp.join("snap"))?;
        let snapshots: Vec<(u32, PathBuf)> = self.places.iter().map(|p| (p.0 - 1, snapshot_path(&tmp, p.0 - 1))).collect();
        let horizon = settings.clock().steps(self.horizon);
        let last = self.places.iter().map(|p| p.0 + p.1).max().unwrap_or(0);
        crate::frame::grow_tree::<N>(
            &tmp,
            crate::frame::Grow { horizon, stop: if self.backward { horizon } else { last }, snapshots: &snapshots },
            crate::prune::MinusOne::of(&settings),
            None,
            &run,
            || Ok(Box::new(Kernels::<N>::new(&run)?)),
            || Ok(vec![ReferenceEngine::<N>::new(&settings)?.initial()?.canonicalized()]),
        )?;
        std::fs::write(tmp.join("manifest.txt"), format!("flags {}\nlevel {}\nhorizon {}\n{}\n", self.flags, self.level, self.horizon, self.places_line()))?;
        std::fs::rename(&tmp, &dir)?;
        set_writable(&dir, false)?;
        eprintln!("[estimate] fixture {} built in {:.1} s", dir.display(), t.elapsed().as_secs_f64());
        Ok(())
    }

    /// ITS FRAMES RUN, from its fixture `t`: per place the tree loaded at
    /// its step, then the place's steps, each made from the one before, its
    /// files into a scratch directory as the forward writes them. With
    /// `check`, their content too (outside every timer).
    pub fn forward<N: Rem + KernelLanes>(&self, t: &TreeDir, check: bool) -> Result<Forward> {
        let threads = t.run.settings.threads();
        let tk = Instant::now();
        let engine = Kernels::<N>::new(&t.run)?;
        engine.warm();
        let mut out = Forward { kernels_s: tk.elapsed().as_secs_f64(), built: engine.cold_build_s().is_some(), frames: Vec::new(), lines: String::new(), wall_s: 0.0, instructions: Some(0), peak_gb: 0.0, stats: Stats::default() };
        // The edge files into the page cache, as a forward's own are.
        for p in crate::storage::bench::files_under(&t.dir.join("edges"))? {
            std::io::copy(&mut std::fs::File::open(&p).with_context(|| p.display().to_string())?, &mut std::io::sink())?;
        }
        // Open before the frames' threads start (they inherit them).
        let counters = Counters::open().map(crate::storage::bench::count_steps);
        for &(from, steps) in self.places {
            let scratch = Scratch::new("estimate")?;
            let snap = snapshot_path(&t.dir, from - 1);
            let mut st = ForwardState::<N>::at_from(&t.dir, from, &t.run, Some((from - 1, snap.as_path())))?;
            for frame in from + 1..=from + steps {
                // Each frame's files apart (`lines` reads one frame's edge file).
                let dir = scratch.path().join(format!("f{frame:03}"));
                let edges = dir.join("edges");
                let timed = crate::storage::bench::timed_step(counters, threads, || st.step(&engine, Some(&edges), Some(&dir), None))?;
                st.add_edges(&edges, frame)?;
                if check {
                    out.lines += &st.lines(Some(&dir), None, threads)?;
                }
                out.frames.push(frame);
                out.wall_s += timed.wall_s;
                out.instructions = out.instructions.zip(timed.rep.counts).map(|(n, c)| n + c[0]);
                out.peak_gb = out.peak_gb.max(timed.peak_gb.0);
                out.stats.merge(&timed.rep.stats);
            }
        }
        Ok(out)
    }
}

/// A sample's frames as run: the kernels' load (or build: `built`), then over
/// its frames their walls and user instructions summed (`None`: uncounted),
/// the highest anonymous resident set, their statistics merged; checked,
/// their fingerprint lines (`ckhash`'s `f`, `h`, `e`).
pub struct Forward {
    pub kernels_s: f64,
    pub built: bool,
    pub frames: Vec<u32>,
    pub lines: String,
    pub wall_s: f64,
    pub instructions: Option<u64>,
    pub peak_gb: f64,
    pub stats: Stats,
}

/// A level's spec.
pub fn level(spec: &str) -> Result<crate::abstraction::Level> {
    crate::abstraction::Level::parse(spec).map_err(|e| anyhow::anyhow!("level {spec}: {e}"))
}

/// Where a fixture holds the snapshot of its visited set at step `k`.
fn snapshot_path(dir: &Path, k: u32) -> PathBuf {
    dir.join("snap").join(format!("v{k:03}.bin"))
}

/// The tree at `dir`, every file and directory under it, made writable or
/// read-only (`chmod -R u+w` / `a-w`).
fn set_writable(dir: &Path, writable: bool) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let set = |p: &Path| -> Result<()> {
        let mut perm = std::fs::metadata(p)?.permissions();
        perm.set_mode(if writable { perm.mode() | 0o200 } else { perm.mode() & !0o222 });
        Ok(std::fs::set_permissions(p, perm)?)
    };
    // A directory writable before its entries, read-only after them.
    if writable {
        set(dir)?;
    }
    for e in std::fs::read_dir(dir)? {
        let p = e?.path();
        if p.is_dir() {
            set_writable(&p, writable)?;
        } else {
            set(&p)?;
        }
    }
    if !writable {
        set(dir)?;
    }
    Ok(())
}

/// THE BACKWARD of the finished tree `t` from `horizon` (steps): per step W's
/// fingerprint (`[gate]`'s line: each node's (shape, key, cell) and set, summed).
pub fn backward_lines<N: Rem>(t: &TreeDir, horizon: u32) -> Result<String>
where
    N::C: crate::check::gate::GateWord,
{
    use crate::search::backward::{Backward, Seeds};
    let seeds = Seeds::<N>::load(&t.dir, horizon)?;
    let content = seeds.space.content_hash();
    let mut b = Backward::new(&seeds.store, &seeds.pairs, &seeds.wins, horizon, t.run.settings.threads());
    let mut lines = String::new();
    for step in (0..horizon).rev() {
        b.step(step)?;
        let (n, acc) = crate::check::gate::w_line(&seeds, &content, &b);
        lines += &format!("w{step:03} {n} {acc:016x}\n");
    }
    b.finish()?;
    Ok(lines)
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
    /// Per (state `k`, input, successor) its identity, by content, summed.
    acc: u64,
}

fn step_parent<N: Rem>(eng: &mut ReferenceEngine<N>, st: &celeste_engine::runtime2::Rt2<N>, k: usize, cs: &Settings) -> Result<Parent> {
    use crate::search::concrete::{expand, Covered};
    use celeste_engine::runtime2::mix64;
    let (mut p, mut ran) = (Parent { steps: 0, classes: 0, by_leaves: [0; 4], secs: 0.0, acc: 0 }, Covered::default());
    for byte in 0u8..64 {
        if ran.covers(byte) {
            continue;
        }
        let t = Instant::now();
        let (succ, read) = expand(eng, st, byte, |b| Ok(crate::frame::wins_of(b, cs)?.iter().any(|&w| w)))?;
        p.secs += t.elapsed().as_secs_f64();
        ran.push(byte, read);
        p.classes += 1;
        p.by_leaves[succ.len().min(3)] += 1;
        p.steps += succ.len() as u64;
        for (_, _, id) in succ {
            let h = id.as_deref().map_or(1, |x| x.iter().fold(0u64, |h, &c| mix64(h ^ c as u64)));
            p.acc = p.acc.wrapping_add(mix64(h ^ (k as u64) << 32 ^ (byte as u64) << 8));
        }
    }
    celeste_engine::stages::flush();
    Ok(p)
}

impl Route {
    pub fn settings(&self, threads: Option<usize>) -> Result<Settings> {
        Ok(Settings { threads, ..crate::settings::from_logged(self.flags)? })
    }

    /// Its states, under `s`: the route's at its frames (`Replay`: to the
    /// step before its first win), its start first; where a frame forks on
    /// `rnd`, its first leaf's.
    fn states<N: Rem>(&self, s: &Settings) -> Result<Vec<celeste_engine::runtime2::Rt2<N>>> {
        let inputs = crate::concrete::read_inputs(self.inputs)?;
        let replay = crate::search::replay::Replay::<N>::of(&inputs, None, s)?;
        Ok(replay.layers.into_iter().enumerate().filter(|(k, _)| s.clock().boundary(*k as u32)).filter_map(|(_, l)| l.into_iter().next().map(|x| x.1)).collect())
    }

    /// Its states each stepped under every input, as the concrete search
    /// steps a parent: their fingerprint line (`c STATES STEPS HASH`).
    pub fn lines<N: Rem>(&self, s: &Settings) -> Result<String> {
        let (mut engines, _) = crate::search::concrete::concrete_engines::<N>(s.threads(), s)?;
        let (path, cs) = (self.states::<N>(s)?, s.concrete().0);
        let parts = crate::par::Pool::new(engines.len()).map_on(&mut engines, path.len(), |eng, k| step_parent(eng, &path[k], k, &cs))?;
        let (steps, acc) = parts.iter().fold((0, 0u64), |a, p| (a.0 + p.steps, a.1.wrapping_add(p.acc)));
        Ok(format!("c {} {steps} {acc:016x}\n", path.len()))
    }

    /// THE CONCRETE STEP, PROBED (`rewrite estimate probe`, what the concrete
    /// step and the interpreter are hill-climbed on): its states each stepped
    /// under every input class, `reps` times, on the settings' workers. Prints
    /// a step's worker time, its user instructions and cycles, the classes a
    /// parent and the leaves a class, the bytes a state; with `stages` the
    /// step's split by stage (`celeste_engine::stages`).
    pub fn probe<N: Rem>(&self, s: &Settings, reps: usize, stages: bool) -> Result<()> {
        use crate::search::concrete::{concrete_engines, exact_state};
        use celeste_engine::runtime2::Col;
        let (mut engines, _) = concrete_engines::<N>(s.threads(), s)?;
        let (path, cs) = (self.states::<N>(s)?, s.concrete().0);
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
            parts.extend(crate::par::Pool::new(engines.len()).map_on(&mut engines, path.len(), |eng, k| step_parent(eng, &path[k], k, &cs))?);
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
}
