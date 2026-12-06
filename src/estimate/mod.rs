//! THE ESTIMATE (`rewrite estimate`): peak memory and total runtime across
//! every room of a set of categories, extrapolated in about 30 s from a few
//! SAMPLE frames (plans/devloop.md "The estimate").
//!
//! - The PROFILES (`profile`): one `rewrite search` per room, read back -
//!   per forward frame, backward step and concrete layer its counts (states,
//!   emissions, re-pushes, edges, ...), which are a function of the search
//!   and stay valid until a deliberate semantic change; and its measured
//!   walls and peaks, which the estimate is validated against.
//! - The SAMPLES (`sample`): a few frames at chosen places of chosen rooms'
//!   trees (fixtures), run now and timed per stage.
//! - The MODEL (`model`): per stage a cost per element measured on the
//!   samples, times the profiles' counts, summed over frames and rooms; per
//!   structure bytes per element, its peak the largest over phases and
//!   rooms.
//!
//! Correctness is a separate pass (`rewrite estimate check`): each sample's
//! frames run again, untimed, their output fingerprinted by CONTENT and
//! compared with its pin.

pub mod measured;
pub mod model;
pub mod plan;
pub mod profile;
pub mod report;
pub mod sample;

use anyhow::{Context, Result};
use std::path::Path;

use profile::Profile;

/// Where the store keeps a room's REPLACED profiles (a search under
/// another setting), never read: a room's truth is the profile in its place.
pub const SUPERSEDED: &str = "superseded";

/// Every room profile under `root` (`<category>/<room>/`, any depth, but
/// `SUPERSEDED`): the directories holding a finished search (its
/// `result.json`: a killed one stands for nothing), by name (their path
/// under `root`).
pub fn read_profiles(root: &Path) -> Result<Vec<Profile>> {
    let mut out = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(d) = stack.pop() {
        for e in std::fs::read_dir(&d).with_context(|| d.display().to_string())? {
            let p = e?.path();
            if p.is_dir() && p != root.join(SUPERSEDED) {
                stack.push(p);
            }
        }
        if crate::search::result::path(&d).exists() {
            let name = d.strip_prefix(root).unwrap_or(&d).display().to_string();
            out.push(Profile::read_dir(&name, &d)?);
        }
    }
    // A CLEAN rerun (`ROOM-clean`: run again alone, after its first ran
    // beside other work) is its room's truth.
    let clean: Vec<String> = out.iter().filter_map(|p| p.name.strip_suffix("-clean").map(str::to_string)).collect();
    out.retain(|p| !clean.contains(&p.name));
    for p in &mut out {
        if let Some(room) = p.name.strip_suffix("-clean") {
            p.name = room.to_string();
        }
    }
    out.sort_by(|a, b| a.name.cmp(&b.name));
    Ok(out)
}

/// Every finished search under `root` (`superseded` included) without its
/// statistics record gets one from its log (`profile::log_events`).
pub fn convert(root: &Path) -> Result<()> {
    let mut stack = vec![root.to_path_buf()];
    while let Some(d) = stack.pop() {
        for e in std::fs::read_dir(&d).with_context(|| d.display().to_string())? {
            let p = e?.path();
            if p.is_dir() {
                stack.push(p);
            }
        }
        if crate::search::result::path(&d).exists() && !crate::search::events::path(&d).exists() {
            let events = profile::log_events(&d)?;
            crate::search::events::write_events(&d, &events)?;
            println!("[convert] {}: {} events", d.display(), events.len());
        }
    }
    Ok(())
}

/// The profiles under `root`, which are exactly the frozen rooms
/// (`plan::FROZEN`): a lost one would read as a speedup.
fn frozen_profiles(root: &Path) -> Result<Vec<Profile>> {
    let ps = read_profiles(root)?;
    let want: Vec<&str> = plan::frozen("room").collect();
    let lost: Vec<&str> = want.iter().copied().filter(|n| !ps.iter().any(|p| p.name == *n)).collect();
    let new: Vec<&str> = ps.iter().map(|p| p.name.as_str()).filter(|n| !want.contains(n)).collect();
    anyhow::ensure!(lost.is_empty() && new.is_empty(), "{}: not the frozen profiles: lost {lost:?}, new {new:?} (a deliberate change: rewrite estimate profiles --pin)", root.display());
    Ok(ps)
}

/// A profile's walls by PHASE, measured (seconds): what the estimate
/// models, and what it leaves as measured.
#[derive(Clone, Debug, Default)]
pub struct Phases {
    /// The level -1 table's build (0: read from its cache).
    pub l1: f64,
    /// The kernel sets' builds (or cache loads): each level's engine,
    /// built before its first frame (`[warm] f1`).
    pub kernels: f64,
    /// The forwards' frames (`total_ms`, the engine's build aside).
    pub forward: f64,
    /// The arc phases: the backward, the reach, the known route's check.
    pub backward: f64,
    pub reach: f64,
    pub known: f64,
    /// The concrete search: its depth-first try and its layers.
    pub dfs: f64,
    pub bfs: f64,
    /// The search's wall less all of the above.
    pub other: f64,
    pub wall: f64,
}

impl Phases {
    pub fn of(p: &Profile) -> Phases {
        let mut ph = Phases { l1: p.startup.l1_build_s.unwrap_or(0.0), kernels: p.levels.iter().map(|l| l.warm_s).sum(), forward: p.forward_s(), ..Default::default() };
        for l in &p.levels {
            ph.backward += l.backward_s;
            ph.reach += l.reach_s;
            ph.known += l.known_s;
        }
        if let Some(c) = &p.concrete {
            ph.dfs = c.dfs_s;
            ph.bfs = c.layers.iter().map(|l| l.s).sum();
        }
        ph.wall = p.process_wall_s.or(p.wall_s).unwrap_or(0.0);
        ph.other = ph.wall - ph.l1 - ph.kernels - ph.forward - ph.backward - ph.reach - ph.known - ph.dfs - ph.bfs;
        ph
    }

    /// `(name, seconds)`, in the order of a breakdown.
    pub fn named(&self) -> [(&'static str, f64); 10] {
        [
            ("l1", self.l1),
            ("k build", self.kernels),
            ("forward", self.forward),
            ("backward", self.backward),
            ("reach", self.reach),
            ("known", self.known),
            ("dfs", self.dfs),
            ("bfs", self.bfs),
            ("other", self.other),
            ("wall", self.wall),
        ]
    }
}

/// The fixture store (not age-cleaned): one directory per file-format set.
pub const FIXTURES: &str = "/var/tmp/celeste-fixtures/estimate";

/// The profile store.
pub const PROFILES: &str = "/var/tmp/celeste-profiles";

/// THE ESTIMATE: every sample run (timed; or the measurements `measured`
/// saved by an earlier run), the model applied to every profile under
/// `profiles`, the report printed; with `save` the measurements written
/// there. `threads`: the samples' workers (the profiles' count).
pub fn run(profiles: &Path, fixtures: &Path, threads: Option<usize>, save: Option<&Path>, measured: Option<&Path>, startup: bool, room: Option<&str>) -> Result<()> {
    let t0 = std::time::Instant::now();
    let ps = frozen_profiles(profiles)?;
    anyhow::ensure!(!ps.is_empty(), "{}: no profile", profiles.display());
    println!("[estimate] {} profiles read in {:.2} s", ps.len(), t0.elapsed().as_secs_f64());
    let m: measured::Measurements = match measured {
        Some(f) => {
            let m: measured::Measurements = serde_json::from_str(&std::fs::read_to_string(f).with_context(|| f.display().to_string())?).with_context(|| f.display().to_string())?;
            println!("[estimate] the measurements of {} (load {:.1}, {:.1} s)", f.display(), m.load, m.wall_s);
            m
        }
        None => measure(&ps, fixtures, threads, startup)?,
    };
    if let Some(f) = save {
        std::fs::write(f, serde_json::to_string(&m)?).with_context(|| f.display().to_string())?;
    }
    let threads = crate::settings::Settings { threads, ..Default::default() }.threads();
    let (rooms, fwd) = evaluate(&ps, &m, threads)?;
    if let Some(name) = room {
        report::print_room(by_name(&ps, name)?, &fwd);
        return Ok(());
    }
    report::print(&rooms);
    report::print_samples(&fwd);
    report::print_peaks(&rooms);
    report::print_instructions(&rooms);
    let cold: Vec<(String, f64)> = m.forward.iter().filter_map(|f| f.cold_kernels_s.map(|s| (f.name.clone(), s))).collect();
    // (`max`: an empty sum of floats is -0.)
    let cold_s: f64 = (cold.iter().map(|c| c.1).sum::<f64>() + m.kernels.iter().map(|k| k.set.wall_s + k.hit.wall_s).sum::<f64>()).max(0.0);
    if !cold.is_empty() {
        println!("[estimate] NOTE: kernels built cold this run (a cache miss after a source change; the next run loads them): {}", cold.iter().map(|(n, s)| format!("{n} {s:.1} s")).collect::<Vec<_>>().join(", "));
    }
    println!("[estimate] {} rooms, {} forward, {} backward, {} concrete and {} start-up samples; {:.1} s, {:.1} s of it cold kernel builds (a warm run: {:.1} s)", ps.len(), m.forward.len(), m.backward.len(), m.concrete.len(), m.kernels.len(), t0.elapsed().as_secs_f64(), cold_s, t0.elapsed().as_secs_f64() - cold_s);
    Ok(())
}

/// The profile named `n`.
fn by_name<'a>(ps: &'a [Profile], n: &str) -> Result<&'a Profile> {
    ps.iter().find(|p| p.name == n).with_context(|| format!("the sample's profile {n} is not in the profile store"))
}

/// EVERY SAMPLE RUN AND TIMED, on the release build (the profiles' own).
fn measure(ps: &[Profile], fixtures: &Path, threads: Option<usize>, startup: bool) -> Result<measured::Measurements> {
    anyhow::ensure!(env!("BUILD_PROFILE") == "release", "rewrite estimate run times the RELEASE build (the profiles' own); this is the `{}` build", env!("BUILD_PROFILE"));
    let t0 = std::time::Instant::now();
    let mut m = measured::Measurements { load: crate::storage::bench::load_average(), ..Default::default() };
    println!("[estimate] measuring at load {:.1} (the profiles ran on a quiet machine: load inflates every wall)", m.load);
    for s in plan::FORWARD {
        let p = by_name(ps, s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let (t, places) = plan::fixture(fixtures, s, &settings)?;
        anyhow::ensure!(places == s.places(), "{}: its fixture's places {places:?} are not the frozen {:?} (rewrite estimate fixtures updates them)", s.name(), s.places());
        let run = crate::with_arith!(t.run.settings.arith, N => sample::forward::<N>(&t, &places, false))?;
        same_frames(p, s.level, &run.frames).with_context(|| format!("the sample {}", s.name()))?;
        println!("[estimate] {}: kernels {:.2} s, loads {:.2} s, {} frames {:.2} s", s.name(), run.kernels_s, run.load_s, run.frames.len(), run.frames.iter().map(|f| f.wall_s).sum::<f64>());
        m.forward.push(measured::Forward { name: s.name(), threads: t.run.settings.threads(), kernels_s: run.kernels_s, cold_kernels_s: run.cold_kernels_s, load_s: run.load_s, frames: run.frames, places: run.places });
        if s.backward {
            let run = crate::with_arith!(t.run.settings.arith, N => sample::backward::<N>(&t, s.horizon(p), false))?;
            println!("[estimate] {} backward: {} steps in {:.2} s", s.name(), run.steps.len(), run.steps.iter().map(|x| x.read_s + x.pull_s + x.merge_s).sum::<f64>() + run.finish_s);
            m.backward.push(measured::Backward { name: s.name(), run });
        }
    }
    for s in plan::CONCRETE {
        let p = by_name(ps, s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let route = p.route.as_deref().with_context(|| format!("{}: no route (prefer.txt, its community TAS)", p.name))?;
        let run = crate::with_arith!(settings.arith, N => sample::concrete::<N>(&settings, route, settings.threads(), false))?;
        println!("[estimate] concrete {}: {} steps in {:.2} s", s.profile, run.steps, run.wall_s);
        m.concrete.push(measured::Concrete { profile: s.profile.to_string(), run });
    }
    for name in plan::KERNELS.iter().filter(|_| startup) {
        let p = by_name(ps, name)?;
        let settings = plan::settings_of(p, threads)?;
        let level = crate::abstraction::Level::parse(&p.levels[0].spec).map_err(|e| anyhow::anyhow!("{name}: {e}"))?;
        let run = crate::settings::Run::new(&settings, level);
        let (b, hit) = crate::with_arith!(settings.arith, N => crate::compiled::asm_kernel::startup_sample::<N>(&run))?;
        println!(
            "[estimate] kernels {name}: {} kernels built cold in {:.2} s (trace {:.2} s, the kernels' pool {:.2} s on {} workers, then {:.2} s), loaded back in {:.2} s",
            b.kernels,
            b.wall_s,
            b.trace_s,
            b.pool_s,
            b.workers,
            b.wall_s - b.trace_s - b.pool_s,
            hit.load_s
        );
        m.kernels.push(measured::Kernels { profile: name.to_string(), set: b, hit });
    }
    m.wall_s = t0.elapsed().as_secs_f64();
    Ok(m)
}

/// THE MODEL from the measurements, applied to every profile.
fn evaluate(ps: &[Profile], m: &measured::Measurements, threads: usize) -> Result<(Vec<plan::RoomEstimate>, Vec<plan::ForwardMeasured>)> {
    let mut fwd = Vec::new();
    for f in &m.forward {
        let s = plan::FORWARD.iter().find(|s| s.name() == f.name).with_context(|| format!("a measured sample {} is no forward sample", f.name))?;
        let p = by_name(ps, s.profile)?;
        let frames = &f.frames;
        let instr_rate = frames.iter().map(|f| f.rep.counts.map(|c| (c[0] as f64, f.wall_s))).collect::<Option<Vec<_>>>().map(|v| v.iter().map(|x| x.0).sum::<f64>() / v.iter().map(|x| x.1).sum::<f64>().max(1e-9));
        fwd.push(plan::ForwardMeasured {
            name: f.name.clone(),
            profile: s.profile.to_string(),
            level: s.level,
            class: plan::Class::of(p, &p.levels[s.level]),
            costs: model::ForwardCosts::of(frames, f.threads, p.clock),
            memory: model::MemoryCosts::of(frames, &f.places, &p.levels[s.level]),
            instr_rate,
            walls: frames.iter().filter_map(|f| Some((f.wall_s, p.levels[s.level].frames.iter().find(|r| r.frame == f.frame)?.get(crate::storage::stats::S::Total) / 1e3))).fold((0.0, 0.0), |a, w| (a.0 + w.0, a.1 + w.1)),
        });
    }
    let bwd = m.backward.iter().map(|b| plan::BackwardMeasured { name: b.name.clone(), costs: model::BackwardCosts::of(&b.run.steps, b.run.finish_s, b.run.w), in_edges: b.run.steps.iter().map(|x| x.in_edges).sum() }).collect::<Vec<_>>();
    let con = m.concrete.iter().map(|c| plan::ConcreteMeasured { profile: c.profile.clone(), step_s: c.run.work_s / c.run.steps.max(1) as f64, one_step_s: c.run.one_step_s }).collect::<Vec<_>>();
    let ker = m.kernels.iter().map(|k| Ok(plan::KernelMeasured { profile: k.profile.clone(), costs: model::KernelCosts::of(&k.set, &k.hit), clock: by_name(ps, &k.profile)?.clock, fused: k.set.fused })).collect::<Result<Vec<_>>>()?;
    Ok((plan::estimate(ps, &ker, &fwd, &bwd, &con, threads), fwd))
}

/// THE FIXTURES: every forward sample's built where missing.
pub fn fixtures(profiles: &Path, fixtures: &Path, threads: Option<usize>) -> Result<()> {
    let ps = frozen_profiles(profiles)?;
    for s in plan::FORWARD {
        let p = ps.iter().find(|p| p.name == s.profile).with_context(|| format!("the sample's profile {} is not in {}", s.profile, profiles.display()))?;
        let settings = plan::settings_of(p, threads)?;
        let t = std::time::Instant::now();
        let dir = crate::with_arith!(settings.arith, N => plan::build_fixture::<N>(fixtures, s, p, threads))?;
        eprintln!("[estimate] fixture {}: {} ({:.1} s)", s.name(), dir.display(), t.elapsed().as_secs_f64());
    }
    Ok(())
}

/// THE CORRECTNESS PASS (outside every timer): each sample's frames run
/// again, each frame's output fingerprinted by CONTENT - its new states,
/// its frontier's hulls, its edges (`ckhash`'s `f`, `h`, `e` lines), a
/// concrete sample's successors' exact identities - and compared with the
/// sample's pin in `pins` (`NAME.lines`); `pin` writes the pins. A
/// difference FAILS, every line shown.
pub fn check(profiles: &Path, fixtures: &Path, pins: &Path, threads: Option<usize>, pin: bool) -> Result<()> {
    let ps = frozen_profiles(profiles)?;
    let by_name = |n: &str| ps.iter().find(|p| p.name == n).with_context(|| format!("the sample's profile {n} is not in {}", profiles.display()));
    let (mut runs, mut failed): (Vec<(String, String)>, Vec<String>) = (Vec::new(), Vec::new());
    for s in plan::FORWARD {
        let p = by_name(s.profile)?;
        let (t, places) = plan::fixture(fixtures, s, &plan::settings_of(p, threads)?)?;
        let run = crate::with_arith!(t.run.settings.arith, N => sample::forward::<N>(&t, &places, true))?;
        // The sampled frames ARE the fixture's: the forward's own files hold
        // them (the snapshot, the load and the step checked against it).
        let frames: Vec<u32> = run.frames.iter().map(|f| f.frame).collect();
        let mut recorded = crate::with_arith!(t.run.settings.arith, N => crate::storage::fingerprint::<N>(&t.dir, &frames, true, true, t.run.settings.threads()))?;
        let mut sampled: Vec<&str> = run.lines.lines().collect();
        recorded.sort_unstable();
        sampled.sort_unstable();
        if recorded == sampled {
            println!("[estimate check] {}: {} frames as the fixture's forward made them", s.name(), run.frames.len());
        } else {
            println!("[estimate check] {}: the sampled frames DIFFER from the fixture's own:", s.name());
            recorded.iter().for_each(|l| println!("  forward {l}"));
            run.lines.lines().for_each(|l| println!("  sample  {l}"));
            failed.push(format!("{} (against its fixture)", s.name()));
        }
        runs.push((s.name(), run.lines));
        if s.backward {
            let run = crate::with_arith!(t.run.settings.arith, N => sample::backward::<N>(&t, s.horizon(p), true))?;
            runs.push((format!("{}-backward", s.name()), run.lines));
        }
    }
    for s in plan::CONCRETE {
        let p = by_name(s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let route = p.route.as_deref().with_context(|| format!("{}: no route (prefer.txt, its community TAS)", p.name))?;
        let run = crate::with_arith!(settings.arith, N => sample::concrete::<N>(&settings, route, settings.threads(), true))?;
        runs.push((format!("concrete-{}", s.profile.replace('/', "-")), run.lines));
    }
    for (name, got) in &runs {
        let moved = crate::check::pin(&pins.join(format!("{name}.lines")), got, "", pin)?;
        match (pin, moved.is_empty()) {
            (true, _) => println!("[estimate check] {name}: PINNED ({} lines)", got.lines().count()),
            (false, true) => println!("[estimate check] {name}: ok ({} lines)", got.lines().count()),
            (false, false) => {
                println!("[estimate check] {name}: DIFFERS from its pin:\n{}", moved.join("\n"));
                failed.push(name.clone());
            }
        }
    }
    anyhow::ensure!(failed.is_empty(), "the estimate's samples differ from their pins: {} (re-pin only on evidence the sets did not move)", failed.join(", "));
    Ok(())
}

/// THE KERNELS' DIGESTS (`compiled::ir_digest`): the code the tracer and the
/// emitter make of every profiled room's every level, against its pin in
/// `pins` (`kernels.txt`; `pin` writes it): what shows that a refactor of
/// either changed nothing.
pub fn kernels(profiles: &Path, pins: &Path, threads: Option<usize>, pin: bool) -> Result<()> {
    let mut out = String::new();
    for p in &frozen_profiles(profiles)? {
        let settings = plan::settings_of(p, threads)?;
        for l in &p.levels {
            let t = std::time::Instant::now();
            let level = crate::abstraction::Level::parse(&l.spec).map_err(|e| anyhow::anyhow!("{}: {e}", p.name))?;
            let run = crate::settings::Run::new(&settings, level);
            let (n, ir) = crate::with_arith!(settings.arith, N => crate::compiled::ir_digest::<N>(&run)).with_context(|| format!("{} {}", p.name, l.spec))?;
            let line = format!("{} {} {n} {ir:016x}", p.name, l.spec);
            println!("[estimate kernels] {line} ({:.1} s)", t.elapsed().as_secs_f64());
            out += &(line + "\n");
        }
    }
    let moved = crate::check::pin(&pins.join("kernels.txt"), &out, "", pin)?;
    anyhow::ensure!(moved.is_empty(), "the kernels' code moved (re-pin only for a deliberate change):\n{}", moved.join("\n"));
    Ok(())
}

/// A sample's frames are its profile's: their counts (new states in,
/// emissions, re-pushed edges, kept, edges) the profiled frames' - else the
/// fixture is not the profiled tree, and its costs stand for nothing.
fn same_frames(p: &Profile, level: usize, frames: &[sample::FrameRun]) -> Result<()> {
    use crate::storage::stats::S;
    let l = p.levels.get(level).with_context(|| format!("{}: no level {level}", p.name))?;
    for f in frames {
        let row = l.frames.iter().rev().find(|r| r.frame == f.frame).with_context(|| format!("{}: no profiled frame {}", p.name, f.frame))?;
        for s in [S::LanesIn, S::Emissions, S::RepushEdges, S::Kept, S::Edges] {
            anyhow::ensure!(row.get(s) == f.rep.stats.get(s) as f64, "frame {}: {} {} sampled, {} profiled: the fixture is not the profiled tree", f.frame, crate::storage::stats::Registry::name(s), f.rep.stats.get(s), row.get(s));
        }
    }
    Ok(())
}
