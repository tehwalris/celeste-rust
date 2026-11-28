//! THE ESTIMATE (`rewrite estimate`): peak memory and total runtime across
//! every room of a set of categories, extrapolated in about 30 s from a few
//! SAMPLE frames (plans/estimate.md).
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

pub mod model;
pub mod plan;
pub mod profile;
pub mod report;
pub mod sample;

use anyhow::{Context, Result};
use std::path::Path;

use profile::Profile;

/// Every room profile under `root` (`<category>/<room>/`, any depth): the
/// directories holding a search log, by name (their path under `root`).
pub fn read_profiles(root: &Path) -> Result<Vec<Profile>> {
    let mut out = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(d) = stack.pop() {
        let mut has_log = false;
        for e in std::fs::read_dir(&d).with_context(|| d.display().to_string())? {
            let p = e?.path();
            if p.is_dir() {
                stack.push(p);
            } else if is_search_log(&p) {
                has_log = true;
            }
        }
        if has_log {
            let name = d.strip_prefix(root).unwrap_or(&d).display().to_string();
            out.push(Profile::read_dir(&name, &d)?);
        }
    }
    out.sort_by(|a, b| a.name.cmp(&b.name));
    Ok(out)
}

/// A search's log: a `*.log`/`*.err` file with a `[search] room` line.
fn is_search_log(p: &Path) -> bool {
    p.extension().is_some_and(|x| x == "log" || x == "err") && std::fs::read_to_string(p).is_ok_and(|t| t.contains("[search] room "))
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
            ("kernels", self.kernels),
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

/// THE ESTIMATE: every sample run (timed), the model applied to every
/// profile under `profiles`, the report printed; `threads` the samples'
/// workers (the profiles' count).
pub fn run(profiles: &Path, fixtures: &Path, threads: Option<usize>) -> Result<()> {
    // The profiles timed the release build: so must the samples.
    anyhow::ensure!(env!("BUILD_PROFILE") == "release", "rewrite estimate run times the RELEASE build (the profiles' own); this is the `{}` build", env!("BUILD_PROFILE"));
    let t0 = std::time::Instant::now();
    let ps = read_profiles(profiles)?;
    anyhow::ensure!(!ps.is_empty(), "{}: no profile", profiles.display());
    let by_name = |n: &str| ps.iter().find(|p| p.name == n).with_context(|| format!("the sample's profile {n} is not in {}", profiles.display()));
    let (mut fwd, mut bwd) = (Vec::new(), Vec::new());
    for s in plan::FORWARD {
        let p = by_name(s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let t = plan::fixture(fixtures, s, p, &settings)?;
        let run = crate::with_arith!(t.run.settings.arith, N => sample::forward::<N>(&t, &s.places(p), false))?;
        let costs = model::ForwardCosts::of(&run.frames, t.run.settings.threads());
        eprintln!("[estimate] {}: kernels {:.2} s, loads {:.2} s, frames {:.2} s", s.name(), run.kernels_s, run.load_s, run.frames.iter().map(|f| f.wall_s).sum::<f64>());
        let memory = model::MemoryCosts::of(&run.frames);
        fwd.push(plan::ForwardMeasured { name: s.name(), profile: s.profile.to_string(), level: s.level, class: plan::Class::of(p, &p.levels[s.level]), costs, memory, run });
        if s.backward {
            let run = crate::with_arith!(t.run.settings.arith, N => sample::backward::<N>(&t, s.horizon(p), false))?;
            eprintln!("[estimate] {} backward: opened in {:.2} s, {} steps in {:.2} s", s.name(), run.load_s, run.steps.len(), run.steps.iter().map(|x| x.read_s + x.pull_s + x.merge_s).sum::<f64>() + run.finish_s);
            bwd.push(plan::BackwardMeasured { name: s.name(), costs: model::BackwardCosts::of(&run) });
        }
    }
    let mut con = Vec::new();
    for s in plan::CONCRETE {
        let p = by_name(s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let route = p.witness.as_deref().with_context(|| format!("{}: no witness", p.name))?;
        let run = crate::with_arith!(settings.arith, N => sample::concrete::<N>(&settings, route, settings.threads(), false))?;
        eprintln!("[estimate] concrete {}: {} steps in {:.2} s", s.profile, run.steps, run.wall_s);
        con.push(plan::ConcreteMeasured { profile: s.profile.to_string(), step_s: run.work_s / run.steps.max(1) as f64, run });
    }
    let mut ker = Vec::new();
    for name in plan::KERNELS {
        let p = by_name(name)?;
        let settings = plan::settings_of(p, threads)?;
        let level = crate::abstraction::Level::parse(&p.levels[0].spec).map_err(|e| anyhow::anyhow!("{name}: {e}"))?;
        let run = crate::settings::Run::new(&settings, level);
        let b = crate::with_arith!(settings.arith, N => crate::compiled::asm_kernel::cold_build::<N>(&run))?;
        eprintln!("[estimate] kernels {name}: {} kernels built cold, trace {:.2} s, assemble {:.2} s on {} workers", b.kernels.len(), b.trace_s, b.assemble_s, b.workers);
        ker.push(plan::KernelMeasured { profile: name.to_string(), costs: model::KernelCosts::of(&b) });
    }
    let threads = crate::settings::Settings { threads, ..Default::default() }.threads();
    let rooms = plan::estimate(&ps, &ker, &fwd, &bwd, &con, threads);
    report::print(&rooms);
    report::print_peaks(&rooms);
    println!("[estimate] {} rooms, {} forward, {} backward and {} concrete samples, {:.1} s", ps.len(), fwd.len(), bwd.len(), con.len(), t0.elapsed().as_secs_f64());
    Ok(())
}

/// THE FIXTURES: every forward sample's built where missing.
pub fn fixtures(profiles: &Path, fixtures: &Path, threads: Option<usize>) -> Result<()> {
    let ps = read_profiles(profiles)?;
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
    let ps = read_profiles(profiles)?;
    let by_name = |n: &str| ps.iter().find(|p| p.name == n).with_context(|| format!("the sample's profile {n} is not in {}", profiles.display()));
    let mut runs: Vec<(String, String)> = Vec::new();
    for s in plan::FORWARD {
        let p = by_name(s.profile)?;
        let t = plan::fixture(fixtures, s, p, &plan::settings_of(p, threads)?)?;
        let run = crate::with_arith!(t.run.settings.arith, N => sample::forward::<N>(&t, &s.places(p), true))?;
        runs.push((s.name(), run.lines));
        if s.backward {
            let run = crate::with_arith!(t.run.settings.arith, N => sample::backward::<N>(&t, s.horizon(p), true))?;
            runs.push((format!("{}-backward", s.name()), run.lines));
        }
    }
    for s in plan::CONCRETE {
        let p = by_name(s.profile)?;
        let settings = plan::settings_of(p, threads)?;
        let route = p.witness.as_deref().with_context(|| format!("{}: no witness", p.name))?;
        let run = crate::with_arith!(settings.arith, N => sample::concrete::<N>(&settings, route, settings.threads(), true))?;
        runs.push((format!("concrete-{}", s.profile.replace('/', "-")), run.lines));
    }
    let mut failed = Vec::new();
    for (name, got) in &runs {
        let path = pins.join(format!("{name}.lines"));
        if pin {
            std::fs::create_dir_all(pins)?;
            std::fs::write(&path, got).with_context(|| path.display().to_string())?;
            println!("[estimate check] {name}: PINNED ({} lines)", got.lines().count());
            continue;
        }
        let want = std::fs::read_to_string(&path).with_context(|| format!("{}: the pin (--pin writes it)", path.display()))?;
        if want == *got {
            println!("[estimate check] {name}: ok ({} lines)", got.lines().count());
        } else {
            println!("[estimate check] {name}: DIFFERS from its pin {}", path.display());
            for l in want.lines() {
                println!("  pinned {l}");
            }
            for l in got.lines() {
                println!("  now    {l}");
            }
            failed.push(name.clone());
        }
    }
    anyhow::ensure!(failed.is_empty(), "the estimate's samples differ from their pins: {} (re-pin only on evidence the sets did not move)", failed.join(", "));
    Ok(())
}
