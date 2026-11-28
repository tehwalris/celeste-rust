//! THE ESTIMATE (`rewrite estimate ...`, `celeste_rust::estimate`): peak
//! memory and total runtime across the profiled rooms, from a few sample
//! frames; its correctness pass; the profiles' breakdown.

use anyhow::Result;
use celeste_rust::estimate::{read_profiles, Phases};
use celeste_rust::settings::Settings;
use std::path::PathBuf;

use celeste_rust::estimate::{FIXTURES, PROFILES};

#[derive(clap::Subcommand)]
pub enum Command {
    /// THE ESTIMATE: every sample run and timed, the cost model applied to
    /// every profiled room, the report - totals, per room and per phase
    /// against what the profiles measured, the forward by stage, the
    /// kernel's share.
    Run(RunArgs),
    /// THE FIXTURES: every forward sample's tree built where missing (its
    /// profile's settings, started for its horizon), read-only.
    Fixtures(Stores),
    /// THE CORRECTNESS PASS, outside every timer: each sample's frames run
    /// again, their output fingerprinted by content (new states, hulls,
    /// edges; a concrete sample's successors) against its pin
    /// (`gates/estimate/NAME.lines`). A difference fails.
    Check(CheckArgs),
    /// THE PROFILES' BREAKDOWN: per room its measured wall by phase (level
    /// -1, kernels, forward, backward, reach, known route, depth-first,
    /// layers, other), the rooms by wall, each phase's share of the total.
    Profiles(ProfilesArgs),
    /// ONE FORWARD SAMPLE: `--frames` frames of a tree from `--step`, timed
    /// per stage: per frame each stage's wall, its driver count and its cost
    /// per element; the hardware counts.
    Sample(SampleArgs),
    /// ONE CONCRETE SAMPLE: a profiled room's states along its route (prefer.txt),
    /// each stepped under every input as the concrete search steps a parent.
    Concrete(ConcreteArgs),
}

#[derive(clap::Args)]
pub struct ConcreteArgs {
    /// The room's profile (its settings and witness).
    #[arg(long)]
    profile: PathBuf,
}

#[derive(clap::Args)]
pub struct SampleArgs {
    #[arg(long)]
    tree: PathBuf,
    /// A profile whose level-0 forward the sample's costs are applied to:
    /// per frame and in total, estimated against measured.
    #[arg(long)]
    against: Option<PathBuf>,
    /// The places: `STEP:FRAMES,...` (FRAMES frames from STEP each).
    #[arg(long, value_parser = parse_places)]
    places: std::vec::Vec<(u32, u32)>,
}

/// `STEP:FRAMES,...`.
fn parse_places(s: &str) -> Result<Vec<(u32, u32)>> {
    s.split(',').map(|p| { let (a, b) = p.split_once(':').unwrap_or((p, "1")); Ok((a.parse()?, b.parse()?)) }).collect()
}

#[derive(clap::Args)]
pub struct Stores {
    /// The profile store.
    #[arg(long, default_value = PROFILES)]
    profiles: PathBuf,
    /// The fixture store (its format set's directory under it).
    #[arg(long, default_value = FIXTURES)]
    fixtures: PathBuf,
}


#[derive(clap::Args)]
pub struct RunArgs {
    #[command(flatten)]
    stores: Stores,
    /// Write the samples' measurements (JSON) here, to evaluate again later.
    #[arg(long)]
    save: Option<PathBuf>,
    /// Evaluate these saved measurements instead of measuring (against the
    /// profile store as it is now).
    #[arg(long)]
    measured: Option<PathBuf>,
    /// START-UP MODELLED too: an object room's kernel set built cold (its
    /// tracing and its kernels' builds refit; ~3 min, outside the 30 s),
    /// instead of start-up as the profiles measured it.
    #[arg(long)]
    startup: bool,
    /// One room's forward in detail instead of the report: per frame
    /// estimated against measured (a profile's name: `any/3_0`).
    #[arg(long)]
    detail: Option<String>,
}
#[derive(clap::Args)]
pub struct CheckArgs {
    #[command(flatten)]
    stores: Stores,
    /// The pins.
    #[arg(long, default_value = "gates/estimate")]
    pins: PathBuf,
    /// Write the pins instead of comparing (only on evidence the sets did
    /// not move; say so in the commit).
    #[arg(long)]
    pin: bool,
}

#[derive(clap::Args)]
pub struct ProfilesArgs {
    /// The profile store.
    #[arg(long, default_value = PROFILES)]
    profiles: PathBuf,
}

pub fn run(run: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Run(a) => celeste_rust::estimate::run(&a.stores.profiles, &a.stores.fixtures, run.threads, a.save.as_deref(), a.measured.as_deref(), a.startup, a.detail.as_deref()),
        Command::Fixtures(a) => celeste_rust::estimate::fixtures(&a.profiles, &a.fixtures, run.threads),
        Command::Check(a) => celeste_rust::estimate::check(&a.stores.profiles, &a.stores.fixtures, &a.pins, run.threads, a.pin),
        Command::Profiles(a) => profiles(&a),
        Command::Concrete(a) => {
            let p = celeste_rust::estimate::profile::Profile::read_dir("", &a.profile)?;
            let s = celeste_rust::settings::from_logged(p.settings.as_deref().unwrap_or(""))?;
            let s = celeste_rust::settings::Settings { threads: run.threads, ..s };
            let route = p.route.as_deref().ok_or_else(|| anyhow::anyhow!("{}: no route (prefer.txt)", a.profile.display()))?;
            let r = celeste_rust::with_arith!(s.arith, N => celeste_rust::estimate::sample::concrete::<N>(&s, route, s.threads(), false))?;
            println!("engines {:.2} s; {} states, {} steps: {:.3} s of work ({:.1} us a step), {:.3} s wall on {} threads", r.engines_s, r.states, r.steps, r.work_s, r.work_s * 1e6 / r.steps.max(1) as f64, r.wall_s, s.threads());
            Ok(())
        }
        Command::Sample(a) => {
            let t = celeste_rust::search::tree::TreeDir::open(&a.tree, run)?;
            celeste_rust::with_arith!(t.run.settings.arith, N => sample::<N>(&t, &a))
        }
    }
}

/// `estimate sample` in the arithmetic of `N`.
fn sample<N: celeste_rust::search::rem::Rem + celeste_rust::compiled::KernelLanes>(t: &celeste_rust::search::tree::TreeDir, a: &SampleArgs) -> Result<()> {
    use celeste_rust::estimate::model::stage_walls;
    let r = celeste_rust::estimate::sample::forward::<N>(t, &a.places, false)?;
    let threads = t.run.settings.threads();
    println!("kernels {:.2} s, loads {:.2} s, page cache {:.2} s; {threads} threads", r.kernels_s, r.load_s, r.cache_s);
    for p in &r.places {
        println!("  step {}: visited {} states ({:.2} B each), frontier {} new ({:.2} B each) and {} old ({:.2} B each)", p.step, p.visited.0, p.visited.1 as f64 / p.visited.0.max(1) as f64, p.frontier.0, p.frontier.1 as f64 / p.frontier.0.max(1) as f64, p.old.0, p.old.1 as f64 / p.old.0.max(1) as f64);
    }
    for f in &r.frames {
        let get = |s| f.stats.get(s) as f64;
        println!("f{:03}: wall {:.3} s, load {:.1}{}", f.frame, f.wall_s, f.load, f.counts.map_or(String::new(), |c| format!(", {:.2} G user instructions, {:.2} G user cycles", c[0] as f64 / 1e9, c[1] as f64 / 1e9)));
        for (stage, s) in stage_walls(&f.stats, threads) {
            let d = stage.driver();
            let n = d.count(get);
            println!("  {:<16} {:>8.2} ms  {:>12.0} {:<16} {:>9.2} ns each", stage.name(), s * 1e3, n, d.name(), if n > 0.0 { s * 1e9 / n } else { 0.0 });
        }
    }
    if let Some(p) = &a.against {
        use celeste_rust::estimate::model::{in_wave, Stage};
        use celeste_rust::storage::stats::S;
        let p = celeste_rust::estimate::profile::Profile::read_dir("", p)?;
        let costs = celeste_rust::estimate::model::ForwardCosts::of(&r.frames, threads);
        let (mut est, mut got) = ([0.0f64; 4], [0.0f64; 4]);
        let ckpt = |s: Stage| matches!(s, Stage::CkptFile | Stage::CkptCheck);
        for f in &p.levels[0].frames {
            let v = costs.frame(|s| f.get(s));
            let part = |keep: &dyn Fn(Stage) -> bool| Stage::ALL.iter().zip(&v).filter(|(s, _)| keep(**s)).map(|x| x.1).sum::<f64>();
            let e = [part(&in_wave), part(&|s| !in_wave(s) && !ckpt(s) && s != Stage::Other), part(&ckpt), part(&|_| true)];
            let warm = if f.frame == 1 { p.levels[0].warm_s } else { 0.0 };
            let g = [f.get(S::Wave) / 1e3, f.get(S::Layer) / 1e3, f.get(S::Ckpt) / 1e3, f.get(S::Total) / 1e3 - warm];
            for k in 0..4 {
                est[k] += e[k];
                got[k] += g[k];
            }
            if f.frame % 10 == 0 {
                println!("f{:03}: estimated wave {:.1} end {:.1} ckpt {:.1} total {:.1} ms; measured {:.1} {:.1} {:.1} {:.1} ms", f.frame, e[0] * 1e3, e[1] * 1e3, e[2] * 1e3, e[3] * 1e3, g[0] * 1e3, g[1] * 1e3, g[2] * 1e3, g[3] * 1e3);
            }
        }
        println!("TOTAL: estimated wave {:.2} end {:.2} ckpt {:.2} total {:.2} s; measured {:.2} {:.2} {:.2} {:.2} s; total {:+.1}%", est[0], est[1], est[2], est[3], got[0], got[1], got[2], got[3], 100.0 * (est[3] / got[3] - 1.0));
    }
    Ok(())
}

/// `estimate profiles`.
fn profiles(a: &ProfilesArgs) -> Result<()> {
    let ps = read_profiles(&a.profiles)?;
    anyhow::ensure!(!ps.is_empty(), "{}: no profile (a directory with a search's log)", a.profiles.display());
    let mut rows: Vec<(String, Phases, f64)> = ps.iter().map(|p| (p.name.clone(), Phases::of(p), p.peak_gb.unwrap_or(0.0))).collect();
    rows.sort_by(|a, b| b.1.wall.total_cmp(&a.1.wall));
    let names: Vec<&str> = rows[0].1.named().iter().map(|x| x.0).collect();
    println!("{:<24} {}  {:>7}", "room", names.iter().map(|n| format!("{n:>9}")).collect::<String>(), "peak GB");
    let mut total = [0.0f64; 10];
    for (name, ph, peak) in &rows {
        let v = ph.named();
        for (t, x) in total.iter_mut().zip(v.iter()) {
            *t += x.1;
        }
        println!("{name:<24} {}  {peak:>7.2}", v.iter().map(|x| format!("{:>9.1}", x.1)).collect::<String>());
    }
    println!("{:<24} {}", "TOTAL s", total.iter().map(|x| format!("{x:>9.1}")).collect::<String>());
    let wall = total[9].max(1e-9);
    println!("{:<24} {}", "share %", total.iter().map(|x| format!("{:>9.1}", 100.0 * x / wall)).collect::<String>());
    celeste_rust::estimate::plan::print_coverage(&ps);
    Ok(())
}
