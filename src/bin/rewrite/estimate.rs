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
    /// kernels' execution share.
    Run(RunArgs),
    /// THE FIXTURES: every forward sample's tree built where missing (its
    /// profile's settings, started for its horizon), read-only.
    Fixtures(Stores),
    /// THE CORRECTNESS PASS, outside every timer: each sample's frames run
    /// again, their output fingerprinted by content (new states, hulls,
    /// edges; a concrete sample's successors) against its pin
    /// (`gates/estimate/NAME.lines`). A difference fails.
    Check(CheckArgs),
    /// THE KERNELS' DIGESTS: every profiled room's every level traced and
    /// emitted, its kernels' IR against its pin (`gates/estimate/kernels.txt`).
    Kernels(CheckArgs),
    /// THE PROFILES' BREAKDOWN: per room its measured wall by phase (level
    /// -1, kernels, forward, backward, reach, known route, depth-first,
    /// layers, other), the rooms by wall, each phase's share of the total.
    /// `--pin` freezes the rooms and the samples' places
    /// (`gates/estimate/profiles.txt`).
    Profiles(ProfilesArgs),
    /// THE PROFILES CONVERTED, once: every finished search under the store
    /// made before the statistics record (`search::events`) gets its
    /// `stats.jsonl` from its log.
    Convert(ProfilesArgs),
    /// THE CONCRETE STEP, PROBED: a concrete sample's route states, each
    /// stepped under every input class (`--reps` times, on `--workers`):
    /// a step's worker time, instructions and cycles, classes and leaves,
    /// bytes a state; `--stages` its split by stage. What the concrete step
    /// and the interpreter are hill-climbed on.
    Probe(ProbeArgs),
}

#[derive(clap::Args)]
pub struct ProbeArgs {
    /// The profile store.
    #[arg(long, default_value = PROFILES)]
    profiles: PathBuf,
    /// The sample: a profile's name (`100/4_3`), its route its `prefer.txt`.
    #[arg(long)]
    sample: String,
    /// Workers (each its reference engine).
    #[arg(long, default_value_t = 1)]
    workers: usize,
    /// The route's states stepped this many times over.
    #[arg(long, default_value_t = 1)]
    reps: usize,
    /// The step's split by stage (`celeste_engine::stages`).
    #[arg(long)]
    stages: bool,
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
    /// Freeze the rooms and the samples' places as the store has them now (a
    /// deliberate new set: the fixtures are rebuilt and their pins move).
    #[arg(long)]
    pin: bool,
}

pub fn run(run: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Run(a) => celeste_rust::estimate::run(&a.stores.profiles, &a.stores.fixtures, run.threads, a.save.as_deref(), a.measured.as_deref(), a.startup, a.detail.as_deref()),
        Command::Fixtures(a) => celeste_rust::estimate::fixtures(&a.profiles, &a.fixtures, run.threads),
        Command::Check(a) => celeste_rust::estimate::check(&a.stores.profiles, &a.stores.fixtures, &a.pins, run.threads, a.pin),
        Command::Kernels(a) => celeste_rust::estimate::kernels(&a.stores.profiles, &a.pins, run.threads, a.pin),
        Command::Profiles(a) => profiles(&a),
        Command::Convert(a) => celeste_rust::estimate::convert(&a.profiles),
        Command::Probe(a) => {
            let ps = read_profiles(&a.profiles)?;
            let p = ps.iter().find(|p| p.name == a.sample).ok_or_else(|| anyhow::anyhow!("no profile {}", a.sample))?;
            let settings = celeste_rust::estimate::plan::settings_of(p, Some(a.workers))?;
            let route = p.route.as_deref().ok_or_else(|| anyhow::anyhow!("{}: no route", p.name))?;
            println!("[probe] {}: {}", p.name, p.settings.as_deref().unwrap_or(""));
            celeste_rust::with_arith!(settings.arith, N => celeste_rust::estimate::sample::concrete_probe::<N>(&settings, route, a.workers, a.reps, a.stages))
        }
    }
}

/// `estimate profiles`.
fn profiles(a: &ProfilesArgs) -> Result<()> {
    let ps = read_profiles(&a.profiles)?;
    anyhow::ensure!(!ps.is_empty(), "{}: no profile (a directory with a finished search)", a.profiles.display());
    if a.pin {
        std::fs::write("gates/estimate/profiles.txt", celeste_rust::estimate::plan::frozen_text(&ps)?)?;
        println!("frozen: gates/estimate/profiles.txt (built in: rebuild, then `rewrite estimate fixtures`)");
        return Ok(());
    }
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
