//! THE ESTIMATE (`rewrite estimate ...`, `celeste_rust::estimate`): total
//! runtime and peak memory across every room, from a few sample frames; its
//! correctness pass.

use anyhow::{Context, Result};
use celeste_rust::estimate::{self, samples::ROUTES, FIXTURES, TRUTH};
use celeste_rust::settings::Settings;
use std::path::PathBuf;

#[derive(clap::Subcommand)]
pub enum Command {
    /// THE ESTIMATE: every sample run and timed, every room's last search
    /// scaled by them, the report - the total and the peak, per room, the
    /// kernels' execution share, the forward by stage.
    Run(RunArgs),
    /// THE TRUTH RENEWED: every room's search in `--from` (one directory per
    /// room, `<category>/<x_y>/`, with its `result.json` and `stats.jsonl`)
    /// and the samples, run and timed now. By the binary that ran the
    /// searches, on the machine that did: the nightly's last step.
    Renew(RenewArgs),
    /// THE FIXTURES: every sample's tree built where missing, read-only.
    Fixtures(Fixtures),
    /// THE CORRECTNESS PASS, outside every timer: each sample's frames run
    /// again, their output fingerprinted by content (new states, hulls,
    /// edges; the backwards' W; the routes' concrete successors) against its
    /// pin (`gates/estimate/NAME.lines`). A difference fails.
    Check(CheckArgs),
    /// THE KERNELS' DIGESTS: every room's every level traced and emitted,
    /// its kernels' IR against its pin (`gates/estimate/kernels.txt`).
    Kernels(KernelsArgs),
    /// THE CONCRETE STEP, PROBED: a route's states, each stepped under every
    /// input class (`--reps` times, on `--threads` workers): a step's worker
    /// time, instructions and cycles, classes and leaves, bytes a state;
    /// `--stages` its split by stage. What the concrete step and the
    /// interpreter are hill-climbed on.
    Probe(ProbeArgs),
}

#[derive(clap::Args)]
pub struct Fixtures {
    /// The fixture store (its format set's directory under it).
    #[arg(long, default_value = FIXTURES)]
    fixtures: PathBuf,
}

#[derive(clap::Args)]
pub struct Truth {
    /// The truth: every room's search, as the nightly ran them.
    #[arg(long, default_value = TRUTH)]
    truth: PathBuf,
}

#[derive(clap::Args)]
pub struct Stores {
    #[command(flatten)]
    truth: Truth,
    #[command(flatten)]
    fixtures: Fixtures,
}

#[derive(clap::Args)]
pub struct RunArgs {
    #[command(flatten)]
    stores: Stores,
    /// The kernel builds scaled too: three rooms' kernel sets built cold
    /// (~3 min more), instead of the builds as they were.
    #[arg(long)]
    startup: bool,
}

#[derive(clap::Args)]
pub struct RenewArgs {
    #[command(flatten)]
    stores: Stores,
    /// The searches.
    #[arg(long)]
    from: PathBuf,
}

#[derive(clap::Args)]
pub struct Pins {
    /// The pins.
    #[arg(long, default_value = "gates/estimate")]
    pins: PathBuf,
    /// Write the pins instead of comparing (only on evidence the sets did
    /// not move; say so in the commit).
    #[arg(long)]
    pin: bool,
}

#[derive(clap::Args)]
pub struct CheckArgs {
    #[command(flatten)]
    fixtures: Fixtures,
    #[command(flatten)]
    pins: Pins,
}

#[derive(clap::Args)]
pub struct KernelsArgs {
    #[command(flatten)]
    truth: Truth,
    #[command(flatten)]
    pins: Pins,
}

#[derive(clap::Args)]
pub struct ProbeArgs {
    /// The route (`100-4_3`, `100-6_1`).
    #[arg(long)]
    sample: String,
    /// The route's states stepped this many times over.
    #[arg(long, default_value_t = 1)]
    reps: usize,
    /// The step's split by stage (`celeste_engine::stages`).
    #[arg(long)]
    stages: bool,
}

pub fn run(run: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Run(a) => estimate::run(&a.stores.truth.truth, &a.stores.fixtures.fixtures, run.threads, a.startup),
        Command::Renew(a) => estimate::renew(&a.from, &a.stores.truth.truth, &a.stores.fixtures.fixtures, run.threads),
        Command::Fixtures(a) => estimate::fixtures(&a.fixtures, run.threads),
        Command::Check(a) => estimate::check(&a.fixtures.fixtures, &a.pins.pins, run.threads, a.pins.pin),
        Command::Kernels(a) => estimate::kernels(&a.truth.truth, &a.pins.pins, run.threads, a.pins.pin),
        Command::Probe(a) => {
            let r = ROUTES.iter().find(|r| r.name == a.sample).with_context(|| format!("no route {}: {:?}", a.sample, ROUTES.iter().map(|r| r.name).collect::<Vec<_>>()))?;
            let s = r.settings(run.threads)?;
            celeste_rust::with_arith!(s.arith, N => r.probe::<N>(&s, a.reps, a.stages))
        }
    }
}
