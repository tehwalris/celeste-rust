//! THE LEVEL -1 TABLE (`search::level_minus_one`, plans/level-minus-one.md):
//! the table alone, and a known solution against it. Every one is the
//! search's table (`level_minus_one::table`).

use anyhow::Result;
use celeste_rust::search::level_minus_one;
use celeste_rust::settings::Settings;

#[derive(clap::Subcommand)]
pub enum Command {
    /// The table as the search builds it (`--level-minus-one H`, which a room
    /// with moving platforms needs: its table is H's): its entries, the start
    /// state's d and its fingerprint (the A/B check of a change to the build).
    Table,
    /// The table against a known solution: none of its states may be too late.
    ///
    /// Its concrete states (reference engine) at every frame f before the
    /// exit, each with the table's d. One too late for `--frames` H (f + d >
    /// H, H the solution's exit frame) is a SOUNDNESS violation of the
    /// table: exits non-zero. An `rnd` fork checks every leaf.
    Check(CheckArgs),
}

#[derive(clap::Args)]
pub struct CheckArgs {
    /// The input bytes: a file in the `tas/` format, or a comma list.
    #[arg(long)]
    inputs: String,
    /// H: the frame the solution exits at (a state with f + d > H is too
    /// late).
    #[arg(long)]
    frames: u32,
}

/// `rewrite l1` under the run's settings `cfg`, in its arithmetic.
pub fn run(cfg: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Table => {
            let t = std::time::Instant::now();
            let table = level_minus_one::table(cfg)?;
            println!("level -1 table: {} entries, start d {}, fingerprint {:016x}, {:.1} s", table.len(), table.start_d, table.fingerprint(), t.elapsed().as_secs_f64());
            Ok(())
        }
        Command::Check(a) => {
            let bytes = celeste_rust::concrete::read_inputs(&a.inputs)?;
            let rep = celeste_rust::with_arith!(cfg.arith, N => level_minus_one::check_route::<N>(&bytes, a.frames, cfg)?);
            print!("{rep}");
            Ok(())
        }
    }
}
