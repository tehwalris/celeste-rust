//! THE LEVEL -1 TABLE (`search::level_minus_one`, plans/level-minus-one.md):
//! the table alone, its probe against a tree, a known solution against it.
//! Every one is the search's table (`level_minus_one::table`).

use anyhow::{anyhow, Context, Result};
use celeste_rust::search::level_minus_one;
use celeste_rust::settings::Settings;

#[derive(clap::Subcommand)]
pub enum Command {
    /// The table as the search builds it (`--level-minus-one H,S`): its
    /// entries, the start state's d and its fingerprint (the A/B check of a
    /// change to the build).
    Table(TableArgs),
    /// The table against a tree's recorded transitions, steps FROM..=TO
    /// under the horizon STEPS (and the backward's MARKS at that horizon).
    /// The room, the category and every other setting are the TREE's (its
    /// record), never the command line's: a settings flag is refused.
    Probe(ProbeArgs),
    /// STUDY: a cached table against simpler distances.
    Compare {
        #[arg(long)]
        table: std::path::PathBuf,
    },
    /// STUDY: the box distances against a cached table.
    Against {
        #[arg(long)]
        table: std::path::PathBuf,
    },
    /// STUDY: how far one traced frame moves the player, per cell.
    Reach(ReachArgs),
    /// The table against a known solution: none of its states may be too late.
    ///
    /// Its concrete states (reference engine) at every frame f before the
    /// exit, each with the table's d. One too late for `--frames` H (f + d >
    /// H, H the solution's exit frame) is a SOUNDNESS violation of the
    /// table: exits non-zero. An `rnd` fork checks every leaf.
    Check(CheckArgs),
}

#[derive(clap::Args)]
pub struct TableArgs {
    /// The table's speed bound S (px per frame).
    #[arg(long, default_value_t = 5)]
    spd: i32,
}

#[derive(clap::Args)]
pub struct ReachArgs {
    /// Is the player ever in a wall? (One evaluation per pair of whole amounts.)
    #[arg(long)]
    walls: bool,
    #[arg(long, value_parser = celeste_rust::abstraction::Level::parse, default_value = "r0sx")]
    level: celeste_rust::abstraction::Level,
}

#[derive(clap::Args)]
pub struct ProbeArgs {
    /// The table's speed bound S (px per frame).
    #[arg(long, default_value_t = 5)]
    spd: i32,
    /// The tree (a level directory) whose recorded transitions are checked.
    #[arg(long)]
    tree: std::path::PathBuf,
    /// The horizon the tree's states are judged against, in steps.
    #[arg(long)]
    steps: u32,
    /// The first step checked.
    #[arg(long)]
    from_step: u32,
    /// The last step checked.
    #[arg(long)]
    to_step: u32,
    /// The backward's marks at that horizon: a marks file in the tree's key
    /// space (a search's marks record, `<search-dir>/arc.marks.bin` or
    /// `support.marks.bin`, over its final level's tree).
    #[arg(long)]
    marks: Option<std::path::PathBuf>,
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
    /// The table's speed bound S (px per frame).
    #[arg(long, default_value_t = 5)]
    spd: i32,
}

/// `rewrite l1` under the run's settings `cfg`, in its arithmetic.
pub fn run(cfg: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Table(a) => {
            let t = std::time::Instant::now();
            let table = level_minus_one::table(a.spd, cfg)?;
            println!("level -1 table: {} entries, start d {}, fingerprint {:016x}, {:.1} s", table.len(), table.start_d, table.fingerprint(), t.elapsed().as_secs_f64());
            Ok(())
        }
        Command::Compare { table } => {
            print!("{}", celeste_rust::search::l1_study::compare(&table, cfg.room)?);
            Ok(())
        }
        Command::Against { table } => {
            print!("{}", celeste_rust::search::l1_study::against(&table, cfg)?);
            Ok(())
        }
        Command::Reach(a) => {
            let f = if a.walls { celeste_rust::search::l1_study::walls } else { celeste_rust::search::l1_study::displacements };
            print!("{}", f(cfg, a.level)?);
            Ok(())
        }
        Command::Probe(a) => {
            // The table is built for the tree's room and settings, and the
            // tree read in its arithmetic: both from its record.
            let t = celeste_rust::search::tree::TreeDir::open(&a.tree, cfg)?;
            let opts = level_minus_one::Opts { spd_px: a.spd, level_dir: a.tree, ceiling: a.steps, from: a.from_step, to: a.to_step, marks: a.marks, threads: cfg.threads() };
            let cfg = t.run.settings;
            // The tracer recurses through the cart's AST: a big stack.
            let report = std::thread::Builder::new()
                .stack_size(256 * 1024 * 1024)
                .spawn(move || celeste_rust::with_arith!(cfg.arith, N => level_minus_one::probe::<N>(&opts, &cfg)))
                .context("spawn the level -1 probe")?
                .join()
                .map_err(|_| anyhow!("the level -1 probe panicked"))??;
            print!("{report}");
            Ok(())
        }
        Command::Check(a) => {
            let bytes = celeste_rust::concrete::read_inputs(&a.inputs)?;
            let rep = celeste_rust::with_arith!(cfg.arith, N => level_minus_one::check_route::<N>(&bytes, a.frames, a.spd, cfg)?);
            print!("{rep}");
            Ok(())
        }
    }
}
