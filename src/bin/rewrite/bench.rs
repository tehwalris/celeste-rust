//! THE BENCHMARKS (`rewrite bench ...`): of a finished tree, one forward
//! frame (`frame`: its fingerprints, its files' bytes and its costs) and
//! one backward frame (`backward`), each repeatable; of a start room, the
//! kernel build (`kernels`: each kernel's size and `llc`'s cost).

use anyhow::{Context, Result};
use celeste_rust::frame::FrameStep;
use celeste_rust::search::rem::Rem;
use celeste_rust::search::tree::TreeDir;
use celeste_rust::settings::Settings;
use std::path::PathBuf;


#[derive(clap::Subcommand)]
pub enum Command {
    /// ONE FORWARD FRAME of a tree, F -> F+1, repeatably.
    ///
    /// The forward as it stood after `--step` F (`ForwardState::at`: the
    /// tree's visited set, transfers and level -1 filter at F;
    /// later frames ignored) runs the wave of F+1 `--reps` times, the edges
    /// into a scratch dir. Prints (stdout, the same every rep, else an
    /// error) `ckhash`'s lines for F+1 - `f{F+1}` of the new states,
    /// `h{F+1}` of the frontier, with `--edges` `e{F+1}` of the edges, with
    /// `--checkpoint` `b{F+1}` over the bytes of the frame's files - so a
    /// tree extended past F checks it; per rep (stderr) the wave, the
    /// frame's end walls and the workers' phases; `kernel lanes: ... missed
    /// 0`. Its PIN: `--expect FILE` (the lines, those of the kinds this run
    /// prints), compared and every difference shown, or written with
    /// `--pin`.
    Frame(FrameArgs),
    /// ONE BACKWARD FRAME of the arc phase, W_F from W_{F+1}, repeatably.
    ///
    /// A finished search tree's edge files to `--steps` opened (timed),
    /// the winning sets pushed down to `W_{F+1}`, then `W_F` from them
    /// `--reps` times from a copy. Prints (stdout) `W_F`'s fingerprint as
    /// the arc gate's line (`[gate] hH W fF count hash`, over each node's
    /// (shape, key, cell) and its set), the same every rep; per rep the
    /// read, pull and merge walls.
    Backward(BackwardArgs),
    /// THE KERNEL BUILD of the start room at one `--level`, no tree: the
    /// walk and the lowering as the search's build runs them (no kernel
    /// cache), then each kernel emitted and, with `--llc`, built ONE AT A
    /// TIME (`llc`'s wall time its own). Prints (stdout) a TSV line per
    /// kernel: its symbol, region, fused and live nodes, bodies, roots, IR
    /// bytes, the parts it is cut into and `llc`'s seconds; then the total
    /// and the largest. A kernel over the budget (refused by the build) is
    /// reported, not built. `--ir DIR` keeps each kernel's IR
    /// (`DIR/<symbol>.ll`; a kernel cut into parts also whole,
    /// `<symbol>.whole.ll`, for the cut's comparison; one over the budget
    /// only whole).
    Kernels(KernelsArgs),
}

#[derive(clap::Args)]
pub struct FrameArgs {
    #[command(flatten)]
    tree: crate::TreeArg,
    /// The step F to run F -> F+1 from (default: the tree's last).
    #[arg(long)]
    step: Option<u32>,
    /// Run the wave this many times, each from a copy (every rep's lines must
    /// agree).
    #[arg(long, default_value_t = 1)]
    reps: usize,
    /// Record the frame's edges (into the run's scratch dir, `Scratch`,
    /// cleared per rep), as the search's forward does.
    #[arg(long)]
    edges: bool,
    /// The printed lines must be this pinned file's (but its `e` without
    /// `--edges`, its `b` without `--checkpoint`); with `--pin`: written to it.
    #[arg(long)]
    expect: Option<PathBuf>,
    /// Compare no `b` line (the files' bytes), only the states, hulls and
    /// edges: while a storage format is changing, never at a merge.
    #[arg(long, requires = "expect", conflicts_with = "pin")]
    content: bool,
    /// Write `--expect` instead of comparing (a re-pin: only on evidence,
    /// said in the commit).
    #[arg(long)]
    pin: bool,
    /// Checkpoint each rep's frame as the forward does (the frame file,
    /// read back and checked),
    /// into the scratch dir, timed; prints the `b{F+1}` line (needs
    /// `--edges`).
    #[arg(long)]
    checkpoint: bool,
    /// A profile of the steps alone: `perf record -D -1 --control
    /// fifo:CTL,ACK ...` is enabled around each rep's step (not the tree's
    /// load, the kernels' build or the fingerprints) through its control
    /// and ack fifos, `CTL,ACK`.
    #[arg(long, value_name = "CTL,ACK")]
    perf_control: Option<String>,
    /// Each phase's instructions and cycles (`bench::count_phases`: every
    /// thread's counters read at the phase timers, ~0.2-0.5% of the step's
    /// instructions; off, the step counts as the perf tier pins it).
    #[arg(long)]
    phase_counts: bool,
}

#[derive(clap::Args)]
pub struct BackwardArgs {
    #[command(flatten)]
    tree: crate::TreeArg,
    /// The search's horizon, in steps (default: the tree's last); the graph
    /// and the winning sets are built for it.
    #[arg(long)]
    steps: Option<u32>,
    /// The step F whose winning sets are computed (from F+1's).
    #[arg(long)]
    step: u32,
    /// Compute W_F this many times, each from a copy.
    #[arg(long, default_value_t = 1)]
    reps: usize,
}

#[derive(clap::Args)]
pub struct KernelsArgs {
    /// The level (`Level::parse`, e.g. `r0sxn`).
    #[arg(long, value_parser = celeste_rust::abstraction::Level::parse, default_value = "r0sx")]
    level: celeste_rust::abstraction::Level,
    /// Write each function's IR to this directory.
    #[arg(long)]
    ir: Option<PathBuf>,
    /// Build each function (`llc`, `as`, `ld`), timed.
    #[arg(long)]
    llc: bool,
}

/// `bench ...` under the run's settings `run`.
pub fn run(run: &Settings, c: Command) -> Result<()> {
    match c {
        Command::Frame(a) => {
            let t = a.tree.open(run)?;
            celeste_rust::with_arith!(t.run.settings.arith, N => bench_frame::<N>(&t, &a))
        }
        Command::Backward(a) => {
            let t = a.tree.open(run)?;
            let horizon = t.frame(a.steps)?;
            celeste_rust::with_arith!(t.run.settings.arith, N => bench_backward::<N>(&t, horizon, a.step, a.reps))
        }
        Command::Kernels(a) => {
            let run = celeste_rust::settings::Run::new(run, a.level);
            celeste_rust::with_arith!(run.settings.arith, N => bench_kernels::<N>(&run, &a))
        }
    }
}

/// `bench kernels` in the arithmetic of `N`.
fn bench_kernels<N: celeste_rust::compiled::KernelLanes>(run: &celeste_rust::settings::Run, a: &KernelsArgs) -> Result<()> {
    println!("sym\tregion\tkernels\tfused\tbodies\troots\tir_bytes\tparts\tllc_s");
    let (mut n, mut ir, mut secs, mut refused) = (0usize, 0usize, 0f64, 0usize);
    let mut largest: Option<(usize, String)> = None;
    let mut slowest: Option<(f64, String)> = None;
    celeste_rust::compiled::bench_build::<N>(run, a.ir.as_deref(), a.llc, |k| {
        let region = k.region.map_or("-".to_string(), |r| format!("{},{}", r.ix, r.iy));
        let s = k.llc.map_or("-".to_string(), |s| format!("{s:.3}"));
        let parts = k.refused.map_or(k.parts.to_string(), |live| format!("REFUSED ({live} live)"));
        println!("{}\t{region}\t{}\t{}\t{}\t{}\t{}\t{parts}\t{s}", k.sym, k.kernels, k.fused_nodes, k.bodies, k.roots, k.ir_bytes);
        n += 1;
        refused += k.refused.is_some() as usize;
        ir += k.ir_bytes;
        if largest.as_ref().is_none_or(|(b, _)| k.ir_bytes > *b) {
            largest = Some((k.ir_bytes, k.sym.clone()));
        }
        if let Some(s) = k.llc {
            secs += s;
            if slowest.as_ref().is_none_or(|(t, _)| s > *t) {
                slowest = Some((s, k.sym.clone()));
            }
        }
        Ok(())
    })?;
    let (lb, ls) = largest.unwrap_or_default();
    print!("# {n} functions ({refused} over the budget), IR {:.1} MB, largest {:.1} MB ({ls})", ir as f64 / 1e6, lb as f64 / 1e6);
    match slowest {
        Some((t, s)) => println!("; llc {secs:.1} s, slowest {t:.1} s ({s})"),
        None => println!(),

    }
    Ok(())
}

/// `bench frame` in the arithmetic of `N`.
fn bench_frame<N: Rem + celeste_rust::compiled::KernelLanes>(t: &TreeDir, a: &FrameArgs) -> Result<()> {
    let (run, dir) = (&t.run, &t.dir);
    let cfg = &*run.settings;
    let (edges, checkpoint, reps) = (a.edges, a.checkpoint, a.reps);
    anyhow::ensure!(!checkpoint || edges, "--checkpoint needs --edges (the frame's files as the forward writes them)");
    anyhow::ensure!(!a.pin || a.expect.is_some(), "--pin writes --expect: give it");
    anyhow::ensure!(!a.pin || a.expect.is_none() || checkpoint, "--pin --expect: a pin holds every line (--edges --checkpoint)");
    let frame = t.frame(a.step)?;
    let engine = celeste_rust::compiled::Kernels::<N>::new(run)?;
    let t = std::time::Instant::now();
    engine.warm();
    let t_kernels = t.elapsed().as_secs_f64();
    eprintln!("[bench] kernels built: rss {:.2} GB", celeste_rust::metrics::current_rss_gb());
    let t = std::time::Instant::now();
    let mut st = celeste_rust::frame::ForwardState::<N>::at(dir, frame, run)?;
    eprintln!(
        "[bench] kernels built in {t_kernels:.2} s; f{frame} loaded in {:.2} s: {} lanes in {} entries ({:.3} GB, {:.2} B a state) and {} old states, visited {} states in {} entries ({:.3} GB, {:.2} B a state); {} threads; rss {:.2} GB",
        t.elapsed().as_secs_f64(),
        st.frontier().new.states(),
        st.frontier().new.entries(),
        st.frontier().new.alloc_bytes() as f64 / 1e9,
        st.frontier().new.alloc_bytes() as f64 / st.frontier().new.states().max(1) as f64,
        st.frontier().old_states(),
        st.visited_len(),
        st.visited().entries(),
        st.visited().alloc_bytes() as f64 / 1e9,
        st.visited().alloc_bytes() as f64 / st.visited_len().max(1) as f64,
        cfg.threads(),
        celeste_rust::metrics::current_rss_gb()
    );
    let scratch_dir = celeste_rust::storage::bench::Scratch::new("bench-frame")?;
    let scratch = scratch_dir.path();
    let mut lines: Option<String> = None;
    let mut costs: Vec<celeste_rust::storage::bench::Rep> = Vec::new();
    let counters = celeste_rust::storage::bench::Counters::open().map(celeste_rust::storage::bench::count_steps);
    if counters.is_some() && a.phase_counts {
        celeste_rust::storage::bench::count_phases();
    }
    let mut perf = a.perf_control.as_deref().map(PerfControl::open).transpose()?;
    for rep in 0..reps {
        let _ = std::fs::remove_dir_all(scratch);
        // A rep runs on a copy of the state; the last on the state itself
        // (no copy beside it).
        let mut copy;
        let s = if rep + 1 < reps {
            copy = st.clone();
            &mut copy
        } else {
            &mut st
        };
        let (ckpt, edges_dir) = (scratch.join("ckpt"), scratch.join("edges"));
        perf.as_mut().map(|p| p.send("enable")).transpose()?;
        let timed = celeste_rust::storage::bench::timed_step(counters, cfg.threads(), || s.step(&engine, edges.then_some(edges_dir.as_path()), checkpoint.then_some(ckpt.as_path()), None))?;
        perf.as_mut().map(|p| p.send("disable")).transpose()?;
        // The step's own user instructions (every thread; the perf tier's).
        let counted = timed.rep.counts.map_or(String::new(), |c| format!(" | {} instructions", c[0]));
        eprintln!("[bench] rep {rep}: {} | rep {:.0} ms{counted}", timed.rep.stats.line(), timed.wall_s * 1e3);
        costs.push(timed.rep);
        let out = s.lines(edges.then_some(scratch), checkpoint.then_some(scratch), cfg.threads())?;
        match &lines {
            None => print!("{out}"),
            Some(first) => anyhow::ensure!(*first == out, "rep {rep} differs from rep 0:\n{out}against\n{first}"),
        }
        if rep == 0 {
            celeste_rust::compiled::print_kernel_stats(&costs[0].stats)?;
        }
        lines = Some(out);
    }
    celeste_rust::storage::bench::print_cost(frame + 1, &costs);
    if let (Some(path), Some(out)) = (&a.expect, &lines) {
        let omit = if !edges { "eb" } else if !checkpoint || a.content { "b" } else { "" };
        pinned(path, out, omit, a.pin)?;
    }
    Ok(())
}

/// `perf record`'s control (`--perf-control CTL,ACK`): a command written to
/// its control fifo, its ack awaited on the other.
struct PerfControl {
    ctl: std::fs::File,
    ack: std::io::BufReader<std::fs::File>,
}

impl PerfControl {
    fn open(fifos: &str) -> Result<PerfControl> {
        let (ctl, ack) = fifos.split_once(',').ok_or_else(|| anyhow::anyhow!("--perf-control CTL,ACK: two fifos, not `{fifos}`"))?;
        let ctl = std::fs::OpenOptions::new().write(true).open(ctl).with_context(|| format!("perf's control fifo {ctl}"))?;
        let ack = std::io::BufReader::new(std::fs::File::open(ack).with_context(|| format!("perf's ack fifo {ack}"))?);
        Ok(PerfControl { ctl, ack })
    }

    fn send(&mut self, cmd: &str) -> Result<()> {
        use std::io::{BufRead, Write};
        writeln!(self.ctl, "{cmd}")?;
        let mut line = String::new();
        self.ack.read_line(&mut line)?;
        // perf ends an ack with a NUL, which the next read begins with.
        let got = line.trim_matches(|c: char| c.is_whitespace() || c == '\0');
        anyhow::ensure!(got == "ack", "perf answered `{got}` to `{cmd}`");
        Ok(())
    }
}

/// A PIN (`check::pin`) without the kinds in `omit`: passes as pinned, or
/// written (`pin`).
pub(crate) fn pinned(path: &std::path::Path, got: &str, omit: &str, pin: bool) -> Result<()> {
    let moved = celeste_rust::check::pin(path, got, omit, pin)?;
    if pin {
        eprintln!("[bench] re-pinned {}", path.display());
    }
    anyhow::ensure!(moved.is_empty(), "{}: not as pinned (re-pin with --pin only on evidence):\n{}", path.display(), moved.join("\n"));
    Ok(())
}

/// `bench backward` of `frame` in the arithmetic of `N`, the winning sets
/// for `horizon`.
fn bench_backward<N: Rem>(tree: &TreeDir, horizon: u32, frame: u32, reps: usize) -> Result<()>
where
    N::C: celeste_rust::check::gate::GateWord,
{
    let cfg = &tree.run.settings;
    anyhow::ensure!(frame < horizon, "--step {frame}: below the horizon {horizon}");
    let t = std::time::Instant::now();
    let seeds = celeste_rust::search::backward::Seeds::<N>::load(&tree.dir, horizon)?;
    let content = seeds.space.content_hash();
    eprintln!("[bench backward] h{horizon}'s edge files opened in {:.2} s: {} win rows, {} edges; {} threads", t.elapsed().as_secs_f64(), seeds.wins.len(), seeds.store.edges, cfg.threads());
    let mut first: Option<String> = None;
    for rep in 0..reps {
        // Each rep pushes W down to F+1 afresh, then times the step to W_F.
        let t = std::time::Instant::now();
        let mut c = celeste_rust::search::backward::Backward::new(&seeds.store, seeds.store.pairs(), &seeds.wins, horizon, cfg.threads());
        for f in (frame + 1..horizon).rev() {
            c.step(f)?;
        }
        if rep == 0 {
            eprintln!("[bench backward] W from f{horizon} down to f{} in {:.2} s", frame + 1, t.elapsed().as_secs_f64());
        }
        let before = c.walls();
        let t = std::time::Instant::now();
        c.step(frame)?;
        let wall = t.elapsed();
        let after = c.walls();
        let (n, acc) = celeste_rust::check::gate::w_line(&seeds, &content, &c);
        let ms = |k: usize| (after[k] - before[k]).as_secs_f64() * 1e3;
        eprintln!("[bench backward] rep {rep}: W f{frame} in {:.1} ms (read {:.1}, pull {:.1}, merge {:.1} ms)", wall.as_secs_f64() * 1e3, ms(0), ms(1), ms(2));
        let line = format!("[gate] h{horizon} W f{frame:03} {n} {acc:016x}");
        match &first {
            None => println!("{line}"),
            Some(l) => anyhow::ensure!(*l == line, "rep {rep} differs from rep 0: {line} against {l}"),
        }
        first = Some(line);
    }
    Ok(())
}
