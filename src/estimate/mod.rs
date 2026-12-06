//! THE ESTIMATE (`rewrite estimate`): total runtime and peak memory across
//! every room, in about 30 s (plans/devloop.md "The estimate"): what every
//! room's search cost last night (the TRUTH, `truth`), scaled by what a few
//! SAMPLE frames (`samples`) cost now against then - the forward's wall and
//! its peak; all else as it was.
//!
//! Correctness is a separate pass (`rewrite estimate check`): each sample's
//! frames run again, untimed, their output fingerprinted by CONTENT and
//! compared with its pin.

pub mod samples;
pub mod truth;

use anyhow::{Context, Result};
use std::path::Path;

use crate::storage::stats::{Stats, S};
use samples::{Sample, ROUTES, SAMPLES};
use truth::{Measured, Room, Samples};

/// The fixture store (not age-cleaned): one directory per file-format set.
pub const FIXTURES: &str = "/var/tmp/celeste-fixtures/estimate";

/// The truth.
pub const TRUTH: &str = "/var/tmp/celeste-truth";

/// Rooms whose level-0 kernel set `--startup` builds cold: the object room
/// with the largest kernels, a typical room, a split-frame one.
const STARTUP: [&str; 3] = ["any/3_0", "any/0_3", "any/6_0"];

/// A ROOM'S ESTIMATE: its search as it was but its forward's wall and peak
/// (times `forward` and `memory`) and its kernel sets' start-up (times `kernels`).
struct Estimate<'a> {
    room: &'a Room,
    forward: f64,
    memory: f64,
    kernels: f64,
}

impl Estimate<'_> {
    fn forward_s(&self) -> f64 {
        self.forward * self.room.forward_s
    }
    fn kernels_s(&self) -> f64 {
        self.kernels * self.room.kernels_s.iter().sum::<f64>()
    }
    /// The rest of its wall, as it was: the arc phase, the known route's
    /// check, the concrete search.
    fn rest_s(&self) -> f64 {
        let r = self.room;
        r.wall_s - r.forward_s - r.l1_s - r.kernels_s.iter().sum::<f64>()
    }
    fn total_s(&self) -> f64 {
        self.kernels_s() + self.room.l1_s + self.forward_s() + self.rest_s()
    }
    fn forward_peak_gb(&self) -> f64 {
        self.memory * self.room.forward_peak_gb
    }
    fn peak_gb(&self) -> f64 {
        let r = self.room;
        self.forward_peak_gb().max(if r.peak_gb > r.forward_peak_gb { r.peak_gb } else { 0.0 })
    }
}

/// The scale of room `room` (`x_y`), from the samples' ratios of now to
/// then: its own room's sample's, else the MEDIAN (a change to one room's
/// search alone moves no other room).
fn scale(room: &str, ratios: &[(&str, f64)]) -> f64 {
    if let Some(own) = ratios.iter().find(|r| r.0 == room) {
        return own.1;
    }
    let mut all: Vec<f64> = ratios.iter().map(|r| r.1).collect();
    all.sort_by(f64::total_cmp);
    all[all.len() / 2]
}

/// THE ESTIMATE: every sample run and timed, every room scaled, the report.
pub fn run(truth: &Path, fixtures: &Path, threads: Option<usize>, startup: bool) -> Result<()> {
    let t0 = std::time::Instant::now();
    let rooms = truth::read(truth)?;
    truth::all_rooms(&rooms)?;
    let then = truth::samples(truth)?;
    let (now, stats) = measure(fixtures, threads)?;
    let ratios = |of: &dyn Fn(&Measured) -> f64| SAMPLES.iter().map(|s| Ok((s.room, of(&now[s.name]) / of(then.get(s.name).with_context(|| format!("{}: not in the truth's samples.json", s.name))?)))).collect::<Result<Vec<_>>>();
    let (walls, peaks) = (ratios(&|m| m.wall_s)?, ratios(&|m| m.peak_gb)?);
    let kernels = if startup { startup_scale(&rooms, threads)? } else { 1.0 };
    let rooms: Vec<Estimate> = rooms.iter().map(|r| Estimate { room: r, forward: scale(r.room(), &walls), memory: scale(r.room(), &peaks), kernels }).collect();
    report(&rooms, &stages(&rooms, &stats, crate::settings::Settings { threads, ..Default::default() }.threads()), &now, &then);
    println!("[estimate] {} rooms, {} samples in {:.1} s", rooms.len(), SAMPLES.len(), t0.elapsed().as_secs_f64());
    Ok(())
}

/// THE TRUTH RENEWED: the searches in `from` (every room's, run by this
/// binary's commit) and the samples as this binary measures them now.
pub fn renew(from: &Path, truth: &Path, fixtures: &Path, threads: Option<usize>) -> Result<()> {
    truth::all_rooms(&truth::read(from)?)?;
    truth::write(from, truth, &measure(fixtures, threads)?.0)
}

/// EVERY SAMPLE RUN AND TIMED, on the release build (the truth's own), and
/// each one's frames' statistics, with its room.
fn measure(fixtures: &Path, threads: Option<usize>) -> Result<(Samples, Vec<(&'static str, Stats)>)> {
    anyhow::ensure!(env!("BUILD_PROFILE") == "release", "the estimate times the RELEASE build (the truth's own); this is the `{}` build", env!("BUILD_PROFILE"));
    println!("[estimate] measuring at load {:.1} (the truth ran on a quiet machine: load inflates every wall)", crate::storage::bench::load_average());
    let (mut out, mut stats) = (Samples::new(), Vec::new());
    for s in SAMPLES {
        let t = s.open(fixtures, threads)?;
        let run = crate::with_arith!(t.run.settings.arith, N => s.forward::<N>(&t, false))?;
        println!("[estimate] {}: kernels {} in {:.2} s, {} steps in {:.2} s", s.name, if run.built { "BUILT (a cache miss: the next run loads them)" } else { "loaded" }, run.kernels_s, run.frames.len(), run.wall_s);
        stats.push((s.room, run.stats));
        out.insert(s.name.to_string(), Measured { wall_s: run.wall_s, instructions: run.instructions, peak_gb: run.peak_gb });
    }
    Ok((out, stats))
}

/// The kernel sets' scale: `STARTUP`'s built cold now, against their
/// searches' own.
fn startup_scale(rooms: &[Room], threads: Option<usize>) -> Result<f64> {
    let (mut now, mut then) = (0.0, 0.0);
    for name in STARTUP {
        let r = rooms.iter().find(|r| r.name == name).with_context(|| format!("{name}: not in the truth"))?;
        anyhow::ensure!(r.cached == 0, "{name}: the truth's search loaded kernels from the cache: no build to compare with");
        let settings = crate::settings::Settings { threads, ..crate::settings::from_logged(&r.flags)? };
        let run = crate::settings::Run::new(&settings, samples::level(&r.levels[0])?);
        let s = crate::with_arith!(settings.arith, N => crate::compiled::asm_kernel::cold_build_s::<N>(&run))?;
        println!("[estimate] kernels {name}: built cold in {s:.2} s, {:.2} s in the truth", r.kernels_s[0]);
        (now, then) = (now + s, then + r.kernels_s[0]);
    }
    Ok(now / then)
}

/// THE FORWARD BY STAGE (seconds, every room). A room's wave's busy time is
/// split as its own sample's is (else as all of them): a phase's worker
/// time per element, by the room's elements (a search does not time its
/// phases). The rest are the truth's own walls, scaled.
fn stages(rooms: &[Estimate], samples: &[(&str, Stats)], workers: usize) -> Vec<(&'static str, f64)> {
    const WAVE: [(&str, &[S], S); 7] = [
        (KERNEL, &[S::PhKernel], S::LanesIn),
        ("kernel input", &[S::PhSetup, S::PhPack], S::LanesIn),
        ("decode", &[S::PhDecode], S::LanesIn),
        ("emit", &[S::PhEmit], S::Emissions),
        ("unit end", &[S::PhUnitEnd], S::Emissions),
        ("re-push", &[S::PhRepush], S::RepushEdges),
        ("regions", &[S::PhRegions, S::PhGather], S::Pushes),
    ];
    const WALLS: [(&str, S); 9] = [
        ("end: keys", S::EndKeys),
        ("end: seal", S::EndSeal),
        ("end: filter", S::EndFilter),
        ("end: absorb", S::EndAbsorb),
        ("end: layer", S::EndLayer),
        ("end: wins", S::EndWins),
        ("end: edge file", S::EndEdgeFile),
        ("ckpt: file", S::CkptFile),
        ("ckpt: check", S::CkptCheck),
    ];
    let mut all = Stats::default();
    samples.iter().for_each(|s| all.merge(&s.1));
    let mut wave = [0.0; WAVE.len()];
    for e in rooms {
        let from = samples.iter().find(|s| s.0 == e.room.room()).map_or(&all, |s| &s.1);
        let work = WAVE.map(|(_, ticks, per)| ticks.iter().map(|&s| from.shown(s)).sum::<f64>() / from.shown(per).max(1.0) * e.room.stats.shown(per));
        let busy = e.forward * e.room.stats.shown(S::Busy) / 1e3 / workers as f64;
        wave.iter_mut().zip(work).for_each(|(w, t)| *w += busy * t / work.iter().sum::<f64>().max(1e-9));
    }
    let sum = |s: S| rooms.iter().map(|e| e.forward * e.room.stats.shown(s)).sum::<f64>() / 1e3;
    let mut out: Vec<(&str, f64)> = WAVE.iter().zip(wave).map(|(w, t)| (w.0, t)).collect();
    out.push(("wave idle", sum(S::Wave) - sum(S::Busy) / workers as f64));
    out.extend(WALLS.map(|(name, s)| (name, sum(s))));
    let known: f64 = out.iter().map(|x| x.1).sum();
    out.push(("other", rooms.iter().map(Estimate::forward_s).sum::<f64>() - known));
    out
}

const KERNEL: &str = "kernel execution";

/// THE REPORT: per room estimated against the truth, the totals, the peaks,
/// the kernels' share, the samples, the forward by stage.
fn report(rooms: &[Estimate], stages: &[(&str, f64)], now: &Samples, then: &Samples) {
    let off = |x: f64, y: f64| if y > 0.0 { format!("{:+.1}%", 100.0 * (x / y - 1.0)) } else { "-".to_string() };
    let mut order: Vec<&Estimate> = rooms.iter().collect();
    order.sort_by(|a, b| b.total_s().total_cmp(&a.total_s()));
    println!("{:<10} {:>9} {:>9} | {:>8} {:>8} | {:>8} {:>8} {:>7} | {:>7} | {:>7} {:>7}", "room", "total s", "truth", "kernels", "level -1", "forward", "truth", "x", "rest", "peak GB", "truth");
    for e in &order {
        println!("{:<10} {:>9.1} {:>9.1} | {:>8.1} {:>8.1} | {:>8.1} {:>8.1} {:>7.3} | {:>7.1} | {:>7.2} {:>7.2}", e.room.name, e.total_s(), e.room.wall_s, e.kernels_s(), e.room.l1_s, e.forward_s(), e.room.forward_s, e.forward, e.rest_s(), e.peak_gb(), e.room.peak_gb);
    }
    let sum = |f: &dyn Fn(&Estimate) -> f64| rooms.iter().map(f).sum::<f64>();
    let (total, truth, forward) = (sum(&|e| e.total_s()), sum(&|e| e.room.wall_s), sum(&|e| e.forward_s()));
    println!("THE FORWARD BY STAGE (estimated, every room):");
    for (name, s) in stages {
        println!("  {name:<16} {s:>9.1} s  {:>5.1}% of the forward  {:>5.1}% of the total", 100.0 * s / forward, 100.0 * s / total);
    }
    let (forward_then, cached, sets) = (sum(&|e| e.room.forward_s), rooms.iter().map(|e| e.room.cached).sum::<usize>(), rooms.iter().map(|e| e.room.levels.len()).sum::<usize>());
    println!("TOTAL s {total:.1}, {truth:.1} in the truth ({}): forward {forward:.1}, {forward_then:.1} in the truth ({}); kernel builds {:.1} ({cached} of the truth's {sets} sets loaded from the cache), level -1 {:.1}, the rest {:.1}", off(total, truth), off(forward, forward_then), sum(&|e| e.kernels_s()), sum(&|e| e.room.l1_s), sum(&|e| e.rest_s()));
    let most = |f: &dyn Fn(&Estimate) -> f64| rooms.iter().map(|e| (f(e), e.room.name.as_str())).fold((0.0, ""), |a, b| if b.0 > a.0 { b } else { a });
    let peak = |what: &str, e: (f64, &str), t: (f64, &str)| println!("{what} over the rooms: {:.2} GB ({}), {:.2} in the truth ({}; {})", e.0, e.1, t.0, t.1, off(e.0, t.0));
    peak("THE SEARCH'S PEAK (its forwards')", most(&|e| e.forward_peak_gb()), most(&|e| e.room.forward_peak_gb));
    peak("THE PEAK (its start-up's too, as it was)", most(&|e| e.peak_gb()), most(&|e| e.room.peak_gb));
    let kernel = stages.iter().find(|s| s.0 == KERNEL).map_or(0.0, |s| s.1);
    println!("KERNEL EXECUTION SHARE (the forward's; the builds are the `kernels` column): {:.2}% of the total ({kernel:.1} s of {total:.1} s), {:.2}% of the forward; the wave's split is the samples'", 100.0 * kernel / total, 100.0 * kernel / forward);
    let samples: Vec<String> = SAMPLES.iter().map(|s| (s.name, &now[s.name], &then[s.name])).map(|(name, a, b)| format!("{name} {:.2} s against {:.2} s {} (instructions {}, peak {:.2} GB {})", a.wall_s, b.wall_s, off(a.wall_s, b.wall_s), a.instructions.zip(b.instructions).map_or("-".into(), |(a, b)| off(a as f64, b as f64)), a.peak_gb, off(a.peak_gb, b.peak_gb))).collect();
    println!("THE SAMPLES' FRAMES against the truth's binary's: {}", samples.join(", "));
}

/// THE FIXTURES: every sample's built where missing.
pub fn fixtures(fixtures: &Path, threads: Option<usize>) -> Result<()> {
    // Every sample is the real game's (`Fixed`).
    SAMPLES.iter().try_for_each(|s: &Sample| s.build::<celeste_core::pico8_num::Pico8Num>(fixtures, threads).with_context(|| s.name))
}

/// THE CORRECTNESS PASS (outside every timer): each sample's frames run
/// again, fingerprinted by CONTENT - a frame's new states, its frontier's
/// hulls, its edges (`ckhash`'s `f`, `h`, `e` lines), against the fixture's
/// own recorded frames and against the sample's pin in `pins` (`NAME.lines`);
/// the backwards' W per step and the routes' concrete successors against
/// theirs. `pin` writes the pins. A difference FAILS, every line shown.
pub fn check(fixtures: &Path, pins: &Path, threads: Option<usize>, pin: bool) -> Result<()> {
    let (mut runs, mut failed): (Vec<(String, String)>, Vec<String>) = (Vec::new(), Vec::new());
    for s in SAMPLES {
        let t = s.open(fixtures, threads)?;
        let run = crate::with_arith!(t.run.settings.arith, N => s.forward::<N>(&t, true))?;
        // The sampled frames ARE the fixture's: the forward's own files hold
        // them (the snapshot, the load and the step checked against it).
        let mut recorded = crate::with_arith!(t.run.settings.arith, N => crate::storage::fingerprint::<N>(&t.dir, &run.frames, true, true, t.run.settings.threads()))?;
        let mut sampled: Vec<&str> = run.lines.lines().collect();
        recorded.sort_unstable();
        sampled.sort_unstable();
        if recorded == sampled {
            println!("[estimate check] {}: {} frames as the fixture's forward made them", s.name, run.frames.len());
        } else {
            println!("[estimate check] {}: the sampled frames DIFFER from the fixture's own:", s.name);
            recorded.iter().for_each(|l| println!("  forward {l}"));
            run.lines.lines().for_each(|l| println!("  sample  {l}"));
            failed.push(format!("{} (against its fixture)", s.name));
        }
        runs.push((s.name.to_string(), run.lines));
        if s.backward {
            runs.push((format!("{}-backward", s.name), crate::with_arith!(t.run.settings.arith, N => samples::backward_lines::<N>(&t, s.horizon(&t)))?));
        }
    }
    for r in ROUTES {
        let s = r.settings(threads)?;
        runs.push((format!("concrete-{}", r.name), crate::with_arith!(s.arith, N => r.lines::<N>(&s))?));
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
/// emitter make of every room's every level, as the truth's searches ran
/// them, against its pin in `pins` (`kernels.txt`; `pin` writes it): what
/// shows that a refactor of either changed nothing.
pub fn kernels(truth: &Path, pins: &Path, threads: Option<usize>, pin: bool) -> Result<()> {
    let mut out = String::new();
    for r in &truth::read(truth)? {
        let settings = crate::settings::Settings { threads, ..crate::settings::from_logged(&r.flags).with_context(|| r.name.clone())? };
        for spec in &r.levels {
            let t = std::time::Instant::now();
            let run = crate::settings::Run::new(&settings, samples::level(spec)?);
            let (n, ir) = crate::with_arith!(settings.arith, N => crate::compiled::ir_digest::<N>(&run)).with_context(|| format!("{} {spec}", r.name))?;
            let line = format!("{} {spec} {n} {ir:016x}", r.name);
            println!("[estimate kernels] {line} ({:.1} s)", t.elapsed().as_secs_f64());
            out += &(line + "\n");
        }
    }
    let moved = crate::check::pin(&pins.join("kernels.txt"), &out, "", pin)?;
    anyhow::ensure!(moved.is_empty(), "the kernels' code moved (re-pin only for a deliberate change):\n{}", moved.join("\n"));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A room takes its own sample's ratio, any other the median: one room's
    /// change (its sample 4x faster) moves no other.
    #[test]
    fn a_room_scales_by_its_own_sample_or_the_median() {
        let r = [("1_0", 1.01), ("3_0", 0.98), ("2_1", 0.99), ("6_0", 0.25), ("6_1", 1.02)];
        assert_eq!((scale("6_0", &r), scale("3_0", &r), scale("4_2", &r)), (0.25, 0.98, 0.99));
    }

    /// Only the forward and its peak scale; a peak the start-up set stays.
    #[test]
    fn a_rooms_rest_stays_as_it_was() {
        let room = Room { wall_s: 100.0, kernels_s: vec![20.0, 10.0], l1_s: 5.0, forward_s: 60.0, peak_gb: 8.0, forward_peak_gb: 8.0, ..Default::default() };
        let e = Estimate { room: &room, forward: 0.5, memory: 1.5, kernels: 1.0 };
        assert_eq!((e.total_s(), e.rest_s(), e.peak_gb()), (70.0, 5.0, 12.0));
        let e = Estimate { room: &room, forward: 1.0, memory: 0.5, kernels: 2.0 };
        assert_eq!((e.total_s(), e.peak_gb()), (130.0, 4.0));
        let startup = Room { peak_gb: 9.0, forward_peak_gb: 0.0, ..room };
        assert_eq!(Estimate { room: &startup, forward: 1.0, memory: 2.0, kernels: 1.0 }.peak_gb(), 9.0);
    }
}
