//! THE REPORT: the totals, per room and per phase, estimated against
//! measured; the forward by stage; the kernels' execution share (apart
//! from their builds).

use super::model::Stage;
use super::plan::{RoomEstimate, CONTAMINATED};

/// `x` against `truth` as a signed percentage.
fn off(x: f64, truth: f64) -> String {
    if truth > 0.0 {
        format!("{:+6.1}%", 100.0 * (x / truth - 1.0))
    } else {
        "     -".to_string()
    }
}

/// One phase's columns: estimated, measured, off.
fn cols(e: f64, t: f64) -> String {
    format!("{e:>8.1} {t:>8.1} {:>7}", off(e, t))
}

/// The report of `rooms`' estimate, to stdout.
pub fn print(rooms: &[RoomEstimate]) {
    let head = |n: &str| format!("{:>8} {:>8} {:>7}", n, "measured", "off");
    println!("{:<14} {} | {} | {} | {} | {} | {:>8}  samples; the truth's load (its own workers: 16)", "room", head("total"), head("k build"), head("forward"), head("backward"), head("concrete"), "measured");
    let mut order: Vec<&RoomEstimate> = rooms.iter().collect();
    order.sort_by(|a, b| b.truth.wall.total_cmp(&a.truth.wall));
    let mut sum = [0.0f64; 11];
    let mut clean = [0.0f64; 11];
    for r in &order {
        let (fwd_t, con_t) = (r.truth.forward, r.truth.dfs + r.truth.bfs);
        let v = [r.est.total(), r.truth.wall, r.est.kernels, r.truth.kernels, r.est.forward, fwd_t, r.est.backward, r.truth.backward, r.est.concrete, con_t, r.est.measured];
        let contaminated = r.contaminated;
        for k in 0..v.len() {
            sum[k] += v[k];
            if !contaminated {
                clean[k] += v[k];
            }
        }
        println!(
            "{:<14} {} | {} | {} | {} | {} | {:>8.1}  {}{}{}{}",
            r.name,
            cols(v[0], v[1]),
            cols(v[2], v[3]),
            cols(v[4], v[5]),
            cols(v[6], v[7]),
            cols(v[8], v[9]),
            v[10],
            r.forward_from.join(","),
            r.concrete_from.as_deref().map_or(String::new(), |c| format!(" concrete {c}")),
            r.load.map_or(String::new(), |l| format!("; truth at load {l:.0}{}", if contaminated { " CONTAMINATED" } else { "" })),
            format!("; start-up {}", r.startup),
        );
    }
    let total = |name: &str, s: &[f64; 11]| println!("{name:<14} {} | {} | {} | {} | {} | {:>8.1}", cols(s[0], s[1]), cols(s[2], s[3]), cols(s[4], s[5]), cols(s[6], s[7]), cols(s[8], s[9]), s[10]);
    total("TOTAL s", &sum);
    total("CLEAN s", &clean);
    println!("(CLEAN: the rooms whose truth ran alone - its own verdict, else a load under {CONTAMINATED} - the validation; a contaminated truth's walls are inflated by other work)");
    let (total, forward) = (sum[0].max(1e-9), sum[4].max(1e-9));
    // The forward by stage, every room's.
    let mut stages = vec![0.0; Stage::ALL.len()];
    for r in rooms {
        for (a, b) in stages.iter_mut().zip(&r.stages) {
            *a += b;
        }
    }
    println!("THE FORWARD BY STAGE (estimated, every room):");
    for (s, t) in Stage::ALL.iter().zip(&stages) {
        println!("  {:<16} {:>9.1} s  {:>5.1}% of the forward  {:>5.1}% of the total", s.name(), t, 100.0 * t / forward, 100.0 * t / total);
    }
    let kernel = stages[Stage::ALL.iter().position(|s| *s == Stage::Kernel).expect("the kernel stage")];
    println!("KERNEL EXECUTION SHARE (the forward's kernel stage; the kernel BUILDS are the `k build` column): {:.2}% of the estimated total ({kernel:.1} s of {total:.1} s), {:.2}% of the forward", 100.0 * kernel / total, 100.0 * kernel / forward);
}

/// The peaks: per room estimated against measured (`VmHWM`), the
/// forward's alone, and the largest over the rooms.
pub fn print_peaks(rooms: &[RoomEstimate]) {
    let mut order: Vec<&RoomEstimate> = rooms.iter().collect();
    order.sort_by(|a, b| b.peak.1.total_cmp(&a.peak.1));
    println!("PEAK MEMORY (VmHWM, GB):");
    println!("{:<14} {:>8} {:>8} {:>7} | {:>8} {:>8} {:>7}", "room", "peak", "measured", "off", "forward", "measured", "off");
    for r in &order {
        println!("{:<14} {:>8.2} {:>8.2} {:>7} | {:>8.2} {:>8.2} {:>7}", r.name, r.peak.0, r.peak.1, off(r.peak.0, r.peak.1), r.forward_peak.0, r.forward_peak.1, off(r.forward_peak.0, r.forward_peak.1));
    }
    let most = |f: &dyn Fn(&RoomEstimate) -> f64| rooms.iter().map(|r| (f(r), r.name.as_str())).fold((0.0, ""), |a, b| if b.0 > a.0 { b } else { a });
    let (fe, fm) = (most(&|r| r.forward_peak.0), most(&|r| r.forward_peak.1));
    println!("THE SEARCH'S PEAK over the rooms (its forwards'): estimated {:.2} GB ({}), measured {:.2} GB ({}), {}", fe.0, fe.1, fm.0, fm.1, off(fe.0, fm.0));
    let (e, m) = (most(&|r| r.peak.0), most(&|r| r.peak.1));
    println!("THE PEAK over the rooms (the start-up's as measured: a cold kernel build traces in the process): estimated {:.2} GB ({}), measured {:.2} GB ({}), {}", e.0, e.1, m.0, m.1, off(e.0, m.0));
}

/// The forward's estimate in user instructions: what a load-free
/// comparison of two runs quotes.
pub fn print_instructions(rooms: &[RoomEstimate]) {
    let total: f64 = rooms.iter().map(|r| r.forward_instr).sum();
    println!("FORWARD INSTRUCTIONS (user, every thread; the samples' rates): {:.2} T", total / 1e12);
}

/// The forward samples' frames against their profiles' on the same frames:
/// the drift every estimate carries before its model (another machine's
/// load, other code).
pub fn print_samples(forward: &[super::plan::ForwardMeasured]) {
    let parts: Vec<String> = forward.iter().map(|s| format!("{} {:.2} s against {:.2} s {}", s.name, s.walls.0, s.walls.1, off(s.walls.0, s.walls.1).trim())).collect();
    println!("THE SAMPLES' FRAMES against their profiles' (the same frames, before any model): {}", parts.join(", "));
}

/// ONE ROOM IN DETAIL (`estimate run --detail NAME`): per level and frame the
/// forward estimated against measured (wave, frame end, checkpoint, total,
/// ms) and the peak (GB), every `every`th frame and the totals; the level
/// under every sample.
pub fn print_room(p: &super::profile::Profile, forward: &[super::plan::ForwardMeasured]) {
    use crate::storage::stats::S;
    use super::model::{in_wave, Stage};
    for (li, l) in p.levels.iter().enumerate() {
        let Some(s) = super::plan::forward_for(forward, p, li) else { continue };
        println!("ROOM {} level {li} ({}), sample {}:", p.name, l.spec, s.name);
        let base = super::plan::memory_base(l);
        let (mut e_sum, mut m_sum, mut edge_gb) = ([0.0f64; 4], [0.0f64; 4], 0.0);
        // A split room's units: its frames' two steps (`plan::units`), the
        // memory's at the unit's last step.
        let units = super::plan::units(l, p.clock);
        for f in &units {
            let v = super::plan::frame_stages(s, f, li);
            let part = |keep: &dyn Fn(Stage) -> bool| Stage::ALL.iter().zip(&v).filter(|(st, _)| keep(**st)).map(|x| x.1).sum::<f64>() * 1e3;
            let ckpt = |st: Stage| matches!(st, Stage::CkptFile | Stage::CkptCheck);
            let e = [part(&in_wave), part(&|st| !in_wave(st) && !ckpt(st) && st != Stage::Other), part(&ckpt), part(&|_| true)];
            let warm = if f.frame == 1 { l.warm_s * 1e3 } else { 0.0 };
            let m = [f.get(S::Wave), f.get(S::Layer), f.get(S::Ckpt), f.get(S::Total) - warm];
            edge_gb += f.get(S::EdgeBytes);
            let last = l.frames.iter().rev().find(|r| p.clock.frame_of(r.frame) == p.clock.frame_of(f.frame)).unwrap_or(f);
            let (peak, start) = (s.memory.frame(base, |x| last.get(x), edge_gb).1, s.memory.start(base.0, |x| last.get(x)));
            for k in 0..4 {
                e_sum[k] += e[k];
                m_sum[k] += m[k];
            }
            if m[3] >= 0.02 * m_sum[3].max(1.0) || f.frame % 10 == 0 {
                println!("  f{:03}: wave {:>8.0} {:>8.0} | end {:>6.0} {:>6.0} | ckpt {:>5.0} {:>5.0} | total {:>8.0} {:>8.0} ms {:>7} | start {:>6.2} {:>6.2} peak {:>6.2} {:>6.2} GB", f.frame, e[0], m[0], e[1], m[1], e[2], m[2], e[3], m[3], off(e[3], m[3]), start, last.get(S::RssStart), peak, last.get(S::Peak));
            }
        }
        println!("  TOTAL: wave {:.1} {:.1} | end {:.1} {:.1} | ckpt {:.1} {:.1} | total {:.1} {:.1} s {}", e_sum[0] / 1e3, m_sum[0] / 1e3, e_sum[1] / 1e3, m_sum[1] / 1e3, e_sum[2] / 1e3, m_sum[2] / 1e3, e_sum[3] / 1e3, m_sum[3] / 1e3, off(e_sum[3], m_sum[3]));
        // The class's choice against the others: the level under each sample.
        let under: Vec<String> = forward
            .iter()
            .map(|o| {
                let e: f64 = super::plan::forward_stages(o, l, li, p.clock).iter().sum();
                format!("{} {:.1} s {}", o.name, e, off(e * 1e3, m_sum[3]).trim())
            })
            .collect();
        println!("  UNDER EACH SAMPLE: {}", under.join(", "));
    }
}
