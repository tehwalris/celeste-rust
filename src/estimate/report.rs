//! THE REPORT: the totals, per room and per phase, estimated against
//! measured; the forward by stage; the kernel's share.

use super::model::Stage;
use super::plan::RoomEstimate;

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
    println!("{:<14} {} | {} | {} | {} | {:>8}  samples", "room", head("total"), head("forward"), head("backward"), head("concrete"), "measured");
    let mut order: Vec<&RoomEstimate> = rooms.iter().collect();
    order.sort_by(|a, b| b.truth.wall.total_cmp(&a.truth.wall));
    let mut sum = [0.0f64; 9];
    for r in &order {
        let (fwd_t, con_t) = (r.truth.forward, r.truth.dfs + r.truth.bfs);
        let v = [r.est.total(), r.truth.wall, r.est.forward, fwd_t, r.est.backward, r.truth.backward, r.est.concrete, con_t, r.est.measured];
        for (s, x) in sum.iter_mut().zip(v) {
            *s += x;
        }
        println!(
            "{:<14} {} | {} | {} | {} | {:>8.1}  {}{}",
            r.name,
            cols(v[0], v[1]),
            cols(v[2], v[3]),
            cols(v[4], v[5]),
            cols(v[6], v[7]),
            v[8],
            r.forward_from.join(","),
            r.concrete_from.as_deref().map_or(String::new(), |c| format!(" concrete {c}")),
        );
    }
    println!("{:<14} {} | {} | {} | {} | {:>8.1}", "TOTAL s", cols(sum[0], sum[1]), cols(sum[2], sum[3]), cols(sum[4], sum[5]), cols(sum[6], sum[7]), sum[8]);
    let (total, forward) = (sum[0].max(1e-9), sum[2].max(1e-9));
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
    println!("KERNEL SHARE: {:.2}% of the estimated total ({kernel:.1} s of {total:.1} s), {:.2}% of the forward", 100.0 * kernel / total, 100.0 * kernel / forward);
}
