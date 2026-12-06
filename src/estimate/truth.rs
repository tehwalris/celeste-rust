//! THE TRUTH: what every room's search cost when all of them last ran (the
//! nightly), and what the samples cost beside them. A directory:
//! `<category>/<room>/` holds a finished search's `result.json` and
//! `stats.jsonl`, `samples.json` the samples as that night's binary measured
//! them (`rewrite estimate renew`). Machine-local, never committed.

use anyhow::{ensure, Context, Result};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

use crate::search::events::Event;
use crate::search::result::{SearchResult, Verdict};
use crate::storage::stats::{Stats, S};

/// One room's search.
#[derive(Default)]
pub struct Room {
    /// `<category>/<x_y>`.
    pub name: String,
    /// The flags it ran under, its levels.
    pub flags: String,
    pub levels: Vec<String>,
    /// Its wall, and in it: the kernel sets' start-up (per level; `cached`
    /// of them loaded from the kernel cache), level -1's table, the forward.
    pub wall_s: f64,
    pub kernels_s: Vec<f64>,
    pub cached: usize,
    pub l1_s: f64,
    pub forward_s: f64,
    /// Every forward frame's statistics, merged.
    pub stats: Stats,
    /// Its peak (`VmHWM`), and the peak its forward's frames set (0: the
    /// start-up's was higher).
    pub peak_gb: f64,
    pub forward_peak_gb: f64,
}

impl Room {
    pub fn of(name: &str, r: &SearchResult, events: Vec<Event>) -> Result<Room> {
        ensure!(r.verdict == Verdict::Optimal, "{name}: its search ended {:?}", r.verdict);
        let mut room = Room { name: name.to_string(), wall_s: r.wall_s, peak_gb: r.peak_gb, ..Default::default() };
        let (mut warm, mut peaks) = (0.0, Vec::new());
        for e in events {
            match e {
                Event::Settings(flags) if room.flags.is_empty() => room.flags = flags,
                Event::Kernels(k) => room.cached += k.hit as usize,
                Event::LevelMinusOne(s) => room.l1_s += s,
                Event::Warm(s) => warm += s,
                Event::Frame { stats, .. } => {
                    room.stats.merge(&stats);
                    peaks.push(stats.shown(S::Peak));
                }
                Event::Level { spec, .. } => {
                    room.levels.push(spec);
                    room.kernels_s.push(std::mem::take(&mut warm));
                    // The frames raised the process's peak past the start-up's.
                    let (first, last) = (peaks.first().copied().unwrap_or(0.0), peaks.last().copied().unwrap_or(0.0));
                    if last > first {
                        room.forward_peak_gb = last;
                    }
                    peaks.clear();
                }
                _ => {}
            }
        }
        ensure!(!room.levels.is_empty() && peaks.is_empty(), "{name}: frames without their level's end, or no level (a search cut short?)");
        // Frame 1's wall holds its engine's start-up.
        room.forward_s = room.stats.shown(S::Total) / 1e3 - room.kernels_s.iter().sum::<f64>();
        Ok(room)
    }

    /// `x_y`.
    pub fn room(&self) -> &str {
        self.name.rsplit('/').next().unwrap_or(&self.name)
    }
}

/// Every room under `root`, by name.
pub fn read(root: &Path) -> Result<Vec<Room>> {
    let dirs = |d: &Path| -> Result<BTreeSet<std::path::PathBuf>> { Ok(std::fs::read_dir(d).with_context(|| format!("{}: no truth there (every room's search: plans/devloop.md \"The estimate\")", d.display()))?.filter_map(|e| Some(e.ok()?.path())).filter(|p| p.is_dir()).collect()) };
    let mut out = Vec::new();
    for dir in dirs(root)?.iter().map(|c| dirs(c)).collect::<Result<Vec<_>>>()?.iter().flatten() {
        let name = dir.strip_prefix(root)?.display().to_string();
        out.push(Room::of(&name, &SearchResult::read(dir)?, crate::search::events::read(dir)?)?);
    }
    Ok(out)
}

/// `rooms` are exactly the pinned ones (`gates/estimate/kernels.txt`): a lost
/// one would read as a speedup.
pub fn all_rooms(rooms: &[Room]) -> Result<()> {
    let want: BTreeSet<&str> = include_str!("../../gates/estimate/kernels.txt").lines().filter_map(|l| l.split(' ').next()).collect();
    let got: BTreeSet<&str> = rooms.iter().map(|r| r.name.as_str()).collect();
    ensure!(want == got, "the truth's rooms are not gates/estimate/kernels.txt's: lost {:?}, new {:?}", want.difference(&got).collect::<Vec<_>>(), got.difference(&want).collect::<Vec<_>>());
    Ok(())
}

/// A sample as measured: its frames' wall and user instructions (`None`:
/// uncounted), their highest anonymous resident set.
#[derive(Clone, Copy, Serialize, Deserialize)]
pub struct Measured {
    pub wall_s: f64,
    pub instructions: Option<u64>,
    pub peak_gb: f64,
}

/// The samples' measurements by name.
pub type Samples = BTreeMap<String, Measured>;

/// The truth's samples.
pub fn samples(root: &Path) -> Result<Samples> {
    let p = root.join("samples.json");
    serde_json::from_str(&std::fs::read_to_string(&p).with_context(|| p.display().to_string())?).with_context(|| p.display().to_string())
}

/// `root` WRITTEN: the searches in `from`, their two records each, and `samples`.
pub fn write(from: &Path, root: &Path, samples: &Samples) -> Result<()> {
    let new = root.with_extension("new");
    let _ = std::fs::remove_dir_all(&new);
    for r in read(from)? {
        std::fs::create_dir_all(new.join(&r.name))?;
        for path in [crate::search::result::path, crate::search::events::path] {
            std::fs::copy(path(&from.join(&r.name)), path(&new.join(&r.name)))?;
        }
    }
    std::fs::write(new.join("samples.json"), serde_json::to_string_pretty(samples)? + "\n")?;
    if root.exists() {
        ensure!(root.join("samples.json").exists(), "{}: not a truth (no samples.json): not replaced", root.display());
        std::fs::remove_dir_all(root)?;
    }
    std::fs::rename(&new, root).with_context(|| root.display().to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A search's events are its costs: the engines' start-ups apart from the
    /// forward they ran in, the forward's peak where it set the process's.
    #[test]
    fn a_search_reads_as_its_costs() {
        let frame = |frame, ms: u64, peak_gb: f64| {
            let mut stats = Stats::default();
            stats.set(S::Total, ms * 1_000_000);
            stats.set_gb(S::Peak, peak_gb);
            Event::Frame { frame, stats }
        };
        let level = |spec: &str| Event::Level { spec: spec.into(), forward_s: 0.0 };
        let kernels = |hit| Event::Kernels(crate::compiled::KernelSet { hit, ..Default::default() });
        let mut events = vec![Event::Settings("--room 5,3".into()), Event::LevelMinusOne(7.5), kernels(false), Event::Warm(13.0)];
        events.extend([frame(1, 13_000, 2.0), frame(2, 400, 3.0), frame(3, 600, 5.0), level("r0sxn"), Event::Settings("again".into()), kernels(true), frame(1, 10, 6.0), frame(2, 90, 6.0), level("r0sx")]);
        let r = SearchResult { format: crate::search::result::FORMAT, room: (5, 3), level: "r0sxn,r0sx".into(), horizon: 79, ceiling: true, steps_per_frame: 1, levels: Vec::new(), verdict: Verdict::Optimal, optimal: Some(79), witness: None, witness_file: None, witness_path: None, marks: None, wall_s: 30.0, peak_gb: 6.5, error: None, dual: None };
        let room = Room::of("any/5_3", &r, events.clone()).unwrap();
        assert_eq!((room.room(), room.flags.as_str(), room.levels.len(), room.cached), ("5_3", "--room 5,3", 2, 1));
        assert_eq!((room.wall_s, room.l1_s, &room.kernels_s), (30.0, 7.5, &vec![13.0, 0.0]));
        assert!((room.forward_s - 1.1).abs() < 1e-9, "the frames less the engine's start-up: {}", room.forward_s);
        assert_eq!((room.peak_gb, room.forward_peak_gb), (6.5, 5.0), "level 1's frames raised nothing");
        assert!(Room::of("any/5_3", &r, events[..6].to_vec()).is_err(), "a search cut short");
        assert!(Room::of("any/5_3", &SearchResult { verdict: Verdict::Refuted, ..r }, events).is_err());
    }
}
