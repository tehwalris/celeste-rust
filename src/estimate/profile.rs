//! A ROOM'S PROFILE: what one `rewrite search` did, read back from its
//! statistics (`search::events`, `stats.jsonl`) and `result.json` - per
//! forward frame its statistics, per backward step the arc phase's, the
//! concrete search's depth-first try and layers, the start-up's walls and
//! the memory at the phase boundaries. These are the COUNTS the estimate
//! multiplies by the samples' costs, and the measured walls and peaks it is
//! validated against. A search's counts are a function of the search
//! (plans/architecture.md: every file is byte-identical at any thread
//! count), so a profile stays valid until a deliberate semantic change; its
//! walls and peaks are the code's that ran it.

use anyhow::{bail, Context, Result};
use std::path::Path;

use crate::search::backward::A;
use crate::search::events::Event;
use crate::storage::stats::{Stats, S};

/// One forward frame's statistics.
#[derive(Clone, Copy)]
pub struct FrameRow {
    pub frame: u32,
    pub stats: Stats,
}

impl FrameRow {
    pub fn get(&self, s: S) -> f64 {
        self.stats.shown(s)
    }
}

/// One backward step's statistics.
#[derive(Clone, Copy)]
pub struct ArcRow {
    pub stats: crate::search::backward::ArcStats,
}

impl ArcRow {
    pub fn get(&self, s: A) -> f64 {
        self.stats.shown(s)
    }
}

/// A level of the search: its forward's frames, its arc phase.
#[derive(Clone, Default)]
pub struct LevelProfile {
    /// The level's spec (`r0sxn`).
    pub spec: String,
    pub frames: Vec<FrameRow>,
    /// The forward's wall.
    pub forward_s: f64,
    /// The engine's builds before its waves, inside those frames' `total_ms`.
    pub warm_s: f64,
    pub arc: Vec<ArcRow>,
    /// The backward's wall (the steps and its finish), the reach's, the
    /// known route's check's.
    pub backward_s: f64,
    pub reach_s: f64,
    pub known_s: f64,
    /// W at the arc phase's end: its nodes and spans.
    pub w_nodes: u64,
    pub w_spans: u64,
}

/// One breadth-first layer of the concrete search.
#[derive(Clone, Debug)]
pub struct LayerRow {
    pub before: u64,
    /// The layer's own steps.
    pub steps: u64,
    pub s: f64,
    pub rss_gb: f64,
}

/// The concrete search (the last level).
#[derive(Clone, Debug, Default)]
pub struct ConcreteProfile {
    pub dfs_steps: u64,
    pub dfs_s: f64,
    pub layers: Vec<LayerRow>,
}

/// The memory at a phase boundary (`metrics::mem_phase`).
#[derive(Clone, Debug)]
pub struct MemRow {
    pub tag: String,
    pub anon_gb: f64,
    pub phase_peak_gb: f64,
    pub file_gb: f64,
}

pub use crate::compiled::KernelSet;

/// The start-up: the kernel sets (built or loaded), the level -1 table.
#[derive(Clone, Debug, Default)]
pub struct Startup {
    pub kernels: Vec<KernelSet>,
    /// The level -1 table's wall (`None`: no table), and whether it was
    /// read from its cache.
    pub l1_build_s: Option<f64>,
    pub l1_read: bool,
}

/// A ROOM'S PROFILE: one search.
#[derive(Clone, Default)]
pub struct Profile {
    /// Its name: the category and the room as the profile store names them
    /// (`any/1,0`).
    pub name: String,
    pub levels: Vec<LevelProfile>,
    pub concrete: Option<ConcreteProfile>,
    pub startup: Startup,
    pub mem: Vec<MemRow>,
    /// `result.json`'s wall and peak (`VmHWM`).
    pub wall_s: Option<f64>,
    /// The profile store's `profile.json` total, where it has one: the
    /// process's wall (its start and end included).
    pub process_wall_s: Option<f64>,
    /// The 1-minute load averaged over the search (`timeline.tsv`): above
    /// its own workers, other work ran beside it and its walls are
    /// inflated.
    pub load: Option<f64>,
    /// The truth's own verdict on it (`profile.json`'s `load.contaminated`:
    /// other processes busy on more than 4 CPUs in a quarter of its
    /// samples), where it has one.
    pub contaminated: Option<bool>,
    pub peak_gb: Option<f64>,
    /// The run's flags not at their defaults (`settings::from_logged`), and
    /// its clock (`result.json`'s steps a frame).
    pub settings: Option<String>,
    pub clock: crate::settings::Clock,
    /// `result.json`'s levels (`--level`) and horizon (frames).
    pub level: String,
    pub horizon: u32,
    /// A ROUTE through the room (the concrete sample's): the PUBLIC
    /// community TAS the search preferred (`prefer.txt` beside the log),
    /// never our own witness (an unsubmitted route stays private).
    pub route: Option<Vec<u8>>,
}

impl Profile {
    /// A search's events (`search::events`) and its record, under the name
    /// `name`.
    pub fn of(name: &str, events: Vec<Event>, r: &crate::search::result::SearchResult) -> Result<Profile> {
        let mut p = Profile {
            name: name.to_string(),
            wall_s: Some(r.wall_s),
            peak_gb: Some(r.peak_gb),
            clock: crate::settings::Clock { per_frame: r.steps_per_frame },
            level: r.level.clone(),
            horizon: r.horizon,
            ..Default::default()
        };
        let mut cur = LevelProfile::default();
        // The concrete search's steps so far (its layers count their own).
        let mut so_far = 0u64;
        for e in events {
            match e {
                Event::Settings(flags) => {
                    p.settings.get_or_insert(flags);
                }
                Event::Kernels(k) => p.startup.kernels.push(k),
                Event::LevelMinusOne(s) => p.startup.l1_build_s = Some(s),
                Event::LevelMinusOneRead => p.startup.l1_read = true,
                Event::Warm(s) => cur.warm_s += s,
                Event::Frame { frame, stats } => cur.frames.push(FrameRow { frame, stats }),
                Event::Level { spec, forward_s } => p.levels.push(LevelProfile { spec, forward_s, ..std::mem::take(&mut cur) }),
                Event::Arc { stats, .. } => p.last_level()?.arc.push(ArcRow { stats }),
                Event::Backward(s) => p.last_level()?.backward_s = s,
                Event::W { nodes, spans } => {
                    let l = p.last_level()?;
                    (l.w_nodes, l.w_spans) = (nodes, spans);
                }
                Event::Reach(s) => p.last_level()?.reach_s = s,
                Event::Known(s) => p.last_level()?.known_s = s,
                Event::Concrete => {
                    p.concrete.get_or_insert_with(ConcreteProfile::default);
                }
                Event::DepthFirst { steps, s } => {
                    let c = p.concrete.get_or_insert_with(ConcreteProfile::default);
                    (c.dfs_steps, c.dfs_s) = (steps, s);
                }
                Event::Layer { before, steps_so_far, s, rss_gb, .. } => {
                    p.concrete.get_or_insert_with(ConcreteProfile::default).layers.push(LayerRow { before, steps: steps_so_far.saturating_sub(so_far), s, rss_gb });
                    so_far = steps_so_far;
                }
                Event::Mem { tag, anon_gb, phase_peak_gb, file_gb } => p.mem.push(MemRow { tag, anon_gb, phase_peak_gb, file_gb }),
            }
        }
        anyhow::ensure!(cur.frames.is_empty(), "{name}: a level's frames after its last level's end (a search cut short?)");
        Ok(p)
    }

    fn last_level(&mut self) -> Result<&mut LevelProfile> {
        match self.levels.last_mut() {
            Some(l) => Ok(l),
            None => bail!("an arc phase's event before any level's forward"),
        }
    }

    /// The profile of room directory `dir` (named `name`): its statistics
    /// and its `result.json`, the profile store's `profile.json` and
    /// `timeline.tsv` where it has them, its route (`prefer.txt`).
    pub fn read_dir(name: &str, dir: &Path) -> Result<Profile> {
        let result = crate::search::result::SearchResult::read(dir)?;
        let mut p = Profile::of(name, crate::search::events::read(dir)?, &result)?;
        if dir.join("prefer.txt").exists() {
            p.route = Some(crate::concrete::read_inputs(&dir.join("prefer.txt").display().to_string())?);
        }
        let pj = dir.join("profile.json");
        if pj.exists() {
            let v: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&pj)?).with_context(|| pj.display().to_string())?;
            p.process_wall_s = v["totals"]["wall_s"].as_f64();
            p.contaminated = v["load"]["contaminated"].as_bool();
        }
        let tl = dir.join("timeline.tsv");
        if let Ok(text) = std::fs::read_to_string(&tl) {
            let mut lines = text.lines();
            let col = lines.next().and_then(|h| h.split('\t').position(|c| c == "load1"));
            if let Some(col) = col {
                let v: Vec<f64> = lines.filter_map(|l| l.split('\t').nth(col)?.parse().ok()).collect();
                p.load = (!v.is_empty()).then(|| v.iter().sum::<f64>() / v.len() as f64);
            }
        }
        Ok(p)
    }

    /// The forward's time: every level's frames' `total_ms`, less the
    /// engines' builds inside them (start-up's).
    pub fn forward_s(&self) -> f64 {
        self.levels.iter().map(|l| l.frames.iter().map(|f| f.get(S::Total)).sum::<f64>() / 1e3 - l.warm_s).sum()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::search::result::{SearchResult, Verdict};

    /// A search's statistics read back with its record: the levels' frames
    /// and arc steps, the concrete search (its layers' own steps), the
    /// start-up, the memory.
    #[test]
    fn a_search_reads_back() {
        let dir = crate::testutil::TestDir::new("estimate-profile");
        std::fs::create_dir_all(&dir).unwrap();
        // `total_ms` in ns.
        let frame = |frame, stats: &[(S, u64)]| {
            let mut st = Stats::default();
            for &(s, v) in stats {
                st.set(s, v);
            }
            Event::Frame { frame, stats: st }
        };
        let mut arc = crate::search::backward::ArcStats::default();
        arc.set(A::InEdges, 31);
        let events = vec![
            Event::Settings("--room 5,3 --level-minus-one 79,5".into()),
            Event::LevelMinusOne(123.4),
            Event::Kernels(KernelSet { kernels: 407, fused: 1547633, ..Default::default() }),
            Event::Warm(13.6),
            frame(1, &[(S::Emissions, 1), (S::Total, 13_600_000_000)]),
            frame(2, &[(S::Emissions, 17010), (S::RepushEdges, 1264), (S::Total, 12_000_000)]),
            Event::Level { spec: "r0sxn".into(), forward_s: 16.0 },
            Event::Mem { tag: "forward".into(), anon_gb: 1.05, phase_peak_gb: 1.05, file_gb: 0.02 },
            Event::Arc { t: 1, stats: arc },
            Event::Backward(0.08),
            Event::W { nodes: 805, spans: 831 },
            Event::Concrete,
            Event::DepthFirst { steps: 4085, s: 3.3 },
            Event::Layer { k: 32, before: 1, steps_so_far: 55, s: 0.0, rss_gb: 1.2 },
            Event::Layer { k: 33, before: 7, steps_so_far: 131, s: 0.1, rss_gb: 1.2 },
        ];
        crate::search::events::write_events(&dir, &events).unwrap();
        let r = SearchResult { format: crate::search::result::FORMAT, room: (5, 3), level: "r0sxn".into(), horizon: 79, ceiling: true, steps_per_frame: 1, levels: Vec::new(), verdict: Verdict::Optimal, optimal: Some(79), witness: None, witness_file: None, witness_path: None, marks: None, wall_s: 155.2, peak_gb: 5.21, error: None, dual: None };
        r.write(&dir).unwrap();
        let p = Profile::read_dir("any/5_3", &dir).unwrap();
        assert_eq!(p.settings.as_deref(), Some("--room 5,3 --level-minus-one 79,5"));
        assert_eq!((p.levels.len(), p.levels[0].spec.as_str(), p.levels[0].frames.len()), (1, "r0sxn", 2));
        let f2 = &p.levels[0].frames[1];
        assert_eq!((f2.frame, f2.get(S::Emissions), f2.get(S::RepushEdges), f2.get(S::Grown)), (2, 17010.0, 1264.0, 0.0));
        assert_eq!((p.levels[0].warm_s, p.levels[0].forward_s, p.levels[0].backward_s), (13.6, 16.0, 0.08));
        assert!((p.forward_s() - 0.012).abs() < 1e-9, "the frames less the engine's build: {}", p.forward_s());
        assert_eq!((p.levels[0].arc.len(), p.levels[0].arc[0].get(A::InEdges), p.levels[0].w_nodes, p.levels[0].w_spans), (1, 31.0, 805, 831));
        let c = p.concrete.as_ref().unwrap();
        assert_eq!((c.dfs_steps, c.dfs_s), (4085, 3.3));
        assert_eq!(c.layers.iter().map(|l| (l.before, l.steps)).collect::<Vec<_>>(), [(1, 55), (7, 76)]);
        assert_eq!((p.startup.l1_build_s, p.startup.l1_read, p.startup.kernels[0].fused), (Some(123.4), false, 1547633));
        assert_eq!((p.wall_s, p.peak_gb, p.mem[0].file_gb, p.horizon), (Some(155.2), Some(5.21), 0.02, 79));
    }
}
