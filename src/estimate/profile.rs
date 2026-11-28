//! A ROOM'S PROFILE: what one `rewrite search` did, read back from its log
//! (stderr and stdout together) and `result.json` - per forward frame the
//! `[fwd]` line's statistics, per backward step the `[arc] f` line's, the
//! concrete search's depth-first try and layers, the start-up's walls and
//! the `[mem]` lines. These are the COUNTS the estimate multiplies by the
//! samples' costs, and the measured walls and peaks it is validated
//! against. A search's counts are a function of the search (plans/
//! architecture.md: every file is byte-identical at any thread count), so a
//! profile stays valid until a deliberate semantic change; its walls and
//! peaks are the code's that ran it.

use anyhow::{bail, Context, Result};
use std::path::{Path, PathBuf};

use crate::search::backward::A;
use crate::storage::stats::{Registry, S};

/// One forward frame: the `[fwd]` line's stats in their shown units (`_ms`
/// milliseconds, `_gb` GB, counts), by the registry's index.
#[derive(Clone, Debug)]
pub struct FrameRow {
    pub frame: u32,
    pub v: Vec<f64>,
}

impl FrameRow {
    pub fn get(&self, s: S) -> f64 {
        self.v[s.index()]
    }
}

/// One backward step (`[arc] fNNN:`): the arc registry's stats, and the
/// anonymous resident set after it.
#[derive(Clone, Debug)]
pub struct ArcRow {
    pub t: u32,
    pub v: Vec<f64>,
    pub anon_gb: f64,
}

impl ArcRow {
    pub fn get(&self, s: A) -> f64 {
        self.v[s.index()]
    }
}

/// A level of the search: its forward's frames, its arc phase.
#[derive(Clone, Debug, Default)]
pub struct LevelProfile {
    /// The level's spec (`r0sxn`).
    pub spec: String,
    pub frames: Vec<FrameRow>,
    /// `[search] level i (...): forward to fF in X s`.
    pub forward_s: f64,
    /// The engine's build before frame 1 (`[warm] f1`), inside frame 1's
    /// `total_ms`.
    pub warm_s: f64,
    pub arc: Vec<ArcRow>,
    /// `[arc] backward X s` (the steps and `finish`).
    pub backward_s: f64,
    /// `[arc] reach X s`.
    pub reach_s: f64,
    /// `[known] ...; X s`.
    pub known_s: f64,
    /// W at the arc phase's end (`[arc] backward:`): its nodes and spans.
    pub w_nodes: u64,
    pub w_spans: u64,
}

/// One breadth-first layer of the concrete search.
#[derive(Clone, Debug)]
pub struct LayerRow {
    pub k: u32,
    pub before: u64,
    pub after: u64,
    /// The layer's own steps (the log's running total, differenced).
    pub steps: u64,
    pub s: f64,
    pub rss_gb: f64,
}

/// The concrete search (the last level).
#[derive(Clone, Debug, Default)]
pub struct ConcreteProfile {
    pub nodes: u64,
    pub dfs_steps: u64,
    pub dfs_s: f64,
    pub layers: Vec<LayerRow>,
    /// From the depth-first try's start to the win (`a win at fF after N
    /// steps, X s`): the breadth-first layers' and the try's.
    pub total_s: Option<f64>,
}

/// One `[mem]` line.
#[derive(Clone, Debug)]
pub struct MemRow {
    pub tag: String,
    pub anon_gb: f64,
    pub phase_peak_gb: f64,
    pub file_gb: f64,
    pub peak_gb: f64,
}

/// One kernel set's build (`[asm build]`): a cache hit's load, or the
/// tracing and the assembly on `workers`; its kernels, their fused nodes
/// summed, and the largest kernels' (the log lists the largest by bodies).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct KernelSet {
    pub hit: bool,
    pub load_s: f64,
    pub trace_s: f64,
    pub assemble_s: f64,
    pub workers: u64,
    pub kernels: u64,
    pub fused: u64,
    pub largest: Vec<u64>,
}

/// The start-up's walls: the lattice walks (one for level -1's table, one
/// for the kernels), the kernel sets (built or loaded), the level -1 table
/// (built or read).
#[derive(Clone, Debug, Default)]
pub struct Startup {
    pub walk_s: Vec<f64>,
    pub kernels: Vec<KernelSet>,
    /// The level -1 table's build (`None`: read from its cache, or none).
    pub l1_build_s: Option<f64>,
    pub l1_read: bool,
}

/// A ROOM'S PROFILE: one search.
#[derive(Clone, Debug, Default)]
pub struct Profile {
    /// Its name: the category and the room as the profile store names them
    /// (`any/1,0`).
    pub name: String,
    pub levels: Vec<LevelProfile>,
    pub concrete: Option<ConcreteProfile>,
    pub startup: Startup,
    pub mem: Vec<MemRow>,
    /// `result.json`'s wall and peak (`VmHWM`), or the log's `OPTIMAL ...
    /// (X s)` line.
    pub wall_s: Option<f64>,
    /// The profile store's `profile.json` totals, where it has one: the
    /// process's wall (its start and end included), its CPU time, the
    /// memory cgroup's peak (page cache included).
    pub process_wall_s: Option<f64>,
    pub cpu_s: Option<f64>,
    pub cgroup_peak_gb: Option<f64>,
    /// The 1-minute load averaged over the search (`timeline.tsv`): above
    /// its own workers, other work ran beside it and its walls are
    /// inflated.
    pub load: Option<f64>,
    /// The truth's own verdict on it (`profile.json`'s `load.contaminated`:
    /// other processes busy on more than 4 CPUs in a quarter of its
    /// samples), where it has one.
    pub contaminated: Option<bool>,
    pub peak_gb: Option<f64>,
    /// The log's `[settings]` line (the flags not at their defaults:
    /// `settings::from_logged`), and whether it splits frames.
    pub settings: Option<String>,
    pub split: bool,
    /// `result.json`'s levels (`--level`) and horizon (frames).
    pub level: String,
    pub horizon: u32,
    /// A ROUTE through the room (the concrete sample's): the PUBLIC
    /// community TAS the search preferred (`prefer.txt` beside the log),
    /// never our own witness (an unsubmitted route stays private).
    pub route: Option<Vec<u8>>,
    /// The kernel set whose `N kernels:` line is still to come.
    pending: Option<KernelSet>,
}

/// `name value` pairs (`Stats::line`) into a registry's row (absent: 0).
fn stat_pairs<R: Registry>(text: &str) -> Result<Vec<f64>> {
    let mut v = vec![0.0; R::ALL.len()];
    let words: Vec<&str> = text.split_whitespace().collect();
    anyhow::ensure!(words.len() % 2 == 0, "an odd stats line: {text}");
    for p in words.chunks(2) {
        let s = R::ALL.iter().find(|s| s.name() == p[0]).with_context(|| format!("an unknown stat `{}`", p[0]))?;
        v[s.index()] = p[1].parse().with_context(|| format!("stat {}: {}", p[0], p[1]))?;
    }
    Ok(v)
}

/// The number after `pre` in `line` (up to a space, `s` or a comma).
fn num_after(line: &str, pre: &str) -> Option<f64> {
    let at = line.find(pre)? + pre.len();
    let tail = &line[at..];
    let end = tail.find(|c: char| !(c.is_ascii_digit() || c == '.' || c == '-')).unwrap_or(tail.len());
    tail[..end].parse().ok()
}

impl Profile {
    /// A search's log (stderr and stdout, in any order of files) and its
    /// `result.json` (optional), under the name `name`.
    pub fn parse(name: &str, logs: &[PathBuf], result: Option<&Path>) -> Result<Profile> {
        let mut p = Profile { name: name.to_string(), ..Default::default() };
        let mut cur = LevelProfile::default();
        let mut concrete: Option<ConcreteProfile> = None;
        let mut steps_so_far = 0u64;
        for path in logs {
            let text = std::fs::read_to_string(path).with_context(|| path.display().to_string())?;
            for line in text.lines() {
                p.line(line, &mut cur, &mut concrete, &mut steps_so_far).with_context(|| format!("{}: {line}", path.display()))?;
            }
        }
        anyhow::ensure!(cur.frames.is_empty(), "{name}: a level's frames after its last `[search] level` line (a log cut short?)");
        p.concrete = concrete;
        if let Some(r) = result.filter(|r| r.exists()) {
            let v: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(r)?).with_context(|| r.display().to_string())?;
            p.wall_s = v["wall_s"].as_f64().or(p.wall_s);
            p.peak_gb = v["peak_gb"].as_f64();
            p.split = v["steps_per_frame"].as_u64() == Some(2);
            p.level = v["level"].as_str().unwrap_or("").to_string();
            p.horizon = v["horizon"].as_u64().unwrap_or(0) as u32;
        }
        Ok(p)
    }

    fn line(&mut self, line: &str, cur: &mut LevelProfile, concrete: &mut Option<ConcreteProfile>, steps_so_far: &mut u64) -> Result<()> {
        if let Some(rest) = line.strip_prefix("[fwd] f") {
            // `[fwd] f012 name value ...` (not `[fwd] first win`).
            let Some((f, stats)) = rest.split_once(' ') else { return Ok(()) };
            let Ok(frame) = f.parse::<u32>() else { return Ok(()) };
            cur.frames.push(FrameRow { frame, v: stat_pairs::<S>(stats)? });
        } else if let Some(rest) = line.strip_prefix("[arc] f") {
            let Some((t, rest)) = rest.split_once(": ") else { return Ok(()) };
            let Ok(t) = t.parse::<u32>() else { return Ok(()) };
            let stats = rest.split(';').next().unwrap_or("");
            let row = ArcRow { t, v: stat_pairs::<A>(stats)?, anon_gb: num_after(rest, "anon ").unwrap_or(0.0) };
            // After its level's `[search] level` line.
            self.last_level()?.arc.push(row);
        } else if line.starts_with("[warm] f1: engine built in ") {
            cur.warm_s += num_after(line, "built in ").unwrap_or(0.0);
        } else if line.starts_with("[search] level ") {
            // The level's forward is done: `[search] level 0 (r0sxn): forward to f79 in 16.0 s`.
            let spec = line.split_once('(').and_then(|x| x.1.split_once(')')).map(|x| x.0.to_string()).unwrap_or_default();
            cur.spec = spec;
            cur.forward_s = num_after(line, " in ").unwrap_or(0.0);
            self.levels.push(std::mem::take(cur));
        } else if line.starts_with("[arc] backward ") && line.contains("; optimum") {
            self.last_level()?.backward_s = num_after(line, "[arc] backward ").unwrap_or(0.0);
        } else if line.starts_with("[arc] backward: ") {
            // `...; 805 nodes, 831 spans, 590 distinct sets: W ...`.
            let tail = line.rsplit_once(" steps each").map_or(line, |x| x.1);
            let l = self.last_level()?;
            l.w_nodes = tail.split("; ").nth(1).and_then(|x| x.split(' ').next()?.parse().ok()).unwrap_or(0);
            l.w_spans = num_after(tail, " nodes, ").unwrap_or(0.0) as u64;
        } else if line.starts_with("[arc] reach ") && line.contains(" s (") {
            self.last_level()?.reach_s = num_after(line, "[arc] reach ").unwrap_or(0.0);
        } else if line.starts_with("[known] level ") {
            if let Some(at) = line.rfind("; ") {
                self.last_level()?.known_s = num_after(&line[at..], "; ").unwrap_or(0.0);
            }
        } else if line.starts_with("[concrete] ") {
            let c = concrete.get_or_insert_with(ConcreteProfile::default);
            if line.contains(" nodes; ") {
                c.nodes = num_after(line, "[concrete] ").unwrap_or(0.0) as u64;
            } else if line.starts_with("[concrete] depth-first") {
                c.dfs_steps = num_after(line, " after ").unwrap_or(0.0) as u64;
                c.dfs_s = num_after(line, "steps, ").unwrap_or(0.0);
            } else if line.starts_with("[concrete] layer") {
                let k = num_after(line, "layer").or_else(|| line["[concrete] layer".len()..].trim_start().split(':').next()?.parse().ok()).unwrap_or(0.0) as u32;
                let before = num_after(line, ": ").unwrap_or(0.0) as u64;
                let after = num_after(line, "-> ").unwrap_or(0.0) as u64;
                let so_far = line.split("; ").nth(1).and_then(|x| x.split(' ').next()?.parse::<u64>().ok()).unwrap_or(0);
                let s = line.split("steps so far, ").nth(1).and_then(|x| x.split(' ').next()?.parse::<f64>().ok()).unwrap_or(0.0);
                c.layers.push(LayerRow { k, before, after, steps: so_far.saturating_sub(*steps_so_far), s, rss_gb: num_after(line, "rss ").unwrap_or(0.0) });
                *steps_so_far = so_far;
            } else if line.starts_with("[concrete] a win at") {
                c.total_s = line.rsplit_once(", ").and_then(|x| x.1.trim_end_matches(" s").parse().ok());
            }
        } else if line.starts_with("[walk] reached ") {
            if let Some(s) = line.rsplit_once(" rounds, ").and_then(|x| x.1.split(' ').next()?.parse().ok()) {
                self.startup.walk_s.push(s);
            }
        } else if line.starts_with("[asm build] ") && line.contains(" fused nodes over ") {
            // Before its set's `N kernels:` line: the fused nodes, the
            // largest kernels `(bodies, forks, enumerated, fused nodes, ...)`.
            let fused = line.split(" fused nodes over ").next().and_then(|x| x.rsplit(' ').next()?.parse().ok()).unwrap_or(0);
            let largest = line.split("): [").nth(1).map_or(Vec::new(), |l| l.split("), (").filter_map(|k| k.trim_start_matches('(').split(", ").nth(3)?.parse().ok()).collect());
            self.pending = Some(KernelSet { fused, largest, ..Default::default() });
        } else if line.starts_with("[asm build] ") && line.contains(" kernels: ") {
            let mut k = self.pending.take().unwrap_or_default();
            k.kernels = num_after(line, "[asm build] ").unwrap_or(0.0) as u64;
            if line.contains("kernel cache HIT") {
                k.hit = true;
                k.load_s = line.split("HIT ").nth(1).and_then(|x| x.split(", ").nth(1)?.split('s').next()?.parse().ok()).unwrap_or(0.0);
            } else {
                k.trace_s = num_after(line, "trace ").unwrap_or(0.0);
                k.assemble_s = num_after(line, "assemble ").unwrap_or(0.0);
                k.workers = num_after(line, "s (").unwrap_or(0.0) as u64;
            }
            self.startup.kernels.push(k);
        } else if line.starts_with("[level -1] table ready in ") {
            self.startup.l1_build_s = num_after(line, "ready in ");
        } else if line.starts_with("[level -1] table read from ") {
            self.startup.l1_read = true;
        } else if let Some(rest) = line.strip_prefix("[mem] ") {
            let Some((tag, nums)) = rest.split_once(": anon ") else { return Ok(()) };
            self.mem.push(MemRow {
                tag: tag.to_string(),
                anon_gb: num_after(nums, "").unwrap_or(0.0),
                phase_peak_gb: num_after(nums, "phase peak ").unwrap_or(0.0),
                file_gb: num_after(nums, "file ").unwrap_or(0.0),
                peak_gb: num_after(nums, ", peak ").unwrap_or(0.0),
            });
        } else if line.starts_with("OPTIMAL ") || line.starts_with("REFUTED") || line.starts_with("no concrete") {
            // `... (155.2 s); witness ...`, `REFUTED: ... (at; 12.3 s)`.
            self.wall_s = line.rsplit_once(" s)").and_then(|x| x.0.rsplit(|c| c == '(' || c == ' ').next()?.parse().ok());
        } else if let Some(flags) = line.strip_prefix("[settings] ") {
            // The first: the search's own (a tool it runs logs none).
            if self.settings.is_none() {
                self.split = flags.split_whitespace().any(|w| w == "--split-frame");
                self.settings = Some(flags.to_string());
            }
        }
        Ok(())
    }

    fn last_level(&mut self) -> Result<&mut LevelProfile> {
        match self.levels.last_mut() {
            Some(l) => Ok(l),
            None => bail!("an arc phase's line before any level's forward"),
        }
    }

    /// The profile of room directory `dir` (named `name`): its logs (every
    /// `*.log`, `*.err`, `*.out` file) and its `result.json`.
    pub fn read_dir(name: &str, dir: &Path) -> Result<Profile> {
        let mut logs: Vec<PathBuf> = std::fs::read_dir(dir)
            .with_context(|| dir.display().to_string())?
            .filter_map(|e| e.ok().map(|e| e.path()))
            .filter(|p| p.extension().is_some_and(|x| x == "log" || x == "err" || x == "out"))
            .collect();
        logs.sort();
        anyhow::ensure!(!logs.is_empty(), "{}: no log (`*.log`, `*.err`, `*.out`)", dir.display());
        let result = [dir.join("result.json"), dir.join("search/result.json")].into_iter().find(|p| p.exists());
        let mut p = Profile::parse(name, &logs, result.as_deref())?;
        if dir.join("prefer.txt").exists() {
            p.route = Some(crate::concrete::read_inputs(&dir.join("prefer.txt").display().to_string())?);
        }
        let pj = dir.join("profile.json");
        if pj.exists() {
            let v: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(&pj)?).with_context(|| pj.display().to_string())?;
            let t = &v["totals"];
            p.process_wall_s = t["wall_s"].as_f64();
            p.cpu_s = t["cpu_s"].as_f64();
            p.cgroup_peak_gb = t["cgroup_peak_gb"].as_f64();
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
    /// engine's build inside frame 1 (start-up's).
    pub fn forward_s(&self) -> f64 {
        self.levels.iter().map(|l| l.frames.iter().map(|f| f.get(S::Total)).sum::<f64>() / 1e3 - l.warm_s).sum()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A search's log read back: the levels' frames and arc steps, the
    /// concrete search, the start-up, the walls.
    #[test]
    fn a_search_log_reads_back() {
        let dir = std::env::temp_dir().join(format!("estimate-profile-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let log = "\
[settings] --room 5,3 --level-minus-one 79,5
[search] room 5,3, levels r0sxn, horizon 79
[level -1] table ready in 123.4 s (S = 5): the start state's d = 47
[asm build] 12 output shapes over 2081 outcome templates; 67202 template cells widened uniform -> typed by the union (32.29 per template); 105832 bodies, 1547633 fused nodes over 407 input shapes; largest kernels (bodies, forks, forks enumerated, fused nodes, frame, region): [(480, 12, 9, 3800, \"0.1 MB\", \"(2,0)\", \"kernel_a_31\"), (160, 10, 8, 2549, \"0.0 MB\", \"(3,0)\", \"kernel_b_41\")]
[asm build] 407 kernels: trace 8.14s, assemble 5.09s (16 workers); kernel cache MISS 2f13, stored; kernel text 1cf8
[warm] f1: engine built in 13.6 s, before the wave
[fwd] f001 lanes_in 1 lanes_raw 1 wave_ms 2 total_ms 13600
[fwd] first win at f78
[fwd] f002 lanes_in 491 lanes_raw 17010 repush_edges 1264 wave_ms 5 total_ms 12
[search] level 0 (r0sxn): forward to f2 in 16.0 s; first win Some(78)
[mem] forward: anon 1.05 GB (phase peak 1.05) live heap 0.61 GB (phase peak 0.61) file 0.02 GB, peak 5.21 GB
[arc] f001: changed 19 in_edges 31 emissions 31 nodes 16 read_ms 1; 13 changed | anon 0.17 GB: frame 0.00
[arc] backward 0.08 s; optimum Some(78) (steps)
[concrete] 2651 nodes; 16 workers; the arc bound f78
[concrete] depth-first at the bound f78: no win (exhaustive) after 4085 steps, 3.3 s
[concrete] layer  32: 1 states -> 7 inside W; 55 steps so far, 0.0 s, rss 1.2 GB
[concrete] layer  33: 7 states -> 9 inside W; 131 steps so far, 0.1 s, rss 1.2 GB
[concrete] a win at f79 after 105673 steps, 15.2 s
OPTIMAL win frame: 79 (155.2 s); witness w.txt
";
        std::fs::write(dir.join("search.log"), log).unwrap();
        let p = Profile::read_dir("any/5_3", &dir).unwrap();
        std::fs::remove_dir_all(&dir).unwrap();
        assert_eq!(p.settings.as_deref(), Some("--room 5,3 --level-minus-one 79,5"));
        assert_eq!((p.levels.len(), p.levels[0].spec.as_str(), p.levels[0].frames.len()), (1, "r0sxn", 2));
        let f2 = &p.levels[0].frames[1];
        assert_eq!((f2.frame, f2.get(S::Emissions), f2.get(S::RepushEdges), f2.get(S::Grown)), (2, 17010.0, 1264.0, 0.0));
        assert_eq!((p.levels[0].warm_s, p.levels[0].forward_s, p.levels[0].backward_s), (13.6, 16.0, 0.08));
        assert!((p.forward_s() - 0.012).abs() < 1e-9, "the frames less the engine's build: {}", p.forward_s());
        assert_eq!((p.levels[0].arc.len(), p.levels[0].arc[0].get(A::InEdges), p.levels[0].arc[0].anon_gb), (1, 31.0, 0.17));
        let c = p.concrete.as_ref().unwrap();
        assert_eq!((c.nodes, c.dfs_steps, c.dfs_s, c.total_s), (2651, 4085, 3.3, Some(15.2)));
        assert_eq!(c.layers.iter().map(|l| (l.k, l.before, l.after, l.steps)).collect::<Vec<_>>(), [(32, 1, 7, 55), (33, 7, 9, 76)]);
        let k = KernelSet { trace_s: 8.14, assemble_s: 5.09, workers: 16, kernels: 407, fused: 1547633, largest: vec![3800, 2549], ..Default::default() };
        assert_eq!((p.startup.l1_build_s, p.startup.kernels.clone()), (Some(123.4), vec![k]));
        assert_eq!((p.wall_s, p.mem.len(), p.mem[0].peak_gb), (Some(155.2), 1, 5.21));
    }
}
