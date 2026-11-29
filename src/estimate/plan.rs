//! THE SAMPLES the estimate runs, and THE ESTIMATE: the model applied to
//! every profile, room by room and phase by phase, against what the
//! profile measured.

use anyhow::{Context, Result};
use std::path::{Path, PathBuf};

use super::model::{BackwardCosts, ForwardCosts, Stage};
use super::profile::{LevelProfile, Profile};
use crate::storage::stats::S;
/// A FORWARD SAMPLE: a profiled room's level, at the frames where its
/// measured time is (`places_for` at `quantiles`), from its FIXTURE (the
/// level's forward under the profile's settings, grown to the last
/// place); with `backward`, the fixture grown to the search's horizon and
/// its whole backward sampled too.
pub struct ForwardSample {
    /// The profile it is a level of (`<category>/<room>`).
    pub profile: &'static str,
    pub level: usize,
    pub quantiles: &'static [f64],
    /// The most a place's frame may cost (its measured wall, ms).
    pub budget_ms: f64,
    pub backward: bool,
}

impl ForwardSample {
    /// Its fixture's name (the directory under the fixture store).
    pub fn name(&self) -> String {
        format!("{}-l{}", self.profile.replace('/', "-"), self.level)
    }

    /// Its places `(step, frames)` (`p` its profile).
    pub fn places(&self, p: &Profile) -> Vec<(u32, u32)> {
        p.levels.get(self.level).map_or(Vec::new(), |l| places_for(l, self.quantiles, self.budget_ms, p.split))
    }

    /// The step its fixture is grown to.
    pub fn steps(&self, p: &Profile) -> u32 {
        let places = self.places(p).iter().map(|p| p.0 + p.1).max().unwrap_or(0);
        if self.backward {
            places.max(self.horizon(p))
        } else {
            places
        }
    }

    /// Its search's horizon in steps.
    pub fn horizon(&self, p: &Profile) -> u32 {
        p.horizon * if p.split { 2 } else { 1 }
    }
}
/// A CONCRETE SAMPLE: a profiled room whose route (its `prefer.txt`) the concrete steps
/// follow (`sample::concrete`).
pub struct ConcreteSample {
    pub profile: &'static str,
}

/// The quantiles of a level's measured forward time its places are at.
pub const QUANTILES: &[f64] = &[0.02, 0.5];

/// THE FORWARD SAMPLES.
pub const FORWARD: &[ForwardSample] = &[
    ForwardSample { profile: "any/1_0", level: 0, quantiles: QUANTILES, budget_ms: 1000.0, backward: true },
    ForwardSample { profile: "any/3_0", level: 0, quantiles: QUANTILES, budget_ms: 5000.0, backward: true },
    ForwardSample { profile: "any/2_1", level: 0, quantiles: QUANTILES, budget_ms: 5000.0, backward: false },
    ForwardSample { profile: "any/6_0", level: 0, quantiles: QUANTILES, budget_ms: 6000.0, backward: false },
    // A split-frame room whose key space does not grow (the class (6,1)
    // any% takes: under the unsplit samples -11%, 100% -23%).
    ForwardSample { profile: "100/6_1", level: 0, quantiles: QUANTILES, budget_ms: 1100.0, backward: false },
];

/// THE START-UP SAMPLES (`estimate run --startup`; else start-up as the
/// profiles measured it): profiles whose level-0 kernel set is built cold
/// (the kernel cache neither read nor written): an object room's, whose
/// tracing and largest kernels are the costly ones, and a split-frame
/// room's (a room takes the one of its own frame).
pub const KERNELS: &[&str] = &["any/3_0", "any/6_0"];

/// THE CONCRETE SAMPLES: the breadth-first searches that dominate their
/// category's (any% (1,2) 1,141 of its 1,215 s; 100% (4,3) 1,773 of
/// 1,858 s, under (1,2)'s step +29%, and (6,1) 1,501 of 1,648 s, -25%). A
/// room takes its own, else its room's in the other category (a step's
/// cost is its room's objects'), else the first.
pub const CONCRETE: &[ConcreteSample] = &[ConcreteSample { profile: "any/1_2" }, ConcreteSample { profile: "100/4_3" }, ConcreteSample { profile: "100/6_1" }];

/// A SMALL frame: the first whose measured wall reaches this (ms): where
/// a frame's overheads (its routes', units', workers') still outweigh its
/// elements.
pub const SMALL_MS: f64 = 30.0;

/// THE PLACES a level's forward is sampled at, from its profile: its first
/// frame after the engine's build (a TINY one, a few states: the frame's
/// fixed costs), a SMALL frame (`SMALL_MS`), and the frames where its
/// measured time is (`quantiles` of its frames' cumulative wall, the
/// engine's build aside), each no costlier than `budget_ms` (else the last
/// frame before it that is: a big room is sampled at mid-size frames, the
/// curves carry the cost per element over); each one frame from the step
/// before, none twice. A split room's place is the frame's two steps (its
/// unit, `ForwardCosts::of`), the first frame's aside (the build's).
pub fn places_for(l: &LevelProfile, quantiles: &[f64], budget_ms: f64, split: bool) -> Vec<(u32, u32)> {
    let walls: Vec<(u32, f64)> = l.frames.iter().filter(|f| f.frame > 1).map(|f| (f.frame, f.get(S::Total))).collect();
    let total: f64 = walls.iter().map(|x| x.1).sum();
    let mut frames: Vec<u32> = walls.first().map(|x| x.0).into_iter().collect();
    frames.extend(walls.iter().find(|x| x.1 >= SMALL_MS).map(|x| x.0));
    for &q in quantiles {
        let mut acc = 0.0;
        let Some(at) = walls.iter().position(|x| {
            acc += x.1;
            acc >= q * total
        }) else {
            continue;
        };
        if let Some(&(f, _)) = walls[..=at].iter().rev().find(|x| x.1 <= budget_ms) {
            frames.push(f);
        }
    }
    if split {
        for f in &mut frames {
            *f = (*f - (1 - *f % 2)).max(3);
        }
    }
    frames.sort_unstable();
    frames.dedup();
    frames.into_iter().map(|f| (f - 1, if split { 2 } else { 1 })).collect()
}

/// A level's CLASS, for the samples the rooms without one of their own
/// take (`nearest`): the arithmetic, the key space's GROWTH, the split
/// frame, its size (emissions and re-pushed edges, summed) and its FAN-OUT
/// (emissions per lane: a room of few emissions a lane spends its frame on
/// the lanes, one of many on the emissions). Measured over the profiles'
/// frames of 300 ms or more, a worker's busy time per emission or
/// re-pushed edge is 60-95 ns in every room but the split ones: (6,1) 129
/// ns, (6,0) 435 ns - (6,0) the one room whose key space keeps growing
/// (1632 new codes a frame against 462 at most elsewhere: its rows keyed
/// provisionally), and every level it stands for came out 2-5x too costly
/// ((6,1) +84%, against -7% to -12% under the others). Not whether it
/// widens objects: a small object room's per-frame costs are a small
/// room's, not a big object room's (measured: (5,0) +30% against +13%,
/// (0,1) +38% against +27% by size).
#[derive(Clone, Copy, Debug)]
pub struct Class {
    pub float: bool,
    pub growth: bool,
    pub split: bool,
    pub size: f64,
    pub fanout: f64,
}

/// A level whose key space GROWS: at least this many new key codes a frame
/// (its mean; measured 4-462 in every room but (6,0)'s 1632, and 100%
/// (2,0) at 462 costs as the rest, 95 ns an element: at 400 it took
/// (6,0)'s sample, +134%).
pub const GROWTH: f64 = 1000.0;

impl Class {
    pub fn of(p: &Profile, l: &LevelProfile) -> Class {
        let flags = p.settings.as_deref().unwrap_or("");
        let sum = |s: S| l.frames.iter().map(|f| f.get(s)).sum::<f64>();
        Class {
            float: flags.split_whitespace().collect::<Vec<_>>().windows(2).any(|w| w[0] == "--arith" && w[1] != "fixed"),
            growth: sum(S::NewCodes) >= GROWTH * l.frames.len().max(1) as f64,
            split: p.split,
            size: sum(S::Emissions) + sum(S::RepushEdges),
            fanout: sum(S::Emissions) / sum(S::LanesIn).max(1.0),
        }
    }

    /// How far `o` is from `self`: a class mismatch first (the growth's
    /// over the split's), then the sizes' and the fan-outs' log ratios.
    fn distance(&self, o: &Class) -> f64 {
        let mismatch = (self.float != o.float) as u32 * 8 + (self.growth != o.growth) as u32 * 4 + (self.split != o.split) as u32 * 2;
        let ln = |a: f64, b: f64| (a.max(1.0) / b.max(1.0)).ln().abs();
        mismatch as f64 * 100.0 + ln(self.size, o.size) + ln(self.fanout, o.fanout)
    }
}

/// A forward sample as run: its costs, its class (its profile level's).
pub struct ForwardMeasured {
    pub name: String,
    pub profile: String,
    pub level: usize,
    pub class: Class,
    pub costs: ForwardCosts,
    pub memory: super::model::MemoryCosts,
    /// Its frames' user instructions per second of their wall (every thread:
    /// `None` uncounted): the forward's estimate in instructions, which do
    /// not move with the machine's load.
    pub instr_rate: Option<f64>,
    /// Its frames' wall and its profile's on the same frames (s): what the
    /// code and the machine do now against the truth's run, before any
    /// model (the estimate's drift where the code did not change).
    pub walls: (f64, f64),
}

/// A concrete sample as run: a step's worker time.
pub struct ConcreteMeasured {
    pub profile: String,
    pub step_s: f64,
    /// A step's time on one worker (the depth-first try's).
    pub one_step_s: f64,
}

/// A start-up sample as run: its costs.
pub struct KernelMeasured {
    pub profile: String,
    pub costs: super::model::KernelCosts,
    /// Whether its room splits frames (a room takes the sample of its own).
    pub split: bool,
}

/// A backward sample as run: its costs.
pub struct BackwardMeasured {
    pub name: String,
    pub costs: BackwardCosts,
    /// Its in-edges read over its steps (the nearest sample's measure).
    pub in_edges: f64,
}

/// One room's estimate: per phase estimated and measured (seconds), and
/// what stood for it.
pub struct RoomEstimate {
    pub name: String,
    pub est: Phases,
    pub truth: super::Phases,
    /// The forward's estimate by stage, summed over its levels' frames.
    pub stages: Vec<f64>,
    /// Per level the forward sample it took.
    pub forward_from: Vec<String>,
    pub concrete_from: Option<String>,
    /// The peak (`VmHWM`, GB): estimated (the forward's frames modelled, the
    /// other phases as measured), measured; the forward's alone, both.
    pub peak: (f64, f64),
    pub forward_peak: (f64, f64),
    /// The truth's own load (`Profile::load`).
    pub load: Option<f64>,
    /// Whether other work ran beside the truth: its walls are inflated, it
    /// validates nothing until its clean rerun (the truth's own verdict,
    /// else its load above `CONTAMINATED`).
    pub contaminated: bool,
    /// The forward's estimate in user instructions (its samples' rates).
    pub forward_instr: f64,
}

/// A truth run at a load above this (its own 16 workers and more) had other
/// work beside it, where the truth gives no verdict of its own.
pub const CONTAMINATED: f64 = 20.0;

/// A room's estimated phases (seconds): what the samples model, and what
/// stays as the profile measured it (`measured`).
#[derive(Clone, Debug, Default)]
pub struct Phases {
    /// The kernel sets' builds (a cache hit: as measured).
    pub kernels: f64,
    pub forward: f64,
    pub backward: f64,
    pub concrete: f64,
    /// Start-up but the kernels (level -1's table), the rest of the arc
    /// phases, the rest: as measured.
    pub measured: f64,
}

impl Phases {
    pub fn total(&self) -> f64 {
        self.kernels + self.forward + self.backward + self.concrete + self.measured
    }
}

/// The sample of `p`'s level `li` (its own, else the nearest by class).
pub fn forward_for<'a>(samples: &'a [ForwardMeasured], p: &Profile, li: usize) -> Option<&'a ForwardMeasured> {
    if let Some(s) = samples.iter().find(|s| s.profile == p.name && s.level == li) {
        return Some(s);
    }
    let c = Class::of(p, &p.levels[li]);
    samples.iter().min_by(|a, b| c.distance(&a.class).total_cmp(&c.distance(&b.class)))
}

/// A level's UNITS, the frames its estimate costs (`ForwardCosts::of`): a
/// split room's frames' two steps together (their counts summed), else
/// its frames.
pub fn units(l: &LevelProfile, split: bool) -> Vec<super::profile::FrameRow> {
    if !split {
        return l.frames.clone();
    }
    let mut out: Vec<super::profile::FrameRow> = Vec::new();
    for f in &l.frames {
        match out.last_mut() {
            Some(u) if u.frame.div_ceil(2) == f.frame.div_ceil(2) => u.v.iter_mut().zip(&f.v).for_each(|(a, b)| *a += b),
            _ => out.push(f.clone()),
        }
    }
    out
}

/// A profiled frame's estimate by stage (seconds; `li` its level, `s` its
/// sample). A ladder level's filter (a level past the first, filtered by
/// the coarser one's marks) stays as measured where its sample is a first
/// level, which filters nothing (no ladder level is sampled: it needs the
/// coarser level's marks).
pub fn frame_stages(s: &ForwardMeasured, f: &super::profile::FrameRow, li: usize) -> Vec<f64> {
    let mut v = s.costs.frame(|x| f.get(x));
    if li > 0 && s.level == 0 {
        v[Stage::ALL.iter().position(|s| *s == Stage::EndFilter).expect("the filter stage")] = f.get(S::EndFilter) / 1e3;
    }
    v
}

/// A forward level's estimate by stage (seconds), its units summed
/// (`split`: its room's).
pub fn forward_stages(s: &ForwardMeasured, l: &LevelProfile, li: usize, split: bool) -> Vec<f64> {
    let mut out = vec![0.0; Stage::ALL.len()];
    for f in &units(l, split) {
        for (o, v) in out.iter_mut().zip(frame_stages(s, f, li)) {
            *o += v;
        }
    }
    out
}

/// The concrete search's estimate (seconds): the depth-first try on one
/// worker, then per layer its steps over the workers its parents keep busy
/// (16 parents a task).
fn concrete_estimate(m: &ConcreteMeasured, c: &super::profile::ConcreteProfile, threads: usize) -> f64 {
    let step_s = m.step_s;
    let mut t = c.dfs_steps as f64 * m.one_step_s;
    for l in &c.layers {
        let tasks = l.before.div_ceil(16).clamp(1, threads.max(1) as u64) as f64;
        t += l.steps as f64 * step_s / tasks;
    }
    t
}

/// A profile's room (`<category>/<room>`: the room).
fn room_of(name: &str) -> &str {
    name.rsplit('/').next().unwrap_or(name)
}

/// A forward level's estimated peak (`VmHWM`, GB): the most over its
/// frames, the edges recorded so far mapped.
fn level_peak(m: &super::model::MemoryCosts, l: &LevelProfile) -> f64 {
    let base = memory_base(l);
    let mut edge_gb = 0.0;
    l.frames
        .iter()
        .map(|f| {
            edge_gb += f.get(S::EdgeBytes);
            m.frame(base, |s| f.get(s), edge_gb).1
        })
        .fold(0.0, f64::max)
}

/// A level's memory base (GB, as measured): its anonymous set and file
/// pages at its first frame.
pub fn memory_base(l: &LevelProfile) -> (f64, f64) {
    l.frames.first().map_or((0.0, 0.0), |f| (f.get(S::RssStart), f.get(S::RssFile)))
}

/// The peak the forward MEASURED: `VmHWM` at a level's last frame where its
/// frames raised it past its first frame's (the start-up's before them).
fn measured_forward_peak(p: &Profile) -> f64 {
    p.levels
        .iter()
        .filter_map(|l| Some((l.frames.iter().find(|f| f.frame > 1)?.get(S::Peak), l.frames.last()?.get(S::Peak))))
        .filter(|(first, last)| last > first)
        .map(|x| x.1)
        .fold(0.0, f64::max)
}

/// The peaks of the phases the estimate takes as measured (GB): the
/// start-up's (`VmHWM` at the first frame: level -1's table, the
/// kernels), the arc phases' and the concrete search's (their anonymous
/// peaks and file pages).
fn other_peaks(p: &Profile) -> f64 {
    // Every level's: its kernel set's build before its first frame (a cold
    // build traces in the process: (3,0)'s level 1 held 12.5 GB).
    // `VmHWM` is the process's: a level's start-up set it only where it
    // rose past the level before's last frame.
    let mut start = 0.0f64;
    let mut before = 0.0f64;
    for l in &p.levels {
        let (Some(first), Some(last)) = (l.frames.first(), l.frames.last()) else { continue };
        if first.get(S::Peak) > before {
            start = start.max(first.get(S::Peak));
        }
        before = last.get(S::Peak);
    }
    let arc = p.mem.iter().filter(|m| m.tag.starts_with("arc") || m.tag.starts_with("concrete")).map(|m| m.phase_peak_gb.max(m.anon_gb) + m.file_gb).fold(0.0, f64::max);
    let file = p.mem.last().map_or(0.0, |m| m.file_gb);
    let layers = p.concrete.as_ref().map_or(0.0, |c| c.layers.iter().map(|l| l.rss_gb).fold(0.0, f64::max) + file);
    start.max(arc).max(layers)
}

/// THE ESTIMATE of every profile from the measured samples (`threads`:
/// the profiles' workers). A phase no sample models stays as measured.
pub fn estimate(profiles: &[Profile], kernels: &[KernelMeasured], forward: &[ForwardMeasured], backward: &[BackwardMeasured], concrete: &[ConcreteMeasured], threads: usize) -> Vec<RoomEstimate> {
    let mut out = Vec::new();
    for p in profiles {
        let truth = super::Phases::of(p);
        let mut est = Phases::default();
        let mut stages = vec![0.0; Stage::ALL.len()];
        let (mut forward_from, mut forward_peak, mut forward_instr) = (Vec::new(), 0.0f64, 0.0f64);
        for (li, l) in p.levels.iter().enumerate() {
            match forward_for(forward, p, li) {
                Some(s) => {
                    let level = forward_stages(s, l, li, p.split);
                    forward_instr += level.iter().sum::<f64>() * s.instr_rate.unwrap_or(0.0);
                    for (a, b) in stages.iter_mut().zip(level) {
                        *a += b;
                    }
                    forward_from.push(s.name.clone());
                    forward_peak = forward_peak.max(level_peak(&s.memory, l));
                }
                None => forward_from.push("-".into()),
            }
        }
        est.forward = if forward.is_empty() { truth.forward } else { stages.iter().sum() };
        // Per level the backward sample nearest in size (in-edges read).
        est.backward = if backward.is_empty() {
            truth.backward
        } else {
            p.levels
                .iter()
                .map(|l| {
                    let size = l.arc.iter().map(|r| r.get(crate::search::backward::A::InEdges)).sum::<f64>().max(1.0);
                    let near = |b: &BackwardMeasured| (b.in_edges.max(1.0) / size).ln().abs();
                    let b = backward.iter().min_by(|x, y| near(x).total_cmp(&near(y))).expect("a backward sample");
                    b.costs.level(l)
                })
                .sum()
        };
        let mut concrete_from = None;
        match (&p.concrete, concrete.iter().find(|c| c.profile == p.name).or_else(|| concrete.iter().find(|c| room_of(&c.profile) == room_of(&p.name))).or_else(|| concrete.first())) {
            (Some(c), Some(m)) => {
                est.concrete = concrete_estimate(m, c, threads);
                concrete_from = Some(m.profile.clone());
            }
            _ => est.concrete = truth.dfs + truth.bfs,
        }
        est.kernels = match kernels.iter().find(|k| k.split == p.split).or_else(|| kernels.first()) {
            Some(k) => p.startup.kernels.iter().map(|s| if s.hit { s.load_s } else { k.costs.set(s) }).sum(),
            None => truth.kernels,
        };
        est.measured = truth.wall - truth.kernels - truth.forward - truth.backward - truth.dfs - truth.bfs;
        let (fp, other) = (forward_peak, other_peaks(p));
        out.push(RoomEstimate { name: p.name.clone(), est, truth, stages, forward_from, concrete_from, peak: (fp.max(other), p.peak_gb.unwrap_or(0.0)), forward_peak: (fp, measured_forward_peak(p)), forward_instr, load: p.load, contaminated: p.contaminated.unwrap_or(p.load.is_some_and(|l| l > CONTAMINATED)) });
    }
    out
}

/// The fixture store's directory of the file formats this binary writes.
pub fn fixture_root(base: &Path) -> PathBuf {
    let f = crate::settings::formats();
    let w: Vec<&str> = f.split_whitespace().collect();
    // `checkpoint C edges E settings S xfers X`, as tools/fixtures.sh names it.
    base.join(format!("c{}-e{}-s{}", w.get(1).unwrap_or(&"?"), w.get(3).unwrap_or(&"?"), w.get(5).unwrap_or(&"?")))
}

/// A forward sample's fixture, checked: the tree of its profile's level
/// under the profile's settings, grown far enough.
pub fn fixture(root: &Path, s: &ForwardSample, run: &crate::settings::Settings) -> Result<(crate::search::tree::TreeDir, Vec<(u32, u32)>)> {
    let dir = fixture_root(root).join(s.name());
    let t = crate::search::tree::TreeDir::open(&dir, run).with_context(|| format!("the sample {}'s fixture (rewrite estimate fixtures builds it)", s.name()))?;
    // Its places as built (the profile's measured times chose them once).
    let manifest = std::fs::read_to_string(dir.join("manifest.txt")).with_context(|| format!("{}: no manifest", dir.display()))?;
    let line = manifest.lines().find_map(|l| l.strip_prefix("places ")).with_context(|| format!("{}: no places in its manifest", dir.display()))?;
    let places: Vec<(u32, u32)> = line
        .split_whitespace()
        .map(|p| {
            let (a, b) = p.split_once(':').with_context(|| format!("a place `{p}`"))?;
            Ok((a.parse()?, b.parse()?))
        })
        .collect::<Result<_>>()?;
    let need = places.iter().map(|p| p.0 + p.1).max().unwrap_or(0);
    anyhow::ensure!(t.last >= need, "{}: the fixture reaches step {}, its places need {need}", dir.display(), t.last);
    Ok((t, places))
}

/// The settings a profile's search ran under (its `[settings]` line), on
/// `threads` workers.
pub fn settings_of(p: &Profile, threads: Option<usize>) -> Result<crate::settings::Settings> {
    let s = crate::settings::from_logged(p.settings.as_deref().unwrap_or("")).with_context(|| format!("{}: its [settings] line", p.name))?;
    Ok(crate::settings::Settings { threads, phases: true, ..s })
}

/// BUILD a forward sample's fixture from its profile: the level's forward
/// under the profile's settings, STARTED for the search's horizon (level
/// -1 and the orb cut are the horizon's) and grown to the sample's last
/// step; then made read-only, with a manifest. An existing one is kept.
pub fn build_fixture<N: crate::search::rem::Rem + crate::compiled::KernelLanes>(root: &Path, s: &ForwardSample, p: &Profile, threads: Option<usize>) -> Result<PathBuf> {
    use crate::frame::{FrameStep, ForwardState};
    let dir = fixture_root(root).join(s.name());
    let places_line = format!("places {}", s.places(p).iter().map(|(a, b)| format!("{a}:{b}")).collect::<Vec<_>>().join(" "));
    if let Ok(manifest) = std::fs::read_to_string(dir.join("manifest.txt")) {
        if manifest.lines().any(|l| l == places_line) {
            return Ok(dir);
        }
        // Other places on the same tree: its snapshots and manifest again
        // (the tree's frames are a function of the profile's settings), the
        // tree first grown where they need later frames (resumed, as a
        // search resumes it).
        let settings = settings_of(p, threads)?;
        let steps = manifest.lines().find_map(|l| l.strip_prefix("steps ")).and_then(|x| x.parse::<u32>().ok()).unwrap_or(0);
        writable(&dir)?;
        if steps < s.steps(p) {
            let l = p.levels.get(s.level).with_context(|| format!("{}: no level {}", p.name, s.level))?;
            let level = crate::abstraction::Level::parse(&l.spec).map_err(|e| anyhow::anyhow!("{}: level {}: {e}", p.name, l.spec))?;
            let run = crate::settings::Run::new(&settings, level);
            let engine = crate::compiled::Kernels::<N>::new(&run)?;
            let mut st = ForwardState::<N>::resume(&dir, &run)?.with_context(|| format!("{}: no tree to grow", dir.display()))?;
            st.extend(&engine as &dyn FrameStep<N>, &dir, s.steps(p), None)?;
        }
        let snap = dir.join("snap");
        if snap.exists() {
            std::fs::remove_dir_all(&snap)?;
        }
        std::fs::create_dir_all(&snap)?;
        for (step, _) in s.places(p).into_iter().filter(|x| x.0 > 0) {
            ForwardState::<N>::snapshot(&dir, step - 1, &super::sample::snapshot_path(&dir, step - 1), settings.threads(), settings.room)?;
        }
        let steps_line = format!("steps {}", s.steps(p).max(steps));
        let lines: Vec<String> = manifest.lines().map(|l| if l.starts_with("places ") { places_line.clone() } else if l.starts_with("steps ") { steps_line.clone() } else { l.to_string() }).collect();
        std::fs::write(dir.join("manifest.txt"), lines.join("\n") + "\n")?;
        read_only(&dir)?;
        return Ok(dir);
    }
    anyhow::ensure!(s.level == 0, "{}: a sample of a ladder level (filtered by the coarser one's marks) is not built", s.name());
    let l = p.levels.get(s.level).with_context(|| format!("{}: no level {}", p.name, s.level))?;
    let settings = settings_of(p, threads)?;
    let level = crate::abstraction::Level::parse(&l.spec).map_err(|e| anyhow::anyhow!("{}: level {}: {e}", p.name, l.spec))?;
    let run = crate::settings::Run::new(&settings, level);
    let tmp = dir.with_extension("tmp");
    if tmp.exists() {
        std::fs::remove_dir_all(&tmp)?;
    }
    std::fs::create_dir_all(&tmp)?;
    let t = std::time::Instant::now();
    let engine = crate::compiled::Kernels::<N>::new(&run)?;
    let initial = crate::engines::reference::ReferenceEngine::<N>::new(&settings)?.initial()?.canonicalized();
    let mut st = ForwardState::<N>::start(vec![initial], &tmp, settings.clock().steps(p.horizon), settings.minus_one(), &run)?;
    st.extend(&engine as &dyn FrameStep<N>, &tmp, s.steps(p), None)?;
    drop(st);
    // A snapshot of the visited set before each place: a place loads in a
    // read, not a merge of every frame before it.
    std::fs::create_dir_all(tmp.join("snap"))?;
    for (step, _) in s.places(p).into_iter().filter(|x| x.0 > 0) {
        ForwardState::<N>::snapshot(&tmp, step - 1, &super::sample::snapshot_path(&tmp, step - 1), settings.threads(), settings.room)?;
    }
    let manifest = format!(
        "profile {}\nlevel {} {}\nsettings {}\nhorizon {}\nsteps {}\nplaces {}\nformats {}\nbuilt in {:.1} s\n",
        p.name,
        s.level,
        l.spec,
        p.settings.as_deref().unwrap_or(""),
        p.horizon,
        s.steps(p),
        s.places(p).iter().map(|(a, b)| format!("{a}:{b}")).collect::<Vec<_>>().join(" "),
        crate::settings::formats(),
        t.elapsed().as_secs_f64()
    );
    std::fs::write(tmp.join("manifest.txt"), manifest)?;
    std::fs::rename(&tmp, &dir)?;
    read_only(&dir)?;
    Ok(dir)
}

/// Every file and directory under `dir` writable again (a fixture's
/// snapshots made anew).
fn writable(dir: &Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let mut perm = std::fs::metadata(dir)?.permissions();
    perm.set_mode(perm.mode() | 0o200);
    std::fs::set_permissions(dir, perm)?;
    for e in std::fs::read_dir(dir)? {
        let p = e?.path();
        let mut perm = std::fs::metadata(&p)?.permissions();
        perm.set_mode(perm.mode() | 0o200);
        std::fs::set_permissions(&p, perm)?;
        if p.is_dir() {
            writable(&p)?;
        }
    }
    Ok(())
}

/// Every file and directory under `dir` read-only (a fixture is shared).
fn read_only(dir: &Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    for e in std::fs::read_dir(dir)? {
        let p = e?.path();
        if p.is_dir() {
            read_only(&p)?;
        } else {
            let mut perm = std::fs::metadata(&p)?.permissions();
            perm.set_mode(perm.mode() & !0o222);
            std::fs::set_permissions(&p, perm)?;
        }
    }
    let mut perm = std::fs::metadata(dir)?.permissions();
    perm.set_mode(perm.mode() & !0o222);
    std::fs::set_permissions(dir, perm)?;
    Ok(())
}

/// THE SAMPLES' COVERAGE, printed: per modelled phase the rooms by their
/// share of the phase's measured total (largest first, cumulative), each
/// marked where a sample of its own stands for it, and the share the
/// samples cover - what decides which rooms get one.
pub fn print_coverage(profiles: &[Profile]) {
    let phase = |name: &str, of: &dyn Fn(&Profile) -> f64, own: &dyn Fn(&Profile) -> bool| {
        let mut v: Vec<(f64, &Profile)> = profiles.iter().map(|p| (of(p), p)).filter(|x| x.0 > 0.0).collect();
        v.sort_by(|a, b| b.0.total_cmp(&a.0));
        let total: f64 = v.iter().map(|x| x.0).sum();
        let covered: f64 = v.iter().filter(|x| own(x.1)).map(|x| x.0).sum::<f64>() + 0.0;
        println!("COVERAGE {name}: {total:.1} s measured over {} rooms; the samples' own rooms {:.1}%", v.len(), 100.0 * covered / total.max(1e-9));
        let mut acc = 0.0;
        for (t, p) in v.iter().take(12) {
            acc += t;
            println!("  {:<16} {:>9.1} s {:>5.1}% (cumulative {:>5.1}%){}", p.name, t, 100.0 * t / total, 100.0 * acc / total, if own(p) { "  SAMPLED" } else { "" });
        }
    };
    let ph = |p: &Profile| super::Phases::of(p);
    phase("forward", &|p| ph(p).forward, &|p| FORWARD.iter().any(|s| s.profile == p.name));
    phase("concrete", &|p| ph(p).dfs + ph(p).bfs, &|p| CONCRETE.iter().any(|s| s.profile == p.name));
    phase("kernels", &|p| ph(p).kernels, &|p| KERNELS.contains(&p.name.as_str()));
    phase("backward", &|p| ph(p).backward, &|p| FORWARD.iter().any(|s| s.backward && s.profile == p.name));
    phase("level -1 (as measured)", &|p| ph(p).l1, &|_| false);
    phase("wall", &|p| ph(p).wall, &|p| FORWARD.iter().any(|s| s.profile == p.name));
    // What the forward samples run: per place its frame's measured wall and
    // visited states (the load), and their sum (the run's cost).
    let mut cost = 0.0;
    for s in FORWARD {
        let Some(p) = profiles.iter().find(|p| p.name == s.profile) else { continue };
        let l = &p.levels[s.level];
        let at = |f: u32| l.frames.iter().find(|r| r.frame == f);
        let ms: Vec<String> = s.places(p).iter().map(|&(st, _)| at(st + 1).map_or("?".into(), |r| format!("f{} {:.0} ms ({:.1}M visited)", st + 1, r.get(S::Total), r.get(S::Visited) / 1e6))).collect();
        let sum: f64 = s.places(p).iter().filter_map(|&(st, _)| at(st + 1)).map(|r| r.get(S::Total)).sum();
        cost += sum;
        println!("PLACES {}: {} = {:.1} s of frames", s.name(), ms.join(", "), sum / 1e3);
    }
    println!("PLACES: {:.1} s of frames over the forward samples (as the profiles measured them)", cost / 1e3);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The places follow the measured time: the first frame after the
    /// build, a small frame (the first of `SMALL_MS`), the quantiles'
    /// frames within the budget (else the last before them that is), one
    /// frame each from the step before, none twice.
    #[test]
    fn places_are_where_the_time_is() {
        let mut l = LevelProfile::default();
        for (frame, ms) in [(1, 5000.0), (2, 1.0), (3, 1.0), (4, 8.0), (5, 40.0), (6, 50.0)] {
            let mut v = vec![0.0; crate::storage::stats::N];
            v[crate::storage::stats::Registry::index(S::Total)] = ms;
            l.frames.push(super::super::profile::FrameRow { frame, v });
        }
        // Frame 1 (the engine's build) aside: 100 ms over frames 2-6.
        assert_eq!(places_for(&l, &[0.02, 0.2, 0.5, 0.95], 1000.0, false), vec![(1, 1), (2, 1), (4, 1), (5, 1)]);
        assert_eq!(places_for(&l, &[0.02, 0.95], 45.0, false), vec![(1, 1), (2, 1), (4, 1)], "frame 6 over the budget: frame 5");
        assert_eq!(places_for(&l, &[], 1000.0, false), vec![(1, 1), (4, 1)], "the tiny and the small frame alone");
        // Split: frames 2, 3, 5, 6 as their units' two steps, frame 1's aside.
        assert_eq!(places_for(&l, &[0.02, 0.2, 0.5, 0.95], 1000.0, true), vec![(2, 2), (4, 2)]);
    }
}
