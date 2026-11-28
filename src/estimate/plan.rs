//! THE SAMPLES the estimate runs, and THE ESTIMATE: the model applied to
//! every profile, room by room and phase by phase, against what the
//! profile measured.

use anyhow::{Context, Result};
use std::path::{Path, PathBuf};

use super::model::{BackwardCosts, ForwardCosts, Stage};
use super::profile::{LevelProfile, Profile};
use super::sample::{ConcreteRun, ForwardRun};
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
    pub backward: bool,
}

impl ForwardSample {
    /// Its fixture's name (the directory under the fixture store).
    pub fn name(&self) -> String {
        format!("{}-l{}", self.profile.replace('/', "-"), self.level)
    }

    /// Its places `(step, frames)` (`p` its profile).
    pub fn places(&self, p: &Profile) -> Vec<(u32, u32)> {
        p.levels.get(self.level).map_or(Vec::new(), |l| places_for(l, self.quantiles))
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
/// A CONCRETE SAMPLE: a profiled room whose witness the concrete steps
/// follow (`sample::concrete`).
pub struct ConcreteSample {
    pub profile: &'static str,
}

/// The quantiles of a level's measured forward time its places are at.
pub const QUANTILES: &[f64] = &[0.02, 0.2, 0.5, 0.8, 0.97];

/// THE FORWARD SAMPLES.
pub const FORWARD: &[ForwardSample] = &[ForwardSample { profile: "any/1_0", level: 0, quantiles: QUANTILES, backward: true }];

/// THE START-UP SAMPLES: profiles whose level-0 kernel set is built cold
/// (the kernel cache neither read nor written).
pub const KERNELS: &[&str] = &["any/1_0"];

/// THE CONCRETE SAMPLES.
pub const CONCRETE: &[ConcreteSample] = &[];

/// THE PLACES a level's forward is sampled at, from its profile: the frames
/// where its measured time is (`quantiles` of its frames' cumulative wall,
/// the engine's build aside), each one frame from the step before. A frame
/// at a small quantile anchors the per-frame fixed costs; the large ones
/// are where the room spends its time.
pub fn places_for(l: &LevelProfile, quantiles: &[f64]) -> Vec<(u32, u32)> {
    let walls: Vec<(u32, f64)> = l.frames.iter().filter(|f| f.frame > 1).map(|f| (f.frame, f.get(S::Total))).collect();
    let total: f64 = walls.iter().map(|x| x.1).sum();
    let mut out: Vec<(u32, u32)> = Vec::new();
    for &q in quantiles {
        let mut acc = 0.0;
        let Some(&(f, _)) = walls.iter().find(|x| {
            acc += x.1;
            acc >= q * total
        }) else {
            continue;
        };
        if out.last().is_none_or(|p| p.0 + 1 < f) {
            out.push((f - 1, 1));
        }
    }
    out
}

/// A level's CLASS, for the samples the rooms without one of their own
/// take (`nearest`): the arithmetic, the split frame, objects (a level that
/// widens them), and its size (emissions and re-pushed edges, summed).
#[derive(Clone, Copy, Debug)]
pub struct Class {
    pub float: bool,
    pub split: bool,
    pub objects: bool,
    pub size: f64,
}

impl Class {
    pub fn of(p: &Profile, l: &LevelProfile) -> Class {
        let flags = p.settings.as_deref().unwrap_or("");
        Class {
            float: flags.split_whitespace().collect::<Vec<_>>().windows(2).any(|w| w[0] == "--arith" && w[1] != "fixed"),
            split: p.split,
            objects: l.spec.contains('n'),
            size: l.frames.iter().map(|f| f.get(S::Emissions) + f.get(S::RepushEdges)).sum(),
        }
    }

    /// How far `o` is from `self`: a class mismatch first, then the sizes'
    /// log ratio.
    fn distance(&self, o: &Class) -> f64 {
        let mismatch = (self.float != o.float) as u32 * 4 + (self.split != o.split) as u32 * 2 + (self.objects != o.objects) as u32;
        mismatch as f64 * 100.0 + (self.size.max(1.0) / o.size.max(1.0)).ln().abs()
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
    pub run: ForwardRun,
}

/// A concrete sample as run: a step's worker time.
pub struct ConcreteMeasured {
    pub profile: String,
    pub step_s: f64,
    pub run: ConcreteRun,
}

/// A start-up sample as run: its costs.
pub struct KernelMeasured {
    pub profile: String,
    pub costs: super::model::KernelCosts,
}

/// A backward sample as run: its costs.
pub struct BackwardMeasured {
    pub name: String,
    pub costs: BackwardCosts,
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
}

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
fn forward_for<'a>(samples: &'a [ForwardMeasured], p: &Profile, li: usize) -> Option<&'a ForwardMeasured> {
    if let Some(s) = samples.iter().find(|s| s.profile == p.name && s.level == li) {
        return Some(s);
    }
    let c = Class::of(p, &p.levels[li]);
    samples.iter().min_by(|a, b| c.distance(&a.class).total_cmp(&c.distance(&b.class)))
}

/// A forward level's estimate by stage (seconds), its frames summed.
pub fn forward_stages(costs: &ForwardCosts, l: &LevelProfile) -> Vec<f64> {
    let mut out = vec![0.0; Stage::ALL.len()];
    for f in &l.frames {
        for (o, v) in out.iter_mut().zip(costs.frame(|s| f.get(s))) {
            *o += v;
        }
    }
    out
}

/// The concrete search's estimate (seconds): the depth-first try on one
/// worker, then per layer its steps over the workers its parents keep busy
/// (16 parents a task).
fn concrete_estimate(step_s: f64, c: &super::profile::ConcreteProfile, threads: usize) -> f64 {
    let mut t = c.dfs_steps as f64 * step_s;
    for l in &c.layers {
        let tasks = l.before.div_ceil(16).clamp(1, threads.max(1) as u64) as f64;
        t += l.steps as f64 * step_s / tasks;
    }
    t
}

/// A forward level's estimated peak (`VmHWM`, GB): the most over its
/// frames, the edges recorded so far mapped.
fn level_peak(m: &super::model::MemoryCosts, l: &LevelProfile) -> f64 {
    let mut edges = 0.0;
    l.frames
        .iter()
        .map(|f| {
            edges += f.get(S::Edges);
            m.frame(|s| f.get(s), edges).1
        })
        .fold(0.0, f64::max)
}

/// The peak the forward MEASURED: `VmHWM` at its levels' last frames.
fn measured_forward_peak(p: &Profile) -> f64 {
    p.levels.iter().filter_map(|l| l.frames.last()).map(|f| f.get(S::Peak)).fold(0.0, f64::max)
}

/// The peaks of the phases the estimate takes as measured (GB): the
/// start-up's (`VmHWM` at the first frame: level -1's table, the
/// kernels), the arc phases' and the concrete search's (their anonymous
/// peaks and file pages).
fn other_peaks(p: &Profile) -> f64 {
    let start = p.levels.first().and_then(|l| l.frames.first()).map_or(0.0, |f| f.get(S::Peak));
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
        let (mut forward_from, mut forward_peak) = (Vec::new(), 0.0f64);
        for (li, l) in p.levels.iter().enumerate() {
            match forward_for(forward, p, li) {
                Some(s) => {
                    for (a, b) in stages.iter_mut().zip(forward_stages(&s.costs, l)) {
                        *a += b;
                    }
                    forward_from.push(s.name.clone());
                    forward_peak = forward_peak.max(level_peak(&s.memory, l));
                }
                None => forward_from.push("-".into()),
            }
        }
        est.forward = if forward.is_empty() { truth.forward } else { stages.iter().sum() };
        est.backward = match backward.first() {
            Some(b) => p.levels.iter().map(|l| b.costs.level(l)).sum(),
            None => truth.backward,
        };
        let mut concrete_from = None;
        match (&p.concrete, concrete.iter().find(|c| c.profile == p.name).or_else(|| concrete.first())) {
            (Some(c), Some(m)) => {
                est.concrete = concrete_estimate(m.step_s, c, threads);
                concrete_from = Some(m.profile.clone());
            }
            _ => est.concrete = truth.dfs + truth.bfs,
        }
        est.kernels = match kernels.first() {
            Some(k) => p.startup.kernels.iter().map(|s| if s.hit { s.load_s } else { k.costs.set(s) }).sum(),
            None => truth.kernels,
        };
        est.measured = truth.wall - truth.kernels - truth.forward - truth.backward - truth.dfs - truth.bfs;
        let (fp, other) = (forward_peak, other_peaks(p));
        out.push(RoomEstimate { name: p.name.clone(), est, truth, stages, forward_from, concrete_from, peak: (fp.max(other), p.peak_gb.unwrap_or(0.0)), forward_peak: (fp, measured_forward_peak(p)) });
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
pub fn fixture(root: &Path, s: &ForwardSample, p: &Profile, run: &crate::settings::Settings) -> Result<crate::search::tree::TreeDir> {
    let dir = fixture_root(root).join(s.name());
    let t = crate::search::tree::TreeDir::open(&dir, run).with_context(|| format!("the sample {}'s fixture (rewrite estimate fixtures builds it)", s.name()))?;
    anyhow::ensure!(t.last >= s.steps(p), "{}: the fixture reaches step {}, the sample needs {} (rewrite estimate fixtures rebuilds it)", dir.display(), t.last, s.steps(p));
    Ok(t)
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
    if dir.join("manifest.txt").exists() {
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
        "profile {}\nlevel {} {}\nsettings {}\nhorizon {}\nsteps {}\nformats {}\nbuilt in {:.1} s\n",
        p.name,
        s.level,
        l.spec,
        p.settings.as_deref().unwrap_or(""),
        p.horizon,
        s.steps(p),
        crate::settings::formats(),
        t.elapsed().as_secs_f64()
    );
    std::fs::write(tmp.join("manifest.txt"), manifest)?;
    std::fs::rename(&tmp, &dir)?;
    read_only(&dir)?;
    Ok(dir)
}

/// Every file and directory under `dir` read-only (a fixture is shared).
fn read_only(dir: &Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    for e in std::fs::read_dir(dir)? {
        let p = e?.path();
        if p.is_dir() {
            read_only(&p)?;
        }
        let mut perm = std::fs::metadata(&p)?.permissions();
        perm.set_mode(perm.mode() & !0o222);
        std::fs::set_permissions(&p, perm)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The places follow the measured time: one frame each, at the
    /// quantiles, the step before it the start, none twice.
    #[test]
    fn places_are_where_the_time_is() {
        let mut l = LevelProfile::default();
        for (frame, ms) in [(1, 5000.0), (2, 1.0), (3, 1.0), (4, 8.0), (5, 40.0), (6, 50.0)] {
            let mut v = vec![0.0; crate::storage::stats::N];
            v[crate::storage::stats::Registry::index(S::Total)] = ms;
            l.frames.push(super::super::profile::FrameRow { frame, v });
        }
        // Frame 1 (the engine's build) aside: 100 ms over frames 2-6.
        assert_eq!(places_for(&l, &[0.02, 0.2, 0.5, 0.95]), vec![(2, 1), (4, 1), (5, 1)]);
        assert_eq!(places_for(&l, &[]), vec![]);
    }
}
