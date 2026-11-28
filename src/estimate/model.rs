//! THE COST MODEL: a forward frame's wall as a sum of STAGES, each a cost
//! per element of the profile's counts (its DRIVER); measured on a sample
//! frame, applied to every profiled frame its sample stands for.

use crate::storage::stats::{tsc_hz, S};

/// A forward frame's stages: the wave's phases (worker time, as a share of
/// the wave's wall), the wave's idle, the frame end's steps and the
/// checkpoint's (walls), and the rest of the frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Stage {
    /// The units' rows from their keys (`decode_rows`, the cuts).
    Decode,
    /// The kernels' input: the slice's setup and its lanes packed.
    KernelInput,
    /// The kernels themselves.
    Kernel,
    /// The emission: rows keyed and bundled into their routes.
    Emit,
    /// A unit's end: its bundles into per-route chunks.
    UnitEnd,
    /// The re-pushes: grown hulls along their recorded edges.
    Repush,
    /// The region jobs: pushes merged into touched states, edge segments
    /// encoded; and the slices' gathers.
    Regions,
    /// The wave's wall less its workers' timed phases (over the workers).
    Idle,
    /// The frame end: provisional keys made final.
    EndKeys,
    /// The routes sealed against the visited set.
    EndSeal,
    /// The objects ladder's filter.
    EndFilter,
    /// The visited set absorbing the frame.
    EndAbsorb,
    /// The next layer put together.
    EndLayer,
    /// Its wins decoded.
    EndWins,
    /// The edge file's writer joined.
    EndEdgeFile,
    /// The checkpoint: the frame file written, read back and checked.
    CkptFile,
    CkptCheck,
    /// The frame's wall less the wave, its end and its checkpoint (its
    /// frees, the wave's plan: by the states it stored).
    Other,
}

impl Stage {
    pub const ALL: [Stage; 18] = [
        Stage::Decode,
        Stage::KernelInput,
        Stage::Kernel,
        Stage::Emit,
        Stage::UnitEnd,
        Stage::Repush,
        Stage::Regions,
        Stage::Idle,
        Stage::EndKeys,
        Stage::EndSeal,
        Stage::EndFilter,
        Stage::EndAbsorb,
        Stage::EndLayer,
        Stage::EndWins,
        Stage::EndEdgeFile,
        Stage::CkptFile,
        Stage::CkptCheck,
        Stage::Other,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Stage::Decode => "decode",
            Stage::KernelInput => "kernel input",
            Stage::Kernel => "kernel",
            Stage::Emit => "emit",
            Stage::UnitEnd => "unit end",
            Stage::Repush => "re-push",
            Stage::Regions => "regions",
            Stage::Idle => "wave idle",
            Stage::EndKeys => "end: keys",
            Stage::EndSeal => "end: seal",
            Stage::EndFilter => "end: filter",
            Stage::EndAbsorb => "end: absorb",
            Stage::EndLayer => "end: layer",
            Stage::EndWins => "end: wins",
            Stage::EndEdgeFile => "end: edge file",
            Stage::CkptFile => "ckpt: file",
            Stage::CkptCheck => "ckpt: check",
            Stage::Other => "other",
        }
    }

    /// The count its cost is per: the profile's, a function of the search.
    pub fn driver(self) -> Driver {
        match self {
            Stage::Decode | Stage::KernelInput | Stage::Kernel => Driver::LanesIn,
            Stage::Emit | Stage::UnitEnd => Driver::Emissions,
            Stage::Repush => Driver::RepushEdges,
            Stage::Regions => Driver::Pushes,
            Stage::Idle => Driver::Frame,
            Stage::Other => Driver::Stored,
            Stage::EndKeys => Driver::Frame,
            Stage::EndSeal => Driver::Touched,
            Stage::EndFilter | Stage::EndAbsorb | Stage::CkptFile | Stage::CkptCheck => Driver::Stored,
            Stage::EndLayer => Driver::Stored,
            Stage::EndWins => Driver::Kept,
            Stage::EndEdgeFile => Driver::Edges,
        }
    }
}

/// What a stage's cost is per: a count of the profile's frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Driver {
    /// One per frame.
    Frame,
    /// The new states expanded (the kernels' lanes).
    LanesIn,
    /// The rows the kernels emitted (past level -1).
    Emissions,
    /// The edges re-pushed.
    RepushEdges,
    /// The pushes into the routes' states.
    Pushes,
    /// The states the pushes touched.
    Touched,
    /// The next frontier: its new states and its grown ones.
    Stored,
    /// The new states.
    Kept,
    /// The edges recorded.
    Edges,
}

impl Driver {
    pub fn name(self) -> &'static str {
        match self {
            Driver::Frame => "frame",
            Driver::LanesIn => "lane in",
            Driver::Emissions => "emission",
            Driver::RepushEdges => "re-pushed edge",
            Driver::Pushes => "push",
            Driver::Touched => "touched",
            Driver::Stored => "stored",
            Driver::Kept => "new state",
            Driver::Edges => "edge",
        }
    }

    /// Its count in a frame's stats (`get`: a stat by name, its shown
    /// value).
    pub fn count(self, get: impl Fn(S) -> f64) -> f64 {
        match self {
            Driver::Frame => 1.0,
            Driver::LanesIn => get(S::LanesIn),
            Driver::Emissions => get(S::Emissions),
            Driver::RepushEdges => get(S::RepushEdges),
            Driver::Pushes => get(S::Pushes),
            Driver::Touched => get(S::Touched),
            Driver::Stored => get(S::Kept) + get(S::Grown),
            Driver::Kept => get(S::Kept),
            Driver::Edges => get(S::Edges),
        }
    }
}

/// A measured frame's walls by stage (seconds), `threads` its workers: the
/// wave's phases are worker time over the workers (`--phases`' ticks).
pub fn stage_walls(st: &crate::storage::stats::Stats, threads: usize) -> Vec<(Stage, f64)> {
    let hz = tsc_hz();
    let t = threads.max(1) as f64;
    let work = |s: S| st.get(s) as f64 / hz / t;
    let wall = |s: S| st.get(s) as f64 / 1e9;
    // `unit_s` holds setup, pack, kernel and emit; the rest are disjoint.
    let phases = [
        (Stage::Decode, work(S::PhDecode)),
        (Stage::KernelInput, work(S::PhSetup) + work(S::PhPack)),
        (Stage::Kernel, work(S::PhKernel)),
        (Stage::Emit, work(S::PhEmit) + (work(S::PhUnit) - work(S::PhSetup) - work(S::PhPack) - work(S::PhKernel) - work(S::PhEmit)).max(0.0)),
        (Stage::UnitEnd, work(S::PhUnitEnd)),
        (Stage::Repush, work(S::PhRepush)),
        (Stage::Regions, work(S::PhRegions) + work(S::PhGather)),
    ];
    let timed: f64 = phases.iter().map(|x| x.1).sum();
    let mut out: Vec<(Stage, f64)> = phases.to_vec();
    out.push((Stage::Idle, (wall(S::Wave) - timed).max(0.0)));
    for (stage, s) in [
        (Stage::EndKeys, S::EndKeys),
        (Stage::EndSeal, S::EndSeal),
        (Stage::EndFilter, S::EndFilter),
        (Stage::EndAbsorb, S::EndAbsorb),
        (Stage::EndLayer, S::EndLayer),
        (Stage::EndWins, S::EndWins),
        (Stage::EndEdgeFile, S::EndEdgeFile),
        (Stage::CkptFile, S::CkptFile),
        (Stage::CkptCheck, S::CkptCheck),
    ] {
        out.push((stage, wall(s)));
    }
    let end_steps: f64 = [S::EndKeys, S::EndSeal, S::EndFilter, S::EndAbsorb, S::EndLayer, S::EndWins, S::EndEdgeFile].iter().map(|&s| wall(s)).sum();
    let other = wall(S::Total) - wall(S::Wave) - end_steps - wall(S::Ckpt);
    out.push((Stage::Other, other.max(0.0)));
    out
}

/// Stages whose time is the WAVE's (the rest are the frame end's, the
/// checkpoint's and the frame's other).
pub fn in_wave(s: Stage) -> bool {
    matches!(s, Stage::Decode | Stage::KernelInput | Stage::Kernel | Stage::Emit | Stage::UnitEnd | Stage::Repush | Stage::Regions | Stage::Idle)
}

/// A stage's cost: `a` seconds a frame and `c` a driver element.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Fit {
    pub a: f64,
    pub c: f64,
}

impl Fit {
    /// `t = a + c x` over the points `(x, t)`, each weighted by its relative
    /// error (every point counts alike, a small frame's as a big one's),
    /// `a` and `c` at least 0. One point (or one size): a pure per-element
    /// cost (a fixed one where the count is 0).
    pub fn of(points: &[(f64, f64)]) -> Fit {
        let pts: Vec<(f64, f64, f64)> = points.iter().filter(|p| p.1 > 0.0).map(|&(x, t)| (x, t, 1.0 / (t * t))).collect();
        if pts.is_empty() {
            return Fit::default();
        }
        let (sw, sx, st, sxx, sxt) = pts.iter().fold((0.0, 0.0, 0.0, 0.0, 0.0), |s, &(x, t, w)| (s.0 + w, s.1 + w * x, s.2 + w * t, s.3 + w * x * x, s.4 + w * x * t));
        let det = sw * sxx - sx * sx;
        let only_c = |sxx: f64, sxt: f64| if sxx > 0.0 { Fit { a: 0.0, c: (sxt / sxx).max(0.0) } } else { Fit { a: st / sw, c: 0.0 } };
        if det <= 1e-12 * sw * sxx.max(1e-300) {
            // One size: all of it per element (where there are elements).
            return only_c(sxx, sxt);
        }
        let c = (sw * sxt - sx * st) / det;
        let a = (st - c * sx) / sw;
        match (a >= 0.0, c >= 0.0) {
            (true, true) => Fit { a, c },
            (false, _) => only_c(sxx, sxt),
            (true, false) => Fit { a: st / sw, c: 0.0 },
        }
    }

    pub fn at(self, x: f64) -> f64 {
        self.a + self.c * x
    }
}

/// A FORWARD SAMPLE'S COSTS: per stage its fit over the sample's frames
/// (`Fit`: seconds a frame and a driver element; the wave's idle per second
/// of its timed phases).
#[derive(Clone, Debug)]
pub struct ForwardCosts {
    pub fits: Vec<Fit>,
}

/// The stage's index in `Stage::ALL`.
fn index(s: Stage) -> usize {
    Stage::ALL.iter().position(|x| *x == s).expect("a stage")
}

impl ForwardCosts {
    /// From a sample's frames (`threads` its workers).
    pub fn of(frames: &[super::sample::FrameRun], threads: usize) -> ForwardCosts {
        let mut points: Vec<Vec<(f64, f64)>> = vec![Vec::new(); Stage::ALL.len()];
        for f in frames {
            let get = |s: S| f.stats.get(s) as f64;
            let walls = stage_walls(&f.stats, threads);
            let timed: f64 = walls.iter().filter(|(s, _)| in_wave(*s) && *s != Stage::Idle).map(|x| x.1).sum();
            for (k, (stage, t)) in walls.into_iter().enumerate() {
                let x = if stage == Stage::Idle { timed } else { stage.driver().count(get) };
                points[k].push((x, t));
            }
        }
        ForwardCosts { fits: points.iter().map(|p| Fit::of(p)).collect() }
    }

    /// A profiled frame's walls by stage (seconds): each stage's fit at its
    /// driver's count there (`get`: the frame's stat, as shown), the
    /// wave's idle at the wave's timed phases.
    pub fn frame(&self, get: impl Fn(S) -> f64) -> Vec<f64> {
        let mut out: Vec<f64> = Stage::ALL.iter().zip(&self.fits).map(|(s, f)| if *s == Stage::Idle { 0.0 } else { f.at(s.driver().count(&get)) }).collect();
        let timed: f64 = Stage::ALL.iter().zip(&out).filter(|(s, _)| in_wave(**s)).map(|x| x.1).sum();
        out[index(Stage::Idle)] = self.fits[index(Stage::Idle)].at(timed);
        out
    }
}

/// A FORWARD SAMPLE'S MEMORY: per frame the anonymous resident set at its
/// start - the room's own base (its process after the start-up: kernels,
/// key space; as its profile measured it) and its structures: the visited
/// set, the frontier's new and grown states, each its BYTES PER STATE as
/// the sample's largest place holds them, times the resident set's
/// overhead over them there (`overhead`) - the wave's transient over it (a
/// power of the touched states, `c t^p`, fitted over the samples' sampled
/// span peaks: the wave holds a few slices' chunks at once, so it grows
/// slower than the frame), and the file pages: the edge files mapped,
/// every frame's so far (bytes an edge as the sample's frames wrote them).
/// GB.
#[derive(Clone, Debug)]
pub struct MemoryCosts {
    pub visited_b: f64,
    pub new_b: f64,
    pub old_b: f64,
    pub overhead: f64,
    pub transient: (f64, f64),
    pub edge_gb: f64,
}

impl MemoryCosts {
    pub fn of(frames: &[super::sample::FrameRun], places: &[super::sample::Place]) -> MemoryCosts {
        let gb = |s: S, f: &super::sample::FrameRun| f.stats.get(s) as f64 / 1e9;
        let per = |x: (u64, u64)| if x.0 > 0 { x.1 as f64 / x.0 as f64 } else { 0.0 };
        let big = places.iter().max_by_key(|p| p.visited.0);
        let (visited_b, new_b, old_b) = big.map_or((0.0, 0.0, 0.0), |p| (per(p.visited), per(p.frontier), per(p.old)));
        // The overhead: the largest place's start over the smallest's, per
        // byte its structures grew.
        let at = |p: &super::sample::Place| frames.iter().find(|f| f.frame == p.step + 1).map(|f| gb(S::RssStart, f));
        let small = places.iter().min_by_key(|p| p.visited.0);
        let bytes = |p: &super::sample::Place| (p.visited.1 + p.frontier.1 + p.old.1) as f64 / 1e9;
        let overhead = match (big, small) {
            (Some(b), Some(s)) if bytes(b) > bytes(s) => match (at(b), at(s)) {
                (Some(rb), Some(rs)) => ((rb - rs) / (bytes(b) - bytes(s))).clamp(1.0, 4.0),
                _ => 1.0,
            },
            _ => 1.0,
        };
        // c t^p in log space over the frames with a transient.
        let pts: Vec<(f64, f64)> = frames.iter().map(|f| (f.stats.get(S::Touched) as f64, f.peak_gb.0 - gb(S::RssStart, f))).filter(|p| p.0 > 0.0 && p.1 > 0.0).map(|(t, m)| (t.ln(), m.ln())).collect();
        let n = pts.len().max(1) as f64;
        let (mx, my) = (pts.iter().map(|p| p.0).sum::<f64>() / n, pts.iter().map(|p| p.1).sum::<f64>() / n);
        let (sxy, sxx) = pts.iter().fold((0.0, 0.0), |a, p| (a.0 + (p.0 - mx) * (p.1 - my), a.1 + (p.0 - mx) * (p.0 - mx)));
        let power = if sxx > 0.0 { (sxy / sxx).clamp(0.3, 1.0) } else { 1.0 };
        let transient = if pts.is_empty() { (0.0, 1.0) } else { ((my - power * mx).exp(), power) };
        let (eb, edges) = frames.iter().fold((0.0, 0.0), |a, f| (a.0 + gb(S::EdgeBytes, f), a.1 + f.stats.get(S::Edges) as f64));
        MemoryCosts { visited_b, new_b, old_b, overhead, transient, edge_gb: if edges > 0.0 { eb / edges } else { 0.0 } }
    }

    /// A profiled frame's anonymous set at its start (GB): `base` (the
    /// room's, as measured) and its structures (`get`: the frame's stats,
    /// shown units: the visited set after it, the frontier it expanded).
    pub fn start(&self, base: f64, get: impl Fn(S) -> f64) -> f64 {
        base + self.overhead * (self.visited_b * get(S::Visited) + self.new_b * get(S::LanesIn) + self.old_b * get(S::OldIn)) / 1e9
    }

    /// A profiled frame's peak (GB): anonymous (its start and its wave's
    /// transient) and with the file pages (`edges`: the edges recorded
    /// through it).
    pub fn frame(&self, base: f64, get: impl Fn(S) -> f64, edges: f64) -> (f64, f64) {
        let t = get(S::Touched);
        let transient = if t > 0.0 { self.transient.0 * t.powf(self.transient.1) } else { 0.0 };
        let anon = self.start(base, &get) + transient;
        (anon, anon + self.edge_gb * edges)
    }
}

/// A KERNEL SET'S BUILD COSTS, from a cold build (`estimate run
/// --startup`): the tracing per fused node, and a kernel's build (`llc`,
/// `as`, `ld`) as `c n^power` for its fused nodes `n`, fitted over the
/// build's kernels in log space (superlinear: the profiles' assembly is
/// linear while every kernel is small, 2-4x that once one reaches 24k-86k
/// nodes). A set's assembly is its CRITICAL PATH: the larger of its
/// largest kernel's build and every kernel's over the workers.
#[derive(Clone, Debug)]
pub struct KernelCosts {
    pub trace: f64,
    pub c: f64,
    pub power: f64,
}

impl KernelCosts {
    /// From a cold build: its tracing and per kernel (fused nodes, build
    /// wall). Kernels of one size alone fix no power: 1 then.
    pub fn of(trace_s: f64, kernels: &[(usize, f64)]) -> KernelCosts {
        let fused: usize = kernels.iter().map(|k| k.0).sum();
        let pts: Vec<(f64, f64)> = kernels.iter().filter(|k| k.0 > 0 && k.1 > 0.0).map(|&(n, s)| ((n as f64).ln(), s.ln())).collect();
        let m = pts.len().max(1) as f64;
        let (mx, my) = (pts.iter().map(|p| p.0).sum::<f64>() / m, pts.iter().map(|p| p.1).sum::<f64>() / m);
        let (sxy, sxx) = pts.iter().fold((0.0, 0.0), |a, p| (a.0 + (p.0 - mx) * (p.1 - my), a.1 + (p.0 - mx) * (p.0 - mx)));
        // A spread of under 2x in size fixes no power.
        let power = if sxx / m > (2f64.ln() / 2.0).powi(2) { (sxy / sxx).clamp(1.0, 2.5) } else { 1.0 };
        KernelCosts { trace: trace_s / fused.max(1) as f64, c: (my - power * mx).exp(), power }
    }

    /// One kernel's build of `n` fused nodes (seconds).
    pub fn kernel(&self, n: f64) -> f64 {
        if n <= 0.0 { 0.0 } else { self.c * n.powf(self.power) }
    }

    /// A profiled set's cold build (seconds): its tracing and its assembly.
    pub fn set(&self, k: &super::profile::KernelSet) -> f64 {
        let largest = k.largest.iter().copied().max().unwrap_or(0) as f64;
        // Every kernel over the workers: the listed (largest) at their own
        // sizes, the rest at the mean of what is left.
        let listed: f64 = k.largest.iter().map(|&n| self.kernel(n as f64)).sum();
        let rest = k.kernels.saturating_sub(k.largest.len() as u64) as f64;
        let left = (k.fused as f64 - k.largest.iter().sum::<u64>() as f64).max(0.0);
        let all = listed + if rest > 0.0 { rest * self.kernel(left / rest) } else { 0.0 };
        self.trace * k.fused as f64 + self.kernel(largest).max(all / k.workers.max(1) as f64)
    }
}

/// A BACKWARD SAMPLE'S COSTS: per step its reads (per in-edge read), its
/// pulls (per in-edge pulled) and its merge (per node with a set), each a
/// fit over the sample's steps; W put together per node and span.
#[derive(Clone, Debug)]
pub struct BackwardCosts {
    pub read: Fit,
    pub pull: Fit,
    pub merge: Fit,
    pub finish: f64,
}

impl BackwardCosts {
    pub fn of(steps: &[super::sample::ArcRun], finish_s: f64, w: (u64, u64)) -> BackwardCosts {
        let pts = |f: &dyn Fn(&super::sample::ArcRun) -> (f64, f64)| steps.iter().map(f).collect::<Vec<_>>();
        BackwardCosts {
            read: Fit::of(&pts(&|s| (s.in_edges, s.read_s))),
            pull: Fit::of(&pts(&|s| (s.emissions, s.pull_s))),
            merge: Fit::of(&pts(&|s| (s.nodes, s.merge_s))),
            finish: finish_s / (w.0 + w.1).max(1) as f64,
        }
    }

    /// A profiled level's backward (seconds): its steps, and W put together.
    pub fn level(&self, l: &super::profile::LevelProfile) -> f64 {
        use crate::search::backward::A;
        let steps: f64 = l.arc.iter().map(|r| self.read.at(r.get(A::InEdges)) + self.pull.at(r.get(A::Emissions)) + self.merge.at(r.get(A::Nodes))).sum();
        steps + self.finish * (l.w_nodes + l.w_spans) as f64
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Two sizes give the line through both; a fixed cost alone where the
    /// count never moves; never a negative part.
    #[test]
    fn a_fit_is_a_fixed_and_a_per_element_cost() {
        let f = Fit::of(&[(10.0, 3.0), (1000.0, 102.0)]);
        assert!((f.a - 2.0).abs() < 1e-9 && (f.c - 0.1).abs() < 1e-12, "{f:?}");
        let one = Fit::of(&[(50.0, 5.0), (50.0, 5.0)]);
        assert_eq!(one, Fit { a: 0.0, c: 0.1 }, "one size: per element");
        let fixed = Fit::of(&[(1.0, 0.004), (1.0, 0.006)]);
        assert!((fixed.at(1.0) - 0.0048).abs() < 1e-3, "{fixed:?}");
        // Falling with the count: no negative per-element cost.
        let down = Fit::of(&[(10.0, 5.0), (100.0, 4.0)]);
        assert!(down.c == 0.0 && down.a > 4.0 && down.a < 5.0, "{down:?}");
        assert_eq!(Fit::of(&[]), Fit::default());
        assert_eq!(Fit::of(&[(5.0, 0.0)]), Fit::default(), "a zero time: no point");
    }

    /// A cold build's kernels give `llc`'s power over their sizes; a set's
    /// assembly is its largest kernel's build or every kernel's over the
    /// workers, whichever is longer; one size alone fixes no power.
    #[test]
    fn a_kernel_set_builds_on_its_critical_path() {
        let kernels: Vec<(usize, f64)> = [1000usize, 4000, 16000, 64000].iter().map(|&n| (n, 2e-5 * (n as f64).powf(1.5))).collect();
        let k = KernelCosts::of(10.0, &kernels);
        assert!((k.power - 1.5).abs() < 1e-9 && (k.c - 2e-5).abs() < 1e-12, "{k:?}");
        assert!((k.trace - 10.0 / 85000.0).abs() < 1e-12);
        let set = |largest: Vec<u64>, kernels: u64, fused: u64| super::super::profile::KernelSet { kernels, fused, largest, workers: 16, ..Default::default() };
        // One big kernel: its own build is the path.
        let one = set(vec![64000], 100, 64000 + 99 * 1000);
        assert!((k.set(&one) - (k.trace * one.fused as f64 + k.kernel(64000.0))).abs() < 1e-9);
        // Many small ones: their sum over the workers.
        let many = set(vec![1000], 1600, 1_600_000);
        assert!((k.set(&many) - (k.trace * many.fused as f64 + 1600.0 * k.kernel(1000.0) / 16.0)).abs() < 1e-6);
        assert_eq!(KernelCosts::of(1.0, &[(2000, 0.1), (2100, 0.11)]).power, 1.0, "under 2x in size: no power");
    }
}
