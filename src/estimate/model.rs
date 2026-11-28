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
    /// The frame's wall less the wave, its end and its checkpoint.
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
            Stage::Idle | Stage::Other => Driver::Frame,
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
/// start (the visited set, the frontier, the process: a fit by the visited
/// states), the wave's transient over it (the routes' touched states, the
/// workers' buffers: a fit by the touched states), and the file pages: the
/// edge files mapped, every frame's so far (bytes an edge as the sample's
/// frames wrote them). GB.
#[derive(Clone, Debug)]
pub struct MemoryCosts {
    pub start: Fit,
    pub transient: Fit,
    pub edge_gb: f64,
}

impl MemoryCosts {
    pub fn of(frames: &[super::sample::FrameRun]) -> MemoryCosts {
        let gb = |s: S, f: &super::sample::FrameRun| f.stats.get(s) as f64 / 1e9;
        let start: Vec<(f64, f64)> = frames.iter().map(|f| ((f.stats.get(S::Visited) as f64), gb(S::RssStart, f))).collect();
        let transient: Vec<(f64, f64)> = frames.iter().map(|f| (f.stats.get(S::Touched) as f64, (f.peak_gb.0 - gb(S::RssStart, f)).max(0.0))).collect();
        let (bytes, edges) = frames.iter().fold((0.0, 0.0), |a, f| (a.0 + gb(S::EdgeBytes, f), a.1 + f.stats.get(S::Edges) as f64));
        MemoryCosts { start: Fit::of(&start), transient: Fit::of(&transient), edge_gb: if edges > 0.0 { bytes / edges } else { 0.0 } }
    }

    /// A profiled frame's peak (GB): anonymous (its start and its wave's
    /// transient) and with the file pages (`edges`: the edges recorded
    /// through it).
    pub fn frame(&self, get: impl Fn(S) -> f64, edges: f64) -> (f64, f64) {
        let anon = self.start.at(get(S::Visited)) + self.transient.at(get(S::Touched));
        (anon, anon + self.edge_gb * edges)
    }
}

/// A KERNEL SET'S BUILD COSTS, from a cold build: the tracing per fused
/// node; per kernel its build (`llc`, `as`, `ld`) as a fit by its fused
/// nodes. A set's assembly is its CRITICAL PATH: the larger of its largest
/// kernel's build and every kernel's over the workers.
#[derive(Clone, Debug)]
pub struct KernelCosts {
    pub trace: f64,
    pub build: Fit,
}

impl KernelCosts {
    pub(crate) fn of(b: &crate::compiled::asm_kernel::ColdBuild) -> KernelCosts {
        let fused: usize = b.kernels.iter().map(|k| k.0).sum();
        KernelCosts { trace: b.trace_s / fused.max(1) as f64, build: Fit::of(&b.kernels.iter().map(|&(n, s)| (n as f64, s)).collect::<Vec<_>>()) }
    }

    /// A profiled set's cold build (seconds): its tracing and its assembly.
    pub fn set(&self, k: &super::profile::KernelSet) -> f64 {
        let largest = k.largest.iter().copied().max().unwrap_or(0) as f64;
        let all = k.kernels as f64 * self.build.a + self.build.c * k.fused as f64;
        self.trace * k.fused as f64 + self.build.at(largest).max(all / k.workers.max(1) as f64)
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
    pub fn of(run: &super::sample::BackwardRun) -> BackwardCosts {
        let pts = |f: &dyn Fn(&super::sample::ArcRun) -> (f64, f64)| run.steps.iter().map(f).collect::<Vec<_>>();
        BackwardCosts {
            read: Fit::of(&pts(&|s| (s.in_edges, s.read_s))),
            pull: Fit::of(&pts(&|s| (s.emissions, s.pull_s))),
            merge: Fit::of(&pts(&|s| (s.nodes, s.merge_s))),
            finish: run.finish_s / (run.w.0 + run.w.1).max(1) as f64,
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
}
