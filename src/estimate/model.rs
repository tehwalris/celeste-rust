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
            Stage::Kernel => "kernel execution",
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
            // The provisional keys are a route's: measured, (6,0)'s 8-528 ms
            // a frame at 20-744 routes (0.4-0.7 ms a route) while its pushes
            // grew 3k-242M; nothing where few codes are new.
            Stage::EndKeys => Driver::Routes,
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
    /// The routes the wave's pushes went to.
    Routes,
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
            Driver::Routes => "route",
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
            Driver::Routes => get(S::Routes),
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

/// A cost fitted over MANY points (a backward's steps): `a` seconds a step
/// and `c` a driver element.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Fit {
    pub a: f64,
    pub c: f64,
}

impl Fit {
    /// `t = a + c x` over the points `(x, t)`, each weighted by its relative
    /// error (every point counts alike, a small step's as a big one's),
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

/// A stage's measured COST CURVE: its seconds at its driver's count, read
/// off a sample's points `(x, t)` (one a place): between two points a
/// power of the count (a straight line in log-log; a line where an end is
/// 0: a count none, a stage that did not run), below the smallest the
/// smallest's time (the frame's fixed part), above the largest the
/// largest's plus the marginal cost of the last two (seconds an element,
/// at least 0). Not one line over every size: a frame's cost is CONCAVE
/// in its counts - a small frame pays its routes', units' and workers'
/// overheads on few elements, a big one only the elements - and a line
/// fitted over a 5 ms, a 30 ms and a 5 s frame misses both ends (measured
/// over the profiles: a ladder level's 4 ms frames estimated at 26 ms,
/// +250-550% a level).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Curve {
    /// `(x, t)` by `x`, each `x` once (the mean of its times).
    pts: Vec<(f64, f64)>,
}

impl Curve {
    pub fn of(points: &[(f64, f64)]) -> Curve {
        let mut p: Vec<(f64, f64)> = points.iter().map(|&(x, t)| (x.max(0.0), t.max(0.0))).collect();
        p.sort_by(|a, b| a.0.total_cmp(&b.0));
        let mut pts: Vec<(f64, f64, f64)> = Vec::new();
        for (x, t) in p {
            match pts.last_mut() {
                Some(l) if l.0 == x => {
                    l.1 += t;
                    l.2 += 1.0;
                }
                _ => pts.push((x, t, 1.0)),
            }
        }
        Curve { pts: pts.into_iter().map(|(x, t, n)| (x, t / n)).collect() }
    }

    pub fn at(&self, x: f64) -> f64 {
        let p = &self.pts;
        match p.len() {
            0 => 0.0,
            1 => p[0].1,
            n if x >= p[n - 1].0 => {
                let ((x1, t1), (x2, t2)) = (p[n - 2], p[n - 1]);
                t2 + ((t2 - t1) / (x2 - x1)).max(0.0) * (x - x2)
            }
            _ if x <= p[0].0 => p[0].1,
            _ => {
                let i = p.iter().position(|q| q.0 >= x).expect("x within the points");
                let ((x1, t1), (x2, t2)) = (p[i - 1], p[i]);
                if x1 > 0.0 && t1 > 0.0 && t2 > 0.0 {
                    t1 * (x / x1).powf((t2 / t1).ln() / (x2 / x1).ln())
                } else {
                    t1 + (t2 - t1) * (x - x1) / (x2 - x1)
                }
            }
        }
    }
}

/// A FORWARD SAMPLE'S COSTS: per stage its curve over the sample's places
/// (`Curve`: seconds at its driver's count; the wave's idle at the wave's
/// timed phases).
#[derive(Clone, Debug)]
pub struct ForwardCosts {
    pub curves: Vec<Curve>,
}

/// The stage's index in `Stage::ALL`.
fn index(s: Stage) -> usize {
    Stage::ALL.iter().position(|x| *x == s).expect("a stage")
}

impl ForwardCosts {
    /// From a sample's frames (`threads` its workers; `clock`: its room's).
    /// Its UNIT is a frame, its steps together: a split room's two steps
    /// cost apart from each other (measured: (6,1) 100%'s odd steps 948 ns
    /// a lane in wall against its even 322, and its even steps came out
    /// +30-50% on curves of the odd ones).
    pub fn of(frames: &[super::sample::FrameRun], threads: usize, clock: crate::settings::Clock) -> ForwardCosts {
        let mut units: Vec<(u32, crate::storage::stats::Stats)> = Vec::new();
        for f in frames {
            let unit = clock.frame_of(f.frame);
            match units.last_mut() {
                Some(u) if u.0 == unit => u.1.merge(&f.rep.stats),
                _ => units.push((unit, f.rep.stats)),
            }
        }
        let mut points: Vec<Vec<(f64, f64)>> = vec![Vec::new(); Stage::ALL.len()];
        for (_, st) in &units {
            let get = |s: S| st.get(s) as f64;
            let walls = stage_walls(st, threads);
            let timed: f64 = walls.iter().filter(|(s, _)| in_wave(*s) && *s != Stage::Idle).map(|x| x.1).sum();
            for (k, (stage, t)) in walls.into_iter().enumerate() {
                let x = if stage == Stage::Idle { timed } else { stage.driver().count(get) };
                points[k].push((x, t));
            }
        }
        ForwardCosts { curves: points.iter().map(|p| Curve::of(p)).collect() }
    }

    /// A profiled frame's walls by stage (seconds): each stage's curve at
    /// its driver's count there (`get`: the frame's stat, as shown), the
    /// wave's idle at the wave's timed phases.
    pub fn frame(&self, get: impl Fn(S) -> f64) -> Vec<f64> {
        let mut out: Vec<f64> = Stage::ALL.iter().zip(&self.curves).map(|(s, c)| if *s == Stage::Idle { 0.0 } else { c.at(s.driver().count(&get)) }).collect();
        let timed: f64 = Stage::ALL.iter().zip(&out).filter(|(s, _)| in_wave(**s)).map(|x| x.1).sum();
        out[index(Stage::Idle)] = self.curves[index(Stage::Idle)].at(timed);
        out
    }
}

/// A FORWARD SAMPLE'S MEMORY: per frame the anonymous resident set at its
/// start - the room's own base (its process after the start-up: kernels,
/// key space; as its profile measured it) and its structures: the visited
/// set, the frontier's new and grown states, each its BYTES PER STATE as
/// the sample's largest place holds them, on the resident set's curve
/// over them as the search BUILDS them (the profile's own starts at the
/// sample's places over its base: a place loaded from a snapshot
/// holds them compactly, (6,0)'s f115 1.35 GB loaded against 2.38 GB
/// built, so an overhead measured on the sample put its f138 at 5.6 GB
/// against 9.1)
/// - the wave's transient over it (a power of the touched states, `c t^p`,
/// fitted over the sample's sampled span peaks, its frames of a sampler's
/// period or more: the wave holds a few slices' chunks at once, so it
/// grows slower than the frame), and the file pages: the room's own (its
/// first frame's) and the edge files mapped, every frame's so far, as the
/// profile wrote them times the sample's bytes over the profile's on the
/// same frames (`edge_scale`: an edge's bytes fall as its frame grows,
/// (6,0) 0.84 at f115, 0.33 over its frames, so bytes an edge put its f138
/// at 9.4 GB of pages against 2.6). GB.
#[derive(Clone, Debug)]
pub struct MemoryCosts {
    pub visited_b: f64,
    pub new_b: f64,
    pub old_b: f64,
    /// The resident set over the base (GB) at the structures' bytes (GB).
    pub structures: Curve,
    pub transient: (f64, f64),
    pub edge_scale: f64,
}

impl MemoryCosts {
    /// From a sample's frames and places, `l` its profiled level.
    pub fn of(frames: &[super::sample::FrameRun], places: &[super::sample::Place], l: &super::profile::LevelProfile) -> MemoryCosts {
        let gb = |s: S, f: &super::sample::FrameRun| f.rep.stats.get(s) as f64 / 1e9;
        let row = |frame: u32| l.frames.iter().find(|r| r.frame == frame);
        let per = |x: (u64, u64)| if x.0 > 0 { x.1 as f64 / x.0 as f64 } else { 0.0 };
        let big = places.iter().max_by_key(|p| p.visited.0);
        let (visited_b, new_b, old_b) = big.map_or((0.0, 0.0, 0.0), |p| (per(p.visited), per(p.frontier), per(p.old)));
        // The profile's start over its base at the places, against the
        // structures' bytes there: a curve, its marginal past the largest
        // (the built set's slack falls as it grows: (6,0) 2.37 a byte at
        // f115 on average, 1.88 from f93 on; the average put its f138 at
        // 10.5 GB against 9.1).
        let bytes = |p: &super::sample::Place| (p.visited.1 + p.frontier.1 + p.old.1) as f64 / 1e9;
        let base = l.frames.first().map_or(0.0, |r| r.get(S::RssStart));
        let mut built = vec![(0.0, 0.0)];
        built.extend(places.iter().filter_map(|p| Some((bytes(p), (row(p.step + 1)?.get(S::RssStart) - base).max(0.0)))));
        let structures = Curve::of(&built);
        // c t^p in log space over the frames with a transient the sampler
        // resolves (a frame shorter than its period is sampled at its ends
        // only: its tiny transient bent (6,0)'s power from 0.66 to 0.41,
        // its peak frame's transient from 6.2 GB to 4.0 against 6.17).
        let period = crate::metrics::SAMPLE_PERIOD.as_secs_f64();
        let pts: Vec<(f64, f64)> = frames.iter().filter(|f| f.wall_s >= period).map(|f| (f.rep.stats.get(S::Touched) as f64, f.peak_gb.0 - gb(S::RssStart, f))).collect();
        // One size fixes no power: the profiles' across their rooms (each
        // room's largest transient over its touched states: 0.48).
        let transient = power_fit(&pts, 0.0, (0.3, 1.0), 0.5).unwrap_or((0.0, 1.0));
        let (sampled, profiled) = frames.iter().fold((0.0, 0.0), |a, f| (a.0 + gb(S::EdgeBytes, f), a.1 + row(f.frame).map_or(0.0, |r| r.get(S::EdgeBytes))));
        MemoryCosts { visited_b, new_b, old_b, structures, transient, edge_scale: if profiled > 0.0 { sampled / profiled } else { 1.0 } }
    }

    /// A profiled frame's anonymous set at its start (GB): `base` (the
    /// room's, as measured) and its structures (`get`: the frame's stats,
    /// shown units: the visited set after it, the frontier it expanded),
    /// their bytes on the built curve.
    pub fn start(&self, base: f64, get: impl Fn(S) -> f64) -> f64 {
        base + self.structures.at((self.visited_b * get(S::Visited) + self.new_b * get(S::LanesIn) + self.old_b * get(S::OldIn)) / 1e9)
    }

    /// A profiled frame's peak (GB): anonymous (its start and its wave's
    /// transient) and with the file pages (`base`: the room's anonymous set
    /// and file pages at its first frame; `edge_gb`: the profile's edge
    /// bytes through this frame).
    pub fn frame(&self, base: (f64, f64), get: impl Fn(S) -> f64, edge_gb: f64) -> (f64, f64) {
        let t = get(S::Touched);
        let transient = if t > 0.0 { self.transient.0 * t.powf(self.transient.1) } else { 0.0 };
        let anon = self.start(base.0, &get) + transient;
        (anon, anon + base.1 + self.edge_scale * edge_gb)
    }
}

/// `y = c x^p` over the points with both positive, fitted in log space (`p`
/// within `clamp`); where the logs of `x` vary by no more than `spread`
/// (their variance), `p` is `fixed`. `None`: no point.
fn power_fit(points: &[(f64, f64)], spread: f64, clamp: (f64, f64), fixed: f64) -> Option<(f64, f64)> {
    let pts: Vec<(f64, f64)> = points.iter().filter(|p| p.0 > 0.0 && p.1 > 0.0).map(|p| (p.0.ln(), p.1.ln())).collect();
    if pts.is_empty() {
        return None;
    }
    let n = pts.len() as f64;
    let (mx, my) = (pts.iter().map(|p| p.0).sum::<f64>() / n, pts.iter().map(|p| p.1).sum::<f64>() / n);
    let (sxy, sxx) = pts.iter().fold((0.0, 0.0), |a, p| (a.0 + (p.0 - mx) * (p.1 - my), a.1 + (p.0 - mx) * (p.0 - mx)));
    let p = if sxx > 0.0 && sxx / n > spread { (sxy / sxx).clamp(clamp.0, clamp.1) } else { fixed };
    Some(((my - p * mx).exp(), p))
}

/// A KERNEL SET'S START-UP COSTS, from a sample built cold and loaded back
/// (`estimate run --startup`), all of it from the build thread's start to
/// its end: the tracing per fused node; a kernel's job (`llc`, `as`, `ld`,
/// its `AsmKernel` made) as `c n^power` for its fused nodes `n`, fitted
/// over the build's kernels in log space (superlinear: the profiles'
/// assembly is linear while every kernel is small, 2-4x that once one
/// reaches 24k-86k nodes); what follows the kernels' pool (`unify`, the
/// cache's store, the thread's end) per fused node; and a cache hit's load
/// per fused node. A build's assembly is its CRITICAL PATH: the larger of
/// its largest kernel's job and every kernel's over the workers.
#[derive(Clone, Debug)]
pub struct KernelCosts {
    pub trace: f64,
    pub c: f64,
    pub power: f64,
    pub finish: f64,
    pub load: f64,
}

impl KernelCosts {
    /// From a sample's build `cold` (its tracing, its pool, its kernels'
    /// (fused nodes, job wall), its whole) and its load `hit`. Kernels of
    /// one size alone fix no power: 1 then.
    pub fn of(cold: &crate::compiled::KernelSet, hit: &crate::compiled::KernelSet) -> KernelCosts {
        let per = |s: f64, n: u64| s / n.max(1) as f64;
        let pts: Vec<(f64, f64)> = cold.walls.iter().map(|&(n, s)| (n as f64, s)).collect();
        // A spread of under 2x in size fixes no power.
        let (c, power) = power_fit(&pts, (2f64.ln() / 2.0).powi(2), (1.0, 2.5), 1.0).unwrap_or((0.0, 1.0));
        KernelCosts { trace: per(cold.trace_s, cold.fused), c, power, finish: per(cold.wall_s - cold.trace_s - cold.pool_s, cold.fused), load: per(hit.load_s, hit.fused) }
    }

    /// One kernel's build of `n` fused nodes (seconds).
    pub fn kernel(&self, n: f64) -> f64 {
        if n <= 0.0 { 0.0 } else { self.c * n.powf(self.power) }
    }

    /// A profiled set's start-up (seconds): a hit's load, a build's tracing,
    /// assembly and what follows it.
    pub fn set(&self, k: &crate::compiled::KernelSet) -> f64 {
        if k.hit {
            return self.load * k.fused as f64;
        }
        let largest = k.largest.iter().copied().max().unwrap_or(0) as f64;
        // Every kernel over the workers: the listed (largest) at their own
        // sizes, the rest at the mean of what is left.
        let listed: f64 = k.largest.iter().map(|&n| self.kernel(n as f64)).sum();
        let rest = k.kernels.saturating_sub(k.largest.len() as u64) as f64;
        let left = (k.fused as f64 - k.largest.iter().sum::<u64>() as f64).max(0.0);
        let all = listed + if rest > 0.0 { rest * self.kernel(left / rest) } else { 0.0 };
        (self.trace + self.finish) * k.fused as f64 + self.kernel(largest).max(all / k.workers.max(1) as f64)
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

    /// A curve passes through its points, a power of the count between two
    /// (concave where the cost per element falls), the smallest's time
    /// below them, the last two's marginal cost above; one size once.
    #[test]
    fn a_curve_reads_a_cost_off_its_points() {
        let c = Curve::of(&[(1.0, 0.004), (1e3, 0.030), (1e6, 1.0), (1e7, 5.5)]);
        for (x, t) in [(1.0, 0.004), (1e3, 0.030), (1e6, 1.0), (1e7, 5.5)] {
            assert!((c.at(x) - t).abs() < 1e-9 * t.max(1.0), "{x}: {}", c.at(x));
        }
        // Between 1e3 and 1e6 a power: at the geometric middle the
        // geometric mean of the times.
        assert!((c.at(10f64.powf(4.5)) - (0.030f64 * 1.0).sqrt()).abs() < 1e-9);
        assert_eq!(c.at(0.0), 0.004, "below the smallest: its fixed part");
        // Above: 5.5 s plus (5.5 - 1.0) / 9e6 s an element.
        assert!((c.at(2e7) - (5.5 + 4.5 / 9e6 * 1e7)).abs() < 1e-9);
        let one = Curve::of(&[(50.0, 0.004), (50.0, 0.006)]);
        assert!((one.at(1.0) - 0.005).abs() < 1e-12 && one.at(1e9) == one.at(1.0), "one size: its mean");
        // A falling cost: flat past the largest.
        assert_eq!(Curve::of(&[(10.0, 5.0), (100.0, 4.0)]).at(1e4), 4.0);
        // An end at 0 (no elements, or no time): a line to the next point;
        // a count in seconds (the idle's) as any other.
        let zero = Curve::of(&[(0.0, 0.002), (100.0, 0.012), (1e4, 0.1)]);
        assert!((zero.at(50.0) - 0.007).abs() < 1e-12 && (zero.at(1e3) - 0.012 * 10f64.powf(0.5 * (0.1f64 / 0.012).ln() / 10f64.ln())).abs() < 1e-12);
        let idle = Curve::of(&[(1.5e-4, 0.0045), (0.005, 0.008), (0.3, 0.03)]);
        assert!((idle.at(1.5e-4) - 0.0045).abs() < 1e-15 && (idle.at(0.3) - 0.03).abs() < 1e-15, "seconds are no count of 1");
        assert_eq!(Curve::default().at(3.0), 0.0);
    }

    /// A sample's kernels give their jobs' power over their sizes; a built
    /// set's assembly is its largest kernel's job or every kernel's over
    /// the workers, whichever is longer, its tracing and what follows its
    /// pool per fused node; a hit's load per fused node; one size alone
    /// fixes no power.
    #[test]
    fn a_kernel_set_builds_on_its_critical_path() {
        use crate::compiled::KernelSet;
        let walls: Vec<(usize, f64)> = [1000usize, 4000, 16000, 64000].iter().map(|&n| (n, 2e-5 * (n as f64).powf(1.5))).collect();
        let cold = KernelSet { trace_s: 10.0, pool_s: 30.0, wall_s: 42.5, fused: 85000, walls, ..Default::default() };
        let k = KernelCosts::of(&cold, &KernelSet { hit: true, load_s: 1.7, fused: 85000, ..Default::default() });
        assert!((k.power - 1.5).abs() < 1e-9 && (k.c - 2e-5).abs() < 1e-12, "{k:?}");
        assert!((k.trace - 10.0 / 85000.0).abs() < 1e-12 && (k.finish - 2.5 / 85000.0).abs() < 1e-12 && (k.load - 2e-5).abs() < 1e-12, "{k:?}");
        let set = |largest: Vec<u64>, kernels: u64, fused: u64| KernelSet { kernels, fused, largest, workers: 16, ..Default::default() };
        // One big kernel: its own job is the path.
        let one = set(vec![64000], 100, 64000 + 99 * 1000);
        assert!((k.set(&one) - ((k.trace + k.finish) * one.fused as f64 + k.kernel(64000.0))).abs() < 1e-9);
        // Many small ones: their sum over the workers.
        let many = set(vec![1000], 1600, 1_600_000);
        assert!((k.set(&many) - ((k.trace + k.finish) * many.fused as f64 + 1600.0 * k.kernel(1000.0) / 16.0)).abs() < 1e-6);
        // A hit: its load.
        assert!((k.set(&KernelSet { hit: true, load_s: 99.0, ..many }) - 32.0).abs() < 1e-9);
        let small = KernelSet { walls: vec![(2000, 0.1), (2100, 0.11)], ..Default::default() };
        assert_eq!(KernelCosts::of(&small, &KernelSet::default()).power, 1.0, "under 2x in size: no power");
    }
}
