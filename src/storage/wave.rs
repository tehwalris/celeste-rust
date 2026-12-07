//! THE WAVE: one frame of the hull forward (plans/architecture.md "The
//! forward: hulls and storage"): NEW states through the kernels (`unit`),
//! OLD ones re-pushed along their recorded edges (`repush`), region jobs
//! (`route`) overlapping the units, the frame's end. A function of the frame
//! (pushes merge order-free).

use crate::search::hull::HullOf;
use anyhow::{anyhow, ensure, Context, Result};
use celeste_engine::runtime2::Rt2;
use std::sync::atomic::{AtomicUsize, Ordering};

use rustc_hash::FxHashMap;

use super::cells;
use super::decode::Skeletons;
use super::edges::XferTable;
use super::frontier::{ByLayer, Frontier, Old, OldLayer};
use super::layer::{bits, Layer};
use super::repush::{self, Olds};
use super::route::{Chunk, RegionCtx, RouteState, Routes};
use super::set::Table;
use super::stats::{Lap, Stats, S};
use super::unit::UnitSink;
use super::visited::{Key, VisitedSet};
use super::Sk;
use crate::frame::FrameStep;
use crate::prune::Prunes;
use crate::search::rem::{Pair, Rem};
use celeste_engine::exact::{KeyAdditions, MissKey, Provisional};

/// A WAVE's outcome: the next frontier (its new states with their
/// skeletons), the new states' wins, the frame's stats.
pub struct Wave<N: Rem> {
    pub frontier: Frontier<N>,
    /// The new states' wins: per entry of `frontier.new` (ascending) its win
    /// cells.
    pub(crate) wins: Vec<(u32, u64)>,
    pub stats: Stats,
    /// The shapes the wave numbered and what the key space gained.
    pub(crate) shapes: Vec<(u32, u64)>,
    pub(crate) keys: KeyAdditions<N>,
}

/// Lanes per unit (one kernel call): its bundles in the caches (4096: 5% of
/// a room (3,0) frame), the kernel's last call padded little. The same at
/// every thread count: the units cut the bundles.
const UNIT_LANES: usize = 1024;

/// A KERNEL unit: whole entries of one shape of the new layer (at most
/// `UNIT_LANES` + 63 states) and its first state's place; or a RE-PUSH unit.
enum UnitSpec {
    Kernel { entries: std::ops::Range<usize>, state: usize, lanes: u32 },
    Repush(repush::Unit),
}

/// A re-push unit's bundles per slice lane: about what a kernel lane emits
/// (26 at r62h57's f56), so a slice holds about as many records either way.
const REPUSH_PER_LANE: usize = 32;

impl UnitSpec {
    /// Its weight in a slice: the states it runs; a re-push unit's bundles
    /// as the lanes that emit as many (`REPUSH_PER_LANE`).
    fn lanes(&self) -> usize {
        match self {
            UnitSpec::Kernel { lanes, .. } => *lanes as usize,
            UnitSpec::Repush(r) => r.bundles.div_ceil(REPUSH_PER_LANE),
        }
    }
}

/// Units of about `UNIT_LANES` lanes, never across a shape (entries set-wide).
fn units_of<N: Rem>(layer: &Layer<N>) -> Vec<UnitSpec> {
    let slots = cells::SLOTS;
    let mut out = Vec::new();
    let mut cur: Option<(u32, usize, usize, u32)> = None;
    let (mut e, mut st) = (0usize, 0usize);
    for (region, t) in layer.set.tables() {
        let shape = region / slots;
        for m in t.masks() {
            let n = m.count_ones();
            cur = match cur {
                Some((sh, a, s0, l)) if sh == shape && (l as usize) < UNIT_LANES => Some((sh, a, s0, l + n)),
                Some((_, a, s0, l)) => {
                    out.push(UnitSpec::Kernel { entries: a..e, state: s0, lanes: l });
                    Some((shape, e, st, n))
                }
                None => Some((shape, e, st, n)),
            };
            e += 1;
            st += n as usize;
        }
    }
    if let Some((_, a, s0, l)) = cur {
        out.push(UnitSpec::Kernel { entries: a..e, state: s0, lanes: l });
    }
    out
}

/// Input lanes per SLICE (slices cut the segments): units run at most two
/// slices past the gathered. 256k against 1M: a quarter of the records
/// held, the same wall.
const SLICE_LANES: usize = 1 << 18;

fn slices_of(units: &[UnitSpec]) -> Vec<std::ops::Range<usize>> {
    let mut out = Vec::new();
    let (mut a, mut lanes) = (0usize, 0usize);
    for (k, u) in units.iter().enumerate() {
        lanes += u.lanes();
        if lanes >= SLICE_LANES {
            out.push(a..k + 1);
            (a, lanes) = (k + 1, 0);
        }
    }
    if a < units.len() {
        out.push(a..units.len());
    }
    out
}

/// Stack per frame worker: kernel spill frames reach ~83 MB (virtual; each
/// call checks it fits, `asm_kernel::set_thread_stack`).
const WORKER_STACK: usize = 512 << 20;

/// What a wave reads and grows besides its frontier (the forward's; the
/// pipeline's workers read it all).
pub(crate) struct WaveCtx<'a, N: Rem> {
    pub(crate) visited: &'a mut VisitedSet<N>,
    pub(crate) xfers: &'a mut XferTable<N>,
    /// What the frame prunes by (the hot forms: level -1 and the ladder in
    /// the sinks, the cuts in `run_unit`, the ladder at the frame's end).
    pub(crate) prunes: &'a Prunes<'a, N>,
    pub(crate) frame: u32,
    /// The level's `edges/` dir: edges are recorded only with one.
    pub(crate) edges_dir: Option<&'a std::path::Path>,
    /// The tree's edge files (the re-pushes read them; `None`: a frontier
    /// without old states).
    pub(crate) edges: Option<&'a super::edges::EdgeFiles>,
    /// The forward's skeletons, registered by the emissions: the next layer's.
    pub(crate) skeletons: &'a Skeletons<N>,
    /// A tool's observer of the frame's rows (`frame::RowCheck`; none in
    /// production).
    pub(crate) check: Option<&'a dyn crate::frame::RowCheck<N>>,
}

#[derive(Default)]
struct UnitScratch {
    rows: Vec<(Key, u32)>,
    cells: Vec<u32>,
    live: Vec<usize>,
}

/// ONE KERNEL UNIT: its states DECODED, the cuts' (`Prunes::not_expanded`,
/// decided here, fresh or resumed) left out, the rest through the engine
/// with their hulls.
fn run_unit<N: Rem>(sh: &Shared<N>, u: u32, entries: std::ops::Range<usize>, state: usize, sink: &mut UnitSink<'_, N>, sc: &mut UnitScratch) -> Result<()> {
    let (layer, hulls) = (&sh.front.new, &sh.front.hulls[..]);
    let t_dec = sink.stats.tick_start();
    sink.begin(u);
    sc.rows.clear();
    sc.cells.clear();
    let mut state = state;
    let tables = layer.set.tables();
    let (mut ti, mut local) = layer.set.locate(&sh.plan.starts, entries.start)?;
    let mut region = tables[ti].0;
    for _ in entries {
        while local as usize >= tables[ti].1.len() {
            (ti, local) = (ti + 1, 0);
            region = tables[ti].0;
        }
        let t = &tables[ti].1;
        let (key, mask) = (t.key(local), t.mask(local));
        local += 1;
        let si = sink.src.push_source(region, key);
        for local in bits(mask) {
            let cell = cells::cell(region % cells::SLOTS, local);
            sc.rows.push((key, cell));
            sc.cells.push(cell);
            sink.src.push_lane(si, cell, *hulls.get(state).ok_or_else(|| anyhow!("unit {u}: a state past the layer's hulls"))?);
            state += 1;
        }
    }
    sink.src.done();
    let shape = sh.cx.visited.shape_hash(region / cells::SLOTS);
    let skel = layer.skeletons.get(&shape).ok_or_else(|| anyhow!("ROWS FROM KEYS: the frontier holds no skeleton of shape {shape:016x}"))?;
    let block = super::decode::decode_rows(sink.keys(), skel, &sc.rows)?;
    let skip = sh.cx.prunes.not_expanded(&block, sh.cx.frame - 1)?;
    sc.live.clear();
    sc.live.extend((0..block.width).filter(|&l| !skip[l]));
    sink.stats.tick(S::PhDecode, t_dec);
    // A unit of exits only (the frame after a win) runs no kernel: their
    // shapes have none.
    if !sc.live.is_empty() {
        let t_unit = sink.stats.tick_start();
        sh.engine.step(&block, &sc.cells, &sc.live, sink)?;
        sink.stats.tick(S::PhUnit, t_unit);
    }
    sink.end()
}

/// The wave's units and slices over a frontier.
struct Plan {
    /// The kernel units, then the re-push units.
    units: Vec<UnitSpec>,
    slices: Vec<std::ops::Range<usize>>,
    slice_of: Vec<u32>,
    /// The new layer's first entry per table (`RegionSet::locate`).
    starts: Vec<usize>,
}

impl Plan {
    fn of<N: Rem>(layer: &Layer<N>, olds: Option<&Olds<N>>) -> Plan {
        let mut units = units_of(layer);
        units.extend(olds.into_iter().flat_map(Olds::units).map(UnitSpec::Repush));
        let slices = slices_of(&units);
        let mut slice_of = vec![0u32; units.len()];
        for (k, r) in slices.iter().enumerate() {
            slice_of[r.clone()].fill(k as u32);
        }
        Plan { units, slices, slice_of, starts: layer.set.entry_starts() }
    }
}

/// What every wave worker reads.
struct Shared<'a, N: Rem> {
    engine: &'a dyn FrameStep<N>,
    cx: &'a WaveCtx<'a, N>,
    plan: &'a Plan,
    front: &'a Frontier<N>,
    olds: Option<&'a Olds<'a, N>>,
    pipe: &'a Pipe<'a, N>,
    routes: &'a Routes,
    spool: Option<&'a super::scratch::Scratch>,
}

/// ONE WAVE WORKER (`pipeline`): a region job first (the oldest slice's,
/// heaviest first), else a unit of the two slices past the gathered; a
/// slice's last unit's worker GATHERS (`Pipe::gather_ready`). Any way out
/// but the end of the frame - an error, a panic - stops the others.
fn worker<N: Rem>(sh: &Shared<N>, sink: &mut UnitSink<N>, sc: &mut super::edges::SegEncoder) -> Result<()> {
    use std::time::Instant;
    struct Stop<'p>(&'p std::sync::atomic::AtomicBool, bool);
    impl Drop for Stop<'_> {
        fn drop(&mut self) {
            if !self.1 {
                self.0.store(true, Ordering::Release);
            }
        }
    }
    crate::compiled::asm_kernel::set_thread_stack(WORKER_STACK);
    let (pipe, plan) = (sh.pipe, sh.plan);
    let visited: &VisitedSet<N> = sh.cx.visited;
    let mut stop = Stop(&pipe.failed, false);
    let mut idle_spins = 0u32;
    let mut us = UnitScratch::default();
    let mut rs = repush::Scratch::default();
    loop {
        if pipe.failed.load(Ordering::Acquire) {
            break;
        }
        let job = pipe.jobs.lock().expect("the jobs").pop_front();
        if let Some(job) = job {
            let t = Instant::now();
            let tp = sink.stats.tick_start();
            let rcx = RegionCtx { record: sh.cx.edges_dir.is_some(), remaps: &job.remaps, new_xfers: sh.cx.xfers.pairs.len() as u32, spool: sh.spool };
            let mut route = job.state.lock().expect("a route");
            let r = super::route::run_route(&mut route, job.slice, &job.chunks, &rcx, sc);
            drop(route);
            drop(job);
            pipe.jobs_left.fetch_sub(1, Ordering::AcqRel);
            r?;
            sink.stats.tick(S::PhRegions, tp);
            sink.stats.add_time(S::Busy, t.elapsed());
            sink.stats.add_time(S::Regions, t.elapsed());
            idle_spins = 0;
            continue;
        }
        let u = pipe.next_unit.load(Ordering::Acquire);
        if u < plan.units.len() {
            if plan.slice_of[u] as usize > pipe.gathered.load(Ordering::Acquire) + 1 || pipe.next_unit.compare_exchange(u, u + 1, Ordering::AcqRel, Ordering::Acquire).is_err() {
                wait(&mut idle_spins);
                continue;
            }
            let t = Instant::now();
            match &plan.units[u] {
                UnitSpec::Kernel { entries, state, .. } => run_unit(sh, u as u32, entries.clone(), *state, sink, &mut us)?,
                UnitSpec::Repush(r) => {
                    let tr = sink.stats.tick_start();
                    repush::run(sh.olds.expect("a re-push unit's old states"), u as u32, r, visited, sh.cx.xfers, sink, &mut rs)?;
                    sink.stats.tick(S::PhRepush, tr);
                }
            }
            let k = plan.slice_of[u] as usize;
            pipe.upto[k][sink.worker as usize].fetch_max(sink.xfers_met(), Ordering::AcqRel);
            pipe.chunks[k].lock().expect("a slice's chunks").append(&mut sink.outbox);
            sink.stats.add_time(S::Busy, t.elapsed());
            idle_spins = 0;
            if pipe.left[k].fetch_sub(1, Ordering::AcqRel) == 1 {
                let t = Instant::now();
                let tg = sink.stats.tick_start();
                pipe.gather_ready(plan.slices.len(), sh.routes, visited)?;
                sink.stats.tick(S::PhGather, tg);
                sink.stats.add_time(S::Busy, t.elapsed());
            }
            continue;
        }
        if pipe.gathered.load(Ordering::Acquire) == plan.slices.len() && pipe.jobs_left.load(Ordering::Acquire) == 0 {
            break;
        }
        wait(&mut idle_spins);
    }
    stop.1 = true;
    Ok(())
}

/// Nothing to take now: spin a little, then sleep a little.
fn wait(spins: &mut u32) {
    *spins += 1;
    if *spins < 64 {
        std::hint::spin_loop();
    } else if *spins < 256 {
        std::thread::yield_now();
    } else {
        std::thread::sleep(std::time::Duration::from_micros(50));
    }
}

/// What the workers freed back to the OS (`par::collect_freed`), where the
/// peak matters: it costs a small frame a fifth of its wall.
fn collect() {
    if crate::metrics::current_rss_gb() > 2.0 {
        crate::par::collect_freed();
    }
}

/// `--phases`: the memory at a boundary of frame `frame`.
fn mem_phase(s: &crate::settings::Settings, frame: u32, what: &str) {
    if s.phases {
        crate::metrics::mem_phase(&format!("f{frame} {what}"));
    }
}

/// THE PIPELINE of a wave: its units and region jobs on `workers` threads,
/// one sink each (`UnitSink`), no barrier but its end. Per route its state
/// (touched states, segments), the frame's new transfers (global ids from
/// the table's length on), the workers' stats.
fn pipeline<N: Rem>(engine: &dyn FrameStep<N>, cx: &WaveCtx<N>, front: &Frontier<N>, olds: Option<&Olds<N>>, plan: &Plan, prov: &Provisional<N>, spool: Option<&super::scratch::Scratch>) -> Result<(Vec<RouteState<N>>, XferTable<N>, Stats)> {
    let s = &*engine.run().settings;
    let workers = s.threads();
    let routes = Routes::default();
    // The visited set and the tree's transfer table are read only until the
    // frame's end; the gather numbers the workers' new pairs (`Gather::fresh`).
    let xtabs: Vec<std::sync::RwLock<Vec<Pair<N>>>> = (0..workers).map(|_| Default::default()).collect();
    let mut sinks: Vec<UnitSink<N>> = (0..workers).map(|w| UnitSink::new(cx, &routes, prov, w as u32, &xtabs[w], s.phases)).collect();
    let mut scratch: Vec<super::edges::SegEncoder> = (0..workers).map(|_| Default::default()).collect();
    let pipe: Pipe<N> = Pipe {
        xtabs: &xtabs,
        next_unit: AtomicUsize::new(0),
        left: plan.slices.iter().map(|r| AtomicUsize::new(r.len())).collect(),
        upto: plan.slices.iter().map(|_| (0..workers).map(|_| AtomicUsize::new(0)).collect()).collect(),
        chunks: plan.slices.iter().map(|_| Default::default()).collect(),
        gathered: AtomicUsize::new(0),
        gather: std::sync::Mutex::new(Gather { fresh: XferTable::default(), first: cx.xfers.pairs.len() as u32, merged: vec![0; workers], remaps: vec![Vec::new(); workers], routes: Vec::new() }),
        jobs: Default::default(),
        jobs_left: AtomicUsize::new(0),
        failed: std::sync::atomic::AtomicBool::new(false),
    };
    let sh = Shared { engine, cx, plan, front, olds, pipe: &pipe, routes: &routes, spool };
    std::thread::scope(|scope| -> Result<()> {
        let handles: Vec<_> = sinks
            .iter_mut()
            .zip(scratch.iter_mut())
            .map(|(sink, sc)| {
                let sh = &sh;
                std::thread::Builder::new().stack_size(WORKER_STACK).spawn_scoped(scope, move || worker(sh, sink, sc)).expect("spawn wave worker")
            })
            .collect();
        let done: Vec<Result<()>> = handles.into_iter().map(|h| h.join().expect("wave worker panicked")).collect();
        done.into_iter().collect()
    })?;
    collect();
    // The wave's anonymous peak (sampled) apart from the frame end's.
    mem_phase(s, cx.frame, "units and region jobs");
    let Gather { fresh, routes, .. } = pipe.gather.into_inner().expect("the gather");
    let states: Vec<RouteState<N>> = routes.into_iter().map(|r| std::sync::Arc::into_inner(r).expect("a route still shared").into_inner().expect("a route")).collect();
    let mut stats = Stats::default();
    for sink in &sinks {
        stats.merge(&sink.stats);
    }
    Ok((states, fresh, stats))
}

/// The new shapes of `states` numbered (in hash order): a route's with
/// touched states or edges (a target nothing pushed into still has its
/// edges recorded).
fn number_new_shapes<N: Rem>(visited: &mut VisitedSet<N>, states: &[RouteState<N>]) -> Vec<(u32, u64)> {
    let mut new_shapes: Vec<u64> = states.iter().filter(|r| r.is_used()).map(|r| r.shape).filter(|&h| visited.shape_index(h).is_none()).collect();
    new_shapes.sort_unstable();
    new_shapes.dedup();
    new_shapes.into_iter().map(|h| (visited.add_shape(h), h)).collect()
}

/// The routes SEALED (`route::seal_sort`, `seal_part`, `sealed`), by region.
/// A big route's parts run on every thread, the others a route a thread; each
/// one's touched keys go as soon as it is sealed.
fn seal<N: Rem>(states: &mut [RouteState<N>], regions: &[Option<u32>], finals: &FxHashMap<Key, Key>, visited: &VisitedSet<N>, frame: u32, workers: usize) -> Result<Vec<super::route::Sealed<N>>> {
    use super::route::{seal_part, sealed, Sealed, Touch, SEAL_PART};
    let pool = crate::par::Pool::new(workers);
    let touches = pool.map_mut(states, |r| r.touched.len() as u64, |k, st| match regions[k] {
        Some(region) => Ok(Some(super::route::seal_sort(st, region, finals)?)),
        // A new shape's route whose records the coarser level dropped.
        None if !st.is_used() => Ok(None),
        None => Err(anyhow::anyhow!("frame {frame}: a used route of an unnumbered shape")),
    })?;
    let (big, small): (Vec<Touch<N>>, Vec<Touch<N>>) = touches.into_iter().flatten().partition(|t| t.touched.len() > 4 * SEAL_PART);
    let mut new: Vec<Sealed<N>> = Vec::with_capacity(big.len() + small.len());
    for t in big {
        let n = t.touched.len();
        let parts = pool.map(n.div_ceil(SEAL_PART), |k| seal_part(&t, k * SEAL_PART..((k + 1) * SEAL_PART).min(n), visited))?;
        new.push(sealed(t, parts)?);
    }
    let mut small: Vec<Option<Touch<N>>> = small.into_iter().map(Some).collect();
    new.extend(pool.map_mut(&mut small, |t| t.as_ref().map_or(0, |t| t.touched.len() as u64), |_, t| {
        let t = t.take().expect("sealed once");
        let part = seal_part(&t, 0..t.touched.len(), visited)?;
        sealed(t, vec![part])
    })?);
    new.sort_unstable_by_key(|x| x.region);
    Ok(new)
}

/// THE EDGE FILE, on a thread of its own beside the frame's end: the new
/// transfers flushed, the `waited` segments (of their regions) made final
/// after the others; its bytes.
#[allow(clippy::too_many_arguments)]
fn edge_file_writer(dir: std::path::PathBuf, frame: u32, flush: super::edges::Flush, mut segs: Vec<super::edges::Segment>, waited: Vec<(u32, super::edges::Segment)>, src_index: Vec<(u32, Vec<u32>)>, finals: FxHashMap<Key, Key>, spool: Option<super::scratch::Scratch>, threads: usize) -> Result<std::thread::JoinHandle<Result<u64>>> {
    Ok(std::thread::Builder::new().name("edge file".into()).spawn(move || -> Result<u64> {
        flush.write(&dir)?;
        segs.extend(crate::par::Pool::new(threads).map(waited.len(), |k| super::route::reencode(&waited[k].1, waited[k].0, &finals))?);
        drop(waited);
        super::edges::write_file(&super::edges::file_path(&dir, frame), frame, segs, src_index, spool.as_ref())
    })?)
}

/// THE NEXT FRONTIER from the sealed routes `new`: their new states (with
/// their hulls, in its order; skeletons not yet) and their grown states by
/// layer, then state - each route's sorted, appended and freed a group at a
/// time (the runs and lists are never both whole).
fn next_layer<N: Rem>(new: Vec<super::route::Sealed<N>>, frame: u32, threads: usize) -> Result<Frontier<N>> {
    let mut runs: Vec<Vec<Old<N>>> = Vec::with_capacity(new.len());
    let mut next = Layer::<N>::default();
    let mut hulls: Vec<HullOf<N>> = Vec::with_capacity(new.iter().map(|sl| sl.hulls.len()).sum());
    for sl in new {
        runs.push(sl.grown);
        if !sl.table.is_empty() {
            next.set.push(sl.region, sl.table)?;
            hulls.extend(sl.hulls);
        }
    }
    let pool = crate::par::Pool::new(threads);
    // (layer, state): a route's are by state, so a stable sort by layer.
    pool.map_mut(&mut runs, |r| r.len() as u64, |_, r| Ok(r.sort_unstable_by_key(|o| (o.layer, o.sk))))?;
    let mut count = vec![0usize; frame as usize + 1];
    for o in runs.iter().flatten() {
        count[o.layer as usize] += 1;
    }
    // Groups of about a 32nd of the grown states, in region order; a
    // layer's appended by one worker.
    let mut by: ByLayer<N> = (0..count.len()).filter(|&l| count[l] > 0).map(|l| OldLayer::new(l as u16, count[l])).collect();
    let group_states = count.iter().sum::<usize>() / 32 + 1;
    while !runs.is_empty() {
        let (mut k, mut n) = (0, 0);
        while k < runs.len() && n < group_states {
            n += runs[k].len();
            k += 1;
        }
        let group: Vec<Vec<Old<N>>> = runs.drain(..k).collect();
        pool.map_mut(&mut by, |v| count[v.layer as usize] as u64, |_, v| {
            let l = v.layer;
            for r in &group {
                let (a, b) = (r.partition_point(|o| o.layer < l), r.partition_point(|o| o.layer <= l));
                for o in &r[a..b] {
                    v.push(o);
                }
            }
            Ok(())
        })?;
    }
    Ok(Frontier { new: next, hulls, old: by })
}

/// ONE FORWARD FRAME: frame `cx.frame` from `front` (grown the frame before),
/// through the `pipeline`, then the `frame_end`.
pub(crate) fn run_wave<N: Rem>(engine: &dyn FrameStep<N>, front: Frontier<N>, cx: WaveCtx<N>) -> Result<Wave<N>> {
    use std::time::Instant;
    let frame = cx.frame;
    let s = &*engine.run().settings;
    ensure!(frame > 0, "a wave makes frame 1 on");
    ensure!(front.hulls.len() as u64 == front.new.states(), "frame {frame}: {} hulls for the frontier's {} new states", front.hulls.len(), front.new.states());
    ensure!(cx.edges.is_some() || front.old.is_empty(), "frame {frame}: old states to re-push without the tree's edge files");
    let t_warm = Instant::now();
    engine.warm();
    let warm_s = t_warm.elapsed().as_secs_f64();
    if warm_s > 0.5 {
        eprintln!("[warm] f{frame}: engine built in {warm_s:.1} s, before the wave");
        crate::search::events::record(crate::search::events::Event::Warm(warm_s));
    }
    // What the last frame's end and checkpoint freed back to the OS before
    // the wave's threads (new heaps) allocate: kept, it adds to the peak.
    collect();
    let mut st = Stats::new(s.phases);
    let workers = s.threads();
    st.set(S::EntriesIn, front.new.entries() as u64);
    st.set(S::LanesIn, front.new.states());
    st.set(S::OldIn, front.old_states() as u64);
    st.set_gb(S::RssStart, crate::metrics::current_rss_gb());
    // The segments wait in the SPOOL, not in memory.
    let spool = match cx.edges_dir {
        Some(dir) => {
            std::fs::create_dir_all(dir)?;
            Some(super::scratch::Scratch::create(&dir.join(format!("f{frame:03}.spool")))?)
        }
        None => None,
    };
    let olds = cx.edges.map(|files| Olds::new(&front.old, files, workers));
    let plan = Plan::of(&front.new, olds.as_ref());
    let prov = Provisional::default();
    mem_phase(s, frame, "start");
    let t_pipeline = Instant::now();
    let (routes, fresh, stats) = pipeline(engine, &cx, &front, olds.as_ref(), &plan, &prov, spool.as_ref())?;
    st.add_time(S::Wave, t_pipeline.elapsed());
    st.merge(&stats);
    st.set_idle(workers);
    st.set(S::Units, plan.units.len() as u64);
    st.set(S::Slices, plan.slices.len() as u64);
    // The frontier is spent: dropped before the frame's end builds the next.
    drop((plan, olds));
    drop(front);
    st.set_gb(S::RssWave, crate::metrics::current_rss_gb());
    cx.xfers.extend(fresh.pairs);
    // The exited workers' buffers back before the frame's end allocates.
    collect();
    let t = Instant::now();
    let tl = st.tick_start();
    let end = frame_end(cx, routes, prov, spool, s, &mut st)?;
    st.tick(S::PhEnd, tl);
    collect();
    mem_phase(s, frame, "the frame's end");
    st.add_time(S::Layer, t.elapsed());
    st.set_gb(S::RssEnd, crate::metrics::current_rss_gb());
    st.set_gb(S::RssFile, crate::metrics::current_file_rss_gb());
    st.set(S::EntriesOut, end.frontier.new.entries() as u64);
    st.set(S::LanesOut, end.frontier.new.states());
    Ok(Wave { stats: st, ..end })
}

/// THE FRAME'S END (the wave's outcome but its stats, `st`): keys made final
/// (`prov`'s), new shapes numbered, the `routes` sealed, the edge file written
/// beside (its segments in the `spool`), the ladder's filter, the visited set
/// absorbing, the next layer and its wins.
fn frame_end<N: Rem>(cx: WaveCtx<N>, mut routes: Vec<RouteState<N>>, prov: Provisional<N>, spool: Option<super::scratch::Scratch>, s: &crate::settings::Settings, st: &mut Stats) -> Result<Wave<N>> {
    let WaveCtx { visited, xfers, prunes, frame, edges_dir, skeletons, check, .. } = cx;
    let mut keys = KeyAdditions::default();
    let mut lap = Lap::start();
    let finals = finalize_keys(visited, &routes, &prov, &mut keys);
    st.lap(S::EndKeys, &mut lap);
    drop(prov);
    st.set(S::KeyBits, visited.keys.max_bits() as u64);
    st.set(S::KeyCodes, visited.keys.codes() as u64);
    st.set(S::NewCodes, keys.codes.len() as u64);
    let shapes = number_new_shapes(visited, &routes);
    let regions: Vec<Option<u32>> = routes.iter().map(|r| visited.region(r.shape, r.slot)).collect();
    st.set(S::Pushes, routes.iter().map(|r| r.pushes).sum());
    st.set(S::Touched, routes.iter().map(|r| r.touched.len() as u64).sum());
    let mut new = seal(&mut routes, &regions, &finals, visited, frame, s.threads())?;
    // The routes' touched tables, freed off their (exited) threads: back now.
    collect();
    mem_phase(s, frame, "the routes sealed (keys final, new and grown states)");
    for sl in &new {
        for (k, d) in [S::SealSort, S::SealCompare, S::SealTable].into_iter().zip(sl.t) {
            st.add_time(k, d);
        }
        st.add(S::WaitedSegments, sl.waited.0 as u64);
        st.add(S::WaitedBundles, sl.waited.1);
    }
    st.lap(S::EndSeal, &mut lap);
    // The edge file's segments: a region's in slice order, then those that
    // waited (the file's order by region is stable).
    let (mut segs, mut waited) = (Vec::new(), Vec::new());
    let mut src_index: Vec<(u32, Vec<u32>)> = Vec::new();
    for (mut r, region) in routes.into_iter().zip(&regions) {
        let Some(region) = *region else { continue };
        for (_, seg) in r.segs.iter().chain(&r.prov) {
            st.add(S::Bundles, seg.bundles as u64);
            st.add(S::Edges, seg.edges);
        }
        st.add(S::Routes, 1);
        if !r.sources.is_empty() {
            src_index.push((region, r.sources.into_iter().collect()));
        }
        r.segs.sort_unstable_by_key(|s| s.0);
        r.prov.sort_unstable_by_key(|s| s.0);
        segs.extend(r.segs.into_iter().map(|s| s.1));
        waited.extend(r.prov.into_iter().map(|s| (region, s.1)));
    }
    let edge_file = match edges_dir {
        Some(dir) => Some(edge_file_writer(dir.to_path_buf(), frame, xfers.take_flush(), segs, waited, src_index, finals, spool, s.threads())?),
        None => None,
    };
    if let Some(f) = prunes.ladder {
        mark_filter(&mut new, f, visited, skeletons, frame, s.threads())?;
    }
    st.lap(S::EndFilter, &mut lap);
    // Into the visited set: the new states (new: none held) with their
    // layer and hull, the grown states' hulls.
    let layer16 = u16::try_from(frame).map_err(|_| anyhow!("frame {frame}: past a u16 layer"))?;
    let parts: Vec<super::visited::Part<N, Old<N>>> = new.iter().map(|sl| super::visited::Part { region: sl.region, new: &sl.table, hulls: &sl.hulls, grown: &sl.grown, layer: layer16 }).collect();
    let up = visited.absorb(&parts, s.threads())?;
    drop(parts);
    ensure!(up.held_new == 0, "frame {frame}: {} of the next layer's states the visited set held already", up.held_new);
    for (k, n) in [(S::AbsorbAdded, up.added), (S::AbsorbKept, up.kept), (S::AbsorbDecoded, up.decoded), (S::AbsorbMade, up.made)] {
        st.set(k, n);
    }
    collect();
    st.lap(S::EndAbsorb, &mut lap);
    let mut next = next_layer(new, frame, s.threads())?;
    let mut shapes_in: Vec<u32> = next.new.set.tables().iter().map(|(r, _)| r / cells::SLOTS).collect();
    shapes_in.dedup();
    for si in shapes_in {
        let h = visited.shape_hash(si);
        next.new.skeletons.insert(h, skeletons.get(h)?);
    }
    ensure!(next.new.states() == next.hulls.len() as u64, "frame {frame}: the next layer holds {} states, {} hulls", next.new.states(), next.hulls.len());
    st.lap(S::EndLayer, &mut lap);
    let wins = layer_wins(visited, &next.new, frame, s, check)?;
    st.lap(S::EndWins, &mut lap);
    mem_phase(s, frame, "the next layer's wins decoded");
    st.set(S::Kept, next.new.states());
    st.set(S::Grown, next.old_states() as u64);
    // Its writer joined: the file is whole when the wave returns.
    if let Some(h) = edge_file {
        st.set(S::EdgeBytes, h.join().map_err(|_| anyhow!("frame {frame}: the edge file's writer panicked"))??);
        st.lap(S::EndEdgeFile, &mut lap);
    }
    Ok(Wave { frontier: next, wins, stats: Stats::default(), shapes, keys })
}

/// THE OBJECTS LADDER's filter (`prune::MarkFilter`) on the new and grown
/// states: a re-push reaches a state along an edge recorded earlier, whose
/// verdict does not hold now; every state kept is checked at this frame, in
/// pieces of a route's states (`WIN_CHUNK`) on every thread.
fn mark_filter<N: Rem>(sealed: &mut [super::route::Sealed<N>], f: &crate::prune::MarkFilter<N>, visited: &VisitedSet<N>, skeletons: &Skeletons<N>, frame: u32, threads: usize) -> Result<()> {
    // Each route's kept states: the new, then the grown.
    let rows: Vec<Vec<(Key, u32)>> = sealed
        .iter()
        .map(|sl| {
            let slot = sl.region % cells::SLOTS;
            let new = sl.table.iter().flat_map(|(key, mask)| bits(mask).map(move |c| (key, cells::cell(slot, c))));
            new.chain(sl.grown.iter().map(|g| (g.sk.key, cells::cell(slot, g.sk.local as u32)))).collect()
        })
        .collect();
    let pieces: Vec<(usize, std::ops::Range<usize>)> = rows
        .iter()
        .enumerate()
        .flat_map(|(i, r)| (0..r.len()).step_by(WIN_CHUNK as usize).map(move |a| (i, a..(a + WIN_CHUNK as usize).min(r.len()))))
        .collect();
    let verdicts = crate::par::Pool::new(threads).map(pieces.len(), |k| {
        let (i, rg) = &pieces[k];
        let skel = skeletons.get(visited.shape_hash(sealed[*i].region / cells::SLOTS))?;
        f.allowed(&super::decode::decode_rows(&visited.keys, &skel, &rows[*i][rg.clone()])?, frame)
    })?;
    let mut ok: Vec<Vec<bool>> = rows.iter().map(|r| Vec::with_capacity(r.len())).collect();
    for ((i, _), v) in pieces.iter().zip(verdicts) {
        ok[*i].extend(v);
    }
    for (sl, ok) in sealed.iter_mut().zip(ok).filter(|x| x.1.contains(&false)) {
        let (new, grown) = ok.split_at(sl.hulls.len());
        let (mut keys, mut masks, mut kept) = (Vec::new(), Vec::new(), new.iter());
        for (key, mask) in sl.table.iter() {
            let cells = bits(mask).filter(|_| *kept.next().expect("a verdict a state")).fold(0u64, |m, c| m | 1u64 << c);
            if cells != 0 {
                keys.push(key);
                masks.push(cells);
            }
        }
        sl.table = super::set::PlainTable::from_sorted(keys, masks)?;
        let (mut new, mut grown) = (new.iter(), grown.iter());
        sl.hulls.retain(|_| *new.next().expect("a verdict a state"));
        sl.grown.retain(|_| *grown.next().expect("a verdict a state"));
    }
    Ok(())
}

/// States decoded at a time at the frame's end (a chunk of a region's).
const WIN_CHUNK: u32 = 1 << 12;

/// The new layer's WINS: per entry of `next` (ascending) its win cells. Of a
/// state only the cells a win reads are decoded (a win that read another
/// would panic: `decode_cells`); each piece, decoded whole, shown to `check`
/// (`RowCheck::stored`).
fn layer_wins<N: Rem>(visited: &VisitedSet<N>, next: &Layer<N>, frame: u32, s: &crate::settings::Settings, check: Option<&dyn crate::frame::RowCheck<N>>) -> Result<Vec<(u32, u64)>> {
    use super::decode::{decode_cells, decode_rows};
    use crate::storage::cells::{cell, SLOTS};
    let tables = next.set.tables();
    let starts = next.set.entry_starts();
    // Pieces of a table's entries: (table, entries).
    let mut pieces: Vec<(usize, std::ops::Range<u32>)> = Vec::new();
    for (ti, (_, t)) in tables.iter().enumerate() {
        let (mut a, mut n) = (0u32, 0u32);
        for (e, m) in t.masks().iter().enumerate() {
            n += m.count_ones();
            if n >= WIN_CHUNK {
                pieces.push((ti, a..e as u32 + 1));
                (a, n) = (e as u32 + 1, 0);
            }
        }
        if (a as usize) < t.len() {
            pieces.push((ti, a..t.len() as u32));
        }
    }
    let skel = |region: u32| {
        let shape = visited.shape_hash(region / SLOTS);
        next.skeletons.get(&shape).ok_or_else(|| anyhow!("no skeleton of shape {shape:016x}"))
    };
    // Per shape the cells a win reads, found in its first row.
    let mut reads: FxHashMap<u32, Vec<bool>> = FxHashMap::default();
    for (region, t) in tables {
        if let std::collections::hash_map::Entry::Vacant(v) = reads.entry(region / SLOTS) {
            let first = (t.key(0), cell(region % SLOTS, t.mask(0).trailing_zeros()));
            v.insert(crate::frame::win_cells(&decode_rows(&visited.keys, skel(*region)?, &[first])?, s)?);
        }
    }
    let parts = crate::par::Pool::new(s.threads()).map(pieces.len(), |k| {
        let (ti, entries) = &pieces[k];
        let (region, t) = &tables[*ti];
        let (skel, want) = (skel(*region)?, &reads[&(region / SLOTS)]);
        let states: Vec<(u32, u32)> = entries.clone().flat_map(|e| bits(t.mask(e)).map(move |c| (e, c))).collect();
        let rows: Vec<(Key, u32)> = states.iter().map(|&(e, c)| (t.key(e), cell(region % SLOTS, c))).collect();
        if let Some(check) = check {
            let cells: Vec<u32> = rows.iter().map(|r| r.1).collect();
            check.stored(&decode_rows(&visited.keys, skel, &rows)?, &cells, &visited.keys).with_context(|| format!("frame {frame}: a piece of r{region}"))?;
        }
        let won = crate::frame::wins_of(&decode_cells(&visited.keys, skel, &rows, |c| want[c])?, s)?;
        let mut wins: Vec<(u32, u64)> = Vec::new();
        for (&(e, c), _) in states.iter().zip(won).filter(|x| x.1) {
            let e = starts[*ti] as u32 + e;
            match wins.last_mut() {
                Some(w) if w.0 == e => w.1 |= 1u64 << c,
                _ => wins.push((e, 1u64 << c)),
            }
        }
        Ok(wins)
    })?;
    Ok(parts.into_iter().flatten().collect())
}

/// A region job: one route's chunks of one slice (in unit order), its remaps.
struct Job<N: Rem> {
    state: std::sync::Arc<std::sync::Mutex<RouteState<N>>>,
    slice: u32,
    chunks: Vec<Chunk<N>>,
    remaps: std::sync::Arc<Vec<Vec<u32>>>,
}

/// The gather's: the new transfers (global ids `first` on), per worker its
/// merged length and local -> global ids, the routes.
struct Gather<N: Rem> {
    fresh: XferTable<N>,
    first: u32,
    merged: Vec<usize>,
    remaps: Vec<Vec<u32>>,
    routes: Vec<std::sync::Arc<std::sync::Mutex<RouteState<N>>>>,
}

/// The wave's pipeline: per slice its units left and chunks, the slices
/// gathered, the jobs (by slice, heaviest first within one).
struct Pipe<'a, N: Rem> {
    xtabs: &'a [std::sync::RwLock<Vec<Pair<N>>>],
    next_unit: AtomicUsize,
    left: Vec<AtomicUsize>,
    /// Per slice, per worker its transfer table's length after its units of
    /// the slice (the pairs it met there are below).
    upto: Vec<Vec<AtomicUsize>>,
    chunks: Vec<std::sync::Mutex<Vec<Chunk<N>>>>,
    gathered: AtomicUsize,
    gather: std::sync::Mutex<Gather<N>>,
    jobs: std::sync::Mutex<std::collections::VecDeque<Job<N>>>,
    jobs_left: AtomicUsize,
    /// A worker failed (an error or a panic): the others stop, so the
    /// frame's error comes back instead of a wait that never ends.
    failed: std::sync::atomic::AtomicBool,
}

impl<N: Rem> Pipe<'_, N> {
    /// GATHER the complete slices in order, one thread at a time: global ids
    /// for the pairs first met in each (tables up to `upto`: a function of
    /// the slice), the new routes, its chunks by route as jobs.
    fn gather_ready(&self, n_slices: usize, routes: &Routes, visited: &VisitedSet<N>) -> Result<()> {
        let mut g = self.gather.lock().expect("the gather");
        loop {
            let k = self.gathered.load(Ordering::Acquire);
            if k >= n_slices || self.left[k].load(Ordering::Acquire) != 0 {
                return Ok(());
            }
            let mut chunks = std::mem::take(&mut *self.chunks[k].lock().expect("a slice's chunks"));
            let g = &mut *g;
            let upto: Vec<usize> = self.upto[k].iter().zip(&g.merged).map(|(u, &m)| u.load(Ordering::Acquire).max(m)).collect();
            let tabs: Vec<std::sync::RwLockReadGuard<Vec<Pair<N>>>> = self.xtabs.iter().map(|t| t.read().expect("a transfer table")).collect();
            let tails: Vec<&[Pair<N>]> = tabs.iter().enumerate().map(|(w, t)| &t[g.merged[w]..upto[w]]).collect();
            let first = g.first;
            for (w, ids) in g.fresh.merge(&tails).into_iter().enumerate() {
                g.remaps[w].extend(ids.into_iter().map(|i| first + i));
                g.merged[w] = upto[w];
            }
            drop(tails);
            drop(tabs);
            let remaps = std::sync::Arc::new(g.remaps.clone());
            for (shape, slot) in routes.list().into_iter().skip(g.routes.len()) {
                let region = visited.region(shape, slot);
                g.routes.push(std::sync::Arc::new(std::sync::Mutex::new(RouteState::new(shape, slot, region))));
            }
            // One job a route: its chunks in unit order; heaviest first.
            chunks.sort_unstable_by_key(|c| std::cmp::Reverse((c.route, c.unit)));
            let mut jobs: Vec<(usize, u32, Vec<Chunk<N>>)> = Vec::new();
            while let Some(c) = chunks.pop() {
                match jobs.last_mut() {
                    Some(j) if j.1 == c.route => {
                        j.0 += c.bundles.len();
                        j.2.push(c);
                    }
                    _ => jobs.push((c.bundles.len(), c.route, vec![c])),
                }
            }
            jobs.sort_by_key(|j| (std::cmp::Reverse(j.0), j.1));
            let mut q = self.jobs.lock().expect("the jobs");
            self.jobs_left.fetch_add(jobs.len(), Ordering::AcqRel);
            for (_, r, chunks) in jobs {
                q.push_back(Job { state: g.routes[r as usize].clone(), slice: k as u32, chunks, remaps: remaps.clone() });
            }
            drop(q);
            self.gathered.store(k + 1, Ordering::Release);
        }
    }
}

/// PROVISIONAL keys made final (plans/architecture.md "Keys"): the missing
/// codes per (shape, field) SORTED and appended (new shapes first, by hash),
/// so the dictionaries are a function of the frame's new states.
fn finalize_keys<N: Rem>(visited: &mut VisitedSet<N>, states: &[RouteState<N>], prov: &Provisional<N>, adds: &mut KeyAdditions<N>) -> FxHashMap<Key, Key> {
    let mut keys: Vec<Key> = states.iter().flat_map(|r| r.prov_keys.iter().copied()).collect();
    keys.sort_unstable();
    keys.dedup();
    if keys.is_empty() {
        return FxHashMap::default();
    }
    let contents: Vec<MissKey<N>> = keys.iter().map(|&k| prov.content(k)).collect();
    let mut new_shapes: Vec<u64> = contents.iter().map(|m| m.shape).filter(|&s| visited.keys.shape(s).is_none()).collect();
    new_shapes.sort_unstable();
    new_shapes.dedup();
    for s in new_shapes {
        let l = prov.shape_layout(s).unwrap_or_else(|| panic!("exact keys: the new shape {s:#x} was not noted"));
        visited.keys.add_shape(&l, adds);
    }
    visited.keys.add_misses(&contents, adds);
    keys.iter().zip(&contents).map(|(&k, m)| (k, visited.keys.complete(m))).collect()
}

/// Frame 0: the initial states with the hull `start`, each KEYED AS IT IS,
/// not by its boundary view (`Rt2::widen_to`): where a `Flag::Always` entry
/// moves the view, a row keyed by it decodes to the view - the start stored
/// lossy, declined by the kernels' pins (the start's constants,
/// `trace::walk`) - and nothing looks the start up by projection
/// (`backward::Seeds::load`, `known::Pruning::start`). Each row must decode
/// to itself (`check_decodes`).
pub(crate) fn seed<N: Rem>(visited: &mut VisitedSet<N>, blocks: &[Rt2<N>], start: HullOf<N>, s: &crate::settings::Settings) -> Result<Wave<N>> {
    let mut blocks: Vec<Rt2<N>> = blocks.iter().map(Rt2::clone).collect();
    let keys_added = visited.keys.absorb(&blocks.iter().collect::<Vec<_>>());
    let mut shapes: Vec<u64> = blocks.iter().map(|r| r.shape_hash()).filter(|s| visited.shape_index(*s).is_none()).collect();
    shapes.sort_unstable();
    shapes.dedup();
    let numbered = shapes.into_iter().map(|h| (visited.add_shape(h), h)).collect();
    // Every row's state, checked to decode to the row; its win.
    let mut states: Vec<(Sk, bool)> = Vec::new();
    let skeletons = Skeletons::<N>::default();
    for r in blocks.iter_mut() {
        let keys: Vec<Key> = visited.keys.lookup_keys(r).into_iter().map(|k| k.expect("seeded codes")).collect();
        let cells = cells::block_cells(r)?;
        r.row_keys = keys.clone();
        let skel = celeste_engine::Template::of_block(r);
        super::decode::check_decodes(&visited.keys, &skel, r, &cells).context("frame 0")?;
        skeletons.register(&skel)?;
        let si = visited.shape_index(r.shape_hash()).expect("numbered above");
        for ((&k, &c), w) in keys.iter().zip(&cells).zip(crate::frame::wins_of(r, s)?) {
            states.push((Sk::at(si, k, c), w));
        }
    }
    states.sort_unstable();
    ensure!(states.windows(2).all(|w| w[0].0 != w[1].0), "the initial states hold one state twice");
    let mut next = Layer::<N>::default();
    let mut wins: Vec<(u32, u64)> = Vec::new();
    for of_region in states.chunk_by(|a, b| a.0.region == b.0.region) {
        let (mut keys, mut masks): (Vec<Key>, Vec<u64>) = (Vec::new(), Vec::new());
        for entry in of_region.chunk_by(|a, b| a.0.key == b.0.key) {
            let cells = |won: bool| entry.iter().filter(|x| x.1 || !won).fold(0u64, |m, x| m | 1u64 << x.0.local);
            if cells(true) != 0 {
                wins.push(((next.entries() + keys.len()) as u32, cells(true)));
            }
            keys.push(entry[0].0.key);
            masks.push(cells(false));
        }
        next.push_region(of_region[0].0.region, keys, masks)?;
    }
    let hulls = vec![start; next.states() as usize];
    let mut parts: Vec<super::visited::Part<N, Old<N>>> = Vec::new();
    let mut at = 0usize;
    for (region, t) in next.set.tables() {
        let n = t.states() as usize;
        parts.push(super::visited::Part { region: *region, new: t, hulls: &hulls[at..at + n], grown: &[], layer: 0 });
        at += n;
    }
    let held = visited.absorb(&parts, s.threads())?.held_new;
    drop(parts);
    ensure!(held == 0, "frame 0 into a visited set that held {held} of its states");
    for h in skeletons.shapes() {
        next.skeletons.insert(h, skeletons.get(h)?);
    }
    Ok(Wave { frontier: Frontier { new: next, hulls, old: Vec::new() }, wins, stats: Stats::default(), shapes: numbered, keys: keys_added })
}

/// ONE FRAME of `rows` (widened to the engine's level) against an EMPTY
/// tree: every successor new, a row's own too (the seeds are forgotten once
/// keyed); the whole circle as their hulls. The successors, with their
/// keys, and the frame's stats.
pub fn one_frame<N: Rem>(engine: &dyn FrameStep<N>, rows: Vec<Rt2<N>>, frame: u32) -> Result<(Vec<Rt2<N>>, Stats)> {
    let mut visited = VisitedSet::<N>::new();
    let mut xfers = XferTable::<N>::default();
    let skeletons = Skeletons::<N>::default();
    let s = &*engine.run().settings;
    let start = seed(&mut visited, &rows, HullOf::<N>::full(), s)?.frontier;
    visited.forget_states();
    // The settings' cuts alone: no tree, so none of its prunes.
    let prunes = Prunes::of(s, Default::default(), None);
    let cx = WaveCtx { visited: &mut visited, xfers: &mut xfers, prunes: &prunes, frame, edges_dir: None, edges: None, skeletons: &skeletons, check: None };
    let wave = run_wave(engine, start, cx)?;
    let rows = super::layer::decode_states(&wave.frontier.new, &visited.keys, visited.shapes(), usize::MAX, &|_| true)?.into_iter().map(|(_, rt2)| rt2).collect();
    Ok((rows, wave.stats))
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;
    use crate::search::hull::Hull;
    use crate::settings::Settings;

    /// FRAME 0 IS THE ENGINE'S START, also where its view is another row: a
    /// strawberry's bob (room (2,0) 100%), a key's sprite (room (0,3) gemskip
    /// 100%, J 1), a balloon's phase (room (7,0), J 1).
    #[test]
    fn frame_zero_is_the_start_where_its_view_is_not() {
        let cases = [
            Settings { room: (2, 0), category: crate::settings::Category::Hundred, ..Default::default() },
            Settings { room: (0, 3), category: crate::settings::Category::Gemskip100, loading_jank: Some(1), ..Default::default() },
            Settings { room: (7, 0), loading_jank: Some(1), ..Default::default() },
        ];
        for s in cases {
            let start = crate::engines::reference::ReferenceEngine::<Fixed>::new(&s).expect("engine").initial().expect("start");
            let mut view = start.clone();
            view.widen_to(crate::abstraction::Level::EXACT);
            assert_ne!(celeste_engine::exact::exact_rows(&view), celeste_engine::exact::exact_rows(&start), "room {:?}: the start is its own view", s.room);
            let mut visited = VisitedSet::new();
            let wave = seed(&mut visited, std::slice::from_ref(&start), Hull::full(), &s).unwrap_or_else(|e| panic!("room {:?}: frame 0: {e:#}", s.room));
            let decoded = super::super::layer::decode_states(&wave.frontier.new, &visited.keys, visited.shapes(), usize::MAX, &|_| true).expect("decode");
            let [(sks, row)] = &decoded[..] else { panic!("room {:?}: frame 0 is {} blocks", s.room, decoded.len()) };
            assert_eq!(sks.len(), 1, "room {:?}: frame 0 is one state", s.room);
            assert_eq!(
                (celeste_engine::exact::exact_rows(row), sks[0].cell()),
                (celeste_engine::exact::exact_rows(&start), cells::block_cells(&start).expect("cell")[0]),
                "room {:?}: frame 0 is not the start",
                s.room
            );
        }
    }
}
