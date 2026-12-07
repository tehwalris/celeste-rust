//! THE WAVE: one frame of the hull forward (plans/architecture.md "The
//! forward: hulls and storage"): NEW states through the kernels (`unit`),
//! OLD ones re-pushed along their recorded edges (read by target: a unit a
//! segment), region jobs (`route`) overlapping the units, the frame's end.
//! A function of the frame (pushes merge order-free).

use crate::search::hull::{AccOf, HullOf};
use anyhow::{anyhow, ensure, Context, Result};
use celeste_engine::runtime2::Rt2;
use std::sync::atomic::{AtomicUsize, Ordering};

use rustc_hash::FxHashMap;

use super::decode::Skeletons;
use super::edges::XferTable;
use super::hulls::Grown;
use super::layer::{bits, Layer};
use super::route::{Chunk, RegionCtx, RouteState, Routes};
use super::unit::UnitSink;
use super::visited::{Key, VisitedSet};
use super::Sk;
use super::stats::{Lap, Stats, S};
use crate::frame::FrameStep;
use crate::prune::Prunes;
use crate::search::rem::{Pair, Rem};
use celeste_engine::exact::{KeyAdditions, MissKey, Provisional};

/// An OLD frontier state: its hull grown since its last push (`was`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Old<N: Rem> {
    pub(crate) sk: Sk,
    pub(crate) layer: u16,
    pub(crate) hull: HullOf<N>,
    pub(crate) was: HullOf<N>,
}

impl<N: Rem> From<Old<N>> for Grown<N> {
    fn from(o: Old<N>) -> Grown<N> {
        Grown { sk: o.sk, layer: o.layer, hull: o.hull }
    }
}

/// OLD states by layer (ascending; no empty layer), each layer's sorted.
pub(crate) type ByLayer<N> = Vec<OldLayer<N>>;

/// The OLD states of one LAYER, sorted: per ENTRY (region, key) its cells
/// and first state, per state its hull and `was` (32 B an entry, 16 a state).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OldLayer<N: Rem> {
    pub(crate) layer: u16,
    entries: Vec<OldEntry>,
    hulls: Vec<[HullOf<N>; 2]>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct OldEntry {
    key: Key,
    cells: u64,
    region: u32,
    first: u32,
}

impl<N: Rem> OldLayer<N> {
    pub(crate) fn new(layer: u16, states: usize) -> Self {
        OldLayer { layer, entries: Vec::new(), hulls: Vec::with_capacity(states) }
    }

    /// Append `o` (of this layer, past every state held).
    pub(crate) fn push(&mut self, o: &Old<N>) {
        debug_assert_eq!(o.layer, self.layer, "an old state of another layer");
        let bit = 1u64 << o.sk.local;
        match self.entries.last_mut() {
            Some(e) if (e.region, e.key) == (o.sk.region, o.sk.key) => {
                debug_assert!(e.cells < bit, "an old state before the last");
                e.cells |= bit;
            }
            last => {
                debug_assert!(last.is_none_or(|e| (e.region, e.key) < (o.sk.region, o.sk.key)), "an old state before the last");
                let first = u32::try_from(self.hulls.len()).expect("a layer past u32 old states");
                self.entries.push(OldEntry { key: o.sk.key, cells: bit, region: o.sk.region, first });
            }
        }
        self.hulls.push([o.hull, o.was]);
    }

    pub(crate) fn len(&self) -> usize {
        self.hulls.len()
    }

    fn entry_olds(&self, e: usize) -> impl Iterator<Item = Old<N>> + '_ {
        let x = self.entries[e];
        super::layer::bits(x.cells).enumerate().map(move |(k, c)| {
            let [hull, was] = self.hulls[x.first as usize + k];
            Old { sk: Sk { region: x.region, key: x.key, local: c as u8 }, layer: self.layer, hull, was }
        })
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = Old<N>> + '_ {
        (0..self.entries.len()).flat_map(move |e| self.entry_olds(e))
    }

    /// States `r` (by place), in order.
    pub(crate) fn range(&self, r: std::ops::Range<usize>) -> impl Iterator<Item = Old<N>> + '_ {
        let e = self.entries.partition_point(|x| x.first as usize <= r.start).saturating_sub(1);
        let skip = r.start - self.entries.get(e).map_or(0, |x| x.first as usize);
        (e..self.entries.len()).flat_map(move |e| self.entry_olds(e)).skip(skip).take(r.len())
    }
}

/// A FRONTIER: the states whose hull grew at a frame - the NEW ones (a
/// layer, their hulls in its state order) and the OLD ones (expanded before).
#[derive(Clone)]
pub struct Frontier<N: Rem> {
    pub new: Layer<N>,
    pub hulls: Vec<HullOf<N>>,
    pub old: ByLayer<N>,
}

impl<N: Rem> Default for Frontier<N> {
    fn default() -> Self {
        Frontier { new: Layer::default(), hulls: Vec::new(), old: Vec::new() }
    }
}

impl<N: Rem> Frontier<N> {
    pub(crate) fn is_empty(&self) -> bool {
        self.new.is_empty() && self.old.is_empty()
    }

    pub fn old_states(&self) -> usize {
        self.old.iter().map(OldLayer::len).sum()
    }

    /// Its states, layers, hulls, made at `frame`: the new, then the grown.
    pub fn states(&self, frame: u32) -> impl Iterator<Item = Grown<N>> + '_ {
        super::hulls::frontier_states(&self.new, &self.hulls, frame, self.old.iter().flat_map(OldLayer::<N>::iter).map(Grown::from))
    }
}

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
/// `UNIT_LANES` + 63 states) and its first state's place; a RE-PUSH unit:
/// for the `layer`th list of old states, whole segments `(target region,
/// segment)` of the edge file of the layer's next frame (`frame`), about
/// `REPUSH_UNIT` bundles.
enum UnitSpec {
    Kernel { entries: std::ops::Range<usize>, state: usize, lanes: u32 },
    Repush { layer: usize, frame: u32, segs: Vec<(u32, u32)>, bundles: usize },
}

impl UnitSpec {
    /// Its weight in a slice: the states it runs; a re-push unit's bundles
    /// as the lanes that emit as many (`REPUSH_PER_LANE`).
    fn lanes(&self) -> usize {
        match self {
            UnitSpec::Kernel { lanes, .. } => *lanes as usize,
            UnitSpec::Repush { bundles, .. } => bundles.div_ceil(REPUSH_PER_LANE),
        }
    }
}

/// Units of about `UNIT_LANES` lanes, never across a shape (entries set-wide).
fn units_of<N: Rem>(layer: &Layer<N>) -> Vec<UnitSpec> {
    let slots = crate::storage::cells::SLOTS;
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

/// Bundles per RE-PUSH unit (whole segments: one more may pass it).
const REPUSH_UNIT: usize = 1 << 16;

/// A re-push unit's bundles per slice lane: about what a kernel lane emits
/// (26 at r62h57's f56), so a slice holds about as many records either way.
const REPUSH_PER_LANE: usize = 32;

/// The RE-PUSH units: per layer of old states, the segments of every target
/// region their source regions reach at the layer's next frame (the edge
/// file's source index), in order, cut into units of whole segments.
fn repush_units_of<N: Rem>(by: &ByLayer<N>, files: &super::edges::EdgeFiles) -> Vec<UnitSpec> {
    let mut out = Vec::new();
    for (layer, old) in by.iter().enumerate() {
        let frame = old.layer as u32 + 1;
        let mut sources: Vec<u32> = old.entries.iter().map(|e| e.region).collect();
        sources.dedup();
        let mut targets: Vec<u32> = sources.iter().flat_map(|&r| files.targets_of(frame, r)).collect();
        targets.sort_unstable();
        targets.dedup();
        let (mut segs, mut bundles) = (Vec::new(), 0usize);
        for t in targets {
            for (k, seg) in files.segments(frame, t).iter().enumerate() {
                segs.push((t, k as u32));
                bundles += seg.bundles as usize;
                if bundles >= REPUSH_UNIT {
                    out.push(UnitSpec::Repush { layer, frame, segs: std::mem::take(&mut segs), bundles });
                    bundles = 0;
                }
            }
        }
        if !segs.is_empty() {
            out.push(UnitSpec::Repush { layer, frame, segs, bundles });
        }
    }
    out
}

/// A layer's old entries by region (both ascending).
type ByRegion = Vec<(u32, std::ops::Range<u32>)>;

fn by_region<N: Rem>(layer: &OldLayer<N>) -> ByRegion {
    let mut out: ByRegion = Vec::new();
    for (i, e) in layer.entries.iter().enumerate() {
        match out.last_mut() {
            Some((r, es)) if *r == e.region => es.end = i as u32 + 1,
            _ => out.push((e.region, i as u32..i as u32 + 1)),
        }
    }
    out
}

/// The old entries of `layer` (`by`: by region) that are `sources` of a block
/// whose edges leave the regions `from`, into `out`: each one's place there,
/// its own in the layer; sorted. Both sides are by key, and either may be the
/// short one: each is searched from where the last find was.
fn join<N: Rem>(layer: &OldLayer<N>, by: &ByRegion, from: &[u32], sources: &[(u32, Key)], out: &mut Vec<(u32, u32)>) {
    out.clear();
    // The last region's shape, and its sources (mostly every region's).
    let (mut shape, mut of_shape) = (u32::MAX, 0usize);
    for &r in from {
        let Ok(i) = by.binary_search_by_key(&r, |x| x.0) else { continue };
        if shape != r / crate::storage::cells::SLOTS {
            shape = r / crate::storage::cells::SLOTS;
            of_shape = sources.partition_point(|s| s.0 < shape);
        }
        let (mut s, mut e) = (of_shape, by[i].1.start as usize);
        let entries = &layer.entries[..by[i].1.end as usize];
        while let (Some(&source), Some(entry)) = (sources.get(s), entries.get(e)) {
            match source.cmp(&(shape, entry.key)) {
                std::cmp::Ordering::Less => s += 1 + ahead(&sources[s + 1..], |x| *x < (shape, entry.key)),
                std::cmp::Ordering::Greater if source.0 != shape => break,
                std::cmp::Ordering::Greater => e += 1 + ahead(&entries[e + 1..], |x| x.key < source.1),
                std::cmp::Ordering::Equal => {
                    out.push((s as u32, e as u32));
                    (s, e) = (s + 1, e + 1);
                }
            }
        }
    }
    out.sort_unstable();
}

/// How many of `v` are `before` (those first), found near its start: by
/// doubling steps, then halving.
#[inline]
pub(crate) fn ahead<T>(v: &[T], before: impl Fn(&T) -> bool) -> usize {
    let mut step = 1;
    while step <= v.len() && before(&v[step - 1]) {
        step *= 2;
    }
    step / 2 + v[step / 2..step.min(v.len())].partition_point(before)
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
#[allow(clippy::too_many_arguments)]
fn run_unit<N: Rem>(engine: &dyn FrameStep<N>, u: u32, entries: std::ops::Range<usize>, state: usize, layer: &Layer<N>, hulls: &[HullOf<N>], starts: &[usize], shapes: &[u64], sink: &mut UnitSink<'_, N>, sc: &mut UnitScratch, layer_frame: u32, prunes: &Prunes<N>) -> Result<()> {
    let t_dec = sink.stats.tick_start();
    sink.begin(u);
    sc.rows.clear();
    sc.cells.clear();
    let mut state = state;
    let tables = layer.set.tables();
    let (mut ti, mut local) = layer.set.locate(starts, entries.start)?;
    let mut region = tables[ti].0;
    for _ in entries {
        while local as usize >= tables[ti].1.len() {
            (ti, local) = (ti + 1, 0);
            region = tables[ti].0;
        }
        let t = &tables[ti].1;
        let (key, mask) = (t.key(local), t.mask(local));
        local += 1;
        let si = sink.push_source(region, key);
        for local in bits(mask) {
            let cell = crate::storage::cells::cell(region % crate::storage::cells::SLOTS, local);
            sc.rows.push((key, cell));
            sc.cells.push(cell);
            sink.push_lane(si, cell, *hulls.get(state).ok_or_else(|| anyhow!("unit {u}: a state past the layer's hulls"))?);
            state += 1;
        }
    }
    sink.sources_done();
    let shape = *shapes.get((region / crate::storage::cells::SLOTS) as usize).ok_or_else(|| anyhow!("a frontier region of no shape"))?;
    let skel = layer.skeletons.get(&shape).ok_or_else(|| anyhow!("ROWS FROM KEYS: the frontier holds no skeleton of shape {shape:016x}"))?;
    let block = super::decode::decode_rows(sink.keys(), skel, &sc.rows)?;
    let skip = prunes.not_expanded(&block, layer_frame)?;
    sc.live.clear();
    sc.live.extend((0..block.width).filter(|&l| !skip[l]));
    sink.stats.tick(S::PhDecode, t_dec);
    // A unit of exits only (the frame after a win) runs no kernel: their
    // shapes have none.
    if !sc.live.is_empty() {
        let t_unit = sink.stats.tick_start();
        engine.step(&block, &sc.cells, &sc.live, sink)?;
        sink.stats.tick(S::PhUnit, t_unit);
    }
    sink.end()
}

/// The wave's units and slices over a frontier.
struct Plan {
    /// The kernel units, then the re-push units.
    units: Vec<UnitSpec>,
    slices: Vec<std::ops::Range<usize>>,
    /// Per unit its slice.
    slice_of: Vec<u32>,
    /// The new layer's first entry per table (`RegionSet::locate`).
    starts: Vec<usize>,
}

impl Plan {
    fn of<N: Rem>(front: &Frontier<N>, files: Option<&super::edges::EdgeFiles>) -> Plan {
        let layer = &front.new;
        let mut units = units_of(layer);
        if let Some(files) = files {
            units.extend(repush_units_of(&front.old, files));
        }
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
    pipe: &'a Pipe<'a, N>,
    routes: &'a Routes,
    /// The tree's shapes by index (the frontier's).
    shapes: &'a [u64],
    /// The old layers' entries by region (the re-pushes').
    index: &'a [ByRegion],
    spool: Option<&'a super::scratch::Scratch>,
    /// The tree's transfers before the frame (new ones from here).
    xfers_before: u32,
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
    let (pipe, plan, frame) = (sh.pipe, sh.plan, sh.cx.frame);
    let visited: &VisitedSet<N> = sh.cx.visited;
    let mut stop = Stop(&pipe.failed, false);
    let mut idle_spins = 0u32;
    let mut us = UnitScratch::default();
    let mut rs = RepushScratch::default();
    loop {
        if pipe.failed.load(Ordering::Acquire) {
            stop.1 = true;
            return Err(anyhow!("frame {frame}: another wave worker failed"));
        }
        if let Some(job) = pipe.pop_job() {
            let t = Instant::now();
            let tp = sink.stats.tick_start();
            let rcx = RegionCtx { record: sh.cx.edges_dir.is_some(), remaps: &job.remaps, new_xfers: sh.xfers_before, spool: sh.spool };
            let cs: Vec<&Chunk<N>> = job.chunks.iter().collect();
            let mut route = job.state.lock().expect("a route");
            let r = super::route::run_route(&mut route, job.slice, &cs, &rcx, sc);
            drop(route);
            drop(cs);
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
                pipe.wait(&mut idle_spins);
                continue;
            }
            let t = Instant::now();
            match &plan.units[u] {
                UnitSpec::Kernel { entries, state, .. } => {
                    run_unit(sh.engine, u as u32, entries.clone(), *state, &sh.front.new, &sh.front.hulls, &plan.starts, sh.shapes, sink, &mut us, frame - 1, sh.cx.prunes)?;
                }
                UnitSpec::Repush { layer, frame: f, segs, .. } => {
                    let tr = sink.stats.tick_start();
                    let files = sh.cx.edges.expect("re-push units without the tree's edge files");
                    let n = run_repush(u as u32, &sh.front.old[*layer], &sh.index[*layer], files, *f, segs, visited, sh.cx.xfers, sink, &mut rs)?;
                    sink.stats.add(S::RepushEdges, n);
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
        pipe.wait(&mut idle_spins);
    }
    stop.1 = true;
    for (k, n) in [S::RepushSegments, S::RepushRaw, S::RepushRecords, S::RepushGrown].into_iter().zip(rs.read) {
        sink.stats.add(k, n);
    }
    Ok(())
}

/// What the pipeline leaves the frame's end.
struct Piped<N: Rem> {
    /// Per route its state (touched states, segments).
    states: Vec<RouteState<N>>,
    /// The frame's new transfers (global ids from the table's length on).
    fresh: XferTable<N>,
    /// The workers' stats, merged.
    stats: Stats,
}

/// What the workers freed back to the OS (`par::collect_freed`), where the
/// peak matters: it costs a small frame a fifth of its wall.
fn collect() {
    if crate::metrics::current_rss_gb() > 2.0 {
        crate::par::collect_freed();
    }
}

/// THE PIPELINE of a wave: its units and region jobs on `workers` threads,
/// one sink each (`UnitSink`), no barrier but its end; then the workers'
/// transfers and stats collected.
fn pipeline<N: Rem>(engine: &dyn FrameStep<N>, cx: &WaveCtx<N>, front: &Frontier<N>, plan: &Plan, prov: &Provisional<N>, spool: Option<&super::scratch::Scratch>) -> Result<Piped<N>> {
    let s = &*engine.run().settings;
    let (visited, base): (&VisitedSet<N>, &XferTable<N>) = (cx.visited, cx.xfers);
    let workers = s.threads();
    let routes = Routes::default();
    // The visited set and the tree's transfer table are read only until the
    // frame's end; the gather numbers the workers' new pairs (`Gather::fresh`).
    let xtabs: Vec<std::sync::RwLock<Vec<Pair<N>>>> = (0..workers).map(|_| Default::default()).collect();
    let xfers_before = base.pairs.len();
    let mut sinks: Vec<UnitSink<N>> = (0..workers).map(|w| UnitSink::new(visited, &routes, cx.skeletons, prov, cx.prunes, cx.frame, w as u32, base, &xtabs[w], s).observed_by(cx.check)).collect();
    let mut scratch: Vec<super::edges::SegEncoder> = (0..workers).map(|_| Default::default()).collect();
    let pipe: Pipe<N> = Pipe {
        xtabs: &xtabs,
        next_unit: AtomicUsize::new(0),
        left: plan.slices.iter().map(|r| AtomicUsize::new(r.len())).collect(),
        upto: plan.slices.iter().map(|_| (0..workers).map(|_| AtomicUsize::new(0)).collect()).collect(),
        chunks: plan.slices.iter().map(|_| Default::default()).collect(),
        gathered: AtomicUsize::new(0),
        gather: std::sync::Mutex::new(Gather { fresh: XferTable::default(), first: xfers_before as u32, merged: vec![0; workers], remaps: vec![Vec::new(); workers], routes: 0 }),
        states: Default::default(),
        jobs: Default::default(),
        jobs_left: AtomicUsize::new(0),
        failed: std::sync::atomic::AtomicBool::new(false),
    };
    let shapes: Vec<u64> = visited.shapes().to_vec();
    let index = crate::par::map(&front.old, workers, by_region);
    let sh = Shared { engine, cx, plan, front, pipe: &pipe, routes: &routes, shapes: &shapes, index: &index, spool, xfers_before: xfers_before as u32 };
    std::thread::scope(|scope| -> Result<()> {
        let handles: Vec<_> = sinks
            .iter_mut()
            .zip(scratch.iter_mut())
            .map(|(sink, sc)| {
                let sh = &sh;
                std::thread::Builder::new().stack_size(WORKER_STACK).spawn_scoped(scope, move || worker(sh, sink, sc)).expect("spawn wave worker")
            })
            .collect();
        // The first failure's error (a worker that only stopped for it says so).
        let mut first: Option<anyhow::Error> = None;
        for h in handles {
            match h.join().expect("wave worker panicked") {
                Ok(()) => {}
                Err(e) if first.is_none() || first.as_ref().is_some_and(|f| f.to_string().contains("another wave worker failed")) => first = Some(e),
                Err(_) => {}
            }
        }
        match first {
            Some(e) => Err(e),
            None => Ok(()),
        }
    })?;
    collect();
    if s.phases {
        // The wave's anonymous peak (sampled) apart from the frame end's.
        crate::metrics::mem_phase(&format!("f{} units and region jobs", cx.frame));
    }
    let Pipe { gather, states, .. } = pipe;
    let Gather { fresh, .. } = gather.into_inner().expect("the gather");
    let states: Vec<RouteState<N>> = states
        .into_inner()
        .expect("the routes")
        .into_iter()
        .map(|a| std::sync::Arc::try_unwrap(a).map_err(|_| anyhow::anyhow!("a route still shared")).and_then(|m| m.into_inner().map_err(|_| anyhow::anyhow!("a route lock poisoned"))))
        .collect::<Result<_>>()?;
    let mut stats = Stats::default();
    for sink in &mut sinks {
        sink.finish();
        stats.merge(&sink.stats);
    }
    Ok(Piped { states, fresh, stats })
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

/// The routes SEALED (`route::seal_sort`, `seal_part`, `sealed`): touched
/// keys sorted (a route a thread, biggest first), compared in parts (a big
/// route's on every thread), put together; by region.
fn seal<N: Rem>(states: &mut [RouteState<N>], regions: &[Option<u32>], finals: &FxHashMap<Key, Key>, visited: &VisitedSet<N>, frame: u32, workers: usize) -> Result<Vec<super::route::Sealed<N>>> {
    use super::route::{SealPart, Sealed, Touch};
    let touches: Vec<Option<Touch<N>>> = crate::par::Pool::new(workers).map_mut(states, |r| r.touched.len() as u64, |k, st| match regions[k] {
        Some(region) => Ok(Some(super::route::seal_sort(st, region, finals)?)),
        // A new shape's route whose records the coarser level dropped.
        None if !st.is_used() => Ok(None),
        None => Err(anyhow::anyhow!("frame {frame}: a used route of an unnumbered shape")),
    })?;
    // The parts by route, biggest first: a route's last part puts it
    // together, so its touched keys and parts go as soon as it is sealed.
    let mut by_size: Vec<usize> = (0..touches.len()).filter(|&i| touches[i].is_some()).collect();
    by_size.sort_by_key(|&i| std::cmp::Reverse(touches[i].as_ref().map_or(0, |t| t.touched.len())));
    let mut parts: Vec<(usize, std::ops::Range<usize>)> = Vec::new();
    let mut left: Vec<AtomicUsize> = (0..touches.len()).map(|_| AtomicUsize::new(0)).collect();
    for i in by_size {
        let n = touches[i].as_ref().map_or(0, |t| t.touched.len());
        let before = parts.len();
        parts.extend((0..n.max(1)).step_by(super::route::SEAL_PART).map(|a| (i, a..(a + super::route::SEAL_PART).min(n))));
        *left[i].get_mut() = parts.len() - before;
    }
    let touches: Vec<std::sync::RwLock<Option<Touch<N>>>> = touches.into_iter().map(std::sync::RwLock::new).collect();
    let got: Vec<std::sync::Mutex<Vec<(usize, SealPart<N>)>>> = (0..touches.len()).map(|_| Default::default()).collect();
    let out: Vec<std::sync::Mutex<Option<Sealed<N>>>> = (0..touches.len()).map(|_| Default::default()).collect();
    for r in crate::par::map(&parts, workers, |(i, rg)| -> Result<()> {
        let p = {
            let t = touches[*i].read().expect("a route's touched keys");
            super::route::seal_part(t.as_ref().expect("a part of a route with touched keys"), rg.clone(), visited)?
        };
        got[*i].lock().expect("a route's parts").push((rg.start, p));
        if left[*i].fetch_sub(1, Ordering::AcqRel) == 1 {
            let t = touches[*i].write().expect("a route's touched keys").take().expect("sealed once");
            let mut p = std::mem::take(&mut *got[*i].lock().expect("a route's parts"));
            p.sort_by_key(|x| x.0);
            *out[*i].lock().expect("a sealed route") = Some(super::route::sealed(t, p.into_iter().map(|x| x.1).collect())?);
        }
        Ok(())
    }) {
        r?;
    }
    let mut new: Vec<Sealed<N>> = out.into_iter().filter_map(|o| o.into_inner().expect("a sealed route")).collect();
    new.sort_unstable_by_key(|x| x.region);
    Ok(new)
}

/// A route's segments for the edge file: its jobs' (final once sealed,
/// by (0, slice)) and its waited ones (by slice).
type RouteSegs = (u32, Vec<((u8, u32), super::edges::Segment)>, Vec<(u32, super::edges::Segment)>);

/// THE EDGE FILE, on a thread of its own beside the frame's end: the new
/// transfers flushed, the waited segments made final (`route::reencode`,
/// one job each), every route's in slice order; its bytes.
#[allow(clippy::too_many_arguments)]
fn edge_file_writer<N: Rem>(dir: std::path::PathBuf, frame: u32, flush: super::edges::Flush, routes_segs: Vec<RouteSegs>, src_index: Vec<(u32, Vec<u32>)>, finals: std::sync::Arc<FxHashMap<Key, Key>>, spool: Option<std::sync::Arc<super::scratch::Scratch>>, threads: usize) -> Result<std::thread::JoinHandle<Result<u64>>> {
    Ok(std::thread::Builder::new().name("edge file".into()).spawn(move || -> Result<u64> {
        flush.write(&dir)?;
        let waited: Vec<(usize, u32, &super::edges::Segment)> = routes_segs.iter().enumerate().flat_map(|(k, r)| r.2.iter().map(move |(slice, seg)| (k, *slice, seg))).collect();
        let again = crate::par::map(&waited, threads, |&(k, _, seg)| super::route::reencode(seg, routes_segs[k].0, &finals));
        let mut per: Vec<Vec<((u8, u32), super::edges::Segment)>> = (0..routes_segs.len()).map(|_| Vec::new()).collect();
        for (&(k, slice, _), seg) in waited.iter().zip(again) {
            per[k].push(((1, slice), seg?));
        }
        drop(waited);
        let mut segs = Vec::new();
        for ((_, mut jobs, _), waited) in routes_segs.into_iter().zip(per) {
            jobs.extend(waited);
            jobs.sort_unstable_by_key(|g| g.0);
            segs.extend(jobs.into_iter().map(|g| g.1));
        }
        super::edges::write_file(&super::edges::file_path(&dir, frame), frame, segs, src_index, spool.as_deref())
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

/// ONE FORWARD FRAME: frame `cx.frame` from `front` (grown the frame before):
/// the pipeline (`pipeline`), then the frame's end - keys made final, new
/// shapes numbered, the routes sealed, the edge file written beside, the
/// ladder's filter, the visited set absorbing, the next layer and its wins.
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
    let spool: Option<std::sync::Arc<super::scratch::Scratch>> = match cx.edges_dir {
        Some(dir) => {
            std::fs::create_dir_all(dir)?;
            Some(std::sync::Arc::new(super::scratch::Scratch::create(&dir.join(format!("f{frame:03}.spool")))?))
        }
        None => None,
    };
    let plan = Plan::of(&front, cx.edges);
    let prov = Provisional::default();
    if s.phases {
        crate::metrics::mem_phase(&format!("f{frame} start"));
    }
    let t_pipeline = Instant::now();
    let Piped { mut states, fresh, stats } = pipeline(engine, &cx, &front, &plan, &prov, spool.as_deref())?;
    let WaveCtx { visited, xfers, prunes, edges_dir, skeletons, check, .. } = cx;
    st.add_time(S::Wave, t_pipeline.elapsed());
    st.merge(&stats);
    st.set_idle(workers);
    st.set(S::Units, plan.units.len() as u64);
    st.set(S::Slices, plan.slices.len() as u64);
    // The frontier is spent: dropped before the frame's end builds the next.
    drop(plan);
    drop(front);
    st.set_gb(S::RssWave, crate::metrics::current_rss_gb());
    xfers.append(fresh);
    // The exited workers' buffers back before the frame's end allocates.
    collect();

    let t = Instant::now();
    let tl = st.tick_start();
    let mut adds = KeyAdditions::default();
    let mut lap = Lap::start();
    let finals = std::sync::Arc::new(finalize_keys(visited, &states, &prov, &mut adds));
    st.lap(S::EndKeys, &mut lap);
    drop(prov);
    st.set(S::KeyBits, visited.keys.max_bits() as u64);
    st.set(S::KeyCodes, visited.keys.codes() as u64);
    st.set(S::NewCodes, adds.codes.len() as u64);
    let shapes_numbered = number_new_shapes(visited, &states);
    let regions: Vec<Option<u32>> = states.iter().map(|r| visited.region(r.shape, r.slot)).collect();
    st.set(S::Pushes, states.iter().map(|r| r.pushes).sum());
    st.set(S::Touched, states.iter().map(|r| r.touched.len() as u64).sum());
    let mut new = seal(&mut states, &regions, &finals, visited, frame, workers)?;
    // The routes' touched tables, freed off their (exited) threads: back now.
    collect();
    if s.phases {
        crate::metrics::mem_phase(&format!("f{frame} the routes sealed (keys final, new and grown states)"));
    }
    for sl in &new {
        for (k, d) in [S::SealSort, S::SealCompare, S::SealTable].into_iter().zip(sl.t) {
            st.add_time(k, d);
        }
        st.add(S::WaitedSegments, sl.waited.0 as u64);
        st.add(S::WaitedBundles, sl.waited.1);
    }
    st.lap(S::EndSeal, &mut lap);
    let mut routes_segs: Vec<RouteSegs> = Vec::new();
    let mut src_index: Vec<(u32, Vec<u32>)> = Vec::new();
    for (r, region) in states.into_iter().zip(&regions) {
        let Some(region) = *region else { continue };
        st.add(S::Bundles, r.segs.iter().map(|g| g.1.bundles as u64).sum::<u64>() + r.prov.iter().map(|g| g.1.bundles as u64).sum::<u64>());
        st.add(S::Edges, r.segs.iter().map(|g| g.1.edges).sum::<u64>() + r.prov.iter().map(|g| g.1.edges).sum::<u64>());
        st.add(S::Routes, 1);
        if !r.sources.is_empty() {
            src_index.push((region, r.sources.into_iter().collect()));
        }
        routes_segs.push((region, r.segs, r.prov));
    }
    let edge_file = match edges_dir {
        Some(dir) => Some(edge_file_writer::<N>(dir.to_path_buf(), frame, xfers.take_flush(), routes_segs, src_index, finals.clone(), spool.clone(), s.threads())?),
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
        st.set(k, n as u64);
    }
    collect();
    st.lap(S::EndAbsorb, &mut lap);
    let mut next = next_layer(new, frame, s.threads())?;
    let mut shapes_in: Vec<u32> = next.new.set.tables().iter().map(|(r, _)| r / crate::storage::cells::SLOTS).collect();
    shapes_in.dedup();
    for si in shapes_in {
        let h = visited.shape_hash(si);
        next.new.skeletons.insert(h, skeletons.get(h)?);
    }
    ensure!(next.new.states() == next.hulls.len() as u64, "frame {frame}: the next layer holds {} states, {} hulls", next.new.states(), next.hulls.len());
    st.lap(S::EndLayer, &mut lap);
    let wins = layer_wins(visited, &next.new, frame, s, check)?;
    st.lap(S::EndWins, &mut lap);
    if s.phases {
        crate::metrics::mem_phase(&format!("f{frame} the next layer's wins decoded"));
    }
    st.set(S::Kept, next.new.states());
    st.set(S::Grown, next.old_states() as u64);
    // The writers joined: the files are whole when the wave returns.
    if let Some(h) = edge_file {
        st.set(S::EdgeBytes, h.join().map_err(|_| anyhow!("frame {frame}: the edge file's writer panicked"))??);
        st.lap(S::EndEdgeFile, &mut lap);
    }
    st.tick(S::PhEnd, tl);
    collect();
    if s.phases {
        crate::metrics::mem_phase(&format!("f{frame} the frame's end"));
    }
    st.add_time(S::Layer, t.elapsed());
    st.set_gb(S::RssEnd, crate::metrics::current_rss_gb());
    st.set_gb(S::RssFile, crate::metrics::current_file_rss_gb());
    st.set(S::EntriesOut, next.new.entries() as u64);
    st.set(S::LanesOut, next.new.states());
    Ok(Wave { frontier: next, wins, stats: st, shapes: shapes_numbered, keys: adds })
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
            let slot = sl.region % crate::storage::cells::SLOTS;
            let new = sl.table.iter().flat_map(|(key, mask)| bits(mask).map(move |c| (key, crate::storage::cells::cell(slot, c))));
            new.chain(sl.grown.iter().map(|g| (g.sk.key, crate::storage::cells::cell(slot, g.sk.local as u32)))).collect()
        })
        .collect();
    let pieces: Vec<(usize, std::ops::Range<usize>)> = rows
        .iter()
        .enumerate()
        .flat_map(|(i, r)| (0..r.len()).step_by(WIN_CHUNK as usize).map(move |a| (i, a..(a + WIN_CHUNK as usize).min(r.len()))))
        .collect();
    let verdicts = crate::par::map(&pieces, threads, |(i, rg)| -> Result<Vec<bool>> {
        let skel = skeletons.get(visited.shape_hash(sealed[*i].region / crate::storage::cells::SLOTS))?;
        f.allowed(&super::decode::decode_rows(&visited.keys, &skel, &rows[*i][rg.clone()])?, frame)
    });
    let mut ok: Vec<Vec<bool>> = rows.iter().map(|r| Vec::with_capacity(r.len())).collect();
    for ((i, _), v) in pieces.iter().zip(verdicts) {
        ok[*i].extend(v?);
    }
    for (sl, ok) in sealed.iter_mut().zip(ok) {
        if ok.iter().all(|&x| x) {
            continue;
        }
        let n_new = sl.table.states() as usize;
        let (mut keys, mut masks, mut hulls) = (Vec::new(), Vec::new(), Vec::new());
        let mut i = 0usize;
        for (key, mask) in sl.table.iter() {
            let mut kept = 0u64;
            for c in bits(mask) {
                if ok[i] {
                    kept |= 1u64 << c;
                    hulls.push(sl.hulls[i]);
                }
                i += 1;
            }
            if kept != 0 {
                keys.push(key);
                masks.push(kept);
            }
        }
        sl.table = super::set::PlainTable::from_sorted(&keys, &masks)?;
        sl.hulls = hulls;
        let mut k = n_new;
        sl.grown.retain(|_| {
            k += 1;
            ok[k - 1]
        });
    }
    Ok(())
}

/// A re-push unit's pushes by target (route, key): its cells' merged hulls,
/// a run of `slots` by cell (moved to the end, capacity doubled, when full).
struct CellAccs<N: Rem> {
    idx: rustc_hash2::FxHashMap<(u32, Key), u32>,
    /// Per target: (route, key, cells), (its run's start, its capacity).
    targets: Vec<(u32, Key, u64)>,
    runs: Vec<(u32, u32)>,
    slots: Vec<AccOf<N>>,
}

impl<N: Rem> Default for CellAccs<N> {
    fn default() -> Self {
        CellAccs { idx: Default::default(), targets: Vec::new(), runs: Vec::new(), slots: Vec::new() }
    }
}

impl<N: Rem> CellAccs<N> {
    fn clear(&mut self) {
        self.idx.clear();
        self.targets.clear();
        self.runs.clear();
        self.slots.clear();
    }

    /// Target (route, key)'s index (new: no cell yet).
    fn target(&mut self, route: u32, key: Key) -> u32 {
        let n = self.targets.len() as u32;
        let t = *self.idx.entry((route, key)).or_insert(n);
        if t == n {
            self.targets.push((route, key, 0));
            self.runs.push((self.slots.len() as u32, 0));
        }
        t
    }

    #[inline]
    fn merge(&mut self, t: u32, c: u32, a: &AccOf<N>) {
        let m = self.targets[t as usize].2;
        let (start, cap) = self.runs[t as usize];
        let rank = (m & ((1u64 << c) - 1)).count_ones();
        if m >> c & 1 != 0 {
            self.slots[(start + rank) as usize].merge(a);
            return;
        }
        let len = m.count_ones();
        let start = if len < cap {
            start
        } else {
            let at = self.slots.len() as u32;
            let cap = (cap * 2).clamp(4, 64);
            self.slots.extend_from_within(start as usize..(start + len) as usize);
            self.slots.resize((at + cap) as usize, AccOf::<N>::default());
            self.runs[t as usize] = (at, cap);
            at
        };
        let (s, r, l) = (start as usize, rank as usize, len as usize);
        self.slots.copy_within(s + r..s + l, s + r + 1);
        self.slots[s + r] = *a;
        self.targets[t as usize].2 = m | 1u64 << c;
    }
}

struct RepushScratch<N: Rem> {
    /// The segment decoder.
    dec: super::edges::Decoder,
    accs: CellAccs<N>,
    /// Per segment target its unit target (`u32::MAX`: none yet), its full
    /// cells.
    t_of: Vec<u32>,
    full: Vec<u64>,
    /// Pushes by (hull, last pushed hull, transfer).
    cache: crate::search::hull::PushCache<N>,
    /// The segment's `shifts_of`, per offset its own (from, how many); its
    /// groups' of them, per group its own (`MAX`: not asked yet).
    shifts: Vec<Shift>,
    of_offset: rustc_hash2::FxHashMap<u32, (usize, usize)>,
    leaves: Vec<Shift>,
    of_group: Vec<std::ops::Range<u32>>,
    /// The segment's sources that are old entries (`join`).
    joined: Vec<(u32, u32)>,
    /// Segments read, their raw bytes, their edge records, the records whose
    /// source (shape, key) is an old state's (`S::RepushSegments` on).
    read: [u64; 4],
}

impl<N: Rem> Default for RepushScratch<N> {
    fn default() -> Self {
        RepushScratch { dec: Default::default(), accs: CellAccs::default(), t_of: Vec::new(), full: Vec::new(), cache: Default::default(), shifts: Vec::new(), of_offset: Default::default(), leaves: Vec::new(), of_group: Vec::new(), joined: Vec::new(), read: [0; 4] }
    }
}

/// ONE RE-PUSH UNIT: segments `segs` (target region, its segment) of the
/// edge file of `layer`'s next frame `frame`, each read whole; their edges
/// from the layer's old states (`index`) push the grown hulls
/// (`Hull::push_grown`: only where an image grows), level -1 dropping as at
/// an emission. The pushes merge order-free, so it pushes what a read by
/// source would. Returns the edges re-pushed.
#[allow(clippy::too_many_arguments)]
#[inline(never)]
fn run_repush<N: Rem>(u: u32, layer: &OldLayer<N>, by: &ByRegion, files: &super::edges::EdgeFiles, frame: u32, segs: &[(u32, u32)], visited: &VisitedSet<N>, base: &XferTable<N>, sink: &mut UnitSink<'_, N>, sc: &mut RepushScratch<N>) -> Result<u64> {
    use crate::storage::cells::{NO_CELL_SLOT, SLOTS};
    sink.begin(u);
    sc.accs.clear();
    let mut edges = 0u64;
    for &(region, k) in segs {
        let seg = files.segments(frame, region)[k as usize];
        let blk = sc.dec.open(&seg)?;
        sc.read[0] += 1;
        sc.read[1] += seg.raw as u64;
        sc.read[2] += blk.records_len() as u64;
        let (t_shape, t_slot) = (visited.shape_hash(region / SLOTS), region % SLOTS);
        let RepushScratch { accs, cache, t_of, full, shifts, of_offset, leaves, of_group, joined, read, .. } = sc;
        join(layer, by, files.sources_of(frame, region), &blk.sources, joined);
        if joined.is_empty() {
            continue;
        }
        t_of.clear();
        t_of.resize(blk.t_keys.len(), u32::MAX);
        shifts.clear();
        of_offset.clear();
        leaves.clear();
        of_group.clear();
        of_group.resize(blk.groups.len(), u32::MAX..u32::MAX);
        // The route (asked at the first push: one is made where there are),
        // the cells level -1 drops.
        let mut route = None;
        let dropped = (0..64u32).filter(|&c| (t_slot != NO_CELL_SLOT || c == 0) && sink.minus_one_drop(t_shape, crate::storage::cells::cell(t_slot, c))).fold(0u64, |a, c| a | 1u64 << c);
        // Per target its FULL cells: pushed into, they grow no more.
        full.clear();
        if let Some(table) = visited.table(region) {
            let mut c = table.full();
            full.extend(blk.t_keys.iter().map(|&k| c.seek(k)));
        }
        full.resize(blk.t_keys.len(), 0);
        for source in joined.chunk_by(|a, b| a.0 == b.0) {
            let entries = source.iter().map(|&(_, e)| &layer.entries[e as usize]);
            // Its entries in the nine regions around the target slot: their
            // grown cells, their first state.
            let mut near = [(0u64, 0u32); 9];
            for e in entries.clone() {
                if let Some(at) = around(t_slot, e.region % SLOTS) {
                    near[at] = (e.cells, e.first);
                }
            }
            let run = blk.run(source[0].0);
            read[3] += run.len() as u64;
            for (g, t) in run {
                let group = blk.groups[g as usize];
                let grows = !full[t as usize];
                if group.mask & grows == 0 {
                    continue;
                }
                let of = &mut of_group[g as usize];
                if of.start == u32::MAX {
                    let (at, n) = *of_offset.entry(group.o).or_insert_with(|| {
                        let at = shifts.len();
                        shifts_of(t_slot, group.o, |x| shifts.push(x));
                        (at, shifts.len() - at)
                    });
                    of.start = leaves.len() as u32;
                    for x in &shifts[at..at + n] {
                        let cells = group.mask & !dropped & x.cells;
                        if cells != 0 {
                            leaves.push(Shift { cells: super::bundle::shift(cells, x.k), ..*x });
                        }
                    }
                    of.end = leaves.len() as u32;
                }
                let mut unit_t = t_of[t as usize];
                for x in &leaves[of.start as usize..of.end as usize] {
                    let (grown, first) = match near.get(x.at as usize) {
                        Some(&n) => n,
                        None => entries.clone().find(|e| e.region % SLOTS == x.slot).map_or((0, 0), |e| (e.cells, e.first)),
                    };
                    // Each grown cell's hull along the transfer.
                    for s_local in bits(x.cells & grown & super::bundle::shift(grows, x.k)) {
                        edges += 1;
                        let [hull, was] = layer.hulls[first as usize + (grown & ((1u64 << s_local) - 1)).count_ones() as usize];
                        let acc = cache.get(hull, was, group.x, |a| {
                            hull.push_grown(&was, &N::xfer(&base.pairs[group.x as usize]), a);
                        });
                        if acc.is_empty() {
                            continue;
                        }
                        if unit_t == u32::MAX {
                            let route = *route.get_or_insert_with(|| sink.route(t_shape, t_slot));
                            unit_t = accs.target(route, blk.t_keys[t as usize]);
                            t_of[t as usize] = unit_t;
                        }
                        accs.merge(unit_t, (s_local as i32 - x.k) as u32, acc);
                    }
                }
            }
        }
    }
    sink.repush_chunks(&sc.accs.targets, &sc.accs.runs, &sc.accs.slots);
    Ok(edges)
}

/// The edges at one offset that leave one source SLOT (its place among the
/// nine regions around the target's: `around`, else 9): their target
/// `cells`, each one's source cell `k` after it (a group's: its source cells).
#[derive(Clone, Copy)]
struct Shift {
    slot: u32,
    at: u8,
    cells: u64,
    k: i32,
}

/// Grid region slot `s`'s place among the nine around `t` (3 x 3, row by row).
#[inline]
fn around(t: u32, s: u32) -> Option<usize> {
    use crate::storage::cells::{NO_CELL_SLOT, PER_ROW};
    let (dx, dy) = ((s % PER_ROW) as i32 - (t % PER_ROW) as i32, (s / PER_ROW) as i32 - (t / PER_ROW) as i32);
    (t != NO_CELL_SLOT && s != NO_CELL_SLOT && dx.abs() <= 1 && dy.abs() <= 1).then(|| (3 * (dy + 1) + dx + 1) as usize)
}

/// The edges into target slot `t_slot` at offset `o`, by the source slot
/// they leave: between grid regions one shift of the grid a slot
/// (`bundle::shift_into`), into or out of `NO_CELL` one an edge.
fn shifts_of(t_slot: u32, o: u32, mut f: impl FnMut(Shift)) {
    let none = t_slot == crate::storage::cells::NO_CELL_SLOT;
    let mut shift = |slot: u32, cells: u64, k: i32| f(Shift { slot, at: around(t_slot, slot).map_or(9, |at| at as u8), cells, k });
    if o < super::bundle::TO_NONE && !none {
        source_slots(t_slot, o, shift);
    } else {
        super::bundle::edges(if none { 1 } else { !0 }, t_slot, o, |c, _, s_cell| {
            let (slot, local) = crate::storage::cells::slot_local(s_cell);
            shift(slot, 1 << c, local as i32 - c as i32);
        });
    }
}

/// The source slots (at most four, grid regions) that edges at the
/// cell-to-cell offset code `o` into target slot `t_slot` leave:
/// `f(slot, the target cells whose source is there, the shift to them)`
/// (`bundle::shift_into`).
fn source_slots(t_slot: u32, o: u32, mut f: impl FnMut(u32, u64, i32)) {
    use crate::storage::cells::{PER_ROW, SIDE};
    let (dx, dy) = ((o >> 11) as i32 - 1024, (o & 2047) as i32 - 1024);
    let (side, per_row) = (SIDE as i32, PER_ROW as i32);
    // A target cell's source is the cell less the offset: the target
    // region's cells less it span one or two columns and rows of regions.
    let (x0, y0) = ((t_slot % PER_ROW) as i32 * side - dx, (t_slot / PER_ROW) as i32 * side - dy);
    for ry in y0.div_euclid(side)..=(y0 + side - 1).div_euclid(side) {
        for rx in x0.div_euclid(side)..=(x0 + side - 1).div_euclid(side) {
            if !(0..per_row).contains(&rx) || !(0..per_row).contains(&ry) {
                continue;
            }
            let sl = (ry * per_row + rx) as u32;
            if let Some((inside, k)) = super::bundle::shift_into(t_slot, sl, o) {
                f(sl, inside, k);
            }
        }
    }
}

/// States decoded at a time at the frame's end (a chunk of a region's).
const WIN_CHUNK: u32 = 1 << 12;

/// The new layer's WINS: per entry of `next` (ascending) its win cells;
/// each decoded piece shown to `check` (`RowCheck::stored`).
fn layer_wins<N: Rem>(visited: &VisitedSet<N>, next: &Layer<N>, frame: u32, s: &crate::settings::Settings, check: Option<&dyn crate::frame::RowCheck<N>>) -> Result<Vec<(u32, u64)>> {
    let tables = next.set.tables();
    let starts = next.set.entry_starts();
    // Chunks of a table's entries: (table, entries).
    let mut chunks: Vec<(usize, std::ops::Range<u32>)> = Vec::new();
    for (ti, (_, t)) in tables.iter().enumerate() {
        let (mut a, mut n) = (0u32, 0u32);
        for (e, m) in t.masks().enumerate() {
            n += m.count_ones();
            if n >= WIN_CHUNK {
                chunks.push((ti, a..e as u32 + 1));
                (a, n) = (e as u32 + 1, 0);
            }
        }
        if (a as usize) < t.len() {
            chunks.push((ti, a..t.len() as u32));
        }
    }
    // Per shape the cells a win reads (from its first row), and its first
    // chunk (decoded whole and compared).
    let mut reads: FxHashMap<u64, Vec<bool>> = FxHashMap::default();
    let mut firsts: rustc_hash::FxHashSet<usize> = Default::default();
    for (k, (ti, rg)) in chunks.iter().enumerate() {
        let (region, t) = (tables[*ti].0, &tables[*ti].1);
        let shape = visited.shape_hash(region / crate::storage::cells::SLOTS);
        if let std::collections::hash_map::Entry::Vacant(v) = reads.entry(shape) {
            let skel = next.skeletons.get(&shape).ok_or_else(|| anyhow!("no skeleton of shape {shape:016x}"))?;
            let first = (t.key(rg.start), crate::storage::cells::cell(region % crate::storage::cells::SLOTS, t.mask(rg.start).trailing_zeros()));
            v.insert(crate::frame::win_cells(&super::decode::decode_rows(&visited.keys, skel, &[first])?, s));
            firsts.insert(k);
        }
    }
    let chunks: Vec<(usize, (usize, std::ops::Range<u32>))> = chunks.into_iter().enumerate().collect();
    let parts = crate::par::map(&chunks, s.threads(), |(k, (ti, rg))| -> Result<Vec<(u32, u64)>> {
        let (region, t) = (tables[*ti].0, &tables[*ti].1);
        let shape = visited.shape_hash(region / crate::storage::cells::SLOTS);
        let skel = next.skeletons.get(&shape).ok_or_else(|| anyhow!("no skeleton of shape {shape:016x}"))?;
        let want = &reads[&shape];
        let slot = region % crate::storage::cells::SLOTS;
        let mut rows: Vec<(Key, u32)> = Vec::with_capacity(WIN_CHUNK as usize + 64);
        let mut at: Vec<(u32, u32)> = Vec::with_capacity(WIN_CHUNK as usize + 64);
        for e in rg.clone() {
            let (key, mask) = (t.key(e), t.mask(e));
            for local in bits(mask) {
                rows.push((key, crate::storage::cells::cell(slot, local)));
                at.push((starts[*ti] as u32 + e, local));
            }
        }
        let won = crate::frame::wins_of(&super::decode::decode_cells(&visited.keys, skel, &rows, |c| want[c])?, s)?;
        // A shape's first piece, and every one a tool checks, decoded whole.
        if firsts.contains(k) || check.is_some() {
            let rt2 = super::decode::decode_rows(&visited.keys, skel, &rows)?;
            ensure!(crate::frame::wins_of(&rt2, s)? == won, "frame {frame}: shape {shape:016x}: a win reads a cell `frame::win_cells` does not list");
            if let Some(c) = check {
                let cells: Vec<u32> = rows.iter().map(|r| r.1).collect();
                c.stored(&rt2, &cells, &visited.keys).with_context(|| format!("frame {frame}: a piece of r{region}"))?;
            }
        }
        let mut wins: Vec<(u32, u64)> = Vec::new();
        for (w, &(e, local)) in won.into_iter().zip(&at) {
            if w {
                match wins.last_mut() {
                    Some(l) if l.0 == e => l.1 |= 1u64 << local,
                    _ => wins.push((e, 1u64 << local)),
                }
            }
        }
        Ok(wins)
    });
    let mut out = Vec::new();
    for p in parts {
        out.extend(p?);
    }
    Ok(out)
}

/// A region job: one route's chunks of one slice (in unit order), its remaps.
struct Job<N: Rem> {
    state: std::sync::Arc<std::sync::Mutex<RouteState<N>>>,
    slice: u32,
    chunks: Vec<Chunk<N>>,
    remaps: std::sync::Arc<Vec<Vec<u32>>>,
}

/// The gather's: the new transfers (global ids `first` on), per worker its
/// merged length and local -> global ids, the routes made so far.
struct Gather<N: Rem> {
    fresh: XferTable<N>,
    first: u32,
    merged: Vec<usize>,
    remaps: Vec<Vec<u32>>,
    routes: usize,
}

/// The wave's pipeline: per slice its units left and chunks, the slices
/// gathered, the routes, the jobs (by slice, heaviest first within one).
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
    states: std::sync::RwLock<Vec<std::sync::Arc<std::sync::Mutex<RouteState<N>>>>>,
    jobs: std::sync::Mutex<std::collections::VecDeque<Job<N>>>,
    jobs_left: AtomicUsize,
    /// A worker failed (an error or a panic): the others stop, so the
    /// frame's error comes back instead of a wait that never ends.
    failed: std::sync::atomic::AtomicBool,
}

impl<N: Rem> Pipe<'_, N> {
    fn pop_job(&self) -> Option<Job<N>> {
        self.jobs.lock().expect("the jobs").pop_front()
    }

    /// Nothing to take now: spin a little, then sleep a little.
    fn wait(&self, spins: &mut u32) {
        *spins += 1;
        if *spins < 64 {
            std::hint::spin_loop();
        } else if *spins < 256 {
            std::thread::yield_now();
        } else {
            std::thread::sleep(std::time::Duration::from_micros(50));
        }
    }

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
            let tabs: Vec<std::sync::RwLockReadGuard<Vec<Pair<N>>>> = (0..g.merged.len()).map(|w| self.xtab(w)).collect();
            let tails: Vec<&[Pair<N>]> = tabs.iter().enumerate().map(|(w, t)| &t[g.merged[w]..upto[w]]).collect();
            let first = g.first;
            for (w, ids) in g.fresh.merge(&tails).into_iter().enumerate() {
                g.remaps[w].extend(ids.into_iter().map(|i| first + i));
                g.merged[w] = upto[w];
            }
            drop(tails);
            drop(tabs);
            let remaps = std::sync::Arc::new(g.remaps.clone());
            {
                let mut states = self.states.write().expect("the routes");
                for (shape, slot) in routes.list().into_iter().skip(g.routes) {
                    let region = visited.region(shape, slot);
                    states.push(std::sync::Arc::new(std::sync::Mutex::new(RouteState::new(shape, slot, region))));
                }
                g.routes = states.len();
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
            let states = self.states.read().expect("the routes");
            let mut q = self.jobs.lock().expect("the jobs");
            self.jobs_left.fetch_add(jobs.len(), Ordering::AcqRel);
            for (_, r, chunks) in jobs {
                q.push_back(Job { state: states[r as usize].clone(), slice: k as u32, chunks, remaps: remaps.clone() });
            }
            drop(q);
            drop(states);
            self.gathered.store(k + 1, Ordering::Release);
        }
    }

    fn xtab(&self, w: usize) -> std::sync::RwLockReadGuard<'_, Vec<Pair<N>>> {
        self.xtabs[w].read().expect("a transfer table")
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
/// to itself (`check_piece`).
pub(crate) fn seed<N: Rem>(visited: &mut VisitedSet<N>, blocks: &[Rt2<N>], start: HullOf<N>, s: &crate::settings::Settings) -> Result<Wave<N>> {
    let mut canon: Vec<celeste_engine::runtime2::Rt2<N>> = Vec::with_capacity(blocks.len());
    for b in blocks {
        let mut r = b.clone_block();
        r.canonical();
        canon.push(r);
    }
    let keys_added = visited.keys.absorb(&canon.iter().collect::<Vec<_>>());
    let mut shapes: Vec<u64> = canon.iter().map(|r| r.shape_hash()).filter(|s| visited.shape_index(*s).is_none()).collect();
    shapes.sort_unstable();
    shapes.dedup();
    let mut numbered = Vec::new();
    for h in shapes {
        let i = visited.add_shape(h);
        numbered.push((i, h));
    }
    // Every row's state, checked to decode to the row; its win.
    let mut states: Vec<(Sk, bool)> = Vec::new();
    let mut skels: FxHashMap<u64, super::layer::SkelRecord<N>> = FxHashMap::default();
    for r in canon.iter_mut() {
        let keys: Vec<Key> = visited.keys.lookup_keys(r).into_iter().map(|k| k.expect("seeded codes")).collect();
        let cells = crate::storage::cells::block_cells(r)?;
        r.row_keys = keys.clone();
        super::decode::check_piece(&visited.keys, r, &cells).map_err(|e| e.context("frame 0"))?;
        let rec = super::layer::SkelRecord::of(&celeste_engine::Template::of_block(r))?;
        ensure!(skels.get(&r.shape_hash()).is_none_or(|x| *x == rec), "two initial blocks of shape {:016x} with other skeletons", r.shape_hash());
        skels.insert(r.shape_hash(), rec);
        let si = visited.shape_index(r.shape_hash()).expect("numbered above");
        for ((&k, &c), w) in keys.iter().zip(&cells).zip(crate::frame::wins_of(r, s)?) {
            states.push((Sk::at(si, k, c), w));
        }
    }
    states.sort_unstable();
    ensure!(states.windows(2).all(|w| w[0].0 != w[1].0), "the initial states hold one state twice");
    let mut next = Layer::<N>::default();
    let mut wins: Vec<(u32, u64)> = Vec::new();
    let mut i = 0;
    while i < states.len() {
        let region = states[i].0.region;
        let j = i + states[i..].iter().take_while(|x| x.0.region == region).count();
        let (mut keys, mut masks): (Vec<Key>, Vec<u64>) = (Vec::new(), Vec::new());
        for &(sk, w) in &states[i..j] {
            if keys.last() != Some(&sk.key) {
                keys.push(sk.key);
                masks.push(0);
            }
            *masks.last_mut().expect("pushed") |= 1u64 << sk.local;
            if w {
                let e = (next.entries() + keys.len() - 1) as u32;
                match wins.last_mut() {
                    Some(l) if l.0 == e => l.1 |= 1u64 << sk.local,
                    _ => wins.push((e, 1u64 << sk.local)),
                }
            }
        }
        next.push_region(region, &keys, &masks)?;
        i = j;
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
    for (h, rec) in skels {
        next.skeletons.insert(h, std::sync::Arc::new(rec.template(canon[0].room)?));
    }
    let n = next.states() as usize;
    let mut stats = Stats::default();
    for (k, v) in [(S::Kept, n as u64), (S::LanesOut, n as u64), (S::EntriesOut, next.entries() as u64)] {
        stats.set(k, v);
    }
    Ok(Wave { frontier: Frontier { new: next, hulls, old: Vec::new() }, wins, stats, shapes: numbered, keys: keys_added })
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
    let start = seed(&mut visited, &rows, HullOf::<N>::full(), &s)?.frontier;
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
            let start = crate::engines::reference::ReferenceEngine::<Fixed>::new(&s).expect("engine").initial().expect("start").canonicalized();
            let mut view = start.clone_block();
            view.widen_to(crate::abstraction::Level::EXACT);
            view.canonical();
            assert_ne!(celeste_engine::exact::exact_rows(&view), celeste_engine::exact::exact_rows(&start), "room {:?}: the start is its own view", s.room);
            let mut visited = VisitedSet::new();
            let wave = seed(&mut visited, std::slice::from_ref(&start), Hull::full(), &s).unwrap_or_else(|e| panic!("room {:?}: frame 0: {e:#}", s.room));
            let decoded = super::super::layer::decode_states(&wave.frontier.new, &visited.keys, visited.shapes(), usize::MAX, &|_| true).expect("decode");
            let [(sks, row)] = &decoded[..] else { panic!("room {:?}: frame 0 is {} blocks", s.room, decoded.len()) };
            assert_eq!(sks.len(), 1, "room {:?}: frame 0 is one state", s.room);
            assert_eq!(
                (celeste_engine::exact::exact_rows(row), sks[0].cell()),
                (celeste_engine::exact::exact_rows(&start), crate::storage::cells::block_cells(&start).expect("cell")[0]),
                "room {:?}: frame 0 is not the start",
                s.room
            );
        }
    }

    /// `source_slots` partitions a target region's cells as `source_cell`
    /// does: every cell whose source is in a grid region is in exactly one
    /// slot's mask, its source there at its index plus the slot's shift.
    #[test]
    fn source_slots_are_the_cells_sources() {
        use crate::storage::bundle::{offset, source_cell};
        use crate::storage::cells::{cell, slot_local, NO_CELL_SLOT, PER_ROW};
        let mut v = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            v ^= v << 13;
            v ^= v >> 7;
            v ^= v << 17;
            v
        };
        for _ in 0..20000 {
            let t_slot = (next() % (PER_ROW as u64 * PER_ROW as u64)) as u32;
            let (dx, dy) = ((next() % 41) as i32 - 20, (next() % 41) as i32 - 20);
            // The offset code of (dx, dy), from a target cell whose source is
            // on the grid.
            let g = crate::storage::cells::GRID;
            let Some((t, sx, sy)) = (0..64).map(|c| cell(t_slot, c)).map(|t| (t, (t % g as u32) as i32 - dx, (t / g as u32) as i32 - dy)).find(|&(_, x, y)| (0..g).contains(&x) && (0..g).contains(&y)) else { continue };
            let o = offset((sy * g + sx) as u32, t);
            let mut seen = 0u64;
            source_slots(t_slot, o, |sl, inside, k| {
                assert!(sl != NO_CELL_SLOT && inside & seen == 0, "slot {sl}: cells twice");
                seen |= inside;
                for c in bits(inside) {
                    let (ss, sloc) = slot_local(source_cell(cell(t_slot, c), o));
                    assert_eq!((ss, sloc as i32), (sl, c as i32 + k), "target slot {t_slot} offset ({dx}, {dy}) cell {c}");
                }
            });
            // The cells left out have their source off the grid.
            for c in bits(!seen) {
                let tc = cell(t_slot, c);
                let (x, y) = ((tc % g as u32) as i32 - dx, (tc / g as u32) as i32 - dy);
                assert!(!(0..g).contains(&x) || !(0..g).contains(&y), "target slot {t_slot} offset ({dx}, {dy}) cell {c}: its source ({x}, {y}) in no slot");
            }
        }
    }

    /// An `OldLayer` gives back its states, whole and by range.
    #[test]
    fn an_old_layer_gives_back_its_states() {
        let mut v = 7u64;
        let mut next = move || crate::testutil::lcg(&mut v) >> 11;
        let hull = |x: u64| Hull::from_bytes(&(x & 0x7fff_7fff_7fff_7fff).to_le_bytes());
        let mut olds: Vec<Old<Fixed>> = (0..60_000)
            .map(|_| {
                let (r, k, c) = (next() % 5, next() % 9000, next() % 64);
                Old { sk: Sk { region: r as u32, key: (0, k), local: c as u8 }, layer: 9, hull: hull(next()), was: hull(next()) }
            })
            .collect();
        olds.sort_unstable_by_key(|o| o.sk);
        olds.dedup_by_key(|o| o.sk);
        let mut l = OldLayer::new(9, olds.len());
        for o in &olds {
            l.push(o);
        }
        assert_eq!(l.len(), olds.len());
        assert!(l.entries.len() < olds.len(), "entries of several states");
        assert_eq!(l.iter().collect::<Vec<_>>(), olds);
        for r in [0..0, 0..1, 3..4, 100..2000, 17..olds.len(), olds.len() - 1..olds.len()] {
            assert_eq!(l.range(r.clone()).collect::<Vec<_>>(), olds[r.clone()], "range {r:?}");
        }
    }

    /// `join` finds the old entries among a block's sources: what comparing
    /// every pair does, either side the longer, over shapes and regions on
    /// one side only.
    #[test]
    fn a_join_finds_the_blocks_old_entries() {
        let mut v = 5u64;
        let mut next = move || crate::testutil::lcg(&mut v) >> 11;
        let slots = crate::storage::cells::SLOTS;
        for (entries, sources) in [(40, 4000), (4000, 40), (900, 900), (1, 1), (0, 5), (5, 0)] {
            let mut olds: Vec<Sk> = (0..entries).map(|_| Sk { region: (next() % 3) as u32 * slots + (next() % 4) as u32, key: (next() % 2, next() % 600), local: 0 }).collect();
            olds.sort_unstable();
            olds.dedup();
            let mut l = OldLayer::<Fixed>::new(9, olds.len());
            for &sk in &olds {
                l.push(&Old { sk, layer: 9, hull: Hull::full(), was: Hull::full() });
            }
            let mut srcs: Vec<(u32, Key)> = (0..sources).map(|_| (1 + (next() % 3) as u32, (next() % 2, next() % 600))).collect();
            srcs.sort_unstable();
            srcs.dedup();
            let from: Vec<u32> = (0..4 * slots).filter(|r| r % slots < 5 && r % 2 == 1).collect();
            let mut want: Vec<(u32, u32)> = Vec::new();
            for (e, sk) in olds.iter().enumerate().filter(|(_, sk)| from.contains(&sk.region)) {
                want.extend(srcs.iter().position(|s| *s == (sk.shape(), sk.key)).map(|s| (s as u32, e as u32)));
            }
            want.sort_unstable();
            let mut got = vec![(7, 7)];
            join(&l, &by_region(&l), &from, &srcs, &mut got);
            assert_eq!(got, want, "{entries} entries, {sources} sources");
            assert!(entries.min(sources) < 40 || !got.is_empty());
        }
    }

    /// A room's start as the reference engine makes it.
    fn start_of(s: &Settings) -> celeste_engine::runtime2::Rt2<Fixed> {
        crate::engines::reference::ReferenceEngine::<Fixed>::new(s).expect("engine").initial().expect("start").canonicalized()
    }

    /// THE PLATFORMS ARE ONE JOINT FIELD (`shape::JOINT`): room (6,0)'s ten
    /// platforms' `x`, `last`, `spd.x` and `rem.x`, its first member keyed,
    /// every other platform cell an ordinary field; room (2,1)'s one
    /// platform's four likewise, and a room without one has none. In real
    /// play (`--loading-jank 2`: the first platform trails the other nine by
    /// one update, plans/correctness.md C15), the start and four steps of
    /// one shape key, each its own tuple where the platforms moved, and
    /// decode to themselves.
    #[test]
    fn the_platforms_are_one_joint_field() {
        use celeste_engine::exact::KeySpace;
        use celeste_engine::shape::{KeyRole, Layout};
        let s = Settings { room: (6, 0), split_frame: true, loading_jank: Some(2), ..Default::default() };
        let mut engine = crate::engines::reference::ReferenceEngine::<Fixed>::new(&s).expect("engine");
        let mut rows = vec![engine.initial().expect("start").canonicalized()];
        for _ in 0..4 {
            let next = engine.step_one(rows.last().expect("a step"), 0).expect("a step").canonicalized();
            rows.push(next);
        }
        let start = &rows[0];
        let platforms = start.objects_of_type(celeste_names::global("platform"));
        assert_eq!(platforms.len(), 10, "room (6,0)'s platforms");
        let field = |o: u32, path: &[&str]| {
            let mut c = start.obj_field_cell(o, celeste_names::field(path[0])).expect("a platform field");
            for f in &path[1..] {
                let celeste_engine::runtime2::Col::U(celeste_engine::runtime2::AV::Ptr(t)) = start.cols[c as usize] else { panic!("`{}` is no table", path[0]) };
                c = start.obj_field_cell(t, celeste_names::field(f)).expect("a sub-field");
            }
            c
        };
        let mut want: Vec<u32> = platforms.iter().flat_map(|&o| [field(o, &["x"]), field(o, &["last"]), field(o, &["spd", "x"]), field(o, &["rem", "x"])]).collect();
        want.sort_unstable();
        let layout = Layout::of(start);
        assert_eq!(layout.joint(), want, "the ten platforms' x, last, spd.x and rem.x");
        assert_eq!(layout.role(want[0]), KeyRole::Joint(0));
        assert!(layout.keyed().contains(&want[0]) && !want[1..].iter().any(|c| layout.keyed().contains(c)), "the joint field goes by its first member");
        let y = field(platforms[3], &["y"]);
        assert_eq!(layout.role(y), KeyRole::Value, "a platform's y is an ordinary field");
        assert_eq!(Layout::of(&start_of(&Settings { room: (2, 1), ..Default::default() })).joint().len(), 4, "one platform: its four cells");
        assert!(Layout::of(&start_of(&Settings::default())).joint().is_empty(), "room (1,0): no platform");
        let refs: Vec<&_> = rows.iter().collect();
        assert!([2, 4].iter().all(|&i| rows[i].shape_hash() == start.shape_hash()), "a frame in, the start's shape (a split frame's steps alternate)");
        let mut visited = VisitedSet::new();
        seed(&mut visited, &rows, Hull::full(), &s).expect("the five keyed, each decoding to itself");
        let keys: Vec<_> = refs.iter().map(|r| (r.shape_hash(), visited.keys.lookup_keys(r)[0].expect("keyed"))).collect();
        let tuples = visited.keys.shape(start.shape_hash()).and_then(|k| k.joint()).expect("the joint field").len();
        assert_eq!(tuples, 3, "the platforms moved each frame: three tuples");
        assert_eq!(keys.iter().collect::<std::collections::BTreeSet<_>>().len(), 5, "five states, five keys");
        let mut alone = KeySpace::<Fixed>::new();
        alone.absorb(&refs);
        assert_eq!(alone.shape(start.shape_hash()).and_then(|k| k.joint()).map(|j| j.len()), Some(tuples));
    }

    /// A WIN IS DECIDED ON EVERY CELL IT READS, where a shape's rows differ
    /// in it too: in the room and out of it (room (6,2) any%, step 73), out of
    /// it with the berry and without it (100%; the cart's `got_fruit` grows
    /// as it is taken, so its rows have other shapes: made up here).
    /// `layer_wins`, which decodes those cells alone, decides as `seed` does
    /// on the whole rows, in a shape's first chunk (compared with a full
    /// decode) and after it.
    #[test]
    fn a_win_is_decided_where_a_shapes_rows_differ() {
        use crate::settings::Category;
        use celeste_engine::runtime2::{Col, AV};
        use celeste_engine::shape::{Anchors, Cell, Shape};
        // Rows (out of the room, the berry taken), each in a region of its own.
        let cases: [(Category, &[(bool, bool)]); 5] = [
            (Category::Any, &[(false, false), (true, false)]),
            (Category::Any, &[(true, false), (false, false)]),
            (Category::Hundred, &[(true, false), (true, true)]),
            (Category::Hundred, &[(true, true), (true, false)]),
            (Category::Hundred, &[(false, false), (false, true), (true, false), (true, true)]),
        ];
        for (category, rows) in cases {
            let s = Settings { room: (0, 0), category, ..Default::default() };
            let mut start = start_of(&s);
            // `got_fruit = {false}`, the room's berry its one item.
            let (list, mut cells) = (start.global_target(celeste_names::global("got_fruit")).expect("a list"), start.cells().to_vec());
            let berry_cell = cells.len();
            cells[list as usize] = Cell::Arr(Box::new([berry_cell as u32]));
            cells.push(Cell::Val);
            start.cols.push(Col::U(AV::Bool(false)));
            start.shape = Shape::intern(cells, start.shape.globals().to_vec());
            let pos = Anchors::of(&start).pos().expect("the spawning player");
            let [rx, ry] = Anchors::room_of(&start).expect("the room");
            let blocks: Vec<_> = rows
                .iter()
                .enumerate()
                .map(|(i, &(out, berry))| {
                    let mut b = start.clone_block();
                    let num = |v: i16| Col::U(AV::Num(Fixed::from_i16(v)));
                    let (x, y) = if out { s.win_room() } else { s.room };
                    (b.cols[rx as usize], b.cols[ry as usize]) = (num(x), num(y));
                    b.cols[pos.0 as usize] = num(32 * i as i16);
                    b.cols[berry_cell] = Col::U(AV::Bool(berry));
                    b
                })
                .collect();
            let what = format!("{category:?} {rows:?}");
            let mut visited = VisitedSet::new();
            let wave = seed(&mut visited, &blocks, Hull::full(), &s).unwrap_or_else(|e| panic!("{what}: {e:#}"));
            let next = &wave.frontier.new;
            assert_eq!((visited.shapes().len(), next.set.tables().len()), (1, rows.len()), "{what}: one shape, a region a row");
            assert_eq!(wave.wins.len(), 1, "{what}: one row wins");
            assert_eq!(layer_wins(&visited, next, 0, &s, None).unwrap_or_else(|e| panic!("{what}: {e:#}")), wave.wins, "{what}");
        }
    }
}
