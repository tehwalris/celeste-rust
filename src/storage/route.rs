//! THE ROUTES (a target's shape and region slot) and the REGION PHASE
//! (plans/architecture.md "The forward: hulls and storage"): a JOB
//! (`run_route`) merges one route's chunks of one slice - every push, the
//! re-pushes' too, into its TOUCHED table (order-free: `HullAcc`), its
//! bundles into a SEGMENT of the edge file (one key's from two units stay
//! two). At the frame's end the touched states are sealed: NEW, GROWN, or
//! nothing.

use crate::search::hull::{AccOf, HullOf};
use anyhow::{ensure, Result};
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::RwLock;

use super::bundle::{self, Ub};
use super::edges::{SegEncoder, Segment};
use super::set::{PackedTable, PlainTable};
use super::visited::{Key, StateInfo, VisitedSet};
use super::Sk;
use crate::search::rem::Rem;
use celeste_engine::exact::is_provisional;

/// Items a chunk of an `Arena` holds (a power of two).
const CHUNK_BITS: u32 = 10;
const CHUNK: usize = 1 << CHUNK_BITS;

/// RUNS of items in chunks that never move as it grows (a Vec growing by an
/// eighth copied a frame's touched tables ~8 times over: 8 GB a frame of
/// room (3,0)); a run lies in one chunk, named by its first item's place.
/// The first chunk grows from a few items: most routes touch little.
pub(crate) struct Arena<T> {
    chunks: Vec<Vec<T>>,
}

impl<T> Default for Arena<T> {
    fn default() -> Self {
        Arena { chunks: Vec::new() }
    }
}

impl<T: Copy> Arena<T> {
    /// A new run of `n` (at most `CHUNK`) items `x`; its place.
    #[inline]
    fn run(&mut self, n: usize, x: T) -> u32 {
        if self.chunks.last().is_none_or(|c| c.len() + n > CHUNK) {
            let cap = if self.chunks.is_empty() { n.max(16) } else { CHUNK };
            self.chunks.push(Vec::with_capacity(cap));
        }
        let c = self.chunks.len() - 1;
        let at = self.chunks[c].len();
        self.chunks[c].resize(at + n, x);
        u32::try_from(c << CHUNK_BITS | at).expect("a touched table past u32 places")
    }

    #[inline]
    pub(crate) fn at(&self, i: u32) -> &T {
        &self.chunks[i as usize >> CHUNK_BITS][i as usize & (CHUNK - 1)]
    }

    #[inline]
    fn at_mut(&mut self, i: u32) -> &mut T {
        &mut self.chunks[i as usize >> CHUNK_BITS][i as usize & (CHUNK - 1)]
    }

    /// The run of `n` items at place `i`.
    #[inline]
    fn slice(&self, i: u32, n: usize) -> &[T] {
        let o = i as usize & (CHUNK - 1);
        &self.chunks[i as usize >> CHUNK_BITS][o..o + n]
    }

    #[inline]
    fn slice_mut(&mut self, i: u32, n: usize) -> &mut [T] {
        let o = i as usize & (CHUNK - 1);
        &mut self.chunks[i as usize >> CHUNK_BITS][o..o + n]
    }
}

/// A route's TOUCHED states this frame: per key (open addressing in
/// `index`, at most 3/4 full) its cells and the RUN of their hulls in
/// `slots`, by cell (a new run when the key gains a cell; compacted once the
/// dead pass half the live): ~30 B a state.
pub(crate) struct Touched<N: Rem> {
    index: Vec<u32>,
    /// By place (runs of one: no gaps).
    keys: Arena<TouchedKey>,
    n: usize,
    slots: Arena<AccOf<N>>,
    states: usize,
    dead: usize,
}

impl<N: Rem> Default for Touched<N> {
    fn default() -> Self {
        Touched { index: Vec::new(), keys: Arena::default(), n: 0, slots: Arena::default(), states: 0, dead: 0 }
    }
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct TouchedKey {
    pub(crate) key: Key,
    pub(crate) cells: u64,
    pub(crate) start: u32,
}

#[inline]
fn key_hash(k: Key) -> u64 {
    celeste_engine::runtime2::mix64(k.0.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ k.1)
}

impl<N: Rem> Touched<N> {
    /// Key `key`'s place in `keys`, made (no cell yet) if absent.
    #[inline]
    fn place(&mut self, key: Key) -> u32 {
        if (self.n + 1) * 4 > self.index.len() * 3 {
            let cap = ((self.n + 1) * 2).next_power_of_two().max(64);
            self.index.clear();
            self.index.resize(cap, 0);
            let m = cap - 1;
            for e in 0..self.n as u32 {
                let mut i = key_hash(self.keys.at(e).key) as usize & m;
                while self.index[i] != 0 {
                    i = (i + 1) & m;
                }
                self.index[i] = e + 1;
            }
        }
        let m = self.index.len() - 1;
        let mut i = key_hash(key) as usize & m;
        loop {
            match self.index[i] {
                0 => {
                    let e = self.keys.run(1, TouchedKey { key, cells: 0, start: 0 });
                    self.n += 1;
                    self.index[i] = e + 1;
                    return e;
                }
                s if self.keys.at(s - 1).key == key => return s - 1,
                _ => i = (i + 1) & m,
            }
        }
    }

    /// Merge `cells` (a chunk's pushes of one target, by cell) into key `key`'s.
    #[inline]
    pub(crate) fn push(&mut self, key: Key, cells: &[(u32, u8, AccOf<N>)]) {
        let e = self.place(key);
        let TouchedKey { cells: mask, start, .. } = *self.keys.at(e);
        let add = cells.iter().fold(0u64, |m, x| m | 1u64 << x.1);
        let rank = |m: u64, c: u32| (m & ((1u64 << c) - 1)).count_ones();
        if add & !mask == 0 {
            let run = self.slots.slice_mut(start, mask.count_ones() as usize);
            for &(_, c, ref a) in cells {
                run[rank(mask, c as u32) as usize].merge(a);
            }
            return;
        }
        // A new run: the old one's hulls, the new cells' merged in.
        let next = mask | add;
        let at = self.slots.run(next.count_ones() as usize, AccOf::<N>::default());
        for (i, c) in super::layer::bits(mask).enumerate() {
            *self.slots.at_mut(at + rank(next, c)) = *self.slots.at(start + i as u32);
        }
        let run = self.slots.slice_mut(at, next.count_ones() as usize);
        for &(_, c, ref a) in cells {
            run[rank(next, c as u32) as usize].merge(a);
        }
        self.states += (add & !mask).count_ones() as usize;
        self.dead += mask.count_ones() as usize;
        let k = self.keys.at_mut(e);
        (k.cells, k.start) = (next, at);
        if self.dead > 4096 && self.dead * 2 > self.states {
            self.compact();
        }
    }

    /// The live runs, key by key, in new slots.
    fn compact(&mut self) {
        let mut slots = Arena::default();
        for e in 0..self.n as u32 {
            let k = self.keys.at_mut(e);
            let n = k.cells.count_ones() as usize;
            let a = slots.run(n, AccOf::<N>::default());
            slots.slice_mut(a, n).copy_from_slice(self.slots.slice(k.start, n));
            k.start = a;
        }
        self.slots = slots;
        self.dead = 0;
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.n == 0
    }

    /// States pushed into.
    pub(crate) fn len(&self) -> usize {
        self.states
    }

    /// The keys, each `key(k)` (made final: distinct keys stay distinct),
    /// sorted, and the hulls (each key's run by cell).
    pub(crate) fn into_sorted(self, key: impl Fn(Key) -> Result<Key>) -> Result<(Vec<TouchedKey>, Arena<AccOf<N>>)> {
        let mut keys: Vec<TouchedKey> = Vec::with_capacity(self.n);
        for c in self.keys.chunks {
            keys.extend(c);
        }
        for k in &mut keys {
            k.key = key(k.key)?;
        }
        keys.sort_unstable_by_key(|k| k.key);
        ensure!(keys.windows(2).all(|w| w[0].key != w[1].key), "two touched keys made one final key");
        Ok((keys, self.slots))
    }
}

/// The wave's routes: (shape, region slot) -> a dense id, made as the units
/// emit (read-mostly: a worker caches its own).
#[derive(Default)]
pub(crate) struct Routes {
    map: RwLock<FxHashMap<(u64, u32), u32>>,
    list: RwLock<Vec<(u64, u32)>>,
}

impl Routes {
    pub(crate) fn id(&self, shape: u64, slot: u32) -> u32 {
        if let Some(&r) = self.map.read().expect("routes").get(&(shape, slot)) {
            return r;
        }
        let mut m = self.map.write().expect("routes");
        if let Some(&r) = m.get(&(shape, slot)) {
            return r;
        }
        let mut l = self.list.write().expect("routes");
        let r = l.len() as u32;
        l.push((shape, slot));
        m.insert((shape, slot), r);
        r
    }

    /// Every route's (shape, slot), by id.
    pub(crate) fn list(&self) -> Vec<(u64, u32)> {
        self.list.read().expect("routes").clone()
    }
}

/// A unit's bundles of one route: its TARGETS (key, cells), PUSHES (target,
/// cell, hull), the unit's sources (shared), the bundles naming both by
/// index, the source regions their edges leave.
pub(crate) struct Chunk<N: Rem> {
    pub(crate) route: u32,
    pub(crate) unit: u32,
    pub(crate) worker: u32,
    pub(crate) targets: Vec<(Key, u64)>,
    pub(crate) pushes: Vec<(u32, u8, AccOf<N>)>,
    pub(crate) sources: std::sync::Arc<[(u32, Key)]>,
    pub(crate) bundles: Vec<Ub>,
    pub(crate) src_regions: Vec<u32>,
}

pub(crate) struct RouteState<N: Rem> {
    pub(crate) shape: u64,
    pub(crate) slot: u32,
    /// The visited set's region, once the shape is numbered.
    pub(crate) region: Option<u32>,
    pub(crate) touched: Touched<N>,
    /// The provisional keys pushed into or named by its bundles (a target
    /// nothing was pushed into still has its edges).
    pub(crate) prov_keys: FxHashSet<Key>,
    /// The bundles that WAIT for the frame's end (a provisional target), per
    /// job (slice) a segment, re-encoded with the final keys (`reencode`).
    /// Compressed: a frame can hold ~100M.
    pub(crate) prov: Vec<(u32, Segment)>,
    /// Its segments by (kind (0: a job's, 1: waited, made final), slice):
    /// jobs run out of slice order; the edge file sorts them by this.
    pub(crate) segs: Vec<((u8, u32), Segment)>,
    /// The source regions its edges leave.
    pub(crate) sources: FxHashSet<u32>,
    /// Edge pushes merged.
    pub(crate) pushes: u64,
}

impl<N: Rem> RouteState<N> {
    pub(crate) fn new(shape: u64, slot: u32, region: Option<u32>) -> Self {
        RouteState { shape, slot, region, touched: Touched::default(), prov_keys: FxHashSet::default(), prov: Vec::new(), segs: Vec::new(), sources: FxHashSet::default(), pushes: 0 }
    }

    /// Does the frame's end owe it anything: states pushed into, or edges?
    pub(crate) fn is_used(&self) -> bool {
        !self.touched.is_empty() || !self.segs.is_empty() || !self.prov.is_empty()
    }
}

pub(crate) struct RegionCtx<'a> {
    pub(crate) record: bool,
    /// Per worker, its local transfer ids' global ones.
    pub(crate) remaps: &'a [Vec<u32>],
    /// Ids from here on are a worker's local ones (the frame's new
    /// transfers: `remaps` names their global ids, final at the gather).
    pub(crate) new_xfers: u32,
    pub(crate) spool: Option<&'a super::scratch::Scratch>,
}

/// A unit's BUNDLES as its slices' emissions come, by ROUTE (one's may come
/// in parts); `drain` ORs each route's together, in tables of its size: one
/// table over the unit (~200k bundles on room (3,0), 9 MB) missed the caches
/// at every bundle.
#[derive(Default)]
pub(crate) struct UnitBundles {
    /// The routes met (the first `n`), each with its bundles (the buffers
    /// kept from unit to unit); a route's place by its id (`MAX`: none).
    routes: Vec<(u32, Vec<Met>)>,
    n: usize,
    slot_of: Vec<u32>,
    /// `drain`'s: a route's targets by key, its bundles.
    by_key: Index,
    by_bundle: Index,
}

/// A bundle, or a part of one, as it comes.
#[derive(Clone, Copy)]
struct Met {
    t_key: Key,
    mask: u64,
    s: u32,
    x: u32,
    o: u32,
}

/// Bundles a route's buffer keeps room for between units.
const MET_KEEP: usize = 1 << 14;

/// Open addressing over a list (at most half full): per slot a place in the
/// list + 1 (0: empty).
#[derive(Default)]
struct Index(Vec<u32>);

impl Index {
    /// Empty, for a list of at most `n`.
    fn reset(&mut self, n: usize) {
        self.0.clear();
        self.0.resize((2 * n).next_power_of_two().max(2), 0);
    }

    /// The place of what hashes to `h` and `is` so in the list; `n` (its
    /// length, the place it is now taken to be at) if none does.
    #[inline]
    fn place(&mut self, h: u64, n: u32, is: impl Fn(u32) -> bool) -> u32 {
        let m = self.0.len() - 1;
        let mut i = (h >> (64 - self.0.len().trailing_zeros())) as usize;
        loop {
            match self.0[i] {
                0 => {
                    self.0[i] = n + 1;
                    return n;
                }
                e if is(e - 1) => return e - 1,
                _ => i = (i + 1) & m,
            }
        }
    }
}

impl UnitBundles {
    pub(crate) fn clear(&mut self) {
        for (route, met) in &mut self.routes[..self.n] {
            self.slot_of[*route as usize] = u32::MAX;
            met.clear();
            if met.capacity() > MET_KEEP {
                *met = Vec::new();
            }
        }
        self.n = 0;
    }

    /// Bundle `(route, t_key; s, x, o)` reaches the cells `mask`.
    #[inline]
    pub(crate) fn insert(&mut self, route: u32, t_key: Key, s: u32, x: u32, o: u32, mask: u64) {
        let slot = match self.slot_of.get(route as usize) {
            Some(&k) if k != u32::MAX => k,
            _ => self.add_route(route),
        };
        self.routes[slot as usize].1.push(Met { t_key, mask, s, x, o });
    }

    #[cold]
    fn add_route(&mut self, route: u32) -> u32 {
        let r = route as usize;
        self.slot_of.resize(self.slot_of.len().max(r + 1), u32::MAX);
        if self.routes.len() == self.n {
            self.routes.push((0, Vec::new()));
        }
        self.routes[self.n].0 = route;
        self.slot_of[r] = self.n as u32;
        self.n += 1;
        self.slot_of[r]
    }

    /// The bundles as `(route, targets, bundles)`, targets named by index,
    /// the cells `drop(route, key, cell)` says cleared first (refused
    /// targets; a bundle left without cells goes).
    #[allow(clippy::type_complexity)]
    pub(crate) fn drain(&mut self, drop: Option<&dyn Fn(u32, Key, u32) -> bool>) -> Vec<(u32, Vec<(Key, u64)>, Vec<Ub>)> {
        let mut out: Vec<(u32, Vec<(Key, u64)>, Vec<Ub>)> = Vec::with_capacity(self.n);
        for (route, met) in &self.routes[..self.n] {
            let (mut targets, mut bundles): (Vec<(Key, u64)>, Vec<Ub>) = (Vec::new(), Vec::with_capacity(met.len()));
            self.by_key.reset(met.len());
            self.by_bundle.reset(met.len());
            for &Met { t_key, mut mask, s, x, o } in met {
                if let Some(drop) = drop {
                    mask = super::layer::bits(mask).filter(|&c| !drop(*route, t_key, c)).fold(0, |m, c| m | 1u64 << c);
                    if mask == 0 {
                        continue;
                    }
                }
                let t = self.by_key.place((t_key.1 ^ t_key.0.rotate_left(32)).wrapping_mul(0x9e37_79b9_7f4a_7c15), targets.len() as u32, |t| targets[t as usize].0 == t_key);
                if t as usize == targets.len() {
                    targets.push((t_key, 0));
                }
                targets[t as usize].1 |= mask;
                let h = ((t as u64) << 32 | s as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ ((x as u64) << 32 | o as u64).wrapping_mul(0xc2b2_ae3d_27d4_eb4f);
                let b = self.by_bundle.place(h, bundles.len() as u32, |b| {
                    let b = &bundles[b as usize];
                    (b.t, b.s, b.x, b.o) == (t, s, x, o)
                });
                match bundles.get_mut(b as usize) {
                    Some(b) => b.mask |= mask,
                    None => bundles.push(Ub { t, s, x, o, mask }),
                }
            }
            if !bundles.is_empty() {
                out.push((*route, targets, bundles));
            }
        }
        self.clear();
        out
    }
}

/// THE REGION PHASE of one route over one slice's `chunks`: the pushes into
/// its touched states; with `cx.record`, the slice's segment (some bundles
/// wait: `RouteState::prov`).
#[inline(never)]
pub(crate) fn run_route<N: Rem>(st: &mut RouteState<N>, slice: u32, chunks: &[&Chunk<N>], cx: &RegionCtx, enc: &mut SegEncoder) -> Result<()> {
    let mut waits = false;
    for c in chunks {
        for run in c.pushes.chunk_by(|a, b| a.0 == b.0) {
            let key = c.targets[run[0].0 as usize].0;
            if is_provisional(key) {
                st.prov_keys.insert(key);
            }
            st.touched.push(key, run);
        }
        st.pushes += c.pushes.len() as u64;
        if !cx.record {
            continue;
        }
        st.sources.extend(c.src_regions.iter().copied());
        for &(key, _) in c.targets.iter().filter(|t| is_provisional(t.0)) {
            st.prov_keys.insert(key);
            waits = true;
        }
    }
    if !cx.record {
        return Ok(());
    }
    let parts: Vec<bundle::Part> = chunks
        .iter()
        .filter(|c| !c.bundles.is_empty())
        .map(|c| bundle::Part { targets: &c.targets, sources: &c.sources, bundles: &c.bundles, new_x: cx.new_xfers, x_ids: cx.remaps.get(c.worker as usize).map_or(&[], |m| m.as_slice()) })
        .collect();
    if let Some(mut seg) = Segment::encode(st.region.unwrap_or(u32::MAX), &parts, |k| !is_provisional(k), enc)? {
        seg.bytes = seg.bytes.spill(cx.spool)?;
        st.segs.push(((0, slice), seg));
    }
    if waits {
        st.prov.extend(Segment::encode(u32::MAX, &parts, is_provisional, enc)?.map(|seg| (slice, seg)));
    }
    enc.bound();
    Ok(())
}

/// A route's frame end: its NEW states (by key) with their hulls in the
/// table's order, and the states whose hull GREW.
pub(crate) struct Sealed<N: Rem> {
    pub(crate) region: u32,
    pub(crate) table: PlainTable,
    pub(crate) hulls: Vec<HullOf<N>>,
    pub(crate) grown: Vec<super::wave::Old<N>>,
    /// Times to sort, compare (summed), make the table.
    pub(crate) t: [std::time::Duration; 3],
    /// The bundles that waited (their segments, bundles: `reencode`).
    pub(crate) waited: (usize, u64),
}

/// A route's FRAME END, first step (its shape numbered: `region`): keys made
/// final (`finals`), the touched keys sorted; then `seal_part` and `sealed`.
pub(crate) fn seal_sort<N: Rem>(st: &mut RouteState<N>, region: u32, finals: &FxHashMap<Key, Key>) -> Result<Touch<N>> {
    st.region = Some(region);
    for seg in &mut st.segs {
        seg.1.region = region;
    }
    let final_key = |k: Key| if is_provisional(k) { finals.get(&k).copied().ok_or_else(|| anyhow::anyhow!("a provisional key without its final key")) } else { Ok(k) };
    let t = std::time::Instant::now();
    let (touched, accs) = std::mem::take(&mut st.touched).into_sorted(final_key)?;
    let waited = (st.prov.len(), st.prov.iter().map(|x| x.1.bundles as u64).sum());
    Ok(Touch { region, touched, accs, waited, t_sort: t.elapsed() })
}

pub(crate) struct Touch<N: Rem> {
    pub(crate) region: u32,
    pub(crate) touched: Vec<TouchedKey>,
    pub(crate) accs: Arena<AccOf<N>>,
    waited: (usize, u64),
    t_sort: std::time::Duration,
}

/// Touched keys a seal part takes.
pub(crate) const SEAL_PART: usize = 1 << 15;

/// A `seal_part`: its new states (keys, cells, hulls), grown.
pub(crate) struct SealPart<N: Rem> {
    keys: Vec<Key>,
    masks: Vec<u64>,
    hulls: Vec<HullOf<N>>,
    grown: Vec<super::wave::Old<N>>,
    t: std::time::Duration,
}

/// The touched keys `part` COMPARED with the visited set's region (a
/// `Cursor`, each block decoded once): a state it lacks NEW, a hull grown GREW.
pub(crate) fn seal_part<N: Rem>(touch: &Touch<N>, part: std::ops::Range<usize>, visited: &VisitedSet<N>) -> Result<SealPart<N>> {
    let t = std::time::Instant::now();
    let (region, accs) = (touch.region, &touch.accs);
    let (mut keys, mut masks, mut hulls): (Vec<Key>, Vec<u64>, Vec<HullOf<N>>) = (Vec::new(), Vec::new(), Vec::new());
    let mut grown: Vec<super::wave::Old<N>> = Vec::new();
    let mut cursor = visited.table(region).map(PackedTable::cursor::<N>);
    for &TouchedKey { key, cells, start } in &touch.touched[part] {
        let entry = match cursor.as_mut() {
            Some(c) => c.seek(key)?,
            None => None,
        };
        let held = entry.as_ref().map_or(0, |e| e.mask);
        let fresh = cells & !held;
        if fresh != 0 {
            keys.push(key);
            masks.push(fresh);
        }
        for (i, c) in super::layer::bits(cells).enumerate() {
            let acc = *accs.at(start + i as u32);
            if held >> c & 1 == 0 {
                hulls.push(acc.hull().ok_or_else(|| anyhow::anyhow!("r{region}: a touched state pushed nothing"))?);
                continue;
            }
            // No hull stored: it is FULL, and grows no more.
            let Some(StateInfo { hull, layer }) = entry.as_ref().and_then(|e| e.info(c)) else { continue };
            let mut a = acc;
            a.add_hull(&hull);
            let h = a.hull().expect("a hull holds points");
            if h != hull {
                grown.push(super::wave::Old { sk: Sk { region, key, local: c as u8 }, layer, hull: h, was: hull });
            }
        }
    }
    Ok(SealPart { keys, masks, hulls, grown, t: t.elapsed() })
}

/// A route's SEALED states from its parts (in order): the new ones by key
/// (canonical).
pub(crate) fn sealed<N: Rem>(touch: Touch<N>, parts: Vec<SealPart<N>>) -> Result<Sealed<N>> {
    let t = std::time::Instant::now();
    let n = |f: fn(&SealPart<N>) -> usize| parts.iter().map(f).sum::<usize>();
    let (mut keys, mut masks, mut hulls, mut grown) = (Vec::with_capacity(n(|p| p.keys.len())), Vec::with_capacity(n(|p| p.keys.len())), Vec::with_capacity(n(|p| p.hulls.len())), Vec::with_capacity(n(|p| p.grown.len())));
    let mut t_compare = std::time::Duration::ZERO;
    for p in parts {
        keys.extend(p.keys);
        masks.extend(p.masks);
        hulls.extend(p.hulls);
        grown.extend(p.grown);
        t_compare += p.t;
    }
    let table = PlainTable::from_sorted(&keys, &masks)?;
    Ok(Sealed { region: touch.region, table, hulls, grown, t: [touch.t_sort, t_compare, t.elapsed()], waited: touch.waited })
}

/// A WAITED segment re-encoded for `region` with final keys.
pub(crate) fn reencode(seg: &Segment, region: u32, finals: &FxHashMap<Key, Key>) -> Result<Segment> {
    let (mut dz, mut raw) = (zstd::bulk::Decompressor::new()?, Vec::new());
    let super::scratch::Body::Mem(bytes) = &seg.bytes else { anyhow::bail!("a waiting segment spooled") };
    super::file::decompress(bytes, seg.raw as usize, &mut dz, &mut raw)?;
    let blk = bundle::Block::open(&raw)?;
    let final_key = |k: &Key| finals.get(k).map(|&k| (k, 0)).ok_or_else(|| anyhow::anyhow!("a provisional target key without its final key"));
    let targets = blk.t_keys.iter().map(final_key).collect::<Result<Vec<_>>>()?;
    let mut bundles: Vec<Ub> = Vec::with_capacity(blk.records_len());
    blk.records(|r| bundles.push(*r));
    let part = bundle::Part { targets: &targets, sources: &blk.sources, bundles: &bundles, new_x: u32::MAX, x_ids: &[] };
    let again = Segment::encode(region, &[part], |_| true, &mut SegEncoder::default())?;
    again.filter(|a| a.bundles == seg.bundles).ok_or_else(|| anyhow::anyhow!("a waiting segment of {} bundles not made again whole", seg.bundles))
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;

    /// The touched table merges what is pushed into each state, whatever
    /// the order: against a map of states, runs moved, compacted and spread
    /// over chunks, its keys sorted at the end.
    #[test]
    fn touched_states_merge_as_pushed() {
        let mut v = 3u64;
        let mut next = || crate::testutil::lcg(&mut v) >> 11;
        let mut touched = Touched::<Fixed>::default();
        let mut want: std::collections::BTreeMap<(Key, u8), AccOf<Fixed>> = Default::default();
        for _ in 0..40_000 {
            let key: Key = (next() % 3, next() % 1500);
            let cells: std::collections::BTreeMap<u8, AccOf<Fixed>> = (0..1 + next() % 4)
                .map(|_| {
                    let mut a = AccOf::<Fixed>::default();
                    a.add_hull(&crate::search::hull::Hull::from_bytes(&(next() & 0x7fff_7fff_7fff_7fff).to_le_bytes()));
                    ((next() % 64) as u8, a)
                })
                .collect();
            let cells: Vec<(u32, u8, AccOf<Fixed>)> = cells.into_iter().map(|(c, a)| (0, c, a)).collect();
            touched.push(key, &cells);
            for (_, c, a) in cells {
                want.entry((key, c)).or_default().merge(&a);
            }
        }
        assert_eq!(touched.len(), want.len());
        // Keys made final: a permutation that keeps them distinct.
        let (keys, accs) = touched.into_sorted(|k| Ok((k.1, k.0))).unwrap();
        let got: Vec<((Key, u8), AccOf<Fixed>)> = keys
            .iter()
            .flat_map(|k| super::super::layer::bits(k.cells).enumerate().map(|(i, c)| ((k.key, c as u8), *accs.at(k.start + i as u32))))
            .collect();
        let want: Vec<((Key, u8), AccOf<Fixed>)> = want.into_iter().map(|((k, c), a)| (((k.1, k.0), c), a)).collect::<std::collections::BTreeMap<_, _>>().into_iter().collect();
        assert_eq!(got, want);
    }
}
