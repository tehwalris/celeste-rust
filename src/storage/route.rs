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

use super::bundle::{self, Bundle};
use super::edges::Segment;
use super::set::{PackedTable, PlainTable};
use super::visited::{Key, StateInfo, VisitedSet};
use super::Sk;
use crate::search::rem::Rem;
use celeste_engine::exact::is_provisional;

/// `JobScratch::e_of`'s mark of a provisional target.
const PROV: u32 = u32::MAX;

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

    /// Merge `cells` (`(cell, hull)`, ascending) into key `key`'s.
    #[inline]
    pub(crate) fn push(&mut self, key: Key, cells: &[(u8, AccOf<N>)]) {
        let e = self.place(key);
        let TouchedKey { cells: mask, start, .. } = *self.keys.at(e);
        let add = cells.iter().fold(0u64, |m, x| m | 1u64 << x.0);
        let rank = |m: u64, c: u32| (m & ((1u64 << c) - 1)).count_ones();
        if add & !mask == 0 {
            let run = self.slots.slice_mut(start, mask.count_ones() as usize);
            for &(c, ref a) in cells {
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
        for &(c, ref a) in cells {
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

/// A unit bundle (24 B): its target's and source's index in its chunk, its
/// transfer (the worker's local id), offset and target cells.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Ub {
    pub(crate) t: u32,
    pub(crate) s: u32,
    pub(crate) x: u32,
    pub(crate) o: u32,
    pub(crate) mask: u64,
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
    pub(crate) frame: u32,
    pub(crate) record: bool,
    /// Per worker, its local transfer ids' global ones.
    pub(crate) remaps: &'a [Vec<u32>],
    /// Ids from here on are a worker's local ones (the frame's new
    /// transfers: `remaps` names their global ids, final at the gather).
    pub(crate) new_xfers: u32,
    pub(crate) spool: Option<&'a super::scratch::Scratch>,
}

/// A unit's BUNDLES, ORed IN PLACE as the emissions come: one table over
/// the unit, an entry a (route, target key, source, transfer, offset), open
/// addressing at most half full; `drain` groups them by route and target.
#[derive(Default)]
pub(crate) struct UnitBundles {
    /// Per slot its entry + 1 (0: empty); a power of two.
    index: Vec<u32>,
    entries: Vec<UnitEntry>,
    /// `drain`'s: the entries by route, a route's place by its id (`MAX`:
    /// none), a route's targets by key.
    order: Vec<u32>,
    slot_of: Vec<u32>,
    t_idx: rustc_hash2::FxHashMap<Key, u32>,
}

/// A unit bundle in its table: its route and target key; the source,
/// transfer, offset and cells (`t` unset).
#[derive(Clone, Copy)]
struct UnitEntry {
    t_key: Key,
    route: u32,
    b: Ub,
}

/// Slots `UnitBundles` keeps between units: a bigger index is made anew.
const INDEX_KEEP: usize = 1 << 20;

#[inline]
fn ub_hash(route: u32, t_key: Key, s: u32, x: u32, o: u32) -> u64 {
    let h = t_key.1.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ t_key.0.wrapping_mul(0xc2b2_ae3d_27d4_eb4f) ^ ((route as u64) << 32 | s as u64).wrapping_mul(0x1656_67b1_9e37_79f9) ^ ((x as u64) << 32 | o as u64).wrapping_mul(0x85eb_ca77_c2b2_ae63);
    celeste_engine::runtime2::mix64(h)
}

impl UnitBundles {
    pub(crate) fn clear(&mut self) {
        if self.entries.is_empty() {
            return;
        }
        if self.index.len() > INDEX_KEEP {
            self.index = Vec::new();
        } else {
            self.index.fill(0);
        }
        self.entries.clear();
    }

    /// The index doubled (or made), every entry placed again.
    #[cold]
    fn grow(&mut self) {
        let cap = (self.index.len() * 2).max(1 << 12);
        self.index.clear();
        self.index.resize(cap, 0);
        let m = cap - 1;
        for (e, x) in self.entries.iter().enumerate() {
            let mut i = ub_hash(x.route, x.t_key, x.b.s, x.b.x, x.b.o) as usize & m;
            while self.index[i] != 0 {
                i = (i + 1) & m;
            }
            self.index[i] = e as u32 + 1;
        }
    }

    /// OR `bit` into bundle `(route, t_key; s, x, o)`.
    #[inline]
    pub(crate) fn insert(&mut self, route: u32, t_key: Key, s: u32, x: u32, o: u32, bit: u64) {
        if (self.entries.len() + 1) * 2 > self.index.len() {
            self.grow();
        }
        let m = self.index.len() - 1;
        let mut i = ub_hash(route, t_key, s, x, o) as usize & m;
        loop {
            match self.index[i] {
                0 => {
                    self.entries.push(UnitEntry { t_key, route, b: Ub { t: 0, s, x, o, mask: bit } });
                    self.index[i] = self.entries.len() as u32;
                    return;
                }
                e => {
                    let g = &mut self.entries[e as usize - 1];
                    if g.t_key == t_key && g.route == route && g.b.s == s && g.b.x == x && g.b.o == o {
                        g.b.mask |= bit;
                        return;
                    }
                }
            }
            i = (i + 1) & m;
        }
    }

    /// The bundles as `(route, targets, bundles)`, by route, targets named
    /// by index, the cells `drop(route, key, cell)` says cleared first
    /// (refused targets; a bundle left without cells goes).
    #[allow(clippy::type_complexity)]
    pub(crate) fn drain(&mut self, drop: Option<&dyn Fn(u32, Key, u32) -> bool>) -> Vec<(u32, Vec<(Key, u64)>, Vec<Ub>)> {
        // The entries by route, each route's in the order first met.
        let mut routes: Vec<(u32, u32)> = Vec::new();
        for x in &self.entries {
            let r = x.route as usize;
            if self.slot_of.len() <= r {
                self.slot_of.resize(r + 1, u32::MAX);
            }
            if self.slot_of[r] == u32::MAX {
                self.slot_of[r] = routes.len() as u32;
                routes.push((x.route, 0));
            }
            routes[self.slot_of[r] as usize].1 += 1;
        }
        let mut at = 0u32;
        for r in &mut routes {
            (r.1, at) = (at, at + r.1);
        }
        self.order.clear();
        self.order.resize(self.entries.len(), 0);
        for (e, x) in self.entries.iter().enumerate() {
            let r = &mut routes[self.slot_of[x.route as usize] as usize];
            self.order[r.1 as usize] = e as u32;
            r.1 += 1;
        }
        let mut out: Vec<(u32, Vec<(Key, u64)>, Vec<Ub>)> = Vec::with_capacity(routes.len());
        let mut a = 0usize;
        for &(route, end) in &routes {
            self.slot_of[route as usize] = u32::MAX;
            self.t_idx.clear();
            let (mut targets, mut bundles): (Vec<(Key, u64)>, Vec<Ub>) = (Vec::new(), Vec::with_capacity(end as usize - a));
            let mut last: Option<(Key, u32)> = None;
            for &e in &self.order[a..end as usize] {
                let UnitEntry { t_key, b: mut u, .. } = self.entries[e as usize];
                if let Some(drop) = drop {
                    for cell in super::layer::bits(u.mask) {
                        if drop(route, t_key, cell) {
                            u.mask &= !(1u64 << cell);
                        }
                    }
                    if u.mask == 0 {
                        continue;
                    }
                }
                let t = match last {
                    Some((k, t)) if k == t_key => t,
                    _ => {
                        let n = targets.len() as u32;
                        let t = *self.t_idx.entry(t_key).or_insert(n);
                        if t == n {
                            targets.push((t_key, 0));
                        }
                        last = Some((t_key, t));
                        t
                    }
                };
                targets[t as usize].1 |= u.mask;
                u.t = t;
                bundles.push(u);
            }
            if !bundles.is_empty() {
                out.push((route, targets, bundles));
            }
            a = end as usize;
        }
        self.clear();
        out
    }
}

pub(crate) struct JobScratch {
    /// The job's bundles into provisional targets.
    prov: Vec<Bundle>,
    /// The job's targets named densely, as met (and their keys): the
    /// encoder's arrays the job's size, not its region's (up to 24M).
    t_loc: rustc_hash2::FxHashMap<Key, u32>,
    t_keys: Vec<Key>,
    e_of: Vec<u32>,
    s_of: Vec<u32>,
    s_idx: rustc_hash2::FxHashMap<(u32, Key), u32>,
    s_list: Vec<(u32, Key)>,
    tbs: Vec<bundle::Tb>,
    enc: bundle::Encoder,
    raw: Vec<u8>,
    z: zstd::bulk::Compressor<'static>,
}

/// Bundles a worker's region scratch keeps room for between jobs (~25 MB):
/// heavy jobs are millions of bundles; with less, their buffers are remade.
const SCRATCH_KEEP: usize = 1 << 20;

impl JobScratch {
    fn bound(&mut self) {
        if self.prov.capacity() > SCRATCH_KEEP {
            self.prov = Vec::new();
        }
        if self.tbs.capacity() > SCRATCH_KEEP {
            self.tbs = Vec::with_capacity(SCRATCH_KEEP);
            self.raw = Vec::new();
            self.enc.bound(SCRATCH_KEEP);
        }
        if self.s_idx.capacity() > SCRATCH_KEEP {
            self.s_idx = Default::default();
            self.s_list = Vec::new();
        }
        if self.t_loc.capacity() > SCRATCH_KEEP {
            self.t_loc = Default::default();
            self.t_keys = Vec::new();
        }
    }

}

impl Default for JobScratch {
    fn default() -> Self {
        JobScratch {
            prov: Vec::new(),
            t_loc: Default::default(),
            t_keys: Vec::new(),
            e_of: Vec::new(),
            s_of: Vec::new(),
            s_idx: Default::default(),
            s_list: Vec::new(),
            tbs: Vec::new(),
            enc: bundle::Encoder::default(),
            raw: Vec::new(),
            z: super::file::compressor().expect("a zstd compressor"),
        }
    }
}

/// THE REGION PHASE of one route over one slice's `chunks`: the pushes into
/// its touched states; with `cx.record`, the slice's segment (some bundles
/// wait: `RouteState::prov`).
#[inline(never)]
pub(crate) fn run_route<N: Rem>(st: &mut RouteState<N>, slice: u32, chunks: &[&Chunk<N>], cx: &RegionCtx, sc: &mut JobScratch) -> Result<()> {
    let record = cx.record;
    sc.tbs.clear();
    sc.s_idx.clear();
    sc.s_list.clear();
    sc.t_loc.clear();
    sc.t_keys.clear();
    for c in chunks {
        let mut i = 0usize;
        let mut cells: Vec<(u8, AccOf<N>)> = Vec::new();
        while i < c.pushes.len() {
            let t = c.pushes[i].0;
            cells.clear();
            while i < c.pushes.len() && c.pushes[i].0 == t {
                cells.push((c.pushes[i].1, c.pushes[i].2));
                i += 1;
            }
            let key = c.targets[t as usize].0;
            if is_provisional(key) {
                st.prov_keys.insert(key);
            }
            st.touched.push(key, &cells);
        }
        st.pushes += c.pushes.len() as u64;
        if !record {
            continue;
        }
        let remap: &[u32] = cx.remaps.get(c.worker as usize).map_or(&[], |m| m.as_slice());
        st.sources.extend(c.src_regions.iter().copied());
        // The targets named in the job (`PROV`: a provisional one).
        sc.e_of.clear();
        for &(key, _) in &c.targets {
            sc.e_of.push(if is_provisional(key) {
                st.prov_keys.insert(key);
                PROV
            } else {
                let n = sc.t_keys.len() as u32;
                let l = *sc.t_loc.entry(key).or_insert(n);
                if l == n {
                    sc.t_keys.push(key);
                }
                l
            });
        }
        sc.s_of.clear();
        sc.s_of.resize(c.sources.len(), u32::MAX);
        for b in &c.bundles {
            // A worker's local id to its global one (`UnitSink::base`).
            let x = match b.x.checked_sub(cx.new_xfers) {
                None => b.x,
                Some(l) => *remap.get(l as usize).ok_or_else(|| anyhow::anyhow!("frame {}: a bundle's transfer {} of worker {} has no global id", cx.frame, b.x, c.worker))?,
            };
            let e = sc.e_of[b.t as usize];
            if e == PROV {
                let (s_shape, s_key) = c.sources[b.s as usize];
                sc.prov.push(Bundle { s_shape, s_key, x, o: b.o, t_key: c.targets[b.t as usize].0, mask: b.mask });
                continue;
            }
            let s = match sc.s_of[b.s as usize] {
                u32::MAX => {
                    let src = c.sources[b.s as usize];
                    let n = sc.s_list.len() as u32;
                    let k = *sc.s_idx.entry(src).or_insert(n);
                    if k == n {
                        sc.s_list.push(src);
                    }
                    sc.s_of[b.s as usize] = k;
                    k
                }
                k => k,
            };
            sc.tbs.push(bundle::Tb { t: e, s, x, o: b.o, mask: b.mask });
        }
    }
    if !sc.tbs.is_empty() {
        let keys = &sc.t_keys;
        sc.enc.encode(&sc.tbs, keys.len(), |l| keys[l as usize], &sc.s_list, &mut sc.raw);
        let region = st.region.unwrap_or(u32::MAX);
        let mut seg = Segment::of_raw(region, &sc.raw, sc.tbs.len() as u32, sc.tbs.iter().map(|t| t.mask.count_ones() as u64).sum(), &mut sc.z)?;
        seg.bytes = seg.bytes.spill(cx.spool)?;
        st.segs.push(((0, slice), seg));
    }
    if !sc.prov.is_empty() {
        st.prov.push((slice, Segment::encode(u32::MAX, &sc.prov, &mut sc.enc, &mut sc.raw, &mut sc.z)?));
        sc.prov.clear();
    }
    sc.bound();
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
pub(crate) fn reencode(seg: &Segment, region: u32, finals: &FxHashMap<Key, Key>, enc: &mut bundle::Encoder, z: &mut zstd::bulk::Compressor<'static>) -> Result<Segment> {
    let (mut dz, mut raw) = (zstd::bulk::Decompressor::new()?, Vec::new());
    let super::scratch::Body::Mem(bytes) = &seg.bytes else { anyhow::bail!("a waiting segment spooled") };
    super::file::decompress(bytes, seg.raw as usize, &mut dz, &mut raw)?;
    let mut v: Vec<Bundle> = Vec::with_capacity(seg.bundles as usize);
    let mut missing = false;
    bundle::Block::open(&raw)?.bundles(|mut b| {
        if is_provisional(b.t_key) {
            match finals.get(&b.t_key) {
                Some(&k) => b.t_key = k,
                None => missing = true,
            }
        }
        v.push(b);
    })?;
    ensure!(!missing, "a provisional target key without its final key");
    ensure!(v.len() == seg.bundles as usize, "a waiting segment of {} bundles decoded to {}", seg.bundles, v.len());
    let mut out = Vec::new();
    Segment::encode(region, &v, enc, &mut out, z)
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
            let cells: Vec<(u8, AccOf<Fixed>)> = cells.into_iter().collect();
            touched.push(key, &cells);
            for (c, a) in cells {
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
