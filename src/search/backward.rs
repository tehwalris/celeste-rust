//! THE BACKWARD (plans/architecture.md "The search", step 2): over the
//! recorded edges (a guard and an action per axis, `search::arcs`), the
//! WINNING SETS `W_t(n)`, the remainders from which node `n` at frame `t`
//! wins by the horizon: `W_t(n) = U_e guard_e ∩ action_e^-1(W_{t+1}(dst_e))`
//! for `t >= layer(n)`, a win node's the whole torus from its layer on.
//! `W_t` only grows as `t` falls (more time never hurts), so ONE PUSH over
//! the in-edges of the nodes that CHANGED at `t + 1` gives `W_t(p) =
//! W_{t+1}(p) ∪ U pull_e(W_{t+1}(m))`: no graph is held, and a node no
//! winning set reaches is never touched. Exact: "intersect with the guard,
//! then act" distributes over unions.
//!
//! THE SAME AT ANY THREAD COUNT, though which worker reads what, where a
//! round's budget cuts the reads and the ranges the nodes are split into all
//! depend on the scheduling: a source's in-edges are a SET (sorted and
//! deduplicated whoever read them), its winning set the UNION of its base
//! and their pulls (rounds fold in any partition). A step's own sets
//! (`local`) are numbered by the scheduling but compared by content, and
//! enter the arena in node order.

use super::arcs::{region_hash, Circle, Region, RegionArena, RegionRef};
use super::rem::{Pair, Rem};
use crate::storage::codec::{get_sk, get_varint, put_sk, put_varint};
use crate::storage::edges::EdgeStore;
use crate::storage::scratch::Words;
use crate::storage::stats::Lap;
use crate::storage::Sk;
use rustc_hash::FxHashMap;

const SK_MAX: Sk = Sk { region: u32::MAX, key: (u64::MAX, u64::MAX), local: u8::MAX };

crate::storage::stats::registry! {
    /// THE ARC PHASE's statistics (`storage::stats`): a step's (its `[arc]
    /// f` line), summed over the backward (its `[arc] backward` line).
    A {
        // The nodes whose set changed (whose in-edges are read), the
        // in-edges read and emitted, in rounds (the largest's emissions).
        Changed "changed" Count Changed;
        InEdges "in_edges" Count InEdges;
        Emissions "emissions" Count Emissions;
        Rounds "rounds" Count Rounds;
        MaxRound "max_round" Max MaxRound;
        // The (region, frame) opens, the segments decoded: their bytes
        // stored and raw, their bundles.
        Opens "region_opens" Count Opens;
        Segments "segments" Count Segments;
        Stored "stored_gb" Bytes Stored;
        Raw "raw_gb" Bytes Raw;
        Bundles "bundles" Count Bundles;
        // The nodes with a set after a step (the most).
        Nodes "nodes" Max Nodes;
        // Walls: the reads, the pulls, the merge.
        Read "read_ms" Wall InEdges;
        Pull "pull_ms" Wall Emissions;
        Merge "merge_ms" Wall Nodes;
    }
}

/// The arc phase's statistics (`A`).
pub(crate) type ArcStats = crate::storage::stats::Stats<A, { <A as crate::storage::stats::Registry>::ALL.len() }>;

/// Nodes per block of `Winning` (a lookup decodes at most this many).
pub(crate) const BLOCK: usize = 16;

/// The winning sets, `t` in `0..=horizon`, of W's SUPPORT, by state. A
/// node's set is non-empty from its layer to its last frame and only grows
/// as `t` falls: a few SPANS, as varints - per node its state (`put_sk`),
/// layer and span count, per span its length and set (numbered by use); per
/// `BLOCK` nodes the first state and byte offset.
pub(crate) struct Winning<C: Circle> {
    n: usize,
    blocks: Vec<(Sk, u64)>,
    data: Words<u8>,
    sets: Sets<C>,
    pub(crate) spans: usize,
}

/// Bytes appended, then read back: in memory, or a scratch file
/// (`storage::scratch`, written a buffer at a time) mapped once written.
struct Spill {
    buf: Vec<u8>,
    file: Option<crate::storage::scratch::Scratch>,
    len: u64,
}

/// The bytes a spill to a file buffers.
const SPILL_BUF: usize = 1 << 20;

impl Spill {
    fn mem() -> Self {
        Spill { buf: Vec::new(), file: None, len: 0 }
    }
    fn file(path: std::path::PathBuf) -> anyhow::Result<Self> {
        Ok(Spill { buf: Vec::with_capacity(SPILL_BUF), file: Some(crate::storage::scratch::Scratch::create(&path)?), len: 0 })
    }
    fn len(&self) -> u64 {
        self.len
    }
    fn put(&mut self, b: &[u8]) {
        self.buf.extend_from_slice(b);
        self.len += b.len() as u64;
        if let Some(f) = &self.file {
            if self.buf.len() >= SPILL_BUF {
                f.put(&self.buf).unwrap_or_else(|e| panic!("FATAL: the arc phase's scratch file: {e:#}"));
                self.buf.clear();
            }
        }
    }
    fn done(self) -> anyhow::Result<Words<u8>> {
        match self.file {
            None => Ok(Words::Mem(self.buf)),
            Some(f) => {
                f.put(&self.buf)?;
                Ok(Words::Map(f.map()?))
            }
        }
    }
}

/// W's sets by use (`order[k]`: set `k`'s arena index, the most used first).
struct Sets<C: Circle> {
    arena: RegionArena<C>,
    order: Vec<u32>,
}

impl<C: Circle> Sets<C> {
    fn get(&self, k: u32) -> RegionRef<'_, C> {
        self.arena.get(self.order[k as usize])
    }
    fn len(&self) -> usize {
        self.order.len()
    }
    fn bytes(&self) -> usize {
        self.arena.bytes() + 4 * self.order.capacity()
    }
}

pub(crate) struct Node<'a, C: Circle> {
    pub(crate) id: Sk,
    pub(crate) layer: u32,
    count: u32,
    bytes: &'a [u8],
    sets: &'a Sets<C>,
}

impl<C: Circle> Clone for Node<'_, C> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<C: Circle> Copy for Node<'_, C> {}

impl<'a, C: Circle> Node<'a, C> {
    /// The spans `(lo, hi, set index)`, in frame order.
    fn raw(self) -> impl Iterator<Item = (u32, u32, u32)> + 'a {
        let mut pos = 0usize;
        let mut lo = self.layer;
        (0..self.count).map(move |_| {
            let hi = lo + get_varint(self.bytes, &mut pos) as u32;
            let set = get_varint(self.bytes, &mut pos) as u32;
            let s = (lo, hi, set);
            lo = hi + 1;
            s
        })
    }
    /// The spans `(lo, hi, set)`: `W_t = set` for `t` in `lo..=hi`, empty
    /// at the frames no span covers.
    pub(crate) fn spans(self) -> impl Iterator<Item = (u32, u32, RegionRef<'a, C>)> + 'a {
        let sets = self.sets;
        self.raw().map(move |(lo, hi, s)| (lo, hi, sets.get(s)))
    }
    /// The last frame the node has a set (its deadline).
    pub(crate) fn last(self) -> u32 {
        self.raw().last().expect("a node has a span").1
    }
    /// `W_t` (`None` = empty).
    pub(crate) fn at(self, t: u32) -> Option<RegionRef<'a, C>> {
        if t < self.layer {
            return None;
        }
        let sets = self.sets;
        self.raw().find(|s| t <= s.1).map(|s| sets.get(s.2))
    }
}

impl<C: Circle> Winning<C> {
    /// The node at `pos` (whose previous node's state is `id`); both past it.
    fn decode_at(&self, pos: &mut usize, id: &mut Sk) -> Node<'_, C> {
        *id = get_sk(&self.data, pos, *id);
        let layer = get_varint(&self.data, pos) as u32;
        let count = get_varint(&self.data, pos) as u32;
        let start = *pos;
        for _ in 0..2 * count {
            get_varint(&self.data, pos);
        }
        Node { id: *id, layer, count, bytes: &self.data[start..*pos], sets: &self.sets }
    }
    pub(crate) fn node(&self, i: u32) -> Node<'_, C> {
        let i = i as usize;
        self.nodes_from(i - i % BLOCK, i + 1).last().expect("a node of W")
    }
    /// Nodes `lo..hi` in id order (`lo` a block's first).
    pub(crate) fn nodes_from(&self, lo: usize, hi: usize) -> impl Iterator<Item = Node<'_, C>> {
        assert!(lo % BLOCK == 0, "nodes from a block's first");
        let (mut id, mut pos) = (Sk::default(), 0);
        (lo..hi.min(self.n)).map(move |k| {
            if k % BLOCK == 0 {
                (id, pos) = (self.blocks[k / BLOCK].0, self.blocks[k / BLOCK].1 as usize);
            }
            self.decode_at(&mut pos, &mut id)
        })
    }
    pub(crate) fn len(&self) -> usize {
        self.n
    }
    /// The node of state `id` (`None`: no set at any frame).
    pub(crate) fn index(&self, id: Sk) -> Option<u32> {
        let first = BLOCK * self.blocks.partition_point(|x| x.0 <= id).checked_sub(1)?;
        let (k, n) = self.nodes_from(first, first + BLOCK).enumerate().find(|(_, n)| n.id >= id)?;
        (n.id == id).then_some((first + k) as u32)
    }
    pub(crate) fn id(&self, i: u32) -> Sk {
        self.node(i).id
    }
    /// `W_t(i)` (`None` = empty).
    pub(crate) fn at(&self, t: u32, i: u32) -> Option<RegionRef<'_, C>> {
        self.node(i).at(t)
    }
    /// The bytes held: the encoding, the block index and the sets' arena.
    pub(crate) fn bytes(&self) -> u64 {
        (self.data.len() + 16 * self.blocks.len() + self.sets.bytes()) as u64
    }
}

/// The spans a step closed (from `lo`, the step's frame + 1), by state, as
/// varints (state delta, `hi - lo`, set) at `at..at + len` of the runs.
#[derive(Clone, Copy)]
struct Run {
    lo: u16,
    n: usize,
    at: u64,
    len: u64,
}

impl Run {
    fn new(lo: u16, closed: impl IntoIterator<Item = (Sk, u16, u32)>, out: &mut Spill) -> Self {
        let mut bytes = Vec::new();
        let (mut last, mut n) = (Sk::default(), 0);
        for (id, hi, set) in closed {
            debug_assert!(id >= last && hi >= lo);
            put_sk(&mut bytes, last, id);
            put_varint(&mut bytes, (hi - lo) as u64);
            put_varint(&mut bytes, set as u64);
            last = id;
            n += 1;
        }
        let at = out.len();
        out.put(&bytes);
        Run { lo, n, at, len: bytes.len() as u64 }
    }
    /// `(state, hi, set)` in state order, from the spilled runs `all`.
    fn iter<'b>(&self, all: &'b [u8]) -> impl Iterator<Item = (Sk, u16, u32)> + 'b {
        let b = &all[self.at as usize..(self.at + self.len) as usize];
        let lo = self.lo;
        let (mut pos, mut id) = (0usize, Sk::default());
        (0..self.n).map(move |_| {
            id = get_sk(b, &mut pos, id);
            let hi = lo + get_varint(b, &mut pos) as u16;
            (id, hi, get_varint(b, &mut pos) as u32)
        })
    }
}

/// A node with a set at the frame done last: its set, its current span's
/// last frame, its layer (`| WIN`: a win node).
#[derive(Clone, Copy, Debug)]
struct Cur {
    id: Sk,
    set: u32,
    hi: u16,
    layer: u16,
}

const WIN: u16 = 1 << 15;

impl Cur {
    fn layer(&self) -> u16 {
        self.layer & !WIN
    }
}

/// An in-edge of a changed node: source and its layer, target's set, transfer.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Emit {
    p: Sk,
    set: u32,
    xfer: u32,
    layer: u16,
}

/// A source's set so far at a step (at `t + 1` and the pulls), its layer.
#[derive(Clone, Copy, Debug)]
struct Acc {
    p: Sk,
    set: u32,
    layer: u16,
}

/// Set codes during a step: below `MADE`, the arena's; with `LOCAL`, the
/// step's own sets (made this step, not in the arena); with `MADE`, the
/// sets a range of the current pass made, numbered after it.
const LOCAL: u32 = 1 << 31;
const MADE: u32 = 1 << 30;

/// The in-edges a step reads at once; more are read in ROUNDS, each folded
/// into the step's sets so far (an `Emit` is 40 B: 0.8 GB a round).
const ROUND_EMITS: usize = 20 << 20;
const _: () = assert!(std::mem::size_of::<Emit>() == 40, "ROUND_EMITS is sized for 40-B emissions");

/// A step's own sets past this many bytes are compacted between rounds.
const LOCAL_COMPACT: usize = 1 << 30;

/// A step's own sets cut to those `acc` names (a round replaces its
/// sources' sets, so the old ones are named by nothing), `acc` renumbered.
fn compact_local<C: Circle>(acc: &mut [Acc], local: &RegionArena<C>) -> RegionArena<C> {
    let (mut kept, mut to) = (RegionArena::default(), vec![u32::MAX; local.len()]);
    for a in acc.iter_mut().filter(|a| a.set & LOCAL != 0) {
        let l = (a.set & !LOCAL) as usize;
        if to[l] == u32::MAX {
            to[l] = kept.push(local.get(l as u32));
        }
        a.set = to[l] | LOCAL;
    }
    kept
}

/// State ranges `[bounds[k], bounds[k + 1])`: about `parts` of equal
/// weight, from a `sample` of the `total` (one range when they are few).
fn id_ranges(mut sample: Vec<Sk>, total: usize, parts: usize) -> Vec<Sk> {
    sample.sort_unstable();
    let n = if total < 1 << 16 || sample.is_empty() { 1 } else { parts };
    let mut bounds: Vec<Sk> = vec![Sk::default()];
    bounds.extend((1..n).map(|k| sample[k * sample.len() / n]));
    bounds.push(SK_MAX);
    bounds.dedup();
    bounds
}

/// The first index at or past `j` whose key is not below `k` (`v` sorted,
/// every key before `j` below `k`), GALLOPING: stepping one by one costs
/// every segment read the whole group (26% of a big room's backward).
fn seek<A, B>(v: &[((u64, u64), A, B)], j: usize, k: (u64, u64)) -> usize {
    let mut lo = j;
    let mut step = 1;
    while lo < v.len() && v[lo].0 < k {
        let hi = (lo + step).min(v.len());
        if hi == v.len() || v[hi].0 >= k {
            return lo + 1 + v[lo + 1..hi].partition_point(|x| x.0 < k);
        }
        lo = hi;
        step *= 2;
    }
    lo
}

/// BACKWARD: `W_t` for `t = horizon` down to 0 from the win states `wins`
/// (id, layer); with `spill`, scratch files go there.
pub(crate) fn backward<N: Rem>(store: &EdgeStore<N>, pairs: &[Pair<N>], wins: &[(Sk, u32)], horizon: u32, threads: usize, spill: Option<&std::path::Path>) -> anyhow::Result<Winning<N::C>> {
    let mut b = Backward::new(store, pairs, wins, horizon, threads);
    if let Some(dir) = spill {
        b = b.spill_to(dir)?;
    }
    for t in (0..horizon).rev() {
        b.step(t)?;
    }
    b.finish()
}

/// The backward between frames: `W_{t+1}`, its changed sets, closed spans.
pub struct Backward<'a, N: Rem> {
    store: &'a EdgeStore<N>,
    /// Per target region the first frame with edges into it.
    first: FxHashMap<u32, u32>,
    pairs: &'a [Pair<N>],
    horizon: u32,
    threads: usize,
    /// The ARENA of sets, equal sets once. Index 0: the whole torus.
    sets: RegionArena<N::C>,
    /// The nodes with a set at the frame done last, by id.
    cur: Vec<Cur>,
    /// Their indices whose set changed there (or appeared).
    changed: Vec<u32>,
    /// Per step, the spans it closed, in `run_bytes`.
    runs: Vec<Run>,
    run_bytes: Spill,
    spill: Option<std::path::PathBuf>,
    /// `ROUND_EMITS` and `LOCAL_COMPACT` (tests shrink both: `with_rounds`).
    round_emits: usize,
    local_compact: usize,
    /// The steps' stats, summed.
    stats: ArcStats,
    /// Every fourth step's sets' sizes, logged at the end.
    fragments: Vec<String>,
}

impl<'a, N: Rem> Backward<'a, N> {
    /// `W_horizon`: the win nodes present by the horizon.
    pub fn new(store: &'a EdgeStore<N>, pairs: &'a [Pair<N>], wins: &[(Sk, u32)], horizon: u32, threads: usize) -> Self {
        assert!(horizon < WIN as u32, "a horizon past {WIN}");
        let mut sets = RegionArena::default();
        assert_eq!(sets.intern(Region::<N::C>::full().as_ref()), 0, "the whole torus is set 0");
        let mut cur: Vec<Cur> = wins.iter().filter(|w| w.1 <= horizon).map(|&(id, layer)| Cur { id, set: 0, hi: horizon as u16, layer: layer as u16 | WIN }).collect();
        cur.sort_unstable_by_key(|c| c.id);
        cur.dedup_by_key(|c| c.id);
        let changed: Vec<u32> = (0..cur.len() as u32).collect();
        let mut stats = ArcStats::default();
        stats.set(A::Nodes, cur.len() as u64);
        Backward {
            store,
            first: store.first_frames(),
            pairs,
            horizon,
            threads: threads.max(1),
            sets,
            cur,
            changed,
            runs: Vec::new(),
            fragments: Vec::new(),
            run_bytes: Spill::mem(),
            spill: None,
            round_emits: ROUND_EMITS,
            local_compact: LOCAL_COMPACT,
            stats,
        }
    }

    /// Scratch files (closed spans, W's nodes, sealed set chunks) in `dir`.
    pub(crate) fn spill_to(mut self, dir: &std::path::Path) -> anyhow::Result<Self> {
        std::fs::create_dir_all(dir)?;
        self.run_bytes = Spill::file(dir.join("runs.bin"))?;
        self.sets.spill_to(dir);
        self.spill = Some(dir.to_path_buf());
        Ok(self)
    }

    /// Read in rounds of `emits` in-edges.
    #[cfg(test)]
    fn with_rounds(mut self, emits: usize) -> Self {
        self.round_emits = emits;
        self.local_compact = 0;
        self
    }

    /// The frame done last's nodes with a set, and each one's set.
    pub fn current(&self) -> impl Iterator<Item = (Sk, RegionRef<'_, N::C>)> + '_ {
        self.cur.iter().map(|c| (c.id, self.sets.get(c.set)))
    }

    /// The read, pull and merge walls so far.
    pub fn walls(&self) -> [std::time::Duration; 3] {
        [A::Read, A::Pull, A::Merge].map(|s| self.stats.time(s))
    }

    /// A step's reads: the changed nodes by REGION, each read from the
    /// region's first frame with in-edges to `t + 1`, one ITEM a (region,
    /// frame); per group (first item, first frame, range of `changed`), then
    /// the total. Not from the least LAYER: an edge is recorded at its
    /// source's layer + 1 whatever its push, so its target may come LATER.
    fn read_items(&self, t: u32) -> Vec<(usize, u32, usize, usize)> {
        let mut items = Vec::new();
        let (mut at, mut a) = (0usize, 0usize);
        while a < self.changed.len() {
            let region = self.cur[self.changed[a] as usize].id.region;
            let b = a + self.changed[a..].partition_point(|&c| self.cur[c as usize].id.region == region);
            let first = self.first.get(&region).copied().unwrap_or(t + 1).max(1);
            items.push((at, first, a, b));
            at += (t + 2).saturating_sub(first) as usize;
            a = b;
        }
        items.push((at, 0, a, a));
        items
    }

    /// One ROUND of reads from item `start` until it holds `round_emits`
    /// in-edges (at step t, frames <= t + 1: sources of layer <= t), an
    /// UNORDERED fold (`Pool::drain`; why that is sound: the module doc).
    /// Per worker its in-edges sorted and distinct; and the item it stopped
    /// at (between items: one region bounds it by its in-edges at one frame).
    fn read_round(&self, items: &[(usize, u32, usize, usize)], start: usize) -> anyhow::Result<(Vec<(Vec<Emit>, ArcStats)>, usize)> {
        use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};
        let (cur, changed, store, budget) = (&self.cur, &self.changed, self.store, self.round_emits);
        let total = items.last().map_or(0, |x| x.0);
        let held = AtomicUsize::new(0);
        /// A reader's in-edges and stats, and its scratch.
        #[derive(Default)]
        struct Reader {
            emits: Vec<Emit>,
            stats: ArcStats,
            dec: crate::storage::edges::Decoder,
            // The group's targets by (key, cell); per block target rank,
            // its changed cells and first target.
            targets: Vec<((u64, u64), u8, u32)>,
            ranks: Vec<(u64, u32)>,
        }
        crate::par::Pool::new(self.threads).drain(
            start,
            total,
            Reader::default,
            |reader, k| {
                let Reader { emits, stats, dec, targets, ranks } = reader;
                let g = items.partition_point(|x| x.0 <= k) - 1;
                let (first_item, first_frame, a, b) = items[g];
                let f = first_frame + (k - first_item) as u32;
                let region = cur[changed[a] as usize].id.region;
                targets.clear();
                for &n in &changed[a..b] {
                    let n = &cur[n as usize];
                    targets.push((n.id.key, n.id.local, n.set));
                }
                let before = emits.len();
                let slot = region % crate::storage::cells::SLOTS;
                stats.add(A::Opens, 1);
                for seg in store.segments(f, region) {
                    stats.add(A::Segments, 1);
                    stats.add(A::Stored, seg.bytes.len() as u64);
                    stats.add(A::Raw, seg.raw as u64);
                    let blk = dec.open(&seg)?;
                    // The block's targets against the group's (both sorted).
                    ranks.clear();
                    let mut j = 0usize;
                    for &tk in &blk.t_keys {
                        j = seek(targets, j, tk);
                        let mut m = 0u64;
                        let mut e = j;
                        while e < targets.len() && targets[e].0 == tk {
                            m |= 1u64 << targets[e].1;
                            e += 1;
                        }
                        ranks.push((m, j as u32));
                    }
                    stats.add(A::Bundles, seg.bundles as u64);
                    let sources = &blk.sources;
                    blk.records(|r| {
                        let (m, at) = ranks[r.t as usize];
                        crate::storage::bundle::edges(m & r.mask, slot, r.o, |c, _, s_cell| {
                            let set = targets[at as usize..].iter().find(|x| x.1 as u32 == c).expect("a changed cell").2;
                            let (s_shape, s_key) = sources[r.s as usize];
                            emits.push(Emit { p: Sk::at(s_shape, s_key, s_cell), set, xfer: r.x, layer: (f - 1) as u16 });
                        });
                    });
                }
                stats.add(A::InEdges, (emits.len() - before) as u64);
                held.fetch_add(emits.len() - before, Relaxed);
                Ok(())
            },
            || held.load(Relaxed) < budget,
            |mut r| {
                r.emits.sort_unstable();
                r.emits.dedup();
                r.emits.shrink_to_fit();
                (r.emits, r.stats)
            },
        )
    }

    /// A set code's set (`local`: the step's own sets).
    fn set_of<'s>(&'s self, code: u32, local: &'s RegionArena<N::C>) -> RegionRef<'s, N::C> {
        if code & LOCAL != 0 {
            local.get(code & !LOCAL)
        } else {
            self.sets.get(code)
        }
    }

    /// Fold a round's in-edges into the step's sets so far (`acc`): per
    /// source its set so far (or at `t + 1`) united with the round's pulls.
    fn fold_round(&self, acc: Vec<Acc>, parts: &[(Vec<Emit>, ArcStats)], local: &mut RegionArena<N::C>) -> Vec<Acc> {
        let n_emits: usize = parts.iter().map(|p| p.0.len()).sum();
        let bounds = id_ranges(parts.iter().flat_map(|p| p.0.iter().step_by(64).map(|e| e.p)).collect(), n_emits, self.threads * 4);
        let (cur, pairs, local_ro) = (&self.cur, self.pairs, &*local);
        let outs: Vec<(Vec<Acc>, Vec<Region<N::C>>)> = crate::par::Pool::new(self.threads).chunks(bounds.len() - 1, 1, |k, _| {
            let (lo, hi) = (bounds[k], bounds[k + 1]);
            let a = &acc[acc.partition_point(|x| x.p < lo)..acc.partition_point(|x| x.p < hi)];
            let c = &cur[cur.partition_point(|x| x.id < lo)..cur.partition_point(|x| x.id < hi)];
            let mut es: Vec<Emit> = Vec::new();
            for p in parts {
                es.extend_from_slice(&p.0[p.0.partition_point(|e| e.p < lo)..p.0.partition_point(|e| e.p < hi)]);
            }
            // Sorted runs, one a worker: merged (the stable sort finds runs).
            es.sort();
            es.dedup();
            let (mut out, mut made) = (Vec::with_capacity(a.len() + es.len() / 4), Vec::new());
            let (mut pieces, mut scratch) = (Vec::new(), Vec::new());
            let (mut i, mut j, mut ci) = (0usize, 0usize, 0usize);
            while i < a.len() || j < es.len() {
                let ia = a.get(i).map_or(SK_MAX, |x| x.p);
                let ie = es.get(j).map_or(SK_MAX, |e| e.p);
                if ia < ie {
                    out.push(a[i]);
                    i += 1;
                    continue;
                }
                let j_end = j + es[j..].partition_point(|e| e.p == ie);
                let layer = es[j].layer;
                assert!(es[j..j_end].iter().all(|e| e.layer == layer), "state {} has in-edges recorded at two frames", ie.show());
                // The base: the set so far, else the set at t + 1.
                let base: Option<u32> = if ia == ie {
                    i += 1;
                    assert_eq!(a[i - 1].layer, layer, "state {}: its layer from the edges disagrees", ie.show());
                    Some(a[i - 1].set)
                } else {
                    ci += c[ci..].partition_point(|x| x.id < ie);
                    c.get(ci).filter(|x| x.id == ie).map(|x| {
                        assert_eq!(x.layer(), layer, "state {}: its layer from the edges disagrees", ie.show());
                        x.set
                    })
                };
                pieces.clear();
                if let Some(b) = base {
                    self.set_of(b, local_ro).pieces(&mut pieces);
                }
                for e in &es[j..j_end] {
                    let (x, y) = pairs[e.xfer as usize];
                    self.sets.get(e.set).pull(x, y, &mut pieces);
                }
                j = j_end;
                if pieces.is_empty() {
                    continue;
                }
                let r = Region::from_pieces(&mut pieces, &mut scratch);
                let set = match base {
                    Some(b) if self.set_of(b, local_ro) == r => b,
                    _ => {
                        let h = region_hash(r.as_ref());
                        self.sets.find(r.as_ref(), h).or_else(|| local_ro.find(r.as_ref(), h).map(|s| s | LOCAL)).unwrap_or_else(|| {
                            made.push(r);
                            MADE | (made.len() as u32 - 1)
                        })
                    }
                };
                out.push(Acc { p: ie, set, layer });
            }
            (out, made)
        });
        drop(acc);
        // The ranges' new sets become the step's own, once each.
        let mut acc = Vec::with_capacity(outs.iter().map(|o| o.0.len()).sum());
        for (out, made) in outs {
            let codes: Vec<u32> = made
                .into_iter()
                .map(|r| {
                    let s = local.intern(r.as_ref());
                    assert!(s < MADE, "more distinct sets in a step than set codes");
                    s | LOCAL
                })
                .collect();
            acc.extend(out.into_iter().map(|mut x| {
                if x.set & MADE != 0 && x.set & LOCAL == 0 {
                    x.set = codes[(x.set & !MADE) as usize];
                }
                x
            }));
        }
        acc
    }

    /// `W_t` from `W_{t+1}`: fold the changed nodes' in-edges; sets that grew
    /// replace their spans, nodes of layer `t + 1` close theirs.
    pub fn step(&mut self, t: u32) -> anyhow::Result<()> {
        assert!(t < self.horizon, "a step below the horizon");
        let mut st = ArcStats::default();
        st.set(A::Changed, self.changed.len() as u64);
        let (mut acc, mut local) = (Vec::new(), RegionArena::default());
        let items = self.read_items(t);
        let total = items.last().map_or(0, |x| x.0);
        let mut start = 0usize;
        while start < total {
            let mut lap = Lap::start();
            let (parts, end) = self.read_round(&items, start)?;
            start = end;
            let round: usize = parts.iter().map(|p| p.0.len()).sum();
            for p in &parts {
                st.merge(&p.1);
            }
            st.add(A::Emissions, round as u64);
            st.add(A::Rounds, 1);
            st.set(A::MaxRound, st.get(A::MaxRound).max(round as u64));
            st.lap(A::Read, &mut lap);
            acc = self.fold_round(acc, &parts, &mut local);
            if start < total && local.bytes() > self.local_compact {
                local = compact_local(&mut acc, &local);
            }
            st.lap(A::Pull, &mut lap);
        }
        // MERGE, the step's sets against those at t + 1: a set that grew
        // closes its span and opens one, a node of layer t + 1 closes its.
        let mut lap = Lap::start();
        let close_at = t as u16 + 1;
        let bounds = id_ranges(acc.iter().step_by(64).map(|x| x.p).chain(self.cur.iter().step_by(64).map(|x| x.id)).collect(), acc.len() + self.cur.len(), self.threads * 4);
        struct RangeOut {
            cur: Vec<Cur>,
            changed: Vec<u32>,
            closed: Vec<(Sk, u16, u32)>,
        }
        let (cur, acc_ref, local_ref) = (&self.cur, &acc, &local);
        let outs: Vec<RangeOut> = crate::par::Pool::new(self.threads).chunks(bounds.len() - 1, 1, |k, _| {
            let (lo, hi) = (bounds[k], bounds[k + 1]);
            let c = &cur[cur.partition_point(|x| x.id < lo)..cur.partition_point(|x| x.id < hi)];
            let a = &acc_ref[acc_ref.partition_point(|x| x.p < lo)..acc_ref.partition_point(|x| x.p < hi)];
            let mut o = RangeOut { cur: Vec::with_capacity(c.len() + a.len() / 8), changed: Vec::new(), closed: Vec::new() };
            let (mut i, mut j) = (0usize, 0usize);
            while i < c.len() || j < a.len() {
                let ic = c.get(i).map_or(SK_MAX, |x| x.id);
                let ia = a.get(j).map_or(SK_MAX, |x| x.p);
                if ic < ia {
                    let x = c[i];
                    if x.layer() == close_at {
                        o.closed.push((x.id, x.hi, x.set));
                    } else {
                        o.cur.push(x);
                    }
                    i += 1;
                    continue;
                }
                let n = a[j];
                j += 1;
                let mut win = 0;
                if ic == ia {
                    let x = c[i];
                    i += 1;
                    if n.set == x.set || self.set_of(n.set, local_ref) == self.sets.get(x.set) {
                        o.cur.push(x);
                        continue;
                    }
                    o.closed.push((x.id, x.hi, x.set));
                    win = x.layer & WIN;
                }
                o.changed.push(o.cur.len() as u32);
                o.cur.push(Cur { id: n.p, set: n.set, hi: t as u16, layer: n.layer | win });
            }
            o
        });
        drop(acc);
        // The frame done last is in the ranges' outputs now: dropped before
        // they are joined (two copies of a frame at most, not three).
        self.cur = Vec::new();
        self.changed = Vec::new();
        // In range order: the sets a node keeps go into the arena, once.
        let mut to_arena: Vec<u32> = vec![u32::MAX; local.len()];
        let mut new_cur = Vec::with_capacity(outs.iter().map(|o| o.cur.len()).sum());
        let mut changed = Vec::new();
        let n_closed: usize = outs.iter().map(|o| o.closed.len()).sum();
        let mut closed = Vec::with_capacity(n_closed);
        for o in outs {
            let base = new_cur.len() as u32;
            changed.extend(o.changed.iter().map(|&k| base + k));
            for mut x in o.cur {
                if x.set & LOCAL != 0 {
                    let l = (x.set & !LOCAL) as usize;
                    if to_arena[l] == u32::MAX {
                        to_arena[l] = self.sets.intern(local.get(l as u32));
                        assert!(to_arena[l] < MADE, "more distinct sets than set codes");
                    }
                    x.set = to_arena[l];
                }
                new_cur.push(x);
            }
            closed.extend(o.closed);
        }
        let (step_sets, step_kept, step_bytes) = (local.len(), to_arena.iter().filter(|&&s| s != u32::MAX).count(), local.bytes());
        drop(local);
        let run = Run::new(close_at, closed, &mut self.run_bytes);
        self.runs.push(run);
        self.cur = new_cur;
        self.changed = changed;
        st.set(A::Nodes, self.cur.len() as u64);
        // The step's workers are gone: return their freed pages now
        // (mimalloc reclaims them lazily: ~3 GB held on a big room).
        crate::par::collect_freed();
        st.lap(A::Merge, &mut lap);
        self.stats.merge(&st);
        super::events::record(super::events::Event::Arc { t, stats: st });
        eprintln!(
            "[arc] f{t:03}: {}; {} changed | anon {:.2} GB: frame {:.2}, runs {:.2}, {} sets {:.2} ({:.2} mapped), the step's {step_sets} sets {:.2} ({step_kept} kept)",
            st.line(),
            self.changed.len(),
            crate::metrics::current_rss_gb(),
            (self.cur.capacity() * std::mem::size_of::<Cur>() + self.changed.capacity() * 4) as f64 / 1e9,
            self.run_bytes.len() as f64 / 1e9,
            self.sets.len(),
            self.sets.bytes() as f64 / 1e9,
            self.sets.mapped_bytes() as f64 / 1e9,
            step_bytes as f64 / 1e9,
        );
        if (self.horizon - 1 - t) % 4 == 0 {
            let mut segs: Vec<usize> = self.cur.iter().filter(|c| c.layer & WIN == 0).map(|c| self.sets.get(c.set).n_segs()).collect();
            segs.sort_unstable();
            let q = |f: f64| segs.get((segs.len().saturating_sub(1) as f64 * f) as usize).copied().unwrap_or(0);
            self.fragments.push(format!("[arc] W frame {t:3}: {} non-win nodes can win; rectangles per node med {} p90 {} max {}", segs.len(), q(0.5), q(0.9), q(1.0)));
        }
        Ok(())
    }

    /// The winning sets once frame 0 is done, renumbered by use.
    pub(crate) fn finish(mut self) -> anyhow::Result<Winning<N::C>> {
        use std::cmp::Reverse;
        assert_eq!(self.runs.len(), self.horizon as usize, "finish before frame 0");
        let last = std::mem::take(&mut self.cur);
        let mut runs = std::mem::take(&mut self.runs);
        let mut run_bytes = std::mem::replace(&mut self.run_bytes, Spill::mem());
        runs.push(Run::new(0, last.into_iter().map(|c| (c.id, c.hi, c.set)), &mut run_bytes));
        let all = run_bytes.done()?;
        // The sets by use, the most used first (smaller varints).
        let mut uses = vec![0u64; self.sets.len()];
        for r in &runs {
            for (_, _, s) in r.iter(&all) {
                uses[s as usize] += 1;
            }
        }
        let mut order: Vec<u32> = (0..self.sets.len() as u32).filter(|&s| uses[s as usize] > 0).collect();
        order.sort_by_key(|&s| (Reverse(uses[s as usize]), s));
        let mut renumber = vec![u32::MAX; self.sets.len()];
        for (k, &s) in order.iter().enumerate() {
            renumber[s as usize] = k as u32;
        }
        drop(uses);
        // (No shrink: a Vec's unused capacity is never touched, so never
        // resident; shrinking would copy the arena.)
        let sets = Sets { arena: std::mem::take(&mut self.sets).without_index(), order };
        crate::metrics::mem_phase("arc: backward swept");
        let spans: usize = runs.iter().map(|r| r.n).sum();
        let mut iters: Vec<_> = runs.iter().map(|r| r.iter(&all)).collect();
        let mut heap: std::collections::BinaryHeap<Reverse<(Sk, u16, u16, u32, usize)>> = std::collections::BinaryHeap::new();
        for (k, it) in iters.iter_mut().enumerate() {
            if let Some((id, hi, s)) = it.next() {
                heap.push(Reverse((id, runs[k].lo, hi, s, k)));
            }
        }
        let mut data = match &self.spill {
            Some(dir) => Spill::file(dir.join("w.bin"))?,
            None => Spill::mem(),
        };
        let (mut n, mut blocks) = (0usize, Vec::new());
        let mut node: Vec<(u16, u16, u32)> = Vec::new();
        let mut bytes: Vec<u8> = Vec::new();
        let (mut cur_id, mut prev_id) = (None::<Sk>, Sk::default());
        let mut flush = |id: Sk, node: &mut Vec<(u16, u16, u32)>, prev_id: &mut Sk| {
            if n % BLOCK == 0 {
                blocks.push((id, data.len()));
                *prev_id = id;
            }
            bytes.clear();
            put_sk(&mut bytes, *prev_id, id);
            put_varint(&mut bytes, node[0].0 as u64);
            put_varint(&mut bytes, node.len() as u64);
            for (k, &(lo, hi, s)) in node.iter().enumerate() {
                debug_assert!(k == 0 || node[k - 1].1 + 1 == lo, "a node's spans are contiguous");
                put_varint(&mut bytes, (hi - lo) as u64);
                put_varint(&mut bytes, renumber[s as usize] as u64);
            }
            data.put(&bytes);
            *prev_id = id;
            n += 1;
            node.clear();
        };
        while let Some(Reverse((id, lo, hi, s, k))) = heap.pop() {
            if let Some((nid, nhi, ns)) = iters[k].next() {
                heap.push(Reverse((nid, runs[k].lo, nhi, ns, k)));
            }
            if cur_id != Some(id) {
                if let Some(c) = cur_id {
                    flush(c, &mut node, &mut prev_id);
                }
                cur_id = Some(id);
            }
            node.push((lo, hi, s));
        }
        if let Some(c) = cur_id {
            flush(c, &mut node, &mut prev_id);
        }
        drop(flush);
        drop(iters);
        drop(runs);
        drop(all);
        let w = Winning { n, blocks, data: data.done()?, sets, spans };
        if let Some(dir) = &self.spill {
            // Both files are mapped and unlinked.
            let _ = std::fs::remove_dir(dir);
        }
        super::events::record(super::events::Event::W { nodes: w.len() as u64, spans: w.spans as u64 });
        eprintln!(
            "[arc] backward: {} ({:.3} GB the store); {} nodes, {} spans, {} distinct sets: W {:.2} GB (nodes and spans {:.2}, sets {:.2}, {:.2} of them mapped)",
            self.stats.line(),
            self.store.bytes as f64 / 1e9,
            w.len(),
            w.spans,
            w.sets.len(),
            w.bytes() as f64 / 1e9,
            (w.data.len() + 16 * w.blocks.len()) as f64 / 1e9,
            w.sets.bytes() as f64 / 1e9,
            w.sets.arena.mapped_bytes() as f64 / 1e9,
        );
        self.fragments.iter().for_each(|f| eprintln!("{f}"));
        Ok(w)
    }
}

/// The OPTIMUM from `start` at remainder `point`, read off ONE backward:
/// `horizon - max{t : point in W_t(start)}` (`None`: the horizon is
/// refuted). A lower bound: a concrete winner at frame `h` is at each frame
/// `k` in a node of layer <= k (the hull forward's induction), so `point`
/// is in `W_{horizon - h}(start)` (its layers <= k <= horizon - h + k).
pub(crate) fn optimum<C: Circle>(w: &Winning<C>, start: Option<u32>, point: (C::P, C::P), horizon: u32) -> Option<u32> {
    let s = start?;
    (0..=horizon).rev().find(|&t| w.at(t, s).is_some_and(|r| r.contains(point.0, point.1))).map(|t| horizon - t)
}

/// What the backward starts from, the tree in `dir` up to `horizon`: the
/// start, the win states with their layers, the edge store (every frame
/// that kept rows has edges; one that kept none, under level -1, may not).
pub struct Seeds<N: Rem> {
    pub(crate) start: Sk,
    pub wins: Vec<(Sk, u32)>,
    pub store: EdgeStore<N>,
    /// The store's transfers, by id.
    pub pairs: std::sync::Arc<Vec<Pair<N>>>,
    /// The tree's shapes by index, and its key space.
    pub(crate) shapes: Vec<u64>,
    pub space: celeste_engine::exact::KeySpace<N>,
}

impl<N: Rem> Seeds<N> {
    pub fn load(dir: &std::path::Path, horizon: u32) -> anyhow::Result<Self> {
        let tree = crate::storage::layer::Tree::<N>::open(dir, horizon)?;
        let first = tree.layer(0, None, 1)?;
        let mut start = first.states_iter();
        let (Some(start), None) = (start.next(), start.next()) else { anyhow::bail!("{}: frame 0 is not one state", dir.display()) };
        let mut wins: Vec<(Sk, u32)> = Vec::new();
        for f in 1..=horizon {
            if let Some(file) = tree.file(f).filter(|x| x.header.wins() > 0) {
                wins.extend(file.wins()?.into_iter().map(|w| (w, f)));
            }
        }
        let store = EdgeStore::<N>::open(&dir, horizon)?;
        for f in 1..=horizon {
            let rows = tree.states(f);
            anyhow::ensure!(rows == 0 || store.has_frame(f), "{}: no edges for f{f}, which kept {rows} states", dir.display());
        }
        Ok(Seeds { start, wins, pairs: store.xfers.clone(), store, shapes: tree.shapes, space: tree.space })
    }

    /// The win states, sorted.
    pub(crate) fn win_ids(&self) -> Vec<Sk> {
        let mut v: Vec<Sk> = self.wins.iter().map(|w| w.0).collect();
        v.sort_unstable();
        v.dedup();
        v
    }

    /// A state's `(shape, key, cell)`.
    pub fn state(&self, s: Sk) -> (u64, (u64, u64), u32) {
        (self.shapes[s.shape() as usize], s.key, s.cell())
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::search::arcs::Fixed16;
    use celeste_core::arith::Fixed;
    use crate::search::arcs::{Act, Seg, Transfer, CIRCLE};

    /// A deterministic `r(m)` in `0..m` from `seed`.
    pub(crate) fn rng(mut s: u64) -> impl FnMut(u32) -> u32 {
        move |m| ((crate::testutil::lcg(&mut s) >> 33) as u32) % m
    }

    /// Node `k`'s state (increasing in `k`, across regions and keys).
    pub(crate) fn sid(k: u32) -> Sk {
        Sk { region: 1 + (k >> 6), key: (0, ((k >> 3) & 7) as u64), local: (k & 7) as u8 }
    }

    /// A graph over nodes `0..` with `layers` (node 0 the start, layer 0)
    /// as a tree's edge files: an edge `(src, dst, x, y)` recorded at frame
    /// `layers[src] + 1` (so `layers[dst] <= layers[src] + 1`); the wins'
    /// out-edges are dropped, as the forward never expands a win.
    pub(crate) struct TestTree {
        dir: crate::testutil::TestDir,
        layers: Vec<u32>,
        wins: Vec<u32>,
    }

    impl TestTree {
        pub(crate) fn new(name: &str, layers: Vec<u32>, edges: &[(u32, u32, Transfer<Fixed16>, Transfer<Fixed16>)], wins: Vec<u32>) -> Self {
            use std::sync::atomic::{AtomicU32, Ordering};
            static SEQ: AtomicU32 = AtomicU32::new(0);
            let dir = crate::testutil::TestDir::new(&format!("arcdp-{name}-{}", SEQ.fetch_add(1, Ordering::Relaxed)));
            let mut pairs: Vec<Pair<Fixed>> = edges.iter().map(|e| (e.2, e.3)).collect();
            pairs.sort_unstable();
            pairs.dedup();
            let mut frames: std::collections::BTreeMap<u32, Vec<(Sk, Sk, u32)>> = Default::default();
            for &(a, b, x, y) in edges {
                if wins.contains(&a) {
                    continue;
                }
                assert!(layers[b as usize] <= layers[a as usize] + 1, "an edge into a later layer");
                let k = pairs.binary_search(&(x, y)).expect("listed") as u32;
                frames.entry(layers[a as usize] + 1).or_default().push((sid(a), sid(b), k));
            }
            let frames: Vec<(u32, Vec<(Sk, Sk, u32)>)> = frames.into_iter().collect();
            crate::storage::edges::write_test_edges(&dir, &frames, &pairs).expect("the test tree");
            TestTree { dir, layers, wins }
        }

        /// The store up to `horizon`, and its win seeds.
        pub(crate) fn open(&self, horizon: u32) -> (EdgeStore<Fixed>, Vec<(Sk, u32)>) {
            let store = EdgeStore::open(&self.dir, horizon).expect("open");
            let wins = self.wins.iter().map(|&k| (sid(k), self.layers[k as usize])).collect();
            (store, wins)
        }

        pub(crate) fn win_ids(&self) -> Vec<Sk> {
            let mut v: Vec<Sk> = self.wins.iter().map(|&k| sid(k)).collect();
            v.sort_unstable();
            v
        }
    }

    /// A random transfer on one axis.
    pub(crate) fn random_transfer(r: &mut dyn FnMut(u32) -> u32) -> Transfer<Fixed16> {
        let cut = 1 + r(CIRCLE - 1);
        let guard = match r(3) {
            0 => Seg { lo: 0, hi: CIRCLE },
            1 => Seg { lo: 0, hi: cut },
            _ => Seg { lo: cut, hi: CIRCLE },
        };
        // A translation keeping the guard inside the circle.
        let act = if r(5) == 0 { Act::Const(r(CIRCLE)) } else { Act::Mono(r(CIRCLE - guard.hi + guard.lo + 1) as i32 - guard.lo as i32) };
        Transfer { guard, act }
    }

    /// A random graph from node 0: `n` nodes, `3n` edges, layers the BFS
    /// distances (unreachable nodes' edges dropped), wins a third of the
    /// others reached.
    pub(crate) fn random_graph(r: &mut dyn FnMut(u32) -> u32, n: u32) -> (Vec<u32>, Vec<(u32, u32, Transfer<Fixed16>, Transfer<Fixed16>)>, Vec<u32>) {
        let mut edges: Vec<_> = (0..n * 3).map(|_| (r(n), r(n), random_transfer(r), random_transfer(r))).collect();
        let mut dist = vec![u32::MAX; n as usize];
        dist[0] = 0;
        for _ in 0..n {
            for e in &edges {
                if dist[e.0 as usize] != u32::MAX && dist[e.0 as usize] + 1 < dist[e.1 as usize] {
                    dist[e.1 as usize] = dist[e.0 as usize] + 1;
                }
            }
        }
        edges.retain(|e| dist[e.0 as usize] != u32::MAX);
        let wins: Vec<u32> = (1..n).filter(|&i| dist[i as usize] != u32::MAX && r(3) == 0).collect();
        (dist, edges, wins)
    }

    /// `W` by its definition, every node at every frame: a win's the torus
    /// from its layer on, any other's the union of its out-edges' pulls of
    /// the next frame's (from its layer on), by node and frame.
    pub(crate) fn definition(layers: &[u32], edges: &[(u32, u32, Transfer<Fixed16>, Transfer<Fixed16>)], wins: &[u32], horizon: u32) -> Vec<Vec<Option<Region<Fixed16>>>> {
        let n = layers.len();
        let mut want: Vec<Vec<Option<Region<Fixed16>>>> = vec![vec![None; n]; horizon as usize + 1];
        for t in (0..=horizon).rev() {
            for i in 0..n as u32 {
                if layers[i as usize] == u32::MAX || layers[i as usize] > t {
                    continue;
                }
                want[t as usize][i as usize] = if wins.contains(&i) {
                    Some(Region::full())
                } else if t < horizon {
                    let mut pieces = Vec::new();
                    for e in edges.iter().filter(|e| e.0 == i) {
                        if let Some(r) = &want[t as usize + 1][e.1 as usize] {
                            r.as_ref().pull(e.2, e.3, &mut pieces);
                        }
                    }
                    Some(Region::from_pieces(&mut pieces, &mut Vec::new())).filter(|r| !r.is_empty())
                } else {
                    None
                };
            }
        }
        want
    }

    /// The push backward over the recorded in-edges equals the definition
    /// (every node recomputed at every frame) on random graphs, and its
    /// support is exactly the nodes with a set somewhere.
    #[test]
    fn the_push_backward_is_the_definition() {
        let mut r = rng(11);
        let mut sets = 0;
        for _ in 0..60 {
            let n = 4 + r(20);
            let (layers, edges, wins) = random_graph(&mut r, n);
            let horizon = 4 + r(6);
            let want = definition(&layers, &edges, &wins, horizon);
            let tree = TestTree::new("def", layers.clone(), &edges, wins.clone());
            let (store, seeds) = tree.open(horizon);
            // Rounds of a few in-edges, a target at a time: the step's
            // sets folded round by round.
            let mut b = Backward::new(&store, store.pairs(), &seeds, horizon, 2).with_rounds(1 + r(4) as usize);
            for t in (0..horizon).rev() {
                b.step(t).expect("a step");
            }
            let w = b.finish().expect("backward");
            let spilled = tree.dir.join("spill");
            assert_eq!(w.len(), backward(&store, store.pairs(), &seeds, horizon, 2, Some(&spilled)).expect("backward").len(), "rounds or not, spilled or not, the same support");
            assert!(!spilled.exists(), "the scratch files are gone once mapped");
            for i in 0..n {
                let node = w.index(sid(i));
                assert_eq!(node.is_some(), (0..=horizon).any(|t| want[t as usize][i as usize].is_some()), "node {i}: in the support iff it has a set");
                for t in 0..=horizon {
                    let got = node.and_then(|k| w.at(t, k));
                    assert_eq!(got, want[t as usize][i as usize].as_ref().map(Region::as_ref), "t {t} node {i}");
                    sets += got.is_some() as usize;
                }
            }
        }
        assert!(sets > 200, "only {sets} non-empty sets over the cases");
    }
}
