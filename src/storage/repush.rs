//! THE RE-PUSHES of a wave (plans/architecture.md "The forward: hulls and
//! storage"): the frontier's OLD states' grown hulls pushed along their
//! recorded edges, read by TARGET - a unit is whole segments of the edge file
//! of the states' layer + 1, their records looked up by source.

use anyhow::Result;

use super::bundle::{self, TO_NONE};
use super::cells::{self, NO_CELL_SLOT, PER_ROW, SIDE, SLOTS};
use super::edges::{Decoder, EdgeFiles, XferTable};
use super::frontier::{ByLayer, OldLayer};
use super::layer::bits;
use super::route::Chunk;
use super::set::ahead;
use super::stats::S;
use super::unit::UnitSink;
use super::visited::{Key, VisitedSet};
use crate::search::hull::{AccOf, PushCache};
use crate::search::rem::Rem;

/// Bundles per unit (whole segments: one more may pass it).
const UNIT: usize = 1 << 16;

/// A RE-PUSH UNIT: for the `layer`th list of old states, whole segments
/// `(target region, segment)` of the edge file of the layer's next frame
/// (`frame`), about `UNIT` bundles.
pub(super) struct Unit {
    layer: usize,
    frame: u32,
    segs: Vec<(u32, u32)>,
    pub(super) bundles: usize,
}

/// What a wave's re-push units read: its old states, per layer its entries by
/// region, and the tree's edge files.
pub(super) struct Olds<'a, N: Rem> {
    layers: &'a ByLayer<N>,
    regions: Vec<ByRegion>,
    files: &'a EdgeFiles,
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

impl<'a, N: Rem> Olds<'a, N> {
    pub(super) fn new(layers: &'a ByLayer<N>, files: &'a EdgeFiles, threads: usize) -> Self {
        Olds { layers, regions: crate::par::map(layers, threads, by_region), files }
    }

    /// The units: per layer of old states, the segments of every target
    /// region their source regions reach at the layer's next frame (the edge
    /// file's source index), in order, cut into units of whole segments.
    pub(super) fn units(&self) -> Vec<Unit> {
        let mut out = Vec::new();
        for (layer, (old, sources)) in self.layers.iter().zip(&self.regions).enumerate() {
            let frame = old.layer as u32 + 1;
            let mut targets: Vec<u32> = sources.iter().flat_map(|(r, _)| self.files.targets_of(frame, *r)).copied().collect();
            targets.sort_unstable();
            targets.dedup();
            let mut unit = Unit { layer, frame, segs: Vec::new(), bundles: 0 };
            for t in targets {
                for (k, seg) in self.files.segments(frame, t).iter().enumerate() {
                    unit.segs.push((t, k as u32));
                    unit.bundles += seg.bundles as usize;
                    if unit.bundles >= UNIT {
                        out.push(std::mem::replace(&mut unit, Unit { layer, frame, segs: Vec::new(), bundles: 0 }));
                    }
                }
            }
            if !unit.segs.is_empty() {
                out.push(unit);
            }
        }
        out
    }

    /// The old entries of layer `li` that are `sources` of a block whose edges
    /// leave the regions `from`, into `out`: each one's place there, its own in
    /// the layer; sorted. Both sides are by key, and either may be the short
    /// one: each is searched from where the last find was.
    fn join(&self, li: usize, from: &[u32], sources: &[(u32, Key)], out: &mut Vec<(u32, u32)>) {
        let (layer, by) = (&self.layers[li], &self.regions[li]);
        out.clear();
        // The last region's shape, and its sources (mostly every region's).
        let (mut shape, mut of_shape) = (u32::MAX, 0usize);
        for &r in from {
            let Ok(i) = by.binary_search_by_key(&r, |x| x.0) else { continue };
            if shape != r / SLOTS {
                shape = r / SLOTS;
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
}

/// A re-push unit's pushes by target (route, key): its cells' merged hulls,
/// a run of `slots` by cell (moved to the end, capacity doubled, when full).
#[derive(Default)]
struct CellAccs<N: Rem> {
    idx: rustc_hash2::FxHashMap<(u32, Key), u32>,
    /// Per target: (route, key, cells), (its run's start, its capacity).
    targets: Vec<(u32, Key, u64)>,
    runs: Vec<(u32, u32)>,
    slots: Vec<AccOf<N>>,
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

    /// The pushes as worker `worker`'s chunks of unit `unit`, one a route (no
    /// bundles: the edges are recorded).
    #[inline(never)]
    fn chunks(&self, unit: u32, worker: u32) -> Vec<Chunk<N>> {
        let mut order: Vec<u32> = (0..self.targets.len() as u32).collect();
        order.sort_unstable_by_key(|&t| self.targets[t as usize].0);
        let mut chunks: Vec<Chunk<N>> = Vec::new();
        let none: std::sync::Arc<[(u32, Key)]> = Vec::new().into();
        for of_route in order.chunk_by(|a, b| self.targets[*a as usize].0 == self.targets[*b as usize].0) {
            let (mut targets, mut pushes) = (Vec::new(), Vec::new());
            for (&t, place) in of_route.iter().zip(0..) {
                let (_, key, cells) = self.targets[t as usize];
                targets.push((key, cells));
                let run = &self.slots[self.runs[t as usize].0 as usize..];
                pushes.extend(bits(cells).zip(run).map(|(cell, h)| (place, cell as u8, *h)));
            }
            chunks.push(Chunk { route: self.targets[of_route[0] as usize].0, unit, worker, targets, pushes, sources: none.clone(), bundles: Vec::new(), src_regions: Vec::new() });
        }
        chunks
    }
}

/// A worker's, kept from unit to unit.
#[derive(Default)]
pub(super) struct Scratch<N: Rem> {
    dec: Decoder,
    accs: CellAccs<N>,
    /// Per segment target its unit target (`u32::MAX`: none yet), its full
    /// cells.
    t_of: Vec<u32>,
    full: Vec<u64>,
    /// Pushes by (hull, last pushed hull, transfer).
    cache: PushCache<N>,
    /// The segment's `shifts_of`, per offset its own (from, how many); its
    /// groups' of them, per group its own (`MAX`: not asked yet).
    shifts: Vec<Shift>,
    of_offset: rustc_hash2::FxHashMap<u32, (usize, usize)>,
    leaves: Vec<Shift>,
    of_group: Vec<std::ops::Range<u32>>,
    /// The segment's sources that are old entries (`Olds::join`).
    joined: Vec<(u32, u32)>,
}

/// ONE RE-PUSH UNIT, the wave's `u`th: its segments each read whole, their
/// edges from the layer's old states push the grown hulls (`Hull::push_grown`:
/// only where an image grows), level -1 dropping as at an emission. The pushes
/// merge order-free, so it pushes what a read by source would.
#[inline(never)]
pub(super) fn run<N: Rem>(olds: &Olds<N>, u: u32, unit: &Unit, visited: &VisitedSet<N>, xfers: &XferTable<N>, sink: &mut UnitSink<'_, N>, sc: &mut Scratch<N>) -> Result<()> {
    let (layer, frame) = (&olds.layers[unit.layer], unit.frame);
    sink.begin(u);
    sc.accs.clear();
    let (mut edges, mut grown_records) = (0u64, 0u64);
    for &(region, k) in &unit.segs {
        let seg = olds.files.segments(frame, region)[k as usize];
        let blk = sc.dec.open(&seg)?;
        sink.stats.add(S::RepushSegments, 1);
        sink.stats.add(S::RepushRaw, seg.raw as u64);
        sink.stats.add(S::RepushRecords, blk.records_len() as u64);
        let (t_shape, t_slot) = (visited.shape_hash(region / SLOTS), region % SLOTS);
        let Scratch { accs, cache, t_of, full, shifts, of_offset, leaves, of_group, joined, .. } = sc;
        olds.join(unit.layer, olds.files.sources_of(frame, region), &blk.sources, joined);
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
        let dropped = (0..64u32).filter(|&c| (t_slot != NO_CELL_SLOT || c == 0) && sink.minus_one_drop(t_shape, cells::cell(t_slot, c))).fold(0u64, |a, c| a | 1u64 << c);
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
            grown_records += run.len() as u64;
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
                            leaves.push(Shift { cells: bundle::shift(cells, x.k), ..*x });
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
                    for s_local in bits(x.cells & grown & bundle::shift(grows, x.k)) {
                        edges += 1;
                        let [hull, was] = layer.hulls[first as usize + (grown & ((1u64 << s_local) - 1)).count_ones() as usize];
                        let acc = cache.get(hull, was, group.x, |a| {
                            hull.push_grown(&was, &xfers.pairs[group.x as usize], a);
                        });
                        if acc.is_empty() {
                            continue;
                        }
                        if unit_t == u32::MAX {
                            let route = *route.get_or_insert_with(|| sink.routes.id(t_shape, t_slot));
                            unit_t = accs.target(route, blk.t_keys[t as usize]);
                            t_of[t as usize] = unit_t;
                        }
                        accs.merge(unit_t, (s_local as i32 - x.k) as u32, acc);
                    }
                }
            }
        }
    }
    sink.stats.add(S::RepushEdges, edges);
    sink.stats.add(S::RepushGrown, grown_records);
    sink.outbox.extend(sc.accs.chunks(u, sink.worker));
    Ok(())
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
    let (dx, dy) = ((s % PER_ROW) as i32 - (t % PER_ROW) as i32, (s / PER_ROW) as i32 - (t / PER_ROW) as i32);
    (t != NO_CELL_SLOT && s != NO_CELL_SLOT && dx.abs() <= 1 && dy.abs() <= 1).then(|| (3 * (dy + 1) + dx + 1) as usize)
}

/// The edges into target slot `t_slot` at offset `o`, by the source slot
/// they leave: between grid regions one shift of the grid a slot
/// (`bundle::shift_into`), into or out of `NO_CELL` one an edge.
fn shifts_of(t_slot: u32, o: u32, mut f: impl FnMut(Shift)) {
    let none = t_slot == NO_CELL_SLOT;
    let mut shift = |slot: u32, cells: u64, k: i32| f(Shift { slot, at: around(t_slot, slot).map_or(9, |at| at as u8), cells, k });
    if o < TO_NONE && !none {
        source_slots(t_slot, o, shift);
    } else {
        bundle::edges(if none { 1 } else { !0 }, t_slot, o, |c, _, s_cell| {
            let (slot, local) = cells::slot_local(s_cell);
            shift(slot, 1 << c, local as i32 - c as i32);
        });
    }
}

/// The source slots (at most four, grid regions) that edges at the
/// cell-to-cell offset code `o` into target slot `t_slot` leave:
/// `f(slot, the target cells whose source is there, the shift to them)`
/// (`bundle::shift_into`).
fn source_slots(t_slot: u32, o: u32, mut f: impl FnMut(u32, u64, i32)) {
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
            if let Some((inside, k)) = bundle::shift_into(t_slot, sl, o) {
                f(sl, inside, k);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `source_slots` partitions a target region's cells as `source_cell`
    /// does: every cell whose source is in a grid region is in exactly one
    /// slot's mask, its source there at its index plus the slot's shift.
    #[test]
    fn source_slots_are_the_cells_sources() {
        use crate::storage::bundle::{offset, source_cell};
        use crate::storage::cells::{cell, slot_local};
        let mut v = 0x9e37_79b9_7f4a_7c15;
        let mut next = || crate::testutil::xorshift(&mut v);
        for _ in 0..20000 {
            let t_slot = (next() % (PER_ROW as u64 * PER_ROW as u64)) as u32;
            let (dx, dy) = ((next() % 41) as i32 - 20, (next() % 41) as i32 - 20);
            // The offset code of (dx, dy), from a target cell whose source is
            // on the grid.
            let g = cells::GRID;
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
}
