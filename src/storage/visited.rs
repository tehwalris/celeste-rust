//! THE VISITED SET: every state the forward has reached, PACKED tables
//! (`set::RegionSet`; a state's layer and hull, none for a full hull: it
//! never grows nor is pushed again) with the shapes it numbered and its key
//! space. READ-ONLY during a wave (the seal walks it: `set::Cursor`); the
//! frame's end merges in its new states and grown hulls (`absorb`).

use crate::search::hull::HullOf;
use anyhow::Result;
use rustc_hash::FxHashMap;

use super::cells;
use super::set::{Block, Change, PackedTable, PlainTable, RegionSet, Table, Upserted};
use super::region_of;
use crate::search::rem::Rem;

pub(crate) use super::set::StateInfo;
/// A state's EXACT packed key within its shape (`celeste_engine::exact`).
pub(crate) use celeste_engine::exact::Key;
use celeste_engine::exact::KeySpace;

/// Blocks a run of an `absorb` takes (a big region's runs go apart, on
/// every thread: a big room's biggest region holds ~2000 blocks).
const RUN_BLOCKS: usize = 64;

/// The shapes (index -> hash, in the order the tree numbered them), the
/// states (by `storage::region_of`), the key space.
#[derive(Clone)]
pub struct VisitedSet<N: Rem> {
    pub keys: KeySpace<N>,
    shapes: Vec<u64>,
    shape_idx: FxHashMap<u64, u32>,
    set: RegionSet<PackedTable>,
}

/// One part of what `VisitedSet::absorb` takes in: a region's new entries
/// (their hulls in the table's state order) at a layer, and its grown
/// states (`Old`s or `Grown`s, by key and cell).
pub(crate) struct Part<'a, N: Rem, G> {
    pub(crate) region: u32,
    pub(crate) new: &'a PlainTable,
    pub(crate) hulls: &'a [HullOf<N>],
    pub(crate) grown: &'a [G],
    pub(crate) layer: u16,
}

/// A visited-set snapshot's magic (`VisitedSet::write_snapshot`).
const SNAPSHOT: &[u8; 4] = b"CVSS";

impl<N: Rem> VisitedSet<N> {
    pub(crate) fn new() -> Self {
        VisitedSet { keys: KeySpace::new(), shapes: Vec::new(), shape_idx: FxHashMap::default(), set: RegionSet::default() }
    }

    /// Forget every state, keeping the key space and the shapes
    /// (`wave::one_frame`: a seed's successor equal to the seed is new).
    pub(crate) fn forget_states(&mut self) {
        self.set = RegionSet::default();
    }

    pub(crate) fn shape_index(&self, shape: u64) -> Option<u32> {
        self.shape_idx.get(&shape).copied()
    }

    pub(crate) fn shape_hash(&self, idx: u32) -> u64 {
        self.shapes[idx as usize]
    }

    pub fn shapes(&self) -> &[u64] {
        &self.shapes
    }

    /// Number `shape` (the next index) unless it has one; its index.
    pub(crate) fn add_shape(&mut self, shape: u64) -> u32 {
        if let Some(&i) = self.shape_idx.get(&shape) {
            return i;
        }
        let i = self.shapes.len() as u32;
        self.shapes.push(shape);
        self.shape_idx.insert(shape, i);
        i
    }

    /// A shape's index from the tree's record (a resume): it must be the next.
    pub(crate) fn restore_shape(&mut self, idx: u32, shape: u64) -> Result<()> {
        match self.shape_idx.get(&shape) {
            Some(&i) => anyhow::ensure!(i == idx, "shape {shape:016x} numbered {i} and {idx}"),
            None => {
                anyhow::ensure!(idx as usize == self.shapes.len(), "shape {shape:016x} numbered {idx}, the next is {}", self.shapes.len());
                self.add_shape(shape);
            }
        }
        Ok(())
    }

    /// The region of `(shape, slot)`, if the shape is numbered.
    #[inline]
    pub(crate) fn region(&self, shape: u64, slot: u32) -> Option<u32> {
        self.shape_index(shape).map(|s| region_of(s, slot))
    }

    /// Region `region`'s packed table, if any state is held there.
    #[inline]
    pub(crate) fn table(&self, region: u32) -> Option<&PackedTable> {
        self.set.table(region)
    }

    /// State `(region, key, local)`'s layer and hull (`None`: full, or absent).
    pub(crate) fn state(&self, region: u32, key: Key, local: u32) -> Option<StateInfo<N>> {
        self.table(region)?.info(key, local)
    }

    /// The states with a layer and hull stored (not full).
    pub(crate) fn infos(&self) -> u64 {
        self.set.tables().iter().map(|t| t.1.infos()).sum()
    }

    /// FRAMES' states in (the forward's frame end; a resume's batch of frame
    /// files): `parts`, by region, a region's in frame order - each its NEW
    /// entries (a plain table, of a numbered shape) with their hulls in its
    /// state order, at its `layer`, and its GROWN states (held already, or
    /// new in an earlier part; sorted) with their new hulls. A state's last
    /// part decides its layer and hull. Returns what it did (`held_new`: 0,
    /// the new are new).
    pub(crate) fn absorb<G: Copy + Into<super::hulls::Grown<N>> + Sync>(&mut self, parts: &[Part<'_, N, G>], threads: usize) -> Result<Upserted> {
        // Per part its new entries' first states (their hulls' places).
        let starts: Vec<Vec<u32>> = crate::par::map(parts, threads, |p| -> Result<Vec<u32>> {
            let mut at = Vec::with_capacity(p.new.len() + 1);
            let mut n = 0u32;
            for m in p.new.masks() {
                at.push(n);
                n += m.count_ones();
            }
            at.push(n);
            anyhow::ensure!(n as usize == p.hulls.len(), "region {}: {n} new states, {} hulls", p.region, p.hulls.len());
            Ok(at)
        })
        .into_iter()
        .collect::<Result<_>>()?;
        // A part's new entries and grown states with keys in [lo, hi)
        // (`None`: unbounded).
        let within = |k: usize, lo: Option<Key>, hi: Option<Key>| {
            let p = &parts[k];
            let e = |key: Option<Key>, end: usize| key.map_or(end, |key| p.new.lower_bound(key));
            let g = |key: Option<Key>, end: usize| key.map_or(end, |key| p.grown.partition_point(|&o| o.into().sk.key < key));
            (e(lo, 0)..e(hi, p.new.len()), g(lo, 0)..g(hi, p.grown.len()))
        };
        // A run: a region's parts, its keys' range, the blocks held there.
        struct Run {
            region: u32,
            parts: std::ops::Range<usize>,
            lo: Option<Key>,
            hi: Option<Key>,
            blocks: Vec<Block>,
            weight: usize,
        }
        let mut runs: Vec<Run> = Vec::new();
        let mut first = 0usize;
        for of_region in parts.chunk_by(|a, b| a.region == b.region) {
            let (region, ks) = (of_region[0].region, first..first + of_region.len());
            first = ks.end;
            anyhow::ensure!(runs.last().is_none_or(|r| r.region < region), "absorbed parts not by region");
            anyhow::ensure!(((region / cells::SLOTS) as usize) < self.shapes.len(), "an absorbed region {region} of no numbered shape");
            let mut blocks = self.set.table_mut(region).take_blocks().into_iter().peekable();
            let mut lo = None;
            loop {
                let run: Vec<Block> = blocks.by_ref().take(RUN_BLOCKS).collect();
                let hi = blocks.peek().map(Block::first);
                let changes = |k: usize| {
                    let (e, g) = within(k, lo, hi);
                    (starts[k][e.end] - starts[k][e.start]) as usize + g.len()
                };
                let weight = ks.clone().map(changes).sum::<usize>() + run.len() * super::set::PACK_ENTRIES;
                runs.push(Run { region, parts: ks.clone(), lo, hi, blocks: run, weight });
                lo = hi;
                if hi.is_none() {
                    break;
                }
            }
        }
        // Each run makes its own changes (all held at once they take 32 B a
        // state).
        let changes = |r: &Run| -> Result<Vec<Change<N>>> {
            let mut out: Vec<Change<N>> = Vec::new();
            for k in r.parts.clone() {
                let (e, g) = within(k, r.lo, r.hi);
                let (p, states) = (&parts[k], starts[k][e.start] as usize..starts[k][e.end] as usize);
                out.reserve(states.len() + g.len());
                let from = out.len();
                // The new states and the grown ones, merged by state.
                let mut grown = p.grown[g]
                    .iter()
                    .map(|&o| {
                        let o: super::hulls::Grown<N> = o.into();
                        Change { key: o.sk.key, cell: o.sk.local, info: Some(StateInfo { hull: o.hull, layer: o.layer }), new: false }
                    })
                    .peekable();
                let mut hulls = p.hulls[states].iter();
                for x in e {
                    let key = p.new.key(x as u32);
                    for cell in super::layer::bits(p.new.mask(x as u32)) {
                        let cell = cell as u8;
                        while let Some(g) = grown.next_if(|g| (g.key, g.cell) < (key, cell)) {
                            out.push(g);
                        }
                        out.push(Change { key, cell, info: Some(StateInfo { hull: *hulls.next().expect("counted above"), layer: p.layer }), new: true });
                    }
                }
                out.extend(grown);
                anyhow::ensure!(out[from..].is_sorted_by(|a, b| (a.key, a.cell) < (b.key, b.cell)), "region {}: a state new and grown at once, or grown states not by key and cell", p.region);
            }
            if r.parts.len() == 1 {
                return Ok(out);
            }
            // By state, a state's in part order (stable), its last kept (NEW
            // where any was: new twice, the state stored twice).
            out.sort_by_key(|c| (c.key, c.cell));
            let mut twice = false;
            out.dedup_by(|c, l| {
                let same = (l.key, l.cell) == (c.key, c.cell);
                if same {
                    twice |= l.new && c.new;
                    *l = Change { new: l.new || c.new, ..*c };
                }
                same
            });
            anyhow::ensure!(!twice, "region {}: a state stored twice", r.region);
            Ok(out)
        };
        let done = crate::par::Pool::new(threads).map_mut(&mut runs, |r| r.weight as u64, |_, r| {
            let blocks = std::mem::take(&mut r.blocks);
            super::set::upsert_blocks(blocks, &changes(r)?)
        })?;
        let mut total = Upserted::default();
        let mut done = runs.iter().zip(done).peekable();
        while let Some((r, (mut blocks, n))) = done.next() {
            total += n;
            while let Some((_, (more, n))) = done.next_if(|x| x.0.region == r.region) {
                blocks.extend(more);
                total += n;
            }
            *self.set.table_mut(r.region) = PackedTable::of_blocks(blocks)?;
        }
        Ok(total)
    }

    pub(crate) fn len(&self) -> usize {
        self.set.states() as usize
    }

    pub fn entries(&self) -> usize {
        self.set.entries()
    }

    pub fn alloc_bytes(&self) -> usize {
        self.set.alloc_bytes()
    }

    /// THE SNAPSHOT of the packed tables to `path` (a fixture's fast load:
    /// `frame::restore_visited`'s base): a `storage::file` of the tree's
    /// format, its header the states, the infos and the tables' heads.
    pub(crate) fn write_snapshot(&self, path: &std::path::Path) -> Result<()> {
        let (tables, bytes) = self.set.snapshot();
        let head = (self.len() as u64, self.infos(), tables);
        super::file::write(path, super::file::magic::<N>(SNAPSHOT), super::file::FORMAT_VERSION, &head, |w| bytes.iter().try_for_each(|b| Ok(w.write_all(b)?)))?;
        Ok(())
    }

    /// The packed tables replaced by the snapshot at `path`, its counts
    /// checked.
    pub(crate) fn read_snapshot(&mut self, path: &std::path::Path, threads: usize) -> Result<()> {
        let file = super::file::Mapped::open(path, super::file::magic::<N>(SNAPSHOT), super::file::FORMAT_VERSION, &format!("a visited-set snapshot of the {} arithmetic", N::NAME))?;
        let (len, infos, tables): (u64, u64, super::set::SnapshotTables) = file.header()?;
        self.set = super::set::RegionSet::of_snapshot(tables, &file, threads)?;
        anyhow::ensure!((self.len() as u64, self.infos()) == (len, infos), "{}: {} states and {} infos read, {len} and {infos} written", path.display(), self.len(), self.infos());
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::search::hull::Hull;
    use crate::storage::hulls::Grown;
    use crate::storage::Sk;
    use celeste_core::arith::Fixed;

    /// Frames absorbed, in turn or at once (a resume's batch), leave what a
    /// map of their states holds: a region of several runs of blocks, each
    /// frame's new keys between, before and past those held, and held states
    /// grown in every run. A state new twice is refused.
    #[test]
    fn absorbed_frames_are_what_a_map_holds() {
        let region = 5;
        let hull = |x: u64| Hull::from_bytes(&(x.wrapping_mul(0x9e37_79b9_7f4a_7c15) & 0x7fff_7fff_7fff_7fff).to_le_bytes());
        let n = 3 * (RUN_BLOCKS * super::super::set::PACK_ENTRIES) as u64;
        let mut model: std::collections::BTreeMap<(Key, u8), StateInfo<Fixed>> = Default::default();
        let mut frames: Vec<(PlainTable, Vec<HullOf<Fixed>>, Vec<Grown<Fixed>>)> = Vec::new();
        // Per frame its keys `(0, off + 6 k)`, every `step`th k.
        for (layer, (off, step)) in [(6, 1), (1, 71), (9, 89)].into_iter().enumerate() {
            let layer = layer as u16;
            let grown: Vec<Grown<Fixed>> = model.iter().step_by(41).map(|(&(key, local), i)| Grown { sk: Sk { region, key, local }, layer: i.layer, hull: hull(key.1 + 3) }).collect();
            let keys: Vec<Key> = (0..n + layer as u64).step_by(step).map(|k| (0, off + k * 6 + layer as u64 % 2)).collect();
            let table = PlainTable::from_sorted(keys.clone(), keys.iter().map(|k| 0b101 << (k.1 % 60)).collect()).unwrap();
            let states: Vec<(Key, u8)> = table.iter().flat_map(|(key, mask)| crate::storage::layer::bits(mask).map(move |c| (key, c as u8))).collect();
            let hulls: Vec<HullOf<Fixed>> = (0..states.len() as u64).map(|i| hull(i + 500 * layer as u64)).collect();
            model.extend(grown.iter().map(|g| ((g.sk.key, g.sk.local), StateInfo { hull: g.hull, layer: g.layer })));
            model.extend(states.into_iter().zip(&hulls).map(|(s, &hull)| (s, StateInfo { hull, layer })));
            frames.push((table, hulls, grown));
        }
        let parts: Vec<Part<Fixed, Grown<Fixed>>> = frames.iter().enumerate().map(|(layer, (new, hulls, grown))| Part { region, new, hulls, grown, layer: layer as u16 }).collect();
        for at_once in [1, parts.len()] {
            let mut v = VisitedSet::new();
            v.add_shape(9);
            let added: u64 = parts.chunks(at_once).map(|p| v.absorb(p, 8).unwrap()).map(|n| n.added - n.held_new).sum();
            assert_eq!((v.len(), added as usize), (model.len(), model.len()));
            let mut c = v.table(region).unwrap().cursor::<Fixed>();
            for (&(key, cell), &info) in &model {
                assert_eq!(c.seek(key).unwrap().and_then(|e| e.info(cell as u32)), Some(info), "{key:?} cell {cell}");
            }
            assert_eq!(v.absorb(&parts[..1], 8).unwrap().held_new as usize, parts[0].hulls.len(), "a state held already");
        }
        let mut v = VisitedSet::new();
        v.add_shape(9);
        let twice = [0, 1].map(|layer| Part { layer, ..parts[0] });
        assert!(v.absorb(&twice, 8).is_err(), "a state new twice");
    }
}
