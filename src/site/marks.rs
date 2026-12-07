//! THE MARKS RECORD of a search (`search::result::marks_path`) read in place:
//! a marks file is mapped, never loaded; sorted by state, so a region's
//! marked states are a merge of its keys with the rows at its cells
//! (`each_marked`), which no other region reads (frame by frame would map the
//! whole file). An 82 GB tree with 431M marks peaks at 1.6 GB of heap, where
//! loading it all took 96 GB.

use anyhow::Result;
use rustc_hash::FxHashMap;
use std::path::Path;

use celeste_engine::exact::Key;

use crate::storage::layer::bits;

/// One marked state `(shape, cell, key)`, as the frame rows are keyed.
type MarkId = (u64, u32, Key);

/// A marks file, mapped, read in place: `save_marks`' rows `(shape, cell,
/// k0, k1, dist)` (32 B each, SORTED by state), then the horizon.
pub(crate) struct MarksMap {
    map: crate::storage::file::Mapped,
    pub(crate) rows: usize,
}

/// Bytes of the value before the first row: the bincode `Vec` length.
const MARKS_ROWS_AT: usize = 8;

impl MarksMap {
    /// The marks file at `path`, in arithmetic `arith` (its tree's: a file
    /// of another is refused).
    pub(crate) fn open(path: &Path, arith: crate::settings::Arith) -> Result<Self> {
        let map = crate::with_arith!(arith, N => crate::storage::file::open_value::<N>(path))?;
        let payload = map.header_bytes();
        anyhow::ensure!(payload.len() >= 8, "{}: too short for a marks file", path.display());
        let n = u64::from_le_bytes(payload[0..8].try_into().unwrap());
        let body = payload.len() as u64 - 8;
        // The rows, the horizon, then the tree's key space.
        anyhow::ensure!(n.checked_mul(32).and_then(|b| b.checked_add(4)).is_some_and(|b| b <= body), "{}: {n} rows do not fit {body} payload bytes", path.display());
        Ok(MarksMap { map, rows: n as usize })
    }

    fn u64_at(&self, i: usize, o: usize) -> u64 {
        let a = MARKS_ROWS_AT + i * 32 + o;
        u64::from_le_bytes(self.map.header_bytes()[a..a + 8].try_into().unwrap())
    }

    fn u32_at(&self, i: usize, o: usize) -> u32 {
        let a = MARKS_ROWS_AT + i * 32 + o;
        u32::from_le_bytes(self.map.header_bytes()[a..a + 4].try_into().unwrap())
    }

    fn at(&self, i: usize) -> (u64, u32) {
        (self.u64_at(i, 0), self.u32_at(i, 8))
    }

    fn key(&self, i: usize) -> Key {
        (self.u64_at(i, 12), self.u64_at(i, 20))
    }

    fn id(&self, i: usize) -> MarkId {
        let (shape, cell) = self.at(i);
        (shape, cell, self.key(i))
    }

    /// The horizon less the row's frame (its last in W, or reached in W).
    pub(crate) fn dist(&self, i: usize) -> u32 {
        self.u32_at(i, 28)
    }

    /// Unmap the resident pages of rows `a..b` (the page cache keeps them),
    /// so a scan does not hold what it has read.
    fn release(&self, a: usize, b: usize) -> Result<()> {
        self.map.release(&self.map.header_bytes()[MARKS_ROWS_AT + a * 32..MARKS_ROWS_AT + b * 32])
    }
}

/// Rows of a marks file per chunk of its parallel scan (the tests' files
/// are cut every few rows).
const MARKS_CHUNK: usize = if cfg!(test) { 3 } else { 1 << 20 };

/// A marked set, SCANNED: its marks file and each `(shape, cell)`'s rows.
pub(crate) struct MarkedSet {
    pub(crate) m: MarksMap,
    cells: FxHashMap<(u64, u32), (usize, usize)>,
}

/// A marks file scanned in parallel chunks: the set and its `(cell, dist,
/// count)` by (dist, cell). Refuses rows not strictly ascending by state
/// (the order `each_marked`'s merge needs).
pub(crate) fn scan_marks(m: MarksMap, path: &Path, threads: usize) -> Result<(MarkedSet, Vec<(u32, u32, u32)>)> {
    let parts = crate::par::Pool::new(threads).map(m.rows.div_ceil(MARKS_CHUNK), |c| {
        let (a, b) = (c * MARKS_CHUNK, ((c + 1) * MARKS_CHUNK).min(m.rows));
        let mut hist: FxHashMap<(u32, u32), u32> = FxHashMap::default();
        // The chunk's runs of one (shape, cell): (shape, cell), start, end.
        let mut runs: Vec<((u64, u32), usize, usize)> = Vec::new();
        let mut prev = a.checked_sub(1).map(|p| m.id(p));
        for r in a..b {
            let id = m.id(r);
            anyhow::ensure!(prev < Some(id), "{}: row {r} is not after row {} (a marks file is sorted by state, each state once)", path.display(), r.wrapping_sub(1));
            prev = Some(id);
            *hist.entry((m.dist(r), id.1)).or_default() += 1;
            match runs.last_mut() {
                Some(run) if run.0 == (id.0, id.1) => run.2 = r + 1,
                _ => runs.push(((id.0, id.1), r, r + 1)),
            }
        }
        m.release(a, b)?;
        Ok((hist, runs))
    })?;
    let mut hist: FxHashMap<(u32, u32), u32> = FxHashMap::default();
    let mut cells: FxHashMap<(u64, u32), (usize, usize)> = FxHashMap::default();
    for (h, runs) in parts {
        for (dc, n) in h {
            *hist.entry(dc).or_default() += n;
        }
        // A run cut by the chunks continues the previous chunk's last.
        for (at, a, b) in runs {
            cells.entry(at).and_modify(|r| r.1 = b).or_insert((a, b));
        }
    }
    let mut v: Vec<(u32, u32, u32)> = hist.into_iter().map(|((d, c), n)| (c, d, n)).collect();
    v.sort_unstable_by_key(|&(c, d, _)| (d, c));
    Ok((MarkedSet { m, cells }, v))
}

/// The first `i` in `lo..hi` with `!before(i)`, else `hi` (`before` true on
/// a prefix): probes `lo`, `lo + 1`, `lo + 3`, ... then halves, so a
/// forward cursor pays the log of its step, not of the range.
fn gallop(lo: usize, hi: usize, before: impl Fn(usize) -> bool) -> usize {
    let (mut a, mut step) = (lo, 1usize);
    let mut b = loop {
        let p = a + (step - 1);
        if p >= hi {
            break hi;
        }
        if !before(p) {
            break p;
        }
        a = p + 1;
        step *= 2;
    };
    while a < b {
        let mid = a + (b - a) / 2;
        if before(mid) {
            a = mid + 1;
        } else {
            b = mid;
        }
    }
    a
}

/// A marked set's rows at each local cell of one storage region: `lo..hi`
/// per local (empty where none), `live` the locals with rows.
pub(crate) struct CellRows {
    lo: [usize; 64],
    hi: [usize; 64],
    live: u64,
}

impl CellRows {
    /// The rows of `shape` at the cells `locals` of region slot `slot`.
    pub(crate) fn of(set: &MarkedSet, shape: u64, slot: u32, locals: u64) -> CellRows {
        let mut out = CellRows { lo: [0; 64], hi: [0; 64], live: 0 };
        for local in bits(locals) {
            if let Some(&(a, b)) = set.cells.get(&(shape, crate::storage::cells::cell(slot, local))) {
                (out.lo[local as usize], out.hi[local as usize]) = (a, b);
                out.live |= 1 << local;
            }
        }
        out
    }

    /// Unmap the rows' pages (a region's cells are its own: no other region
    /// reads them).
    pub(crate) fn release(&self, m: &MarksMap) -> Result<()> {
        for l in bits(self.live) {
            m.release(self.lo[l as usize], self.hi[l as usize])?;
        }
        Ok(())
    }
}

/// `f(local, row)` for every state of one region block a marked set holds: a
/// MERGE of the entries with `rows`, both ascending by key, galloping.
pub(crate) fn each_marked(m: &MarksMap, rows: &CellRows, keys: &[Key], masks: &[u64], mut f: impl FnMut(usize, usize)) {
    let (mut lo, hi, mut live) = (rows.lo, &rows.hi, rows.live);
    for (key, &mask) in keys.iter().zip(masks) {
        if live == 0 {
            break;
        }
        for l in bits(mask & live) {
            let l = l as usize;
            let i = gallop(lo[l], hi[l], |i| m.key(i) < *key);
            lo[l] = i;
            if i < hi[l] && m.key(i) == *key {
                f(l, i);
                lo[l] = i + 1;
            }
            if lo[l] == hi[l] {
                live &= !(1 << l);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `gallop` is `partition_point` from any start, at every range and
    /// threshold.
    #[test]
    fn gallop_finds_the_first_index_past_a_prefix() {
        for lo in 0..6 {
            for hi in lo..70 {
                for t in lo..=hi {
                    assert_eq!(gallop(lo, hi, |i| i < t), t, "lo {lo} hi {hi} threshold {t}");
                }
            }
        }
    }

    /// A marks file read in place: its rows by (dist, cell), a region's
    /// marked states per cell (a key marked at one cell or shape is not at
    /// another), against a set on random regions; an unsorted file refused.
    #[test]
    fn marks_files_merge_with_a_regions_keys() {
        let dir = crate::testutil::TestDir::new("ui-marks");
        std::fs::create_dir_all(&dir).unwrap();
        let save = |name: &str, rows: &[((u64, u64), u32, u64, u16)]| {
            let path = dir.join(name);
            let rows: std::collections::BTreeSet<_> = rows.iter().map(|&(key, cell, shape, deadline)| crate::frame::mark_row(shape, key, cell, deadline, 9)).collect();
            crate::frame::save_marks::<celeste_core::arith::Fixed>(&path, rows.into_iter().collect(), 9, &Default::default()).unwrap();
            scan_marks(MarksMap::open(&path, crate::settings::Arith::Fixed).unwrap(), &path, 2).unwrap()
        };
        let slot = 5u32;
        let c = |local: u32| crate::storage::cells::cell(slot, local);
        // dist = the horizon (9) minus the deadline.
        let (a, by_cell_dist) = save("a.bin", &[((1, 2), c(3), 7, 9), ((5, 6), c(3), 7, 9), ((1, 2), c(4), 7, 8), ((1, 2), c(3), 8, 9)]);
        assert_eq!(a.m.rows, 4);
        assert_eq!(by_cell_dist, vec![(c(3), 0, 3), (c(4), 1, 1)], "sorted by (dist, cell)");
        assert_eq!(a.cells.len(), 3, "rows at (7, 3), (7, 4), (8, 3)");
        let keys = [(1, 2), (3, 3), (5, 6)];
        let masks = [1 << 3 | 1 << 4 | 1 << 9, 1 << 3, 1 << 4];
        let marked = |m: &MarkedSet, shape: u64, slot: u32, keys: &[Key], masks: &[u64]| {
            let mut n = [0u32; 64];
            each_marked(&m.m, &CellRows::of(m, shape, slot, u64::MAX), keys, masks, |l, _| n[l] += 1);
            n
        };
        let got = marked(&a, 7, slot, &keys, &masks);
        assert_eq!((got[3], got[4], got[9], got.iter().sum::<u32>()), (1, 1, 0, 2), "(5, 6) is marked at cell 3, held at 4");
        let got = marked(&a, 8, slot, &keys, &masks);
        assert_eq!((got[3], got.iter().sum::<u32>()), (1, 1), "shape 8 has (1, 2) at cell 3 only");

        // Random regions of two shapes over three slots against the set.
        let mut x = 0x9e3779b97f4a7c15u64;
        let mut rnd = move || crate::testutil::xorshift(&mut x);
        let mut regions = Vec::new();
        let mut rows = Vec::new();
        for shape in [3u64, 11] {
            for slot in [0u32, 1, 9] {
                let mut keys: Vec<Key> = (0..300).map(|_| (rnd() % 4, rnd() % 64)).collect();
                keys.sort_unstable();
                keys.dedup();
                let masks: Vec<u64> = keys.iter().map(|_| rnd() & rnd() | 1 << (rnd() % 64)).collect();
                for (k, &m) in keys.iter().zip(&masks) {
                    for l in bits(m).filter(|_| rnd() % 3 == 0) {
                        rows.push((*k, crate::storage::cells::cell(slot, l), shape, 9));
                    }
                }
                // Rows at cells the region does not hold, and of keys it lacks.
                rows.push(((9, 9), crate::storage::cells::cell(slot, 0), shape, 9));
                rows.push(((0, 1000), crate::storage::cells::cell(slot, 63), shape, 9));
                regions.push((shape, slot, keys, masks));
            }
        }
        let want: rustc_hash::FxHashSet<(u64, u32, Key)> = rows.iter().map(|&(k, c, s, _)| (s, c, k)).collect();
        let (m, _) = save("r.bin", &rows);
        for (shape, slot, keys, masks) in &regions {
            let got = marked(&m, *shape, *slot, keys, masks);
            for l in 0..64 {
                let n = keys.iter().zip(masks).filter(|(k, &mk)| mk >> l & 1 == 1 && want.contains(&(*shape, crate::storage::cells::cell(*slot, l), **k))).count();
                assert_eq!(got[l as usize] as usize, n, "shape {shape} slot {slot} cell {l}");
            }
        }

        // Out of order: refused.
        let bad = dir.join("bad.bin");
        let rows: Vec<crate::frame::MarkRow> = vec![(7, 3, 5, 6, 0), (7, 3, 1, 2, 0)];
        crate::storage::file::save_value::<celeste_core::arith::Fixed, _>(&bad, &(rows, 9u32, celeste_engine::exact::KeySpace::<celeste_core::arith::Fixed>::default().to_additions())).unwrap();
        assert!(scan_marks(MarksMap::open(&bad, crate::settings::Arith::Fixed).unwrap(), &bad, 2).is_err());
    }
}
