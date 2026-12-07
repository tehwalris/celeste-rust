//! EDGE BUNDLES (plans/architecture.md, "The recorded graph"): the
//! recorded edges as stored, ID-free. A BUNDLE is the edges of one source
//! STATE KEY (shape and key: every cell of it) into one TARGET KEY at one
//! transfer and one cell offset, inside one target region: `(source shape
//! and key, transfer, offset, target key) -> mask` over the TARGET region's
//! cells (an edge into target cell `c` leaves source cell `c - offset`).
//!
//! A BLOCK holds a target region's bundles (a frame's, or a segment): its
//! distinct target keys and source (shape, key)s sorted and delta-coded
//! (its dictionaries; ranks, not ids), its GROUPS (mask, offset, transfer:
//! few), then the records BY SOURCE - a count a source, then two columns,
//! each record's group (its source's in order: deltas) and its target - zstd
//! -1 at rest. Made for the
//! forward to write (no sort of the whole block) and to skip sources in;
//! small because a source's groups are its neighbours' (~1 B a bundle).

use anyhow::{anyhow, ensure, Result};

use super::codec::{get_varint, get_varint128, narrow, put_varint, put_varint128, wide};
use super::visited::Key;
use crate::storage::cells::{GRID, NO_CELL};

/// One bundle; `mask` over the target region's 64 cells.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct Bundle {
    pub(crate) s_shape: u32,
    pub(crate) s_key: Key,
    /// The global transfer id (`edges::XferTable`).
    pub(crate) x: u32,
    /// The cell offset (`offset`).
    pub(crate) o: u32,
    pub(crate) t_key: Key,
    pub(crate) mask: u64,
}


/// The offset codes: target cell minus source cell, `(dx + 1024) << 11 |
/// (dy + 1024)`, between two cells (below `TO_NONE`); into `NO_CELL`,
/// `TO_NONE | source cell` (the target's cell cannot give it back); out of
/// `NO_CELL` `FROM_NONE`; `NONE_NONE` for neither.
pub(crate) const TO_NONE: u32 = 1 << 22;
pub(crate) const FROM_NONE: u32 = 1 << 23;
pub(crate) const NONE_NONE: u32 = 1 << 24;

/// The offset code of an edge from cell `s` into cell `t`.
#[inline]
pub(crate) fn offset(s: u32, t: u32) -> u32 {
    match (s == NO_CELL, t == NO_CELL) {
        (false, false) => {
            let g = GRID as u32;
            let dx = (t % g) as i32 - (s % g) as i32;
            let dy = (t / g) as i32 - (s / g) as i32;
            ((dx + 1024) as u32) << 11 | (dy + 1024) as u32
        }
        (false, true) => TO_NONE | s,
        (true, false) => FROM_NONE,
        (true, true) => NONE_NONE,
    }
}

/// The source cell of an edge into cell `t` at offset code `o`.
#[inline]
pub(crate) fn source_cell(t: u32, o: u32) -> u32 {
    if o < TO_NONE {
        let g = GRID as i32;
        let (dx, dy) = ((o >> 11) as i32 - 1024, (o & 2047) as i32 - 1024);
        ((t as i32 / g - dy) * g + (t as i32 % g - dx)) as u32
    } else if o & !(TO_NONE - 1) == TO_NONE {
        o & (TO_NONE - 1)
    } else {
        NO_CELL
    }
}

/// A cell-to-cell offset code `o` (below `TO_NONE`) from target slot
/// `t_slot` back to source slot `s_slot` (neither `NO_CELL`'s) as ONE SHIFT
/// `k` of the regions' 8 x 8 grids (source index = target index + `k`): the
/// target cells whose source is in the source region, and `k`; `None`: none.
#[inline]
pub(crate) fn shift_into(t_slot: u32, s_slot: u32, o: u32) -> Option<(u64, i32)> {
    debug_assert!(o < TO_NONE && t_slot != crate::storage::cells::NO_CELL_SLOT && s_slot != crate::storage::cells::NO_CELL_SLOT);
    let (side, pr) = (crate::storage::cells::SIDE as i32, crate::storage::cells::PER_ROW);
    let (dx, dy) = ((o >> 11) as i32 - 1024, (o & 2047) as i32 - 1024);
    // A source cell is its target cell plus (ddx, ddy) in the regions' grids.
    let ddx = ((t_slot % pr) as i32 - (s_slot % pr) as i32) * side - dx;
    let ddy = ((t_slot / pr) as i32 - (s_slot / pr) as i32) * side - dy;
    if ddx.abs() >= side || ddy.abs() >= side {
        return None;
    }
    // The columns and rows the shift moves off the grid.
    const COL: u64 = 0x0101_0101_0101_0101;
    let cols = if ddx >= 0 { (0xffu64 << (8 - ddx)) & 0xff } else { (1u64 << -ddx) - 1 } * COL;
    let rows = match ddy {
        0 => 0,
        d if d > 0 => !0u64 << (8 * (8 - d)),
        d => (1u64 << (8 * -d)) - 1,
    };
    Some((!(cols | rows), 8 * ddy + ddx))
}

/// Cells `m` moved by `k` (`shift_into`; `m` inside its cells).
#[inline]
pub(crate) fn shift(m: u64, k: i32) -> u64 {
    if k >= 0 {
        m << k
    } else {
        m >> -k
    }
}

/// An offset in a block: `(dx + 8) << 4 | (dy + 8)` for |d| <= 7 (never 0),
/// else 0 and the code as a varint.
#[inline]
pub(crate) fn put_off(out: &mut Vec<u8>, o: u32) {
    if o < TO_NONE {
        let (dx, dy) = ((o >> 11) as i32 - 1024, (o & 2047) as i32 - 1024);
        if dx.abs() <= 7 && dy.abs() <= 7 {
            out.push(((dx + 8) << 4 | (dy + 8)) as u8);
            return;
        }
    }
    out.push(0);
    put_varint(out, o as u64);
}

#[inline]
pub(crate) fn get_off(b: &[u8], pos: &mut usize) -> u32 {
    let x = b[*pos];
    *pos += 1;
    if x != 0 {
        let (dx, dy) = ((x >> 4) as i32 - 8, (x & 15) as i32 - 8);
        ((dx + 1024) as u32) << 11 | (dy + 1024) as u32
    } else {
        get_varint(b, pos) as u32
    }
}

/// The EDGES of a record or bundle: of its target cells `mask` (target
/// region slot `t_slot`) at offset `o`, `f(local, target cell, source cell)`
/// each.
#[inline]
pub(crate) fn edges(mask: u64, t_slot: u32, o: u32, mut f: impl FnMut(u32, u32, u32)) {
    for c in super::layer::bits(mask) {
        let t = crate::storage::cells::cell(t_slot, c);
        f(c, t, source_cell(t, o));
    }
}

/// A block's dictionaries: the target keys, then the sources, each sorted
/// and delta-coded (a source's shape as `shape + 1`, or 0 for the previous
/// one's, its key raw or as a delta).
fn write_dicts(t: &[(Key, u32)], s: &[((u32, Key), u32)], out: &mut Vec<u8>) {
    put_varint(out, t.len() as u64);
    let mut prev = 0u128;
    for (i, &(k, _)) in t.iter().enumerate() {
        let w = wide(k);
        put_varint128(out, if i == 0 { w } else { w - prev });
        prev = w;
    }
    put_varint(out, s.len() as u64);
    let (mut ps, mut pk) = (0u32, 0u128);
    for (i, &((shape, k), _)) in s.iter().enumerate() {
        let w = wide(k);
        if i > 0 && shape == ps {
            out.push(0);
            put_varint128(out, w - pk);
        } else {
            put_varint(out, shape as u64 + 1);
            put_varint128(out, w);
        }
        (ps, pk) = (shape, w);
    }
}

/// What many of a block's records share.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Group {
    pub(crate) mask: u64,
    pub(crate) o: u32,
    pub(crate) x: u32,
}

/// The bytes of a column of values below `n`.
fn width(n: usize) -> usize {
    if n <= 1 << 16 {
        2
    } else {
        4
    }
}

/// The low 32 bits of `v`, all below `n`, as a column.
fn put_column(out: &mut Vec<u8>, v: &[u64], n: usize) {
    let (at, w) = (out.len(), width(n));
    out.resize(at + w * v.len(), 0);
    match w {
        2 => out[at..].chunks_exact_mut(2).zip(v).for_each(|(b, &x)| b.copy_from_slice(&(x as u16).to_le_bytes())),
        _ => out[at..].chunks_exact_mut(4).zip(v).for_each(|(b, &x)| b.copy_from_slice(&(x as u32).to_le_bytes())),
    }
}

/// A bundle (24 B) naming its target and source by their index in lists: a
/// `Part`'s, or a block's dictionaries.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Ub {
    pub(crate) t: u32,
    pub(crate) s: u32,
    pub(crate) x: u32,
    pub(crate) o: u32,
    pub(crate) mask: u64,
}

/// Bundles to encode, distinct in a block: their targets (keys; each one
/// some bundle's) and sources, and the global ids of the transfers from
/// `new_x` on.
#[derive(Clone, Copy)]
pub(crate) struct Part<'a> {
    pub(crate) targets: &'a [(Key, u64)],
    pub(crate) sources: &'a [(u32, Key)],
    pub(crate) bundles: &'a [Ub],
    pub(crate) new_x: u32,
    pub(crate) x_ids: &'a [u32],
}

/// The block encoder, its scratch reused block to block.
#[derive(Default)]
pub(crate) struct Encoder {
    /// The block's targets and sources numbered as met; per part's target
    /// its number, then its rank (`NONE`: not the block's).
    t_id: rustc_hash2::FxHashMap<Key, u32>,
    t_keys: Vec<(Key, u32)>,
    t_of: Vec<u32>,
    s_id: rustc_hash2::FxHashMap<(u32, Key), u32>,
    sources: Vec<((u32, Key), u32)>,
    /// The part's sources' numbers, each bundle's.
    s_of: Vec<u32>,
    b_s: Vec<u32>,
    /// Per source its records' count, then its next one's place.
    at: Vec<u32>,
    groups: Vec<Group>,
    /// Per hash the last group made of it: a group another took the place
    /// of is made again.
    cache: Vec<u32>,
    /// The records by source, `group << 32 | target`.
    recs: Vec<u64>,
    /// Per group its number, as the sources meet them; and back.
    number: Vec<u32>,
    order: Vec<u32>,
    /// The records' groups: a byte each, a delta in its source's run; those
    /// past a byte (it is 255) as varints.
    g: Vec<u8>,
    g_wide: Vec<u8>,
}

/// `Encoder::cache`'s slots.
const CACHE_BITS: u32 = 10;

const NONE: u32 = u32::MAX;

impl Encoder {
    /// Buffers back to default if one has room for more than `keep` bundles.
    pub(crate) fn bound(&mut self, keep: usize) {
        if self.b_s.capacity() > keep || self.t_id.capacity() > keep || self.s_id.capacity() > keep {
            *self = Encoder::default();
        }
    }

    /// The bundles of `parts` into the target keys `take` says as a raw
    /// block into `out` (cleared): its bundles, its edges.
    pub(crate) fn encode(&mut self, parts: &[Part], take: impl Fn(Key) -> bool, out: &mut Vec<u8>) -> Result<(u32, u64)> {
        out.clear();
        self.t_id.clear();
        self.s_id.clear();
        self.groups.clear();
        self.t_keys.clear();
        self.sources.clear();
        for v in [&mut self.t_of, &mut self.b_s, &mut self.at] {
            v.clear();
        }
        let mut edges = 0u64;
        for p in parts {
            let first = self.t_of.len();
            for &(key, _) in p.targets {
                let n = self.t_keys.len() as u32;
                let t = if take(key) { *self.t_id.entry(key).or_insert(n) } else { NONE };
                if t == n {
                    self.t_keys.push((key, n));
                }
                self.t_of.push(t);
            }
            let t_of = &self.t_of[first..];
            self.s_of.clear();
            self.s_of.resize(p.sources.len(), NONE);
            self.b_s.extend(p.bundles.iter().map(|b| {
                if t_of[b.t as usize] == NONE {
                    return NONE;
                }
                let s = &mut self.s_of[b.s as usize];
                if *s == NONE {
                    let n = self.sources.len() as u32;
                    *s = *self.s_id.entry(p.sources[b.s as usize]).or_insert(n);
                    if *s == n {
                        self.sources.push((p.sources[b.s as usize], n));
                        self.at.push(0);
                    }
                }
                self.at[*s as usize] += 1;
                edges += b.mask.count_ones() as u64;
                *s
            }));
        }
        // The dictionaries; the targets' ranks, each source's place.
        self.t_keys.sort_unstable();
        self.sources.sort_unstable();
        write_dicts(&self.t_keys, &self.sources, out);
        let mut rank = vec![0u32; self.t_keys.len()];
        for (r, &(_, t)) in self.t_keys.iter().enumerate() {
            rank[t as usize] = r as u32;
        }
        for t in self.t_of.iter_mut().filter(|t| **t != NONE) {
            *t = rank[*t as usize];
        }
        let mut n = 0u32;
        for &(_, s) in &self.sources {
            let at = &mut self.at[s as usize];
            put_varint(out, *at as u64);
            (*at, n) = (n, n + *at);
        }
        // The records, placed by source.
        self.cache.resize(1 << CACHE_BITS, 0);
        self.recs.resize(n as usize, 0);
        let (mut t_of, mut b_s) = (&self.t_of[..], &self.b_s[..]);
        for p in parts {
            for (b, &s) in p.bundles.iter().zip(b_s) {
                if s == NONE {
                    continue;
                }
                let x = match b.x.checked_sub(p.new_x) {
                    None => b.x,
                    Some(l) => *p.x_ids.get(l as usize).ok_or_else(|| anyhow!("a bundle's transfer {} has no global id", b.x))?,
                };
                let group = Group { mask: b.mask, o: b.o, x };
                let h = (b.mask ^ (b.o as u64) << 40 ^ (x as u64) << 8).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> (64 - CACHE_BITS);
                let g = &mut self.cache[h as usize];
                if self.groups.get(*g as usize) != Some(&group) {
                    *g = self.groups.len() as u32;
                    self.groups.push(group);
                }
                let at = &mut self.at[s as usize];
                self.recs[*at as usize] = (*g as u64) << 32 | t_of[b.t as usize] as u64;
                *at += 1;
            }
            (t_of, b_s) = (&t_of[p.targets.len()..], &b_s[p.bundles.len()..]);
        }
        // The groups numbered again as the sources meet them, a source's
        // records in their order: alike its neighbours'.
        self.order.clear();
        self.number.clear();
        self.number.resize(self.groups.len(), NONE);
        self.g.clear();
        self.g_wide.clear();
        let mut first = 0usize;
        for &(_, s) in &self.sources {
            let end = self.at[s as usize] as usize;
            let run = &mut self.recs[first..end];
            for r in run.iter_mut() {
                let number = &mut self.number[(*r >> 32) as usize];
                if *number == NONE {
                    *number = self.order.len() as u32;
                    self.order.push((*r >> 32) as u32);
                }
                *r = (*number as u64) << 32 | *r & 0xffff_ffff;
            }
            run.sort_unstable();
            let mut prev = 0u64;
            self.g.extend(run.iter().map(|r| {
                let d = (r >> 32) - prev;
                prev = r >> 32;
                if d >= 255 {
                    put_varint(&mut self.g_wide, d);
                }
                d.min(255) as u8
            }));
            first = end;
        }
        let groups = || self.order.iter().map(|&g| self.groups[g as usize]);
        put_varint(out, self.groups.len() as u64);
        groups().for_each(|g| out.extend_from_slice(&g.mask.to_le_bytes()));
        groups().for_each(|g| put_off(out, g.o));
        groups().for_each(|g| put_varint(out, g.x as u64));
        out.extend_from_slice(&self.g);
        put_column(out, &self.recs, self.t_keys.len());
        out.extend_from_slice(&self.g_wide);
        Ok((n, edges))
    }
}

/// `bundles` (distinct) as a part: its targets, sources and bundles.
#[cfg(test)]
#[allow(clippy::type_complexity)]
pub(crate) fn part_of(bundles: &[Bundle]) -> (Vec<(Key, u64)>, Vec<(u32, Key)>, Vec<Ub>) {
    let (mut targets, mut sources): (Vec<(Key, u64)>, Vec<(u32, Key)>) = bundles.iter().map(|b| ((b.t_key, 0), (b.s_shape, b.s_key))).unzip();
    targets.sort_unstable();
    targets.dedup();
    targets.reverse();
    sources.sort_unstable();
    sources.dedup();
    sources.reverse();
    let ubs = bundles.iter().map(|b| Ub { t: targets.binary_search_by(|x| (b.t_key, 0).cmp(x)).unwrap() as u32, s: sources.binary_search_by(|x| (b.s_shape, b.s_key).cmp(x)).unwrap() as u32, x: b.x, o: b.o, mask: b.mask }).collect();
    (targets, sources, ubs)
}

/// A block, its dictionaries and groups read; its records (a source's
/// `starts[s]..starts[s + 1]` of the columns) where they are asked for.
pub(crate) struct Block<'a> {
    pub(crate) t_keys: Vec<Key>,
    pub(crate) sources: Vec<(u32, Key)>,
    pub(crate) groups: Vec<Group>,
    starts: Vec<u32>,
    /// The groups, as deltas in a source's run; those past a byte, and per
    /// source its first of them.
    deltas: &'a [u8],
    wide: Vec<u32>,
    wide_at: Vec<u32>,
    t: &'a [u8],
}

impl<'a> Block<'a> {
    pub(crate) fn open(raw: &'a [u8]) -> Result<Self> {
        let mut pos = 0usize;
        let nt = get_varint(raw, &mut pos) as usize;
        let mut t_keys = Vec::with_capacity(nt);
        let mut prev = 0u128;
        for i in 0..nt {
            let d = get_varint128(raw, &mut pos);
            prev = if i == 0 { d } else { prev + d };
            t_keys.push(narrow(prev));
        }
        let ns = get_varint(raw, &mut pos) as usize;
        let mut sources = Vec::with_capacity(ns);
        let (mut ps, mut pk) = (0u32, 0u128);
        for _ in 0..ns {
            let tag = get_varint(raw, &mut pos);
            let d = get_varint128(raw, &mut pos);
            if tag == 0 {
                pk += d;
            } else {
                (ps, pk) = (tag as u32 - 1, d);
            }
            sources.push((ps, narrow(pk)));
        }
        let mut starts = vec![0u32];
        let mut n = 0u32;
        for _ in 0..ns {
            n += get_varint(raw, &mut pos) as u32;
            starts.push(n);
        }
        let ng = get_varint(raw, &mut pos) as usize;
        ensure!(raw.len() - pos >= 8 * ng, "an edge block ends in its groups");
        let mut groups: Vec<Group> = raw[pos..pos + 8 * ng].chunks_exact(8).map(|m| Group { mask: u64::from_le_bytes(m.try_into().expect("8 bytes")), o: 0, x: 0 }).collect();
        pos += 8 * ng;
        groups.iter_mut().for_each(|g| g.o = get_off(raw, &mut pos));
        groups.iter_mut().for_each(|g| g.x = get_varint(raw, &mut pos) as u32);
        let (n, w) = (n as usize, width(nt));
        ensure!(raw.len() - pos >= n + w * n, "an edge block ends in its records");
        let (deltas, rest) = raw[pos..].split_at(n);
        let (t, _) = rest.split_at(w * n);
        pos += n + w * n;
        let mut wide = Vec::new();
        while pos < raw.len() {
            wide.push(get_varint(raw, &mut pos) as u32);
        }
        let mut wide_at = Vec::with_capacity(ns);
        let mut at = 0u32;
        for run in starts.windows(2) {
            wide_at.push(at);
            at += deltas[run[0] as usize..run[1] as usize].iter().filter(|&&d| d == 255).count() as u32;
        }
        ensure!(pos == raw.len() && at as usize == wide.len(), "an edge block did not decode to its end");
        Ok(Block { t_keys, sources, groups, starts, deltas, wide, wide_at, t })
    }

    /// Every record, by source.
    pub(crate) fn records(&self, mut f: impl FnMut(&Ub)) {
        for s in 0..self.sources.len() as u32 {
            for (g, t) in self.run(s) {
                let Group { mask, o, x } = self.groups[g as usize];
                f(&Ub { s, t, x, o, mask });
            }
        }
    }

    /// Source `s`'s records: each one's group and target.
    pub(crate) fn run(&self, s: u32) -> impl ExactSizeIterator<Item = (u32, u32)> + '_ {
        let w = width(self.t_keys.len());
        let run = self.starts[s as usize] as usize..self.starts[s as usize + 1] as usize;
        let mut wide = self.wide[self.wide_at[s as usize] as usize..].iter();
        let mut g = 0u32;
        self.deltas[run.clone()].iter().zip(self.t[w * run.start..w * run.end].chunks_exact(w)).map(move |(&d, t)| {
            g += if d < 255 { d as u32 } else { *wide.next().expect("a delta past a byte") };
            let t = match *t {
                [a, b] => u16::from_le_bytes([a, b]) as u32,
                _ => u32::from_le_bytes(t.try_into().expect("4 bytes")),
            };
            (g, t)
        })
    }

    /// Its records' count.
    pub(crate) fn records_len(&self) -> usize {
        self.deltas.len()
    }

    /// Every bundle, keys resolved.
    pub(crate) fn bundles(&self, mut f: impl FnMut(Bundle)) {
        self.records(|r| {
            let (s_shape, s_key) = self.sources[r.s as usize];
            f(Bundle { s_shape, s_key, x: r.x, o: r.o, t_key: self.t_keys[r.t as usize], mask: r.mask });
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lcg(v: &mut u64) -> u64 {
        crate::testutil::lcg(v) >> 11
    }

    /// Offsets round-trip between cells, into and out of `NO_CELL`, and in
    /// a block at any distance.
    #[test]
    fn offsets_give_the_source_back() {
        let g = GRID as u32;
        for (s, t) in [(0, 0), (5 + 7 * g, 6 + 7 * g), (100 * g + 3, 90 * g + 510), (g * g - 1, 0), (3, NO_CELL), (NO_CELL, 77), (NO_CELL, NO_CELL)] {
            let o = offset(s, t);
            assert_eq!(source_cell(t, o), s, "{s} -> {t}");
            let mut b = Vec::new();
            put_off(&mut b, o);
            let mut pos = 0;
            assert_eq!(get_off(&b, &mut pos), o);
            assert_eq!(pos, b.len());
        }
        let mut b = Vec::new();
        put_off(&mut b, offset(5, 6));
        assert_eq!(b.len(), 1, "a near offset is one byte");
    }

    /// `shift_into` and `shift` are `source_cell` cell by cell: every cell
    /// of a mask shifted to its source when all of them stay in the source
    /// region (the cells `shift_into` names), refused otherwise.
    #[test]
    fn shift_into_shifts_the_grid() {
        let mut v = 11u64;
        let (mut some, mut none) = (0, 0);
        for _ in 0..20000 {
            let t_slot = (lcg(&mut v) % (crate::storage::cells::SLOTS as u64 - 1)) as u32;
            let (rx, ry) = ((t_slot % crate::storage::cells::PER_ROW) as i32, (t_slot / crate::storage::cells::PER_ROW) as i32);
            let s_slot = ((ry + (lcg(&mut v) % 3) as i32 - 1).clamp(0, crate::storage::cells::PER_ROW as i32 - 1) * crate::storage::cells::PER_ROW as i32 + (rx + (lcg(&mut v) % 3) as i32 - 1).clamp(0, crate::storage::cells::PER_ROW as i32 - 1)) as u32;
            let (dx, dy) = ((lcg(&mut v) % 17) as i32 - 8, (lcg(&mut v) % 17) as i32 - 8);
            let o = ((dx + 1024) as u32) << 11 | (dy + 1024) as u32;
            let mut mask = lcg(&mut v) & lcg(&mut v) & lcg(&mut v);
            if lcg(&mut v) % 2 == 0 {
                // Only the cells whose source is in the region.
                mask &= (0..64u32).filter(|&c| crate::storage::cells::slot_local(source_cell(crate::storage::cells::cell(t_slot, c), o)).0 == s_slot).fold(0, |m, c| m | 1u64 << c);
            }
            if mask == 0 {
                continue;
            }
            let each: Option<u64> = (0..64u32).filter(|&c| mask >> c & 1 != 0).try_fold(0u64, |m, c| {
                let (slot, local) = crate::storage::cells::slot_local(source_cell(crate::storage::cells::cell(t_slot, c), o));
                (slot == s_slot).then_some(m | 1u64 << local)
            });
            match shift_into(t_slot, s_slot, o).filter(|&(inside, _)| mask & !inside == 0).map(|(_, k)| (shift(mask, k), k)) {
                Some((src, k)) => {
                    assert_eq!(Some(src), each, "slots {t_slot} {s_slot} offset ({dx}, {dy}) mask {mask:x}");
                    for c in (0..64u32).filter(|&c| mask >> c & 1 != 0) {
                        assert_eq!(crate::storage::cells::slot_local(source_cell(crate::storage::cells::cell(t_slot, c), o)).1 as i32, c as i32 + k);
                    }
                    some += 1;
                }
                None => {
                    assert!(each.is_none(), "slots {t_slot} {s_slot} offset ({dx}, {dy}) mask {mask:x}: refused");
                    none += 1;
                }
            }
        }
        assert!(some > 1000 && none > 1000, "{some} shifted, {none} refused");
    }

    /// A block decodes to its bundles, wide keys and shapes included;
    /// compression round-trips.
    #[test]
    fn blocks_round_trip() {
        let mut v = 7u64;
        let mut z = super::super::file::compressor().unwrap();
        let mut d = zstd::bulk::Decompressor::new().unwrap();
        let mut enc = Encoder::default();
        for (n, xs) in [(3000usize, 300), (100_000, 2), (1, 1), (0, 1), (500, 1)] {
            let mut bundles: Vec<Bundle> = (0..n)
                .map(|i| {
                    let s_shape = (lcg(&mut v) % 3) as u32;
                    let s_key = if i % 97 == 0 { (lcg(&mut v), lcg(&mut v)) } else { (0, lcg(&mut v) % 50) };
                    let t_key = if i % 89 == 0 { (1 << 40, lcg(&mut v)) } else { (0, lcg(&mut v) % 400) };
                    let (sc, tc) = ((lcg(&mut v) % (GRID as u64 * GRID as u64 + 1)) as u32, (lcg(&mut v) % 64) as u32);
                    let mask = if xs < 10 { 1 } else { lcg(&mut v) | 1 };
                    Bundle { s_shape, s_key, x: (lcg(&mut v) % xs) as u32, o: if xs < 10 { offset(sc % 4, tc % 4) } else { offset(sc, tc) }, t_key, mask }
                })
                .collect();
            bundles.sort_unstable();
            bundles.dedup_by_key(|b| (b.s_shape, b.s_key, b.x, b.o, b.t_key));
            let mut shuffled = bundles.clone();
            shuffled.sort_unstable_by_key(|b| b.t_key.1.wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ b.s_key.1);
            let mut raw = Vec::new();
            let (targets, sources, ubs) = part_of(&shuffled);
            // In two parts, of one list each.
            let part = |bundles| Part { targets: &targets, sources: &sources, bundles, new_x: u32::MAX, x_ids: &[] };
            let parts = [part(&ubs[..n / 3]), part(&ubs[n / 3..])];
            assert_eq!(enc.encode(&parts, |_| true, &mut raw).unwrap(), (bundles.len() as u32, bundles.iter().map(|b| b.mask.count_ones() as u64).sum()));
            let stored = super::super::file::compress(&raw, &mut z).unwrap();
            let mut back = Vec::new();
            super::super::file::decompress(&stored, raw.len(), &mut d, &mut back).unwrap();
            assert_eq!(back, raw);
            let blk = Block::open(&back).unwrap();
            let mut got = Vec::new();
            blk.bundles(|b| got.push(b));
            got.sort_unstable();
            assert_eq!(got, bundles);
            assert_eq!(blk.records_len(), bundles.len());
            // A used encoder writes what a new one does.
            let mut fresh = Vec::new();
            Encoder::default().encode(&parts, |_| true, &mut fresh).unwrap();
            assert_eq!(fresh, raw);
            // Only the taken targets' bundles.
            let take = |k: Key| k.1 % 3 == 0;
            enc.encode(&parts, take, &mut raw).unwrap();
            got.clear();
            Block::open(&raw).unwrap().bundles(|b| got.push(b));
            got.sort_unstable();
            assert_eq!(got, bundles.iter().copied().filter(|b| take(b.t_key)).collect::<Vec<_>>());
        }
    }
}
