//! THE ONE STATE SET (plans/architecture.md, "The forward"): per storage
//! region a TABLE of entries (exact key, cell mask) SORTED by key, in one
//! of two forms:
//!
//!   * PLAIN: keys and masks in arrays: the frontier, a frame read back, the
//!     next layer;
//!   * PACKED: zstd BLOCKS of about `PACK_ENTRIES` entries, column by
//!     column, each state with its INFO (`StateInfo`; none for a full hull:
//!     its entry's BARE cells): the visited set, ~3 B a state.

use crate::search::hull::HullOf;
use anyhow::{anyhow, ensure, Result};

use super::codec::{get_varint, get_varint128, narrow, put_varint, put_varint128, wide};
use super::visited::Key;
use super::Sk;
use crate::search::rem::Rem;
use celeste_core::pico8_num::Pico8Num as P8;

/// A state's LAYER (the frame that first reached and expanded it), HULL so far.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct StateInfo<N: Rem> {
    pub(crate) hull: HullOf<N>,
    pub(crate) layer: u16,
}

impl<N: Rem> StateInfo<N> {
    /// Is its hull the whole torus (then it is not stored: a bare cell)?
    #[inline]
    pub(crate) fn is_full(&self) -> bool {
        self.hull.is_full()
    }
}

/// Entries a packed block holds, at most.
pub(crate) const PACK_ENTRIES: usize = 1024;

/// A PLAIN table (the frontier, a frame read back, the next layer): its
/// entries by key.
#[derive(Clone, Default)]
pub(crate) struct PlainTable {
    keys: Vec<Key>,
    masks: Vec<u64>,
}

/// A PACKED table (the visited set): zstd blocks of entries with each
/// state's layer and hull, by key.
#[derive(Clone, Default)]
pub(crate) struct PackedTable {
    blocks: Vec<Block>,
}

/// What a set's tables share (`RegionSet`).
pub(crate) trait Table: Clone + Default {
    /// Its entries.
    fn len(&self) -> usize;
    fn is_empty(&self) -> bool {
        self.len() == 0
    }
    fn states(&self) -> u64;
    /// Bytes allocated (`bench frame`'s load line).
    fn bytes(&self) -> usize;
}

/// A packed BLOCK: its head, zstd; and not packed, its entries of FULL states
/// (bare cells: a quarter of them or more), by key less the block's first.
#[derive(Clone)]
pub(crate) struct Block {
    head: BlockHead,
    bytes: Box<[u8]>,
    full: Box<[(u64, u64)]>,
}

/// A packed block's key range and counts (what a lookup searches), its raw
/// bytes.
#[derive(Clone, Copy, serde::Serialize, serde::Deserialize)]
pub(crate) struct BlockHead {
    first: u128,
    last: u128,
    entries: u32,
    states: u32,
    infos: u32,
    raw: u32,
}

impl Block {
    pub(crate) fn first(&self) -> Key {
        narrow(self.head.first)
    }
}

/// A packed block DECODED: per entry its key, cells, bare cells and its
/// first info's place (`at`, one more at the end); the infos by entry, cell.
pub(crate) struct Rows<N: Rem> {
    keys: Vec<u128>,
    masks: Vec<u64>,
    bare: Vec<u64>,
    at: Vec<u32>,
    infos: Vec<StateInfo<N>>,
}

impl<N: Rem> Default for Rows<N> {
    fn default() -> Self {
        Rows { keys: Vec::new(), masks: Vec::new(), bare: Vec::new(), at: Vec::new(), infos: Vec::new() }
    }
}

impl<N: Rem> Rows<N> {
    fn clear(&mut self) {
        self.keys.clear();
        self.masks.clear();
        self.bare.clear();
        self.at.clear();
        self.at.push(0);
        self.infos.clear();
    }

    fn len(&self) -> usize {
        self.keys.len()
    }

    /// Append an entry with its infos (one per cell not bare, by cell).
    #[inline]
    fn push(&mut self, key: u128, mask: u64, bare: u64, infos: &[StateInfo<N>]) {
        debug_assert_eq!((mask & !bare).count_ones() as usize, infos.len());
        debug_assert!(self.keys.last().is_none_or(|&k| k < key), "a packed table's keys out of order");
        self.keys.push(key);
        self.masks.push(mask);
        self.bare.push(bare);
        self.infos.extend_from_slice(infos);
        self.at.push(self.infos.len() as u32);
    }

    #[inline]
    fn infos_of(&self, i: usize) -> &[StateInfo<N>] {
        &self.infos[self.at[i] as usize..self.at[i + 1] as usize]
    }

    fn encode(&self, a: usize, b: usize, raw: &mut Vec<u8>) -> Result<Block> {
        raw.clear();
        let (ia, ib) = (self.at[a] as usize, self.at[b] as usize);
        put_varint(raw, (b - a) as u64);
        put_varint(raw, (ib - ia) as u64);
        let mut prev = 0u128;
        for (k, &key) in self.keys[a..b].iter().enumerate() {
            put_varint128(raw, if k == 0 { key } else { key - prev });
            prev = key;
        }
        for &m in &self.masks[a..b] {
            raw.extend_from_slice(&m.to_le_bytes());
        }
        for &m in &self.bare[a..b] {
            put_varint(raw, m);
        }
        for i in &self.infos[ia..ib] {
            raw.extend_from_slice(&i.layer.to_le_bytes());
        }
        for i in &self.infos[ia..ib] {
            i.hull.to_bytes(raw);
        }
        ensure!(raw.len() < u32::MAX as usize, "a packed block of {} bytes", raw.len());
        let states: u32 = self.masks[a..b].iter().map(|m| m.count_ones()).sum();
        let head = BlockHead { first: self.keys[a], last: self.keys[b - 1], entries: (b - a) as u32, states, infos: (ib - ia) as u32, raw: raw.len() as u32 };
        Ok(Block { head, bytes: zstd_pack(raw)?, full: self.full(a, b) })
    }

    /// Entries `a..b`, a block's, of full states (`Block::full`): what a
    /// re-push passes over, so an entry with few, or far past the first, may
    /// be left out.
    fn full(&self, a: usize, b: usize) -> Box<[(u64, u64)]> {
        let of = |i: usize| Some((u64::try_from(self.keys[i] - self.keys[a]).ok()?, self.bare[i]));
        (a..b).filter(|&i| self.bare[i] != 0 && 4 * self.bare[i].count_ones() >= self.masks[i].count_ones()).filter_map(of).collect()
    }

    fn decode(&mut self, block: &Block, raw: &mut Vec<u8>) -> Result<()> {
        let pos = self.decode_cells(block, raw)?;
        let ni = block.head.infos as usize;
        ensure!(pos + (2 + HullOf::<N>::BYTES) * ni == raw.len(), "a packed block's infos do not match its cells");
        let (layers, hulls) = raw[pos..].split_at(2 * ni);
        self.infos.extend(layers.chunks_exact(2).zip(hulls.chunks_exact(HullOf::<N>::BYTES)).map(|(l, h)| StateInfo { layer: u16::from_le_bytes([l[0], l[1]]), hull: HullOf::<N>::from_bytes(h) }));
        Ok(())
    }

    /// `block`'s keys, cells and bare cells alone (the infos are the
    /// model's) into these rows (cleared first); where the infos start.
    fn decode_cells(&mut self, block: &Block, raw: &mut Vec<u8>) -> Result<usize> {
        self.clear();
        zstd_unpack(&block.bytes, block.head.raw as usize, raw)?;
        let (head, b) = (&block.head, &raw[..]);
        let mut pos = 0usize;
        let n = get_varint(b, &mut pos) as usize;
        let ni = get_varint(b, &mut pos) as usize;
        ensure!((n, ni) == (head.entries as usize, head.infos as usize), "a packed block of {n} entries and {ni} infos, its index says {} and {}", head.entries, head.infos);
        let mut prev = 0u128;
        for k in 0..n {
            let d = get_varint128(b, &mut pos);
            prev = if k == 0 { d } else { prev + d };
            self.keys.push(prev);
        }
        ensure!(pos + 8 * n <= b.len(), "a packed block cut short");
        self.masks.extend(b[pos..pos + 8 * n].chunks_exact(8).map(|x| u64::from_le_bytes(x.try_into().unwrap())));
        pos += 8 * n;
        let mut at = 0u32;
        for k in 0..n {
            let bare = get_varint(b, &mut pos);
            self.bare.push(bare);
            at += (self.masks[k] & !bare).count_ones();
            self.at.push(at);
        }
        ensure!(at as usize == ni, "a packed block's infos do not match its cells");
        ensure!(self.keys.first() == Some(&head.first) && self.keys.last() == Some(&head.last), "a packed block's keys are not its index's");
        Ok(pos)
    }
}

thread_local! {
    static ZSTD: std::cell::RefCell<Option<(zstd::bulk::Compressor<'static>, zstd::bulk::Decompressor<'static>)>> = const { std::cell::RefCell::new(None) };
}

/// `f` with the thread's zstd contexts (made on first use).
fn with_zstd<R>(f: impl FnOnce(&mut zstd::bulk::Compressor<'static>, &mut zstd::bulk::Decompressor<'static>) -> Result<R>) -> Result<R> {
    ZSTD.with(|z| {
        let mut z = z.borrow_mut();
        let (c, d) = match &mut *z {
            Some(x) => x,
            None => z.insert((super::file::compressor()?, zstd::bulk::Decompressor::new()?)),
        };
        f(c, d)
    })
}

fn zstd_pack(raw: &[u8]) -> Result<Box<[u8]>> {
    with_zstd(|c, _| Ok(super::file::compress(raw, c)?.into_boxed_slice()))
}

/// `bytes` decompressed into `out` (`raw` bytes; the thread's context).
fn zstd_unpack(bytes: &[u8], raw: usize, out: &mut Vec<u8>) -> Result<()> {
    with_zstd(|_, d| super::file::decompress(bytes, raw, d, out))
}

/// One change of a packed table (`upsert`): state `(key, cell)`, its info
/// (`None`: a full hull, bare), and whether it is NEW (held already: an
/// error the caller counts, `Upserted::held_new`).
#[derive(Clone, Copy, Debug)]
pub(crate) struct Change<N: Rem> {
    pub(crate) key: Key,
    pub(crate) cell: u8,
    pub(crate) info: Option<StateInfo<N>>,
    pub(crate) new: bool,
}

/// What an `upsert` did: the states it added, the NEW changes held already.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Upserted {
    pub(crate) added: u64,
    pub(crate) held_new: u64,
    /// Blocks kept as they were, decoded, and made (`stats::S::AbsorbKept` on).
    pub(crate) kept: u64,
    pub(crate) decoded: u64,
    pub(crate) made: u64,
}

impl std::ops::AddAssign for Upserted {
    fn add_assign(&mut self, o: Upserted) {
        self.added += o.added;
        self.held_new += o.held_new;
        self.kept += o.kept;
        self.decoded += o.decoded;
        self.made += o.made;
    }
}

/// An entry as a `Cursor` finds it: cells, bare cells, the others' infos.
pub(crate) struct Entry<'r, N: Rem> {
    pub(crate) mask: u64,
    pub(crate) bare: u64,
    pub(crate) infos: &'r [StateInfo<N>],
}

impl<N: Rem> Entry<'_, N> {
    /// Cell `c`'s info (`None`: not held, or bare).
    #[inline]
    pub(crate) fn info(&self, c: u32) -> Option<StateInfo<N>> {
        let with = self.mask & !self.bare;
        (with >> c & 1 == 1).then(|| self.infos[(with & ((1u64 << c) - 1)).count_ones() as usize])
    }
}

/// A packed table WALKED by ascending keys: each block decoded once, if hit.
pub(crate) struct Cursor<'a, N: Rem> {
    blocks: &'a [Block],
    b: usize,
    loaded: usize,
    i: usize,
    rows: Rows<N>,
    raw: Vec<u8>,
}

impl<'a, N: Rem> Cursor<'a, N> {
    /// The entry of key `k`, if held (keys asked in ascending order).
    pub(crate) fn seek(&mut self, k: Key) -> Result<Option<Entry<'_, N>>> {
        let w = wide(k);
        self.b += self.blocks[self.b..].partition_point(|x| x.head.last < w);
        let Some(block) = self.blocks.get(self.b) else { return Ok(None) };
        if w < block.head.first {
            return Ok(None);
        }
        if self.loaded != self.b {
            self.rows.decode(block, &mut self.raw)?;
            (self.loaded, self.i) = (self.b, 0);
        }
        self.i += self.rows.keys[self.i..].partition_point(|&x| x < w);
        let i = self.i;
        Ok((self.rows.keys.get(i) == Some(&w)).then(|| Entry { mask: self.rows.masks[i], bare: self.rows.bare[i], infos: self.rows.infos_of(i) }))
    }
}

/// A packed table's FULL states walked by ascending keys.
pub(crate) struct FullCursor<'a> {
    blocks: &'a [Block],
    i: usize,
}

impl FullCursor<'_> {
    /// Key `k`'s full cells, where they are listed (keys asked in ascending
    /// order).
    #[inline]
    pub(crate) fn seek(&mut self, k: Key) -> u64 {
        let w = wide(k);
        while self.blocks.first().is_some_and(|b| b.head.last < w) {
            (self.blocks, self.i) = (&self.blocks[1..], 0);
        }
        let Some(b) = self.blocks.first().filter(|b| b.head.first <= w) else { return 0 };
        let Ok(k) = u64::try_from(w - b.head.first) else { return 0 };
        self.i += super::wave::ahead(&b.full[self.i..], |x| x.0 < k);
        b.full.get(self.i).filter(|x| x.0 == k).map_or(0, |x| x.1)
    }
}

impl Table for PlainTable {
    fn len(&self) -> usize {
        self.keys.len()
    }
    fn states(&self) -> u64 {
        self.masks().map(|m| m.count_ones() as u64).sum()
    }
    fn bytes(&self) -> usize {
        self.keys.capacity() * std::mem::size_of::<Key>() + self.masks.capacity() * 8
    }
}

impl PlainTable {
    /// From `(key, cells)` sorted by key (checked).
    pub(crate) fn from_sorted(mut keys: Vec<Key>, mut masks: Vec<u64>) -> Result<PlainTable> {
        ensure!(keys.len() == masks.len(), "a region with {} keys and {} masks", keys.len(), masks.len());
        ensure!(keys.windows(2).all(|w| w[0] < w[1]), "a region's keys not ascending");
        keys.shrink_to_fit();
        masks.shrink_to_fit();
        Ok(PlainTable { keys, masks })
    }

    /// Entry `e`'s key.
    #[inline]
    pub(crate) fn key(&self, e: u32) -> Key {
        self.keys[e as usize]
    }

    /// Entry `e`'s cells.
    #[inline]
    pub(crate) fn mask(&self, e: u32) -> u64 {
        self.masks[e as usize]
    }

    /// Every entry's cells, in order.
    pub(crate) fn masks(&self) -> impl Iterator<Item = u64> + '_ {
        self.masks.iter().copied()
    }

    /// Every entry `(key, cells)`, by key.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (Key, u64)> + '_ {
        self.keys.iter().copied().zip(self.masks())
    }

    /// The first entry whose key is `k` or past it.
    pub(crate) fn lower_bound(&self, k: Key) -> usize {
        self.keys.partition_point(|x| *x < k)
    }
}

impl Table for PackedTable {
    fn len(&self) -> usize {
        self.blocks.iter().map(|b| b.head.entries as usize).sum()
    }
    fn states(&self) -> u64 {
        self.blocks.iter().map(|b| b.head.states as u64).sum()
    }
    fn bytes(&self) -> usize {
        self.blocks.iter().map(|b| b.bytes.len() + std::mem::size_of_val(&b.full[..])).sum::<usize>() + self.blocks.capacity() * std::mem::size_of::<Block>()
    }
}

impl PackedTable {
    /// A packed table of `blocks` (by key, distinct: checked).
    pub(crate) fn of_blocks(blocks: Vec<Block>) -> Result<Self> {
        ensure!(blocks.windows(2).all(|w| w[0].head.last < w[1].head.first), "packed blocks out of order");
        Ok(PackedTable { blocks })
    }

    /// Its blocks taken out (the table left empty).
    pub(crate) fn take_blocks(&mut self) -> Vec<Block> {
        std::mem::take(&mut self.blocks)
    }

    /// States held with an info (not full).
    pub(crate) fn infos(&self) -> u64 {
        self.blocks.iter().map(|b| b.head.infos as u64).sum()
    }

    /// Cell `local` of `k`'s layer and hull (`None`: not held, or full); one
    /// block decoded (many keys: `cursor`).
    pub(crate) fn info<N: Rem>(&self, k: Key, local: u32) -> Option<StateInfo<N>> {
        self.cursor::<N>().seek(k).expect("a packed block decodes")?.info(local)
    }

    /// Its full states, by key.
    pub(crate) fn full(&self) -> FullCursor<'_> {
        FullCursor { blocks: &self.blocks, i: 0 }
    }

    /// A cursor over its entries (keys asked in ascending order).
    pub(crate) fn cursor<N: Rem>(&self) -> Cursor<'_, N> {
        Cursor { blocks: &self.blocks, b: 0, loaded: usize::MAX, i: 0, rows: Rows::default(), raw: Vec::new() }
    }
}

/// UPSERT `changes` (sorted by key and cell, distinct) into the packed
/// `blocks` (by key). A block no change falls in is kept, unless fewer than
/// half a block's entries were made before it (then it joins them); the
/// others are decoded, merged and cut again at `PACK_ENTRIES`. Blocks are
/// independent: a big table's runs are upserted apart, put back in order.
pub(crate) fn upsert_blocks<N: Rem>(blocks: Vec<Block>, changes: &[Change<N>]) -> Result<(Vec<Block>, Upserted)> {
    debug_assert!(changes.windows(2).all(|w| (wide(w[0].key), w[0].cell) < (wide(w[1].key), w[1].cell)), "changes not by key and cell");
    let mut w = Writer::<N>::default();
    let (mut rows, mut raw) = (Rows::<N>::default(), Vec::new());
    let mut ci = 0usize;
    let mut n = Upserted::default();
    for block in blocks {
        let hi = ci + changes[ci..].partition_point(|c| wide(c.key) <= block.head.last);
        if ci == hi {
            if w.rows.len() == 0 || w.rows.len() >= PACK_ENTRIES / 2 {
                w.flush(true)?;
                w.out.push(block);
                n.kept += 1;
            } else {
                rows.decode(&block, &mut raw)?;
                n.decoded += 1;
                n += merge_rows(&rows, &[], &mut w)?;
            }
            continue;
        }
        rows.decode(&block, &mut raw)?;
        n.decoded += 1;
        n += merge_rows(&rows, &changes[ci..hi], &mut w)?;
        ci = hi;
    }
    rows.clear();
    n += merge_rows(&rows, &changes[ci..], &mut w)?;
    w.flush(true)?;
    n.made = (w.out.len() as u64).saturating_sub(n.kept);
    Ok((w.out, n))
}

/// An upsert's output: the entries not yet in a block, the blocks made.
struct Writer<N: Rem> {
    rows: Rows<N>,
    out: Vec<Block>,
    raw: Vec<u8>,
}

impl<N: Rem> Default for Writer<N> {
    fn default() -> Self {
        Writer { rows: Rows::default(), out: Vec::new(), raw: Vec::new() }
    }
}

impl<N: Rem> Writer<N> {
    /// Blocks of `PACK_ENTRIES` from the entries made (`all`: the rest too).
    fn flush(&mut self, all: bool) -> Result<()> {
        if self.rows.at.is_empty() {
            self.rows.clear();
        }
        let n = self.rows.len();
        let mut a = 0usize;
        while n - a >= PACK_ENTRIES || (all && a < n) {
            let b = (a + PACK_ENTRIES).min(n);
            self.out.push(self.rows.encode(a, b, &mut self.raw)?);
            a = b;
        }
        if a > 0 {
            let ia = self.rows.at[a] as usize;
            self.rows.keys.drain(..a);
            self.rows.masks.drain(..a);
            self.rows.bare.drain(..a);
            self.rows.infos.drain(..ia);
            self.rows.at.drain(..a);
            for x in &mut self.rows.at {
                *x -= ia as u32;
            }
        }
        Ok(())
    }
}

/// Entries `rows` merged with `changes` (by key and cell; keys at most the
/// rows' last unless `rows` is empty) into the writer, in key order.
fn merge_rows<N: Rem>(rows: &Rows<N>, changes: &[Change<N>], w: &mut Writer<N>) -> Result<Upserted> {
    if w.rows.at.is_empty() {
        w.rows.clear();
    }
    let mut n = Upserted::default();
    let (mut r, mut c) = (0usize, 0usize);
    let mut infos: Vec<StateInfo<N>> = Vec::with_capacity(64);
    while r < rows.len() || c < changes.len() {
        let rk = rows.keys.get(r).copied();
        let ck = changes.get(c).map(|x| wide(x.key));
        match (rk, ck) {
            (Some(rk), ck) if ck.is_none_or(|ck| rk < ck) => {
                w.rows.push(rk, rows.masks[r], rows.bare[r], rows.infos_of(r));
                r += 1;
            }
            (rk, Some(ck)) => {
                let d = c + changes[c..].iter().take_while(|x| wide(x.key) == ck).count();
                let (mask, bare, old) = if rk == Some(ck) {
                    r += 1;
                    (rows.masks[r - 1], rows.bare[r - 1], rows.infos_of(r - 1))
                } else {
                    (0, 0, &[][..])
                };
                let (mut mask2, mut bare2) = (mask, bare);
                for x in &changes[c..d] {
                    let bit = 1u64 << x.cell;
                    if mask & bit == 0 {
                        n.added += 1;
                    } else if x.new {
                        n.held_new += 1;
                    }
                    mask2 |= bit;
                    match x.info {
                        Some(i) if !i.is_full() => bare2 &= !bit,
                        _ => bare2 |= bit,
                    }
                }
                // The infos by cell: a change's, else the entry's.
                infos.clear();
                let with_old = mask & !bare;
                let mut k = c;
                for cell in super::layer::bits(mask2 & !bare2) {
                    while k < d && (changes[k].cell as u32) < cell {
                        k += 1;
                    }
                    let i = match changes.get(k) {
                        Some(x) if k < d && x.cell as u32 == cell => x.info.expect("a cell with an info"),
                        _ => {
                            ensure!(with_old >> cell & 1 == 1, "a packed entry's cell {cell} without an info");
                            old[(with_old & ((1u64 << cell) - 1)).count_ones() as usize]
                        }
                    };
                    infos.push(i);
                }
                w.rows.push(ck, mask2, bare2, &infos);
                c = d;
            }
            (None, None) => unreachable!("the loop's condition"),
            (Some(_), None) => unreachable!("matched above"),
        }
    }
    w.flush(false)?;
    Ok(n)
}

/// A SET OF STATES: per region (ascending) its table, plain (`PlainTable`)
/// or packed (`PackedTable`).
#[derive(Clone)]
pub(crate) struct RegionSet<T: Table = PlainTable> {
    tables: Vec<(u32, T)>,
}

impl<T: Table> Default for RegionSet<T> {
    fn default() -> Self {
        RegionSet { tables: Vec::new() }
    }
}

impl<T: Table> RegionSet<T> {
    #[inline]
    pub(crate) fn table(&self, region: u32) -> Option<&T> {
        self.tables.binary_search_by_key(&region, |t| t.0).ok().map(|i| &self.tables[i].1)
    }

    /// Region `region`'s table, made empty where absent.
    pub(crate) fn table_mut(&mut self, region: u32) -> &mut T {
        let i = match self.tables.binary_search_by_key(&region, |t| t.0) {
            Ok(i) => i,
            Err(i) => {
                self.tables.insert(i, (region, T::default()));
                i
            }
        };
        &mut self.tables[i].1
    }

    /// Append region `region`'s table (past every region held: checked;
    /// an empty table is not held).
    pub(crate) fn push(&mut self, region: u32, table: T) -> Result<()> {
        ensure!(self.tables.last().is_none_or(|t| t.0 < region), "regions out of order ({region} after {:?})", self.tables.last().map(|t| t.0));
        if !table.is_empty() {
            self.tables.push((region, table));
        }
        Ok(())
    }

    /// The regions held and their tables, ascending.
    pub(crate) fn tables(&self) -> &[(u32, T)] {
        &self.tables
    }

    pub(crate) fn entries(&self) -> usize {
        self.tables.iter().map(|t| t.1.len()).sum()
    }

    pub(crate) fn states(&self) -> u64 {
        self.tables.iter().map(|t| t.1.states()).sum()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.tables.iter().all(|t| t.1.is_empty())
    }

    pub(crate) fn alloc_bytes(&self) -> usize {
        self.tables.iter().map(|t| t.1.bytes()).sum()
    }

    /// Entry `e` of the whole set (numbered in order) as its table's index
    /// and its place there; `starts` from `entry_starts`.
    pub(crate) fn locate(&self, starts: &[usize], e: usize) -> Result<(usize, u32)> {
        let i = starts.partition_point(|&s| s <= e).checked_sub(1).ok_or_else(|| anyhow!("entry {e} before the set"))?;
        ensure!(i < self.tables.len() && e - starts[i] < self.tables[i].1.len(), "entry {e} past the set");
        Ok((i, (e - starts[i]) as u32))
    }

    /// Each table's first entry's number in the whole set.
    pub(crate) fn entry_starts(&self) -> Vec<usize> {
        self.tables.iter().scan(0, |next, t| Some(std::mem::replace(next, *next + t.1.len()))).collect()
    }
}

impl RegionSet<PlainTable> {
    /// Every entry `(region, key, cells)`, in order.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (u32, Key, u64)> + '_ {
        self.tables.iter().flat_map(|(r, t)| t.iter().map(move |(k, m)| (*r, k, m)))
    }

    pub(crate) fn states_iter(&self) -> impl Iterator<Item = Sk> + '_ {
        self.iter().flat_map(|(region, key, mask)| super::layer::bits(mask).map(move |local| Sk { region, key, local: local as u8 }))
    }

    #[cfg(test)]
    pub(crate) fn contains(&self, s: Sk) -> bool {
        self.table(s.region).is_some_and(|t| t.keys.binary_search(&s.key).is_ok_and(|e| t.masks[e] >> s.local & 1 == 1))
    }
}

/// A SNAPSHOT of a packed set's tables (a fixture's fast load,
/// `VisitedSet::write_snapshot`): per region its blocks' heads, in the file's
/// header, and where in the file their bytes are (stored as they are,
/// already packed).
pub(crate) type SnapshotTables = Vec<(u32, Vec<(BlockHead, super::file::At)>)>;

impl RegionSet<PackedTable> {
    /// The tables' heads, and their blocks' bytes in the order the heads
    /// place them.
    pub(crate) fn snapshot(&self) -> (SnapshotTables, Vec<&[u8]>) {
        let bytes: Vec<&[u8]> = self.tables.iter().flat_map(|(_, t)| t.blocks.iter().map(|b| &b.bytes[..])).collect();
        let mut at = super::file::At::place(bytes.iter().map(|b| (b.len(), b.len()))).into_iter();
        let tables = self.tables.iter().map(|(region, t)| (*region, t.blocks.iter().map(|b| (b.head, at.next().expect("an At a block"))).collect())).collect();
        (tables, bytes)
    }

    /// The set of a snapshot's heads, its blocks read from `file` (each
    /// table checked as `PackedTable::of_blocks` checks it).
    pub(crate) fn of_snapshot(heads: SnapshotTables, file: &super::file::Mapped, threads: usize) -> Result<Self> {
        file.ends_at(heads.iter().flat_map(|t| t.1.last()).map(|b| b.1.end()).max().unwrap_or(0))?;
        let tables = crate::par::map(&heads, threads, |(region, blocks)| -> Result<(u32, PackedTable)> {
            // No info is read: any model's rows do.
            let (mut rows, mut raw) = (Rows::<P8>::default(), Vec::new());
            let block = |&(head, at): &(BlockHead, super::file::At)| -> Result<Block> {
                let mut block = Block { head, bytes: file.stored(at).into(), full: Box::default() };
                if head.states > head.infos {
                    rows.decode_cells(&block, &mut raw)?;
                    block.full = rows.full(0, rows.len());
                }
                Ok(block)
            };
            Ok((*region, PackedTable::of_blocks(blocks.iter().map(block).collect::<Result<_>>()?)?))
        });
        let mut set = RegionSet::default();
        for t in tables {
            let (region, table) = t?;
            set.push(region, table)?;
        }
        Ok(set)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;
    use crate::search::hull::Hull;

    fn rng(seed: u64) -> impl FnMut() -> u64 {
        let mut x = seed | 1;
        move || crate::testutil::xorshift(&mut x)
    }

    fn upsert(t: &mut PackedTable, changes: &[Change<Fixed>]) -> Upserted {
        let (blocks, n) = upsert_blocks(t.take_blocks(), changes).unwrap();
        *t = PackedTable::of_blocks(blocks).unwrap();
        n
    }

    /// A packed table upserted again and again holds what a model holds,
    /// by a cursor and by a single lookup; the counts are the model's;
    /// untouched blocks are kept.
    #[test]
    fn a_packed_table_upserts_as_a_model() {
        let mut next = rng(0x2545_f491_4f6c_dd1d);
        let mut model: std::collections::BTreeMap<(u128, u8), Option<StateInfo<Fixed>>> = Default::default();
        let mut t = PackedTable::default();
        let hull = |x: u64| Hull::from_bytes(&x.to_le_bytes());
        let full = Hull::full();
        for round in 0..12u64 {
            // Changes: new keys, new cells of held keys, updates (some to full).
            let held: Vec<u128> = model.keys().map(|k| k.0).collect();
            let mut ch: std::collections::BTreeMap<(u128, u8), (Option<StateInfo<Fixed>>, bool)> = Default::default();
            for _ in 0..(if round == 0 { 5000 } else { 1500 }) {
                let key = if held.is_empty() || next() % 3 == 0 { ((next() % 4) as u128) << 64 | (next() % 200_000) as u128 } else { held[(next() % held.len() as u64) as usize] };
                let cell = (next() % 64) as u8;
                let info = match next() % 10 {
                    0 => Some(StateInfo { hull: full, layer: round as u16 }),
                    1 => None,
                    _ => Some(StateInfo { hull: hull(next() & 0x7fff_7fff_7fff_7fff), layer: (next() % 300) as u16 }),
                };
                let new = !model.contains_key(&(key, cell)) && next() % 2 == 0;
                ch.insert((key, cell), (info, new));
            }
            let changes: Vec<Change<Fixed>> = ch.iter().map(|(&(k, c), &(info, new))| Change { key: narrow(k), cell: c, info, new }).collect();
            let want = (ch.keys().filter(|k| !model.contains_key(k)).count() as u64, ch.iter().filter(|(k, v)| v.1 && model.contains_key(k)).count() as u64);
            let got = upsert(&mut t, &changes);
            assert_eq!((got.added, got.held_new), want, "round {round}");
            for ((k, c), (info, _)) in ch {
                model.insert((k, c), info.filter(|i| !i.is_full()));
            }
            assert_eq!(t.states(), model.len() as u64);
            assert_eq!(t.infos(), model.values().filter(|i| i.is_some()).count() as u64);
            assert!(t.blocks.iter().all(|b| b.head.entries as usize <= PACK_ENTRIES));
            let mut by_key: std::collections::BTreeMap<u128, Vec<(u8, Option<StateInfo<Fixed>>)>> = Default::default();
            for (&(k, c), &i) in &model {
                by_key.entry(k).or_default().push((c, i));
            }
            let mut cur = t.cursor::<P8>();
            for (k, cells) in by_key.iter().step_by(3) {
                let e = cur.seek(narrow(*k)).unwrap().expect("a held key");
                assert_eq!(e.mask, cells.iter().fold(0, |m, x| m | 1u64 << x.0));
                for &(c, i) in cells {
                    assert_eq!(e.info(c as u32), i);
                }
            }
            let mut cur = t.cursor::<P8>();
            for k in (0..300_000u128).step_by(997) {
                assert_eq!(cur.seek(narrow(k)).unwrap().map(|e| e.mask), by_key.get(&k).map(|c| c.iter().fold(0, |m, x| m | 1u64 << x.0)));
            }
            // Its full states, where a quarter of an entry's are: every key's, a
            // few keys', absent ones' (but a block's past 64 bits from its
            // first: one a high word of the keys').
            let full_of = |k: u128| by_key.get(&k).map_or(0, |c| c.iter().filter(|x| x.1.is_none()).fold(0, |m, x| m | 1u64 << x.0));
            let want = |k: u128| Some(full_of(k)).filter(|f| by_key.get(&k).is_some_and(|c| 4 * f.count_ones() as usize >= c.len())).unwrap_or(0);
            for step in [1, 7, 1013] {
                let (mut f, mut found, mut left) = (t.full(), 0, 0);
                for &k in by_key.keys().step_by(step).flat_map(|k| [*k, *k + 1]).collect::<std::collections::BTreeSet<_>>().iter() {
                    match f.seek(narrow(k)) {
                        0 => left += (want(k) != 0) as usize,
                        got => {
                            assert_eq!(got, want(k), "{k:x}");
                            found += 1;
                        }
                    }
                }
                assert!(found > 0 && left <= 3 * PACK_ENTRIES && (step > 1 || left < found), "{found} found, {left} left out");
            }
            let (&(k, c), &i) = model.iter().nth(model.len() / 2).unwrap();
            assert_eq!(t.info::<P8>(narrow(k), c as u32), i);
        }
        // Changes in the first block alone: every other block kept as it
        // was (the same allocation).
        assert!(t.blocks.len() > 3);
        let kept: Vec<*const u8> = t.blocks.iter().map(|b| b.bytes.as_ptr()).collect();
        let first = t.blocks[0].head.first;
        let k = *model.keys().find(|k| k.0 == first).expect("the first key");
        upsert(&mut t, &[Change { key: narrow(k.0), cell: k.1, info: Some(StateInfo { hull: hull(1), layer: 7 }), new: false }]);
        assert_eq!(t.info::<P8>(narrow(k.0), k.1 as u32), Some(StateInfo { hull: hull(1), layer: 7 }));
        assert!(t.blocks[1..].iter().all(|b| kept.contains(&b.bytes.as_ptr())), "a block no change fell in made again");
        assert!(!kept.contains(&t.blocks[0].bytes.as_ptr()), "the changed block kept");
    }
}
