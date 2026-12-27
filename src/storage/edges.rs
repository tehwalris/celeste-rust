//! THE RECORDED GRAPH, target-side and ID-free (plans/architecture.md,
//! "The recorded graph"): per frame ONE file `edges/f{frame}.bin`
//! (`storage::file`) of its edges (each leaving a state of layer `f - 1`):
//! a header (the segments by region; per target region the SOURCE regions
//! its edges leave), then per TARGET region its bundles (`storage::bundle`)
//! in SEGMENTS, a wave's slices, each a zstd block. Transfers are global
//! ids into `edges/xfer.bin`, final at each slice's gather
//! (`XferTable::merge`): a function of the search, not of the threads.

use anyhow::{ensure, Context, Result};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};

use super::cells;
use super::bundle::{self, Bundle};
use super::file::{self, At, Mapped};
use super::Sk;
use crate::search::rem::{Pair, Rem};
#[cfg(test)]
use celeste_core::pico8_num::Pico8Num as P8;

/// The global transfer table: every distinct pair the tree's edges carry,
/// its id its position; `edges/xfer.bin` (`Rem::encode_pair` each), its
/// trusted length the tree record's trust marker's (`record::done`: pairs
/// past it are a killed wave's).
#[derive(Clone, Default)]
pub struct XferTable<N: Rem> {
    pub(crate) pairs: Vec<Pair<N>>,
    index: super::index::Index,
    /// Pairs written to `xfer.bin`.
    flushed: usize,
}

#[inline]
fn pair_hash<N: Rem>(p: &Pair<N>) -> u64 {
    celeste_engine::runtime2::mix64(p.0.hash() ^ p.1.hash().rotate_left(31))
}

fn xfer_path(dir: &Path) -> PathBuf {
    dir.join("xfer.bin")
}

impl<N: Rem> XferTable<N> {
    /// The tree's table (`dir`: the level's tree) as its trust marker
    /// trusts it; empty without one.
    pub(crate) fn load(dir: &Path) -> Result<Self> {
        let mut table = XferTable::default();
        table.extend(Self::load_pairs(dir)?);
        table.flushed = table.pairs.len();
        Ok(table)
    }

    /// The pairs alone, as `load` reads them (no index: a big tree has ~4M).
    pub(crate) fn load_pairs(dir: &Path) -> Result<Vec<Pair<N>>> {
        let n = match super::record::done(dir)? {
            Some(d) => d.xfers,
            None => 0,
        };
        let p = xfer_path(&dir.join("edges"));
        let b = if n > 0 { std::fs::read(&p).with_context(|| p.display().to_string())? } else { Vec::new() };
        ensure!(b.len() >= n * N::PAIR_BYTES, "{}: {} pairs, {} trusted", p.display(), b.len() / N::PAIR_BYTES, n);
        Ok(b[..n * N::PAIR_BYTES].chunks_exact(N::PAIR_BYTES).map(N::decode_pair).collect())
    }

    #[inline]
    pub(crate) fn find(&self, p: &Pair<N>) -> Option<u32> {
        self.index.find(pair_hash::<N>(p), |i| self.pairs[i as usize] == *p)
    }

    /// `new` pairs (absent, distinct) appended, in their order.
    pub(crate) fn extend(&mut self, new: Vec<Pair<N>>) {
        // Room by an eighth at least: doubling can hold a whole table spare.
        if self.pairs.len() + new.len() > self.pairs.capacity() {
            self.pairs.reserve_exact(new.len().max(self.pairs.len() / 8));
        }
        for p in new {
            self.index.reserve(|i| pair_hash::<N>(&self.pairs[i as usize]));
            let place = self.index.place(pair_hash::<N>(&p), |i| self.pairs[i as usize] == p);
            debug_assert_eq!(place as usize, self.pairs.len(), "a new pair the table holds");
            self.pairs.push(p);
        }
    }

    /// The workers' NEW pairs (`tails`: what each worker's table gained
    /// since its last merge: a slice's) merged in, in value order; per tail
    /// its pairs' ids. Final: the pairs first met in a slice are a function
    /// of the frame, so their ids are.
    pub(crate) fn merge(&mut self, tails: &[&[Pair<N>]]) -> Vec<Vec<u32>> {
        let mut new: Vec<Pair<N>> = tails.iter().flat_map(|t| t.iter()).filter(|p| self.find(p).is_none()).copied().collect();
        new.sort_unstable();
        new.dedup();
        self.extend(new);
        tails.iter().map(|t| t.iter().map(|p| self.find(p).expect("a merged pair")).collect()).collect()
    }

    /// The pairs not written yet, encoded (taken as written), to write past
    /// the trusted length (`Flush::write`, on any thread; the frame's done
    /// marker trusts them).
    pub(crate) fn take_flush(&mut self) -> Flush {
        let first = self.flushed;
        let mut buf = Vec::with_capacity((self.pairs.len() - first) * N::PAIR_BYTES);
        for p in &self.pairs[first..] {
            N::encode_pair(&mut buf, p);
        }
        self.flushed = self.pairs.len();
        Flush { first, pair_bytes: N::PAIR_BYTES, buf }
    }
}

/// A transfer table's pairs to append (`XferTable::take_flush`).
pub(crate) struct Flush {
    first: usize,
    pair_bytes: usize,
    buf: Vec<u8>,
}

impl Flush {
    /// Appended to `dir`'s table (synced), after the `first` pairs before.
    pub(crate) fn write(self, dir: &Path) -> Result<()> {
        use std::io::{Seek, Write};
        if !self.buf.is_empty() {
            std::fs::create_dir_all(dir)?;
            let mut f = std::fs::OpenOptions::new().create(true).truncate(false).write(true).open(xfer_path(dir))?;
            f.set_len((self.first * self.pair_bytes) as u64)?;
            f.seek(std::io::SeekFrom::Start((self.first * self.pair_bytes) as u64))?;
            f.write_all(&self.buf)?;
            f.sync_data()?;
        }
        Ok(())
    }
}

const MAGIC: &[u8; 4] = b"CSE2";
/// The edge files' own format version (older trees are rebuilt).
pub(crate) const VERSION: u32 = 8;

/// One segment's place in an edge file.
#[derive(Serialize, Deserialize, Clone, Copy, Debug)]
struct SegHead {
    region: u32,
    at: At,
    bundles: u32,
    edges: u64,
}

#[derive(Serialize, Deserialize)]
struct FileHead {
    frame: u32,
    /// By region (a region's segments in the order written).
    segs: Vec<SegHead>,
    /// Per target region (sorted) the source regions (sorted) its edges leave.
    sources: Vec<(u32, Vec<u32>)>,
}

/// One target region's encoded segment, as a wave hands it to the file.
pub(crate) struct Segment {
    pub(crate) region: u32,
    /// The zstd block, in memory or in the frame's spool.
    pub(crate) bytes: super::scratch::Body,
    pub(crate) raw: u32,
    pub(crate) bundles: u32,
    pub(crate) edges: u64,
}

impl Segment {
    /// The bundles of `parts` into the target keys `take` says, as a segment
    /// of `region` (none: `None`).
    pub(crate) fn encode(region: u32, parts: &[bundle::Part], take: impl Fn(super::visited::Key) -> bool, enc: &mut SegEncoder) -> Result<Option<Segment>> {
        let (bundles, edges) = enc.enc.encode(parts, take, &mut enc.raw)?;
        if bundles == 0 {
            return Ok(None);
        }
        Ok(Some(Segment { region, bytes: super::scratch::Body::Mem(file::compress(&enc.raw)?), raw: enc.raw.len() as u32, bundles, edges }))
    }
}

/// What encodes segments: the block encoder, its raw block.
#[derive(Default)]
pub(crate) struct SegEncoder {
    enc: bundle::Encoder,
    raw: Vec<u8>,
}

/// Bundles a worker's encoder keeps room for between segments (~25 MB):
/// heavy ones are millions of bundles; with less, its buffers are remade.
const ENCODER_KEEP: usize = 1 << 20;

impl SegEncoder {
    pub(crate) fn bound(&mut self) {
        self.enc.bound(ENCODER_KEEP);
        if self.raw.capacity() > 8 * ENCODER_KEEP {
            self.raw = Vec::new();
        }
    }
}

pub(crate) fn file_path(dir: &Path, frame: u32) -> PathBuf {
    dir.join(format!("f{frame:03}.bin"))
}

/// Write frame `frame`'s edge file from its segments and its source-region
/// index (`sources`, per target region; both any order). Atomic. Returns
/// its bytes.
pub(crate) fn write_file(path: &Path, frame: u32, mut segs: Vec<Segment>, mut sources: Vec<(u32, Vec<u32>)>, spool: Option<&super::scratch::Scratch>) -> Result<u64> {
    segs.sort_by_key(|s| s.region);
    sources.sort_unstable_by_key(|s| s.0);
    for s in &mut sources {
        s.1.sort_unstable();
        s.1.dedup();
    }
    let ats = At::place(segs.iter().map(|s| (s.bytes.len(), s.raw as usize)));
    let heads = segs.iter().zip(ats).map(|(s, at)| SegHead { region: s.region, at, bundles: s.bundles, edges: s.edges }).collect();
    file::write(path, *MAGIC, VERSION, &FileHead { frame, segs: heads, sources }, |out| {
        let mut buf = Vec::new();
        for s in &segs {
            s.bytes.with(spool, &mut buf, |b| out.write_all(b))??;
        }
        Ok(())
    })
}

struct EdgeFile {
    file: Mapped,
    head: FileHead,
    /// Per source region the target regions its edges reach (`head.sources`
    /// inverted on first use).
    targets: std::sync::OnceLock<FxHashMap<u32, Vec<u32>>>,
}

impl EdgeFile {
    fn open(path: &Path, frame: u32) -> Result<Self> {
        let file = Mapped::open(path, *MAGIC, VERSION, "an edge file")?;
        let head: FileHead = file.header()?;
        ensure!(head.frame == frame, "{}: the edges of frame {}, not {frame}", path.display(), head.frame);
        ensure!(head.segs.windows(2).all(|w| w[0].region <= w[1].region), "{}: segments not by region", path.display());
        file.ends_at(head.segs.last().map_or(0, |s| s.at.end()))?;
        Ok(EdgeFile { file, head, targets: std::sync::OnceLock::new() })
    }

    fn segs_of(&self, region: u32) -> &[SegHead] {
        let s = &self.head.segs;
        let lo = s.partition_point(|x| x.region < region);
        let hi = lo + s[lo..].partition_point(|x| x.region == region);
        &s[lo..hi]
    }

    fn seg<'a>(&'a self, h: &'a SegHead) -> SegRef<'a> {
        SegRef { region: h.region, bytes: self.file.stored(h.at), raw: h.at.raw as usize, bundles: h.bundles }
    }

    fn targets(&self) -> &FxHashMap<u32, Vec<u32>> {
        self.targets.get_or_init(|| {
            let mut m: FxHashMap<u32, Vec<u32>> = FxHashMap::default();
            for (t, srcs) in &self.head.sources {
                for &s in srcs {
                    m.entry(s).or_default().push(*t);
                }
            }
            m
        })
    }
}

#[derive(Clone, Copy)]
pub(crate) struct SegRef<'a> {
    pub(crate) region: u32,
    pub(crate) bytes: &'a [u8],
    pub(crate) raw: usize,
    pub(crate) bundles: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Edge {
    pub src: Sk,
    pub dst: Sk,
    pub xfer: u32,
}

/// The edges of bundle `b` of target region `region`: `f(source, target)` each.
#[inline]
pub(crate) fn expand(region: u32, b: &Bundle, mut f: impl FnMut(Sk, Sk)) {
    bundle::edges(b.mask, region % cells::SLOTS, b.o, |c, _, s_cell| f(Sk::at(b.s_shape, b.s_key, s_cell), Sk { region, key: b.t_key, local: c as u8 }));
}

#[derive(Default)]
pub(crate) struct Decoder {
    raw: Vec<u8>,
}

impl Decoder {
    /// Segment `s`'s raw block, opened (its dictionaries read).
    pub(crate) fn open(&mut self, s: &SegRef) -> Result<bundle::Block<'_>> {
        file::decompress(s.bytes, s.raw, &mut self.raw)?;
        bundle::Block::open(&self.raw)
    }

    pub(crate) fn bundles(&mut self, s: &SegRef, f: impl FnMut(Bundle)) -> Result<()> {
        self.open(s)?.bundles(f);
        Ok(())
    }
}

/// A level's edge files, mapped: per frame its file (none past a dead
/// frontier, and none at frame 0: nothing leads into it). The forward
/// holds one, a frame added as it is trusted (the re-pushes read it).
#[derive(Default)]
pub(crate) struct EdgeFiles {
    frames: Vec<Option<EdgeFile>>,
}

impl EdgeFiles {
    /// Frames `1..=last`'s files under `dir` (`<level>/edges`).
    pub(crate) fn open(dir: &Path, last: u32) -> Result<Self> {
        let mut files = EdgeFiles { frames: vec![None] };
        for f in 1..=last {
            files.add_frame(dir, f)?;
        }
        Ok(files)
    }

    /// Frame `frame`'s file (the next): none only past a dead frontier. A
    /// frame stepped (its frame file in the tree beside, `dir`'s parent)
    /// wrote its file, edges or none, so one missing is lost, never "no
    /// edges": the backward would lose the frame's arcs without a word.
    pub(crate) fn add_frame(&mut self, dir: &Path, frame: u32) -> Result<()> {
        if self.frames.is_empty() {
            self.frames.push(None);
        }
        ensure!(self.frames.len() as u32 == frame, "the edge file of frame {frame} added after {} frames", self.frames.len());
        let p = file_path(dir, frame);
        let stepped = dir.parent().is_some_and(|tree| super::layer::frame_exists(tree, frame));
        ensure!(p.exists() || !stepped, "{}: missing, and frame {frame} was stepped (a lost file, or a tree recorded without edges)", p.display());
        self.frames.push(if p.exists() { Some(EdgeFile::open(&p, frame)?) } else { None });
        Ok(())
    }

    fn file(&self, frame: u32) -> Option<&EdgeFile> {
        self.frames.get(frame as usize).and_then(|x| x.as_ref())
    }

    /// Target region `region`'s segments at frame `frame`.
    pub(crate) fn segments(&self, frame: u32, region: u32) -> Vec<SegRef<'_>> {
        self.file(frame).into_iter().flat_map(|f| f.segs_of(region).iter().map(move |h| f.seg(h))).collect()
    }

    /// The source regions that edges into target region `region` at frame
    /// `frame` leave, sorted.
    pub(crate) fn sources_of(&self, frame: u32, region: u32) -> &[u32] {
        let Some(f) = self.file(frame) else { return &[] };
        let s = &f.head.sources;
        s.binary_search_by_key(&region, |x| x.0).map_or(&[], |i| &s[i].1)
    }

    /// The target regions holding edges that leave source region `source`
    /// at frame `frame` (the out-edge lookup), sorted, distinct.
    pub(crate) fn targets_of(&self, frame: u32, source: u32) -> &[u32] {
        self.file(frame).and_then(|f| f.targets().get(&source)).map_or(&[], |t| t)
    }
}

/// A level's recorded graph up to a horizon, mapped: its edge files and the
/// global transfer table.
pub struct EdgeStore<N: Rem> {
    files: EdgeFiles,
    /// Every transfer by id (`Seeds` shares it).
    pub(crate) xfers: std::sync::Arc<Vec<Pair<N>>>,
    pub edges: u64,
    pub(crate) bytes: u64,
}

impl<N: Rem> EdgeStore<N> {
    /// Map frames `1..=horizon`'s edge files of the tree in `dir` (a
    /// level's), its transfers as its record trusts them.
    pub fn open(dir: &Path, horizon: u32) -> Result<Self> {
        let files = EdgeFiles::open(&dir.join("edges"), horizon)?;
        let (mut edges, mut bytes) = (0u64, 0u64);
        for file in files.frames.iter().flatten() {
            edges += file.head.segs.iter().map(|s| s.edges).sum::<u64>();
            bytes += file.file.len();
        }
        let xfers = std::sync::Arc::new(XferTable::<N>::load_pairs(dir)?);
        Ok(EdgeStore { files, xfers, edges, bytes })
    }

    fn file(&self, frame: u32) -> Option<&EdgeFile> {
        self.files.file(frame)
    }

    pub fn pair(&self, xfer: u32) -> Option<Pair<N>> {
        self.xfers.get(xfer as usize).copied()
    }

    pub fn pairs(&self) -> &[Pair<N>] {
        &self.xfers
    }

    pub(crate) fn has_frame(&self, frame: u32) -> bool {
        self.file(frame).is_some()
    }

    /// Per target region the first frame with edges into it.
    pub(crate) fn first_frames(&self) -> FxHashMap<u32, u32> {
        let mut m: FxHashMap<u32, u32> = FxHashMap::default();
        for (f, file) in self.files.frames.iter().enumerate().rev() {
            for h in file.iter().flat_map(|x| &x.head.segs) {
                m.insert(h.region, f as u32);
            }
        }
        m
    }

    pub(crate) fn segments(&self, frame: u32, region: u32) -> Vec<SegRef<'_>> {
        self.files.segments(frame, region)
    }

    /// Every segment of frame `frame`, by region.
    pub(crate) fn all_segments(&self, frame: u32) -> Vec<SegRef<'_>> {
        self.file(frame).into_iter().flat_map(|f| f.head.segs.iter().map(move |h| f.seg(h))).collect()
    }

    /// Every segment of frame `frame` opened and folded (`f(acc, target
    /// region, block)`) into an accumulator of its own; by segment.
    pub(crate) fn par_blocks<A: Send>(&self, frame: u32, threads: usize, init: impl Fn() -> A + Sync, f: impl Fn(&mut A, u32, &bundle::Block) -> Result<()> + Sync) -> Result<Vec<A>> {
        let segs = self.all_segments(frame);
        crate::par::Pool::new(threads).map_with(
            segs.len(),
            || Ok(Decoder::default()),
            |dec, k| {
                let mut acc = init();
                let blk = dec.open(&segs[k])?;
                f(&mut acc, segs[k].region, &blk)?;
                Ok(acc)
            },
        )
    }

    /// Every edge of frame `frame`, as a list, sorted.
    pub fn edges_at(&self, frame: u32, threads: usize) -> Result<Vec<Edge>> {
        let segs = self.par_blocks(frame, threads, Vec::new, |v, region, blk| {
            blk.bundles(|b| expand(region, &b, |src, dst| v.push(Edge { src, dst, xfer: b.x })));
            Ok(())
        })?;
        let mut v: Vec<Edge> = segs.into_iter().flatten().collect();
        v.sort_unstable();
        Ok(v)
    }

    /// THE BUNDLES recorded at frame `frame` into target region `region`
    /// (its segments decoded with `dec`): `f` each (`expand`: its edges).
    pub(crate) fn bundles_into(&self, frame: u32, region: u32, dec: &mut Decoder, mut f: impl FnMut(Bundle)) -> Result<()> {
        for s in self.segments(frame, region) {
            dec.bundles(&s, &mut f)?;
        }
        Ok(())
    }

    /// The OUT-EDGES recorded at frame `frame` of `sources` (layer `frame -
    /// 1`): `(k, target, transfer)` for `sources[k]`, read from the target
    /// regions the frame's source index names for the sources' regions.
    pub(crate) fn out_of(&self, frame: u32, sources: &[Sk], threads: usize) -> Result<Vec<(usize, Sk, u32)>> {
        let mut wanted: rustc_hash::FxHashMap<(u32, super::visited::Key), Vec<(u32, usize)>> = Default::default();
        let mut regions: Vec<u32> = Vec::new();
        for (k, s) in sources.iter().enumerate() {
            wanted.entry((s.shape(), s.key)).or_default().push((s.cell(), k));
            regions.push(s.region);
        }
        regions.sort_unstable();
        regions.dedup();
        let mut targets: Vec<u32> = regions.iter().flat_map(|&r| self.files.targets_of(frame, r)).copied().collect();
        targets.sort_unstable();
        targets.dedup();
        let parts = crate::par::Pool::new(threads).map(targets.len(), |k| {
            let (region, mut out) = (targets[k], Vec::new());
            self.bundles_into(frame, region, &mut Decoder::default(), |b| {
                let Some(cands) = wanted.get(&(b.s_shape, b.s_key)) else { return };
                expand(region, &b, |src, dst| {
                    let c = src.cell();
                    out.extend(cands.iter().filter(|x| x.0 == c).map(|&(_, k)| (k, dst, b.x)));
                });
            })?;
            Ok(out)
        })?;
        Ok(parts.into_iter().flatten().collect())
    }
}

/// The frame an edge file's name is of (`f{frame}.bin`): the digits after
/// the `f`, however many (the names pad to 3: `f1000.bin` is frame 1000).
pub(crate) fn frame_of_name(name: &str) -> Option<u32> {
    let digits = name.strip_prefix('f')?;
    let end = digits.find(|c: char| !c.is_ascii_digit()).unwrap_or(digits.len());
    if end == 0 || !digits[end..].starts_with('.') {
        return None;
    }
    digits[..end].parse().ok()
}

/// Drop what a run past `last` (the last complete frame) left: every edge
/// file of a later frame and temporary files. Transfers past the trusted
/// length are overwritten by the next flush.
pub(crate) fn discard_after(dir: &Path, last: u32) -> Result<()> {
    for e in std::fs::read_dir(dir).into_iter().flatten().flatten() {
        let p = e.path();
        let n = p.file_name().and_then(|s| s.to_str()).unwrap_or("");
        if n.ends_with(".tmp") || frame_of_name(n).is_some_and(|f| f > last) {
            std::fs::remove_file(&p).with_context(|| p.display().to_string())?;
        }
    }
    Ok(())
}

/// Edges `(source, target, transfer)` as bundles by target region: the
/// segments of one frame and its source index.
#[cfg(test)]
pub(crate) fn segments_of(edges: &[(Sk, Sk, u32)]) -> Result<(Vec<Segment>, Vec<(u32, Vec<u32>)>)> {
    let mut by: std::collections::BTreeMap<u32, rustc_hash::FxHashMap<(u32, super::visited::Key, u32, u32, super::visited::Key), u64>> = Default::default();
    let mut sources: std::collections::BTreeMap<u32, Vec<u32>> = Default::default();
    for &(s, t, x) in edges {
        let o = bundle::offset(s.cell(), t.cell());
        *by.entry(t.region).or_default().entry((s.shape(), s.key, x, o, t.key)).or_default() |= 1u64 << t.local;
        sources.entry(t.region).or_default().push(s.region);
    }
    let mut segs = Vec::new();
    for (region, m) in by {
        let bundles: Vec<Bundle> = m.into_iter().map(|((s_shape, s_key, x, o, t_key), mask)| Bundle { s_shape, s_key, x, o, t_key, mask }).collect();
        let (targets, sources, bundles) = bundle::part_of(&bundles);
        segs.extend(Segment::encode(region, &[bundle::Part { targets: &targets, sources: &sources, bundles: &bundles, new_x: u32::MAX, x_ids: &[] }], |_| true, &mut SegEncoder::default())?);
    }
    Ok((segs, sources.into_iter().collect()))
}

/// A tree's edge files from edges `(source, target, global transfer)` per
/// frame and its transfer table `pairs`, under the level's tree `dir`, its
/// record trusting them (the backward's tests).
#[cfg(test)]
pub(crate) fn write_test_edges(dir: &Path, frames: &[(u32, Vec<(Sk, Sk, u32)>)], pairs: &[Pair<P8>]) -> Result<()> {
    let edges = dir.join("edges");
    let mut xt = XferTable::<P8>::default();
    xt.merge(&[pairs]);
    xt.take_flush().write(&edges)?;
    ensure!(xt.pairs.len() == pairs.len(), "the test's transfer pairs are not distinct");
    let mut last = 0;
    for (frame, es) in frames {
        let (segs, sources) = segments_of(es)?;
        write_file(&file_path(&edges, *frame), *frame, segs, sources, None)?;
        last = last.max(*frame);
    }
    super::record::set_done(dir, last, pairs.len())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A slice's new transfers get their final ids at its merge, in value
    /// order after every pair before; a pair held keeps its id; the ids
    /// returned name the pairs, and the index finds them.
    #[test]
    fn a_slices_new_transfers_get_final_ids_in_value_order() {
        let pair = |v: u64| {
            let ax = crate::search::arcs::Transfer::of_key(crate::search::arcs::Seg { lo: 0, hi: 1 << 16 }, (1, v, 0));
            (ax, ax)
        };
        let mut t = XferTable::<P8>::default();
        t.merge(&[&[pair(5), pair(1)]]);
        // Two slices: the second meets smaller pairs (and one already held).
        let ids_a = t.merge(&[&[pair(9), pair(7)], &[pair(8)]]);
        let ids_b = t.merge(&[&[pair(3), pair(5)]]);
        assert_eq!(t.pairs, [1, 5, 7, 8, 9, 3].map(pair));
        for (p, x) in [pair(9), pair(7), pair(8), pair(3), pair(5)].iter().zip(ids_a.concat().into_iter().chain(ids_b.concat())) {
            assert_eq!(t.pairs[x as usize], *p);
            assert_eq!(t.find(p), Some(x));
        }
    }

    /// A stepped frame's edge file missing refuses the tree; past a dead
    /// frontier (no frame file either) it is an empty frame.
    #[test]
    fn a_stepped_frames_lost_edge_file_refuses_the_tree() {
        let dir = crate::testutil::TestDir::new("edge-lost");
        let edges = dir.join("edges");
        std::fs::create_dir_all(&edges).expect("tmp");
        write_file(&file_path(&edges, 1), 1, Vec::new(), Vec::new(), None).expect("f1");
        std::fs::create_dir_all(dir.join("frames")).expect("tmp");
        for f in [1, 2] {
            std::fs::write(super::super::layer::frame_path(&dir, f), b"").expect("frame file");
        }
        let err = EdgeFiles::open(&edges, 2).err().expect("frame 2's edge file is lost");
        assert!(err.to_string().contains("frame 2 was stepped"), "{err}");
        std::fs::remove_file(super::super::layer::frame_path(&dir, 2)).expect("rm");
        let files = EdgeFiles::open(&edges, 2).expect("frame 2 past a dead frontier");
        assert!(files.file(1).is_some() && files.file(2).is_none());
    }

    /// Edge file names past frame 999 (split frame: step 1000 is frame 500).
    #[test]
    fn edge_file_names_give_their_frame_at_any_width() {
        for frame in [7, 999, 1000, 1234] {
            let p = file_path(Path::new("e"), frame);
            let name = p.file_name().and_then(|s| s.to_str()).expect("a name");
            assert_eq!(frame_of_name(name), Some(frame), "{name}");
        }
        for name in ["xfer.bin", "f.bin", "fx12.bin", "f12x.bin"] {
            assert_eq!(frame_of_name(name), None, "{name}");
        }
        let dir = crate::testutil::TestDir::new("edge-names");
        std::fs::create_dir_all(&dir).expect("tmp");
        for f in ["f999.bin", "f1000.bin", "f1000.tmp", "f0998.bin", "xfer.bin"] {
            std::fs::write(dir.join(f), b"").expect("write");
        }
        discard_after(&dir, 999).expect("discard");
        let mut left: Vec<String> = std::fs::read_dir(&dir).expect("ls").map(|e| e.expect("e").file_name().to_string_lossy().into_owned()).collect();
        left.sort();
        assert_eq!(left, ["f0998.bin", "f999.bin", "xfer.bin"]);
    }
}
