//! A FRAME FILE's FRONTIER blocks (`layer::write_frame`): frame F's
//! frontier - every state whose hull GREW at F: the NEW ones (the file's
//! states, in its order) by their hulls alone, the older ones (GROWN,
//! sorted by layer and state) with their layers and hulls. A resume replays
//! them in order (`frame::restore_visited`): a state's hull is its last
//! frame's; the last frame's is the frontier the next wave expands. Read
//! back before the frame is trusted (`check`).
//!
//! The blocks (each `Block` in the frame file's header): the new states'
//! hulls in runs of `NEW_BLOCK` (`HullOf::BYTES` each: 8 in 16.16), then
//! the grown states in runs of `GROWN_BLOCK` of one layer, each its state
//! (`codec::put_sk`) and hull.

use crate::search::hull::HullOf;
use anyhow::{ensure, Context, Result};

use super::codec::{get_sk, get_varint, put_sk, put_varint};
use super::file::{self, At, Mapped};
use super::frontier::Frontier;
use super::Sk;
use crate::search::rem::Rem;

/// New states' hulls a block.
pub(crate) const NEW_BLOCK: usize = 1 << 18;

/// Grown states a block.
pub(crate) const GROWN_BLOCK: usize = 1 << 16;

/// A frontier state: the state, its layer, its hull.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Grown<N: Rem> {
    pub(crate) sk: Sk,
    pub(crate) layer: u16,
    pub(crate) hull: HullOf<N>,
}

/// A frontier's states, layers and hulls: its new states (`new`, made at
/// `frame`; `hulls` in its state order), then its grown ones.
pub(crate) fn frontier_states<'a, N: Rem>(new: &'a super::layer::Layer<N>, hulls: &'a [HullOf<N>], frame: u32, grown: impl Iterator<Item = Grown<N>> + 'a) -> impl Iterator<Item = Grown<N>> + 'a {
    let layer = u16::try_from(frame).expect("a frame past u16");
    new.states_iter().zip(hulls).map(move |(sk, &hull)| Grown { sk, layer, hull }).chain(grown)
}

/// One frontier block of a frame file: of the new states (`grown` false)
/// or grown ones.
#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug)]
pub(crate) struct Block {
    pub(crate) grown: bool,
    pub(crate) at: At,
    pub(crate) states: u32,
}

/// Grown states of one layer: their count, then per state 0 (the first:
/// the layer + 1), the state, the hull.
fn encode_grown<N: Rem>(states: &[Grown<N>], raw: &mut Vec<u8>) {
    put_varint(raw, states.len() as u64);
    let mut prev = Sk::default();
    for (i, g) in states.iter().enumerate() {
        put_varint(raw, if i == 0 { g.layer as u64 + 1 } else { 0 });
        put_sk(raw, prev, g.sk);
        g.hull.to_bytes(raw);
        prev = g.sk;
    }
}

fn decode_grown<N: Rem>(raw: &[u8], want: usize) -> Result<Vec<Grown<N>>> {
    let mut pos = 0usize;
    let n = get_varint(raw, &mut pos) as usize;
    ensure!(n == want, "{n} grown states, the index says {want}");
    let mut out: Vec<Grown<N>> = Vec::with_capacity(n);
    let (mut layer, mut prev) = (0u64, Sk::default());
    for _ in 0..n {
        ensure!(pos < raw.len(), "cut short");
        layer += get_varint(raw, &mut pos);
        let sk = get_sk(raw, &mut pos, prev);
        ensure!(pos + HullOf::<N>::BYTES <= raw.len(), "cut short");
        let hull = HullOf::<N>::from_bytes(&raw[pos..pos + HullOf::<N>::BYTES]);
        pos += HullOf::<N>::BYTES;
        out.push(Grown { sk, layer: layer.checked_sub(1).and_then(|l| u16::try_from(l).ok()).context("a layer past u16")?, hull });
        prev = sk;
    }
    ensure!(pos == raw.len(), "bytes past its states");
    Ok(out)
}

/// The frontier's blocks: per block its old layer (`None`: the new states')
/// and its range there.
fn cuts<N: Rem>(front: &Frontier<N>) -> Vec<(Option<usize>, std::ops::Range<usize>)> {
    let runs = |n: usize, by: usize| (0..n).step_by(by).map(move |a| a..(a + by).min(n));
    let new = runs(front.hulls.len(), NEW_BLOCK).map(|r| (None, r));
    let old = front.old.iter().enumerate().flat_map(|(i, old)| runs(old.len(), GROWN_BLOCK).map(move |r| (Some(i), r)));
    new.chain(old).collect()
}

/// Old layer `i`'s states `r` as frontier states.
fn grown_of<N: Rem>(front: &Frontier<N>, i: usize, r: std::ops::Range<usize>) -> Vec<Grown<N>> {
    front.old[i].range(r).map(Grown::from).collect()
}

/// `front`'s blocks ENCODED: its new states' hulls (in the frame's state
/// order) and its old states by layer, a layer's sorted; per block its kind
/// and states, its zstd bytes and raw length (`layer::write_frame` places
/// them).
pub(crate) fn encode<N: Rem>(front: &Frontier<N>, threads: usize) -> Result<Vec<(Block, Vec<u8>, usize)>> {
    ensure!(front.old.windows(2).all(|w| w[0].layer < w[1].layer), "the old layers not ascending");
    let cuts = cuts(front);
    crate::par::Pool::new(threads).map(cuts.len(), |c| {
        let (old, r) = &cuts[c];
        let mut raw = Vec::new();
        match old {
            Some(i) => {
                let grown = grown_of(front, *i, r.clone());
                ensure!(grown.windows(2).all(|w| w[0].sk < w[1].sk), "a layer's grown states not sorted and distinct");
                encode_grown::<N>(&grown, &mut raw);
            }
            None => front.hulls[r.clone()].iter().for_each(|h| h.to_bytes(&mut raw)),
        }
        Ok((Block { grown: old.is_some(), at: At::default(), states: r.len() as u32 }, file::compress(&raw)?, raw.len()))
    })
}

/// A frontier block decoded: its hulls (new states) or its grown states.
fn decode<N: Rem>(file: &Mapped, x: &Block) -> Result<(Vec<HullOf<N>>, Vec<Grown<N>>)> {
    let path = file.path();
    let raw = file.block(x.at)?;
    if x.grown {
        Ok((Vec::new(), decode_grown::<N>(&raw, x.states as usize).with_context(|| format!("{}: a grown block", path.display()))?))
    } else {
        ensure!(raw.len() == x.states as usize * HullOf::<N>::BYTES, "{}: a hulls block of {} bytes for {} states", path.display(), raw.len(), x.states);
        Ok((raw.chunks_exact(HullOf::<N>::BYTES).map(HullOf::<N>::from_bytes).collect(), Vec::new()))
    }
}

/// A frame file's frontier read: its new states' hulls and its grown
/// states (sorted: checked).
pub(crate) fn read<N: Rem>(file: &Mapped, blocks: &[Block], threads: usize) -> Result<(Vec<HullOf<N>>, Vec<Grown<N>>)> {
    ensure!(blocks.windows(2).all(|w| w[0].grown <= w[1].grown), "{}: a new states' block after a grown one", file.path().display());
    let parts = crate::par::map(blocks, threads, |x| decode::<N>(file, x));
    let (mut hulls, mut grown) = (Vec::new(), Vec::new());
    for p in parts {
        let (h, g) = p?;
        hulls.extend(h);
        grown.extend(g);
    }
    ensure!(grown.windows(2).all(|w: &[Grown<N>]| (w[0].layer, w[0].sk) < (w[1].layer, w[1].sk)), "{}: its grown states are not sorted", file.path().display());
    Ok((hulls, grown))
}

/// `rewrite ckhash --hulls`'s `h{frame}` line: the states' count and the
/// sum of their CONTENT hashes mixed with layer and hull; any order.
pub fn fingerprint<N: Rem>(states: impl Iterator<Item = Grown<N>>, space: &celeste_engine::exact::KeySpace<N>, shapes: &[u64]) -> Result<(u64, u64)> {
    use celeste_engine::runtime2::mix64;
    let content = space.content_hash();
    let (mut n, mut acc) = (0u64, 0u64);
    for Grown { sk: s, layer, hull: h } in states {
        let shape = *shapes.get(s.shape() as usize).ok_or_else(|| anyhow::anyhow!("a frontier state of no shape"))?;
        let node = content.state(shape, s.key, s.cell());
        let tag = mix64(h.hash() ^ (layer as u64).rotate_left(48));
        acc = acc.wrapping_add(mix64(node ^ tag.rotate_left(17)));
        n += 1;
    }
    Ok((n, acc))
}

/// A frame file's frontier just written, READ BACK and compared with
/// `front`, what was written (`encode`): FATAL otherwise (a resume would
/// expand another frontier than the forward's).
pub(crate) fn check<N: Rem>(file: &Mapped, blocks: &[Block], front: &Frontier<N>, threads: usize) -> Result<()> {
    let path = file.path();
    let cuts = cuts(front);
    ensure!(blocks.len() == cuts.len(), "{}: STORED HULLS DIFFER from the forward's ({} blocks read back, {} written)", path.display(), blocks.len(), cuts.len());
    let same = crate::par::map(&blocks.iter().zip(&cuts).collect::<Vec<_>>(), threads, |(x, (old, r))| -> Result<bool> {
        let (hulls, grown) = decode::<N>(file, x)?;
        Ok(match old {
            Some(i) => x.grown && grown == grown_of(front, *i, r.clone()),
            None => !x.grown && hulls == front.hulls[r.clone()],
        })
    });
    for ok in same {
        ensure!(ok?, "{}: STORED HULLS DIFFER from the forward's", path.display());
    }
    Ok(())
}
