//! A FRONTIER of the hull forward (plans/architecture.md "The forward: hulls
//! and storage"): the states whose hull grew at a frame.

use super::hulls::Grown;
use super::layer::{bits, Layer};
use super::visited::Key;
use super::Sk;
use crate::search::hull::HullOf;
use crate::search::rem::Rem;

/// An OLD frontier state: its hull grown since its last push (`was`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Old<N: Rem> {
    pub(crate) sk: Sk,
    pub(crate) layer: u16,
    pub(crate) hull: HullOf<N>,
    pub(crate) was: HullOf<N>,
}

impl<N: Rem> From<Old<N>> for Grown<N> {
    fn from(o: Old<N>) -> Grown<N> {
        Grown { sk: o.sk, layer: o.layer, hull: o.hull }
    }
}

/// OLD states by layer (ascending; no empty layer), each layer's sorted.
pub(crate) type ByLayer<N> = Vec<OldLayer<N>>;

/// The OLD states of one LAYER, sorted: per ENTRY (region, key) its cells
/// and first state, per state its hull and `was` (32 B an entry, 16 a state).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OldLayer<N: Rem> {
    pub(crate) layer: u16,
    pub(super) entries: Vec<OldEntry>,
    pub(super) hulls: Vec<[HullOf<N>; 2]>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct OldEntry {
    pub(super) key: Key,
    pub(super) cells: u64,
    pub(super) region: u32,
    pub(super) first: u32,
}

impl<N: Rem> OldLayer<N> {
    pub(crate) fn new(layer: u16, states: usize) -> Self {
        OldLayer { layer, entries: Vec::new(), hulls: Vec::with_capacity(states) }
    }

    /// Append `o` (of this layer, past every state held).
    pub(crate) fn push(&mut self, o: &Old<N>) {
        debug_assert_eq!(o.layer, self.layer, "an old state of another layer");
        let bit = 1u64 << o.sk.local;
        match self.entries.last_mut() {
            Some(e) if (e.region, e.key) == (o.sk.region, o.sk.key) => {
                debug_assert!(e.cells < bit, "an old state before the last");
                e.cells |= bit;
            }
            last => {
                debug_assert!(last.is_none_or(|e| (e.region, e.key) < (o.sk.region, o.sk.key)), "an old state before the last");
                let first = u32::try_from(self.hulls.len()).expect("a layer past u32 old states");
                self.entries.push(OldEntry { key: o.sk.key, cells: bit, region: o.sk.region, first });
            }
        }
        self.hulls.push([o.hull, o.was]);
    }

    pub(crate) fn len(&self) -> usize {
        self.hulls.len()
    }

    fn entry_olds(&self, e: usize) -> impl Iterator<Item = Old<N>> + '_ {
        let x = self.entries[e];
        bits(x.cells).enumerate().map(move |(k, c)| {
            let [hull, was] = self.hulls[x.first as usize + k];
            Old { sk: Sk { region: x.region, key: x.key, local: c as u8 }, layer: self.layer, hull, was }
        })
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = Old<N>> + '_ {
        (0..self.entries.len()).flat_map(move |e| self.entry_olds(e))
    }

    /// States `r` (by place), in order.
    pub(crate) fn range(&self, r: std::ops::Range<usize>) -> impl Iterator<Item = Old<N>> + '_ {
        let e = self.entries.partition_point(|x| x.first as usize <= r.start).saturating_sub(1);
        let skip = r.start - self.entries.get(e).map_or(0, |x| x.first as usize);
        (e..self.entries.len()).flat_map(move |e| self.entry_olds(e)).skip(skip).take(r.len())
    }
}

/// A FRONTIER: the states whose hull grew at a frame - the NEW ones (a
/// layer, their hulls in its state order) and the OLD ones (expanded before).
#[derive(Clone, Default)]
pub struct Frontier<N: Rem> {
    pub new: Layer<N>,
    pub hulls: Vec<HullOf<N>>,
    pub old: ByLayer<N>,
}

impl<N: Rem> Frontier<N> {
    pub(crate) fn is_empty(&self) -> bool {
        self.new.is_empty() && self.old.is_empty()
    }

    pub fn old_states(&self) -> usize {
        self.old.iter().map(OldLayer::len).sum()
    }

    /// Its states, layers, hulls, made at `frame`: the new, then the grown.
    pub fn states(&self, frame: u32) -> impl Iterator<Item = Grown<N>> + '_ {
        super::hulls::frontier_states(&self.new, &self.hulls, frame, self.old.iter().flat_map(OldLayer::<N>::iter).map(Grown::from))
    }
}

