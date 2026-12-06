//! THE EMISSION of a kernel slice (plans/architecture.md, "The forward"): what
//! a body's `live & !error` lanes become - per lane its state's cell, key and
//! transfer - computed COLUMN-WISE, then merged over the slice's bodies
//! (`Merged`) and handed to the sink.
//!
//! Bodies share output slots (one per distinct root node), so a slice's
//! bodies repeat each other's reads. A kernel's EMISSION PLAN (`Plan`) lists
//! the distinct READS - a key field of an output shape (`KeyRead`: one
//! cell's, or the joint field's tuple), a transfer's root set (`ArcSlots`), a
//! cell's position sources (`PosSrc`),
//! level -1's (shape, cell column) - once, each body naming its own by
//! index. A slice evaluates each read ONCE over the union of the lanes the
//! bodies that name it take (`Cols`), lanes of equal values in one probe;
//! each body then ORs its fields' placed bits into its lanes' keys.

use std::collections::HashMap;

use anyhow::Result;

use celeste_core::arith::Arithmetic;
use celeste_engine::exact::{Code, FieldDict, MissKey, ShapeKeys, NONE};
use celeste_engine::shape::KeyRole;
use celeste_engine::runtime2::Rt2;

use super::{AsmKernel, KernelLanes};
use crate::transpile::graph::Ty;
use crate::transpile::kernel::AxisRoots;
use crate::search::rem::Capture;
use crate::storage::unit::lanes_of;
use crate::storage::visited::Key;

/// One per-row field of a key: its cell (the shape's dictionary), output
/// slot, and how the slot reads as its code (its type and `KeyRole`).
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct KeyField {
    pub cell: u32,
    root: usize,
    read: Read,
}

/// How a key field's slot reads as its code: its type and, for a number,
/// whether it is a position coordinate, as ONE discriminant. The reads
/// match it per field per slice; matching `(Ty, bool)` there cost 0.15% of
/// a bench frame's instructions.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Read {
    Num,
    Ival,
    Bool,
    PosNum,
    PosIval,
}

/// 16 lanes of 128-bit keys (or a field's placed bits in them) as two
/// planes of 64-bit words, low then high: ORed plane by plane, a body's key
/// assembly is vector code (as `[u128; 16]` it is scalar).
#[derive(Clone, Copy, Default)]
#[repr(align(64))]
pub(super) struct Placed([[u64; 16]; 2]);

impl Placed {
    /// `v` in the lanes of `m` (a masked store).
    #[inline]
    fn fill(&mut self, m: u16, v: u128) {
        use core::arch::x86_64::{_mm512_mask_storeu_epi64, _mm512_set1_epi64};
        for (plane, w) in self.0.iter_mut().zip([v as u64, (v >> 64) as u64]) {
            // SAFETY: AVX-512F is compiled in (`lanes` refuses to build
            // without); a plane is 16 words, two registers.
            unsafe {
                let (at, x) = (plane.as_mut_ptr() as *mut i64, _mm512_set1_epi64(w as i64));
                _mm512_mask_storeu_epi64(at, m as u8, x);
                _mm512_mask_storeu_epi64(at.add(8), (m >> 8) as u8, x);
            }
        }
    }

    #[inline]
    fn get(&self, i: usize) -> u128 {
        (self.0[1][i] as u128) << 64 | self.0[0][i] as u128
    }

    /// Lane `i`'s key.
    #[inline]
    fn key(&self, i: usize) -> Key {
        (self.0[1][i], self.0[0][i])
    }

    /// The lanes whose key is `k`.
    #[inline]
    fn same(&self, k: Key) -> u16 {
        use core::arch::x86_64::{_mm512_cmpeq_epi64_mask, _mm512_loadu_si512, _mm512_mask_cmpeq_epi64_mask, _mm512_set1_epi64};
        // SAFETY: AVX-512F is compiled in (`lanes`); a plane is 16 words,
        // two registers.
        unsafe {
            let (hi, lo) = (_mm512_set1_epi64(k.0 as i64), _mm512_set1_epi64(k.1 as i64));
            let half = |j: usize| {
                let m = _mm512_cmpeq_epi64_mask(lo, _mm512_loadu_si512(self.0[0].as_ptr().add(j).cast()));
                _mm512_mask_cmpeq_epi64_mask(m, hi, _mm512_loadu_si512(self.0[1].as_ptr().add(j).cast()))
            };
            half(0) as u16 | (half(8) as u16) << 8
        }
    }

    /// `part` with the bits `reads` placed ORed in; and the lanes they missed.
    #[inline]
    fn of_reads(part: u128, reads: &[u32], cols: &[ReadCol]) -> (Placed, u16) {
        use core::arch::x86_64::{_mm512_loadu_si512, _mm512_or_si512, _mm512_set1_epi64, _mm512_storeu_si512};
        // SAFETY (the blocks below): AVX-512F is compiled in (`lanes`); a
        // plane is 16 words, two registers.
        let (lo, hi) = unsafe { (_mm512_set1_epi64(part as u64 as i64), _mm512_set1_epi64((part >> 64) as u64 as i64)) };
        let (mut l, mut h) = ([lo; 2], [hi; 2]);
        let mut m = 0u16;
        for &r in reads {
            let c = &cols[r as usize];
            let p = &c.placed.0;
            unsafe {
                for (k, x) in l.iter_mut().enumerate() {
                    *x = _mm512_or_si512(*x, _mm512_loadu_si512(p[0].as_ptr().add(8 * k).cast()));
                }
                if c.high {
                    for (k, x) in h.iter_mut().enumerate() {
                        *x = _mm512_or_si512(*x, _mm512_loadu_si512(p[1].as_ptr().add(8 * k).cast()));
                    }
                }
            }
            m |= c.miss;
        }
        let mut out = Placed::default();
        unsafe {
            for (k, x) in l.into_iter().enumerate() {
                _mm512_storeu_si512(out.0[0].as_mut_ptr().add(8 * k).cast(), x);
            }
            for (k, x) in h.into_iter().enumerate() {
                _mm512_storeu_si512(out.0[1].as_mut_ptr().add(8 * k).cast(), x);
            }
        }
        (out, m)
    }

    /// Does any lane hold bits past the low word?
    #[inline]
    fn high(&self) -> bool {
        self.0[1].iter().fold(0, |a, &x| a | x) != 0
    }
}

/// The lanes of `of` whose boolean `(v, k)` equals lane `r`'s.
#[inline]
fn bool_same(v: u16, k: u16, r: usize, of: u16) -> u16 {
    let splat = |m: u16| if m >> r & 1 == 1 { 0xffff } else { 0 };
    of & !((v ^ splat(v)) | (k ^ splat(k)))
}

impl KeyField {
    /// The field of `cell` in `role` (a position coordinate keys without its
    /// whole pixels: `KeyRole::code`).
    pub(super) fn new(cell: u32, root: usize, ty: Ty, role: KeyRole) -> Result<KeyField> {
        let read = match (ty, role == KeyRole::Position) {
            (Ty::Num, false) => Read::Num,
            (Ty::Ival, false) => Read::Ival,
            (Ty::Bool | Ty::UBool, false) => Read::Bool,
            (Ty::Num, true) => Read::PosNum,
            (Ty::Ival, true) => Read::PosIval,
            (Ty::Bool | Ty::UBool, true) => anyhow::bail!("position cell {cell} is a boolean output: its row would have no cell"),
        };
        Ok(KeyField { cell, root, read })
    }

    /// The `(lo, hi)` code words of every lane of a number field (a
    /// position less its low end's whole pixels).
    #[inline]
    fn num_words<N: KernelLanes>(&self, buf: &[u8], half: usize) -> ([N::Raw; 16], [N::Raw; 16]) {
        let base = self.root;
        match self.read {
            Read::Num => {
                let w = N::col(buf, half, base);
                (w, w)
            }
            Read::Ival => (N::col(buf, half, base), N::col(buf, half, base + 64)),
            Read::PosNum => {
                let w = N::col(buf, half, base).map(|x| N::pos_words(x, x).0);
                (w, w)
            }
            Read::PosIval => {
                let (lo, hi) = (N::col(buf, half, base), N::col(buf, half, base + 64));
                let p: [(N::Raw, N::Raw); 16] = std::array::from_fn(|i| N::pos_words(lo[i], hi[i]));
                (p.map(|w| w.0), p.map(|w| w.1))
            }
            Read::Bool => unreachable!("a boolean field has no number words"),
        }
    }

    /// THE KEY READ of the lanes `need`: each one's code's placed bits in
    /// `d` into `placed`; returns the lanes whose code `d` lacks (`placed`
    /// 0, `MissKey`). A small dictionary is matched lane-parallel code by
    /// code, a big one probed once per distinct value among the lanes.
    #[inline]
    fn eval<N: KernelLanes>(&self, buf: &[u8], half: usize, d: &FieldDict<N>, need: u16, placed: &mut Placed) -> u16 {
        if self.read == Read::Bool {
            let (v, k) = N::masks(buf, half, self.root);
            let mut miss = 0u16;
            for (tri, lanes) in [(0, need & k & !v), (1, need & k & v), (2, need & !k)] {
                if lanes != 0 {
                    let p = d.find_bool_placed(tri);
                    placed.fill(lanes, p.unwrap_or(0));
                    if p.is_none() {
                        miss |= lanes;
                    }
                }
            }
            return miss;
        }
        let (lo, hi) = self.num_words::<N>(buf, half);
        if let Some(small) = d.small_nums() {
            let mut hit = 0u16;
            for &(word, p) in small {
                let eq = N::eq_word(&lo, &hi, word) & need;
                hit |= eq;
                placed.fill(eq, p);
            }
            placed.fill(need & !hit, 0);
            return need & !hit;
        }
        let mut miss = 0u16;
        let mut left = need;
        while left != 0 {
            let r = left.trailing_zeros() as usize;
            let same = N::eq_lanes(&lo, lo[r]) & N::eq_lanes(&hi, hi[r]) & left;
            left &= !same;
            let p = d.find_num_placed(Code::<N>::num(lo[r], hi[r]).word());
            placed.fill(same, p.unwrap_or(0));
            if p.is_none() {
                miss |= same;
            }
        }
        miss
    }

    /// The lanes of `of` whose slot holds lane `r`'s value (so its code).
    #[inline]
    fn same_as<N: KernelLanes>(&self, buf: &[u8], half: usize, r: usize, of: u16) -> u16 {
        match self.read {
            Read::Bool => {
                let (v, k) = N::masks(buf, half, self.root);
                bool_same(v, k, r, of)
            }
            Read::Num | Read::PosNum => {
                let c = N::col(buf, half, self.root);
                of & N::eq_lanes(&c, c[r])
            }
            Read::Ival | Read::PosIval => {
                let (lo, hi) = (N::col(buf, half, self.root), N::col(buf, half, self.root + 64));
                of & N::eq_lanes(&lo, lo[r]) & N::eq_lanes(&hi, hi[r])
            }
        }
    }

    /// Lane `i`'s code.
    fn code<N: KernelLanes>(&self, buf: &[u8], half: usize, i: usize) -> Code<N> {
        let w = |o: usize| N::lane(buf, half, o, i);
        let base = self.root;
        let pos = |lo: N::Raw, hi: N::Raw| {
            let (a, b) = N::pos_words(lo, hi);
            Code::num(a, b)
        };
        match self.read {
            Read::Num => Code::num(w(base), w(base)),
            Read::Ival => Code::num(w(base), w(base + 64)),
            Read::Bool => {
                let (v, k) = N::masks(buf, half, base);
                Code::boolean((k >> i & 1 == 1).then_some(v >> i & 1 == 1))
            }
            Read::PosNum => pos(w(base), w(base)),
            Read::PosIval => pos(w(base), w(base + 64)),
        }
    }
}

/// A KEY FIELD's read at emission: one cell's slot, or the JOINT field's
/// members (`shape::JOINT`), each a slot or a constant of the outcome, read
/// as one tuple.
#[derive(Clone, PartialEq, Eq, Hash)]
pub(super) enum KeyRead<N: Arithmetic> {
    One(KeyField),
    Joint { cell: u32, members: Box<[Member<N>]> },
}

/// A joint member at emission: per row, or the outcome's constant.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Member<N: Arithmetic> {
    Slot(KeyField),
    Konst(Code<N>),
}

impl<N: KernelLanes> KeyRead<N> {
    /// The cell its field goes by (`Layout::keyed`).
    #[inline]
    pub(super) fn cell(&self) -> u32 {
        match self {
            KeyRead::One(f) => f.cell,
            KeyRead::Joint { cell, .. } => *cell,
        }
    }

    /// THE KEY READ `read` of the lanes `need` (`KeyField::eval`'s; a
    /// joint field's: `eval_joint`, its missed tuples into `tuples`).
    #[inline]
    #[allow(clippy::too_many_arguments)]
    fn eval(&self, read: u32, buf: &[u8], half: usize, d: &FieldDict<N>, need: u16, placed: &mut Placed, tuples: &mut Tuples<N>) -> u16 {
        match self {
            KeyRead::One(f) => f.eval::<N>(buf, half, d, need, placed),
            KeyRead::Joint { cell, members } => Self::eval_joint(read, *cell, members, buf, half, d, need, placed, tuples),
        }
    }

    /// The lanes of `of` whose field (a joint one's every member) holds lane
    /// `r`'s value.
    #[inline]
    fn same_as(&self, buf: &[u8], half: usize, r: usize, of: u16) -> u16 {
        match self {
            KeyRead::One(f) => f.same_as::<N>(buf, half, r, of),
            KeyRead::Joint { members, .. } => Self::same_tuple(members, buf, half, r, of),
        }
    }

    /// The lanes of `of` whose tuple of `members` is lane `r`'s.
    #[inline]
    fn same_tuple(members: &[Member<N>], buf: &[u8], half: usize, r: usize, of: u16) -> u16 {
        members.iter().fold(of, |of, m| match m {
            Member::Slot(f) => f.same_as::<N>(buf, half, r, of),
            Member::Konst(_) => of,
        })
    }

    /// A JOINT field's key read: the lanes of one tuple (equal in every
    /// per-row member) looked up once, each tuple by content; a tuple the
    /// field lacks kept in `tuples` with its lanes (`miss_key` copies it).
    /// Out of line: the reads of a room without platforms only test for it.
    #[inline(never)]
    #[allow(clippy::too_many_arguments)]
    fn eval_joint(read: u32, cell: u32, members: &[Member<N>], buf: &[u8], half: usize, d: &FieldDict<N>, need: u16, placed: &mut Placed, tuples: &mut Tuples<N>) -> u16 {
        let mut miss = 0u16;
        let mut left = need;
        while left != 0 {
            let r = left.trailing_zeros() as usize;
            let same = Self::same_tuple(members, buf, half, r, left);
            left &= !same;
            let at = tuples.codes.len();
            tuples.codes.extend(members.iter().map(|m| m.code(buf, half, r)));
            match d.find_row(&tuples.codes[at..]) {
                NONE => {
                    placed.fill(same, 0);
                    miss |= same;
                    let terms = tuples.codes[at..].iter().fold(0u64, |h, &code| h.wrapping_add(MissKey::<N>::term(cell, code)));
                    tuples.missed.push((read, same, at as u32, terms));
                }
                i => {
                    placed.fill(same, d.place(i));
                    tuples.codes.truncate(at);
                }
            }
        }
        miss
    }

    /// Lane `i`'s codes, in order (a joint field's tuple).
    #[inline]
    fn codes(&self, buf: &[u8], half: usize, i: usize, mut push: impl FnMut(Code<N>)) {
        match self {
            KeyRead::One(f) => push(f.code::<N>(buf, half, i)),
            KeyRead::Joint { members, .. } => members.iter().for_each(|m| push(m.code(buf, half, i))),
        }
    }
}

/// A slice's JOINT tuples its key reads missed (`KeyRead::eval_joint`):
/// per group of lanes its read, lanes, place in `codes` (its members' codes,
/// flat) and their content-hash terms summed (`MissKey::term`), which a
/// lane's content copies (`miss_key`) instead of reading the tuple again.
pub(super) struct Tuples<N: Arithmetic> {
    codes: Vec<Code<N>>,
    missed: Vec<(u32, u16, u32, u64)>,
}

impl<N: Arithmetic> Default for Tuples<N> {
    fn default() -> Self {
        Tuples { codes: Vec::new(), missed: Vec::new() }
    }
}

impl<N: Arithmetic> Tuples<N> {
    /// Read `read`'s missed tuple at lane `i`: its codes and their terms.
    #[inline]
    fn of(&self, read: u32, i: usize, width: usize) -> Option<(&[Code<N>], u64)> {
        let &(_, _, at, terms) = self.missed.iter().find(|t| t.0 == read && t.1 >> i & 1 == 1)?;
        Some((&self.codes[at as usize..at as usize + width], terms))
    }
}

impl<N: KernelLanes> Member<N> {
    #[inline]
    fn code(&self, buf: &[u8], half: usize, i: usize) -> Code<N> {
        match self {
            Member::Slot(f) => f.code::<N>(buf, half, i),
            Member::Konst(c) => *c,
        }
    }
}

/// `ArcSlots::words`: two words per transfer root, then the outcome's `fin`
/// flag. The words alone do not decode (zero fin words are no `fin` without
/// a fin root, `fin = Some((0, 0))` with one), and `UnitSink::xfer_id_raw`'s
/// cache is keyed on them.
pub(crate) const RAW_WORDS: usize = 4 * AxisRoots::N + 1;
pub(crate) type RawWords<N> = [<N as Arithmetic>::Raw; RAW_WORDS];

/// A body's transfer roots (`kernel::ArcRoots`) as (offset, kind), in
/// `ArcRoots::nodes`' order; `fin`: the outcome ends with a player.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct ArcSlots {
    pub roots: [(usize, Ty); 2 * AxisRoots::N],
    pub fin: bool,
}

impl ArcSlots {
    /// The roots the transfer reads (without a `fin`, not the fin roots).
    #[inline]
    pub(super) fn read_roots(&self) -> impl Iterator<Item = (usize, (usize, Ty))> + '_ {
        let fin = self.fin;
        self.roots.iter().copied().enumerate().filter(move |(k, _)| fin || k % AxisRoots::N != AxisRoots::FIN)
    }

    /// Lane `i`'s transfer as plain words off the output slots: per root
    /// its (low, high) raws, a boolean root's (value, known) bits, the fin
    /// roots 0 where the outcome has none, and the `fin` flag last.
    fn words<N: KernelLanes>(&self, buf: &[u8], half: usize, i: usize) -> RawWords<N> {
        let w = |o: usize| N::lane(buf, half, o, i);
        let mut out = [N::Raw::default(); RAW_WORDS];
        for (k, (off, kind)) in self.read_roots() {
            let (lo, hi) = match kind {
                Ty::Num => (w(off), w(off)),
                Ty::Ival => (w(off), w(off + 64)),
                Ty::Bool | Ty::UBool => {
                    let (v, known) = N::masks(buf, half, off);
                    (N::Raw::from((v >> i & 1) as u32), N::Raw::from((known >> i & 1) as u32))
                }
            };
            out[2 * k] = lo;
            out[2 * k + 1] = hi;
        }
        out[RAW_WORDS - 1] = N::Raw::from(self.fin as u32);
        out
    }

    /// The lanes of `of` whose transfer is lane `r`'s: every root it reads
    /// equal (what `words` reads of it).
    #[inline]
    fn same_as<N: KernelLanes>(&self, buf: &[u8], half: usize, r: usize, of: u16) -> u16 {
        let mut m = of;
        for (_, (off, kind)) in self.read_roots() {
            m = match kind {
                Ty::Num => {
                    let c = N::col(buf, half, off);
                    m & N::eq_lanes(&c, c[r])
                }
                Ty::Ival => {
                    let (lo, hi) = (N::col(buf, half, off), N::col(buf, half, off + 64));
                    m & N::eq_lanes(&lo, lo[r]) & N::eq_lanes(&hi, hi[r])
                }
                Ty::Bool | Ty::UBool => {
                    let (v, k) = N::masks(buf, half, off);
                    bool_same(v, k, r, m)
                }
            };
            if m == 1 << r {
                break;
            }
        }
        m
    }

    /// The record's pair of the transfer `words` (`rem::decode`). An
    /// undecided `took` is FATAL: the record would be an unchecked claim
    /// about the remainder; so is a refused transfer.
    fn decode<N: KernelLanes>(&self, words: &RawWords<N>, chunk: &Rt2<N>, lane: usize, outcome: usize) -> crate::search::rem::Pair<N> {
        let one = N::Raw::from(1u32);
        let num = |r: N::Raw| N::from_raw(r).unwrap_or_else(|| panic!("arc edges: shape {:#x} outcome {outcome} lane {lane}: a transfer root {r:?} is no number", chunk.shape_hash()));
        let axis = |a: usize| -> Capture<N> {
            let base = a * AxisRoots::N;
            let pair = |k: usize| (num(words[2 * (base + k)]), num(words[2 * (base + k) + 1]));
            assert!(
                self.roots[base].1 == Ty::Bool && words[2 * base + 1] == one,
                "arc edges: shape {:#x} outcome {outcome} lane {lane}: axis {a}'s `took` is not a decided boolean",
                chunk.shape_hash()
            );
            Capture { took: words[2 * base] == one, pre: pair(1), frag: pair(2), ox: pair(3), fin: self.fin.then(|| pair(AxisRoots::FIN)) }
        };
        crate::search::rem::decode(&axis(0), &axis(1)).unwrap_or_else(|e| panic!("arc edges: shape {:#x} outcome {outcome} lane {lane}: {e}", chunk.shape_hash()))
    }
}

/// One whole-pixel coordinate of an emitted row: an output root or a constant.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum PosSrc {
    Root(usize),
    Konst(i16),
}

/// The sources of a row's cell: player x/y and room x/y (`None`: no
/// numeric player position, `NO_CELL`, as `cells::block_cells`).
pub(super) type PosSet = Option<[PosSrc; 4]>;

/// The cells of the lanes `need` of a position set (`start`: the kernel's
/// room), as `cells::block_cells` labels them (`room_offset`).
fn cells_of<N: KernelLanes>(set: &PosSet, buf: &[u8], half: usize, need: u16, start: (i16, i16), out: &mut [u32; 16]) {
    use crate::storage::cells::{cell_of, room_offset, NO_CELL};
    let Some(srcs) = set else {
        *out = [NO_CELL; 16];
        return;
    };
    let read = |s: PosSrc| -> [i16; 16] {
        match s {
            PosSrc::Root(base) => N::col(buf, half, base).map(N::whole),
            PosSrc::Konst(v) => [v; 16],
        }
    };
    let (px, py, rx, ry) = (read(srcs[0]), read(srcs[1]), read(srcs[2]), read(srcs[3]));
    let mut room: Option<((i16, i16), (i32, i32))> = None;
    for i in lanes_of(need) {
        let (ox, oy) = match room {
            Some((r, o)) if r == (rx[i], ry[i]) => o,
            _ => {
                let o = room_offset(start, rx[i], ry[i]).unwrap_or_else(|e| panic!("emitted row: {e:#}"));
                room = Some(((rx[i], ry[i]), o));
                o
            }
        };
        out[i] = cell_of(px[i] as i32 + ox, py[i] as i32 + oy).unwrap_or_else(|e| panic!("emitted row: {e}"));
    }
}

/// An outcome's uniform fields in a key space: the packed codes that hit,
/// and the `(cell, code)` of those that miss (`MissKey`'s, by the cell each
/// goes by), with their content-hash terms summed (`MissKey::term`): the
/// uniform part of a lane's content (`miss_key`), made once.
pub(super) struct PartKey<N: Arithmetic> {
    pub key: u128,
    pub missing: Vec<(u32, Code<N>)>,
    missing_terms: u64,
}

impl<N: Arithmetic> Default for PartKey<N> {
    fn default() -> Self {
        PartKey { key: 0, missing: Vec::new(), missing_terms: 0 }
    }
}

impl<N: Arithmetic> PartKey<N> {
    /// `t`'s uniform fields (those whose every cell is uniform in it) in
    /// `sk` (`None`: a shape the key space lacks, every one missing), the
    /// template's layout checked against the key space's.
    pub(super) fn of(t: &super::AccTemplate<N>, sk: Option<&ShapeKeys<N>>) -> PartKey<N> {
        if let Some(sk) = sk {
            let (have, want) = (sk.layout(), &t.layout);
            assert!(have.joint() == want.joint() || have.sig() != want.sig(), "exact keys: shape {:#x} under two key layouts", t.shape_hash);
            assert!(**have == **want, "exact keys: two shapes under the hash {:#x} (a shape-hash collision)", t.shape_hash);
        }
        let mut p = PartKey::default();
        let mut row = Vec::new();
        // By cell: a field's at the cell it goes by, the joint field's at
        // its first member, uniform where its every member is.
        for &(c, code) in &t.uniform {
            row.clear();
            match t.layout.role(c) {
                KeyRole::Joint(0) => {
                    let joint = t.layout.joint();
                    row.extend(joint.iter().map_while(|&m| t.uniform.binary_search_by_key(&m, |u| u.0).ok().map(|i| t.uniform[i].1)));
                    if row.len() < joint.len() {
                        continue;
                    }
                }
                KeyRole::Joint(_) => continue,
                _ => row.push(code),
            }
            let d = sk.map(|sk| sk.field(c as usize).unwrap_or_else(|| panic!("uniform cell {c} is not a field of shape {:#x}", t.shape_hash)));
            match d.map_or(NONE, |d| d.find_row(&row)) {
                NONE => p.missing.extend(row.iter().map(|&code| (c, code))),
                i => p.key |= d.expect("a hit has its dictionary").place(i),
            }
        }
        p.missing_terms = p.missing.iter().fold(0u64, |s, &(c, code)| s.wrapping_add(MissKey::<N>::term(c, code)));
        p
    }
}

/// What a body reads at emission, as indices into its kernel's `Plan`.
pub(super) struct BodyPlan {
    /// Its output shape (`Plan::shapes`).
    shape: u32,
    /// Its key fields (`Plan::reads`), as `Plan::body_reads[reads]`, by cell.
    reads: std::ops::Range<u32>,
    arc: u32,
    pos: u32,
    /// Its (output shape, position set) column (`Plan::columns`).
    column: u32,
}

/// A kernel's EMISSION PLAN (module doc): its distinct reads, each body's
/// by index.
pub(super) struct Plan<N: Arithmetic> {
    /// The output shapes (`AccTemplate::shape_hash`).
    shapes: Vec<u64>,
    /// Key fields: (output shape, field) - a field's dictionary is its
    /// shape's.
    reads: Vec<(u32, KeyRead<N>)>,
    body_reads: Vec<u32>,
    /// Transfer root sets, each with the outcome of its first body (named
    /// by a decode failure).
    arcs: Vec<(ArcSlots, usize)>,
    pos: Vec<PosSet>,
    /// The COLUMNS, (output shape, position set) pairs: level -1's
    /// verdicts and the sink's targets (`unit::Targets`) are per column.
    columns: Vec<(u32, u32)>,
    pub bodies: Vec<BodyPlan>,
}

/// What a body reads at emission, before the plan interns it.
pub(super) struct BodyReads<N: Arithmetic> {
    pub outcome: usize,
    pub shape: u64,
    /// Its per-row key fields, by cell.
    pub key_fields: Vec<KeyRead<N>>,
    pub arc: ArcSlots,
    pub pos: PosSet,
}

/// Index of `x` in `v`, appended if new.
fn intern<T: Clone + Eq + std::hash::Hash>(v: &mut Vec<T>, at: &mut HashMap<T, u32>, x: T) -> u32 {
    *at.entry(x.clone()).or_insert_with(|| {
        v.push(x);
        v.len() as u32 - 1
    })
}

impl<N: Arithmetic> Plan<N> {
    /// The plan of a kernel's bodies (in body order).
    pub(super) fn of(bodies: &[BodyReads<N>]) -> Plan<N> {
        let mut p = Plan { shapes: Vec::new(), reads: Vec::new(), body_reads: Vec::new(), arcs: Vec::new(), pos: Vec::new(), columns: Vec::new(), bodies: Vec::with_capacity(bodies.len()) };
        let (mut shapes, mut reads, mut arcs, mut pos, mut columns) = (HashMap::new(), HashMap::new(), HashMap::new(), HashMap::new(), HashMap::new());
        let mut arc_sets: Vec<ArcSlots> = Vec::new();
        for b in bodies {
            let shape = intern(&mut p.shapes, &mut shapes, b.shape);
            let first = p.body_reads.len() as u32;
            for f in &b.key_fields {
                let r = intern(&mut p.reads, &mut reads, (shape, f.clone()));
                p.body_reads.push(r);
            }
            let n = arc_sets.len();
            let arc = intern(&mut arc_sets, &mut arcs, b.arc);
            if arc as usize == n {
                p.arcs.push((b.arc, b.outcome));
            }
            let ps = intern(&mut p.pos, &mut pos, b.pos);
            let column = intern(&mut p.columns, &mut columns, (shape, ps));
            p.bodies.push(BodyPlan { shape, reads: first..p.body_reads.len() as u32, arc, pos: ps, column });
        }
        assert!(p.arcs.len() < 1 << 16 && p.columns.len() < 1 << 16, "an emission plan past 2^16 arcs or columns");
        p
    }
}

/// A slice's columns (module doc), one per entry of the kernel's plan: the
/// lanes it is needed for and its value per lane. Per thread, shared by
/// every kernel (sized to the largest plan run so far).
#[derive(Default)]
struct Cols {
    read_need: Vec<u16>,
    reads: Vec<ReadCol>,
    arc_need: Vec<u16>,
    arc_ids: Vec<[u32; 16]>,
    pos_need: Vec<u16>,
    cells: Vec<[u32; 16]>,
    col_need: Vec<u16>,
    drop_mask: Vec<u16>,
    targets: Vec<crate::storage::unit::Targets>,
    arc_of: Unified,
    col_of: Unified,
    merged: Merged,
}

/// A read's column: its lanes' placed bits (high words, a key's past 64
/// bits, if `high`) and the lanes whose code its dictionary lacks.
#[derive(Clone, Copy, Default)]
struct ReadCol {
    placed: Placed,
    miss: u16,
    high: bool,
}

/// A slice's columns (or arcs) made ONE where their lanes hold the same:
/// per column the one it is now.
#[derive(Default)]
struct Unified {
    of: Vec<u32>,
    list: Vec<u32>,
}

impl Unified {
    fn reset(&mut self, n: usize) {
        self.of.resize(n.max(self.of.len()), 0);
        self.list.clear();
    }

    /// Column `k`'s, the first one `same(q)` as it (`k`: none; listed).
    #[inline]
    fn add(&mut self, k: u32, same: impl Fn(u32) -> bool) -> u32 {
        let q = self.list.iter().copied().find(|&q| same(q)).unwrap_or(k);
        if q == k {
            self.list.push(k);
        }
        self.of[k as usize] = q;
        q
    }
}

/// The lanes where `a` is `b`.
#[inline]
fn same_lanes(a: &[u32; 16], b: &[u32; 16]) -> u16 {
    use core::arch::x86_64::{_mm512_cmpeq_epi32_mask, _mm512_loadu_si512};
    // SAFETY: AVX-512F is compiled in (`lanes`); 16 words are a register.
    unsafe { _mm512_cmpeq_epi32_mask(_mm512_loadu_si512(a.as_ptr().cast()), _mm512_loadu_si512(b.as_ptr().cast())) }
}

/// `a`'s lanes `m` made `b`'s.
#[inline]
fn set_lanes(a: &mut [u32; 16], m: u16, b: &[u32; 16]) {
    use core::arch::x86_64::{_mm512_loadu_si512, _mm512_mask_storeu_epi32};
    // SAFETY: as `same_lanes`.
    unsafe { _mm512_mask_storeu_epi32(a.as_mut_ptr().cast(), m, _mm512_loadu_si512(b.as_ptr().cast())) }
}

/// A slice's emissions MERGED: per (arc, column, key) the lanes reaching it
/// by any body - a lane's bodies end alike ~2.5 times over, and its source's
/// other cells with it - before the unit's table sees them.
#[derive(Default)]
struct Merged {
    of: Vec<(Key, u32, u16)>,
    /// Open addressing, at most half full: `base` + an entry + 1 (others
    /// are past slices': empty).
    index: Vec<u32>,
    base: u32,
}

impl Merged {
    fn clear(&mut self) {
        self.base += self.of.len() as u32;
        self.of.clear();
        if self.base > 1 << 31 {
            self.index.fill(0);
            self.base = 0;
        }
    }

    #[inline]
    fn slot(&self, k: Key, pair: u32) -> usize {
        let h = (k.1 ^ k.0.rotate_left(32)).wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ (pair as u64).wrapping_mul(0xc2b2_ae3d_27d4_eb4f);
        (h >> (64 - self.index.len().trailing_zeros())) as usize
    }

    #[cold]
    fn grow(&mut self) {
        let n = (self.index.len() * 2).max(1 << 10);
        self.index.clear();
        self.index.resize(n, 0);
        for e in 0..self.of.len() {
            let (k, pair, _) = self.of[e];
            let mut i = self.slot(k, pair);
            while self.index[i] > self.base {
                i = (i + 1) & (n - 1);
            }
            self.index[i] = self.base + e as u32 + 1;
        }
    }

    /// `lanes` reach key `k` in pair `pair`.
    #[inline]
    fn or(&mut self, k: Key, pair: u32, lanes: u16) {
        if (self.of.len() + 1) * 2 > self.index.len() {
            self.grow();
        }
        let m = self.index.len() - 1;
        let mut i = self.slot(k, pair);
        while let Some(e) = self.index[i].checked_sub(self.base + 1) {
            let x = &mut self.of[e as usize];
            if x.0 == k && x.1 == pair {
                x.2 |= lanes;
                return;
            }
            i = (i + 1) & m;
        }
        self.of.push((k, pair, lanes));
        self.index[i] = self.base + self.of.len() as u32;
    }
}

/// `v` at least `n` long, its first `n` zeroed.
fn zeroed<T: Clone + Default>(v: &mut Vec<T>, n: usize) {
    if v.len() < n {
        v.resize(n, T::default());
    }
    v[..n].fill(T::default());
}

/// `v` at least `n` long.
fn sized<T: Clone + Default>(v: &mut Vec<T>, n: usize) {
    if v.len() < n {
        v.resize(n, T::default());
    }
}

impl Cols {
    fn reset<N: Arithmetic>(&mut self, plan: &Plan<N>) {
        zeroed(&mut self.read_need, plan.reads.len());
        sized(&mut self.reads, plan.reads.len());
        zeroed(&mut self.arc_need, plan.arcs.len());
        sized(&mut self.arc_ids, plan.arcs.len());
        zeroed(&mut self.pos_need, plan.pos.len());
        sized(&mut self.cells, plan.pos.len());
        zeroed(&mut self.col_need, plan.columns.len());
        zeroed(&mut self.drop_mask, plan.columns.len());
        sized(&mut self.targets, plan.columns.len());
        self.arc_of.reset(plan.arcs.len());
        self.col_of.reset(plan.columns.len());
    }
}

thread_local! {
    static COLS: std::cell::RefCell<Cols> = std::cell::RefCell::new(Cols::default());
}

/// What a slice's emission reads besides the kernel's outputs.
pub(super) struct Slice<'a, N: Arithmetic> {
    pub chunk: &'a Rt2<N>,
    pub lanes: &'a [usize],
    pub buf: &'a [u8],
    /// The output buffer's halves' distance (`KernelLanes`).
    pub half: usize,
    /// The bodies that emit, each the lanes it does (`live & !error`, the dup
    /// masks applied; level -1's drops go, here).
    pub takes: &'a mut Vec<(u32, u16)>,
    /// Per outcome, its uniform fields keyed (`PartKey`, by key space
    /// generation).
    pub parts: &'a mut [(u64, PartKey<N>)],
    /// The joint tuples the key reads missed (`Tuples`).
    pub tuples: &'a mut Tuples<N>,
}

impl<N: KernelLanes> AsmKernel<N> {
    /// THE EMISSION of one slice (module doc): the cells, level -1, the
    /// keys and transfers, column-wise; then each body's lanes into the
    /// sink.
    pub(super) fn emit(&self, s: Slice<N>, sink: &mut crate::storage::unit::UnitSink<N>) {
        let mut cols = COLS.with(|c| std::mem::take(&mut *c.borrow_mut()));
        self.emit_with(&mut cols, s, sink);
        COLS.with(|c| *c.borrow_mut() = cols);
    }

    fn emit_with(&self, c: &mut Cols, s: Slice<N>, sink: &mut crate::storage::unit::UnitSink<N>) {
        let plan = &self.plan;
        let Slice { chunk, lanes, buf, half, takes, parts, tuples } = s;
        tuples.codes.clear();
        tuples.missed.clear();
        c.reset(plan);
        // THE CELLS, per position set.
        for &(bi, take) in &*takes {
            c.pos_need[plan.bodies[bi as usize].pos as usize] |= take;
        }
        let start = (self.room.x, self.room.y);
        for (k, set) in plan.pos.iter().enumerate() {
            if c.pos_need[k] != 0 {
                cells_of::<N>(set, buf, half, c.pos_need[k], start, &mut c.cells[k]);
            }
        }
        // LEVEL -1 first, per column: a dropped cell's row needs no key,
        // transfer or lookup.
        if sink.drops_at_emission() {
            for &(bi, take) in &*takes {
                c.col_need[plan.bodies[bi as usize].column as usize] |= take;
            }
            for (k, &(shape, pos)) in plan.columns.iter().enumerate() {
                if c.col_need[k] != 0 {
                    c.drop_mask[k] = sink.minus_one_drops(plan.shapes[shape as usize], &c.cells[pos as usize], c.col_need[k]);
                    c.col_need[k] = 0;
                }
            }
            takes.retain_mut(|(bi, take)| {
                *take &= !c.drop_mask[plan.bodies[*bi as usize].column as usize];
                *take != 0
            });
        }
        if takes.is_empty() {
            return;
        }
        // The emitted lanes' TARGETS, per column, the columns of one shape
        // and the same cells one.
        for &(bi, take) in &*takes {
            c.col_need[plan.bodies[bi as usize].column as usize] |= take;
        }
        for (k, &(shape, pos)) in plan.columns.iter().enumerate() {
            let (need, cells) = (c.col_need[k], &c.cells[pos as usize]);
            if need != 0 {
                let q = c.col_of.add(k as u32, |q| plan.columns[q as usize].0 == shape && need & c.col_need[q as usize] & !same_lanes(&c.targets[q as usize].cells, cells) == 0);
                set_lanes(&mut c.targets[q as usize].cells, need, cells);
                c.col_need[q as usize] |= need;
            }
        }
        for &q in &c.col_of.list {
            sink.targets(plan.shapes[plan.columns[q as usize].0 as usize], c.col_need[q as usize], lanes, &mut c.targets[q as usize]);
        }
        // THE KEYS' READS, each over the lanes of every body naming it.
        let keys = sink.keys();
        let sks: Vec<Option<&ShapeKeys<N>>> = plan.shapes.iter().map(|&h| keys.shape(h)).collect();
        for &(bi, take) in &*takes {
            let b = &plan.bodies[bi as usize];
            for &r in &plan.body_reads[b.reads.start as usize..b.reads.end as usize] {
                c.read_need[r as usize] |= take;
            }
            c.arc_need[b.arc as usize] |= take;
        }
        for (r, (shape, f)) in plan.reads.iter().enumerate() {
            let need = c.read_need[r];
            if need == 0 {
                continue;
            }
            let col = &mut c.reads[r];
            col.miss = match sks[*shape as usize] {
                Some(sk) => {
                    let d = sk.field(f.cell() as usize).unwrap_or_else(|| panic!("key field cell {} is not a field of shape {:#x}", f.cell(), sk.layout().hash()));
                    f.eval(r as u32, buf, half, d, need, &mut col.placed, tuples)
                }
                // A shape the key space lacks: every lane new, its partial
                // key empty.
                None => {
                    col.placed = Placed::default();
                    need
                }
            };
            col.high = col.placed.high();
        }
        // THE TRANSFERS, per root set: lanes of one transfer one lookup
        // (every push needs its edge's).
        for (k, (set, outcome)) in plan.arcs.iter().enumerate() {
            let mut left = c.arc_need[k];
            while left != 0 {
                let r = left.trailing_zeros() as usize;
                let same = set.same_as::<N>(buf, half, r, left);
                left &= !same;
                let words = set.words::<N>(buf, half, r);
                let id = sink.xfer_id_raw(&words, |w| set.decode(w, chunk, lanes[r], *outcome));
                for i in lanes_of(same) {
                    c.arc_ids[k][i] = id;
                }
            }
            let need = c.arc_need[k];
            if need != 0 {
                let q = c.arc_of.add(k as u32, |q| need & c.arc_need[q as usize] & !same_lanes(&c.arc_ids[q as usize], &c.arc_ids[k]) == 0) as usize;
                if q != k {
                    let ids = c.arc_ids[k];
                    set_lanes(&mut c.arc_ids[q], need, &ids);
                    c.arc_need[q] |= need;
                }
            }
        }
        // Each body's emissions: its keys assembled, into the sink.
        let generation = keys.generation();
        for &(bi, take) in &*takes {
            let bi = bi as usize;
            let (b, body) = (&plan.bodies[bi], &self.bodies[bi]);
            let template = &self.acc_templates[body.outcome];
            let (shape, sk) = (plan.shapes[b.shape as usize], sks[b.shape as usize]);
            if sk.is_none() {
                sink.note_shape(&template.layout);
            }
            if parts[body.outcome].0 != generation {
                parts[body.outcome] = (generation, PartKey::of(template, sk));
            }
            let part = &parts[body.outcome].1;
            let reads = &plan.body_reads[b.reads.start as usize..b.reads.end as usize];
            let (mut keys, miss) = Placed::of_reads(part.key, reads, &c.reads);
            let provisional = if part.missing.is_empty() { miss & take } else { take };
            // The lanes of one content (the same codes hit, the same missed)
            // one key.
            let mut left = provisional;
            while left != 0 {
                let i = left.trailing_zeros() as usize;
                let alike = reads.iter().fold(left & keys.same(keys.key(i)), |of, &r| match c.reads[r as usize].miss {
                    miss if miss >> i & 1 == 0 => of & !miss,
                    miss => plan.reads[r as usize].1.same_as(buf, half, i, of & miss),
                });
                let k = sink.provisional_key(|m| self.miss_key(m, bi, buf, half, i, &c.reads, tuples, shape, keys.get(i), part));
                keys.fill(alike, (k.0 as u128) << 64 | k.1 as u128);
                left &= !alike;
            }
            let (arc, column) = (c.arc_of.of[b.arc as usize], c.col_of.of[b.column as usize]);
            let targets = &c.targets[column as usize];
            let cols = &self.body_cols[bi];
            let mut left = match sink.admit(shape, take, targets, |i| keys.key(i), &template.union, |row, i| cols.push_row(row, buf, half, i, keys.key(i), targets.cells[i])) {
                Ok(lanes) => lanes,
                Err(e) => panic!("frame step: {e:#}"),
            };
            while left != 0 {
                let k = keys.key(left.trailing_zeros() as usize);
                let lanes = keys.same(k) & left;
                c.merged.or(k, arc << 16 | column, lanes);
                left &= !lanes;
            }
        }
        for &(key, pair, lanes) in &c.merged.of {
            sink.bundle(lanes, key, &c.targets[pair as usize & 0xffff], &c.arc_ids[pair as usize >> 16]);
        }
        c.merged.clear();
    }

    /// Body `bi`'s lane `i`'s exact content where a code is missing, into
    /// `m`: its fields that hit packed (`partial`), and by cell the codes
    /// missing - the outcome's uniform ones (`part`) and those of the body's
    /// fields whose read missed the lane (`reads`; a joint field's tuple
    /// under its cell, copied from the slice's `tuples`) -
    /// `exact::KeySpace::row_keys`' content. The few
    /// per-row fields are put in place among the uniform ones, copied in
    /// runs: no sort. A field twice is FATAL. Returns its content hash (the
    /// uniform part's terms summed once).
    #[allow(clippy::too_many_arguments)]
    #[inline(never)]
    fn miss_key(&self, m: &mut MissKey<N>, bi: usize, buf: &[u8], half: usize, i: usize, reads: &[ReadCol], tuples: &Tuples<N>, shape: u64, partial: u128, part: &PartKey<N>) -> u64 {
        let b = &self.plan.bodies[bi];
        let uniform = &part.missing[..];
        (m.shape, m.partial) = (shape, ((partial >> 64) as u64, partial as u64));
        m.missing.clear();
        let (mut at, mut last, mut h) = (0usize, None, part.missing_terms);
        for &k in &self.plan.body_reads[b.reads.start as usize..b.reads.end as usize] {
            if reads[k as usize].miss >> i & 1 == 0 {
                continue;
            }
            let f = &self.plan.reads[k as usize].1;
            let c = f.cell();
            let j = at + uniform[at..].partition_point(|u| u.0 < c);
            assert!(last.is_none_or(|l| l < c) && uniform.get(j).is_none_or(|u| u.0 != c), "exact keys: shape {shape:#x} body {bi}: field {c} twice, or out of order, in a row's content");
            m.missing.extend_from_slice(&uniform[at..j]);
            // A joint tuple its read missed is copied; any other field read.
            let missed = match f {
                KeyRead::Joint { members, .. } => tuples.of(k, i, members.len()),
                KeyRead::One(_) => None,
            };
            match missed {
                Some((codes, terms)) => {
                    h = h.wrapping_add(terms);
                    m.missing.extend(codes.iter().map(|&code| (c, code)));
                }
                None => f.codes(buf, half, i, |code| {
                    h = h.wrapping_add(MissKey::<N>::term(c, code));
                    m.missing.push((c, code));
                }),
            }
            (at, last) = (j, Some(c));
        }
        m.missing.extend_from_slice(&uniform[at..]);
        MissKey::<N>::hash_with(shape, m.partial, h)
    }
}
