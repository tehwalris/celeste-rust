//! THE EMISSION of a kernel slice (plans/architecture.md, "The forward"): what
//! a body's `live & !error` lanes become - per lane its state's cell, key and
//! transfer - computed COLUMN-WISE, then handed to the sink a body at a time
//! (`unit::BodyEmits`).
//!
//! Bodies share output slots (one per distinct root node), so a slice's
//! bodies repeat each other's reads. A kernel's EMISSION PLAN (`Plan`) lists
//! the distinct READS - a key field of an output shape (`KeyField`), a
//! transfer's root set (`ArcSlots`), a cell's position sources (`PosSrc`),
//! level -1's (shape, cell column) - once, each body naming its own by
//! index. A slice evaluates each read ONCE over the union of the lanes the
//! bodies that name it take (`Cols`), lanes of equal values in one probe;
//! each body then ORs its fields' placed bits into its lanes' keys. The sink
//! still sees body by body, lane by lane, and new transfers get their
//! global ids by content, so the frame's bytes do not depend on the plan.

use std::collections::HashMap;

use anyhow::Result;

use celeste_core::arith::Arithmetic;
use celeste_engine::exact::{follower_violation, Code, FieldDict, Follow, MissKey, ShapeKeys};
use celeste_engine::shape::KeyRole;
use celeste_engine::runtime2::Rt2;

use super::{AsmKernel, KernelLanes};
use crate::transpile::graph::Ty;
use crate::transpile::kernel::AxisRoots;
use crate::search::rem::Capture;
use crate::storage::unit::lanes_of;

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
pub(super) struct Placed([[u64; 16]; 2]);

impl Placed {
    #[inline]
    fn splat(v: u128) -> Placed {
        Placed([[v as u64; 16], [(v >> 64) as u64; 16]])
    }

    /// `v` in the lanes of `m` (a masked blend).
    #[inline]
    fn fill(&mut self, m: u16, v: u128) {
        if m == 0 {
            return;
        }
        let w = [v as u64, (v >> 64) as u64];
        for p in 0..2 {
            for (j, x) in self.0[p].iter_mut().enumerate() {
                *x = if m >> j & 1 == 1 { w[p] } else { *x };
            }
        }
    }

    #[inline]
    fn get(&self, i: usize) -> u128 {
        (self.0[1][i] as u128) << 64 | self.0[0][i] as u128
    }

    /// OR `o`'s plane `p` in.
    #[inline]
    fn or(&mut self, o: &Placed, p: usize) {
        for (a, b) in self.0[p].iter_mut().zip(&o.0[p]) {
            *a |= b;
        }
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

    /// The lanes whose code is `c` (a FOLLOWER's check against its record).
    #[inline]
    fn eq_code<N: KernelLanes>(&self, buf: &[u8], half: usize, c: Code<N>) -> u16 {
        if self.read == Read::Bool {
            let (v, k) = N::masks(buf, half, self.root);
            return if c == Code::boolean(Some(true)) {
                k & v
            } else if c == Code::boolean(Some(false)) {
                k & !v
            } else if c == Code::boolean(None) {
                !k
            } else {
                0
            };
        }
        if !c.is_num() {
            return 0;
        }
        let (lo, hi) = self.num_words::<N>(buf, half);
        N::eq_word(&lo, &hi, c.word())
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

/// Key dependencies a shape may hold (`exact::Deps`) at emission.
pub(super) const MAX_DEPS: usize = 4;

/// An outcome's uniform fields in a key space: the packed codes that hit,
/// the `(cell, code)` of those that miss; which dependencies' leaders are
/// among those (`exact::Deps`, a bit each), and per dependency the leader
/// index its uniform followers were last checked at (`NONE`: none yet).
/// Per set of dependencies whose leader a lane missed (a bit each, not
/// none), the missing codes and those dependencies' uniform followers', by
/// cell: the uniform part of the lane's content (`miss_key`), made once;
/// each part with its codes' content-hash terms summed (`MissKey::term`).
pub(super) struct PartKey<N: Arithmetic> {
    pub key: u128,
    pub missing: Vec<(u32, Code<N>)>,
    missing_terms: u64,
    leader_missing: u32,
    checked: [u32; MAX_DEPS],
    with_followers: [Option<(Vec<(u32, Code<N>)>, u64)>; 1 << MAX_DEPS],
}

impl<N: Arithmetic> Default for PartKey<N> {
    fn default() -> Self {
        PartKey { key: 0, missing: Vec::new(), missing_terms: 0, leader_missing: 0, checked: [celeste_engine::exact::NONE; MAX_DEPS], with_followers: Default::default() }
    }
}

/// The content-hash terms of `codes`, summed (`MissKey::term`).
fn terms<N: Arithmetic>(codes: &[(u32, Code<N>)]) -> u64 {
    codes.iter().fold(0u64, |s, &(c, code)| s.wrapping_add(MissKey::<N>::term(c, code)))
}

impl<N: Arithmetic> PartKey<N> {
    /// `t`'s uniform fields in `sk` (`None`: a shape the key space lacks),
    /// the template's layout (signature and key dependencies) checked
    /// against the key space's.
    pub(super) fn of(t: &super::AccTemplate<N>, sk: Option<&ShapeKeys<N>>) -> PartKey<N> {
        use celeste_engine::exact::NONE;
        let Some(sk) = sk else { return PartKey { missing: t.uniform.clone(), missing_terms: terms(&t.uniform), leader_missing: u32::MAX, ..PartKey::default() } };
        let (have, want) = (sk.layout(), &t.layout);
        assert!(have.deps() == want.deps() || have.sig() != want.sig(), "exact keys: shape {:#x} under two key layouts", t.shape_hash);
        assert!(**have == **want, "exact keys: two shapes under the hash {:#x} (a shape-hash collision)", t.shape_hash);
        let mut p = PartKey::default();
        for &(c, code) in &t.uniform {
            let d = sk.field(c as usize).unwrap_or_else(|| panic!("uniform cell {c} is not a value cell of shape {:#x}", t.shape_hash));
            match d.find(code) {
                NONE => p.missing.push((c, code)),
                i => p.key |= d.place(i),
            }
        }
        for (g, fl) in sk.follows().iter().enumerate() {
            if p.missing.iter().any(|m| m.0 == fl.leader()) {
                p.leader_missing |= 1 << g;
            }
        }
        p.missing_terms = terms(&p.missing);
        p
    }

    /// The uniform part of a lane's content whose leaders missed in the
    /// dependencies `missed` (a bit each; `follow`: the outcome's uniform
    /// followers, by cell), made on first use.
    fn make_uniform(&mut self, missed: usize, follow: &[(u32, u32, u32, Code<N>)]) {
        if missed == 0 || self.with_followers[missed].is_some() {
            return;
        }
        let (mut a, mut b) = (self.missing.iter().copied().peekable(), follow.iter().filter(|u| missed >> u.0 & 1 == 1).map(|&(_, _, c, code)| (c, code)).peekable());
        let mut out: Vec<(u32, Code<N>)> = Vec::with_capacity(self.missing.len() + follow.len());
        while let Some(e) = match (a.peek(), b.peek()) {
            (Some(x), Some(y)) => if x.0 < y.0 { a.next() } else { b.next() },
            (Some(_), None) => a.next(),
            (None, _) => b.next(),
        } {
            assert!(out.last().is_none_or(|l| l.0 < e.0), "exact keys: cell {} twice, or out of order, in an outcome's uniform codes", e.0);
            out.push(e);
        }
        let t = terms(&out);
        self.with_followers[missed] = Some((out, t));
    }

    /// The uniform part of a lane's content and its terms summed
    /// (`make_uniform`, made before).
    #[inline]
    fn uniform(&self, missed: usize) -> (&[(u32, Code<N>)], u64) {
        match missed {
            0 => (&self.missing, self.missing_terms),
            m => self.with_followers[m].as_ref().map(|(v, t)| (v.as_slice(), *t)).expect("the uniform part is made before the lanes'"),
        }
    }
}

/// The dependencies whose leader lane `i` missed (`lead_miss`), a bit each.
#[inline]
fn missed_deps(lead_miss: &[u16; MAX_DEPS], i: usize) -> usize {
    lead_miss.iter().enumerate().fold(0, |m, (g, &l)| m | ((l >> i & 1) as usize) << g)
}

/// What a body reads at emission, as indices into its kernel's `Plan`.
pub(super) struct BodyPlan {
    /// Its output shape (`Plan::shapes`).
    shape: u32,
    /// Its key fields (`Plan::reads`), as `Plan::body_reads[reads]`.
    reads: std::ops::Range<u32>,
    /// Per dependency of its shape (`exact::Deps`), its leader's read where
    /// per-row; its per-row followers, as `Plan::follows[follows]`.
    leaders: Vec<Option<u32>>,
    follows: std::ops::Range<u32>,
    arc: u32,
    pos: u32,
    /// Its (output shape, position set) column (`Plan::columns`).
    column: u32,
}

/// A kernel's EMISSION PLAN (module doc): its distinct reads, each body's
/// by index.
pub(super) struct Plan {
    /// The output shapes (`AccTemplate::shape_hash`).
    shapes: Vec<u64>,
    /// Key fields: (output shape, field) - a field's dictionary is its
    /// shape's.
    reads: Vec<(u32, KeyField)>,
    body_reads: Vec<u32>,
    /// Per-row followers (each with its dependency and slot), checked per
    /// body.
    follows: Vec<(KeyField, u32, u32)>,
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
pub(super) struct BodyReads {
    pub outcome: usize,
    pub shape: u64,
    pub key_fields: Vec<KeyField>,
    /// The per-row followers (`exact::Deps`) with their dependency and
    /// slot, and each dependency's leader cell.
    pub follow_fields: Vec<(KeyField, u32, u32)>,
    pub leaders: Vec<u32>,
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

/// A body's dependency reads (`Plan::follow_layout`): per dependency its
/// leader's cell where per-row, and its per-row followers as `(cell,
/// dependency, slot)`.
#[cfg(test)]
pub(crate) type FollowLayout = (Vec<Option<u32>>, Vec<(u32, u32, u32)>);

impl Plan {
    /// Body `bi`'s dependency reads.
    #[cfg(test)]
    pub(super) fn follow_layout(&self, bi: usize) -> FollowLayout {
        let b = &self.bodies[bi];
        let leaders = b.leaders.iter().map(|r| r.map(|r| self.reads[r as usize].1.cell)).collect();
        let follows = self.follows[b.follows.start as usize..b.follows.end as usize].iter().map(|&(f, g, slot)| (f.cell, g, slot)).collect();
        (leaders, follows)
    }

    /// The plan of a kernel's bodies (in body order).
    pub(super) fn of(bodies: &[BodyReads]) -> Plan {
        let mut p = Plan { shapes: Vec::new(), reads: Vec::new(), body_reads: Vec::new(), follows: Vec::new(), arcs: Vec::new(), pos: Vec::new(), columns: Vec::new(), bodies: Vec::with_capacity(bodies.len()) };
        let (mut shapes, mut reads, mut arcs, mut pos, mut columns) = (HashMap::new(), HashMap::new(), HashMap::new(), HashMap::new(), HashMap::new());
        let mut arc_sets: Vec<ArcSlots> = Vec::new();
        for b in bodies {
            let shape = intern(&mut p.shapes, &mut shapes, b.shape);
            let first = p.body_reads.len() as u32;
            let mut leaders = vec![None; b.leaders.len()];
            for f in &b.key_fields {
                let r = intern(&mut p.reads, &mut reads, (shape, *f));
                p.body_reads.push(r);
                if let Some(g) = b.leaders.iter().position(|&l| l == f.cell) {
                    leaders[g] = Some(r);
                }
            }
            let follows = p.follows.len() as u32..(p.follows.len() + b.follow_fields.len()) as u32;
            p.follows.extend_from_slice(&b.follow_fields);
            let n = arc_sets.len();
            let arc = intern(&mut arc_sets, &mut arcs, b.arc);
            if arc as usize == n {
                p.arcs.push((b.arc, b.outcome));
            }
            let ps = intern(&mut p.pos, &mut pos, b.pos);
            let column = intern(&mut p.columns, &mut columns, (shape, ps));
            p.bodies.push(BodyPlan { shape, reads: first..p.body_reads.len() as u32, leaders, follows, arc, pos: ps, column });
        }
        p
    }
}

/// A slice's columns (module doc), one per entry of the kernel's plan: the
/// lanes it is needed for and its value per lane. Per thread, shared by
/// every kernel (sized to the largest plan run so far).
#[derive(Default)]
struct Cols {
    /// Per body: the lanes it emits (after the dup masks, then level -1).
    take: Vec<u16>,
    read_need: Vec<u16>,
    read_miss: Vec<u16>,
    read_placed: Vec<Placed>,
    /// Does a read's `Placed` hold high-word bits (a key past 64 bits)?
    read_high: Vec<bool>,
    arc_need: Vec<u16>,
    arc_ids: Vec<[u32; 16]>,
    pos_need: Vec<u16>,
    cells: Vec<[u32; 16]>,
    col_need: Vec<u16>,
    drop_mask: Vec<u16>,
    targets: Vec<crate::storage::unit::Targets>,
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
    fn reset(&mut self, plan: &Plan) {
        zeroed(&mut self.take, plan.bodies.len());
        zeroed(&mut self.read_need, plan.reads.len());
        sized(&mut self.read_miss, plan.reads.len());
        sized(&mut self.read_placed, plan.reads.len());
        sized(&mut self.read_high, plan.reads.len());
        zeroed(&mut self.arc_need, plan.arcs.len());
        sized(&mut self.arc_ids, plan.arcs.len());
        zeroed(&mut self.pos_need, plan.pos.len());
        sized(&mut self.cells, plan.pos.len());
        zeroed(&mut self.col_need, plan.columns.len());
        zeroed(&mut self.drop_mask, plan.columns.len());
        if self.targets.len() < plan.columns.len() {
            self.targets.resize(plan.columns.len(), Default::default());
        }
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
    /// Per body, the lanes it emits (`live & !error`, the dup masks applied).
    pub takes: &'a [u16],
    /// Per outcome, its uniform fields keyed (`PartKey`, by key space
    /// generation).
    pub parts: &'a mut [(u64, PartKey<N>)],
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
        let Slice { chunk, lanes, buf, half, takes, parts } = s;
        c.reset(plan);
        c.take[..takes.len()].copy_from_slice(takes);
        let bodies = || (0..plan.bodies.len()).filter(|&bi| takes[bi] != 0);
        // THE CELLS, per position set.
        for bi in bodies() {
            c.pos_need[plan.bodies[bi].pos as usize] |= takes[bi];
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
            for bi in bodies() {
                c.col_need[plan.bodies[bi].column as usize] |= takes[bi];
            }
            for (k, &(shape, pos)) in plan.columns.iter().enumerate() {
                if c.col_need[k] != 0 {
                    c.drop_mask[k] = sink.minus_one_drops(plan.shapes[shape as usize], &c.cells[pos as usize], c.col_need[k]);
                    c.col_need[k] = 0;
                }
            }
            for bi in bodies() {
                c.take[bi] &= !c.drop_mask[plan.bodies[bi].column as usize];
            }
        }
        // The emitted lanes' TARGETS, per column.
        for (bi, b) in plan.bodies.iter().enumerate() {
            c.col_need[b.column as usize] |= c.take[bi];
        }
        for (k, &(shape, pos)) in plan.columns.iter().enumerate() {
            if c.col_need[k] != 0 {
                sink.targets(plan.shapes[shape as usize], &c.cells[pos as usize], c.col_need[k], lanes, &mut c.targets[k]);
            }
        }
        // THE KEYS' READS, each over the lanes of every body naming it.
        let keys = sink.keys();
        let sks: Vec<Option<&ShapeKeys<N>>> = plan.shapes.iter().map(|&h| keys.shape(h)).collect();
        let mut any = false;
        for (bi, b) in plan.bodies.iter().enumerate() {
            let t = c.take[bi];
            if t == 0 {
                continue;
            }
            any = true;
            for &r in &plan.body_reads[b.reads.start as usize..b.reads.end as usize] {
                c.read_need[r as usize] |= t;
            }
            c.arc_need[b.arc as usize] |= t;
        }
        if !any {
            return;
        }
        for (r, &(shape, f)) in plan.reads.iter().enumerate() {
            let need = c.read_need[r];
            if need == 0 {
                continue;
            }
            c.read_miss[r] = match sks[shape as usize] {
                Some(sk) => {
                    let d = sk.field(f.cell as usize).unwrap_or_else(|| panic!("key field cell {} is not a value cell of shape {:#x}", f.cell, sk.layout().hash()));
                    f.eval::<N>(buf, half, d, need, &mut c.read_placed[r])
                }
                // A shape the key space lacks: every lane new, its partial
                // key empty.
                None => {
                    c.read_placed[r] = Placed::default();
                    need
                }
            };
            c.read_high[r] = c.read_placed[r].high();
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
        }
        // Each body's emissions: its keys assembled, into the sink.
        let generation = keys.generation();
        for (bi, (b, body)) in plan.bodies.iter().zip(&self.bodies).enumerate() {
            let take = c.take[bi];
            if take == 0 {
                continue;
            }
            let template = &self.acc_templates[body.outcome];
            let (shape, sk) = (plan.shapes[b.shape as usize], sks[b.shape as usize]);
            if sk.is_none() {
                sink.note_shape(&template.layout);
            }
            if parts[body.outcome].0 != generation {
                parts[body.outcome] = (generation, PartKey::of(template, sk));
            }
            let part = &mut parts[body.outcome].1;
            let mut packed = Placed::splat(part.key);
            let mut miss = 0u16;
            for &r in &plan.body_reads[b.reads.start as usize..b.reads.end as usize] {
                let p = &c.read_placed[r as usize];
                packed.or(p, 0);
                if c.read_high[r as usize] {
                    packed.or(p, 1);
                }
                miss |= c.read_miss[r as usize];
            }
            miss &= take;
            // THE FOLLOWERS (`exact::Deps`): where the leader hit, checked
            // against the record (FATAL on a difference); where it missed,
            // the row's content carries them.
            let lead_miss = if b.leaders.is_empty() { [0u16; MAX_DEPS] } else { self.follow_lanes(bi, sk, part, &packed, take, &c.read_miss, buf, half) };
            let provisional = if part.missing.is_empty() { miss } else { take };
            for i in lanes_of(provisional) {
                part.make_uniform(missed_deps(&lead_miss, i), &template.uniform_follow);
            }
            let part = &*part;
            let mut out_keys = [(0u64, 0u64); 16];
            for i in lanes_of(take) {
                out_keys[i] = if provisional >> i & 1 == 0 {
                    (packed.0[1][i], packed.0[0][i])
                } else {
                    sink.provisional_key(|m| self.miss_key(m, bi, buf, half, i, &c.read_miss, shape, packed.get(i), part.uniform(missed_deps(&lead_miss, i)), &lead_miss))
                };
            }
            let targets = &c.targets[b.column as usize];
            let e = crate::storage::unit::BodyEmits { shape, take, keys: &out_keys, targets, xfers: &c.arc_ids[b.arc as usize] };
            let cols = &self.body_cols[bi];
            if let Err(e) = sink.emit_body(&e, &template.union, |row, i| cols.push_row(row, buf, half, i, out_keys[i], targets.cells[i])) {
                panic!("frame step: {e:#}");
            }
        }
    }

    /// Body `bi`'s lane `i`'s exact content where a code is missing, into
    /// `m`: its fields that hit packed (`partial`), and by cell the codes
    /// missing - the outcome's and, per dependency whose leader missed the
    /// lane (`lead_miss`), its uniform followers' (`uniform`, by cell:
    /// `PartKey::make_uniform`), the body's fields whose read missed the lane
    /// (`read_miss`) and those dependencies' per-row followers (the plan's
    /// reads and followers are by cell, `AsmKernel::of`) -
    /// `exact::KeySpace::row_keys`' content. The few per-row codes are put
    /// in place among the uniform ones, copied in runs: no sort. A cell twice
    /// is FATAL. Returns its content hash (the uniform part's terms summed
    /// once, `PartKey::uniform`).
    #[allow(clippy::too_many_arguments)]
    fn miss_key(&self, m: &mut MissKey<N>, bi: usize, buf: &[u8], half: usize, i: usize, read_miss: &[u16], shape: u64, partial: u128, (uniform, uniform_terms): (&[(u32, Code<N>)], u64), lead_miss: &[u16; MAX_DEPS]) -> u64 {
        let b = &self.plan.bodies[bi];
        let missed = |g: u32| lead_miss[g as usize] >> i & 1 == 1;
        let mut reads = self.plan.body_reads[b.reads.start as usize..b.reads.end as usize]
            .iter()
            .filter(|&&k| read_miss[k as usize] >> i & 1 == 1)
            .map(|&k| {
                let f = &self.plan.reads[k as usize].1;
                (f.cell, f.code::<N>(buf, half, i))
            })
            .peekable();
        let mut follows = self.plan.follows[b.follows.start as usize..b.follows.end as usize].iter().filter(|x| missed(x.1)).map(|&(f, _, _)| (f.cell, f.code::<N>(buf, half, i))).peekable();
        (m.shape, m.partial) = (shape, ((partial >> 64) as u64, partial as u64));
        m.missing.clear();
        let (mut at, mut last, mut h) = (0usize, None, uniform_terms);
        while let Some(e) = match (reads.peek(), follows.peek()) {
            (Some(x), Some(y)) => if x.0 < y.0 { reads.next() } else { follows.next() },
            (Some(_), None) => reads.next(),
            (None, _) => follows.next(),
        } {
            let k = at + uniform[at..].partition_point(|u| u.0 < e.0);
            assert!(last.is_none_or(|l| l < e.0) && uniform.get(k).is_none_or(|u| u.0 != e.0), "exact keys: shape {shape:#x} body {bi}: cell {} twice, or out of order, in a row's content", e.0);
            m.missing.extend_from_slice(&uniform[at..k]);
            m.missing.push(e);
            h = h.wrapping_add(MissKey::<N>::term(e.0, e.1));
            (at, last) = (k, Some(e.0));
        }
        m.missing.extend_from_slice(&uniform[at..]);
        MissKey::<N>::hash_with(shape, m.partial, h)
    }

    /// Body `bi`'s lanes `take` per dependency of its shape: those whose
    /// leader missed (returned: their content carries the followers), the
    /// others' followers CHECKED (`check_follows`). Out of line: the
    /// emission of a shape without dependencies only tests for them.
    #[inline(never)]
    #[allow(clippy::too_many_arguments)]
    fn follow_lanes(&self, bi: usize, sk: Option<&ShapeKeys<N>>, part: &mut PartKey<N>, packed: &Placed, take: u16, read_miss: &[u16], buf: &[u8], half: usize) -> [u16; MAX_DEPS] {
        let mut lead_miss = [0u16; MAX_DEPS];
        for (g, &leader) in self.plan.bodies[bi].leaders.iter().enumerate() {
            lead_miss[g] = match (sk, leader) {
                (None, _) => take,
                _ if part.leader_missing >> g & 1 == 1 => take,
                (Some(_), Some(r)) => read_miss[r as usize] & take,
                (Some(_), None) => 0,
            };
            if let Some(sk) = sk {
                self.check_follows(bi, sk, g, part, packed, take & !lead_miss[g], buf, half);
            }
        }
        lead_miss
    }

    /// THE FOLLOWER CHECK of dependency `g` on body `bi`'s `lanes` (their
    /// leader hit): per distinct leader index among them, every follower's
    /// code is the one the key space recorded with it - the outcome's
    /// uniform ones once an index (`PartKey::checked`), the per-row ones
    /// lane-parallel. A difference is FATAL (`exact::follower_violation`).
    #[allow(clippy::too_many_arguments)]
    fn check_follows(&self, bi: usize, sk: &ShapeKeys<N>, g: usize, part: &mut PartKey<N>, packed: &Placed, lanes: u16, buf: &[u8], half: usize) {
        let fl: &Follow<N> = &sk.follows()[g];
        let ld = sk.field(fl.leader() as usize).expect("the leader is keyed");
        let mask = ld.mask();
        let (m0, m1) = (mask as u64, (mask >> 64) as u64);
        let b = &self.plan.bodies[bi];
        let follows = &self.plan.follows[b.follows.start as usize..b.follows.end as usize];
        let uniform = &self.acc_templates[self.bodies[bi].outcome].uniform_follow;
        let mut left = lanes;
        while left != 0 {
            let r = left.trailing_zeros() as usize;
            let (k0, k1) = (packed.0[0][r] & m0, packed.0[1][r] & m1);
            let mut same = 0u16;
            for i in lanes_of(left) {
                if packed.0[0][i] & m0 == k0 && packed.0[1][i] & m1 == k1 {
                    same |= 1 << i;
                }
            }
            left &= !same;
            let idx = ld.index_in((packed.0[1][r], packed.0[0][r]));
            assert!((idx as usize) < ld.len(), "exact keys: shape {:#x}: a leader index {idx} past its {} codes", sk.layout().hash(), ld.len());
            let at = |lane: usize| format!("the kernels' emission, body {bi} lane {lane}");
            if part.checked[g] != idx {
                for &(_, slot, cell, code) in uniform.iter().filter(|u| u.0 as usize == g) {
                    if fl.code(slot as usize, idx) != code {
                        follower_violation(sk.layout().hash(), fl.leader(), ld.code(idx), idx, cell, code, fl.code(slot as usize, idx), &at(r));
                    }
                }
                part.checked[g] = idx;
            }
            for &(f, _, slot) in follows.iter().filter(|f| f.1 as usize == g) {
                let want = fl.code(slot as usize, idx);
                let eq = f.eq_code::<N>(buf, half, want) & same;
                if eq != same {
                    let lane = (same & !eq).trailing_zeros() as usize;
                    follower_violation(sk.layout().hash(), fl.leader(), ld.code(idx), idx, f.cell, f.code::<N>(buf, half, lane), want, &at(lane));
                }
            }
        }
    }
}
