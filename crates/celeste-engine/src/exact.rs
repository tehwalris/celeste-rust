//! EXACT KEYS (plans/architecture.md, "Keys"): a state's identity within its
//! shape is the PACKED tuple of its fields' dictionary indices, not a hash.
//!
//!   * `Code`       - a value's exact code (a number and `[n, n]` alike; a
//!                    position coordinate less its low end's whole pixels)
//!   * `FieldDict`  - per (shape, field): code <-> index, append-only, and the
//!                    field's BIT RUNS in the shape's 127-bit key. A field is
//!                    one value cell, or the JOINT field's several
//!                    (`shape::JOINT`: the moving platforms), whose codes are
//!                    the TUPLES of its members' codes
//!   * `KeySpace`   - a tree's dictionaries, grown only through recorded
//!                    `KeyAdditions` (sorted per frame: canonical)
//!   * `Provisional`- a wave's interned keys of states holding a code no
//!                    dictionary has yet (new by construction)
//!   * `ExactRow`   - a whole state's canonical bytes (the concrete search's
//!                    dedup, independent of any tree)
//!
//! Bits once given to a field never move and an old index is zero in a
//! field's later bits, so a key never changes as the dictionaries grow.
//!
//! A field is NAMED by its first cell (`Layout::keyed`): the dictionary, the
//! bit runs and the records (`KeyAdditions`) go by it, and a missing joint
//! field's codes are listed under it, its members' in slot order
//! (`MissKey`). A joint field is exact as any other: two tuples that differ
//! anywhere are two codes.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;

use celeste_core::arith::Arithmetic;
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};

use crate::runtime2::{mix64, Rt2, AV};
use crate::shape::{Anchors, Cell, KeyRole, Layout};

/// A packed key: (bits 64..127, bits 0..63). Bit 127 tags a PROVISIONAL key.
pub type Key = (u64, u64);

pub const KEY_BITS: u32 = 127;

pub const PROVISIONAL: u64 = 1 << 63;

/// No index (a code not in the dictionary).
pub const NONE: u32 = u32::MAX;

#[inline]
pub fn is_provisional(k: Key) -> bool {
    k.0 & PROVISIONAL != 0
}

#[inline]
fn to_key(x: u128) -> Key {
    ((x >> 64) as u64, x as u64)
}

#[inline]
fn of_key(k: Key) -> u128 {
    (k.0 as u128) << 64 | k.1 as u128
}

/// A value's exact code, ordered (kind, a, b). Numbers and intervals are
/// kind 0 with their raw bounds (a point is `a == b`: `Num(n)` and
/// `Ival(n, n)` are one code, as producers disagree on column types); the
/// raws are the arithmetic's (`Arithmetic::Raw`).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Serialize, Deserialize)]
#[serde(bound = "")]
pub struct Code<N: Arithmetic> {
    pub kind: u8,
    pub a: N::Raw,
    pub b: N::Raw,
}

impl<N: Arithmetic> PartialOrd for Code<N> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl<N: Arithmetic> Ord for Code<N> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        (self.kind, self.a, self.b).cmp(&(other.kind, other.a, other.b))
    }
}

const K_NUM: u8 = 0;
const K_BOOL: u8 = 1;
const K_UBOOL: u8 = 2;
const K_UNUM: u8 = 3;
const K_STR: u8 = 4;
const K_NIL: u8 = 5;
const K_PTR: u8 = 6;

/// A non-number code's `u32` (a string, a pointer, a boolean).
#[inline]
fn small<N: Arithmetic>(r: N::Raw) -> u32 {
    r.try_into().ok().expect("a non-number code's word is a u32")
}

impl<N: Arithmetic> Code<N> {
    #[inline]
    pub const fn num(lo: N::Raw, hi: N::Raw) -> Code<N> {
        Code { kind: K_NUM, a: lo, b: hi }
    }

    #[inline]
    fn other(kind: u8, a: u32) -> Code<N> {
        Code { kind, a: a.into(), b: 0.into() }
    }

    /// `Bool(b)`, or `UBool` for `None`.
    #[inline]
    pub fn boolean(b: Option<bool>) -> Code<N> {
        match b {
            Some(b) => Code::other(K_BOOL, b as u32),
            None => Code::other(K_UBOOL, 0),
        }
    }

    pub fn of(v: AV<N>) -> Code<N> {
        match v {
            AV::Num(n) => Code::num(n.raw(), n.raw()),
            AV::Ival(a, b) => Code::num(a.raw(), b.raw()),
            AV::Bool(b) => Code::boolean(Some(b)),
            AV::UBool => Code::boolean(None),
            AV::UNum => Code::other(K_UNUM, 0),
            AV::Str(x) => Code::other(K_STR, x),
            AV::Nil => Code::other(K_NIL, 0),
            AV::Ptr(p) => Code::other(K_PTR, p),
        }
    }

    /// A POSITION coordinate's code: its value less its low end's whole
    /// pixels (the cell holds those). Not a number: fatal (its cell would be
    /// `NO_CELL` and the position lost).
    pub fn of_pos(v: AV<N>) -> Code<N> {
        let (lo, hi) = match v {
            AV::Num(n) => (n, n),
            AV::Ival(a, b) => (a, b),
            other => panic!("a position coordinate holds {other:?}, not a number: its cell and key would lose it"),
        };
        let whole = lo.whole_i16().unwrap_or_else(|| panic!("a position coordinate {lo:?} past the i16 pixels"));
        Code::num(lo.less_whole(whole), hi.less_whole(whole))
    }

    /// A number's word for `FieldDict::find_num` (`kind == 0` only).
    #[inline]
    pub fn word(self) -> N::Word {
        N::word(self.a, self.b)
    }

    /// The value (a position code decodes to its fraction).
    pub fn value(self) -> AV<N> {
        let num = |r: N::Raw| N::from_raw(r).expect("a number code's raw is a number");
        match self.kind {
            K_NUM if self.a == self.b => AV::Num(num(self.a)),
            K_NUM => AV::Ival(num(self.a), num(self.b)),
            K_BOOL => AV::Bool(small::<N>(self.a) != 0),
            K_UBOOL => AV::UBool,
            K_UNUM => AV::UNum,
            K_STR => AV::Str(small::<N>(self.a)),
            K_NIL => AV::Nil,
            K_PTR => AV::Ptr(small::<N>(self.a)),
            k => panic!("exact keys: a code of no kind ({k})"),
        }
    }
}

/// Bits an index below `n` needs (0 for `n <= 1`).
#[inline]
fn bits_for(n: usize) -> u32 {
    if n <= 1 {
        0
    } else {
        usize::BITS - (n - 1).leading_zeros()
    }
}

/// One field's dictionary and its bits in the shape's key: its codes, each a
/// tuple of `width` cells' codes (one: a value cell; the joint field's
/// members), flat.
#[derive(Clone, Debug)]
pub struct FieldDict<N: Arithmetic> {
    width: usize,
    codes: Vec<Code<N>>,
    /// A joint field's tuples by content (`width > 1`).
    rows: FxHashMap<Box<[Code<N>]>, u32>,
    /// Numbers: an open-addressing table, each slot holding its index's
    /// PLACED bits (`place`, kept current as runs are added).
    num_slots: Vec<NumSlot<N>>,
    nums: usize,
    /// While `nums <= SMALL`: the numbers' words and placed bits, searched
    /// linearly (most fields hold a handful of codes).
    small: [(N::Word, u128); SMALL],
    others: Vec<(Code<N>, u32)>,
    /// `Bool(false)`, `Bool(true)`, `UBool`'s indices (`NONE`: absent) and
    /// placed bits.
    bools: [u32; 3],
    bool_placed: [u128; 3],
    /// The field's bit runs `(first bit, bits)`, low index bits first;
    /// adjacent runs merged. Each run is above the last (a shape's next free
    /// bit only grows), so an index's bits are the key's under the runs in
    /// order of place: `masks` (the key's low and high words'), the low
    /// word's count `low_bits` (`index_in`, PEXT).
    runs: Vec<(u8, u8)>,
    masks: [u64; 2],
    low_bits: u32,
    bits: u32,
}

// `FieldDict::index_in` and `place` are BMI2's PEXT and PDEP (the kernels
// need AVX-512 anyway).
#[cfg(not(all(target_arch = "x86_64", target_feature = "bmi2")))]
compile_error!("celeste-engine needs BMI2 (PEXT, PDEP): build with `-C target-cpu=native` (.cargo/config.toml)");

/// Numbers a field searches linearly (`FieldDict::small`).
const SMALL: usize = 4;

/// A number's slot: its word, index + 1 (0: empty) and placed bits.
#[derive(Clone, Copy, Debug)]
struct NumSlot<N: Arithmetic> {
    word: N::Word,
    idx1: u32,
    placed: u128,
}

impl<N: Arithmetic> Default for NumSlot<N> {
    fn default() -> Self {
        NumSlot { word: Default::default(), idx1: 0, placed: 0 }
    }
}

impl<N: Arithmetic> FieldDict<N> {
    fn new(width: usize) -> Self {
        FieldDict {
            width,
            codes: Vec::new(),
            rows: FxHashMap::default(),
            num_slots: Vec::new(),
            nums: 0,
            small: [Default::default(); SMALL],
            others: Vec::new(),
            bools: [NONE; 3],
            bool_placed: [0; 3],
            runs: Vec::new(),
            masks: [0; 2],
            low_bits: 0,
            bits: 0,
        }
    }

    /// Its codes (tuples, for the joint field).
    pub fn len(&self) -> usize {
        self.codes.len() / self.width
    }

    pub fn is_empty(&self) -> bool {
        self.codes.is_empty()
    }

    /// Its cells: 1, or the joint field's members.
    #[inline]
    pub fn width(&self) -> usize {
        self.width
    }

    /// A one-cell field's code at `idx`.
    pub fn code(&self, idx: u32) -> Code<N> {
        debug_assert_eq!(self.width, 1, "a joint field's code is a tuple");
        self.codes[idx as usize]
    }

    /// The tuple at `idx` (a one-cell field's: its code).
    #[inline]
    pub fn row(&self, idx: u32) -> &[Code<N>] {
        &self.codes[idx as usize * self.width..(idx as usize + 1) * self.width]
    }

    #[inline]
    fn num_slot(&self, word: N::Word) -> Option<&NumSlot<N>> {
        if self.num_slots.is_empty() {
            return None;
        }
        let m = self.num_slots.len() - 1;
        let mut i = (N::fold(word).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> 32) as usize & m;
        loop {
            let s = &self.num_slots[i];
            if s.idx1 == 0 {
                return None;
            }
            if s.word == word {
                return Some(s);
            }
            i = (i + 1) & m;
        }
    }

    #[inline]
    pub fn find_num(&self, word: N::Word) -> u32 {
        self.num_slot(word).map_or(NONE, |s| s.idx1 - 1)
    }

    /// The numbers as `(word, placed bits)` while there are at most
    /// `SMALL` of them (the emission matches them lane-parallel).
    #[inline]
    pub fn small_nums(&self) -> Option<&[(N::Word, u128)]> {
        (self.nums <= SMALL).then(|| &self.small[..self.nums])
    }

    /// A number's PLACED bits (`place` of its index; `None`: absent).
    #[inline]
    pub fn find_num_placed(&self, word: N::Word) -> Option<u128> {
        if self.nums <= SMALL {
            return self.small[..self.nums].iter().find(|s| s.0 == word).map(|s| s.1);
        }
        self.num_slot(word).map(|s| s.placed)
    }

    /// A boolean's placed bits: `0` false, `1` true, `2` unknown (`None`: absent).
    #[inline]
    pub fn find_bool_placed(&self, tri: usize) -> Option<u128> {
        (self.bools[tri] != NONE).then_some(self.bool_placed[tri])
    }

    /// A one-cell field's index of `c` (`NONE`: absent).
    pub fn find(&self, c: Code<N>) -> u32 {
        match c.kind {
            K_NUM => self.find_num(c.word()),
            K_BOOL => self.bools[small::<N>(c.a) as usize],
            K_UBOOL => self.bools[2],
            _ => self.others.iter().find(|o| o.0 == c).map_or(NONE, |o| o.1),
        }
    }

    /// The index of the tuple `row` (`NONE`: absent).
    #[inline]
    pub fn find_row(&self, row: &[Code<N>]) -> u32 {
        match self.width {
            1 => self.find(row[0]),
            _ => self.rows.get(row).copied().unwrap_or(NONE),
        }
    }

    /// The key bits the field holds (0: one code, the same in every key).
    #[inline]
    pub fn bits(&self) -> u32 {
        self.bits
    }

    /// The field's index in key `k` (its bits under the runs, `masks`).
    #[inline]
    pub fn index_in(&self, k: Key) -> u32 {
        use std::arch::x86_64::_pext_u64;
        let [lo, hi] = self.masks;
        // SAFETY: BMI2 is compiled in (the crate refuses to build without).
        unsafe { (_pext_u64(k.1, lo) | _pext_u64(k.0, hi) << self.low_bits) as u32 }
    }

    /// Index `idx`'s bits placed under the runs (`index_in`'s inverse, PDEP).
    #[inline]
    pub fn place(&self, idx: u32) -> u128 {
        use std::arch::x86_64::_pdep_u64;
        let [lo, hi] = self.masks;
        let idx = idx as u64;
        // SAFETY: as `index_in`'s. A shift by the low word's 64 bits would
        // leave no index bit for the high word: none then.
        unsafe { (_pdep_u64(idx.checked_shr(self.low_bits).unwrap_or(0), hi) as u128) << 64 | _pdep_u64(idx, lo) as u128 }
    }

    /// Append the tuple `row` (absent).
    fn push_row(&mut self, row: &[Code<N>]) {
        debug_assert_eq!(row.len(), self.width);
        if self.width == 1 {
            return self.push(row[0]);
        }
        let idx = self.len() as u32;
        self.codes.extend_from_slice(row);
        self.rows.insert(row.into(), idx);
    }

    fn push(&mut self, c: Code<N>) {
        let idx = self.codes.len() as u32;
        self.codes.push(c);
        match c.kind {
            K_NUM => {
                self.nums += 1;
                let n = self.nums;
                if n * 2 > self.num_slots.len() {
                    let cap = (n * 2).next_power_of_two().max(4);
                    self.num_slots = vec![NumSlot::default(); cap];
                    for (i, c) in self.codes.iter().enumerate() {
                        if c.kind == K_NUM {
                            let placed = self.place(i as u32);
                            Self::put(&mut self.num_slots, c.word(), i as u32, placed);
                        }
                    }
                } else {
                    let placed = self.place(idx);
                    Self::put(&mut self.num_slots, c.word(), idx, placed);
                }
                if n <= SMALL {
                    self.small[n - 1] = (c.word(), self.place(idx));
                }
            }
            K_BOOL => {
                let b = small::<N>(c.a) as usize;
                self.bools[b] = idx;
                self.bool_placed[b] = self.place(idx);
            }
            K_UBOOL => {
                self.bools[2] = idx;
                self.bool_placed[2] = self.place(idx);
            }
            _ => self.others.push((c, idx)),
        }
    }

    fn put(slots: &mut [NumSlot<N>], word: N::Word, idx: u32, placed: u128) {
        let m = slots.len() - 1;
        let mut i = (N::fold(word).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> 32) as usize & m;
        while slots[i].idx1 != 0 {
            i = (i + 1) & m;
        }
        slots[i] = NumSlot { word, idx1: idx + 1, placed };
    }

    /// A new run: every code's placed bits recomputed.
    fn add_run(&mut self, pos: u8, len: u8) {
        assert!(self.runs.last().is_none_or(|l| l.0 + l.1 <= pos), "exact keys: a field's run at bit {pos} below its last ({:?})", self.runs.last());
        match self.runs.last_mut() {
            Some(last) if last.0 + last.1 == pos => last.1 += len,
            _ => self.runs.push((pos, len)),
        }
        let bits = ((1u128 << len) - 1) << pos;
        self.masks = [self.masks[0] | bits as u64, self.masks[1] | (bits >> 64) as u64];
        self.low_bits = self.masks[0].count_ones();
        self.bits += len as u32;
        for i in 0..self.num_slots.len() {
            let s = self.num_slots[i];
            if s.idx1 != 0 {
                self.num_slots[i].placed = self.place(s.idx1 - 1);
            }
        }
        if self.nums <= SMALL {
            for j in 0..self.nums {
                self.small[j].1 = self.num_slot(self.small[j].0).expect("a small number is in the table").placed;
            }
        }
        for t in 0..3 {
            if self.bools[t] != NONE {
                self.bool_placed[t] = self.place(self.bools[t]);
            }
        }
    }
}

/// A shape as the key space records it (its `shape::Layout`, written):
/// its name (hash), signature, position cells and joint field's cells.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ShapeRecord {
    pub hash: u64,
    pub sig: Vec<u32>,
    pub pos: Option<(u32, u32)>,
    pub joint: Vec<u32>,
}

/// THE POINTER TOPOLOGY IS THE SHAPE'S: a field holding a pointer holds
/// no other code. A shape's signature names a value cell, never what it
/// points at (`shape::sig`), and a kernel is bound to the cells of one
/// representative of its shape (`trace::block::skeleton_bound`): two states of one
/// shape whose pointers differ would run a kernel bound to the other's
/// cells. FATAL (`check_pointer`).
#[cold]
#[inline(never)]
fn pointer_violation<N: Arithmetic>(shape: u64, cell: u32, had: Code<N>, got: Code<N>, at: &str) -> ! {
    panic!(
        "exact keys: shape {shape:#x}: cell {cell} holds {:?} beside {:?} ({at}): a field holding a pointer holds exactly one code, \
         but the POINTER TOPOLOGY, which a kernel binds against one representative, varies under one shape hash",
        got.value(),
        had.value()
    );
}

/// `code` joins a cell's codes (a field's, or a joint member's) whose first
/// is `first`: fatal where either is a pointer and they differ
/// (`pointer_violation`).
#[inline]
fn check_pointer<N: Arithmetic>(shape: u64, cell: u32, first: Option<Code<N>>, code: Code<N>, at: &str) {
    if let Some(first) = first {
        if (first.kind == K_PTR || code.kind == K_PTR) && first != code {
            pointer_violation(shape, cell, first, code, at);
        }
    }
}

/// One shape's dictionaries (by the cell a field goes by, `Layout::keyed`;
/// `None` for any other cell: a structure cell, a joint member but the
/// first).
#[derive(Clone, Debug)]
pub struct ShapeKeys<N: Arithmetic> {
    layout: std::sync::Arc<Layout>,
    fields: Vec<Option<FieldDict<N>>>,
    next_bit: u32,
}

impl<N: Arithmetic> ShapeKeys<N> {
    /// A layout's empty dictionaries.
    fn new(layout: std::sync::Arc<Layout>) -> ShapeKeys<N> {
        let fields = (0..layout.cells() as u32)
            .map(|c| match layout.role(c) {
                KeyRole::Joint(0) => Some(FieldDict::new(layout.joint().len())),
                r => r.keyed().then(|| FieldDict::new(1)),
            })
            .collect();
        ShapeKeys { layout, fields, next_bit: 0 }
    }

    /// The shape's key layout.
    #[inline]
    pub fn layout(&self) -> &std::sync::Arc<Layout> {
        &self.layout
    }

    /// The dictionary of the field cell `cell` names (`Layout::keyed`;
    /// `None`: no field goes by it).
    #[inline]
    pub fn field(&self, cell: usize) -> Option<&FieldDict<N>> {
        self.fields.get(cell).and_then(|f| f.as_ref())
    }

    /// The joint field's dictionary (`None`: the shape has none).
    #[inline]
    pub fn joint(&self) -> Option<&FieldDict<N>> {
        self.field(*self.layout.joint().first()? as usize)
    }

    /// The fields: the cell each goes by, its cells (the joint field's
    /// members in slot order) and its dictionary, in order.
    pub fn fields(&self) -> impl Iterator<Item = (u32, &[u32], &FieldDict<N>)> + '_ {
        self.layout.fields().map(|(c, cells)| (c, cells, self.field(c as usize).expect("a field goes by its cell")))
    }

    /// Value cell `c`'s field and its slot there (`None`: not a value cell).
    #[inline]
    pub fn field_of(&self, c: u32) -> Option<(&FieldDict<N>, usize)> {
        match self.layout.get(c)? {
            KeyRole::Structure => None,
            KeyRole::Joint(slot) => Some((self.joint()?, slot as usize)),
            KeyRole::Value | KeyRole::Position => Some((self.field(c as usize)?, 0)),
        }
    }

    pub fn bits(&self) -> u32 {
        self.next_bit
    }

    /// Every value cell, in order.
    pub fn value_cells(&self) -> impl Iterator<Item = u32> + '_ {
        self.layout.value_cells()
    }

    #[inline]
    fn code_at(&self, rt2: &Rt2<N>, cell: u32, lane: usize) -> Code<N> {
        self.layout.code(cell, rt2.cols[cell as usize].at(lane))
    }

    /// The key of `codes` (every value cell's, by cell), all present.
    pub fn key_of_codes(&self, codes: &[(u32, Code<N>)]) -> Option<Key> {
        let code = |c: u32| codes.iter().find(|x| x.0 == c).map(|x| x.1);
        let (mut k, mut row) = (0u128, Vec::new());
        for (_, cells, f) in self.fields() {
            row.clear();
            for &m in cells {
                row.push(code(m)?);
            }
            match f.find_row(&row) {
                NONE => return None,
                i => k |= f.place(i),
            }
        }
        Some(to_key(k))
    }

    /// Value cell `c`'s code in key `k` (`None`: an index past its
    /// dictionary).
    pub fn code_in(&self, c: u32, k: Key) -> Option<Code<N>> {
        let (f, slot) = self.field_of(c)?;
        let i = f.index_in(k);
        ((i as usize) < f.len()).then(|| f.row(i)[slot])
    }

    /// The value cells' codes of a key (the packing inverted).
    pub fn decode(&self, k: Key) -> Vec<(u32, Code<N>)> {
        self.value_cells().map(|c| (c, self.code_in(c, k).unwrap_or(Code::other(u8::MAX, 0)))).collect()
    }
}

/// FINGERPRINTS over exact CONTENT: a key's decoded codes, hashed - so two
/// trees whose dictionaries grew in different orders fingerprint the same
/// states alike.
pub struct ContentHash {
    shapes: FxHashMap<u64, (u64, Vec<(Vec<(u8, u8)>, Vec<u64>)>)>,
}

impl ContentHash {
    #[inline]
    fn code_hash<N: Arithmetic>(cell: u32, c: Code<N>) -> u64 {
        mix64(mix64((cell as u64) << 8 | c.kind as u64) ^ N::fold(c.word()))
    }

    pub fn key(&self, shape: u64, k: Key) -> u64 {
        let (fixed, fields) = self.shapes.get(&shape).unwrap_or_else(|| panic!("exact keys: fingerprinting a key of the unknown shape {shape:#x}"));
        let k = of_key(k);
        let mut acc = *fixed;
        for (runs, hashes) in fields {
            let (mut idx, mut at) = (0u128, 0u32);
            for &(pos, len) in runs {
                idx |= (k >> pos & ((1u128 << len) - 1)) << at;
                at += len as u32;
            }
            acc = acc.wrapping_add(*hashes.get(idx as usize).unwrap_or_else(|| panic!("exact keys: a key of shape {shape:#x} indexes past its dictionary")));
        }
        mix64(shape ^ acc)
    }

    #[inline]
    pub fn state(&self, shape: u64, k: Key, cell: u32) -> u64 {
        mix64(self.key(shape, k) ^ (cell as u64) << 1)
    }
}

/// A row's key against a key space: packed, or (a code is missing) its
/// exact content.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum RowKey<N: Arithmetic> {
    Hit(Key),
    Miss(MissKey<N>),
}

/// The exact content of a state some dictionary lacks a code of: the packed
/// fields that hit, and the fields that missed by the cell each goes by,
/// as `(cell, code)` - a joint field's every member's code, in slot order,
/// under that cell.
#[derive(Clone, PartialEq, Eq, Hash, Debug, Serialize, Deserialize)]
#[serde(bound = "")]
pub struct MissKey<N: Arithmetic> {
    pub shape: u64,
    pub partial: Key,
    pub missing: Vec<(u32, Code<N>)>,
}

impl<N: Arithmetic> MissKey<N> {
    /// Its missing fields in `s`, its shape: the cell each goes by, and its
    /// codes (a joint field's tuple, its members in slot order). A field cut
    /// short, or under a cell no field goes by: FATAL.
    fn fields<'s>(&'s self, s: &'s ShapeKeys<N>) -> impl Iterator<Item = (u32, &'s [(u32, Code<N>)])> + 's {
        let mut rest = &self.missing[..];
        std::iter::from_fn(move || {
            let &(c, _) = rest.first()?;
            let f = s.field(c as usize).unwrap_or_else(|| panic!("exact keys: shape {:#x}: a missing code under cell {c}, which no field goes by", self.shape));
            assert!(rest.len() >= f.width && rest[..f.width].iter().all(|x| x.0 == c), "exact keys: shape {:#x}: field {c}'s tuple of {} cut short", self.shape, f.width);
            let (run, more) = rest.split_at(f.width);
            rest = more;
            Some((c, run))
        })
    }

    /// A missing code's TERM of the content hash (`content_hash`).
    #[inline]
    pub fn term(cell: u32, code: Code<N>) -> u64 {
        mix64(((cell as u64) << 8 | code.kind as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ N::fold(code.word()))
    }

    /// The content hash of shape `shape`, packed fields `partial` and
    /// missing codes whose terms sum to `terms`: a SUM, so the parts of a
    /// content hash apart (the emission's uniform part once an outcome).
    #[inline]
    pub fn hash_with(shape: u64, partial: Key, terms: u64) -> u64 {
        mix64(shape ^ partial.0.wrapping_mul(0xc2b2_ae3d_27d4_eb4f) ^ partial.1.rotate_left(31)).wrapping_add(terms)
    }

    /// Its content hash (`Provisional::intern`'s).
    pub fn content_hash(&self) -> u64 {
        Self::hash_with(self.shape, self.partial, self.missing.iter().fold(0u64, |s, &(c, code)| s.wrapping_add(Self::term(c, code))))
    }
}

/// What a key space gained: shapes, codes (with their indices) and bit runs
/// (with their places). Recorded per frame; a replay is order-free.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(bound = "")]
pub struct KeyAdditions<N: Arithmetic> {
    pub shapes: Vec<ShapeRecord>,
    /// `(shape, cell, index, code)`, by the cell a field goes by; a joint
    /// field's tuples flat (the member is the index modulo its width).
    pub codes: Vec<(u64, u32, u32, Code<N>)>,
    /// `(shape, cell, run number of the field, first bit, bits)`.
    pub runs: Vec<(u64, u32, u32, u8, u8)>,
}

impl<N: Arithmetic> Default for KeyAdditions<N> {
    fn default() -> Self {
        KeyAdditions { shapes: Vec::new(), codes: Vec::new(), runs: Vec::new() }
    }
}

impl<N: Arithmetic> KeyAdditions<N> {
    pub fn is_empty(&self) -> bool {
        self.shapes.is_empty() && self.codes.is_empty() && self.runs.is_empty()
    }

    pub fn extend(&mut self, other: KeyAdditions<N>) {
        self.shapes.extend(other.shapes);
        self.codes.extend(other.codes);
        self.runs.extend(other.runs);
    }
}

/// Unique generations across every key space of the process.
static GEN: AtomicU64 = AtomicU64::new(1);

#[derive(Clone, Debug)]
pub struct KeySpace<N: Arithmetic> {
    shapes: FxHashMap<u64, ShapeKeys<N>>,
    run_counts: FxHashMap<(u64, u32), u32>,
    gen: u64,
}

impl<N: Arithmetic> Default for KeySpace<N> {
    fn default() -> Self {
        KeySpace { shapes: Default::default(), run_counts: Default::default(), gen: GEN.fetch_add(1, Ordering::Relaxed) }
    }
}

impl<N: Arithmetic> KeySpace<N> {
    pub fn new() -> Self {
        Self::default()
    }

    /// Changes whenever the dictionaries do (unique in the process).
    #[inline]
    pub fn generation(&self) -> u64 {
        self.gen
    }

    /// Bytes its dictionaries hold (approximately: their vectors' room).
    pub fn alloc_bytes(&self) -> usize {
        let field = |f: &FieldDict<N>| {
            std::mem::size_of::<FieldDict<N>>()
                + f.codes.capacity() * std::mem::size_of::<Code<N>>()
                + f.rows.capacity() * (std::mem::size_of::<(Box<[Code<N>]>, u32)>() + f.width * std::mem::size_of::<Code<N>>())
                + f.num_slots.capacity() * std::mem::size_of::<NumSlot<N>>()
                + f.others.capacity() * std::mem::size_of::<(Code<N>, u32)>()
                + f.runs.capacity() * 2
        };
        self.shapes.values().map(|s| s.fields.iter().flatten().map(field).sum::<usize>() + s.fields.capacity() * std::mem::size_of::<Option<FieldDict<N>>>()).sum::<usize>() + self.run_counts.capacity() * 20
    }

    fn bump(&mut self) {
        self.gen = GEN.fetch_add(1, Ordering::Relaxed);
    }

    #[inline]
    pub fn shape(&self, hash: u64) -> Option<&ShapeKeys<N>> {
        self.shapes.get(&hash)
    }

    pub fn shapes(&self) -> impl Iterator<Item = &ShapeKeys<N>> {
        self.shapes.values()
    }

    pub fn max_bits(&self) -> u32 {
        self.shapes.values().map(|s| s.next_bit).max().unwrap_or(0)
    }

    /// The cells' codes held (a joint field's tuple counts its members').
    pub fn codes(&self) -> usize {
        self.shapes.values().flat_map(|s| s.fields.iter().flatten()).map(|f| f.codes.len()).sum()
    }

    /// Register a shape (or check a known one's layout: two structures
    /// under one hash, or one under two layouts, are FATAL); true if new.
    pub fn add_shape(&mut self, layout: &std::sync::Arc<Layout>, adds: &mut KeyAdditions<N>) -> bool {
        let hash = layout.hash();
        if let Some(s) = self.shapes.get(&hash) {
            assert!(s.layout.joint() == layout.joint() || s.layout.sig() != layout.sig(), "exact keys: shape {hash:#x} under two key layouts (joint cells {:?} and {:?})", s.layout.joint(), layout.joint());
            assert!(*s.layout == **layout, "exact keys: two shapes under the hash {hash:#x} (a shape-hash collision)");
            return false;
        }
        self.shapes.insert(hash, ShapeKeys::new(layout.clone()));
        adds.shapes.push(layout.record());
        self.bump();
        true
    }

    /// Append `codes` to `shape`'s field `cell` (the cell it goes by): whole
    /// tuples, flat, sorted and distinct, none present. A field gets bits
    /// as it needs them: a new run at the shape's next free bit. Recorded
    /// in `adds`. Past `KEY_BITS`: FATAL.
    pub fn add_codes(&mut self, shape: u64, cell: u32, codes: &[Code<N>], adds: &mut KeyAdditions<N>) {
        if codes.is_empty() {
            return;
        }
        let s = self.shapes.get_mut(&shape).unwrap_or_else(|| panic!("exact keys: codes for the unknown shape {shape:#x}"));
        let next_bit = s.next_bit;
        let joint = s.layout.joint();
        let f = s.fields.get_mut(cell as usize).and_then(|f| f.as_mut()).unwrap_or_else(|| panic!("exact keys: shape {shape:#x}: no field goes by cell {cell}"));
        let w = f.width;
        assert!(codes.len() % w == 0, "exact keys: shape {shape:#x} cell {cell}: {} codes for tuples of {w}", codes.len());
        let member = |slot: usize| if w == 1 { cell } else { joint[slot] };
        for (a, b) in codes.chunks(w).zip(codes.chunks(w).skip(1)) {
            assert!(a < b, "exact keys: codes added unsorted");
        }
        for row in codes.chunks(w) {
            assert!(f.find_row(row) == NONE, "exact keys: shape {shape:#x} cell {cell}: code {row:?} added twice");
            for (slot, &c) in row.iter().enumerate() {
                check_pointer(shape, member(slot), f.codes.get(slot).copied(), c, "added");
                adds.codes.push((shape, cell, (f.codes.len() + slot) as u32, c));
            }
            f.push_row(row);
        }
        let need = bits_for(f.len());
        if need > f.bits {
            let len = need - f.bits;
            assert!(
                next_bit + len <= KEY_BITS,
                "exact keys: shape {shape:#x} needs {} key bits, past the {KEY_BITS} a key holds (cell {cell}, {} codes)",
                next_bit + len,
                f.len()
            );
            f.add_run(next_bit as u8, len as u8);
            let n = self.run_counts.entry((shape, cell)).or_default();
            adds.runs.push((shape, cell, *n, next_bit as u8, len as u8));
            *n += 1;
            s.next_bit = next_bit + len;
        }
        self.bump();
    }

    /// Every code of `misses` the dictionaries lack, per field SORTED and
    /// appended (fields in (shape, cell) order: the dictionaries are a
    /// function of the set of misses). Their shapes must be in.
    pub fn add_misses<'a>(&mut self, misses: impl IntoIterator<Item = &'a MissKey<N>>, adds: &mut KeyAdditions<N>)
    where
        N: 'a,
    {
        let mut new: std::collections::BTreeMap<(u64, u32), std::collections::BTreeSet<Vec<Code<N>>>> = Default::default();
        let mut row: Vec<Code<N>> = Vec::new();
        for m in misses {
            let s = self.shapes.get(&m.shape).unwrap_or_else(|| panic!("exact keys: codes for the unknown shape {:#x}", m.shape));
            for (c, run) in m.fields(s) {
                row.clear();
                row.extend(run.iter().map(|x| x.1));
                let set = new.entry((m.shape, c)).or_default();
                if !set.contains(&row) {
                    set.insert(row.clone());
                }
            }
        }
        for ((shape, cell), set) in new {
            self.add_codes(shape, cell, &set.into_iter().flatten().collect::<Vec<_>>(), adds);
        }
    }

    /// Replay recorded additions (in any order; from several frames at
    /// once): indices dense per field, runs disjoint per shape.
    pub fn apply(&mut self, mut adds: KeyAdditions<N>) -> anyhow::Result<()> {
        let mut scratch = KeyAdditions::default();
        for r in &adds.shapes {
            let layout = Layout::from_record(r).map_err(|e| anyhow::anyhow!(e))?;
            self.add_shape(&std::sync::Arc::new(layout), &mut scratch);
        }
        adds.codes.sort_unstable_by_key(|&(s, c, i, _)| (s, c, i));
        for run in adds.codes.chunk_by(|a, b| (a.0, a.1) == (b.0, b.1)) {
            let (shape, cell) = (run[0].0, run[0].1);
            let s = self.shapes.get_mut(&shape).ok_or_else(|| anyhow::anyhow!("exact keys: a code of the unknown shape {shape:#x}"))?;
            let joint = s.layout.joint();
            let f = s.fields.get_mut(cell as usize).and_then(|f| f.as_mut()).ok_or_else(|| anyhow::anyhow!("exact keys: shape {shape:#x}: no field goes by cell {cell}"))?;
            let w = f.width;
            anyhow::ensure!(run.len() % w == 0, "exact keys: shape {shape:#x} cell {cell}: {} codes for tuples of {w}", run.len());
            for row in run.chunks(w) {
                let codes: Vec<Code<N>> = row.iter().map(|x| x.3).collect();
                for (slot, &(_, _, idx, code)) in row.iter().enumerate() {
                    anyhow::ensure!(idx as usize == f.codes.len() + slot, "exact keys: shape {shape:#x} cell {cell}: code {idx} recorded after {}", f.codes.len() + slot);
                    check_pointer(shape, if w == 1 { cell } else { joint[slot] }, f.codes.get(slot).copied(), code, "replayed");
                }
                anyhow::ensure!(f.find_row(&codes) == NONE, "exact keys: shape {shape:#x} cell {cell}: code {codes:?} recorded twice");
                f.push_row(&codes);
            }
        }
        adds.runs.sort_unstable_by_key(|&(s, c, n, _, _)| (s, c, n));
        let mut used: FxHashMap<u64, u128> = FxHashMap::default();
        for &(shape, cell, n, pos, len) in &adds.runs {
            let s = self.shapes.get_mut(&shape).ok_or_else(|| anyhow::anyhow!("exact keys: a run of the unknown shape {shape:#x}"))?;
            let f = s.fields.get_mut(cell as usize).and_then(|f| f.as_mut()).ok_or_else(|| anyhow::anyhow!("exact keys: shape {shape:#x}: no field goes by cell {cell}"))?;
            let count = self.run_counts.entry((shape, cell)).or_default();
            anyhow::ensure!(n == *count, "exact keys: shape {shape:#x} cell {cell}: run {n} recorded after {count}");
            *count += 1;
            anyhow::ensure!(len > 0 && pos as u32 + len as u32 <= KEY_BITS, "exact keys: shape {shape:#x}: a run of bits {pos}+{len}");
            let bits = ((1u128 << len) - 1) << pos;
            let u = used.entry(shape).or_default();
            anyhow::ensure!(*u & bits == 0, "exact keys: shape {shape:#x}: two runs share bits");
            *u |= bits;
            f.add_run(pos, len);
            s.next_bit = s.next_bit.max(pos as u32 + len as u32);
        }
        for s in self.shapes.values() {
            for (c, f) in s.fields.iter().enumerate() {
                if let Some(f) = f {
                    anyhow::ensure!(f.bits >= bits_for(f.len()), "exact keys: shape {:#x} cell {c}: {} codes in {} bits", s.layout.hash(), f.len(), f.bits);
                }
            }
        }
        self.bump();
        Ok(())
    }

    pub fn content_hash(&self) -> ContentHash {
        let shapes = self
            .shapes
            .iter()
            .map(|(&h, s)| {
                let mut fixed = 0u64;
                let mut fields = Vec::new();
                for (_, cells, f) in s.fields() {
                    // A tuple hashes as its members' codes would, each keyed
                    // alone: the content is the layout's free.
                    let hashes: Vec<u64> = (0..f.len() as u32).map(|i| cells.iter().zip(f.row(i)).fold(0u64, |a, (&c, &code)| a.wrapping_add(ContentHash::code_hash(c, code)))).collect();
                    if f.runs.is_empty() {
                        // No bits: index 0 (a field never stored holds no code).
                        fixed = fixed.wrapping_add(hashes.first().copied().unwrap_or(0));
                    } else {
                        fields.push((f.runs.clone(), hashes));
                    }
                }
                (h, (fixed, fields))
            })
            .collect();
        ContentHash { shapes }
    }

    /// Everything as additions (a marks file carries its tree's key space).
    pub fn to_additions(&self) -> KeyAdditions<N> {
        let mut hashes: Vec<u64> = self.shapes.keys().copied().collect();
        hashes.sort_unstable();
        let mut out = KeyAdditions::default();
        for h in hashes {
            let s = &self.shapes[&h];
            out.shapes.push(s.layout.record());
            for (c, f) in s.fields.iter().enumerate() {
                let Some(f) = f else { continue };
                for (i, &code) in f.codes.iter().enumerate() {
                    out.codes.push((h, c as u32, i as u32, code));
                }
                // Merged runs replay as one run each.
                for (n, &(pos, len)) in f.runs.iter().enumerate() {
                    out.runs.push((h, c as u32, n as u32, pos, len));
                }
            }
        }
        out
    }

    pub fn from_additions(adds: KeyAdditions<N>) -> anyhow::Result<KeySpace<N>> {
        let mut k = KeySpace::new();
        k.apply(adds)?;
        Ok(k)
    }

    /// Every row's key of a CANONICAL block: packed where every code is in the
    /// dictionaries, else its exact content. A block whose shape is known must
    /// have its signature.
    pub fn row_keys(&self, rt2: &Rt2<N>) -> Vec<RowKey<N>> {
        let unknown;
        let s = match self.shapes.get(&rt2.shape_hash()) {
            Some(s) => {
                assert!(s.layout.sig() == rt2.shape.sig(), "exact keys: two shapes under the hash {:#x} (a shape-hash collision)", rt2.shape_hash());
                s
            }
            // An unknown shape: every field is missing.
            None => {
                unknown = ShapeKeys::<N>::new(std::sync::Arc::new(Layout::of(rt2)));
                &unknown
            }
        };
        let mut row = Vec::new();
        (0..rt2.width)
            .map(|lane| {
                let (mut k, mut missing) = (0u128, Vec::new());
                for (c, cells, f) in s.fields() {
                    if cells.len() == 1 {
                        let code = s.code_at(rt2, c, lane);
                        match f.find(code) {
                            NONE => missing.push((c, code)),
                            i => k |= f.place(i),
                        }
                        continue;
                    }
                    row.clear();
                    row.extend(cells.iter().map(|&m| s.code_at(rt2, m, lane)));
                    match f.find_row(&row) {
                        NONE => missing.extend(row.iter().map(|&code| (c, code))),
                        i => k |= f.place(i),
                    }
                }
                if missing.is_empty() {
                    RowKey::Hit(to_key(k))
                } else {
                    RowKey::Miss(MissKey { shape: rt2.shape_hash(), partial: to_key(k), missing })
                }
            })
            .collect()
    }

    /// Every row's key of a CANONICAL block, `None` where a code is missing
    /// (no state of the tree is that row).
    pub fn lookup_keys(&self, rt2: &Rt2<N>) -> Vec<Option<Key>> {
        self.row_keys(rt2)
            .into_iter()
            .map(|r| match r {
                RowKey::Hit(k) => Some(k),
                RowKey::Miss(_) => None,
            })
            .collect()
    }

    /// Add every code of the rows of `blocks` (CANONICAL) the dictionaries
    /// lack - per field SORTED - and their shapes: frame 0's seeding.
    pub fn absorb(&mut self, blocks: &[&Rt2<N>]) -> KeyAdditions<N> {
        let mut adds = KeyAdditions::default();
        let mut shapes: Vec<&Rt2<N>> = blocks.to_vec();
        shapes.sort_by_key(|b| b.shape_hash());
        for b in &shapes {
            self.add_shape(&std::sync::Arc::new(Layout::of(b)), &mut adds);
        }
        let misses: Vec<MissKey<N>> = blocks
            .iter()
            .flat_map(|b| self.row_keys(b))
            .filter_map(|r| match r {
                RowKey::Miss(m) => Some(m),
                RowKey::Hit(_) => None,
            })
            .collect();
        self.add_misses(&misses, &mut adds);
        adds
    }

    /// A miss's final key, its codes all in (`add_misses`).
    pub fn complete(&self, m: &MissKey<N>) -> Key {
        let s = self.shapes.get(&m.shape).unwrap_or_else(|| panic!("exact keys: completing a key of the unknown shape {:#x}", m.shape));
        let mut k = of_key(m.partial);
        let mut row = Vec::new();
        for (c, run) in m.fields(s) {
            row.clear();
            row.extend(run.iter().map(|x| x.1));
            let f = s.field(c as usize).expect("a field");
            let i = f.find_row(&row);
            assert!(i != NONE, "exact keys: completing a key whose codes are not all in (shape {:#x} cell {c})", m.shape);
            k |= f.place(i);
        }
        to_key(k)
    }
}

const PROV_SHARDS: usize = 256;

/// A wave's PROVISIONAL keys: each distinct miss content interned to
/// `PROVISIONAL | shard << 32` (high word), local number (low word). Ids
/// depend on scheduling; the translation turns them into final keys.
pub struct Provisional<N: Arithmetic> {
    shards: Vec<Mutex<ProvShard<N>>>,
    shapes: Mutex<FxHashMap<u64, std::sync::Arc<Layout>>>,
}

/// A shard's contents, each held once, by local number; per content hash
/// its last content (`by_hash`) and per content the one before it of that
/// hash (`next`, `NONE` ends): a content is hashed once and cloned once.
struct ProvShard<N: Arithmetic> {
    by_hash: FxHashMap<u64, u32>,
    next: Vec<u32>,
    list: Vec<MissKey<N>>,
}

impl<N: Arithmetic> Default for ProvShard<N> {
    fn default() -> Self {
        ProvShard { by_hash: FxHashMap::default(), next: Vec::new(), list: Vec::new() }
    }
}

impl<N: Arithmetic> Default for Provisional<N> {
    fn default() -> Self {
        Provisional { shards: (0..PROV_SHARDS).map(|_| Default::default()).collect(), shapes: Default::default() }
    }
}

impl<N: Arithmetic> Provisional<N> {
    /// A shape the key space lacks, which misses are made of.
    pub fn note_shape(&self, l: &std::sync::Arc<Layout>) {
        let mut g = self.shapes.lock().expect("the provisional shapes");
        match g.get(&l.hash()) {
            Some(x) => assert!(**x == **l, "exact keys: two shapes under the hash {:#x} (a shape-hash collision)", l.hash()),
            None => {
                g.insert(l.hash(), l.clone());
            }
        }
    }

    pub fn shape_layout(&self, hash: u64) -> Option<std::sync::Arc<Layout>> {
        self.shapes.lock().expect("the provisional shapes").get(&hash).cloned()
    }

    /// The provisional key of content `m`, whose `content_hash` is `h`
    /// (cloned only the first time: then `h` is checked).
    pub fn intern(&self, m: &MissKey<N>, h: u64) -> Key {
        let shard = (mix64(h) >> 56) as usize & (PROV_SHARDS - 1);
        let mut g = self.shards[shard].lock().expect("a provisional shard");
        let ProvShard { by_hash, next, list } = &mut *g;
        let head = by_hash.get(&h).copied().unwrap_or(NONE);
        let mut e = head;
        while e != NONE {
            if list[e as usize] == *m {
                return (PROVISIONAL | shard as u64, e as u64);
            }
            e = next[e as usize];
        }
        assert!(h == m.content_hash(), "exact keys: a provisional content of shape {:#x} under another's hash", m.shape);
        let n = list.len() as u32;
        list.push(m.clone());
        next.push(head);
        by_hash.insert(h, n);
        (PROVISIONAL | shard as u64, n as u64)
    }

    pub fn content(&self, k: Key) -> MissKey<N> {
        debug_assert!(is_provisional(k));
        let g = self.shards[(k.0 & !PROVISIONAL) as usize].lock().expect("a provisional shard");
        g.list[k.1 as usize].clone()
    }
}

/// A whole state's canonical bytes: its shape's name and every value
/// cell's code (a position coordinate less its whole pixels: the cell is
/// beside it). Equal bytes = equal states; no tree needed.
pub type ExactRow = Box<[u8]>;

/// Block `rt2`'s rows' canonical bytes.
pub fn exact_rows<N: Arithmetic>(rt2: &Rt2<N>) -> Vec<ExactRow> {
    let pos = Anchors::of(rt2).pos();
    let cells: Vec<(u32, KeyRole)> = (0..rt2.cells().len() as u32)
        .filter(|&c| rt2.cells()[c as usize] == Cell::Val)
        .map(|c| (c, if pos.is_some_and(|(x, y)| c == x || c == y) { KeyRole::Position } else { KeyRole::Value }))
        .collect();
    (0..rt2.width)
        .map(|lane| {
            let mut out = Vec::with_capacity(8 + cells.len() * 5);
            out.extend_from_slice(&rt2.shape_hash().to_le_bytes());
            for &(c, role) in &cells {
                let code = role.code(rt2.cols[c as usize].at(lane));
                match code.kind {
                    K_NUM if code.a == code.b => {
                        out.push(0);
                        N::push_raw(code.a, &mut out);
                    }
                    K_NUM => {
                        out.push(1);
                        N::push_raw(code.a, &mut out);
                        N::push_raw(code.b, &mut out);
                    }
                    K_STR | K_PTR => {
                        out.push(2 + code.kind);
                        out.extend_from_slice(&small::<N>(code.a).to_le_bytes());
                    }
                    k => out.push(16 + k * 2 + small::<N>(code.a) as u8),
                }
            }
            out.into_boxed_slice()
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::pico8_num::Pico8Num as P8;

    /// `index_in` and `place` (PEXT, PDEP) are the runs' bits in run order,
    /// as the loops over the runs compute them, for fields of up to 32 bits
    /// in up to 8 runs anywhere in the key, at random keys and indices; and
    /// `place` inverts `index_in`.
    #[test]
    fn a_fields_index_is_its_runs_bits_in_order() {
        let mut v = 0x2545_f491_4f6c_dd1du64;
        let mut next = || {
            v ^= v << 13;
            v ^= v >> 7;
            v ^= v << 17;
            v
        };
        for _ in 0..2000 {
            let mut f = FieldDict::<P8>::new(1);
            let (mut pos, mut total) = ((next() % 40) as u32, 0u32);
            for _ in 0..1 + next() % 8 {
                let len = 1 + (next() % 8) as u32;
                if total + len > 32 || pos + len > KEY_BITS {
                    break;
                }
                f.add_run(pos as u8, len as u8);
                (pos, total) = (pos + len + (next() % 12) as u32, total + len);
            }
            let index = |k: u128| f.runs.iter().fold((0u128, 0u32), |(idx, at), &(pos, len)| (idx | (k >> pos & ((1u128 << len) - 1)) << at, at + len as u32)).0 as u32;
            let place = |i: u32| f.runs.iter().fold((0u128, i as u128), |(out, idx), &(pos, len)| (out | (idx & ((1u128 << len) - 1)) << pos, idx >> len)).0;
            for _ in 0..50 {
                let k = (next() as u128) << 64 | next() as u128;
                assert_eq!(f.index_in(to_key(k)), index(k), "runs {:?} key {k:#x}", f.runs);
                let i = (next() as u32) & (((1u64 << total) - 1) as u32);
                assert_eq!(f.place(i), place(i), "runs {:?} index {i}", f.runs);
                assert_eq!(f.index_in(to_key(f.place(i))), i, "runs {:?} index {i}", f.runs);
            }
        }
    }

    /// A record's layout (the key space takes layouts).
    fn lay(r: &ShapeRecord) -> std::sync::Arc<Layout> {
        std::sync::Arc::new(Layout::from_record(r).expect("a layout"))
    }

    /// A shape's identity is the names it holds: an absent global (a name
    /// appended to `GLOBAL_NAMES`, which no block holds yet) is not in its
    /// signature, so it moves no hash.
    #[test]
    fn an_absent_global_is_not_in_a_shapes_identity() {
        use crate::runtime2::{Col, NONE};
        use crate::shape::sig;
        let room = celeste_core::room::Room::of((1, 0));
        let x = celeste_names::field("x");
        let mut globals = vec![NONE; celeste_names::GLOBAL_NAMES.len()];
        globals[celeste_names::global("objects") as usize] = 0;
        let cols = vec![Col::U(AV::Ptr(1)), Col::U(AV::Nil), Col::U(AV::Num(P8::from_i16(3)))];
        let (b, _) = Rt2::<P8>::canonical_of(1, vec![Cell::Val, Cell::Obj(Box::new([(x, 2)])), Cell::Val], cols, globals, crate::runtime2::static_strings(), room);
        let (hash, words) = (b.shape_hash(), b.shape.sig().to_vec());
        let mut more = b.shape.globals().to_vec();
        more.push(NONE);
        assert_eq!((sig::hash(b.cells(), &more), sig::of(b.cells(), &more)), (hash, words.clone()), "an appended, absent global moves the shape");
        assert!(words.len() < celeste_names::GLOBAL_NAMES.len(), "the signature lists the globals present, not every slot");
    }

    fn n(x: i32) -> Code<P8> {
        Code::num(x as u32, x as u32)
    }

    /// Keys never move as dictionaries grow, stay distinct, and a replay of
    /// the records (in any order) rebuilds the same keys.
    #[test]
    fn keys_are_stable_exact_and_replayable() {
        let rec = ShapeRecord { hash: 7, sig: vec![1, 1, 4, 1, u32::MAX], pos: None, joint: Vec::new() };
        let mut ks = KeySpace::new();
        let mut adds = KeyAdditions::default();
        assert!(ks.add_shape(&lay(&rec), &mut adds));
        ks.add_codes(7, 0, &[n(5)], &mut adds);
        ks.add_codes(7, 1, &[Code::boolean(Some(false)), Code::boolean(Some(true))], &mut adds);
        ks.add_codes(7, 3, &[n(1), n(2), n(3)], &mut adds);
        let s = ks.shape(7).unwrap();
        let key = |a: Code<P8>, b: Code<P8>, c: Code<P8>| s.key_of_codes(&[(0, a), (1, b), (3, c)]).unwrap();
        let k1 = key(n(5), Code::boolean(Some(true)), n(3));
        let first = adds.clone();
        // Growth: a constant field becomes two codes, another past 4 codes.
        let mut more = KeyAdditions::default();
        ks.add_codes(7, 0, &[n(9)], &mut more);
        ks.add_codes(7, 3, &[n(4), n(7)], &mut more);
        ks.add_codes(7, 1, &[Code::boolean(None)], &mut more);
        let s = ks.shape(7).unwrap();
        assert_eq!(s.key_of_codes(&[(0, n(5)), (1, Code::boolean(Some(true))), (3, n(3))]), Some(k1), "an old key never moves");
        let mut all = std::collections::HashSet::new();
        for a in [n(5), n(9)] {
            for b in [Code::boolean(Some(false)), Code::boolean(Some(true)), Code::boolean(None)] {
                for c in [n(1), n(2), n(3), n(4), n(7)] {
                    let k = s.key_of_codes(&[(0, a), (1, b), (3, c)]).unwrap();
                    assert!(all.insert(k), "distinct tuples, distinct keys");
                    assert_eq!(s.decode(k), vec![(0, a), (1, b), (3, c)]);
                }
            }
        }
        assert_eq!(s.key_of_codes(&[(0, n(6)), (1, Code::boolean(None)), (3, n(1))]), None);
        // The later frame's records first: the replay is order-free.
        let mut replay = more.clone();
        replay.extend(first);
        let r = KeySpace::from_additions(replay).unwrap();
        let rs = r.shape(7).unwrap();
        for a in [n(5), n(9)] {
            for c in [n(1), n(4), n(7)] {
                let codes = [(0, a), (1, Code::boolean(None)), (3, c)];
                assert_eq!(rs.key_of_codes(&codes), s.key_of_codes(&codes));
            }
        }
        assert_eq!(KeySpace::from_additions(ks.to_additions()).unwrap().shape(7).unwrap().key_of_codes(&[(0, n(9)), (1, Code::boolean(None)), (3, n(7))]), s.key_of_codes(&[(0, n(9)), (1, Code::boolean(None)), (3, n(7))]));
    }

    /// A number and its point interval are one code; a position keeps only
    /// its fraction.
    #[test]
    fn codes_are_exact() {
        use celeste_core::pico8_num::Pico8Num as P8;
        let x = P8::from_raw(0x0003_8000);
        assert_eq!(Code::of(AV::Num(x)), Code::of(AV::Ival(x, x)));
        assert_ne!(Code::of(AV::Ival(x, P8::from_raw(0x0003_8001))), Code::of(AV::Ival(x, P8::from_raw(0x0003_8002))));
        assert_eq!(Code::of_pos(AV::Num(x)), Code::num(0x8000, 0x8000));
        assert_eq!(Code::of_pos(AV::Ival(x, P8::from_raw(0x0005_0000))), Code::num(0x8000, 0x0002_0000));
        assert_ne!(Code::<P8>::of(AV::Bool(false)), Code::of(AV::UBool));
    }

    /// A wider interval is neither end's code.
    #[test]
    fn a_point_interval_codes_as_its_number() {
        use celeste_core::pico8_num::Pico8Num as P8;
        for raw in [0i32, 1, -1, 64 << 16, -(5 << 15), i32::MAX, i32::MIN] {
            let x = P8::from_raw(raw);
            assert_eq!(Code::of(AV::Ival(x, x)), Code::of(AV::Num(x)), "raw {raw:#x}");
        }
        let (a, b) = (P8::from_raw(0), P8::from_raw(1));
        assert_ne!(Code::of(AV::Ival(a, b)), Code::of(AV::Num(a)));
        assert_ne!(Code::of(AV::Ival(a, b)), Code::of(AV::Num(b)));
        assert_ne!(Code::of(AV::Ival(a, b)), Code::of(AV::Ival(b, b)));
    }

    /// A position coordinate codes without its low end's whole pixels: every
    /// integer alike, an interval by its offsets from its low pixel, and a
    /// fraction is still the key's (the cell holds only `flr`).
    #[test]
    fn a_position_codes_without_its_whole_pixels() {
        use celeste_core::pico8_num::Pico8Num as P8;
        let px = |raw: i32| P8::from_raw(raw);
        for whole in [-64i32, -1, 0, 5, 300] {
            assert_eq!(Code::of_pos(AV::Num(px(whole << 16))), Code::of_pos(AV::Num(px(0))), "x = {whole}");
            assert_eq!(Code::of_pos(AV::Num(px((whole << 16) + 0x4000))), Code::of_pos(AV::Num(px(0x4000))), "x = {whole}.25");
            let iv = AV::Ival(px((whole << 16) + 0x8000), px(((whole + 2) << 16) + 0x4000));
            assert_eq!(Code::of_pos(iv), Code::of_pos(AV::Ival(px(0x8000), px((2 << 16) + 0x4000))), "[{whole}.5, {}.25]", whole + 2);
            assert_eq!(Code::of_pos(AV::Ival(px(whole << 16), px(whole << 16))), Code::of_pos(AV::Num(px(0))));
        }
        assert_ne!(Code::of_pos(AV::Num(px(0x4000))), Code::of_pos(AV::Num(px(0))), "a fraction is the key's");
        assert_ne!(Code::of_pos(AV::Ival(px(0), px(1 << 16))), Code::of_pos(AV::Ival(px(0), px(2 << 16))), "an interval's width is the key's");
    }

    /// A three-value-cell shape (cells 0, 1, 2): cells 1 and 2 its joint
    /// field.
    fn joint_space() -> (KeySpace<P8>, KeyAdditions<P8>) {
        let rec = ShapeRecord { hash: 5, sig: vec![1, 1, 1, u32::MAX], pos: None, joint: vec![1, 2] };
        let mut ks = KeySpace::new();
        let mut adds = KeyAdditions::default();
        ks.add_shape(&lay(&rec), &mut adds);
        (ks, adds)
    }

    /// A miss of the joint shape: cell 0's code and the tuple's, under its
    /// first member.
    fn joint_miss(l: i32, a: i32, b: i32) -> MissKey<P8> {
        MissKey { shape: 5, partial: (0, 0), missing: vec![(0, n(l)), (1, n(a)), (1, n(b))] }
    }

    /// THE JOINT FIELD keys its tuples: bits for its distinct tuples alone,
    /// any two that differ anywhere told apart, decoded member by member,
    /// replayed from its records, and hashed as its members keyed alone
    /// would be.
    #[test]
    fn a_joint_field_keys_its_tuples_and_round_trips() {
        let (mut ks, mut adds) = joint_space();
        // Two misses share a tuple: one code; (1, 2) and (2, 1) are two.
        ks.add_misses(&[joint_miss(7, 1, 1), joint_miss(3, 1, 2), joint_miss(7, 1, 1), joint_miss(9, 2, 1)], &mut adds);
        let s = ks.shape(5).unwrap();
        assert_eq!(s.joint().unwrap().len(), 3, "three tuples");
        assert_eq!(s.bits(), 4, "cell 0's three codes and the tuples' three: two bits each");
        assert!(s.field(2).is_none(), "the joint field goes by its first member");
        let k = ks.complete(&joint_miss(9, 2, 1));
        assert_eq!(s.decode(k), vec![(0, n(9)), (1, n(2)), (2, n(1))]);
        assert_eq!(s.key_of_codes(&[(0, n(3)), (1, n(1)), (2, n(2))]), Some(ks.complete(&joint_miss(3, 1, 2))));
        assert_eq!(s.key_of_codes(&[(0, n(3)), (1, n(2)), (2, n(2))]), None, "a tuple the field lacks is no key, its members' codes held or not");
        let r = KeySpace::from_additions(adds.clone()).unwrap();
        assert_eq!(r.shape(5).unwrap().decode(k), s.decode(k), "the records replay the tuples");
        let again = KeySpace::from_additions(ks.to_additions()).unwrap();
        assert_eq!(again.shape(5).unwrap().decode(k), s.decode(k));
        // The content hash is the layout's free: as if every cell were keyed.
        let flat_rec = ShapeRecord { hash: 5, sig: vec![1, 1, 1, u32::MAX], pos: None, joint: Vec::new() };
        let mut flat = KeySpace::new();
        let mut fa = KeyAdditions::default();
        flat.add_shape(&lay(&flat_rec), &mut fa);
        let flat_miss = |l: i32, a: i32, b: i32| MissKey { shape: 5, partial: (0, 0), missing: vec![(0, n(l)), (1, n(a)), (2, n(b))] };
        flat.add_misses(&[flat_miss(7, 1, 1), flat_miss(3, 1, 2), flat_miss(9, 2, 1)], &mut fa);
        let fk = flat.complete(&flat_miss(9, 2, 1));
        assert_eq!(ks.content_hash().key(5, k), flat.content_hash().key(5, fk), "a state hashes alike in both layouts");
        // A replay with a tuple cut short is refused.
        let mut cut = adds;
        cut.codes.retain(|&(_, c, i, _)| !(c == 1 && i == 5));
        assert!(KeySpace::from_additions(cut).is_err(), "a tuple without its last member's code");
    }

    /// A missing joint field cut short is FATAL (its content would be
    /// another field's).
    #[test]
    #[should_panic(expected = "cut short")]
    fn a_missing_tuple_cut_short_is_fatal() {
        let (mut ks, mut adds) = joint_space();
        ks.add_misses(&[MissKey { shape: 5, partial: (0, 0), missing: vec![(0, n(1)), (1, n(1))] }], &mut adds);
    }

    fn ptr(t: u32) -> Code<P8> {
        Code::of(AV::Ptr(t))
    }

    /// `f` panics, on the pointer topology (`pointer_violation`).
    fn breaks_the_topology(what: &str, f: impl FnOnce()) {
        let e = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)).expect_err(what);
        let msg = e.downcast_ref::<String>().map_or("(not a formatted panic)", |m| m.as_str());
        assert!(msg.contains("the POINTER TOPOLOGY"), "{what}: {msg}");
    }

    /// THE POINTER TOPOLOGY IS THE SHAPE'S: a pointer field holds one code
    /// (no bits), and a second one beside it is FATAL, whichever comes
    /// first; replayed from records too.
    #[test]
    fn a_pointer_field_holds_exactly_one_code() {
        let rec = ShapeRecord { hash: 9, sig: vec![1, 1, u32::MAX], pos: None, joint: Vec::new() };
        let mut ks = KeySpace::new();
        let mut adds = KeyAdditions::default();
        ks.add_shape(&lay(&rec), &mut adds);
        ks.add_codes(9, 0, &[ptr(3)], &mut adds);
        assert_eq!(ks.shape(9).unwrap().field(0).unwrap().bits(), 0, "one pointer: no key bits");
        for (cell, first, second) in [(0, None, ptr(4)), (0, None, Code::of(AV::Nil)), (1, Some(n(1)), ptr(4))] {
            let (mut ks, mut adds) = (ks.clone(), adds.clone());
            if let Some(c) = first {
                ks.add_codes(9, cell, &[c], &mut adds);
            }
            breaks_the_topology("a pointer field took a second code", || ks.add_codes(9, cell, &[second], &mut adds));
        }
        let replay = KeyAdditions { shapes: vec![rec], codes: vec![(9, 0, 0, ptr(3)), (9, 0, 1, ptr(4))], runs: vec![(9, 0, 0, 0, 1)] };
        breaks_the_topology("a replay gave a pointer field two codes", || drop(KeySpace::<P8>::from_additions(replay)));
    }

    /// A joint member holding one pointer in every tuple is fine; two are
    /// FATAL.
    #[test]
    fn a_joint_members_pointer_is_one_code() {
        let (mut ks, mut adds) = joint_space();
        let miss = |l: i32, p: u32| MissKey { shape: 5, partial: (0, 0), missing: vec![(1, ptr(p)), (1, n(l))] };
        ks.add_misses(&[miss(1, 7), miss(2, 7)], &mut adds);
        let replay = adds.clone();
        breaks_the_topology("a joint member's pointer differed between tuples", || ks.add_misses(&[miss(3, 8)], &mut adds));
        let mut bad = replay;
        bad.codes.iter_mut().filter(|c| c.1 == 1 && c.2 == 2).for_each(|c| c.3 = ptr(8));
        breaks_the_topology("a replayed joint member's pointer differed", || drop(KeySpace::<P8>::from_additions(bad)));
    }

    /// Past 127 bits is fatal, never truncated.
    #[test]
    #[should_panic(expected = "past the 127 a key holds")]
    fn a_key_past_its_bits_is_fatal() {
        let sig: Vec<u32> = std::iter::repeat_n(1, 9).chain([u32::MAX]).collect();
        let mut ks = KeySpace::new();
        let mut adds = KeyAdditions::default();
        ks.add_shape(&lay(&ShapeRecord { hash: 1, sig, pos: None, joint: Vec::new() }), &mut adds);
        let codes: Vec<Code<P8>> = (0..1 << 15).map(n).collect();
        for c in 0..9 {
            ks.add_codes(1, c, &codes, &mut adds);
        }
    }
}
