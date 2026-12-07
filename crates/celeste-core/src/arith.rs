//! THE GAME'S ARITHMETIC, a compile-time choice (plans/float.md): `Fixed`,
//! PICO-8's 16.16 (`Pico8Num`, the real game), or `Float`, the Lua doubles
//! of the community's TAS tools (`LuaF64`). Generic code monomorphizes to
//! one copy per arithmetic, so values of the two can never meet.
//!
//! An operation is CHECKED, a number's and an interval's: the exact result,
//! or `None` where the real one wraps, saturates or leaves the finite
//! doubles (the callers raise).

use std::cmp::Ordering;
use std::fmt::Debug;
use std::hash::Hash;

use anyhow::Result;

use crate::lua_f64::LuaF64;
use crate::pico8_num::Pico8Num;

/// A closed interval `[lo, hi]` of numbers, `lo <= hi` by value: an abstract
/// number, in either arithmetic. An operation is the number's on the ends, or
/// on the box's corners: each is monotone in each operand, so those bound
/// every value's result. For `Float` that needs NO outward rounding: rounding
/// is monotone too, so the rounded ends bound the rounded results exactly.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Interval<N> {
    pub lo: N,
    pub hi: N,
}

impl<N: Arithmetic> Interval<N> {
    pub fn new(lo: N, hi: N) -> Self {
        assert!(N::le(lo, hi), "interval {lo:?} > {hi:?}");
        Interval { lo, hi }
    }

    pub fn point(v: N) -> Self {
        Interval { lo: v, hi: v }
    }

    /// The one number in it, where its ends are the same BITS (`[-0.0, 0.0]`
    /// holds two).
    pub fn as_point(self) -> Option<N> {
        (self.lo == self.hi).then_some(self.lo)
    }

    pub fn ends(self) -> (N, N) {
        (self.lo, self.hi)
    }

    /// The least interval holding both.
    pub fn hull(self, b: Self) -> Self {
        Self::new(N::min(self.lo, b.lo), N::max(self.hi, b.hi))
    }

    pub fn add(self, b: Self) -> Option<Self> {
        Some(Self::new(N::add(self.lo, b.lo)?, N::add(self.hi, b.hi)?))
    }

    pub fn sub(self, b: Self) -> Option<Self> {
        Some(Self::new(N::sub(self.lo, b.hi)?, N::sub(self.hi, b.lo)?))
    }

    pub fn mul(self, b: Self) -> Option<Self> {
        self.corners(b, N::mul)
    }

    /// `None` also where `b` holds 0 (of either sign): monotone only off it.
    pub fn div(self, b: Self) -> Option<Self> {
        let zero = N::from_i16(0);
        if N::le(b.lo, zero) && N::le(zero, b.hi) {
            return None;
        }
        self.corners(b, N::div)
    }

    /// The least and the most of `op`'s results at the box's corners, in the
    /// TOTAL order (a double's `-0` below `0`): deterministic, so the kernels
    /// compute the same bits.
    fn corners(self, b: Self, op: fn(N, N) -> Option<N>) -> Option<Self> {
        let c = [op(self.lo, b.lo)?, op(self.lo, b.hi)?, op(self.hi, b.lo)?, op(self.hi, b.hi)?];
        Some(Self::new(c.into_iter().min_by(N::total_cmp)?, c.into_iter().max_by(N::total_cmp)?))
    }

    pub fn neg(self) -> Option<Self> {
        Some(Self::new(N::neg(self.hi)?, N::neg(self.lo)?))
    }

    /// Each end's `abs` where the interval keeps one sign (so a point's is
    /// the number's: a double's `-0` gives `0`), else from 0.
    pub fn abs(self) -> Option<Self> {
        let (zero, lo, hi) = (N::from_i16(0), N::abs(self.lo)?, N::abs(self.hi)?);
        Some(if N::le(zero, self.lo) {
            Self::new(lo, hi)
        } else if N::le(self.hi, zero) {
            Self::new(hi, lo)
        } else {
            Self::new(zero, N::max(lo, hi))
        })
    }

    /// How many integer floors it spans; `None` past 65536.
    pub fn floors(self) -> Option<u32> {
        self.integers(f64::floor)
    }

    /// How many values `flr(x + 1/2)` takes over it (`round_of`); `None` past
    /// 65536.
    pub fn rounds(self) -> Option<u32> {
        self.integers(round_of)
    }

    fn integers(self, f: fn(f64) -> f64) -> Option<u32> {
        let n = f(self.hi.to_f64()) - f(self.lo.to_f64()) + 1.0;
        (n <= 65536.0).then_some(n as u32)
    }
}

/// `flr(x + 1/2)`, as `move` computes the pixel amount: in doubles the sum
/// rounds; 16.16's is exact in a double.
pub fn round_of(x: f64) -> f64 {
    (x + 0.5).floor()
}

/// THE ARITHMETIC, on its number type (`Fixed`: `Pico8Num`, `Float`:
/// `LuaF64`). `Eq` and `Hash` are BIT identity (dedup and keys). Also how
/// the engine STORES a number - in blocks, codes and dictionaries, with its
/// raw bits: the blocks and the key space are generic over it
/// (`runtime2::Rt2<N>`, `exact::Code<N>`), so a tree of one arithmetic and a
/// block of the other are different types.
pub trait Arithmetic: 'static + Copy + Default + Debug + Send + Sync + PartialEq + Eq + Hash + serde::Serialize + serde::de::DeserializeOwned {
    /// A number as the kernels' graph IR stores a literal
    /// (`transpile::graph::Op::Const`): 16.16's raw `i32`, a double's bits.
    type Lit: Copy + Debug + PartialEq + Eq + Hash + Send + Sync + serde::Serialize + serde::de::DeserializeOwned + 'static;

    /// `fixed` or `float`: the setting's value.
    const NAME: &'static str;
    /// What an overflowing operation leaves, for its error.
    const RANGE_NOTE: &'static str;
    /// Are `__split_by_round`'s fragments of `x` the floor fork's of `x +
    /// 1/2`, shifted back exactly (16.16: yes; doubles: `+ 1/2` rounds)?
    const ROUND_BY_SHIFTED_FLOOR: bool;

    fn from_i16(v: i16) -> Self;
    /// A number as a graph literal, and back (`Lit`).
    fn lit(v: Self) -> Self::Lit;
    fn from_lit(l: Self::Lit) -> Self;
    /// The value as an `i16`, where it is an integer in range.
    fn as_i16(v: Self) -> Option<i16>;
    /// A cart literal, as the arithmetic's console or tool reads it.
    fn parse_literal(text: &str) -> Result<Self>;

    fn add(a: Self, b: Self) -> Option<Self>;
    fn sub(a: Self, b: Self) -> Option<Self>;
    fn mul(a: Self, b: Self) -> Option<Self>;
    fn div(a: Self, b: Self) -> Option<Self>;
    /// The cart's `%`.
    fn rem(a: Self, b: Self) -> Option<Self>;
    fn neg(a: Self) -> Option<Self>;
    fn abs(a: Self) -> Option<Self>;
    fn flr(a: Self) -> Self;
    /// The cart's `sin` (in turns, inverted).
    fn sin(a: Self) -> Option<Self>;
    fn min(a: Self, b: Self) -> Self;
    fn max(a: Self, b: Self) -> Self;
    fn lt(a: Self, b: Self) -> bool;
    fn le(a: Self, b: Self) -> bool;
    /// The cart's `==` on numbers.
    fn num_eq(a: Self, b: Self) -> bool;
    /// The order of `<`, equal values by their bits (a double's `-0` below
    /// `0`).
    fn total_cmp(a: &Self, b: &Self) -> Ordering;
    /// The largest number below `x`.
    fn below(x: Self) -> Option<Self>;
    /// The largest value `rnd(x)` returns (`x > 0`): just below `x`. The float
    /// tools' is `math.random() * x`, `math.random()` in `[0, 1)`: `fl((1 -
    /// 2^-53) x) < x` for every finite `x > 0`.
    fn rnd_top(x: Self) -> Option<Self> {
        Self::lt(Self::from_i16(0), x).then(|| Self::below(x)).flatten()
    }
    /// A 16.16 constant (raw), exactly (every one is a double).
    fn from_fixed_raw(raw: i32) -> Self;
    fn show(v: Self) -> String;
    /// A number as the console's `printh` prints it.
    fn printh(v: Self) -> Result<String>;
    /// A number's exact bits (the probes' `__hex`).
    fn hex(v: Self) -> String;

    /// The unknown number: every value (an operation on it stays unknown).
    fn unknown() -> Interval<Self>;
    /// The part of `i` in its `k`-th floor (`k < i.floors()`).
    fn floor_fragment(i: Interval<Self>, k: u32) -> Interval<Self>;
    /// The part of `i` where `flr(x + 1/2)` takes its `k`-th value (`k <
    /// i.rounds()`): `__split_by_round`'s fragments, its cut points exact in
    /// the arithmetic.
    fn round_fragment(i: Interval<Self>, k: u32) -> Result<Interval<Self>>;

    // How the engine stores a number.
    /// The bits a code holds: 16.16's `u32` word, a double's `u64`.
    type Raw: Copy + Debug + PartialEq + Eq + PartialOrd + Ord + Hash + Default + Send + Sync + From<u32> + TryInto<u32> + Into<u64> + serde::Serialize + serde::de::DeserializeOwned + 'static;
    /// A number interval's dictionary word: its two raws, packed.
    type Word: Copy + Debug + PartialEq + Eq + Hash + Default + Send + Sync + 'static;
    /// The last byte of a tree file's magic (16.16: 0, doubles: `f`): a
    /// tree of one arithmetic is never read as the other's.
    const FILE_TAG: u8;
    fn raw(self) -> Self::Raw;
    /// `raw`'s inverse; `None` for bits no number of the arithmetic has.
    fn from_raw(r: Self::Raw) -> Option<Self>;
    fn word(lo: Self::Raw, hi: Self::Raw) -> Self::Word;
    /// A word folded to 64 bits (a hash table's slot, a fingerprint's
    /// input): 16.16's word itself.
    fn fold(w: Self::Word) -> u64;
    /// A raw's little-endian bytes onto `out` (a state's exact bytes).
    fn push_raw(r: Self::Raw, out: &mut Vec<u8>);
    /// The whole part, as the position cells read it (`floor`, 16.16's
    /// integer bits): `None` outside `i16`.
    fn whole_i16(self) -> Option<i16>;
    /// The value as an `f64`, exactly (16.16 and doubles both fit).
    fn to_f64(self) -> f64;
    /// A position's code part: the value less `whole` whole pixels (the cell
    /// holds those), exactly.
    fn less_whole(self, whole: i16) -> Self::Raw;
    /// `less_whole`'s inverse: the raw of a code part `r` plus `whole`
    /// whole pixels.
    fn plus_whole(r: Self::Raw, whole: i32) -> Self::Raw;
}

/// PICO-8's 16.16 fixed point: the real game.
pub type Fixed = Pico8Num;

/// The Lua doubles of UniversalClassicTas and Celia's float mode.
pub type Float = LuaF64;
