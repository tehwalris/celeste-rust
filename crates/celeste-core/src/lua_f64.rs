// Lua's numbers as the community's TAS tools run the cart: IEEE-754
// binary64, round to nearest even, as LuaJIT 2.1 computes them on x86-64
// (plans/float.md, "The semantics and their authority"). UniversalClassicTas
// and Celia's float mode both run the cart in LÖVE 11.5's LuaJIT; their
// `api.lua` maps the cart's builtins to these expressions, in this order:
//
//   flr = math.floor, abs = math.abs,
//   min(a, b) = a < b and a or b, max(a, b) = a > b and a or b,
//   sin(x) = -math.sin((x * math.pi) * 2)   (math.sin is the host libm's),
//   a % b = a - floor(a / b) * b            (LuaJIT's vm_mod, and the JIT's IR).
//
// LuaJIT's floating-point folds are bit-exact by design (`lj_opt_fold.c`:
// `x*2 -> x+x`, `x/2^k -> x*2^-k` only for an exact reciprocal, no `x+0`, no
// reassociation) and its x86 backend emits no FMA, so the interpreter and the
// JIT agree on every value, and this file computes each operation once, in
// the cart's order, with no contraction (Rust never fuses `a * b + c`).
//
// MATCH EXACTLY OR RAISE: a non-finite result (an overflow, a division by
// zero, NaN) has no counterpart we model: the checked operations return
// `None` and the callers raise.
//
// `sin` is the one operation that is not basic IEEE: it calls this machine's
// glibc `sin`, the symbol LuaJIT calls in the tools (the LÖVE AppImage links
// the system libm). Bit-exactness is relative to that libm.

use crate::arith::{round_of, Arithmetic, Interval};
use anyhow::{bail, Result};
use std::cmp::Ordering;
use std::fmt;
use std::hash::{Hash, Hasher};

/// A Lua number of the float tools: a FINITE `f64`. Equality and hashing are
/// BIT identity (`-0.0` and `0.0` are different values to a key or a dedup,
/// as their bits differ); the game's comparisons are `Arithmetic`'s `lt`, `le`, `num_eq`.
#[derive(Clone, Copy, Default)]
pub struct LuaF64(f64);

impl PartialEq for LuaF64 {
    fn eq(&self, other: &Self) -> bool {
        self.0.to_bits() == other.0.to_bits()
    }
}

impl Eq for LuaF64 {}

impl Hash for LuaF64 {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.to_bits().hash(state);
    }
}

/// Stored as its bits (a block's skeleton, a frame file); a non-finite
/// double is refused on reading.
impl serde::Serialize for LuaF64 {
    fn serialize<S: serde::Serializer>(&self, s: S) -> std::result::Result<S::Ok, S::Error> {
        s.serialize_u64(self.0.to_bits())
    }
}

impl<'de> serde::Deserialize<'de> for LuaF64 {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> std::result::Result<Self, D::Error> {
        let bits = <u64 as serde::Deserialize>::deserialize(d)?;
        LuaF64::new(f64::from_bits(bits)).ok_or_else(|| serde::de::Error::custom(format!("{bits:#018x} is not a finite double")))
    }
}

impl fmt::Debug for LuaF64 {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "LuaF64({:?} = {:#018x})", self.0, self.0.to_bits())
    }
}

/// `sin(x)`: glibc's. `black_box`: the argument is a run-time value, never
/// folded by the compiler with another libm.
fn host_sin(x: f64) -> f64 {
    // SAFETY: `sin` reads only its argument.
    unsafe { libm_sin(std::hint::black_box(x)) }
}

#[link(name = "m")]
extern "C" {
    /// The C library's `sin`: on this machine glibc's, as LuaJIT's
    /// `math.sin` calls it (`vm_x64.dasc`: `math_extern sin`).
    #[link_name = "sin"]
    fn libm_sin(x: f64) -> f64;
}

impl LuaF64 {
    /// A finite double; `None` for an infinity or NaN.
    pub fn new(v: f64) -> Option<Self> {
        v.is_finite().then_some(Self(v))
    }

    pub const fn value(self) -> f64 {
        self.0
    }

    pub const fn to_bits(self) -> u64 {
        self.0.to_bits()
    }
}

/// The first double `c` with `flr(fl(c + 1/2)) >= t`: the candidate `t - 1/2`,
/// moved to its neighbours by the operation itself (one step at most for the
/// cart's values: `0.5 - 2^-54` rounds up to 1, so the cut below 1 is there,
/// not at 0.5). More than four steps raise.
fn round_cut(t: f64) -> Result<f64> {
    let mut c = t - 0.5;
    for _ in 0..4 {
        if round_of(c) < t {
            c = c.next_up();
        } else if round_of(c.next_down()) >= t {
            c = c.next_down();
        } else {
            return Ok(c);
        }
    }
    bail!("the round split's cut for {t} does not settle near {}", t - 0.5)
}

impl Arithmetic for LuaF64 {
    type Lit = u64;
    const NAME: &'static str = "float";
    const RANGE_NOTE: &'static str = "the finite doubles (an infinity or NaN; a non-finite result is an error)";
    const ROUND_BY_SHIFTED_FLOOR: bool = false;

    fn from_i16(v: i16) -> Self {
        Self(v as f64)
    }
    fn lit(v: Self) -> u64 {
        v.to_bits()
    }
    /// A graph literal is a finite double (`lit` made it).
    fn from_lit(l: u64) -> Self {
        Self::new(f64::from_bits(l)).expect("a graph literal is a finite double")
    }
    /// `-0.0` is 0.
    fn as_i16(v: Self) -> Option<i16> {
        (v.0 == v.0.floor() && (i16::MIN as f64..=i16::MAX as f64).contains(&v.0)).then(|| v.0 as i16)
    }
    /// As LuaJIT reads it (`lj_strscan`: correctly rounded): decimal digits
    /// with at most one point (`.75`, `0.70710678118`, `30`). Rust's
    /// `str::parse::<f64>` is correctly rounded too, so the two agree on every
    /// such literal; anything else (an exponent, hex, `inf`) is refused rather
    /// than guessed.
    fn parse_literal(text: &str) -> Result<Self> {
        let s = text.trim();
        let (int, frac) = s.split_once('.').unwrap_or((s, ""));
        if (int.is_empty() && frac.is_empty()) || !int.bytes().chain(frac.bytes()).all(|b| b.is_ascii_digit()) {
            bail!("{text:?} is not a decimal literal (the float arithmetic reads digits with at most one point)");
        }
        Self::new(s.parse()?).ok_or_else(|| anyhow::anyhow!("the literal {text:?} is not a finite double"))
    }

    // One IEEE operation each, then `new` refuses a result that is not finite.
    fn add(a: Self, b: Self) -> Option<Self> {
        Self::new(a.0 + b.0)
    }
    fn sub(a: Self, b: Self) -> Option<Self> {
        Self::new(a.0 - b.0)
    }
    fn mul(a: Self, b: Self) -> Option<Self> {
        Self::new(a.0 * b.0)
    }
    /// A zero divisor's is an infinity or NaN.
    fn div(a: Self, b: Self) -> Option<Self> {
        Self::new(a.0 / b.0)
    }
    /// As LuaJIT computes it: `a - floor(a / b) * b`, three IEEE operations in
    /// that order (`vm_mod`; for `|a / b| >= 2^52` the quotient is already
    /// integral and `floor` is the identity, the same value).
    fn rem(a: Self, b: Self) -> Option<Self> {
        let q = Self::div(a, b)?;
        Self::sub(a, Self::mul(Self::flr(q), b)?)
    }
    /// Exact (`-0.0` for `0.0`).
    fn neg(a: Self) -> Option<Self> {
        Some(Self(-a.0))
    }
    /// `math.abs`: exact.
    fn abs(a: Self) -> Option<Self> {
        Some(Self(a.0.abs()))
    }
    /// `math.floor`: exact.
    fn flr(a: Self) -> Self {
        Self(a.0.floor())
    }
    /// The tools' `sin(x)`: `-math.sin((x * math.pi) * 2)`, the product left to
    /// right as Lua evaluates it, then glibc's `sin`, then the negation.
    /// `math.pi` is the double nearest pi. `None` only for a non-finite
    /// product.
    fn sin(a: Self) -> Option<Self> {
        let turns = Self::new(a.0 * std::f64::consts::PI)?;
        let radians = Self::new(turns.0 * 2.0)?;
        Self::new(-host_sin(radians.0))
    }
    /// The tools' `min(a, b)`: `a` if `a < b`, else `b` (on equal values,
    /// `-0.0` and `0.0` included, the SECOND argument).
    fn min(a: Self, b: Self) -> Self {
        if a.0 < b.0 {
            a
        } else {
            b
        }
    }
    /// The tools' `max(a, b)`: `a` if `a > b`, else `b`.
    fn max(a: Self, b: Self) -> Self {
        if a.0 > b.0 {
            a
        } else {
            b
        }
    }
    /// IEEE `<` (finite values: a total preorder, `-0.0 == 0.0`).
    fn lt(a: Self, b: Self) -> bool {
        a.0 < b.0
    }
    fn le(a: Self, b: Self) -> bool {
        a.0 <= b.0
    }
    /// Lua's `==`: IEEE equality (`-0.0 == 0.0`).
    fn num_eq(a: Self, b: Self) -> bool {
        a.0 == b.0
    }
    fn total_cmp(a: &Self, b: &Self) -> Ordering {
        a.0.total_cmp(&b.0)
    }
    fn below(x: Self) -> Option<Self> {
        Self::new(x.0.next_down())
    }
    fn from_fixed_raw(raw: i32) -> Self {
        Self(raw as f64 / 65536.0)
    }
    /// Shortest round-trip.
    fn show(v: Self) -> String {
        format!("{:?}", v.0)
    }
    /// LuaJIT's `tostring` (`%.14g`) is not modelled: nothing the float
    /// tools run prints a number the search reads.
    fn printh(v: Self) -> Result<String> {
        bail!("printh of the double {}: LuaJIT's %.14g is not modelled", Self::show(v))
    }
    fn hex(v: Self) -> String {
        format!("{:#018x}", v.to_bits())
    }

    /// Every finite double.
    fn unknown() -> Interval<Self> {
        Interval { lo: Self(-f64::MAX), hi: Self(f64::MAX) }
    }
    /// `[max(lo, b), min(hi, pred(b + 1))]`, `b = floor(lo) + k` (integers:
    /// exact).
    fn floor_fragment(i: Interval<Self>, k: u32) -> Interval<Self> {
        let b = i.lo.0.floor() + k as f64;
        Interval { lo: Self::max(i.lo, Self(b)), hi: Self::min(i.hi, Self((b + 1.0).next_down())) }
    }
    /// Between the exact cut points of the value and the next (unchecked: past
    /// the last value it is inverted, as the kernels' unreached fragment).
    fn round_fragment(i: Interval<Self>, k: u32) -> Result<Interval<Self>> {
        let t = round_of(i.lo.0) + k as f64;
        let (lo, hi) = (round_cut(t)?, round_cut(t + 1.0)?.next_down());
        Ok(Interval { lo: Self::max(i.lo, Self(lo)), hi: Self::min(i.hi, Self(hi)) })
    }

    type Raw = u64;
    type Word = u128;
    const FILE_TAG: u8 = b'f';
    fn raw(self) -> u64 {
        self.to_bits()
    }
    fn from_raw(r: u64) -> Option<Self> {
        Self::new(f64::from_bits(r))
    }
    fn word(lo: u64, hi: u64) -> u128 {
        (lo as u128) << 64 | hi as u128
    }
    fn fold(w: u128) -> u64 {
        // Two words: the high one odd-multiplied, so (a, b) and (b, a) differ.
        ((w >> 64) as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15) ^ w as u64
    }
    fn push_raw(r: u64, out: &mut Vec<u8>) {
        out.extend_from_slice(&r.to_le_bytes());
    }
    fn whole_i16(self) -> Option<i16> {
        let w = self.0.floor();
        (i16::MIN as f64..=i16::MAX as f64).contains(&w).then(|| w as i16)
    }
    fn to_f64(self) -> f64 {
        self.0
    }
    fn less_whole(self, whole: i16) -> u64 {
        // Exact: an integer at most the value taken off it keeps every bit
        // of its fraction.
        (self.0 - whole as f64).to_bits()
    }
    fn plus_whole(r: u64, whole: i32) -> u64 {
        // Exact: the sum is the value `less_whole` took it from.
        (f64::from_bits(r) + whole as f64).to_bits()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn n(v: f64) -> LuaF64 {
        LuaF64::new(v).unwrap()
    }

    /// Literals are correctly rounded, as LuaJIT's scanner reads them: the
    /// cart's constants, against their known nearest doubles.
    #[test]
    fn literals_are_the_nearest_double() {
        for (text, bits) in [
            ("0.6", 0x3fe3_3333_3333_3333u64),
            (".75", 0x3fe8_0000_0000_0000),
            ("0.70710678118", 0.70710678118f64.to_bits()),
            ("0.21", 0x3fca_e147_ae14_7ae1),
            ("0.05", 0x3fa9_9999_9999_999a),
            ("30", 0x403e_0000_0000_0000),
        ] {
            assert_eq!(LuaF64::parse_literal(text).unwrap().to_bits(), bits, "{text}");
        }
        for bad in ["", ".", "1e5", "0x10", "inf", "nan", "-1", "1.2.3"] {
            assert!(LuaF64::parse_literal(bad).is_err(), "{bad:?} refused");
        }
    }

    /// `%` is three IEEE operations in Lua's order, and refuses a zero
    /// divisor; on the cart's integers it is the usual remainder.
    #[test]
    fn rem_is_lua_floor_mod() {
        assert_eq!(LuaF64::rem(n(7.0), n(3.0)), Some(n(1.0)));
        assert_eq!(LuaF64::rem(n(-7.0), n(3.0)), Some(n(2.0)));
        assert_eq!(LuaF64::rem(n(7.0), n(-3.0)), Some(n(-2.0)));
        assert_eq!(LuaF64::rem(n(5.5), n(8.0)), Some(n(5.5)));
        let (a, b) = (0.1f64, 0.03f64);
        assert_eq!(LuaF64::rem(n(a), n(b)).unwrap().to_bits(), (a - (a / b).floor() * b).to_bits());
        assert_eq!(LuaF64::rem(n(1.0), n(0.0)), None);
    }

    /// `min`/`max` return the second argument on equal values: `-0.0` and
    /// `0.0` show which.
    #[test]
    fn min_max_take_the_second_on_ties() {
        let (pz, nz) = (n(0.0), n(-0.0));
        assert_eq!(LuaF64::min(pz, nz).to_bits(), nz.to_bits());
        assert_eq!(LuaF64::min(nz, pz).to_bits(), pz.to_bits());
        assert_eq!(LuaF64::max(pz, nz).to_bits(), nz.to_bits());
        assert_eq!(LuaF64::min(n(1.0), n(2.0)), n(1.0));
        assert_eq!(LuaF64::max(n(1.0), n(2.0)), n(2.0));
    }

    /// `sin` is the tools' expression: negated, in turns, through libm.
    #[test]
    fn sin_is_negated_turns() {
        assert_eq!(LuaF64::sin(n(0.0)).unwrap().to_bits(), (-0.0f64).to_bits());
        assert_eq!(LuaF64::sin(n(0.25)), Some(n(-1.0)));
        assert_eq!(LuaF64::sin(n(0.75)), Some(n(1.0)));
        let x = 0.37f64;
        assert_eq!(LuaF64::sin(n(x)).unwrap().to_bits(), (-((x * std::f64::consts::PI) * 2.0).sin()).to_bits());
    }

    /// Non-finite results are refused, never carried.
    #[test]
    fn non_finite_results_raise() {
        let big = n(f64::MAX);
        assert_eq!(LuaF64::add(big, big), None);
        assert_eq!(LuaF64::mul(big, n(2.0)), None);
        assert_eq!(LuaF64::div(n(1.0), n(0.0)), None);
        assert_eq!(LuaF64::new(f64::NAN), None);
    }

    /// A product's or quotient's ends are its least and most corner in the
    /// TOTAL order, so a zero end has a definite sign: `[-1, 1] * [0, 0]`
    /// holds both zeros and is `[-0, 0]`, whatever `f64::min` would pick.
    #[test]
    fn corner_ends_are_deterministic_at_zero() {
        let i = |a: f64, b: f64| Interval::new(n(a), n(b));
        assert_eq!(i(-1.0, 1.0).mul(i(0.0, 0.0)), Some(i(-0.0, 0.0)));
        assert_eq!(i(0.0, 0.0).mul(i(-2.0, -1.0)), Some(i(-0.0, -0.0)));
        assert_eq!(i(-0.0, 0.0).div(i(2.0, 4.0)), Some(i(-0.0, 0.0)));
        // Points are the IEEE result itself.
        assert_eq!(i(-3.0, -3.0).mul(i(0.0, 0.0)), Some(i(-0.0, -0.0)));
    }

    /// An interval's `abs` of a point is the point's (`math.abs(-0)` is
    /// `0`), and a `-0` end becomes `0`.
    #[test]
    fn abs_of_a_point_is_math_abs() {
        let i = |a: f64, b: f64| Interval::new(n(a), n(b));
        for v in [-0.0, 0.0, -1.5, 2.25, -f64::MIN_POSITIVE / 4.0, f64::MIN_POSITIVE / 4.0] {
            assert_eq!(i(v, v).abs(), Some(i(v.abs(), v.abs())), "{v}");
        }
        assert_eq!(i(-0.0, 5.0).abs(), Some(i(0.0, 5.0)));
        assert_eq!(i(-3.0, -0.0).abs(), Some(i(0.0, 3.0)));
    }

    /// The round split's cuts are where `flr(x + 1/2)` really changes:
    /// `k - 1/2` but below 1, where `0.5 - 2^-54 + 0.5` rounds to 1.0 (a
    /// tie, to even); every fragment holds one value of it, and its ends'
    /// neighbours outside hold another.
    #[test]
    fn round_cuts_are_exact() {
        assert_eq!(round_cut(1.0).unwrap(), 0.5f64.next_down());
        assert_eq!(round_cut(0.0).unwrap(), -0.5);
        assert_eq!(round_cut(2.0).unwrap(), 1.5);
        assert_eq!(round_cut(-3.0).unwrap(), -3.5);
        let i = Interval::new(n(-0.5), n(0.5f64.next_down()));
        let k = i.rounds().unwrap();
        assert_eq!(k, 2, "0.5 - 2^-54 already rounds to 1");
        for j in 0..k {
            let f = LuaF64::round_fragment(i, j).unwrap();
            assert_eq!(round_of(f.lo.0), round_of(f.hi.0));
            if f.lo != i.lo {
                assert!(round_of(f.lo.0.next_down()) < round_of(f.lo.0));
            }
            if f.hi != i.hi {
                assert!(round_of(f.hi.0.next_up()) > round_of(f.hi.0));
            }
        }
    }

    /// The remainder `move` leaves stays in [-0.5, 0.5): random remainders
    /// and speeds, and every remainder within 64 doubles of the cuts.
    #[test]
    fn the_move_remainder_stays_in_range() {
        let step = |r: f64, ox: f64| {
            let r1 = r + ox;
            let k = (r1 + 0.5).floor();
            r1 - k
        };
        let mut x = 0x2545_f491_4f6c_dd1du64;
        let mut rnd = || {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            (x >> 11) as f64 / (1u64 << 53) as f64
        };
        let mut edges = vec![];
        for c in [-0.5f64, 0.5f64.next_down(), 0.0] {
            let mut v = c;
            for _ in 0..64 {
                edges.push(v);
                v = v.next_down();
            }
            let mut v = c;
            for _ in 0..64 {
                edges.push(v);
                v = v.next_up();
            }
        }
        for _ in 0..200_000 {
            let r = rnd() - 0.5;
            let ox = (rnd() - 0.5) * 16.0;
            let r2 = step(r, ox);
            assert!((-0.5..0.5).contains(&r2), "rem {r:e} + ox {ox:e} left {r2:e}");
        }
        for r in edges.into_iter().filter(|r| (-0.5..0.5).contains(r)) {
            for ox in [0.0, 0.6, -0.6, 1.0, -2.0, 0.21, 5.0, -3.5355339059327378] {
                let r2 = step(r, ox);
                assert!((-0.5..0.5).contains(&r2), "rem {r:e} + ox {ox:e} left {r2:e}");
            }
        }
    }

    #[test]
    fn as_i16_takes_integers_in_range() {
        assert_eq!(LuaF64::as_i16(n(-0.0)), Some(0));
        assert_eq!(LuaF64::as_i16(n(127.0)), Some(127));
        assert_eq!(LuaF64::as_i16(n(0.5)), None);
        assert_eq!(LuaF64::as_i16(n(40000.0)), None);
    }
}
