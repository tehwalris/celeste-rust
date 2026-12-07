//! THE REMAINDER MODEL of an arithmetic (plans/float.md "The remainder
//! model and the round fork"): the CIRCLE its remainders are points of
//! (`Rem::C`, `search::arcs`), THE DECODE of a frame's captures into an
//! edge's transfer (`decode`: one rule for both arithmetics), and a
//! transfer's bytes in the tree's table (`edges/xfer.bin`). The forward and
//! the storage are generic over it.

use celeste_core::arith::{Arithmetic, Interval};
use celeste_core::lua_f64::LuaF64;
use celeste_core::pico8_num::Pico8Num as P8;
use celeste_engine::runtime2::mix64;

use super::arcs::{self, first_in, Act, Circle, Doubles, Fixed16, Seg, Shift, Transfer};
use super::hull::{Hull, HullOf};

/// A CIRCLE'S STORED WORD (`Circle::W`: arena words, hull bounds; a
/// point or a count): 16.16's `u16`, the doubles' `u64`.
pub trait Word: Copy + Ord + std::hash::Hash + std::fmt::Debug + Default + Send + Sync + 'static {
    /// Its bytes on disk (little-endian).
    const BYTES: usize = std::mem::size_of::<Self>();
    /// A number (a point, or a count at most `SIZE` or `MAX_SEGS`) as a
    /// word, and back.
    fn of(v: u64) -> Self;
    fn get(self) -> u64;
    fn put(self, out: &mut Vec<u8>) {
        out.extend_from_slice(&self.get().to_le_bytes()[..Self::BYTES]);
    }
    fn read(b: &[u8]) -> Self {
        let mut w = [0; 8];
        w[..Self::BYTES].copy_from_slice(&b[..Self::BYTES]);
        Self::of(u64::from_le_bytes(w))
    }
    /// A hull's four words packed (low first), back, and their hash
    /// (fingerprints, the push cache's slot).
    type Four: Copy + Eq + Default + Send + Sync;
    fn four(w: [Self; 4]) -> Self::Four;
    fn of_four(f: Self::Four) -> [Self; 4];
    fn hash4(f: Self::Four) -> u64;
}

impl Word for u16 {
    #[inline]
    fn of(v: u64) -> u16 {
        v as u16
    }
    #[inline]
    fn get(self) -> u64 {
        self as u64
    }
    type Four = u64;
    #[inline]
    fn four(w: [u16; 4]) -> u64 {
        w[0] as u64 | (w[1] as u64) << 16 | (w[2] as u64) << 32 | (w[3] as u64) << 48
    }
    #[inline]
    fn of_four(f: u64) -> [u16; 4] {
        [f as u16, (f >> 16) as u16, (f >> 32) as u16, (f >> 48) as u16]
    }
    #[inline]
    fn hash4(f: u64) -> u64 {
        f
    }
}

impl Word for u64 {
    #[inline]
    fn of(v: u64) -> u64 {
        v
    }
    #[inline]
    fn get(self) -> u64 {
        self
    }
    type Four = [u64; 4];
    #[inline]
    fn four(w: [u64; 4]) -> [u64; 4] {
        w
    }
    #[inline]
    fn of_four(f: [u64; 4]) -> [u64; 4] {
        f
    }
    #[inline]
    fn hash4(w: [u64; 4]) -> u64 {
        mix64(mix64(w[0] ^ w[1].rotate_left(32)) ^ w[2] ^ w[3].rotate_left(32))
    }
}

/// One axis of what a frame did to the player's remainder, captured at its
/// split (kernels and reference engine): whether this path took it, its
/// argument `pre` and fragment `frag` (16.16: the floor split of `rem + ox +
/// 1/2`; doubles: the round split of `rem + ox`), the speed APPLIED `ox`
/// (not always the stored one), the remainder at the frame's end `fin`
/// before the boundary widening (`None`: no player).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Capture<N> {
    pub(crate) took: bool,
    pub(crate) pre: (N, N),
    pub(crate) frag: (N, N),
    pub(crate) ox: (N, N),
    pub(crate) fin: Option<(N, N)>,
}

pub trait Rem: Arithmetic {
    /// The circle the remainders are points of (hulls, the arcs' sets).
    type C: Circle;
    /// Bytes a transfer takes in the tree's table; a pair, two.
    const AXIS_BYTES: usize;
    const PAIR_BYTES: usize = 2 * Self::AXIS_BYTES;

    /// A remainder as a point of the circle (`None`: not in `[-1/2, 1/2)`).
    fn rem_point(v: Self) -> Option<Point<Self>>;
    /// The remainder at point `p` (`rem_point`'s inverse).
    fn at_point(p: Point<Self>) -> Self;
    /// `r -> fl(fl(r + ox) - k)` (`move` after the round split), on a guard
    /// it maps into the circle.
    fn mono(ox: Self, k: i32) -> <Self::C as Circle>::Mono;
    /// Append `t`'s `AXIS_BYTES`; and back. FROZEN: the tree's format, and
    /// the edges' content hashes.
    fn encode(out: &mut Vec<u8>, t: &Transfer<Self::C>);
    fn decode(b: &[u8]) -> Transfer<Self::C>;

    /// Append `p`'s `PAIR_BYTES`; and back.
    fn encode_pair(out: &mut Vec<u8>, p: &Pair<Self>) {
        Self::encode(out, &p.0);
        Self::encode(out, &p.1);
    }
    fn decode_pair(b: &[u8]) -> Pair<Self> {
        (Self::decode(&b[..Self::AXIS_BYTES]), Self::decode(&b[Self::AXIS_BYTES..Self::PAIR_BYTES]))
    }
}

/// An edge's transfer, per axis (x, y): what one edge record's id refers to.
pub type Pair<N> = (Transfer<<N as Rem>::C>, Transfer<<N as Rem>::C>);

/// A point of `N`'s circle.
pub(crate) type Point<N> = <<N as Rem>::C as Circle>::P;

/// THE DECODE (plans/float.md "The remainder model and the round fork") of
/// one frame's captures, per axis its guard and action. `move` is
/// `r1 = fl(r + ox)`, `k = flr(fl(r1 + 1/2))`, `r' = fl(r1 - k)`, forked by
/// the round split of `r1` over the node's whole circle. ONE RULE for both
/// arithmetics, in their own operations only (`add`, `sub`, `flr`,
/// `round_fragment`): every comparison BY VALUE (`num_eq`, `le`, `lt`; `-0`
/// is `0`, as every read of a remainder has it), each operation in the
/// cart's operand order (`r + ox`, `r1 - k`). Per axis:
///
/// * No split (a freeze, the spawn): the whole circle; the identity with no
///   player at the end or `fin` the whole circle, `Const(fin)` with `fin` a
///   point (a player made this frame).
/// * A split of ONE point: the remainder was SET before the move (a
///   platform's carry blocked by a wall: `move_x` sets `rem.x = 0` without
///   reading it). Only `move` reads the input remainder, so every one takes
///   the edge: the whole circle, `Const(fin)` (no player at the end: the
///   identity); the point must be some remainder plus the speed.
/// * A split: `ox` a point, the split's argument exactly the circle shifted
///   by it, the fragment the WHOLE piece of one amount `k` (its round
///   fragment); the guard is the points `r` with `fl(r + ox)` in it (an
///   order-interval, `fl(r + ox)` monotone: found exactly by a search with
///   the operation itself, `first`); the action `Mono(ox, k)` where `fin` is its
///   image `fl(frag - k)` (or no player ends the frame, a death: every
///   transfer out of a player-less node has a whole guard, so its winning
///   set is all or nothing and any action into it is exact), `Const(fin)`
///   where `fin` is another point (a blocked step reset it).
///
/// 16.16's split is the floor fork of `r1 + 1/2` (`ROUND_BY_SHIFTED_FLOOR`),
/// its captures shifted back by 1/2 first (exact). Anything else is
/// REFUSED, FATAL in the forward: the record would be an unchecked claim
/// about the remainder.
pub(crate) fn decode<N: Rem>(x: &Capture<N>, y: &Capture<N>) -> Result<Pair<N>, String> {
    let axis = |c: &Capture<N>, name: &str| decode_axis(c).map_err(|e| format!("axis {name} ({c:?}): {e}"));
    Ok((axis(x, "x")?, axis(y, "y")?))
}

/// One axis of `decode`, or why it is refused (the capture's own values are
/// the message's: no formatting on the way).
pub(crate) fn decode_axis<N: Rem>(c: &Capture<N>) -> Result<Transfer<N::C>, &'static str> {
    let same = |a: (N, N), b: (N, N)| N::num_eq(a.0, b.0) && N::num_eq(a.1, b.1);
    let is_point = |v: (N, N)| N::num_eq(v.0, v.1);
    let whole = Seg { lo: N::C::narrow(0), hi: N::C::SIZE };
    let identity = Transfer { guard: whole, act: Act::Mono(N::mono(N::from_i16(0), 0)) };
    let konst = |guard, v: N| N::rem_point(v).map(|p| Transfer { guard, act: Act::Const(p) }).ok_or("a constant final remainder outside [-1/2, 1/2)");
    let (bottom, top) = (N::at_point(N::C::narrow(0)), N::at_point(N::C::prev(N::C::SIZE)));
    if !c.took {
        return match c.fin {
            None => Ok(identity),
            Some(f) if same(f, (bottom, top)) => Ok(identity),
            Some(f) if is_point(f) => konst(whole, f.0),
            Some(_) => Err("no player split, but the final remainder is neither the input circle nor a point"),
        };
    }
    if !is_point(c.ox) {
        return Err("the applied speed is not exact");
    }
    let ox = c.ox.0;
    let half = N::from_fixed_raw(1 << 15);
    let (pre, frag) = if N::ROUND_BY_SHIFTED_FLOOR {
        let back = |v: (N, N)| N::sub(v.0, half).zip(N::sub(v.1, half)).ok_or("the split's argument or fragment less 1/2 overflows");
        (back(c.pre)?, back(c.frag)?)
    } else {
        (c.pre, c.frag)
    };
    let shifted = N::add(bottom, ox).zip(N::add(top, ox)).ok_or("the remainders plus the speed overflow")?;
    if is_point(pre) {
        if is_point(shifted) {
            return Err("the speed maps every remainder to one point: a reset and a move cannot be told apart");
        }
        if !same(frag, pre) {
            return Err("the fragment is not the split's one-point argument");
        }
        let p = first::<N>(near(pre.0, ox), |p| N::le(pre.0, moved_at(p, ox)));
        if p == N::C::wide(N::C::SIZE) || !N::num_eq(moved_at(p, ox), pre.0) {
            return Err("the split's one-point argument is no remainder in [-1/2, 1/2) plus the speed");
        }
        return match c.fin {
            None => Ok(identity),
            Some(f) if is_point(f) => konst(whole, f.0),
            Some(_) => Err("the remainder was set before the move, but the final remainder is not a point"),
        };
    }
    if !same(pre, shifted) {
        return Err("the split's argument is not the remainders shifted by the speed (the remainder at the move was not [-1/2, 1/2))");
    }
    if !(N::le(pre.0, frag.0) && N::le(frag.0, frag.1) && N::le(frag.1, pre.1)) {
        return Err("the fragment is not inside the split's argument");
    }
    let round = |v: N| N::add(v, half).map(N::flr).ok_or("a fragment plus 1/2 overflows");
    let k = round(frag.0)?;
    if !N::num_eq(round(frag.1)?, k) {
        return Err("the fragment spans two amounts");
    }
    // The amount's index among the argument's: integers, exactly.
    let nth = N::to_f64(k) - N::to_f64(round(pre.0)?);
    let piece = N::round_fragment(Interval::new(pre.0, pre.1), nth as u32).map_err(|_| "the split's argument has no round fragment of the amount")?;
    if !same(frag, piece.ends()) {
        return Err("the fragment is not the whole piece of its amount (its round fragment)");
    }
    let lo = first::<N>(near(frag.0, ox), |p| N::le(frag.0, moved_at(p, ox)));
    let hi = first::<N>(near(frag.1, ox), |p| N::lt(frag.1, moved_at(p, ox)));
    if lo >= hi {
        return Err("no remainder lands in the fragment at the speed");
    }
    let guard = Seg { lo: N::C::narrow(lo), hi: N::C::narrow(hi) };
    let image = match (N::sub(frag.0, k), N::sub(frag.1, k)) {
        (Some(a), Some(b)) if N::rem_point(a).is_some() && N::rem_point(b).is_some() => (a, b),
        _ => return Err("the fragment's image is not in [-1/2, 1/2)"),
    };
    let kf = N::to_f64(k);
    if kf as i32 as f64 != kf {
        return Err("the amount is not an i32");
    }
    let mono = Transfer { guard, act: Act::Mono(N::mono(ox, kf as i32)) };
    match c.fin {
        None => Ok(mono),
        Some(f) if same(f, image) => Ok(mono),
        Some(f) if is_point(f) => konst(guard, f.0),
        Some(_) => Err("the final remainder is neither the fragment's image nor a point"),
    }
}

/// `fl(r + ox)` of the remainder `r` at point `p` (`p < SIZE`), where the
/// circle's ends move by `ox` without overflow (so every point between
/// them does: the addition is monotone).
#[inline]
fn moved_at<N: Rem>(p: u64, ox: N) -> N {
    N::add(N::at_point(N::C::narrow(p)), ox).expect("between the moved ends: no overflow")
}

/// Where `fl(r + ox)` reaches `v`, about: the point of `v - ox` (16.16:
/// exactly), else the circle's end it is past.
fn near<N: Rem>(v: N, ox: N) -> u64 {
    match N::sub(v, ox) {
        Some(r) => match N::rem_point(r) {
            Some(p) => N::C::wide(p),
            None if N::lt(r, N::from_i16(0)) => 0,
            None => N::C::wide(N::C::SIZE),
        },
        None => N::C::wide(N::C::SIZE) / 2,
    }
}

/// The first point of `N`'s circle (as a number) from which the monotone
/// `p` (false, then true) holds, `SIZE` where none does: from the estimate
/// `at`, galloping until it is bracketed, then bisecting. Exact whatever
/// the estimate (a monotone `p` has one first point), a few evaluations for
/// a close one (`near`'s: 16.16's is the point; a double's within ulps).
fn first<N: Rem>(at: u64, p: impl Fn(u64) -> bool) -> u64 {
    let size = N::C::wide(N::C::SIZE);
    let p = |x: u64| x >= size || p(x);
    // Every point below `lo` fails; `hi` holds.
    let (mut lo, mut hi, mut step) = (0, at.min(size), 1);
    if p(hi) {
        while hi > 0 {
            let x = hi.saturating_sub(step);
            if !p(x) {
                lo = x + 1;
                break;
            }
            hi = x;
            step *= 2;
        }
    } else {
        lo = hi + 1;
        loop {
            let x = (lo - 1 + step).min(size);
            if p(x) {
                hi = x;
                break;
            }
            lo = x + 1;
            step *= 2;
        }
    }
    first_in(lo, hi, p)
}

/// The start's remainder point: the room's load has no player yet, so any
/// point stands for it - the point of 0.
pub(crate) fn start_point<N: Rem>() -> (Point<N>, Point<N>) {
    let p = N::rem_point(N::from_i16(0)).expect("0 is a remainder");
    (p, p)
}

/// The start's hull: its exact remainder (`start_point`).
pub(crate) fn start_hull<N: Rem>() -> HullOf<N> {
    #[cfg(test)]
    if super::hull::WIDEN.load(std::sync::atomic::Ordering::Relaxed) {
        return Hull::full();
    }
    let (x, y) = start_point::<N>();
    Hull::point(x, y)
}

/// Does hull `h` hold the remainder `(x, y)`?
pub(crate) fn holds<N: Rem>(h: &HullOf<N>, x: N, y: N) -> bool {
    N::rem_point(x).zip(N::rem_point(y)).is_some_and(|(x, y)| h.contains(x, y))
}

/// Does an edge of transfer `t` take the remainder `from` and end at `to`
/// (`None`: no player at the frame's end; any action)?
pub(crate) fn maps<N: Rem>(t: &Pair<N>, from: (N, N), to: Option<(N, N)>) -> bool {
    let axis = |a: &Transfer<N::C>, f: N, to: Option<N>| N::rem_point(f).and_then(|f| a.at(f)).is_some_and(|q| to.is_none_or(|t| N::rem_point(t) == Some(q)));
    axis(&t.0, from.0, to.map(|t| t.0)) && axis(&t.1, from.1, to.map(|t| t.1))
}

impl Rem for P8 {
    type C = Fixed16;
    /// The guard's `lo`, `hi` (u32), the action's tag (u8) and value (i32).
    const AXIS_BYTES: usize = 13;

    fn rem_point(v: P8) -> Option<u32> {
        let r = v.as_raw_u32() as i32;
        (-32768..32768).contains(&r).then(|| arcs::point(r))
    }
    fn at_point(p: u32) -> P8 {
        P8::from_raw(p as i32 - 32768)
    }
    fn mono(ox: P8, k: i32) -> i32 {
        (ox.as_raw_u32() as i32 as i64 - ((k as i64) << 16)) as i32
    }
    fn encode(out: &mut Vec<u8>, t: &Transfer<Fixed16>) {
        let (tag, val, _) = t.key();
        out.extend_from_slice(&t.guard.lo.to_le_bytes());
        out.extend_from_slice(&t.guard.hi.to_le_bytes());
        out.push(tag);
        out.extend_from_slice(&(val as i32).to_le_bytes());
    }
    fn decode(b: &[u8]) -> Transfer<Fixed16> {
        let u32_at = |o: usize| u32::from_le_bytes(b[o..o + 4].try_into().expect("4 bytes"));
        Transfer::of_key(Seg { lo: u32_at(0), hi: u32_at(4) }, (b[8], u32_at(9) as u64, 0))
    }
}

impl Rem for LuaF64 {
    type C = Doubles;
    /// The guard's `lo`, `hi`, the action's value (u64), tag (u8) and `k` (i32).
    const AXIS_BYTES: usize = 29;

    fn rem_point(v: LuaF64) -> Option<u64> {
        arcs::index(v.value())
    }
    fn at_point(p: u64) -> LuaF64 {
        LuaF64::new(arcs::value(p)).expect("a remainder is finite")
    }
    fn mono(ox: LuaF64, k: i32) -> Shift {
        Shift { ox: ox.to_bits(), k }
    }
    fn encode(out: &mut Vec<u8>, t: &Transfer<Doubles>) {
        let (tag, a, k) = t.key();
        for w in [t.guard.lo, t.guard.hi, a] {
            out.extend_from_slice(&w.to_le_bytes());
        }
        out.push(tag);
        out.extend_from_slice(&k.to_le_bytes());
    }
    fn decode(b: &[u8]) -> Transfer<Doubles> {
        let u64_at = |o: usize| u64::from_le_bytes(b[o..o + 8].try_into().expect("8 bytes"));
        Transfer::of_key(Seg { lo: u64_at(0), hi: u64_at(8) }, (b[24], u64_at(16), i32::from_le_bytes(b[25..29].try_into().expect("4 bytes"))))
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::search::arcs::{POINTS, ZERO};

    pub(crate) fn lcg(s: &mut u64) -> u64 {
        crate::testutil::lcg(s) >> 1
    }

    /// A point of the circle as a number, often near its ends or its middle.
    pub(crate) fn near_point<C: Circle>(s: &mut u64) -> u64 {
        let size = C::wide(C::SIZE);
        match lcg(s) % 5 {
            0 => lcg(s) % 64,
            1 => size - 1 - lcg(s) % 64,
            2 => size / 2 - 32 + lcg(s) % 64,
            _ => lcg(s) % size,
        }
    }

    /// An arithmetic's speeds for the decoder suites: corner cases and random.
    pub(crate) trait Speeds: Rem {
        fn speeds() -> Vec<Self>;
    }

    impl Speeds for P8 {
        /// Raw: whole pixels and their neighbours, a point piece (`65537`:
        /// the upper piece is the one point `1/2 - 2^-16`), random in [-9, 9] px.
        fn speeds() -> Vec<P8> {
            let mut s = 5u64;
            let mut v = vec![0i32, 1, -1, 39322, 65535, 65536, 65537, -39322, -65536 * 3 + 7, 32768, -32768, 2 * 65536, -5 * 65536 + 13107];
            v.extend((0..40).map(|_| (lcg(&mut s) % (18 * 65536 + 1)) as i32 - 9 * 65536));
            v.into_iter().map(P8::from_raw).collect()
        }
    }

    impl Speeds for LuaF64 {
        /// Whole and half pixels and their neighbours (the top sliver), the
        /// zeros, random.
        fn speeds() -> Vec<LuaF64> {
            let mut s = 99u64;
            let mut v = vec![0.0, -0.0, 0.6, -0.6, 0.35, 2.9999999999999996, -5.0 + 1e-15, 0.1 + 0.2, 3.0000000000000004];
            for i in -5..=5 {
                let w = i as f64;
                v.extend([w, w.next_up(), w.next_down(), w + 0.5, (w + 0.5).next_down()]);
            }
            v.extend((0..40).map(|_| (lcg(&mut s) % 1_000_000) as f64 / 99_991.0 - 5.0));
            v.into_iter().map(|v| LuaF64::new(v).unwrap()).collect()
        }
    }

    fn half<N: Rem>() -> N {
        N::from_fixed_raw(1 << 15)
    }

    /// The whole circle's ends as remainders.
    fn ends<N: Rem>() -> (N, N) {
        (N::at_point(N::C::narrow(0)), N::at_point(N::C::prev(N::C::SIZE)))
    }

    fn whole<N: Rem>(act: Act<N::C>) -> Transfer<N::C> {
        Transfer { guard: Seg { lo: N::C::narrow(0), hi: N::C::SIZE }, act }
    }

    fn at<N: Rem>(v: N) -> Act<N::C> {
        Act::Const(N::rem_point(v).unwrap())
    }

    /// What the tracer captures of a value of the round split's argument
    /// (16.16's split is the floor fork of `rem + ox + 1/2`).
    fn traced<N: Rem>(v: N) -> N {
        if N::ROUND_BY_SHIFTED_FLOOR {
            N::add(v, half::<N>()).unwrap()
        } else {
            v
        }
    }

    /// The captures the tracer makes of `move` at speed `ox` over the whole
    /// circle: per fragment of its split, `fin` the fragment's image; and the
    /// fragment.
    fn captures<N: Rem>(ox: N) -> Vec<(Capture<N>, (N, N))> {
        let (bottom, top) = ends::<N>();
        let pre = Interval::new(N::add(bottom, ox).unwrap(), N::add(top, ox).unwrap());
        let t = |v: (N, N)| (traced(v.0), traced(v.1));
        (0..N::rounds(pre).unwrap().unwrap())
            .map(|w| {
                let f = N::round_fragment(pre, w).unwrap().ends();
                let k = N::flr(N::add(f.0, half::<N>()).unwrap());
                (Capture { took: true, pre: t(pre.ends()), frag: t(f), ox: (ox, ox), fin: Some((N::sub(f.0, k).unwrap(), N::sub(f.1, k).unwrap())) }, f)
            })
            .collect()
    }

    /// The decoder's pieces at every speed of `N`'s corpus, and a constant.
    pub(crate) fn transfers<N: Speeds>() -> Vec<Transfer<N::C>> {
        let pieces = N::speeds().into_iter().flat_map(captures).map(|(c, _)| decode_axis(&c).unwrap());
        pieces.chain([whole::<N>(at(N::from_i16(0)))]).collect()
    }

    /// `first` finds a monotone predicate's first point (or the circle's
    /// size) from any estimate, near it or not.
    fn first_from_any_estimate<N: Rem>() {
        let size = N::C::wide(N::C::SIZE);
        let mut s = 7u64;
        for _ in 0..2000 {
            let t = near_point::<N::C>(&mut s) + lcg(&mut s) % 2;
            for at in [0, size, t.saturating_sub(1), t, (t + 1).min(size), t.saturating_sub(1000), near_point::<N::C>(&mut s)] {
                assert_eq!(first::<N>(at, |x| x >= t), t, "the first of {t} from {at}");
            }
        }
    }

    #[test]
    fn first_is_exact_from_any_estimate() {
        first_from_any_estimate::<P8>();
        first_from_any_estimate::<LuaF64>();
    }

    /// THE DECODE AGAINST THE CART: at every speed the pieces partition the
    /// circle, and at every probe of a piece (its ends, its middle, random
    /// points) the cart's `move` lands in the fragment and ends where the
    /// action says; just outside it does not land there. With a collision's
    /// final remainder instead, the same guard, the constant. Every transfer
    /// comes back from its bytes.
    fn pieces_partition_the_circle_and_act_as_the_cart<N: Speeds>() {
        let size = N::C::wide(N::C::SIZE);
        let zero = N::from_i16(0);
        let mut s = 17u64;
        for ox in N::speeds() {
            let mut end = 0u64;
            for (c, frag) in captures(ox) {
                let t = decode_axis(&c).unwrap_or_else(|e| panic!("ox {ox:?}: {e}"));
                assert!(matches!(t.act, Act::Mono(_)), "ox {ox:?}: {t:?}");
                let mut b = Vec::new();
                N::encode(&mut b, &t);
                assert_eq!((b.len(), N::decode(&b)), (N::AXIS_BYTES, t));
                let (lo, hi) = (N::C::wide(t.guard.lo), N::C::wide(t.guard.hi));
                assert_eq!(lo, end, "ox {ox:?}: the pieces are contiguous");
                end = hi;
                let moved = |p: u64| N::add(N::at_point(N::C::narrow(p)), ox).unwrap();
                let inside = |v: N| N::le(frag.0, v) && N::le(v, frag.1);
                let mut probes = vec![lo, hi - 1, lo + (hi - lo) / 2];
                probes.extend((0..8).map(|_| lo + lcg(&mut s) % (hi - lo)));
                for p in probes {
                    let r1 = moved(p);
                    assert!(inside(r1), "ox {ox:?}: point {p} is in the guard, but {r1:?} not in the fragment {frag:?}");
                    let k = N::flr(N::add(r1, half::<N>()).unwrap());
                    assert_eq!(t.at(N::C::narrow(p)), N::rem_point(N::sub(r1, k).unwrap()), "ox {ox:?}: point {p}");
                }
                for p in [lo.wrapping_sub(1), hi].into_iter().filter(|&p| p < size) {
                    assert!(!inside(moved(p)), "ox {ox:?}: point {p} outside the guard lands in the fragment");
                }
                if !c.fin.is_some_and(|f| N::num_eq(f.0, zero) && N::num_eq(f.1, zero)) {
                    assert_eq!(decode_axis(&Capture { fin: Some((zero, zero)), ..c }), Ok(Transfer { act: at(zero), ..t }), "ox {ox:?}: a collision");
                }
            }
            assert_eq!(end, size, "ox {ox:?}: the pieces cover the circle");
        }
    }

    #[test]
    fn the_pieces_partition_the_circle_and_act_as_the_cart() {
        pieces_partition_the_circle_and_act_as_the_cart::<P8>();
        pieces_partition_the_circle_and_act_as_the_cart::<LuaF64>();
    }

    /// No split (a freeze, the spawn): the whole circle, the identity, a new
    /// player's constant, or refused; a remainder set before the move: the
    /// whole circle to the constant it ends at, or refused.
    fn no_split_and_set_before_the_move<N: Rem>() {
        let raw = N::from_fixed_raw;
        let identity = whole::<N>(Act::Mono(N::mono(raw(0), 0)));
        let none = Capture { took: false, pre: (raw(0), raw(0)), frag: (raw(0), raw(0)), ox: (raw(0), raw(0)), fin: Some(ends::<N>()) };
        assert_eq!(decode_axis(&none), Ok(identity));
        assert_eq!(decode_axis(&Capture { fin: None, ..none }), Ok(identity));
        assert_eq!(decode_axis(&Capture { fin: Some((raw(0), raw(0))), ..none }), Ok(whole::<N>(at(raw(0)))));
        assert!(decode_axis(&Capture { fin: Some((raw(0), raw(5))), ..none }).is_err());
        // A platform's carry blocked by a wall set the remainder to 0 (and
        // the speed may move it after): the split's argument is the point
        // 0 plus the speed, every input remainder takes the edge.
        for ox in [raw(0), raw(13107), raw(-70000)] {
            let p = traced(N::add(raw(0), ox).unwrap());
            let set = Capture { took: true, pre: (p, p), frag: (p, p), ox: (ox, ox), fin: Some((raw(0), raw(0))) };
            assert_eq!(decode_axis(&set), Ok(whole::<N>(at(raw(0)))), "ox {ox:?}");
            assert_eq!(decode_axis(&Capture { fin: Some((raw(13107), raw(13107))), ..set }), Ok(whole::<N>(at(raw(13107)))));
            // A death after it: the whole circle, into the dummy coordinate.
            assert_eq!(decode_axis(&Capture { fin: None, ..set }), Ok(identity));
            // A fragment off the point, a final remainder not a point, a
            // point no remainder plus the speed is.
            assert!(decode_axis(&Capture { frag: (N::below(p).unwrap(), p), ..set }).is_err());
            assert!(decode_axis(&Capture { fin: Some((raw(0), raw(9))), ..set }).is_err());
            let far = N::add(p, raw(2 << 16)).unwrap();
            assert!(decode_axis(&Capture { pre: (far, far), frag: (far, far), ..set }).is_err(), "ox {ox:?}");
        }
    }

    #[test]
    fn no_split_and_a_remainder_set_before_the_move_are_the_whole_circle() {
        no_split_and_set_before_the_move::<P8>();
        no_split_and_set_before_the_move::<LuaF64>();
    }

    /// What the model does not cover is refused (FATAL in the forward).
    fn refusals<N: Rem>() {
        let raw = N::from_fixed_raw;
        let (c, _) = captures(raw(39322))[0];
        let bad = |c: Capture<N>| assert!(decode_axis(&c).is_err(), "{c:?}");
        // An inexact speed; a remainder at the move narrower than the circle.
        bad(Capture { ox: (c.ox.0, N::add(c.ox.0, raw(10)).unwrap()), ..c });
        bad(Capture { pre: (c.pre.0, N::sub(c.pre.1, raw(100)).unwrap()), ..c });
        // A fragment over two amounts, cut short (not its amount's whole
        // piece), or outside the argument.
        bad(Capture { frag: c.pre, fin: None, ..c });
        bad(Capture { frag: (c.frag.0, N::below(c.frag.1).unwrap()), fin: None, ..c });
        bad(Capture { frag: (N::below(c.pre.0).unwrap(), c.frag.1), fin: None, ..c });
        // A final remainder neither the image nor a point; a constant
        // outside [-1/2, 1/2).
        bad(Capture { fin: Some((raw(0), raw(16384))), ..c });
        bad(Capture { fin: Some((raw(49152), raw(49152))), ..c });
        // A death keeps the action.
        assert!(matches!(decode_axis(&Capture { fin: None, ..c }), Ok(Transfer { act: Act::Mono(_), .. })));
    }

    #[test]
    fn what_the_model_does_not_cover_is_refused() {
        refusals::<P8>();
        refusals::<LuaF64>();
    }

    /// The sliver at an integer speed: `fl(r - 2) = -3/2` for the top two
    /// doubles, a piece of its own onto `-1/2` that no 16.16 remainder
    /// takes. A point hull at the top reaches only the sliver; one below it,
    /// only the rest.
    #[test]
    fn an_integer_speed_has_the_top_sliver() {
        let pieces: Vec<Transfer<Doubles>> = captures(LuaF64::new(-2.0).unwrap()).iter().map(|(c, _)| decode_axis(c).unwrap()).collect();
        assert_eq!(pieces.len(), 2);
        assert_eq!(pieces[1].guard, Seg { lo: POINTS - 2, hi: POINTS });
        assert!(crate::search::arcs::value(POINTS - 2) > 32767.0 / 65536.0, "past 16.16's last remainder");
        assert_eq!(pieces[1].image(pieces[1].guard), Some(Seg { lo: 0, hi: 1 }));
        let identity = whole::<LuaF64>(Act::Mono(Shift { ox: 0, k: 0 }));
        let mut acc = crate::search::hull::HullAcc::default();
        assert!(!Hull::point(POINTS - 3, ZERO).push(&(pieces[1], identity), &mut acc));
        assert!(Hull::point(POINTS - 2, ZERO).push(&(pieces[1], identity), &mut acc));
        assert_eq!(acc.hull(), Some(Hull::point(0, ZERO)));
    }
}
