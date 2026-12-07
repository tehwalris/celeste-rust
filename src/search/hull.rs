//! A STATE'S REMAINDER HULL (plans/architecture.md "The forward: hulls and
//! storage"): the remainders a state has been reached with, over-
//! approximated by ONE ARC of the circle per axis, pushed along the recorded
//! edges (`Hull::push`) and grown to cover what a target is pushed
//! (`HullAcc`). Sound: every remainder a concrete path reaches a state with
//! is in its hull (the push of a superset is a superset of the push, the
//! hull of a union a superset of it). 8 B in 16.16, 32 B in doubles.
//!
//! THE MERGE IS ORDER-FREE: the pushes into a target come from region jobs
//! in any order, and "the smallest arc holding two arcs" is not associative
//! on a circle. So a target accumulates per axis two CHARTS (the circle cut
//! at its first point and at its middle, each a linear interval) merged by
//! min and max; the arc is the shorter chart's. That is the smallest arc
//! holding the union when the union fits in half the circle (its largest
//! gap, longer than half, holds a cut), and a superset otherwise.

use super::arcs::{clip, Circle, Seg, Transfer};
use super::rem::{Rem, Word};

/// The points of `C`: `0..size`.
#[inline]
fn size<C: Circle>() -> u64 {
    C::wide(C::SIZE)
}

/// A number below `size` as a stored word.
#[inline]
fn word<C: Circle>(v: u64) -> C::W {
    C::store(C::narrow(v))
}

#[inline]
fn num<C: Circle>(w: C::W) -> u64 {
    C::wide(C::load(w))
}

/// An ARC of the circle: `last + 1` points from `start`, wrapping past the
/// end (the whole circle starts at the first point).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, Default)]
#[repr(C)]
pub(crate) struct Arc<C: Circle> {
    pub(crate) start: C::W,
    pub(crate) last: C::W,
}

impl<C: Circle> Arc<C> {
    pub(crate) fn point(p: C::P) -> Self {
        debug_assert!(p < C::SIZE);
        Arc { start: C::store(p), last: word::<C>(0) }
    }

    pub(crate) fn full() -> Self {
        Arc { start: word::<C>(0), last: word::<C>(size::<C>() - 1) }
    }

    /// Its number of points.
    #[inline]
    pub(crate) fn len(self) -> u64 {
        num::<C>(self.last) + 1
    }

    #[inline]
    pub(crate) fn is_full(self) -> bool {
        self.len() == size::<C>()
    }

    #[inline]
    pub(crate) fn contains(self, p: C::P) -> bool {
        (C::wide(p) + size::<C>() - num::<C>(self.start)) % size::<C>() <= num::<C>(self.last)
    }

    /// Does it hold every point of segment `s`?
    #[cfg(test)]
    pub(crate) fn contains_seg(self, s: Seg<C::P>) -> bool {
        let at = |p: u64| (p + size::<C>() - num::<C>(self.start)) % size::<C>();
        let (lo, last) = (C::wide(s.lo), C::wide(s.hi) - 1);
        let (a, b) = (at(lo), at(last));
        a <= b && b <= num::<C>(self.last) && b - a == last - lo
    }

    /// The arc as segments of the circle (one, or two across the end).
    #[inline]
    pub(crate) fn segs(self, mut f: impl FnMut(Seg<C::P>)) {
        let (a, n, end) = (num::<C>(self.start), self.len(), size::<C>());
        let seg = |lo: u64, hi: u64| Seg { lo: C::narrow(lo), hi: C::narrow(hi) };
        if a + n <= end {
            f(seg(a, a + n));
        } else {
            f(seg(a, end));
            f(seg(0, a + n - end));
        }
    }
}

/// A state's HULL: one arc per axis, the box of its remainders. Never
/// empty. Its four words (`words`) PACKED (`Word::Four`): 16.16's in one,
/// so a hull is loaded and compared as one.
#[derive(Clone, Copy, PartialEq, Eq, Default)]
pub struct Hull<C: Circle>(<C::W as Word>::Four);

impl<C: Circle> std::fmt::Debug for Hull<C> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Hull").field("x", &self.x()).field("y", &self.y()).finish()
    }
}

pub(crate) type HullOf<N> = Hull<<N as Rem>::C>;

pub(crate) type AccOf<N> = HullAcc<<N as Rem>::C>;

impl<C: Circle> Hull<C> {
    /// Bytes a hull takes on disk (`to_bytes`).
    pub(crate) const BYTES: usize = 4 * <C::W as Word>::BYTES;

    #[inline]
    pub(crate) fn new(x: Arc<C>, y: Arc<C>) -> Self {
        Hull(<C::W as Word>::four([x.start, x.last, y.start, y.last]))
    }

    /// `x.start, x.last, y.start, y.last`.
    #[inline]
    fn words(&self) -> [C::W; 4] {
        <C::W as Word>::of_four(self.0)
    }

    #[inline]
    pub(crate) fn x(&self) -> Arc<C> {
        let [start, last, ..] = self.words();
        Arc { start, last }
    }

    #[inline]
    pub(crate) fn y(&self) -> Arc<C> {
        let [.., start, last] = self.words();
        Arc { start, last }
    }

    /// The point `(x, y)` (a start's exact remainder).
    pub(crate) fn point(x: C::P, y: C::P) -> Self {
        Hull::new(Arc::point(x), Arc::point(y))
    }

    pub(crate) fn full() -> Self {
        Hull::new(Arc::full(), Arc::full())
    }

    pub(crate) fn is_full(&self) -> bool {
        self.x().is_full() && self.y().is_full()
    }

    #[inline]
    pub(crate) fn contains(&self, x: C::P, y: C::P) -> bool {
        self.x().contains(x) && self.y().contains(y)
    }

    /// THE PUSH along an edge of transfer `t` into `acc`: per axis the arc's
    /// points inside the guard, moved by the action. Whether it pushed (not
    /// where either guard misses the arc: a box with an empty side is empty).
    #[inline]
    pub(crate) fn push(&self, t: &(Transfer<C>, Transfer<C>), acc: &mut HullAcc<C>) -> bool {
        let mut xs = [Seg::default(); 4];
        let nx = image(self.x(), &t.0, &mut xs);
        if nx == 0 {
            return false;
        }
        let mut ys = [Seg::default(); 4];
        let ny = image(self.y(), &t.1, &mut ys);
        if ny == 0 {
            return false;
        }
        for &s in &xs[..nx] {
            acc.add_seg(0, s);
        }
        for &s in &ys[..ny] {
            acc.add_seg(1, s);
        }
        true
    }

    /// THE PUSH of a GROWN hull (`was`, the hull it last pushed, inside it):
    /// `push`, only where the image grows past `was`'s, whose images were all
    /// pushed then (one dropped by level -1 or the ladder's filter is dropped
    /// at every later frame too). It grows when the box was empty and is not,
    /// or an axis not sent to a constant (its point either way) meets more of
    /// the guard.
    #[inline]
    pub(crate) fn push_grown(&self, was: &Hull<C>, t: &(Transfer<C>, Transfer<C>), acc: &mut HullAcc<C>) -> bool {
        let (nx, ny) = (meet(self.x(), &t.0), meet(self.y(), &t.1));
        if nx == 0 || ny == 0 {
            return false;
        }
        let (ox, oy) = (meet(was.x(), &t.0), meet(was.y(), &t.1));
        let grows = |a: &Transfer<C>, n: u64, o: u64| a.const_point().is_none() && n != o;
        if ox != 0 && oy != 0 && !grows(&t.0, nx, ox) && !grows(&t.1, ny, oy) {
            return false;
        }
        self.push(t, acc)
    }

    /// Its hash (`Word::hash4`: 16.16's is itself).
    #[inline]
    pub(crate) fn hash(&self) -> u64 {
        <C::W as Word>::hash4(self.0)
    }

    /// Append its `BYTES`: its words, little-endian.
    pub(crate) fn to_bytes(&self, out: &mut Vec<u8>) {
        for w in self.words() {
            w.put(out);
        }
    }

    pub(crate) fn from_bytes(b: &[u8]) -> Self {
        let w = |i: usize| <C::W as Word>::read(&b[i * <C::W as Word>::BYTES..]);
        Hull(<C::W as Word>::four([w(0), w(1), w(2), w(3)]))
    }
}

/// The points of arc `a` inside the guard of `t`.
#[inline]
fn meet<C: Circle>(a: Arc<C>, t: &Transfer<C>) -> u64 {
    let mut n = 0;
    a.segs(|s| {
        if let Some(c) = clip(s, t.guard) {
            n += C::wide(c.hi) - C::wide(c.lo);
        }
    });
    n
}

/// The image of arc `a` under `t` into `out`; its count (0: guard missed).
#[inline]
fn image<C: Circle>(a: Arc<C>, t: &Transfer<C>, out: &mut [Seg<C::P>; 4]) -> usize {
    let mut n = 0usize;
    a.segs(|s| {
        if let Some(i) = t.image(s) {
            out[n] = i;
            n += 1;
        }
    });
    n
}

/// A direct-mapped cache `(hull, the hull it last pushed, transfer id) ->
/// the push` (empty: nothing): sources share hulls and transfers, and a
/// push depends on nothing else.
pub(crate) struct PushCache<N: Rem> {
    slots: Vec<Slot<N::C>>,
}

#[derive(Clone)]
struct Slot<C: Circle> {
    hull: Hull<C>,
    was: Hull<C>,
    push: HullAcc<C>,
    x: u32,
}

/// Entries of a `PushCache` (a power of two).
const PUSH_CACHE: usize = 1 << 11;

impl<N: Rem> Default for PushCache<N> {
    fn default() -> Self {
        PushCache { slots: vec![Slot { hull: Hull::default(), was: Hull::default(), push: HullAcc::default(), x: u32::MAX }; PUSH_CACHE] }
    }
}

impl<N: Rem> PushCache<N> {
    /// The push of `hull` (`was`: its last pushed hull; itself for a hull
    /// pushed the first time) along transfer `x`, made by `f` on a miss.
    #[inline(always)]
    pub(crate) fn get(&mut self, hull: HullOf<N>, was: HullOf<N>, x: u32, f: impl FnOnce(&mut AccOf<N>)) -> &AccOf<N> {
        let k = (hull.hash() ^ was.hash().rotate_left(29) ^ (x as u64) << 45).wrapping_mul(0x9e37_79b9_7f4a_7c15) >> (64 - PUSH_CACHE.trailing_zeros());
        let e = &mut self.slots[k as usize];
        if e.hull != hull || e.was != was || e.x != x {
            *e = Slot { hull, was, push: HullAcc::default(), x };
            f(&mut e.push);
        }
        &e.push
    }
}

/// TESTS ONLY: every hull (and the start's) WIDENED to the whole circle: the
/// remainder-free forward, which the hull forward must stay inside
/// (`frame::tests`). Process-global: nextest runs each test in its process.
#[cfg(test)]
pub(crate) static WIDEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Chart `c`'s cut (the first point, the middle): `p`'s coordinate in it is
/// `(p - cut(c)) mod size`.
#[inline]
fn cut<C: Circle>(c: usize) -> u64 {
    c as u64 * (size::<C>() / 2)
}

/// A HULL BEING ACCUMULATED: per axis and chart (`axis * 2 + chart`) the
/// interval `[lo, hi]` of every point added (`lo > hi`: none).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct HullAcc<C: Circle> {
    lo: [C::W; 4],
    hi: [C::W; 4],
}

impl<C: Circle> Default for HullAcc<C> {
    /// Nothing added.
    fn default() -> Self {
        HullAcc { lo: [word::<C>(size::<C>() - 1); 4], hi: [word::<C>(0); 4] }
    }
}

impl<C: Circle> HullAcc<C> {
    /// Empty (on either axis: a box with an empty side is empty)?
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.lo[0] > self.hi[0] || self.lo[2] > self.hi[2]
    }

    /// Add segment `s` of axis `axis` (0: x, 1: y).
    #[inline]
    pub(crate) fn add_seg(&mut self, axis: usize, s: Seg<C::P>) {
        let n = size::<C>();
        let (lo, last) = (C::wide(s.lo), C::wide(s.hi) - 1);
        debug_assert!(lo <= last && last < n);
        for c in 0..2 {
            let a = (lo + n - cut::<C>(c)) % n;
            let b = (last + n - cut::<C>(c)) % n;
            let (lo, hi) = if a <= b { (a, b) } else { (0, n - 1) };
            let i = axis * 2 + c;
            self.lo[i] = self.lo[i].min(word::<C>(lo));
            self.hi[i] = self.hi[i].max(word::<C>(hi));
        }
    }

    /// Add every point of `h`.
    #[inline]
    pub(crate) fn add_hull(&mut self, h: &Hull<C>) {
        h.x().segs(|s| self.add_seg(0, s));
        h.y().segs(|s| self.add_seg(1, s));
    }

    /// Add everything `o` holds.
    #[inline]
    pub(crate) fn merge(&mut self, o: &HullAcc<C>) {
        for i in 0..4 {
            self.lo[i] = self.lo[i].min(o.lo[i]);
            self.hi[i] = self.hi[i].max(o.hi[i]);
        }
    }

    /// Per axis the shorter chart's arc (chart 0 on a tie); `None`: empty.
    pub(crate) fn hull(&self) -> Option<Hull<C>> {
        if self.is_empty() {
            return None;
        }
        #[cfg(test)]
        if WIDEN.load(std::sync::atomic::Ordering::Relaxed) {
            return Some(Hull::full());
        }
        let n = size::<C>();
        let axis = |a: usize| {
            let mut best: Option<Arc<C>> = None;
            for c in 0..2 {
                let (lo, hi) = (num::<C>(self.lo[a * 2 + c]), num::<C>(self.hi[a * 2 + c]));
                let len = hi - lo + 1;
                if best.is_none_or(|b| len < b.len()) {
                    best = Some(if len == n { Arc::full() } else { Arc { start: word::<C>((lo + cut::<C>(c)) % n), last: word::<C>(len - 1) } });
                }
            }
            best.expect("two charts")
        };
        Some(Hull::new(axis(0), axis(1)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::search::rem::tests::{lcg, near_point, transfers, Speeds};
    use celeste_core::arith::{Fixed, Float};

    fn arc<C: Circle>(s: &mut u64) -> Arc<C> {
        let start = word::<C>(near_point::<C>(s));
        match lcg(s) % 6 {
            0 => Arc { start, last: word::<C>(0) },
            1 => Arc::full(),
            2 => Arc { start, last: word::<C>(lcg(s) % 256) },
            _ => Arc { start, last: word::<C>(lcg(s) % size::<C>()) },
        }
    }

    fn hull<C: Circle>(s: &mut u64) -> Hull<C> {
        Hull::new(arc(s), arc(s))
    }

    /// The images of arc `a` under `t`, probed: of each piece inside the
    /// guard its ends and a random point.
    fn images<C: Circle>(a: Arc<C>, t: &Transfer<C>, s: &mut u64) -> Vec<C::P> {
        let mut ps = Vec::new();
        a.segs(|seg| {
            if let Some(c) = clip(seg, t.guard) {
                let (lo, hi) = (C::wide(c.lo), C::wide(c.hi));
                ps.extend([lo, hi - 1, lo + lcg(s) % (hi - lo)].map(|p| t.at(C::narrow(p)).expect("a point of the guard")));
            }
        });
        ps
    }

    /// THE PUSH IS SOUND: it holds the image of every point, and pushes
    /// exactly where both guards are met; a grown hull's push is the whole
    /// push, or skipped where its old push held it all; pushes accumulate in
    /// any order.
    fn pushes<N: Speeds>() {
        let (ts, mut s) = (transfers::<N>(), 11u64);
        let draw = |s: &mut u64| ts[(lcg(s) % ts.len() as u64) as usize];
        let (mut all, mut reversed) = (Vec::new(), HullAcc::<N::C>::default());
        for _ in 0..3000 {
            let (was, t) = (hull::<N::C>(&mut s), (draw(&mut s), draw(&mut s)));
            let mut grown = HullAcc::default();
            grown.add_hull(&was);
            grown.add_hull(&hull(&mut s));
            let h = grown.hull().expect("two hulls");
            let (mut acc, mut again, mut old) = (HullAcc::default(), HullAcc::default(), HullAcc::default());
            let pushed = h.push(&t, &mut acc);
            let (xs, ys) = (images(h.x(), &t.0, &mut s), images(h.y(), &t.1, &mut s));
            assert_eq!((pushed, acc.is_empty()), (!xs.is_empty() && !ys.is_empty(), !pushed), "{h:?} {t:?}");
            if let Some(got) = acc.hull() {
                assert!(xs.iter().all(|x| got.x().contains(*x)) && ys.iter().all(|y| got.y().contains(*y)), "{h:?} {t:?}: an image outside {got:?}");
            }
            let pushed_again = h.push_grown(&was, &t, &mut again);
            was.push(&t, &mut old);
            if pushed_again {
                assert_eq!(again, acc, "a grown push is the whole push");
            } else {
                let mut both = old;
                both.merge(&acc);
                assert_eq!(both, old, "{was:?} -> {h:?} {t:?}: skipped a push that grows its target");
            }
            all.push(acc);
        }
        let mut forwards = HullAcc::default();
        all.iter().for_each(|a| forwards.merge(a));
        all.iter().rev().for_each(|a| reversed.merge(a));
        assert_eq!(forwards, reversed);
    }

    #[test]
    fn a_push_holds_the_image_and_the_merge_is_order_free() {
        pushes::<Fixed>();
        pushes::<Float>();
    }

    /// The hull of a union of arcs holds every one of them, and is the
    /// smallest arc that does where that is under half the circle; it comes
    /// back from its bytes.
    fn hulls_of_arcs<C: Circle>() {
        let n = size::<C>();
        let mut s = 5u64;
        for _ in 0..3000 {
            // Arcs inside one window of random size, at a random place.
            let (w, from) = (1 + lcg(&mut s) % (n - 1), lcg(&mut s) % n);
            let arcs: Vec<Arc<C>> = (0..1 + lcg(&mut s) % 6)
                .map(|_| {
                    let off = lcg(&mut s) % w;
                    Arc { start: word::<C>((from + off) % n), last: word::<C>(lcg(&mut s) % (w - off)) }
                })
                .collect();
            let mut acc = HullAcc::<C>::default();
            arcs.iter().for_each(|&a| acc.add_hull(&Hull::new(a, a)));
            let h = acc.hull().expect("points added");
            // The smallest: from one arc's start, the furthest end.
            let reach = |from: &Arc<C>, b: &Arc<C>| (num::<C>(b.start) + n - num::<C>(from.start)) % n + num::<C>(b.last);
            let last = |from: &Arc<C>| arcs.iter().map(|b| reach(from, b)).max().unwrap().min(n - 1);
            for a in &arcs {
                assert!(h.x() == h.y() && (h.x().is_full() || reach(&h.x(), a) < h.x().len()), "{arcs:?}: {a:?} not in {h:?}");
            }
            let smallest = arcs.iter().map(|a| last(a) + 1).min().unwrap();
            assert!(h.x().len() == smallest || h.x().len() > smallest && smallest >= n / 2, "{arcs:?}: {h:?} is not the smallest ({smallest})");
            let mut b = Vec::new();
            h.to_bytes(&mut b);
            assert_eq!((b.len(), Hull::<C>::from_bytes(&b)), (Hull::<C>::BYTES, h));
        }
    }

    #[test]
    fn the_hull_of_arcs_is_the_smallest_under_half_the_circle() {
        hulls_of_arcs::<crate::search::arcs::Fixed16>();
        hulls_of_arcs::<crate::search::arcs::Doubles>();
    }
}
