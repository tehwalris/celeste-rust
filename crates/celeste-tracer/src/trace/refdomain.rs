//! The REFERENCE domain: a scalar abstract interpreter over the Lua AST, the
//! oracle the kernels are checked against. It plugs into `Interp<D>` like
//! `Symbolic`, but runs one ABSTRACT scalar path: `Num` is an interval (a point
//! is `[n,n]`), `Bool` a plain `bool`, every fork (a straddling comparison, an
//! unknown button, a `__split_by_flr` fragment) resolved by a DECISION CURSOR
//! and the fork tree enumerated by RE-EXECUTION
//! (`engines::reference::run_frame_all`), so `Interp` never merges.
//!
//! OVERFLOW IS AN ERROR, for a point as for an interval: the game never
//! overflows, so one is a modelling surprise.

use anyhow::{bail, Result};

use celeste_core::arith::{Arithmetic, Interval};

use crate::trace::domain::{Arith, Cmp, Domain, Fun1};
use crate::transpile::graph::Cut;

/// A depth-first cursor over a decision tree, enumerated by re-execution:
/// during a run `choose(n)` returns the recorded choice if this fork is on
/// the path, else appends `(0, n)` and returns 0; after a leaf, `advance()`
/// bumps the deepest choice (popping exhausted ones) and says whether any
/// path remains.
#[derive(Debug, Default, Clone)]
pub struct Cursor {
    /// The path: `(choice, count)` per fork, in encounter order.
    decisions: Vec<(u32, u32)>,
    pos: usize,
}

impl Cursor {
    pub fn new() -> Self {
        Cursor::default()
    }

    pub fn reset(&mut self) {
        self.pos = 0;
    }

    /// A fork with `n` options (`n <= 1` is no choice, not recorded): the
    /// choice in `0..n`.
    pub fn choose(&mut self, n: u32) -> u32 {
        if n <= 1 {
            return 0;
        }
        let c = if self.pos < self.decisions.len() {
            let (c, cnt) = self.decisions[self.pos];
            assert_eq!(cnt, n, "fork count changed across reruns (nondeterminism): leaves would be skipped");
            c
        } else {
            self.decisions.push((0, n));
            0
        };
        self.pos += 1;
        c
    }

    /// Advance to the next path, DFS; false when the tree is exhausted. Call
    /// after a run, before `reset()`.
    pub fn advance(&mut self) -> bool {
        // Drop forks the just-finished run did not reach (shorter path).
        self.decisions.truncate(self.pos);
        loop {
            match self.decisions.last_mut() {
                None => return false,
                Some((c, cnt)) => {
                    *c += 1;
                    if *c < *cnt {
                        return true;
                    }
                    self.decisions.pop();
                }
            }
        }
    }
}

/// The reference domain of arithmetic `A`: the cursor is its only state.
#[derive(Debug, Default, Clone)]
pub struct RefDomain<A: Arithmetic> {
    pub cursor: Cursor,
    arith: std::marker::PhantomData<A>,
}

impl<A: Arithmetic> RefDomain<A> {
    pub fn new() -> Self {
        RefDomain { cursor: Cursor::new(), arith: std::marker::PhantomData }
    }
}

fn is_unknown<A: Arithmetic>(v: &Interval<A>) -> bool {
    *v == A::unknown()
}

/// How many distinct integer floors `v` spans (`Interval::floors`).
fn floor_span<A: Arithmetic>(v: &Interval<A>) -> Result<u32> {
    v.floors().ok_or_else(|| anyhow::anyhow!("{} spans more than 65536 floors", show(v)))
}

pub fn show<A: Arithmetic>(v: &Interval<A>) -> String {
    match v.as_point() {
        Some(n) => A::show(n),
        None => format!("[{}, {}]", A::show(v.lo), A::show(v.hi)),
    }
}

/// `r`, or the overflow error naming the operation and its operands.
fn exact<A: Arithmetic>(r: Option<Interval<A>>, op: impl FnOnce() -> String) -> Result<Interval<A>> {
    r.ok_or_else(|| anyhow::anyhow!("reference arithmetic overflow: {} leaves {}", op(), A::RANGE_NOTE))
}

impl<A: Arithmetic> Domain for RefDomain<A> {
    type A = A;
    type Num = Interval<A>;
    type Bool = bool;

    fn num(&mut self, v: A) -> Interval<A> {
        Interval::point(v)
    }
    fn boolean(&mut self, b: bool) -> bool {
        b
    }

    fn arith(&mut self, op: Arith, a: &Interval<A>, b: &Interval<A>) -> Result<Interval<A>> {
        match op {
            Arith::Min => return Ok(Interval::new(A::min(a.lo, b.lo), A::min(a.hi, b.hi))),
            Arith::Max => return Ok(Interval::new(A::max(a.lo, b.lo), A::max(a.hi, b.hi))),
            _ => {}
        }
        // An unknown number (the whole range) stays unknown, as the
        // kernels' `UnknownNum` folds: it stands for any value, not for a
        // range every value of which must fit.
        if is_unknown(a) || is_unknown(b) {
            return Ok(A::unknown());
        }
        // Points and intervals alike: the exact result, or the overflow error.
        let said = |sym: &str| format!("{} {sym} {}", show(a), show(b));
        match op {
            Arith::Add => exact(a.add(*b), || said("+")),
            Arith::Sub => exact(a.sub(*b), || said("-")),
            Arith::Mul => exact(a.mul(*b), || said("*")),
            Arith::Div => exact(a.div(*b), || said("/") + " (or divides by zero)"),
            _ => match (a.as_point(), b.as_point()) {
                (Some(x), Some(y)) => exact(A::rem(x, y).map(Interval::point), || said("%")),
                _ => bail!("interval rem {}: points only", said("%")),
            },
        }
    }

    fn fun1(&mut self, f: Fun1, a: &Interval<A>) -> Result<Interval<A>> {
        Ok(match f {
            Fun1::Neg => exact(a.neg(), || format!("-{}", show(a)))?,
            Fun1::Abs => exact(a.abs(), || format!("abs({})", show(a)))?,
            Fun1::Flr => {
                if floor_span(a)? > 1 {
                    bail!("flr of an interval spanning >1 floor - call __split_by_flr first");
                }
                Interval::point(A::flr(a.lo))
            }
            Fun1::Sin => match a.as_point() {
                Some(x) => Interval::point(A::sin(x).ok_or_else(|| anyhow::anyhow!("sin({}) is not finite", A::show(x)))?),
                None => Interval::new(A::from_i16(-1), A::from_i16(1)),
            },
        })
    }

    fn compare(&mut self, op: Cmp, a: &Interval<A>, b: &Interval<A>) -> Result<bool> {
        // Eq: two points compare directly; disjoint intervals are unequal;
        // overlapping ones may be either (fork, as the orderings below).
        if op == Cmp::Eq {
            return Ok(match (a.as_point(), b.as_point()) {
                (Some(x), Some(y)) => A::num_eq(x, y),
                _ if A::lt(a.hi, b.lo) || A::lt(b.hi, a.lo) => false,
                _ => self.cursor.choose(2) == 0,
            });
        }
        // Definite when the intervals are separated, else fork.
        let (yes, no) = match op {
            Cmp::Lt => (A::lt(a.hi, b.lo), A::le(b.hi, a.lo)),
            Cmp::Le => (A::le(a.hi, b.lo), A::lt(b.hi, a.lo)),
            Cmp::Gt => (A::lt(b.hi, a.lo), A::le(a.hi, b.lo)),
            _ => (A::le(b.hi, a.lo), A::lt(a.hi, b.lo)),
        };
        Ok(yes || (!no && self.cursor.choose(2) == 0))
    }

    fn not(&mut self, a: &bool) -> bool {
        !a
    }
    fn and(&mut self, a: &bool, b: &bool) -> bool {
        *a && *b
    }
    fn or(&mut self, a: &bool, b: &bool) -> bool {
        *a || *b
    }

    fn decide(&self, c: &bool) -> Option<bool> {
        Some(*c)
    }

    fn sel_num(&mut self, _c: &bool, _t: &Interval<A>, _f: &Interval<A>) -> Interval<A> {
        unreachable!("RefDomain never merges: decide is always Some");
    }
    fn sel_bool(&mut self, _c: &bool, _t: &bool, _f: &bool) -> bool {
        unreachable!("RefDomain never merges: decide is always Some");
    }

    fn mget(&mut self, _x: &Interval<A>, _y: &Interval<A>) -> Result<Interval<A>> {
        // The caller folds constant coordinates; the cart splits an interval
        // one before any map read.
        bail!("the reference domain's mget of coordinates that are not points is not modelled");
    }

    fn tile_flag_at(&mut self, _at: [&Interval<A>; 5]) -> Result<bool> {
        bail!("the reference domain's tile_flag_at of coordinates that are not points is not modelled");
    }

    fn unknown_bool(&mut self) -> bool {
        self.cursor.choose(2) == 1
    }
    fn undecided_atom(&mut self) -> bool {
        self.cursor.choose(2) == 1
    }
    fn range_num(&mut self, lo: A, hi: A) -> Interval<A> {
        Interval::new(lo, hi)
    }
    /// As a block's `UNum` reads (`block::Base::load`).
    fn read_unknown(&mut self, _countdown: bool) -> Interval<A> {
        A::unknown()
    }
    /// Outside it, the kernels' pin fails the whole frame.
    fn read_literal(&mut self, v: &Interval<A>, lo: A, hi: A) -> Result<Interval<A>> {
        anyhow::ensure!(A::le(lo, v.lo) && A::le(v.hi, hi), "{} read as the literal [{}, {}], outside it", show(v), A::show(lo), A::show(hi));
        Ok(Interval::new(lo, hi))
    }
    /// Each whole number in `v`, on the cursor.
    fn read_by_cases(&mut self, v: &Interval<A>) -> Result<Interval<A>> {
        let int = |n: A| A::as_i16(n).ok_or_else(|| anyhow::anyhow!("{} read by cases is not an integer", A::show(n)));
        let (lo, hi) = (int(v.lo)?, int(v.hi)?);
        let k = lo + self.cursor.choose((hi - lo + 1) as u32) as i16;
        Ok(Interval::point(A::from_i16(k)))
    }
    /// A block's unknown boolean reads here as a placeholder `false`.
    fn read_known_else_both(&mut self, _c: &bool) -> Result<bool> {
        bail!("mid split frame at a near level a floor's `collideable` may be unknown on a lane, which the reference reads as a placeholder: not modelled (`Hook::NearFloor`)")
    }

    fn as_const(&self, v: &Interval<A>) -> Option<A> {
        v.as_point()
    }

    fn is_interval(&self, v: &Interval<A>) -> bool {
        v.as_point().is_none()
    }

    fn describe(&self, v: &Interval<A>) -> String {
        show(v)
    }

    /// The cursor's fragment of the cut, every lane of it valid.
    fn split(&mut self, cut: Cut, v: &Interval<A>) -> Result<(Interval<A>, bool)> {
        match cut {
            Cut::Floors => {
                let n = floor_span(v).expect("a fork of more than 65536 floors");
                let k = self.cursor.choose(n);
                Ok((A::floor_fragment(*v, k), true))
            }
            Cut::Rounds => {
                let n = v.rounds().ok_or_else(|| anyhow::anyhow!("__split_by_round of {}: more than 65536 values", show(v)))?;
                let k = self.cursor.choose(n);
                Ok((A::round_fragment(*v, k)?, true))
            }
            Cut::Ints => bail!("a split cuts at the floors or the rounds, not the whole numbers"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;
    use crate::pico8_num::Pico8Num as P8;
    type Iv = Interval<P8>;

    /// Every leaf of a path-dependent choice tree, depth first, each once: a
    /// one-way fork is no choice.
    fn leaves(mut path: impl FnMut(&mut RefDomain<Fixed>) -> Vec<u32>) -> Vec<Vec<u32>> {
        let (mut d, mut out) = (RefDomain::<Fixed>::new(), Vec::new());
        loop {
            d.cursor.reset();
            out.push(path(&mut d));
            if !d.cursor.advance() {
                return out;
            }
        }
    }

    #[test]
    fn the_cursor_takes_every_path_once_and_a_straddling_comparison_both_ways() {
        let two_by_three = leaves(|d| vec![d.cursor.choose(2), d.cursor.choose(1), d.cursor.choose(3)]);
        assert_eq!(two_by_three, [[0, 0, 0], [0, 0, 1], [0, 0, 2], [1, 0, 0], [1, 0, 1], [1, 0, 2]]);
        // The second choice only where the first took 0.
        let dependent = leaves(|d| match d.cursor.choose(2) {
            0 => vec![0, d.cursor.choose(2)],
            x => vec![x],
        });
        assert_eq!(dependent, [vec![0, 0], vec![0, 1], vec![1]]);
        let less = |lo: i16, hi: i16| leaves(|d| vec![d.compare(Cmp::Lt, &Iv::new(P8::from_i16(lo), P8::from_i16(hi)), &Iv::point(P8::from_i16(5))).unwrap() as u32]);
        assert_eq!((less(3, 7), less(1, 2)), (vec![vec![1], vec![0]], vec![vec![1]]));
    }

    /// An INTERVAL that can leave the 16.16 range RAISES (a point:
    /// `interp::tests`), and forks nothing; just inside it is exact.
    #[test]
    fn an_intervals_overflow_raises() {
        let mut d = RefDomain::<Fixed>::new();
        let iv = |lo: i16, hi: i16| Iv::new(P8::from_i16(lo), P8::from_i16(hi));
        let half = Iv::point(P8::from_raw(0x8000));
        for (op, a, b) in [
            (Arith::Add, iv(30000, 32767), iv(1000, 1000)),
            (Arith::Sub, iv(0, 0), iv(-32768, -30000)),
            (Arith::Mul, iv(30000, 32767), iv(2, 2)),
            (Arith::Mul, iv(30000, 32767), iv(-2, -2)),
            (Arith::Div, iv(30000, 32767), half),
            (Arith::Div, iv(1, 1), iv(-1, 1)),
        ] {
            let e = d.arith(op, &a, &b).expect_err("an overflow");
            assert!(e.to_string().contains("reference arithmetic overflow"), "{op:?}: {e}");
        }
        assert!(d.fun1(Fun1::Neg, &iv(-32768, -30000)).is_err() && d.fun1(Fun1::Abs, &iv(-32768, 5)).is_err());
        assert!(!d.cursor.advance(), "an overflow forks nothing");
        assert_eq!(d.arith(Arith::Mul, &iv(2, 2), &iv(-3, 4)).unwrap(), iv(-6, 8));
        assert_eq!(d.arith(Arith::Mul, &iv(30000, 32767), &iv(0, 0)).unwrap(), iv(0, 0));
    }

    /// A range of more than 32767 floors: `flr` refuses it (it is no
    /// point), and `__split_by_flr` forks every floor: the unknown number
    /// spans 65536 (an `i16` difference would wrap).
    #[test]
    fn a_range_of_many_floors_is_not_one_floor() {
        let mut d = RefDomain::<Fixed>::new();
        assert_eq!(floor_span(&Fixed::unknown()).unwrap(), 65536);
        assert_eq!(floor_span(&Iv::new(P8::from_i16(-20000), P8::from_i16(20000))).unwrap(), 40001);
        assert!(d.fun1(Fun1::Flr, &Fixed::unknown()).is_err(), "flr of the unknown number is no point");
        assert_eq!(Fixed::floor_fragment(Fixed::unknown(), 0), Iv::new(P8::from_raw(i32::MIN), P8::from_raw(i32::MIN | 0xffff)));
        assert_eq!(Fixed::floor_fragment(Fixed::unknown(), 65535), Iv::new(P8::from_i16(32767), P8::from_raw(i32::MAX)));
        assert_eq!(Fixed::floor_fragment(Iv::new(P8::from_raw(-0x1_8000), P8::from_raw(0x8000)), 1), Iv::new(P8::from_i16(-1), P8::from_raw(-1)));
        d.cursor.reset();
        let (frag, _) = d.split(Cut::Floors, &Iv::new(P8::from_i16(-20000), P8::from_i16(20000))).expect("a split");
        assert_eq!(frag, Iv::new(P8::from_i16(-20000), P8::from_raw((-20000 << 16) | 0xffff)));
        assert_eq!(d.cursor.decisions, vec![(0, 40001)]);
    }
}
