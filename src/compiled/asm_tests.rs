//! THE KERNELS AGAINST THE ARITHMETIC, operation by operation, in both
//! arithmetics: every root of an assembled kernel, on every lane, against a
//! scalar evaluation of the graph (`oracle`) with the arithmetic's own checked
//! operations (`Arithmetic`), bit for bit: `-0` against `0`, ties,
//! subnormals, the range's ends, the forks' cut points.
//!
//! A value is UNDEFINED on a lane where the arithmetic has no answer (an
//! overflow; a fork fragment the lane does not reach) and is not compared
//! there; the operation's `NoWrap` is, so the kernel must decline exactly
//! those lanes. Booleans are compared on both planes (`val` and `known`) on
//! every lane: the oracle spells out the planes' Kleene formulas.

use std::os::raw::c_void;

use celeste_core::arith::{Arithmetic, Fixed, Float};
use celeste_core::cart_data::CART;
use celeste_core::room::Room;
use celeste_core::lua_f64::LuaF64;
use celeste_core::pico8_num::Pico8Num as P8;

use crate::compiled::asm_kernel::KernelLanes;
use crate::transpile::asm::{compile, compile_and_load, AsmCtx, CollisionEnv, Compiled, Loaded, PartSize};
use crate::transpile::graph::{Cut, Graph, NodeId, Op, Ty, Unknown};

/// A tiny deterministic PRNG (splitmix64), so the tests need no `rand`.
struct Lcg(u64);
impl Lcg {
    fn next_u64(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }
    fn i32(&mut self) -> i32 {
        self.next_u64() as i32
    }
    fn bit(&mut self) -> bool {
        self.next_u64() & 1 == 1
    }
}

/// What the harness needs of an arithmetic beyond its operations: test
/// values, and the reach of the kernels' fork grid - the one place a lane's
/// answer is not an operation of the arithmetic. 16.16's grid is the raw
/// `i32`, which wraps past the top floor; there the fork's premise
/// (`ForkOk`) is false, so the lane declines.
trait TestArith: KernelLanes {
    /// Numbers every operation is tried on: zeros, both signs, the range's
    /// ends and the operations' thresholds, cut points, random values.
    fn specials() -> Vec<Self>;
    /// A random number; `small`: well inside the range (a sum of two fits).
    fn random(rng: &mut Lcg, small: bool) -> Self;
    /// Literals an operation is tried with (`positive`: only those).
    fn literals(positive: bool) -> Vec<Self>;
    /// The numbers about where an operation with the literal `k` starts to
    /// overflow.
    fn edges(k: Self) -> Vec<Self>;
    /// Does the fork grid reach floor `c` above `lo`'s inside the range?
    fn grid_ok(lo: Self, c: u8) -> bool;
    /// `ForkOk(Floors, ways)`: the lane spans at most `ways` floors and the grid
    /// reaches them.
    fn split_ok(i: Self::Ival, ways: u8) -> bool;
}

/// Raw 16.16 values at and around every edge of the operations: the
/// range's ends, 0 and +-1, the floors, and the products' and quotients'
/// thresholds (`0xb504f3` is ~sqrt(2^47)).
const EDGES: [i32; 26] = [
    i32::MIN, i32::MIN + 1, -0x4000_0000, -0xb5_04f4, -0xb5_04f3, -0x1_8000, -0x1_0001, -0x1_0000, -0xffff, -0x8000, -1, 0, 1, 0x8000,
    0xffff, 0x1_0000, 0x1_0001, 0x1_8000, 0xb5_04f3, 0xb5_04f4, 0x4000_0000, 0x3fff_ffff, 0x7fff_0000, 0x7ffe_ffff, i32::MAX - 1, i32::MAX,
];

impl TestArith for Fixed {
    fn specials() -> Vec<P8> {
        let mut rng = Lcg(0x1234_5678);
        let mut v: Vec<P8> = EDGES.iter().map(|r| P8::from_raw(*r)).collect();
        for _ in 0..40 {
            v.push(Self::random(&mut rng, false));
            // Small values too: the game's are mostly in [-256, 256].
            v.push(P8::from_i16((rng.next_u64() % 512) as i16 - 256));
        }
        v
    }
    fn random(rng: &mut Lcg, small: bool) -> P8 {
        P8::from_raw(if small { (rng.i32() % 0x8_0000) - 0x4_0000 } else { rng.i32() })
    }
    fn literals(positive: bool) -> Vec<P8> {
        let mut k = vec![0x8000, 0x4000, 0xffff, 0x1_0000, 0x1_0001, 0x1_8000, 0x2_0000, 0x3_0000, 0x8_0000, 1, 0x7fff_0000, i32::MAX];
        if !positive {
            k.extend([0, -1, -0x8000, -0x1_0000, -0x2_0000, i32::MIN]);
        }
        k.into_iter().map(P8::from_raw).collect()
    }
    fn edges(k: P8) -> Vec<P8> {
        let ((ml, mh), (dl, dh)) = (P8::mul_fits(k), P8::div_fits(k).unwrap_or_default());
        let [k, ml, mh, dl, dh] = [k, ml, mh, dl, dh].map(Self::lit);
        let ends = [i32::MIN, i32::MAX].into_iter().flat_map(|e| [e.wrapping_sub(k), e.wrapping_add(k)]);
        ends.chain([ml, mh, dl, dh]).flat_map(|e| [e.wrapping_sub(1), e, e.wrapping_add(1)]).map(P8::from_raw).collect()
    }
    fn grid_ok(lo: P8, c: u8) -> bool {
        lo.flr().as_raw_u32() as i32 as i64 + ((c as i64) << 16) <= i32::MAX as i64
    }
    fn split_ok(i: <Fixed as Arithmetic>::Ival, ways: u8) -> bool {
        Self::grid_ok(i.low, ways - 1) && Fixed::floors(i).is_some_and(|n| n <= ways as u32)
    }
}

impl TestArith for Float {
    fn specials() -> Vec<LuaF64> {
        let f = |v: f64| LuaF64::new(v).expect("finite");
        let mut v: Vec<LuaF64> = [
            0.0, -0.0, f64::from_bits(1), -f64::from_bits(1), f64::MIN_POSITIVE, -f64::MIN_POSITIVE, f64::MIN_POSITIVE / 2.0, -f64::MIN_POSITIVE / 3.0,
            0.5, -0.5, 0.5f64.next_down(), (-0.5f64).next_down(), 1.5, -1.5, 1.0, -1.0, 2.0, 0.3, -0.7, 2.5, -3.25, 7.0, 1e300, -1e300, f64::MAX, -f64::MAX,
            123.456, -0.21, 0.05,
        ]
        .into_iter()
        .map(f)
        .collect();
        let mut rng = Lcg(0x2545_f491_4f6c_dd1d);
        for _ in 0..40 {
            v.push(Self::random(&mut rng, true));
        }
        v
    }
    fn random(rng: &mut Lcg, small: bool) -> LuaF64 {
        if small {
            return LuaF64::new((rng.next_u64() % 1_000_000) as f64 / 997.0 - 500.0).expect("finite");
        }
        loop {
            if let Some(v) = LuaF64::new(f64::from_bits(rng.next_u64())) {
                return v;
            }
        }
    }
    fn literals(positive: bool) -> Vec<LuaF64> {
        let mut k = vec![0.5, 0.25, 1.0, 1.5, 2.0, 3.0, 0.1, 1e-300, 1e300, f64::MAX];
        if !positive {
            k.extend([0.0, -0.0, -1.0, -0.5, -3.0, -f64::MAX]);
        }
        k.into_iter().map(|v| LuaF64::new(v).expect("finite")).collect()
    }
    /// The doubles' range ends are `specials`.
    fn edges(_: LuaF64) -> Vec<LuaF64> {
        Vec::new()
    }
    /// The floors are doubles: `floor(lo) + c` is exact below 2^52.
    fn grid_ok(lo: LuaF64, c: u8) -> bool {
        lo.value().floor().abs() + (c as f64) < (1u64 << 52) as f64
    }
    fn split_ok(i: <Float as Arithmetic>::Ival, ways: u8) -> bool {
        Float::floors(i).is_some_and(|n| n <= ways as u32)
    }
}

/// A lane's input cell.
#[derive(Clone, Copy, Debug)]
enum In<A: Arithmetic> {
    N(A),
    /// An interval, `lo <= hi`.
    I(A, A),
    B(bool),
    /// A maybe-unknown boolean: `(val, known)`.
    U(bool, bool),
}

/// A node's value on one lane.
#[derive(Clone, Copy, Debug)]
enum V<A: Arithmetic> {
    N(A),
    I(A::Ival),
    /// `(val, known)`: both planes' bits, `val` meaningful on unknown lanes
    /// too (the kernels' representation).
    B(bool, bool),
}

/// A root's slot on one lane: its raw bits.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Out<R> {
    N(R),
    I(R, R),
    B(bool, bool),
}

fn as_ival<A: Arithmetic>(v: V<A>) -> A::Ival {
    match v {
        V::N(x) => A::point(x),
        V::I(i) => i,
        V::B(..) => panic!("a boolean where a number was needed"),
    }
}

fn as_point<A: Arithmetic>(v: V<A>) -> A {
    match v {
        V::N(x) => x,
        other => panic!("{other:?} where a number was needed"),
    }
}

fn as_bool<A: Arithmetic>(v: V<A>) -> (bool, bool) {
    match v {
        V::B(val, known) => (val, known),
        other => panic!("{other:?} where a boolean was needed"),
    }
}

/// `x op y` in the arithmetic: on two numbers the number's operation, else
/// the interval's (a number is its point); `None` where it has no answer.
fn arith<A: Arithmetic>(op: &Op<A>, x: V<A>, y: V<A>) -> Option<V<A>> {
    if let (V::N(p), V::N(q)) = (x, y) {
        return Some(V::N(match op {
            Op::Add => A::add(p, q)?,
            Op::Sub => A::sub(p, q)?,
            Op::Mul => A::mul(p, q)?,
            Op::Div => A::div(p, q)?,
            Op::Rem => A::rem(p, q)?,
            Op::Min => A::min(p, q),
            Op::Max => A::max(p, q),
            other => panic!("{other:?} is not a binary operation"),
        }));
    }
    let (a, b) = (as_ival(x), as_ival(y));
    Some(V::I(match op {
        Op::Add => A::ival_add(a, b)?,
        Op::Sub => A::ival_sub(a, b)?,
        Op::Mul => A::ival_mul(a, b)?,
        Op::Div => A::ival_div(a, b)?,
        // End by end: each is monotone in both operands.
        Op::Min | Op::Max => {
            let ((al, ah), (bl, bh)) = (A::bounds(a), A::bounds(b));
            let pick = |p, q| if matches!(op, Op::Min) { A::min(p, q) } else { A::max(p, q) };
            A::ival(pick(al, bl), pick(ah, bh))
        }
        other => panic!("{other:?} of an interval never reaches a kernel"),
    }))
}

/// Negation and `abs`, as `arith`.
fn arith1<A: Arithmetic>(op: &Op<A>, x: V<A>) -> Option<V<A>> {
    let neg = matches!(op, Op::Neg);
    Some(match x {
        V::N(p) => V::N(if neg { A::neg(p)? } else { A::abs(p)? }),
        V::I(i) => V::I(if neg { A::ival_neg(i)? } else { A::ival_abs(i)? }),
        V::B(..) => panic!("{op:?} of a boolean"),
    })
}

/// THE ORACLE: every node of `g` on one lane (`row`: its cells), in the
/// arithmetic, `None` where undefined (`arith`, an unreached fragment, a
/// floor that is not one).
fn oracle<A: TestArith>(g: &Graph<A>, row: &[In<A>], env: Option<&CollisionEnv>) -> Vec<Option<V<A>>> {
    let mut out: Vec<Option<V<A>>> = Vec::with_capacity(g.len());
    for id in 0..g.len() as NodeId {
        let v = lane_value(g, &out, id, row, env);
        out.push(v);
    }
    out
}

fn lane_value<A: TestArith>(g: &Graph<A>, out: &[Option<V<A>>], id: NodeId, row: &[In<A>], env: Option<&CollisionEnv>) -> Option<V<A>> {
    let node = g.get(id);
    let arg = |k: usize| out[node.args[k] as usize];
    // Decided where every pair from the two boxes agrees.
    let tri = |t: bool, f: bool| V::B(t, t || f);
    Some(match &node.op {
        Op::Const(lo, hi) if lo == hi => V::N(A::from_lit(*lo)),
        Op::Const(lo, hi) => V::I(A::ival(A::from_lit(*lo), A::from_lit(*hi))),
        Op::ConstBool(b) => V::B(*b, true),
        Op::UnknownBool(_) => V::B(false, false),
        Op::Cell(c) => match row[*c as usize] {
            In::N(x) => V::N(x),
            In::I(lo, hi) => V::I(A::ival(lo, hi)),
            In::B(b) => V::B(b, true),
            In::U(val, known) => V::B(val, known),
        },
        // The operand unchanged: the range is the node's own error.
        Op::Restrict(..) => arg(0)?,
        op @ (Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Rem | Op::Min | Op::Max) => arith(op, arg(0)?, arg(1)?)?,
        op @ (Op::Neg | Op::Abs) => arith1(op, arg(0)?)?,
        // An interval's floor where it is one (`Known(Flr(x))`, its premise).
        Op::Flr => match arg(0)? {
            V::N(x) => V::N(A::flr(x)),
            v => {
                let (lo, hi) = A::bounds(as_ival(v));
                if !A::num_eq(A::flr(lo), A::flr(hi)) {
                    return None;
                }
                V::N(A::flr(lo))
            }
        },
        Op::Sin => V::N(A::sin(as_point(arg(0)?))?),
        op @ (Op::Lt | Op::Le | Op::Gt | Op::Ge) => {
            let ((al, ah), (bl, bh)) = (A::bounds(as_ival(arg(0)?)), A::bounds(as_ival(arg(1)?)));
            match op {
                Op::Lt => tri(A::lt(ah, bl), A::le(bh, al)),
                Op::Le => tri(A::le(ah, bl), A::lt(bh, al)),
                Op::Gt => tri(A::lt(bh, al), A::le(ah, bl)),
                _ => tri(A::le(bh, al), A::lt(ah, bl)),
            }
        }
        // Booleans: equal planes where both are known. Numbers: the cart's
        // `==`. Intervals: decided on two points, or two boxes apart.
        Op::Eq => match (arg(0)?, arg(1)?) {
            (V::B(p, pk), V::B(q, qk)) => V::B(p == q, pk && qk),
            (V::N(x), V::N(y)) => V::B(A::num_eq(x, y), true),
            (x, y) => {
                let (x, y) = (as_ival(x), as_ival(y));
                match (A::as_point(x), A::as_point(y)) {
                    (Some(p), Some(q)) => V::B(A::num_eq(p, q), true),
                    _ => {
                        let ((xl, xh), (yl, yh)) = (A::bounds(x), A::bounds(y));
                        V::B(false, A::lt(xh, yl) || A::lt(yh, xl))
                    }
                }
            }
        },
        Op::Same => V::B(A::bits(as_point(arg(0)?)) == A::bits(as_point(arg(1)?)), true),
        Op::Not => {
            let (v, k) = as_bool(arg(0)?);
            V::B(!v, k)
        }
        // Kleene: known where both are, or either is known false (`And`) /
        // true (`Or`).
        Op::And => {
            let ((p, pk), (q, qk)) = (as_bool(arg(0)?), as_bool(arg(1)?));
            V::B(p && q, (pk && qk) || (pk && !p) || (qk && !q))
        }
        Op::Or => {
            let ((p, pk), (q, qk)) = (as_bool(arg(0)?), as_bool(arg(1)?));
            V::B(p || q, (pk && qk) || (pk && p) || (qk && q))
        }
        // `Known(Flr(x))` of an interval: is its floor one?
        Op::Known => {
            let inner = g.get(node.args[0]);
            match (&inner.op, inner.args.first().map(|a| out[*a as usize])) {
                (Op::Flr, Some(Some(V::I(i)))) => {
                    let (lo, hi) = A::bounds(i);
                    V::B(A::num_eq(A::flr(lo), A::flr(hi)), true)
                }
                _ => match arg(0)? {
                    V::B(_, known) => V::B(known, true),
                    V::I(i) => V::B(A::as_point(i).is_some(), true),
                    V::N(_) => V::B(true, true),
                },
            }
        }
        Op::Lo | Op::Hi => {
            let (lo, hi) = A::bounds(as_ival(arg(0)?));
            V::N(if matches!(node.op, Op::Lo) { lo } else { hi })
        }
        // A blend by the condition's `val` plane (an undecided lane blends as
        // it says: the select's own error).
        Op::Sel => {
            if as_bool(arg(0)?).0 {
                arg(1)?
            } else {
                arg(2)?
            }
        }
        Op::Span => {
            let (lo, hi) = (A::bounds(as_ival(arg(0)?)).0, A::bounds(as_ival(arg(1)?)).1);
            if !A::le(lo, hi) {
                return None;
            }
            V::I(A::ival(lo, hi))
        }
        // The floor fork's fragment `c`: defined where the lane reaches it.
        Op::Frag(Cut::Floors, c) | Op::FragOk(Cut::Floors, c) | Op::Frag(Cut::Ints, c) => {
            let i = as_ival(arg(0)?);
            if !A::grid_ok(A::bounds(i).0, *c) {
                return None;
            }
            let reached = *c == 0 || A::floors(i).is_none_or(|n| n > *c as u32);
            match node.op {
                Op::FragOk(..) => V::B(reached, true),
                _ if !reached => return None,
                Op::Frag(Cut::Floors, _) => V::I(A::floor_fragment(i, *c as u32)),
                _ => V::N(A::bounds(A::floor_fragment(i, *c as u32)).0),
            }
        }
        Op::ForkOk(Cut::Floors, ways) => V::B(A::split_ok(as_ival(arg(0)?), *ways), true),
        // The round fork (doubles): as the floor fork's, over the values of
        // `flr(x + 1/2)`; its premise also wants every cut it reads settled.
        Op::Frag(Cut::Rounds, c) | Op::FragOk(Cut::Rounds, c) => {
            let i = as_ival(arg(0)?);
            let reached = A::rounds(i).ok()?.is_none_or(|n| (*c as u32) < n);
            match node.op {
                Op::FragOk(Cut::Rounds, _) => V::B(reached, true),
                _ if !reached => return None,
                _ => V::I(A::round_fragment(i, *c as u32).ok()?),
            }
        }
        Op::ForkOk(Cut::Rounds, ways) => {
            let i = as_ival(arg(0)?);
            let fits = A::rounds(i).ok()?.is_some_and(|n| n <= *ways as u32);
            V::B(fits && (0..*ways).all(|c| A::round_fragment(i, c as u32).is_ok()), true)
        }
        // Did the operation have an answer?
        Op::NoWrap => {
            let x = g.get(node.args[0]);
            let a = |k: usize| out[x.args[k] as usize];
            V::B(
                match &x.op {
                    op @ (Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Rem) => arith(op, a(0)?, a(1)?).is_some(),
                    op @ (Op::Neg | Op::Abs) => arith1(op, a(0)?).is_some(),
                    _ => true,
                },
                true,
            )
        }
        // The map, on whole-number coordinates.
        Op::Mget => {
            let whole = |v: V<A>| A::as_i16(as_point(v));
            V::N(A::from_i16(CART.mget_whole(whole(arg(0)?)?, whole(arg(1)?)?) as i16))
        }
        Op::TileFlagAt => {
            let env = env.expect("tile_flag_at needs the map");
            let w: Vec<i16> = (0..5).map(|k| arg(k).and_then(|v| A::as_i16(as_point(v)))).collect::<Option<_>>()?;
            V::B(env.room.flag_at(w[0], w[1], w[2], w[3], w[4]).expect("flag_at"), true)
        }
        other => panic!("node {id}: {other:?} never reaches a kernel"),
    })
}

fn build<A: TestArith>(g: &Graph<A>, roots: &[NodeId], tag: &str) -> (Compiled, Loaded) {
    compile_and_load(g, roots, &format!("kernel_{tag}")).expect("compile and load")
}

/// `build` with the body CUT into parts of one instruction (`llvm::parts`):
/// every value a later instruction reads crosses a part, through the output
/// buffer, in its own type.
fn build_cut<A: TestArith>(g: &Graph<A>, roots: &[NodeId], tag: &str) -> (Compiled, Loaded) {
    let sym = format!("kernel_{tag}_cut");
    let (compiled, ll) = crate::transpile::asm::compile_cut(g, roots, &sym, PartSize { part: 1, above: 0 }).expect("compile");
    assert!(ll.contains(&format!("@{sym}.p1(")), "{tag}: the body is cut into parts");
    crate::transpile::asm::load(compiled, &ll, &sym).expect("build and load")
}

/// Run up to sixteen lanes (`rows[j]`: lane `j`'s cells; unused lanes repeat
/// lane 0); per lane, per root, its slot.
fn run<A: TestArith>(c: &Compiled, l: &Loaded, rows: &[Vec<In<A>>], env: Option<&CollisionEnv>) -> Vec<Vec<Out<A::Raw>>> {
    assert!(!rows.is_empty() && rows.len() <= 16);
    let halves = if c.halves { 2 } else { 1 };
    let (ib, ob) = (c.input_bytes as usize, c.out_bytes as usize);
    let mut inbuf = vec![0u8; halves * ib];
    let mut out = vec![0u8; halves * ob];
    let row = |j: usize| &rows[if j < rows.len() { j } else { 0 }];
    for (ci, cell) in c.input_cells.iter().enumerate() {
        let off = c.input_offsets[ci] as usize;
        let (mut val, mut known) = (0u16, 0u16);
        for j in 0..16 {
            let put = |buf: &mut Vec<u8>, at: usize, v: A| {
                let mut c = A::col(buf, ib, at);
                c[j] = v.raw();
                A::put_col(buf, ib, at, c);
            };
            match (c.input_types[ci], row(j)[*cell as usize]) {
                (Ty::Num, In::N(x)) => put(&mut inbuf, off, x),
                (Ty::Ival, In::I(lo, hi)) => {
                    put(&mut inbuf, off, lo);
                    put(&mut inbuf, off + 64, hi);
                }
                (Ty::Ival, In::N(x)) => {
                    put(&mut inbuf, off, x);
                    put(&mut inbuf, off + 64, x);
                }
                (Ty::Bool, In::B(b)) => val |= (b as u16) << j,
                (Ty::UBool, In::U(v, k)) => {
                    val |= (v as u16) << j;
                    known |= (k as u16) << j;
                }
                (r, v) => panic!("cell {cell}: {v:?} into a {r:?} input"),
            }
        }
        match c.input_types[ci] {
            Ty::Bool => A::put_masks(&mut inbuf, ib, off, val, None),
            Ty::UBool => A::put_masks(&mut inbuf, ib, off, val, Some(known)),
            Ty::Num | Ty::Ival => {}
        }
    }
    A::before_call();
    let ctx = AsmCtx::<A>::new(env.map_or(std::ptr::null(), |e| e as *const CollisionEnv as *const c_void));
    // SAFETY: the buffers have the layout `c` states (`halves` of each).
    unsafe { (l.func)(inbuf.as_ptr(), out.as_mut_ptr(), &ctx as *const AsmCtx<A> as *const c_void) };
    (0..rows.len())
        .map(|j| {
            (0..c.n_roots)
                .map(|r| {
                    let o = c.root_offsets[r] as usize;
                    match c.root_kinds[r] {
                        Ty::Num => Out::N(A::lane(&out, ob, o, j)),
                        Ty::Ival => Out::I(A::lane(&out, ob, o, j), A::lane(&out, ob, o + 64, j)),
                        Ty::Bool | Ty::UBool => {
                            let (val, known) = A::masks(&out, ob, o);
                            Out::B(val >> j & 1 == 1, known >> j & 1 == 1)
                        }
                    }
                })
                .collect()
        })
        .collect()
}

/// Does a root's slot hold the oracle's value?
fn agrees<A: Arithmetic>(got: Out<A::Raw>, want: V<A>) -> bool
where
    A: Arithmetic,
{
    match (got, want) {
        (Out::N(r), V::N(x)) => r == x.raw(),
        (Out::I(lo, hi), V::I(i)) => (lo, hi) == (A::bounds(i).0.raw(), A::bounds(i).1.raw()),
        // A number beside an interval is its point (a select's joined arms).
        (Out::I(lo, hi), V::N(x)) => (lo, hi) == (x.raw(), x.raw()),
        (Out::B(v, k), V::B(val, known)) => (v, k) == (val, known),
        (got, want) => panic!("a root's slot {got:?} is not of the oracle's kind ({want:?})"),
    }
}

/// THE CHECK: `roots` of `g` assembled, whole and cut into parts of one
/// instruction (`build_cut`), each run on every lane of `rows`, and every
/// root's slot against the oracle wherever it is defined. Returns the
/// oracle's root values per row (for a test's own coverage counts).
fn check<A: TestArith>(g: &Graph<A>, roots: &[NodeId], rows: &[Vec<In<A>>], env: Option<&CollisionEnv>, tag: &str) -> Vec<Vec<Option<V<A>>>> {
    let mut wants = Vec::with_capacity(rows.len());
    for (how, (c, l)) in [("whole", build(g, roots, tag)), ("cut", build_cut(g, roots, tag))] {
        let mut compared = 0usize;
        wants.clear();
        for chunk in rows.chunks(16) {
            let got = run::<A>(&c, &l, chunk, env);
            for (row, got) in chunk.iter().zip(&got) {
                let want = oracle(g, row, env);
                let want: Vec<Option<V<A>>> = roots.iter().map(|r| want[*r as usize]).collect();
                for (ri, (g_, w)) in got.iter().zip(&want).enumerate() {
                    if let Some(w) = w {
                        assert!(agrees(*g_, *w), "{tag} ({how}): root {ri} ({:?}) at {row:?}: the kernel's {g_:?}, the arithmetic's {w:?}", g.get(roots[ri]).op);
                        compared += 1;
                    }
                }
                wants.push(want);
            }
        }
        assert!(compared > 0, "{tag} ({how}): nothing compared");
    }
    wants
}

/// Every pair of `xs` (`step`: one in `step`, staggered).
fn pairs<T: Copy>(xs: &[T], step: usize) -> Vec<(T, T)> {
    xs.iter().enumerate().flat_map(|(i, a)| xs.iter().skip(i % step).step_by(step).map(move |b| (*a, *b))).collect()
}

/// Intervals from the numbers `sp`: points, ordered pairs, and the
/// arithmetic's zero both ways.
fn intervals<A: TestArith>(sp: &[A]) -> Vec<(A, A)> {
    let zero = A::from_i16(0);
    let mut out = vec![(zero, zero), (A::neg(zero).expect("-0"), zero)];
    for (i, a) in sp.iter().enumerate() {
        let b = sp[(i * 7 + 3) % sp.len()];
        out.push(if A::le(*a, b) { (*a, b) } else { (b, *a) });
        out.push((*a, *a));
    }
    out.retain(|(lo, hi)| A::le(*lo, *hi));
    out
}

/// Cells `0..`, of the types `tys`.
fn cells<A: TestArith>(g: &mut Graph<A>, tys: &[Ty]) -> Vec<NodeId> {
    g.set_cell_kinds(tys.iter().enumerate().map(|(c, t)| (c as u32, *t)));
    (0..tys.len() as u32).map(|c| g.leaf(Op::Cell(c))).collect()
}

/// A number's type, or an interval's (`wide`).
fn num_or_ival(wide: bool) -> Ty {
    if wide { Ty::Ival } else { Ty::Num }
}

/// Rows of one cell: `xs`, or (`wide`) intervals of them.
fn one_cell<A: TestArith>(wide: bool, xs: &[A]) -> Vec<Vec<In<A>>> {
    if wide {
        intervals(xs).into_iter().map(|(lo, hi)| vec![In::I(lo, hi)]).collect()
    } else {
        xs.iter().map(|x| vec![In::N(*x)]).collect()
    }
}

/// Rows of two cells from the specials, each a number or (`wide`) an interval.
fn two_cells<A: TestArith>(wide: [bool; 2]) -> Vec<Vec<In<A>>> {
    let sp = A::specials();
    let ival = |(lo, hi)| In::I(lo, hi);
    match wide {
        [false, false] => pairs(&sp, 1).into_iter().map(|(a, b)| vec![In::N(a), In::N(b)]).collect(),
        [true, true] => pairs(&intervals(&sp), 5).into_iter().map(|(a, b)| vec![ival(a), ival(b)]).collect(),
        _ => intervals(&sp).into_iter().flat_map(|a| sp.iter().step_by(3).map(move |b| vec![ival(a), In::N(*b)])).collect(),
    }
}

/// The kinds of two cells the operations are tried on.
const WIDE: [[bool; 2]; 3] = [[false, false], [true, true], [true, false]];

fn lit<A: TestArith>(g: &mut Graph<A>, v: A) -> NodeId {
    let l = A::lit(v);
    g.leaf(Op::Const(l, l))
}

/// Instantiate a generic test in both arithmetics.
macro_rules! both {
    ($name:ident, $fixed:ident, $float:ident) => {
        #[test]
        fn $fixed() {
            $name::<Fixed>();
        }
        #[test]
        fn $float() {
            $name::<Float>();
        }
    };
}

/// `+`, `-`, `min` and `max` of numbers and intervals, with the sum's and
/// difference's own error.
fn sums_differences_and_extremes<A: TestArith>() {
    for wide in WIDE {
        let mut g = Graph::<A>::default();
        let c = cells(&mut g, &wide.map(num_or_ival));
        let mut roots = Vec::new();
        for op in [Op::Add, Op::Sub, Op::Min, Op::Max] {
            let r = g.add(op.clone(), vec![c[0], c[1]]);
            roots.push(r);
            if matches!(op, Op::Add | Op::Sub) {
                roots.push(g.add(Op::NoWrap, vec![r]));
            }
        }
        let wants = check(&g, &roots, &two_cells(wide), None, "sum");
        // Both a fit and an overflow of `+` were compared.
        let fits: Vec<bool> = wants.iter().filter_map(|w| w[1].map(|v| as_bool(v).0)).collect();
        assert!(fits.contains(&true) && (A::NAME == "float" && wide[0] || fits.contains(&false)), "{wide:?}");
    }
}
both!(sums_differences_and_extremes, sums_differences_and_extremes_fixed, sums_differences_and_extremes_float);

/// Negation, `abs` (each with its own error), `flr` and its premise, and
/// `sin` of a number.
fn unary_operations<A: TestArith>() {
    for wide in [false, true] {
        let mut g = Graph::<A>::default();
        let x = cells(&mut g, &[num_or_ival(wide)])[0];
        let (neg, abs, flr) = (g.add(Op::Neg, vec![x]), g.add(Op::Abs, vec![x]), g.add(Op::Flr, vec![x]));
        let mut roots = vec![neg, abs, flr, g.add(Op::NoWrap, vec![neg]), g.add(Op::NoWrap, vec![abs]), g.add(Op::Known, vec![flr])];
        if !wide {
            roots.push(g.add(Op::Sin, vec![x]));
        }
        let mut xs = A::specials();
        if !wide {
            // `sin` in turns: finite where the cart's arguments are.
            xs.retain(|v| A::lt(A::abs(*v).unwrap_or(*v), A::from_i16(30000)));
        }
        check(&g, &roots, &one_cell(wide, &xs), None, "unary");
    }
}
both!(unary_operations, unary_operations_fixed, unary_operations_float);

/// The comparisons: on numbers the cart's (a double's `-0 == 0`), on
/// intervals tri-state (separated, or two points); a number against an
/// interval; `Same` (bit identity) where `==` is not.
fn comparisons<A: TestArith>() {
    let ops = [Op::Lt, Op::Le, Op::Gt, Op::Ge, Op::Eq];
    for wide in WIDE {
        let mut g = Graph::<A>::default();
        let c = cells(&mut g, &wide.map(num_or_ival));
        let mut roots: Vec<NodeId> = ops.iter().map(|o| g.add(o.clone(), vec![c[0], c[1]])).collect();
        roots.extend(ops.iter().map(|o| g.add(o.clone(), vec![c[1], c[0]])));
        if !wide[0] && !A::EQ_IS_IDENTITY {
            roots.push(g.add(Op::Same, vec![c[0], c[1]]));
        }
        check(&g, &roots, &two_cells(wide), None, "cmp");
    }
}
both!(comparisons, comparisons_fixed, comparisons_float);

/// An operation with a literal, either side, of numbers and intervals (by a
/// positive one), each with its own error: the literal's own bounds check, the
/// inline `/` and `%` by a power of two, the call-outs.
fn operations_with_a_literal<A: TestArith>() {
    for wide in [false, true] {
        let mut g = Graph::<A>::default();
        let x = cells(&mut g, &[num_or_ival(wide)])[0];
        let (mut roots, mut xs) = (Vec::new(), A::specials());
        for k in A::literals(wide) {
            xs.extend(A::edges(k));
            let k = lit(&mut g, k);
            let mut ops = vec![(Op::Add, [x, k]), (Op::Sub, [x, k]), (Op::Sub, [k, x]), (Op::Mul, [x, k]), (Op::Mul, [k, x]), (Op::Div, [x, k])];
            if !wide {
                ops.push((Op::Rem, [x, k]));
            }
            for (op, args) in ops {
                let r = g.add(op, args.to_vec());
                roots.extend([r, g.add(Op::NoWrap, vec![r])]);
            }
        }
        check(&g, &roots, &one_cell(wide, &xs), None, "literal");
    }
}
both!(operations_with_a_literal, operations_with_a_literal_fixed, operations_with_a_literal_float);

/// Quotients and remainders of two cells, and the doubles' products (of
/// intervals too), each with its own error; 16.16's are call-outs.
fn products_and_quotients_of_two_cells<A: TestArith>() {
    let fixed = A::ROUND_BY_SHIFTED_FLOOR;
    for wide in [false, true] {
        if wide && fixed {
            continue;
        }
        let mut g = Graph::<A>::default();
        let c = cells(&mut g, &[num_or_ival(wide); 2]);
        let mut roots = vec![g.add(Op::Div, vec![c[0], c[1]])];
        if !wide {
            roots.push(g.add(Op::Rem, vec![c[0], c[1]]));
        }
        if !fixed {
            roots.push(g.add(Op::Mul, vec![c[0], c[1]]));
            roots.extend(roots.clone().into_iter().map(|r| g.add(Op::NoWrap, vec![r])));
        }
        check(&g, &roots, &two_cells([wide; 2]), None, "product");
    }
}
both!(products_and_quotients_of_two_cells, products_and_quotients_of_two_cells_fixed, products_and_quotients_of_two_cells_float);

/// The tri-state layer with DECIDED planes (a maybe-unknown input, a bool
/// input, a comparison, the literals, an undecided constant) combined by
/// `And`/`Or`/`Eq`/`Not` and `Sel`: with the decided planes folded by bit
/// identities, every root equals the Kleene formulas on EVERY bit of both
/// planes, not only on the known lanes.
fn the_boolean_layer_is_bit_exact<A: TestArith>() {
    let mut g = Graph::<A>::default();
    let c = cells(&mut g, &[Ty::UBool, Ty::Bool, Ty::Num, Ty::Num]);
    let (u, b, x, y) = (c[0], c[1], c[2], c[3]);
    let cmp = g.add(Op::Lt, vec![x, y]);
    let t = g.leaf(Op::ConstBool(true));
    let f = g.leaf(Op::ConstBool(false));
    let k = g.leaf(Op::UnknownBool(Unknown::Atom(0)));
    let leaves = [u, b, cmp, t, f, k];
    let mut roots = Vec::new();
    for &p in &leaves {
        roots.push(g.add(Op::Not, vec![p]));
        roots.push(g.add(Op::Known, vec![p]));
        roots.push(g.add(Op::Sel, vec![p, x, y]));
        for &q in &leaves {
            for op in [Op::And, Op::Or, Op::Eq] {
                roots.push(g.add(op, vec![p, q]));
            }
            for &r in &leaves {
                roots.push(g.add(Op::Sel, vec![p, q, r]));
            }
        }
    }
    let mut rng = Lcg(0xdec1_dedd);
    let small = |rng: &mut Lcg| A::from_i16((rng.next_u64() % 4) as i16);
    let rows: Vec<Vec<In<A>>> = (0..256).map(|_| vec![In::U(rng.bit(), rng.bit()), In::B(rng.bit()), In::N(small(&mut rng)), In::N(small(&mut rng))]).collect();
    check(&g, &roots, &rows, None, "decided");
}
both!(the_boolean_layer_is_bit_exact, the_boolean_layer_is_bit_exact_fixed, the_boolean_layer_is_bit_exact_float);

/// The forks' fragments per configuration (`Frag`, `FragOk`, an `Ints` `Frag`),
/// their premise at every arity (`ForkOk`), the floor's premise; the
/// doubles' round fork. Around zeros, the floors' and the rounds' cut
/// points, and (16.16) the top floors, where the grid wraps.
fn fork_fragments<A: TestArith>() {
    let mut g = Graph::<A>::default();
    let x = cells(&mut g, &[Ty::Ival])[0];
    let ways = 3u8;
    let mut roots = Vec::new();
    for c in 0..ways {
        roots.push(g.add(Op::Frag(Cut::Floors, c), vec![x]));
        roots.push(g.add(Op::FragOk(Cut::Floors, c), vec![x]));
        roots.push(g.add(Op::Frag(Cut::Ints, c), vec![x]));
        if !A::ROUND_BY_SHIFTED_FLOOR {
            roots.push(g.add(Op::Frag(Cut::Rounds, c), vec![x]));
            roots.push(g.add(Op::FragOk(Cut::Rounds, c), vec![x]));
        }
    }
    for w in 1..=4 {
        roots.push(g.add(Op::ForkOk(Cut::Floors, w), vec![x]));
        if !A::ROUND_BY_SHIFTED_FLOOR {
            roots.push(g.add(Op::ForkOk(Cut::Rounds, w), vec![x]));
        }
    }
    let flr = g.add(Op::Flr, vec![x]);
    roots.push(g.add(Op::Known, vec![flr]));
    // Spans of up to four floors from every special, kept where they fit.
    let quarter = A::div(A::from_i16(1), A::from_i16(4)).expect("1/4");
    let spans: Vec<A> = [0, 1, 2, 3, 5, 7, 9, 12, 15].iter().map(|q| A::mul(A::from_i16(*q), quarter).expect("q/4")).collect();
    let mut rows: Vec<Vec<In<A>>> = Vec::new();
    for lo in A::specials() {
        for s in &spans {
            if let Some(hi) = A::add(lo, *s) {
                rows.push(vec![In::I(lo, hi)]);
            }
        }
    }
    let wants = check(&g, &roots, &rows, None, "fork");
    // Every fragment both reached and not.
    for c in 0..ways as usize {
        let ok: Vec<bool> = wants.iter().filter_map(|w| w[c * if A::ROUND_BY_SHIFTED_FLOOR { 3 } else { 5 } + 1].map(|v| as_bool(v).0)).collect();
        assert!(ok.contains(&true) && (c == 0 || ok.contains(&false)), "fragment {c}: reached {} of {}", ok.iter().filter(|b| **b).count(), ok.len());
    }
}
both!(fork_fragments, fork_fragments_fixed, fork_fragments_float);

/// A literal's `ForkOk` folds (`Graph::fold`) to what the kernel computes
/// on a lane holding the literal, wraps included.
fn a_literals_split_ok_folds_to_the_kernels<A: TestArith>() {
    let mut g = Graph::<A>::default();
    let x = cells(&mut g, &[Ty::Ival])[0];
    let roots: Vec<NodeId> = (1..=4).map(|w| g.add(Op::ForkOk(Cut::Floors, w), vec![x])).collect();
    let (c, l) = build(&g, &roots, "litsplit");
    let lits = intervals(&A::specials());
    for chunk in lits.chunks(16) {
        let rows: Vec<Vec<In<A>>> = chunk.iter().map(|(lo, hi)| vec![In::I(*lo, *hi)]).collect();
        let got = run::<A>(&c, &l, &rows, None);
        for ((lo, hi), got) in chunk.iter().zip(&got) {
            let k = g.leaf(Op::Const(A::lit(*lo), A::lit(*hi)));
            for (w, got) in (1..=4u8).zip(got) {
                let folded = g.fold(Op::ForkOk(Cut::Floors, w), vec![k]);
                assert_eq!(Out::B(g.get(folded).op == Op::ConstBool(true), true), *got, "ForkOk({w}) of [{lo:?}, {hi:?}]");
            }
        }
    }
}
both!(a_literals_split_ok_folds_to_the_kernels, a_literals_split_ok_folds_to_the_kernels_fixed, a_literals_split_ok_folds_to_the_kernels_float);

/// The map: `mget` (0 off the map) and `tile_flag_at` - a box the room has a
/// map of (solids, ice), one it has not, a per-lane one - call-outs into an
/// ice room, a result feeding arithmetic.
fn collision_lookups<A: TestArith>() {
    let env = CollisionEnv { room: Room::of((3, 1)) };
    let mut g = Graph::<A>::default();
    let c = cells(&mut g, &[Ty::Num; 4]);
    let [w6, h5, w7, solid, ice] = [6, 5, 7, 0, 4].map(|v| lit(&mut g, A::from_i16(v)));
    let m = g.add(Op::Mget, vec![c[0], c[1]]);
    let mut roots = vec![m, g.add(Op::Add, vec![m, w6])];
    for (w, h, flag) in [(w6, h5, solid), (w6, h5, ice), (w7, h5, solid), (c[2], c[3], solid)] {
        roots.push(g.add(Op::TileFlagAt, vec![c[0], c[1], w, h, flag]));
    }
    let mut rng = Lcg(0xc0111_5107);
    let mut coord = |lo: i64, n: u64| A::from_i16((lo + (rng.next_u64() % n) as i64) as i16);
    let rows: Vec<Vec<In<A>>> = (0..512).map(|_| vec![In::N(coord(-8, 144)), In::N(coord(-8, 144)), In::N(coord(1, 9)), In::N(coord(1, 9))]).collect();
    let wants = check(&g, &roots, &rows, Some(&env), "collision");
    assert!(wants.iter().any(|w| as_bool(w[3].expect("decided")).0), "room (3,1) has ice");
}
both!(collision_lookups, collision_lookups_fixed, collision_lookups_float);

/// The input layouts (by `Ty`): a boolean through `Not`/`Sel`, a
/// maybe-unknown boolean's own known mask, an interval through `+`/`flr`;
/// the slots' order and offsets.
fn input_representations<A: TestArith>() {
    let mut rng = Lcg(0x600d_cafe);
    let mut g = Graph::<A>::default();
    let c = cells(&mut g, &[Ty::Num, Ty::Bool, Ty::Num, Ty::UBool, Ty::Ival]);
    let (num, bool_, num2, ubool, ival) = (c[0], c[1], c[2], c[3], c[4]);
    let notb = g.add(Op::Not, vec![bool_]);
    let sum = g.add(Op::Add, vec![ival, num]);
    let roots = vec![
        g.add(Op::Sel, vec![bool_, num, num2]),
        g.add(Op::Sel, vec![notb, num2, num]),
        notb,
        bool_,
        g.add(Op::Known, vec![ubool]),
        ubool,
        sum,
        g.add(Op::Flr, vec![sum]),
        ival,
    ];
    let rows: Vec<Vec<In<A>>> = (0..64)
        .map(|_| {
            let lo = A::random(&mut rng, true);
            let hi = A::add(lo, A::abs(A::random(&mut rng, true)).expect("small")).expect("small");
            vec![In::N(A::random(&mut rng, false)), In::B(rng.bit()), In::N(A::random(&mut rng, false)), In::U(rng.bit(), rng.bit()), In::I(lo, hi)]
        })
        .collect();
    check(&g, &roots, &rows, None, "inputs");
    let (k, _) = build(&g, &roots, "inputs");
    use Ty::{Bool as B, Ival as I, Num as N};
    assert_eq!(k.root_kinds, vec![N, N, B, B, B, B, I, N, I]);
    assert_eq!(k.input_cells, vec![0, 1, 2, 3, 4]);
    assert_eq!(k.input_offsets, vec![0, 64, 128, 192, 256]);
    assert_eq!(k.input_bytes, 384);
}
both!(input_representations, input_representations_fixed, input_representations_float);

/// 16.16's `/ 2^s` and `% 2^m` by a literal are INLINE shifts and masks, not
/// call-outs, for every power of two.
#[test]
fn division_by_a_power_of_two_is_inline() {
    let mut g = Graph::<Fixed>::default();
    let x = g.leaf(Op::Cell(0));
    let mut roots = Vec::new();
    for m in 0..=30u32 {
        let k = lit(&mut g, P8::from_raw(1 << m));
        roots.push(g.add(Op::Rem, vec![x, k]));
        if m >= 16 {
            roots.push(g.add(Op::Div, vec![x, k]));
        }
    }
    let ir = compile(&g, &roots, "pow2").expect("compile").1;
    assert!(!ir.contains("call void"), "a power-of-two divisor is inline (no call-out)");
    let xs = (0..31).flat_map(|k| [-1i32, 0, 1].map(|d| (1i32 << k).wrapping_add(d))).flat_map(|x| [P8::from_raw(x), P8::from_raw(x.wrapping_neg())]);
    let xs: Vec<P8> = Fixed::specials().into_iter().chain(xs).collect();
    check(&g, &roots, &one_cell(false, &xs), None, "pow2");
}
