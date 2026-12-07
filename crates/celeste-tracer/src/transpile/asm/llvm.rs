//! `transpile::graph::Graph` -> LLVM IR: numeric, interval and tri-state
//! boolean ops, bit for bit the arithmetic's own (checked by
//! `super::tests`); `jit` builds the IR into the kernel's shared object.
//!
//! The IR is the graph's ops in vector types: 16.16 as `<16 x i32>`, the
//! doubles (`float`) as `<8 x double>`, the body running twice per 16-lane
//! call (a loop over the halves); a tri-state boolean is two `<N x i1>`
//! planes `[must, may]` (k-registers), where it holds and where it is not
//! known false, so Kleene's `and` and `or` are one operation a plane and a
//! DECIDED boolean is one plane twice; an interval two number planes `[lo,
//! hi]`. Value numbering, scheduling, register allocation and
//! the peephole are `llc`'s (`jit::LLC_FLAGS`); the emitter folds only
//! constant planes (`Mask::Const`, `Num`'s literals), so a literal stays one
//! where the lowering requires one (`tile_flag_at`'s box). The call-outs
//! (`callout`) go through a stack buffer to `AsmCtx`'s function pointers: a
//! call clobbers every vector and mask register, so they run in a few rounds
//! (`schedule`), and a result stays in the buffer until it is read.

use std::collections::HashMap;
use std::fmt::Write;

use anyhow::{bail, Result};

use celeste_core::arith::{Arithmetic, Fixed, Float};

use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{self, Cut, Graph, NodeId, Op, Ty};

// `AsmCtx`'s offsets (callout.rs), the same in both arithmetics.
const CTX_DIV: u32 = 0;
const CTX_REM: u32 = 8;
const CTX_SIN: u32 = 16;
const CTX_MGET: u32 = 24;
const CTX_TILE: u32 = 32;
const CTX_TILE_LANES: u32 = 40;
const CTX_ENV: u32 = 48;
const _: () = {
    use super::callout::AsmCtx;
    use celeste_core::{lua_f64::LuaF64, pico8_num::Pico8Num};
    use std::mem::offset_of;
    macro_rules! layout {
        ($l:ty) => {
            assert!(offset_of!(AsmCtx<$l>, div) == CTX_DIV as usize);
            assert!(offset_of!(AsmCtx<$l>, rem) == CTX_REM as usize);
            assert!(offset_of!(AsmCtx<$l>, sin) == CTX_SIN as usize);
            assert!(offset_of!(AsmCtx<$l>, mget) == CTX_MGET as usize);
            assert!(offset_of!(AsmCtx<$l>, tile_flag) == CTX_TILE as usize);
            assert!(offset_of!(AsmCtx<$l>, tile_flag_lanes) == CTX_TILE_LANES as usize);
            assert!(offset_of!(AsmCtx<$l>, env) == CTX_ENV as usize);
        };
    }
    layout!(Pico8Num);
    layout!(LuaF64);
};

/// A kernel's buffer layouts (what a caller packs and reads) and its code's
/// identity.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct Compiled {
    /// The digest of `llc`'s text (`built`): what the `[asm build]` line
    /// fingerprints a kernel set by, and a rebuilding tool checks.
    pub text_digest: u64,
    /// Input cells, in ascending order (layout: by type, `input_bytes`).
    pub input_cells: Vec<u32>,
    /// Byte offset of each input cell (parallel to `input_cells`).
    pub input_offsets: Vec<u32>,
    /// Each input cell's type (the graph's `cell_kind`).
    pub input_types: Vec<Ty>,
    pub input_bytes: u32,
    pub n_roots: usize,
    /// Root byte offsets: bools first (4 B: `must` u16, `may` at +2), then
    /// numbers (64 B) and intervals (128 B: `lo`, `hi` at +64), 64-aligned.
    pub root_offsets: Vec<u32>,
    /// The output buffer's bytes: the roots', and a kernel cut into parts
    /// (`parts`) has the values crossing its cuts past them.
    pub out_bytes: u32,
    /// Each root's type (never `UBool`: a boolean root is two planes).
    pub root_kinds: Vec<Ty>,
    /// Is each root a boolean decided on every lane, its two planes one? (As
    /// compiled; not kept.)
    #[serde(skip)]
    pub decided: Vec<bool>,
    /// Its name, for reports.
    pub name: String,
    /// The stack frame in bytes (`built`), for the caller's stack check.
    pub frame_bytes: u32,
    /// The doubles' kernels: the body computes 8 lanes and runs TWICE per call,
    /// lanes 8..16 reading and writing past lanes 0..8 (the buffers are twice
    /// `input_bytes`/`out_bytes`). A boolean is an 8-bit mask per half.
    pub halves: bool,
}

impl Compiled {
    /// The same code, read at its roots `which` alone (a kernel of several
    /// that are one function).
    pub fn with_roots(&self, which: impl Iterator<Item = usize>) -> Compiled {
        let (root_offsets, root_kinds): (Vec<u32>, Vec<Ty>) = which.map(|r| (self.root_offsets[r], self.root_kinds[r])).unzip();
        Compiled { n_roots: root_offsets.len(), root_offsets, root_kinds, decided: Vec::new(), ..self.clone() }
    }

    /// Its code is `code`.
    pub fn built(&mut self, code: &super::Code) {
        self.text_digest = code.text_digest;
        self.frame_bytes = code.frame_bytes;
    }
}

/// The bytes an input cell of type `ty` takes (its layout, by type):
/// `Num` 16 x i32 (64 B; the doubles' 8 x f64 a half); `Bool` a u16 mask
/// (the doubles' u8 a half) at +0 of 64 B (decided); `UBool` `must` at
/// +0, `may` at +2 of 64 B; `Ival` `lo` at +0, `hi` at +64.
fn input_bytes(ty: Ty) -> u32 {
    match ty {
        Ty::Num | Ty::Bool | Ty::UBool => 64,
        Ty::Ival => 128,
    }
}

/// The input buffer's layout: the input cells `live` reads, ascending,
/// each one's type and byte offset (by type, `input_bytes`), and the
/// buffer's size.
fn input_layout<A: GraphArith>(g: &Graph<A>, live: &[bool]) -> (Vec<u32>, Vec<Ty>, Vec<u32>, u32) {
    let mut cells: Vec<u32> = (0..g.len() as NodeId)
        .filter(|id| live[*id as usize])
        .filter_map(|id| match g.get(id).op {
            Op::Cell(c) => Some(c),
            _ => None,
        })
        .collect();
    cells.sort_unstable();
    cells.dedup();
    let types: Vec<Ty> = cells.iter().map(|c| g.cell_kind(*c)).collect();
    let mut offsets: Vec<u32> = Vec::with_capacity(cells.len());
    let mut off = 0u32;
    for t in &types {
        offsets.push(off);
        off += input_bytes(*t);
    }
    (cells, types, offsets, off)
}

/// The output buffer's layout: each root's byte offset, booleans first (4
/// B), then 64-aligned numbers (64 B) and intervals (128 B); and the
/// buffer's size.
fn output_layout(kinds: &[Ty]) -> (Vec<u32>, u32) {
    let mut offsets: Vec<u32> = vec![0; kinds.len()];
    let mut next = 0u32;
    for (ri, k) in kinds.iter().enumerate() {
        if *k == Ty::Bool {
            offsets[ri] = next;
            next += 4;
        }
    }
    next = next.div_ceil(64) * 64;
    for (ri, k) in kinds.iter().enumerate() {
        match k {
            Ty::Num => {
                offsets[ri] = next;
                next += 64;
            }
            Ty::Ival => {
                offsets[ri] = next;
                next += 128;
            }
            Ty::Bool | Ty::UBool => {}
        }
    }
    (offsets, next.max(64))
}

/// THE EMISSION ORDER. First the call-outs, in ROUNDS: each round what its
/// calls read, then the calls, every one whose arguments no later call
/// computes (a kernel's hundred tile tests are three rounds), so that nothing
/// but the rounds' ends is live across a call. Then BATCHES of roots, each
/// one's unplaced cone depth-major while only ~`batch` roots' temporaries are
/// live (`llc`'s instruction selection keeps the block's order where it is
/// free to).
fn schedule<A: LlArith>(g: &Graph<A>, live: &[bool], roots: &[NodeId], batch: usize) -> Vec<NodeId> {
    // ALAP depth (consumers have larger ids; operands are strictly shallower,
    // so depth-major is a valid order) keeps shared live ranges short.
    let maxd = g.len() as u32;
    let mut depth = vec![maxd; g.len()];
    for id in (0..g.len() as NodeId).rev() {
        if !live[id as usize] {
            continue;
        }
        let d = depth[id as usize];
        for a in g.get(id).args.iter() {
            let e = &mut depth[*a as usize];
            *e = (*e).min(d.saturating_sub(1));
        }
    }
    // Per node, the rounds of calls it waits for; each round's calls.
    let mut after = vec![0usize; g.len()];
    let mut rounds: Vec<Vec<NodeId>> = Vec::new();
    for id in (0..g.len() as NodeId).filter(|id| live[*id as usize]) {
        let round = g.get(id).args.iter().map(|a| after[*a as usize]).max().unwrap_or(0);
        after[id as usize] = round;
        if A::calls_out(g, id) {
            rounds.resize(rounds.len().max(round + 1), Vec::new());
            rounds[round].push(id);
            after[id as usize] = round + 1;
        }
    }
    let mut seen = vec![false; g.len()];
    let mut order: Vec<NodeId> = Vec::new();
    let mut place = |of: &mut dyn Iterator<Item = NodeId>| {
        let mut mine: Vec<NodeId> = Vec::new();
        let mut stack: Vec<NodeId> = of.collect();
        while let Some(n) = stack.pop() {
            // (One seen is placed, by this batch or an earlier.)
            if !std::mem::replace(&mut seen[n as usize], true) {
                mine.push(n);
                stack.extend(g.get(n).args.iter());
            }
        }
        mine.sort_unstable_by_key(|id| (depth[*id as usize], *id));
        order.extend(mine);
    };
    for calls in &rounds {
        place(&mut calls.iter().flat_map(|c| g.get(*c).args.iter().copied()));
        calls.iter().for_each(|c| place(&mut std::iter::once(*c)));
    }
    for chunk in roots.chunks(batch) {
        place(&mut chunk.iter().copied());
    }
    order
}

/// A number plane: an SSA value or a literal (in every lane).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
enum Num {
    Reg(u32),
    I32(i32),
    /// A double, by its bits.
    Q(u64),
}

/// A boolean plane: an `<N x i1>` SSA value or a constant.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Mask {
    Reg(u32),
    Const(bool),
}

#[derive(Clone, Copy)]
enum Value {
    Num(Num),
    /// `[must, may]`: the lanes it holds on, those it is not known false on
    /// (`must` within `may`; decided, one plane twice: `exact`).
    Bool([Mask; 2]),
    /// `[lo, hi]`.
    Ival([Num; 2]),
    /// A call-out's result, in the buffer at this byte: a number, or (`true`)
    /// a decided boolean.
    Called(u32, bool),
}

/// A DECIDED boolean.
fn exact(m: Mask) -> Value {
    Value::Bool([m, m])
}

/// A root a kernel stores, and how it is read if it is a boolean.
#[derive(Clone, Copy)]
pub struct Root {
    pub node: NodeId,
    pub read: Read,
}

/// The planes of a boolean root that are read (so stored).
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Read {
    /// Where it MAY hold (a body's `live`).
    May,
    /// Where it MAY hold, and where it MUST if that is not the same
    /// (`Compiled::decided`): the error's logic (`transpile::gates`).
    Logic,
    /// Both (a row).
    Row,
}

impl From<NodeId> for Root {
    fn from(node: NodeId) -> Root {
        Root { node, read: Read::Row }
    }
}

/// A number plane as an operand.
fn n(v: Num) -> String {
    match v {
        Num::Reg(r) => format!("%v{r}"),
        Num::I32(c) => format!("splat (i32 {c})"),
        Num::Q(b) => format!("splat (double 0x{b:016X})"),
    }
}

/// An arithmetic's lanes and types.
trait LlArith: GraphArith {
    /// The number vector type.
    const NUM: &'static str;
    /// The boolean vector type.
    const MASK: &'static str;
    /// A boolean plane in memory (one bit a lane).
    const MASK_INT: &'static str;
    fn konst(lit: Self::Lit) -> Num;
    /// Is `id` computed by a call-out?
    fn calls_out(g: &Graph<Self>, id: NodeId) -> bool;
}

impl LlArith for Fixed {
    const NUM: &'static str = "<16 x i32>";
    const MASK: &'static str = "<16 x i1>";
    const MASK_INT: &'static str = "i16";
    fn konst(lit: i32) -> Num {
        Num::I32(lit)
    }
    fn calls_out(g: &Graph<Fixed>, id: NodeId) -> bool {
        let node = g.get(id);
        match node.op {
            Op::Mget | Op::TileFlagAt | Op::Sin => true,
            Op::Div => pow2_divisor(g, node.args[1]).is_none(),
            Op::Rem => pow2_modulus_mask(g, node.args[1]).is_none(),
            _ => false,
        }
    }
}

impl LlArith for Float {
    const NUM: &'static str = "<8 x double>";
    const MASK: &'static str = "<8 x i1>";
    const MASK_INT: &'static str = "i8";
    fn konst(lit: u64) -> Num {
        Num::Q(lit)
    }
    fn calls_out(g: &Graph<Float>, id: NodeId) -> bool {
        matches!(g.get(id).op, Op::Mget | Op::TileFlagAt | Op::Sin)
    }
}

/// A call-out (`callout::AsmCtx`'s function at `ctx`).
#[derive(Clone, Copy, PartialEq)]
enum Call {
    /// `(out, a, b)`: 16.16's `/`, `%`.
    Arith2(u32),
    /// `(out, a)`: `sin`.
    Arith1(u32),
    /// `(env, out, x, y)`.
    Mget,
    /// `(env, out_mask, x, y, w, h, flag)`, the box whole numbers.
    TileFlag(i32, i32, i32),
    /// `(env, out_mask, x, y, w, h, flag)`, the box per lane.
    TileFlagLanes(i32),
}

/// The emission: one node at a time into `body`, `%v` values.
struct Emit<'a, A: GraphArith> {
    g: &'a Graph<A>,
    vals: Vec<Option<Value>>,
    body: String,
    next: u32,
    cell_off: HashMap<u32, u32>,
    /// The call-outs' buffer's bytes so far; where in it each number an
    /// argument has been; the results in it loaded since the last call.
    buf: u32,
    args: HashMap<Num, u32>,
    loaded: HashMap<u32, u32>,
}

macro_rules! ins {
    ($e:expr, $($t:tt)*) => {{
        let v = $e.next;
        $e.next += 1;
        let _ = write!($e.body, "  %v{v} = ");
        let _ = writeln!($e.body, $($t)*);
        v
    }};
}

mod float;
mod parts;
pub use parts::{OverBudget, PartSize};

impl<A: LlArith> Emit<'_, A> {
    /// Node `id`'s value, a call-out's result loaded from the buffer (again
    /// after every call: held in a register across one, it would be stored
    /// and loaded too).
    fn value(&mut self, id: NodeId) -> Option<Value> {
        let v = self.vals[id as usize]?;
        let Value::Called(at, mask) = v else { return Some(v) };
        let reg = self.loaded.get(&at).copied().unwrap_or_else(|| {
            let p = self.at("%buf", at);
            let mut r = ins!(self, "load {}, ptr %v{p}, align 64", if mask { A::MASK_INT } else { A::NUM });
            if mask {
                r = ins!(self, "bitcast {} %v{r} to {}", A::MASK_INT, A::MASK);
            }
            self.loaded.insert(at, r);
            r
        });
        Some(if mask { exact(Mask::Reg(reg)) } else { Value::Num(Num::Reg(reg)) })
    }

    fn as_num(&mut self, id: NodeId) -> Result<Num> {
        match self.value(id) {
            Some(Value::Num(v)) => Ok(v),
            _ => bail!(
                "node {} is not a numeric value where one was needed; interval source: {}",
                crate::transpile::why::Explain::of(self.g).with_args(id),
                self.interval_source(id)
            ),
        }
    }

    /// The chain of interval operands that made `id` an interval (a select's
    /// arm; where no arm is, its condition).
    fn interval_source(&self, id: NodeId) -> String {
        let why = crate::transpile::why::Explain::of(self.g);
        let chain = why.chain(id, 64, |n| {
            let node = self.g.get(n);
            let from = if node.op == Op::Sel { 1 } else { 0 };
            node.args[from..].iter().copied().find(|&x| self.wide(x))
        });
        let last = self.g.get(chain[chain.len() - 1]);
        match last.op {
            Op::Sel if chain.len() <= 64 => format!("{} <- condition {}", why.show_chain(&chain), why.tree(last.args[0], 5)),
            _ => why.show_chain(&chain),
        }
    }

    fn as_bool(&mut self, id: NodeId) -> Result<[Mask; 2]> {
        match self.value(id) {
            Some(Value::Bool(b)) => Ok(b),
            _ => bail!("node {id} is not a boolean value where one was needed"),
        }
    }

    fn as_ival(&mut self, id: NodeId) -> Result<[Num; 2]> {
        match self.value(id) {
            Some(Value::Ival(i)) => Ok(i),
            Some(Value::Num(v)) => Ok([v, v]),
            _ => bail!("node {id} is not an interval where one was needed"),
        }
    }

    fn wide(&self, id: NodeId) -> bool {
        self.g.ty(id) == Ty::Ival
    }

    /// `base + off` (an input or output byte).
    fn at(&mut self, base: &str, off: u32) -> u32 {
        ins!(self, "getelementptr inbounds i8, ptr {base}, i64 {off}")
    }

    fn load(&mut self, off: u32) -> Num {
        let p = self.at("%inp", off);
        Num::Reg(ins!(self, "load {}, ptr %v{p}, align 1, !invariant.load !0", A::NUM))
    }

    /// The lane mask at input byte `off`.
    fn load_mask(&mut self, off: u32) -> Mask {
        let p = self.at("%inp", off);
        let bits = ins!(self, "load {}, ptr %v{p}, align 1, !invariant.load !0", A::MASK_INT);
        Mask::Reg(ins!(self, "bitcast {} %v{bits} to {}", A::MASK_INT, A::MASK))
    }

    /// A boolean plane as an integer operand.
    fn mask_bits(&mut self, m: Mask) -> String {
        match m {
            Mask::Const(b) => format!("{}", -(b as i32)),
            Mask::Reg(r) => format!("%v{}", ins!(self, "bitcast {} %v{r} to {}", A::MASK, A::MASK_INT)),
        }
    }

    /// Store the operand `v` of type `ty` at output byte `off`.
    fn store(&mut self, ty: &str, v: &str, off: u32) {
        let p = self.at("%outp", off);
        let _ = writeln!(self.body, "  store {ty} {v}, ptr %v{p}, align 1");
    }

    /// A boolean op of two planes.
    fn mbin(&mut self, op: &str, p: u32, q: u32) -> Mask {
        Mask::Reg(ins!(self, "{op} {} %v{p}, %v{q}", A::MASK))
    }

    // Constant planes fold by identities that hold in every lane (`x & 1 =
    // x`, `c ? t : t = t`, ...), so the folded kernel computes what the
    // unfolded one would.

    fn m_and(&mut self, p: Mask, q: Mask) -> Mask {
        match (p, q) {
            (Mask::Const(false), _) | (_, Mask::Const(false)) => Mask::Const(false),
            (Mask::Const(true), x) | (x, Mask::Const(true)) => x,
            (Mask::Reg(a), Mask::Reg(b)) if a == b => p,
            (Mask::Reg(a), Mask::Reg(b)) => self.mbin("and", a, b),
        }
    }

    fn m_or(&mut self, p: Mask, q: Mask) -> Mask {
        match (p, q) {
            (Mask::Const(true), _) | (_, Mask::Const(true)) => Mask::Const(true),
            (Mask::Const(false), x) | (x, Mask::Const(false)) => x,
            (Mask::Reg(a), Mask::Reg(b)) if a == b => p,
            (Mask::Reg(a), Mask::Reg(b)) => self.mbin("or", a, b),
        }
    }

    fn m_not(&mut self, p: Mask) -> Mask {
        match p {
            Mask::Const(b) => Mask::Const(!b),
            Mask::Reg(a) => Mask::Reg(ins!(self, "xor {} %v{a}, splat (i1 true)", A::MASK)),
        }
    }

    /// `~p & q`.
    fn m_andn(&mut self, p: Mask, q: Mask) -> Mask {
        let np = self.m_not(p);
        self.m_and(np, q)
    }

    fn m_xor(&mut self, p: Mask, q: Mask) -> Mask {
        match (p, q) {
            (Mask::Const(a), Mask::Const(b)) => Mask::Const(a != b),
            (Mask::Const(false), x) | (x, Mask::Const(false)) => x,
            (Mask::Const(true), x) | (x, Mask::Const(true)) => self.m_not(x),
            (Mask::Reg(a), Mask::Reg(b)) if a == b => Mask::Const(false),
            (Mask::Reg(a), Mask::Reg(b)) => self.mbin("xor", a, b),
        }
    }

    /// A boolean plane by plane, a decided one (`decided`: every operand is)
    /// once.
    fn planes(&mut self, decided: bool, mut f: impl FnMut(&mut Self, usize) -> Mask) -> Value {
        let must = f(self, 0);
        Value::Bool([must, if decided { must } else { f(self, 1) }])
    }

    /// `c ? t : f`, one boolean plane.
    fn m_sel(&mut self, c: Mask, t: Mask, f: Mask) -> Mask {
        match (c, t, f) {
            (Mask::Const(true), t, _) => t,
            (Mask::Const(false), _, f) => f,
            (_, t, f) if t == f => t,
            (c, Mask::Const(true), Mask::Const(false)) => c,
            (c, Mask::Const(false), Mask::Const(true)) => self.m_not(c),
            (c, Mask::Const(true), f) => self.m_or(c, f),
            (c, Mask::Const(false), f) => self.m_andn(c, f),
            (c, t, Mask::Const(true)) => {
                let nc = self.m_not(c);
                self.m_or(nc, t)
            }
            (c, t, Mask::Const(false)) => self.m_and(c, t),
            (Mask::Reg(c), Mask::Reg(t), Mask::Reg(f)) => Mask::Reg(ins!(self, "select {} %v{c}, {} %v{t}, {} %v{f}", A::MASK, A::MASK, A::MASK)),
        }
    }

    /// The lanes `[must, may]` is decided on.
    fn known(&mut self, [must, may]: [Mask; 2]) -> Mask {
        if must == may {
            return Mask::Const(true);
        }
        let never = self.m_not(may);
        self.m_or(must, never)
    }

    /// `c ? t : f` on a number plane.
    fn n_sel(&mut self, c: Mask, t: Num, f: Num) -> Num {
        match c {
            Mask::Const(true) => t,
            Mask::Const(false) => f,
            _ if t == f => t,
            Mask::Reg(c) => Num::Reg(ins!(self, "select {} %v{c}, {} {}, {} {}", A::MASK, A::NUM, n(t), A::NUM, n(f))),
        }
    }

    /// A slot of the buffer: a value's bytes.
    fn slot(&mut self) -> u32 {
        self.buf += 64;
        self.buf - 64
    }

    /// A call-out: its number arguments and its result (`Value::Called`)
    /// through the buffer.
    fn call(&mut self, call: Call, args: &[Num]) -> Value {
        for &a in args {
            if !self.args.contains_key(&a) {
                let at = self.slot();
                self.args.insert(a, at);
                let p = self.at("%buf", at);
                let _ = writeln!(self.body, "  store {} {}, ptr %v{p}, align 64", A::NUM, n(a));
            }
        }
        let res = self.slot();
        let mut bufs = vec![self.at("%buf", res)];
        for a in args {
            bufs.push(self.at("%buf", self.args[a]));
        }
        let (ctx_off, mask) = match call {
            Call::Arith2(o) | Call::Arith1(o) => (o, false),
            Call::Mget => (CTX_MGET, false),
            Call::TileFlag(..) => (CTX_TILE, true),
            Call::TileFlagLanes(_) => (CTX_TILE_LANES, true),
        };
        let fp_at = self.at("%ctx", ctx_off);
        let fp = ins!(self, "load ptr, ptr %v{fp_at}, align 8, !invariant.load !0");
        let mut params = Vec::new();
        if !matches!(call, Call::Arith2(_) | Call::Arith1(_)) {
            let env_at = self.at("%ctx", CTX_ENV);
            let env = ins!(self, "load ptr, ptr %v{env_at}, align 8, !invariant.load !0");
            params.push(format!("ptr %v{env}"));
        }
        params.extend(bufs.into_iter().map(|b| format!("ptr %v{b}")));
        match call {
            Call::TileFlag(w, h, flag) => params.extend([format!("i32 {w}"), format!("i32 {h}"), format!("i32 {flag}")]),
            Call::TileFlagLanes(flag) => params.push(format!("i32 {flag}")),
            _ => {}
        }
        let _ = writeln!(self.body, "  call void %v{fp}({})", params.join(", "));
        self.loaded.clear();
        Value::Called(res, mask)
    }

    /// The ops every arithmetic lowers alike (the boolean layer, selects,
    /// interval ends, pass-throughs, the map's call-outs);
    /// `None` for the arithmetic's own.
    fn lower_common(&mut self, id: NodeId) -> Result<Option<Value>> {
        let node = self.g.get(id);
        let a = node.args.clone();
        Ok(Some(match &node.op {
            Op::Const(lo, hi) if lo == hi => Value::Num(A::konst(*lo)),
            Op::Const(lo, hi) => Value::Ival([A::konst(*lo), A::konst(*hi)]),
            Op::Cell(c) => {
                let off = *self.cell_off.get(c).expect("input cell offset assigned before lowering");
                match self.g.cell_kind(*c) {
                    Ty::Num => Value::Num(self.load(off)),
                    Ty::Bool => exact(self.load_mask(off)),
                    Ty::UBool => {
                        let must = self.load_mask(off);
                        Value::Bool([must, self.load_mask(off + 2)])
                    }
                    Ty::Ival => {
                        let lo = self.load(off);
                        Value::Ival([lo, self.load(off + 64)])
                    }
                }
            }
            Op::Eq if self.g.ty(a[0]).is_bool() => {
                let (p, q) = (self.as_bool(a[0])?, self.as_bool(a[1])?);
                let x = self.m_xor(p[0], q[0]);
                let same = self.m_not(x);
                if p[0] == p[1] && q[0] == q[1] {
                    return Ok(Some(exact(same)));
                }
                let (kp, kq) = (self.known(p), self.known(q));
                let known = self.m_and(kp, kq);
                let must = self.m_and(same, known);
                let unknown = self.m_not(known);
                Value::Bool([must, self.m_or(same, unknown)])
            }
            Op::Known if self.g.ty(a[0]).is_bool() => {
                let b = self.as_bool(a[0])?;
                exact(self.known(b))
            }
            Op::ConstBool(b) => exact(Mask::Const(*b)),
            Op::UnknownBool(_) => Value::Bool([Mask::Const(false), Mask::Const(true)]),
            Op::Mget => {
                let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                self.call(Call::Mget, &[x, y])
            }
            Op::TileFlagAt => {
                let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                let (wv, hv, fv) = (self.as_num(a[2])?, self.as_num(a[3])?, self.as_num(a[4])?);
                let flag = literal_i16::<A>(id, fv, "flag")?;
                if matches!(wv, Num::Reg(_)) || matches!(hv, Num::Reg(_)) {
                    self.call(Call::TileFlagLanes(flag), &[x, y, wv, hv])
                } else {
                    let (w, h) = (literal_i16::<A>(id, wv, "width")?, literal_i16::<A>(id, hv, "height")?);
                    self.call(Call::TileFlag(w, h, flag), &[x, y])
                }
            }
            Op::UnknownNum { .. } => bail!("node {}: an unknown number reached the kernel", id),
            Op::Not => {
                let b = self.as_bool(a[0])?;
                self.planes(b[0] == b[1], |e, k| e.m_not(b[1 - k]))
            }
            op @ (Op::And | Op::Or) => {
                let (p, q) = (self.as_bool(a[0])?, self.as_bool(a[1])?);
                let and = matches!(op, Op::And);
                self.planes(p[0] == p[1] && q[0] == q[1], |e, k| if and { e.m_and(p[k], q[k]) } else { e.m_or(p[k], q[k]) })
            }
            Op::Lo | Op::Hi => {
                if self.wide(a[0]) {
                    let iv = self.as_ival(a[0])?;
                    Value::Num(iv[if matches!(node.op, Op::Lo) { 0 } else { 1 }])
                } else {
                    Value::Num(self.as_num(a[0])?)
                }
            }
            Op::Sel => {
                // A lane that holds its condition undecided is in error
                // (`trace::error`): either plane.
                let cv = self.as_bool(a[0])?[0];
                match self.g.ty(id) {
                    Ty::Bool | Ty::UBool => {
                        let (t, f) = (self.as_bool(a[1])?, self.as_bool(a[2])?);
                        self.planes(t[0] == t[1] && f[0] == f[1], |e, k| e.m_sel(cv, t[k], f[k]))
                    }
                    Ty::Ival => {
                        let (t, f) = (self.as_ival(a[1])?, self.as_ival(a[2])?);
                        let lo = self.n_sel(cv, t[0], f[0]);
                        Value::Ival([lo, self.n_sel(cv, t[1], f[1])])
                    }
                    Ty::Num => {
                        let (t, f) = (self.as_num(a[1])?, self.as_num(a[2])?);
                        Value::Num(self.n_sel(cv, t, f))
                    }
                }
            }
            Op::Span => Value::Ival([self.as_ival(a[0])?[0], self.as_ival(a[1])?[1]]),
            Op::Restrict(..) => match self.vals[a[0] as usize] {
                Some(v) => v,
                None => bail!("node {}: its operand was not lowered", id),
            },
            _ => return Ok(None),
        }))
    }
}

/// A literal lane value as a whole number (`tile_flag_at`'s box and flag).
fn literal_i16<A: GraphArith>(id: NodeId, v: Num, what: &str) -> Result<i32> {
    let w = match v {
        Num::I32(raw) => celeste_core::pico8_num::Pico8Num::from_raw(raw).as_i16(),
        Num::Q(bits) => celeste_core::lua_f64::LuaF64::new(f64::from_bits(bits)).and_then(celeste_core::lua_f64::LuaF64::as_i16),
        Num::Reg(_) => bail!("node {id}: tile_flag's {what} must be an exact constant"),
    };
    w.map(i32::from).ok_or_else(|| anyhow::anyhow!("node {id}: tile_flag's {what} {v:?} is not a whole number"))
}

/// What an interval compare compares: the ends farthest from holding where
/// it MUST hold, the nearest where it MAY.
fn ival_ends<A: GraphArith>(op: &Op<A>, a: [Num; 2], b: [Num; 2]) -> [(Num, Num); 2] {
    let (must, may) = ((a[1], b[0]), (a[0], b[1]));
    if matches!(op, Op::Lt | Op::Le) { [must, may] } else { [may, must] }
}

/// The `s` of a division by `2^s` a kernel computes inline.
fn pow2_divisor(g: &Graph<Fixed>, id: NodeId) -> Option<u8> {
    match g.point(id).map(Fixed::lit) {
        Some(lo) if lo > 0 && (lo as u32).is_power_of_two() => {
            let m = (lo as u32).trailing_zeros();
            (16..=30).contains(&m).then(|| (m - 16) as u8)
        }
        _ => None,
    }
}

/// The mask of a modulus a kernel computes inline.
fn pow2_modulus_mask(g: &Graph<Fixed>, id: NodeId) -> Option<i32> {
    g.point(id).map(Fixed::lit).filter(|&lo| lo > 0 && (lo as u32).is_power_of_two()).map(|lo| lo - 1)
}

const STEP: i32 = 1 << 16;
const FLR_MASK: i32 = 0xffff_0000u32 as i32;

impl Emit<'_, Fixed> {
    fn ibin(&mut self, op: &str, a: Num, b: Num) -> Num {
        Num::Reg(ins!(self, "{op} <16 x i32> {}, {}", n(a), n(b)))
    }

    fn intrinsic(&mut self, f: &str, a: Num, b: Num) -> Num {
        Num::Reg(ins!(self, "call <16 x i32> @llvm.{f}.v16i32(<16 x i32> {}, <16 x i32> {})", n(a), n(b)))
    }

    /// A signed (or `eq`) compare.
    fn cmp(&mut self, pred: &str, a: Num, b: Num) -> Mask {
        Mask::Reg(ins!(self, "icmp {pred} <16 x i32> {}, {}", n(a), n(b)))
    }

    fn neg(&mut self, a: Num) -> Num {
        self.ibin("sub", Num::I32(0), a)
    }

    /// `vpabsd`: `abs(MIN)` is `MIN`.
    fn abs(&mut self, a: Num) -> Num {
        Num::Reg(ins!(self, "call <16 x i32> @llvm.abs.v16i32(<16 x i32> {}, i1 false)", n(a)))
    }

    fn flr(&mut self, a: Num) -> Num {
        self.ibin("and", a, Num::I32(FLR_MASK))
    }

    /// 16.16 multiply: the 64-bit product's bits 16..48.
    fn mul(&mut self, a: Num, b: Num) -> Num {
        let wa = ins!(self, "sext <16 x i32> {} to <16 x i64>", n(a));
        let wb = ins!(self, "sext <16 x i32> {} to <16 x i64>", n(b));
        let p = ins!(self, "mul <16 x i64> %v{wa}, %v{wb}");
        let s = ins!(self, "ashr <16 x i64> %v{p}, splat (i64 16)");
        Num::Reg(ins!(self, "trunc <16 x i64> %v{s} to <16 x i32>"))
    }

    /// PICO-8 `x / 2^s` (raw divisor `2^(16+s)`, `0 <= s <= 14`):
    /// `Pico8Num`'s division TRUNCATES toward zero and never saturates for
    /// these divisors, so it is the arithmetic shift of `x`
    /// biased by `2^s - 1` where `x` is negative.
    fn div_pow2(&mut self, x: Num, s: u8) -> Num {
        if s == 0 {
            return x;
        }
        let sign = self.ibin("ashr", x, Num::I32(31));
        let bias = self.ibin("lshr", sign, Num::I32(32 - s as i32));
        let biased = self.ibin("add", x, bias);
        self.ibin("ashr", biased, Num::I32(s as i32))
    }

    fn pos_const_scalar(&self, id: NodeId) -> Option<i32> {
        self.g.point(id).map(Fixed::lit).filter(|&lo| lo > 0)
    }

    /// Did `a + b` (`a - b`) wrap into `r`: the sign of `(a^r)&(b^r)`
    /// (`(a^b)&(a^r)`), as a plane whose sign bit is set where it did.
    fn wrap_bits(&mut self, sub: bool, a: Num, b: Num, r: Num) -> Num {
        let (x, y) = if sub { (self.ibin("xor", a, b), self.ibin("xor", a, r)) } else { (self.ibin("xor", a, r), self.ibin("xor", b, r)) };
        self.ibin("and", x, y)
    }

    /// `Op::NoWrap` of `+`/`-` with result `r`, neither operand a literal.
    fn arith_no_wrap(&mut self, sub: bool, a: [Num; 2], b: [Num; 2], r: [Num; 2], wide: bool) -> Mask {
        let any = if wide {
            let (bl, bh) = if sub { (b[1], b[0]) } else { (b[0], b[1]) };
            let ol = self.wrap_bits(sub, a[0], bl, r[0]);
            let oh = self.wrap_bits(sub, a[1], bh, r[1]);
            self.ibin("or", ol, oh)
        } else {
            self.wrap_bits(sub, a[0], b[0], r[0])
        };
        self.cmp("sge", any, Num::I32(0))
    }

    /// `Op::NoWrap` of a one-operand operation whose operand's ends are `a`:
    /// `lo >= fits.0` and `hi <= fits.1`.
    fn one_operand_no_wrap(&mut self, a: [Num; 2], fits: (i32, i32)) -> Mask {
        let lo = if fits.0 == i32::MIN { Mask::Const(true) } else { self.cmp("sge", a[0], Num::I32(fits.0)) };
        let hi = if fits.1 == i32::MAX { Mask::Const(true) } else { self.cmp("sle", a[1], Num::I32(fits.1)) };
        self.m_and(lo, hi)
    }

    /// `zi_abs`: non-negative / non-positive / straddling.
    fn ival_abs(&mut self, a: [Num; 2]) -> [Num; 2] {
        let pos = self.cmp("sge", a[0], Num::I32(0));
        let neg = self.cmp("sle", a[1], Num::I32(0));
        let al = self.abs(a[0]);
        let ah = self.abs(a[1]);
        let mx = self.intrinsic("smax", al, ah);
        let lo = self.n_sel(neg, ah, Num::I32(0));
        let hi = self.n_sel(neg, al, mx);
        [self.n_sel(pos, a[0], lo), self.n_sel(pos, a[1], hi)]
    }

    /// `zi_fork_flr`: the `c`-th floor from the low end's, clipped, and
    /// whether the interval reaches it.
    fn fork_flr(&mut self, a: [Num; 2], c: u8) -> ([Num; 2], Mask) {
        let fl = self.flr(a[0]);
        let base = if c == 0 { fl } else { self.ibin("add", fl, Num::I32(STEP.wrapping_mul(c as i32))) };
        let top = self.ibin("add", base, Num::I32(STEP - 1));
        let hi = self.intrinsic("smin", a[1], top);
        if c == 0 {
            ([a[0], hi], Mask::Const(true))
        } else {
            let fh = self.flr(a[1]);
            let lo = self.intrinsic("smax", a[0], base);
            ([lo, hi], self.cmp("sle", base, fh))
        }
    }

    /// `zi_cmp`: the compare `pred` of two intervals.
    fn ival_cmp(&mut self, op: &Op<Fixed>, pred: &str, a: [Num; 2], b: [Num; 2]) -> [Mask; 2] {
        let [must, may] = ival_ends(op, a, b);
        [self.cmp(pred, must.0, must.1), self.cmp(pred, may.0, may.1)]
    }

    fn lower_node(&mut self, id: NodeId) -> Result<()> {
        if let Some(v) = self.lower_common(id)? {
            self.vals[id as usize] = Some(v);
            return Ok(());
        }
        let node = self.g.get(id);
        let a = node.args.clone();
        let val = match &node.op {
            op @ (Op::Add | Op::Sub | Op::Min | Op::Max) => {
                let f = |e: &mut Self, x: Num, y: Num| match op {
                    Op::Add => e.ibin("add", x, y),
                    Op::Sub => e.ibin("sub", x, y),
                    Op::Min => e.intrinsic("smin", x, y),
                    _ => e.intrinsic("smax", x, y),
                };
                if self.wide(a[0]) || self.wide(a[1]) {
                    let (x, y) = (self.as_ival(a[0])?, self.as_ival(a[1])?);
                    // Ends cross for `-`: [x.lo - y.hi, x.hi - y.lo].
                    let (yl, yh) = if matches!(op, Op::Sub) { (y[1], y[0]) } else { (y[0], y[1]) };
                    let lo = f(self, x[0], yl);
                    Value::Ival([lo, f(self, x[1], yh)])
                } else {
                    let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                    Value::Num(f(self, x, y))
                }
            }
            Op::Mul => {
                if self.wide(a[0]) || self.wide(a[1]) {
                    let (ivn, scn) = if self.wide(a[0]) { (a[0], a[1]) } else { (a[1], a[0]) };
                    if self.wide(scn) {
                        bail!("node {}: Mul of two intervals is not modelled", id);
                    }
                    if self.pos_const_scalar(scn).is_none() {
                        bail!("node {}: interval Mul by a non-positive / non-constant scalar is not modelled", id);
                    }
                    let iv = self.as_ival(ivn)?;
                    let s = self.as_num(scn)?;
                    let lo = self.mul(iv[0], s);
                    Value::Ival([lo, self.mul(iv[1], s)])
                } else {
                    let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                    Value::Num(self.mul(x, y))
                }
            }
            Op::Div if self.wide(a[0]) => {
                if self.pos_const_scalar(a[1]).is_none() {
                    bail!("node {}: interval Div by a non-positive / non-constant scalar is not modelled", id);
                }
                let iv = self.as_ival(a[0])?;
                if let Some(sh) = pow2_divisor(self.g, a[1]) {
                    let lo = self.div_pow2(iv[0], sh);
                    Value::Ival([lo, self.div_pow2(iv[1], sh)])
                } else {
                    let s = self.as_num(a[1])?;
                    let ends = iv.map(|end| {
                        self.vals[id as usize] = Some(self.call(Call::Arith2(CTX_DIV), &[end, s]));
                        self.as_num(id)
                    });
                    let [lo, hi] = ends;
                    Value::Ival([lo?, hi?])
                }
            }
            Op::Neg => {
                if self.wide(a[0]) {
                    let iv = self.as_ival(a[0])?;
                    let lo = self.neg(iv[1]);
                    Value::Ival([lo, self.neg(iv[0])])
                } else {
                    let x = self.as_num(a[0])?;
                    Value::Num(self.neg(x))
                }
            }
            Op::Abs => {
                if self.wide(a[0]) {
                    let iv = self.as_ival(a[0])?;
                    Value::Ival(self.ival_abs(iv))
                } else {
                    let x = self.as_num(a[0])?;
                    Value::Num(self.abs(x))
                }
            }
            Op::Flr => {
                let iv = self.as_ival(a[0])?;
                Value::Num(self.flr(iv[0]))
            }
            op @ (Op::Lt | Op::Le | Op::Gt | Op::Ge) => {
                let pred = match op {
                    Op::Lt => "slt",
                    Op::Le => "sle",
                    Op::Gt => "sgt",
                    _ => "sge",
                };
                if self.wide(a[0]) || self.wide(a[1]) {
                    let (x, y) = (self.as_ival(a[0])?, self.as_ival(a[1])?);
                    Value::Bool(self.ival_cmp(op, pred, x, y))
                } else {
                    let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                    exact(self.cmp(pred, x, y))
                }
            }
            Op::Eq => {
                if self.wide(a[0]) || self.wide(a[1]) {
                    // As `Graph::compare`: it holds on two points alike, and
                    // may unless they are disjoint.
                    let (x, y) = (self.as_ival(a[0])?, self.as_ival(a[1])?);
                    let xs = self.cmp("eq", x[0], x[1]);
                    let ys = self.cmp("eq", y[0], y[1]);
                    let both = self.m_and(xs, ys);
                    let lo_eq = self.cmp("eq", x[0], y[0]);
                    let must = self.m_and(both, lo_eq);
                    let d1 = self.cmp("sle", x[0], y[1]);
                    let d2 = self.cmp("sle", y[0], x[1]);
                    Value::Bool([must, self.m_and(d1, d2)])
                } else {
                    let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                    exact(self.cmp("eq", x, y))
                }
            }
            Op::Known => {
                let inner = a[0];
                if let Op::Flr = self.g.get(inner).op {
                    let src = self.g.get(inner).args[0];
                    if self.wide(src) {
                        let iv = self.as_ival(src)?;
                        let (fl, fh) = (self.flr(iv[0]), self.flr(iv[1]));
                        self.vals[id as usize] = Some(exact(self.cmp("eq", fl, fh)));
                        return Ok(());
                    }
                }
                match self.g.ty(inner) {
                    Ty::Bool | Ty::UBool => unreachable!("a boolean's `Known` is `lower_common`'s"),
                    Ty::Ival => {
                        let iv = self.as_ival(inner)?;
                        exact(self.cmp("eq", iv[0], iv[1]))
                    }
                    Ty::Num => exact(Mask::Const(true)),
                }
            }
            Op::Frag(Cut::Floors | Cut::Ints, c) | Op::FragOk(Cut::Floors, c) => {
                let iv = self.as_ival(a[0])?;
                let (frag, ok) = self.fork_flr(iv, *c);
                match node.op {
                    Op::FragOk(..) => exact(ok),
                    Op::Frag(Cut::Ints, _) => Value::Num(frag[0]),
                    _ => Value::Ival(frag),
                }
            }
            Op::ForkOk(Cut::Floors, ways) => {
                let iv = self.as_ival(a[0])?;
                let (fl, fh) = (self.flr(iv[0]), self.flr(iv[1]));
                let top = self.ibin("add", fl, Num::I32(STEP.wrapping_mul(*ways as i32 - 1)));
                exact(self.cmp("sle", fh, top))
            }
            Op::NoWrap => {
                let x = a[0];
                let xn = self.g.get(x);
                let ok = match (graph::one_operand(self.g, x), &xn.op) {
                    (_, op) if !matches!(op, Op::Add | Op::Sub | Op::Neg | Op::Abs | Op::Mul | Op::Div) => Mask::Const(true),
                    (Some(graph::OneOperand { fits: None, .. }), _) => Mask::Const(false),
                    (Some(graph::OneOperand { operand, fits: Some(fits) }), _) => {
                        let ends = self.as_ival(xn.args[operand])?;
                        self.one_operand_no_wrap(ends, fits)
                    }
                    (None, op @ (Op::Add | Op::Sub)) => {
                        let (p, q) = (xn.args[0], xn.args[1]);
                        let (ip, iq, ir) = (self.as_ival(p)?, self.as_ival(q)?, self.as_ival(x)?);
                        self.arith_no_wrap(matches!(op, Op::Sub), ip, iq, ir, self.wide(x))
                    }
                    (None, op) => bail!(
                        "node {}: NoWrap of {:?} with no literal operand (`{}`) is not modelled: no kernel computes whether it overflows",
                        id,
                        op,
                        crate::transpile::why::Explain::of(self.g).tree(x, 2)
                    ),
                };
                exact(ok)
            }
            Op::Div if pow2_divisor(self.g, a[1]).is_some() => {
                let sh = pow2_divisor(self.g, a[1]).expect("guarded");
                let x = self.as_num(a[0])?;
                Value::Num(self.div_pow2(x, sh))
            }
            Op::Rem if !self.wide(a[0]) && pow2_modulus_mask(self.g, a[1]).is_some() => {
                let mask = pow2_modulus_mask(self.g, a[1]).expect("guarded");
                let x = self.as_num(a[0])?;
                Value::Num(self.ibin("and", x, Num::I32(mask)))
            }
            Op::Div | Op::Rem => {
                let (x, y) = (self.as_num(a[0])?, self.as_num(a[1])?);
                self.call(Call::Arith2(if matches!(node.op, Op::Div) { CTX_DIV } else { CTX_REM }), &[x, y])
            }
            Op::Sin => {
                let x = self.as_num(a[0])?;
                self.call(Call::Arith1(CTX_SIN), &[x])
            }
            other => bail!("node {}: op {:?} is not supported by the LLVM backend", id, other),
        };
        self.vals[id as usize] = Some(val);
        Ok(())
    }
}

/// 16.16's kernel: its layouts and its IR (`GraphArith::compile_kernel`).
pub fn compile_fixed(g: &Graph<Fixed>, roots: &[Root], sym: &str, cut: PartSize) -> Result<(Compiled, String)> {
    compile_with(g, roots, sym, false, cut, |e, id| e.lower_node(id))
}

/// The doubles' kernel, its body over two halves of eight lanes.
pub fn compile_float(g: &Graph<Float>, roots: &[Root], sym: &str, cut: PartSize) -> Result<(Compiled, String)> {
    compile_with(g, roots, sym, true, cut, |e, id| e.lower_node_f64(id))
}

/// The kernel computing `roots` of `g` as the function `sym`, its layouts
/// and its IR (the text digest and frame are `jit::build`'s, unset here).
pub fn compile<A: GraphArith>(g: &Graph<A>, roots: &[Root], sym: &str) -> Result<(Compiled, String)> {
    A::compile_kernel(g, roots, sym, PartSize::KERNELS)
}

/// `compile`, the body cut into parts by `cut` (`PartSize::KERNELS`: the
/// kernels'; `WHOLE`: never, `bench kernels`' comparison; the tests cut
/// every kernel into parts of one instruction).
pub fn compile_cut<A: GraphArith>(g: &Graph<A>, roots: &[Root], sym: &str, cut: PartSize) -> Result<(Compiled, String)> {
    A::compile_kernel(g, roots, sym, cut)
}

/// `compile` with the arithmetic's lowering (`lower`, one node), lane
/// layout (`halves`) and cut into parts (`size`).
fn compile_with<A: LlArith>(g: &Graph<A>, roots: &[Root], sym: &str, halves: bool, size: PartSize, mut lower: impl FnMut(&mut Emit<'_, A>, NodeId) -> Result<()>) -> Result<(Compiled, String)> {
    let nodes: Vec<NodeId> = roots.iter().map(|r| r.node).collect();
    let live = g.reachable(&nodes);
    let (cells, input_types, input_offsets, input_bytes) = input_layout(g, &live);
    let cell_off: HashMap<u32, u32> = cells.iter().zip(&input_offsets).map(|(c, o)| (*c, *o)).collect();
    let mut e = Emit { g, vals: vec![None; g.len()], body: String::new(), next: 0, cell_off, buf: 0, args: HashMap::new(), loaded: HashMap::new() };
    let root_kinds: Vec<Ty> = nodes.iter().map(|n| if g.ty(*n) == Ty::UBool { Ty::Bool } else { g.ty(*n) }).collect();
    let (root_offsets, out_bytes) = output_layout(&root_kinds);
    let mut decided = vec![false; nodes.len()];
    let mut root_at: HashMap<NodeId, Vec<usize>> = HashMap::new();
    for (ri, n) in nodes.iter().enumerate() {
        root_at.entry(*n).or_default().push(ri);
    }
    for id in schedule(g, &live, &nodes, 4) {
        lower(&mut e, id)?;
        // Each root's store goes right after its node.
        for &ri in root_at.get(&id).map(Vec::as_slice).unwrap_or(&[]) {
            let off = root_offsets[ri];
            match root_kinds[ri] {
                Ty::Num => {
                    let v = e.as_num(id)?;
                    e.store(A::NUM, &n(v), off);
                }
                Ty::Ival => {
                    let [lo, hi] = e.as_ival(id)?;
                    e.store(A::NUM, &n(lo), off);
                    e.store(A::NUM, &n(hi), off + 64);
                }
                Ty::Bool | Ty::UBool => {
                    let [must, may] = e.as_bool(id)?;
                    decided[ri] = must == may;
                    if roots[ri].read == Read::Row || roots[ri].read == Read::Logic && !decided[ri] {
                        let must = e.mask_bits(must);
                        e.store(A::MASK_INT, &must, off);
                    }
                    let may = e.mask_bits(may);
                    e.store(A::MASK_INT, &may, off + 2);
                }
            }
        }
    }
    // A large body in parts (`parts`), its crossing values past the roots.
    let (ll, out_bytes) = match parts::cut(sym, &e.body, out_bytes, size)? {
        parts::Body::Whole(body) => (module(sym, &body, e.buf, halves.then_some((input_bytes, out_bytes)), ""), out_bytes),
        parts::Body::Parts(c) => (module(sym, &c.calls, e.buf, halves.then_some((input_bytes, c.out_bytes)), &c.parts), c.out_bytes),
    };
    let compiled = Compiled {
        text_digest: 0,
        input_cells: cells,
        input_offsets,
        input_types,
        input_bytes,
        n_roots: roots.len(),
        root_offsets,
        out_bytes,
        root_kinds,
        decided,
        name: sym.to_string(),
        frame_bytes: 0,
        halves,
    };
    Ok((compiled, ll))
}

/// The module: the kernel `sym(in, out, ctx)` around `body` (with call-outs,
/// their buffer of `buf` bytes; with `halves`, the loop over the two
/// halves, each buffer's size its step), then the functions `fns` it calls
/// (a cut kernel's parts, `parts::cut`).
fn module(sym: &str, body: &str, buf: u32, halves: Option<(u32, u32)>, fns: &str) -> String {
    let mut ll = String::with_capacity(body.len() + 1024);
    let _ = writeln!(ll, "source_filename = \"{sym}\"\ntarget triple = \"x86_64-unknown-linux-gnu\"\n");
    let (inp, outp) = if halves.is_some() { ("%in0", "%out0") } else { ("%inp", "%outp") };
    let _ = writeln!(ll, "define void @{sym}(ptr noalias readonly {inp}, ptr noalias {outp}, ptr readonly %ctx) #0 {{\nentry:");
    if buf > 0 || !fns.is_empty() {
        let _ = writeln!(ll, "  %buf = alloca [{buf} x i8], align 64");
    }
    match halves {
        None => {
            ll.push_str(body);
            ll.push_str("  ret void\n}\n");
        }
        Some((ib, ob)) => {
            let _ = writeln!(ll, "  br label %half\nhalf:");
            let _ = writeln!(ll, "  %h = phi i32 [ 0, %entry ], [ %h1, %half ]");
            let _ = writeln!(ll, "  %inp = phi ptr [ %in0, %entry ], [ %in1, %half ]");
            let _ = writeln!(ll, "  %outp = phi ptr [ %out0, %entry ], [ %out1, %half ]");
            ll.push_str(body);
            let _ = writeln!(ll, "  %in1 = getelementptr inbounds i8, ptr %inp, i64 {ib}");
            let _ = writeln!(ll, "  %out1 = getelementptr inbounds i8, ptr %outp, i64 {ob}");
            let _ = writeln!(ll, "  %h1 = add i32 %h, 1\n  %again = icmp ult i32 %h1, 2\n  br i1 %again, label %half, label %done\ndone:\n  ret void\n}}");
        }
    }
    ll.push_str(fns);
    let _ = writeln!(ll, "\nattributes #0 = {{ nounwind \"min-legal-vector-width\"=\"512\" \"frame-pointer\"=\"none\" }}\n!0 = !{{}}");
    if !fns.is_empty() {
        let _ = writeln!(ll, "attributes #1 = {{ noinline nounwind \"min-legal-vector-width\"=\"512\" \"frame-pointer\"=\"none\" }}");
    }
    ll
}
