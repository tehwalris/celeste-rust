//! The graph IR: one traced frame as a pure, hash-consed DAG of `(op,
//! [operand ids])` over input cells and literals. It describes ONE lane and
//! has no effects (a body's `live` and `error` are boolean nodes). Every node
//! has a lane TYPE (`Ty`: a boolean, a number, an interval), set by its op's
//! signature (`Graph::type_of`) and an input cell's kind.

use celeste_core::arith::{Arithmetic, Fixed};
use celeste_core::pico8_num::Pico8Num;

pub use super::garith::GraphArith;

pub type NodeId = u32;

/// In a `splits` vector: leave this fork standing.
pub const OPEN: u8 = u8::MAX;

/// The image of a node a rebuild did not build (`Graph::rebuild_into`).
/// Deliberately not 0: an out-of-range id panics in `Graph::get`, where
/// node 0 would quietly be some unrelated constant.
pub const UNBUILT: NodeId = NodeId::MAX;

/// OR-ed into a `splits` fragment index: that fragment with validity TRUE, for
/// a DEAD fork whose fragments all give the same row (the OR of their
/// validities is the lane covered).
pub const ANY_VALID: u8 = 0x80;

/// What a `Pin` reads its input as: a number (a point, or a literal
/// interval `[lo, hi]`, as literals: `Arithmetic::Lit`) or a boolean.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub enum Pinned<A: Arithmetic> {
    Num(A::Lit, A::Lit),
    Bool(bool),
}

/// The op vocabulary: one variant per MEANING, not per emitted form.
#[derive(Clone, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub enum Op<A: Arithmetic> {
    // Leaves.
    /// A literal: low and high bounds as `A::Lit` (raw 16.16, a double's
    /// bits: raw so `Op` is `Hash`); an exact literal is `Const(x, x)`.
    Const(A::Lit, A::Lit),
    ConstBool(bool),
    Cell(u32),

    // number -> number
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Neg,
    Abs,
    Flr,
    Sin,
    Min,
    Max,
    /// `Span(lo, hi)`: from `lo`'s low to `hi`'s high bound, for a widening
    /// with per-lane bounds (a fruit's bob band); containment is the widening's
    /// own error.
    Span,
    /// `Restrict(lo, hi)(x)`: `x`, ASSUMED to lie in `[lo, hi]` (inclusive). A
    /// bounded kernel input enters the body only through one, so the range
    /// analyses take the range from this node, never from a seeded environment.
    /// The kernel computes `x` unchanged; the assumption is the node's OWN
    /// ERROR on the raw operand, charged to every outcome of the frame (a
    /// comparison the range decided no longer reads the node).
    Restrict(A::Lit, A::Lit),
    /// `Pin(c)(x)`: the input `x` ASSUMED to lie in the constant `c`, the twin
    /// of `Restrict` that DISCONNECTS its input: every USE of the input reads
    /// `c`, so the node has no data output and exists for its check (an error
    /// of the whole frame). A shape's lattice constants enter a kernel this way,
    /// and so do inputs read as a literal range so that lanes merge across it (a
    /// fly fruit's `spd.y`/`rem.y`, a platform's `rem.x`).
    Pin(Pinned<A>),
    /// THE UNKNOWN NUMBER. Not the full-range interval (interval arithmetic at
    /// the extremes raises): it stays unknown under every operation, a
    /// comparison with it is an `UnknownBool`, and it never reaches a kernel
    /// (stored only as `AV::UNum`). `countdown`: read from a countdown (a near
    /// level's floor `delay`, balloon `timer`, spring timers: `widening`'s
    /// near entries), or computed from one; a comparison of it is a
    /// countdown's atom (`Symbolic::countdown_atom`).
    UnknownNum { countdown: bool },

    // number -> bool
    Lt,
    Le,
    Gt,
    Ge,
    Eq,

    // bool -> bool
    Not,
    /// Tri-state AND: a decided `false` wins over an unknown.
    And,
    /// Tri-state OR: a decided `true` wins (its own node so `a or b` and
    /// `b or a` intern alike).
    Or,
    /// An UNDECIDED boolean, the same in every lane (`Unknown`: which one).
    UnknownBool(Unknown),

    /// `Sel(cond, then, else)`, in every width.
    Sel,

    /// `Known(v)`: is the value DETERMINED? Survives only in derived errors.
    Known,

    // THE FORK FAMILY, one op per role, each over its partition (`Cut`); the
    // three validity ops over the GRID only (`Cut::grid`: the whole numbers
    // are the floors' cells, so an `Ints` fork shares its floors' masks).
    /// `Fork(cut, d)`: the operand RESTRICTED to fork `d`'s fragment,
    /// eliminated by specialization (`Frag`).
    Fork(Cut, u8),
    /// `ForkValid(grid, d)`: which lanes fall in fork `d`'s chosen fragment
    /// (fragments PARTITION the lanes). Dropped for forks every lane takes
    /// both ways.
    ForkValid(Cut, u8),
    /// A fork RESOLVED: fragment `c` is the `c`-th grid cell from the one the
    /// low end lies in, clipped (`Ints`: that cell's low end, EXACT). An
    /// ordinary unary op, so configurations SHARE every node they agree on.
    Frag(Cut, u8),
    /// Does the lane's operand reach grid cell `c` (`Frag`'s validity)?
    FragOk(Cut, u8),
    /// `ForkOk(grid, n)`: does this lane's operand span at most `n` cells of
    /// the grid (the fork's arity)? Otherwise the lane declines.
    ForkOk(Cut, u8),
    /// `NoWrap(x)`: did `x`'s exact result stay inside the arithmetic's range on
    /// this lane (`GraphArith::range_error`'s operations, points and intervals)?
    /// The kernel wraps or saturates, so a failure is the operation's OWN ERROR
    /// and the lane declines. True of anything else.
    NoWrap,
    /// An interval's endpoints as plain numbers (of a number, the number), so
    /// a fork at a TABLE of cuts is ordinary arithmetic once specialized.
    Lo,
    Hi,
    // Cart lookups.
    Mget,
    TileFlagAt,

    /// `Same(x, y)`: are two numbers the same BITS? A pin's check where the
    /// cart's `==` is not identity (a double's `-0 == 0`).
    Same,
}

/// How a fork partitions its value (`trace::domain::Partition`).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
pub enum Cut {
    /// At the integer floors: `flr` of each fragment is one number
    /// (`__split_by_flr`).
    Floors,
    /// An interval of whole numbers into the numbers, each EXACT.
    Ints,
    /// Where `flr(x + 1/2)` changes, at the arithmetic's exact cut points (a
    /// double's `__split_by_round`; 16.16's is the floor fork of `x + 1/2`,
    /// shifted back).
    Rounds,
}

impl Cut {
    /// The grid the cut is on: the whole numbers are the floors' cells.
    pub fn grid(self) -> Cut {
        match self {
            Cut::Ints => Cut::Floors,
            c => c,
        }
    }
}

/// Which undecided boolean an `Op::UnknownBool` is.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
pub enum Unknown {
    /// A fresh atom of this frame (`Symbolic::unknown_bool_atom`), by the
    /// order minted.
    Atom(u32),
    /// A countdown's comparison (`Symbolic::countdown_atom`): three-valued,
    /// never a merge refusal or an escape fork. Numbered with the atoms.
    Countdown(u32),
    /// THE unknown an output widening writes (`Symbolic::unknown_bool_output`),
    /// one node, stored as `AV::UBool`.
    Output,
}

/// A lane's value type: what a node computes on one lane, and how a cell or
/// a root is laid out in a kernel's buffers (`asm::llvm`).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
pub enum Ty {
    Num,
    /// An interval: its two ends.
    Ival,
    /// A boolean: its `val` plane, and a `known` plane (all-ones for an input).
    Bool,
    /// A boolean INPUT a lane may hold unknown: its `known` plane is read.
    UBool,
}

impl Ty {
    pub fn is_bool(self) -> bool {
        matches!(self, Ty::Bool | Ty::UBool)
    }
}

#[derive(Clone, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Node<A: Arithmetic> {
    pub op: Op<A>,
    pub args: Args,
}

/// A node's operands, in the node (no operation has more than `TileFlagAt`).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default, Debug, serde::Serialize, serde::Deserialize)]
pub struct Args {
    n: u8,
    of: [NodeId; 5],
}

impl<T: AsRef<[NodeId]>> From<T> for Args {
    fn from(a: T) -> Args {
        a.as_ref().iter().copied().collect()
    }
}

impl FromIterator<NodeId> for Args {
    fn from_iter<I: IntoIterator<Item = NodeId>>(it: I) -> Args {
        let mut args = Args::default();
        for a in it {
            args.of[args.n as usize] = a;
            args.n += 1;
        }
        args
    }
}

impl std::ops::Deref for Args {
    type Target = [NodeId];
    fn deref(&self) -> &[NodeId] {
        &self.of[..self.n as usize]
    }
}

/// A hash-consed arena: same op over same operand ids is the same node. A
/// TYPED one: each node's lane type (`Ty`), from its op's signature
/// (`Graph::type_of`) and, for a cell, the cell's recorded kind.
#[derive(Default, Clone, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub struct Graph<A: GraphArith> {
    nodes: Vec<Node<A>>,
    /// Parallel to `nodes`: each node's lane type.
    tys: Vec<Ty>,
    /// rustc-hash 2 (1.1's Fx made probing dominate). Never iterated. Not
    /// stored: a graph read back is only read (`add` asserts it).
    #[serde(skip)]
    intern: rustc_hash2::FxHashMap<Node<A>, NodeId>,
    /// Per fork `d`, its fragment count (absent = 2).
    fork_ways: Vec<u8>,
    /// Each input cell's type, recorded where made and carried through every
    /// rebuild (undeclared: a number). A tracer's arena renumbers its cells
    /// every frame (`iface::symbolize`), so a kind may change: the nodes are
    /// retyped.
    cell_kinds: std::collections::BTreeMap<u32, Ty>,
}

/// The most fragments one fork can have (a byte names a fragment).
pub const MAX_WAYS: usize = 255;

impl<A: GraphArith> Graph<A> {
    /// An empty graph on the same fork grid and cell kinds.
    pub fn like(&self) -> Self {
        Graph {
            fork_ways: self.fork_ways.clone(),
            cell_kinds: self.cell_kinds.clone(),
            ..Default::default()
        }
    }

    pub fn set_cell_kind(&mut self, cell: u32, kind: Ty) {
        self.set_cell_kinds([(cell, kind)]);
    }

    /// Record cells' types; where one changes, every node is retyped (one
    /// pass: operands precede their readers).
    pub fn set_cell_kinds(&mut self, kinds: impl IntoIterator<Item = (u32, Ty)>) {
        let mut changed = false;
        for (c, k) in kinds {
            changed |= self.cell_kind(c) != k;
            self.cell_kinds.insert(c, k);
        }
        if changed {
            for i in 0..self.nodes.len() {
                self.tys[i] = self.type_of(&self.nodes[i].op, &self.nodes[i].args);
            }
        }
    }

    /// The recorded type of `cell` (undeclared: a number).
    pub fn cell_kind(&self, cell: u32) -> Ty {
        self.cell_kinds.get(&cell).copied().unwrap_or(Ty::Num)
    }

    pub fn cell_kinds(&self) -> impl Iterator<Item = (u32, Ty)> + '_ {
        self.cell_kinds.iter().map(|(c, k)| (*c, *k))
    }

    /// Node `n`'s lane type.
    pub fn ty(&self, n: NodeId) -> Ty {
        self.tys[n as usize]
    }

    /// THE OP SIGNATURES: the lane type of `op` over operands `args`. A
    /// boolean from a comparison, a connective, a premise or a validity; an
    /// interval from a literal interval, a span, an interval input, a fork's
    /// unresolved value or a floor or round fragment; an exact number from a
    /// floor, an integer fragment, an interval's end or a map read; an
    /// arithmetic operation is an interval where an operand is (a select:
    /// an ARM - the condition does not make the result one).
    fn type_of(&self, op: &Op<A>, args: &[NodeId]) -> Ty {
        let wide = |xs: &[NodeId]| if xs.iter().any(|a| self.tys[*a as usize] == Ty::Ival) { Ty::Ival } else { Ty::Num };
        match op {
            Op::Const(lo, hi) if lo == hi => Ty::Num,
            Op::Const(..) => Ty::Ival,
            Op::Cell(c) => self.cell_kind(*c),
            Op::ConstBool(_)
            | Op::UnknownBool(_)
            | Op::Lt
            | Op::Le
            | Op::Gt
            | Op::Ge
            | Op::Eq
            | Op::Same
            | Op::Not
            | Op::And
            | Op::Or
            | Op::Known
            | Op::NoWrap
            | Op::TileFlagAt
            | Op::ForkValid(..)
            | Op::FragOk(..)
            | Op::ForkOk(..) => Ty::Bool,
            Op::Fork(Cut::Ints, _) | Op::Frag(Cut::Ints, _) => Ty::Num,
            Op::Fork(..) | Op::Frag(..) | Op::Span => Ty::Ival,
            Op::Lo | Op::Hi | Op::Flr | Op::Mget | Op::UnknownNum { .. } | Op::Pin(_) => Ty::Num,
            Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Rem | Op::Neg | Op::Abs | Op::Min | Op::Max | Op::Sin | Op::Restrict(..) => wide(args),
            Op::Sel if self.tys[args[1] as usize].is_bool() || self.tys[args[2] as usize].is_bool() => Ty::Bool,
            Op::Sel => wide(&args[1..]),
        }
    }

    /// Does the kernel compute `op` over `args` on EXACT operands only
    /// (`asm::llvm` takes a number's operand as `as_num`)? `Mul`/`Div`
    /// also take an interval times (over) a positive literal.
    pub fn exact_operands_only(&self, op: &Op<A>, args: &[NodeId]) -> bool {
        let pos = |n: NodeId| matches!(self.get(n).op, Op::Const(lo, hi) if lo == hi && A::lt(A::from_i16(0), A::from_lit(lo)));
        match op {
            Op::TileFlagAt | Op::Mget | Op::Rem | Op::Sin => true,
            Op::Mul => !(pos(args[0]) || pos(args[1])),
            Op::Div => !pos(args[1]),
            _ => false,
        }
    }

    /// Forget every fork's arity: a new frame's forks restart at 0.
    pub fn reset_forks(&mut self) {
        self.fork_ways.clear();
    }

    pub fn fork_ways(&self, d: u8) -> u8 {
        self.fork_ways.get(d as usize).copied().unwrap_or(2)
    }

    /// Give fork `d` at least `ways` fragments. Monotone: each site's own
    /// `ForkOk` bounds the lanes it admits.
    pub fn set_fork_ways(&mut self, d: u8, ways: u8) {
        debug_assert!(ways >= 1, "fork arity {ways}");
        if self.fork_ways.len() <= d as usize {
            self.fork_ways.resize(d as usize + 1, 2);
        }
        self.fork_ways[d as usize] = self.fork_ways[d as usize].max(ways);
    }

    pub fn add(&mut self, op: Op<A>, args: impl Into<Args>) -> NodeId {
        if let Op::ForkValid(cut, _) | Op::FragOk(cut, _) | Op::ForkOk(cut, _) = op {
            assert_eq!(cut, cut.grid(), "{op:?}: a validity op is over the grid");
        }
        let node = Node { op, args: args.into() };
        if let Some(id) = self.intern.get(&node) {
            return *id;
        }
        let id = self.nodes.len() as NodeId;
        assert_eq!(self.nodes.len(), self.intern.len(), "a graph read back is only read");
        self.tys.push(self.type_of(&node.op, &node.args));
        self.nodes.push(node.clone());
        self.intern.insert(node, id);
        id
    }

    pub fn leaf(&mut self, op: Op<A>) -> NodeId {
        self.add(op, Args::default())
    }

    pub fn get(&self, id: NodeId) -> &Node<A> {
        &self.nodes[id as usize]
    }

    /// The value of node `n` if it is a literal POINT.
    pub fn point(&self, n: NodeId) -> Option<A> {
        match self.nodes[n as usize].op {
            Op::Const(lo, hi) if lo == hi => Some(A::from_lit(lo)),
            _ => None,
        }
    }

    /// Per node of the arena: does one of `roots` read it?
    pub fn reachable(&self, roots: &[NodeId]) -> Vec<bool> {
        let mut need = vec![false; self.len()];
        let mut stack: Vec<NodeId> = roots.to_vec();
        while let Some(n) = stack.pop() {
            if !std::mem::replace(&mut need[n as usize], true) {
                stack.extend(self.get(n).args.iter().copied());
            }
        }
        need
    }

    /// The nodes `roots` read, ascending; costs the cone, not the arena.
    pub fn cone(&self, roots: &[NodeId]) -> Vec<NodeId> {
        self.cone_with(roots, |_| None)
    }

    /// `cone`, a node also reading the one `also` gives.
    pub fn cone_with(&self, roots: &[NodeId], also: impl Fn(NodeId) -> Option<NodeId>) -> Vec<NodeId> {
        // A bit a node, and the words that hold one.
        thread_local!(static SEEN: std::cell::RefCell<(Vec<u64>, Vec<usize>)> = Default::default());
        SEEN.with_borrow_mut(|(seen, used)| {
            seen.resize(seen.len().max(self.len().div_ceil(64)), 0);
            let mut stack: Vec<NodeId> = roots.to_vec();
            let mut n_seen = 0;
            while let Some(n) = stack.pop() {
                let (w, bit) = (n as usize / 64, 1u64 << (n % 64));
                if seen[w] & bit == 0 {
                    if seen[w] == 0 {
                        used.push(w);
                    }
                    seen[w] |= bit;
                    n_seen += 1;
                    stack.extend(self.get(n).args.iter());
                    stack.extend(also(n));
                }
            }
            used.sort_unstable();
            let mut out = Vec::with_capacity(n_seen);
            for w in used.drain(..) {
                let mut bits = std::mem::take(&mut seen[w]);
                while bits != 0 {
                    out.push((w * 64) as NodeId + bits.trailing_zeros());
                    bits &= bits - 1;
                }
            }
            out
        })
    }

    pub fn len(&self) -> usize {
        self.nodes.len()
    }

    pub fn is_empty(&self) -> bool {
        self.nodes.is_empty()
    }

    /// REBUILD into `out` the nodes `need` holds (every node for `None`),
    /// in id order (an operand before its user): each one `special`'s image
    /// of it from its operands' images, else `out.fold`ed from them. Returns
    /// old -> new, `UNBUILT` where not built.
    pub fn rebuild_into(
        &self,
        need: Option<&[bool]>,
        out: &mut Graph<A>,
        mut special: impl FnMut(NodeId, &Node<A>, &[NodeId], &mut Graph<A>) -> Option<NodeId>,
    ) -> Vec<NodeId> {
        let mut map = vec![UNBUILT; self.nodes.len()];
        for (i, node) in self.nodes.iter().enumerate() {
            if need.is_some_and(|n| !n[i]) {
                continue;
            }
            let args: Args = node.args.iter().map(|a| map[*a as usize]).collect();
            map[i] = match special(i as NodeId, node, &args, out) {
                Some(n) => n,
                None => out.fold(node.op.clone(), args),
            };
        }
        map
    }

    /// Is operand order meaningless (a canonical order, since interning is the
    /// only sharing)? Not `Mul`: `arith` is monotone only with the EXACT side
    /// second. Not the doubles' `min`/`max`.
    fn commutes(op: &Op<A>) -> bool {
        matches!(op, Op::Add | Op::Eq | Op::And | Op::Or) || (A::MINMAX_COMMUTE && matches!(op, Op::Min | Op::Max))
    }

    /// Add `op(args)`, normalizing and folding. Every rule is EXACT w.r.t.
    /// `eval`, not merely sound (`folding_is_exact_not_merely_sound`), but
    /// the COMPLEMENT rules - `c or not c` -> true, `c and not c` -> false,
    /// the branch re-merge `(g and c) or (g and not c)` -> `g` - which are
    /// exact concretely and REFINE in Kleene (at `c` unknown: decided, not
    /// unknown): the value no longer reads `c`, and depends on it on no lane,
    /// so no error `c` would owe is lost (errors are derived from the folded
    /// graph, `trace::error`), and a lane is only ever more decided
    /// (`a_complement_rule_only_refines`).
    pub fn fold(&mut self, op: Op<A>, args: impl Into<Args>) -> NodeId {
        self.folded(op, args.into())
    }

    fn folded(&mut self, op: Op<A>, mut args: Args) -> NodeId {
        if args.len() == 2 {
            if Self::commutes(&op) {
                if args[0] > args[1] {
                    args.of.swap(0, 1);
                }
            } else if op == Op::Mul {
                let konst = |g: &Graph<A>, a: NodeId| matches!(g.nodes[a as usize].op, Op::Const(..));
                if konst(self, args[0]) && !konst(self, args[1]) {
                    args.of.swap(0, 1);
                }
            }
        }
        let cbool = |g: &Graph<A>, i: usize| -> Option<bool> {
            args.get(i).and_then(|a| match g.nodes[*a as usize].op {
                Op::ConstBool(b) => Some(b),
                _ => None,
            })
        };
        // What the one evaluation decides of literal operands
        // (`eval::literal`): an operation on literal POINTS exactly (the
        // arithmetic's own, bit for bit, so a select on it folds instead of
        // being split both ways), a literal's fragment, span, coverage or
        // bits, a `NoWrap` its operands' literals or weakest values decide
        // (`x * 0.5`, `x / 0`). A literal operation past the arithmetic
        // panics: `fold` has no error to return, the traced Lua's constant
        // arithmetic errs in the domain (`Symbolic::arith`), and what a
        // specialization or a substitution folds overflows nowhere.
        let points = !args.is_empty() && args.iter().all(|a| self.point(*a).is_some());
        let literals = !args.is_empty() && args.iter().all(|a| matches!(self.nodes[*a as usize].op, Op::Const(..)));
        let evaluated = match op {
            Op::Add | Op::Sub | Op::Mul | Op::Div | Op::Min | Op::Max | Op::Neg | Op::Abs | Op::Flr | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Eq | Op::Same => points,
            Op::Span | Op::Frag(Cut::Ints, _) | Op::ForkOk(..) => literals,
            Op::FragOk(_, 0) | Op::NoWrap => true,
            _ => false,
        };
        if evaluated {
            let known = super::eval::literal(self, &op, &args);
            let (lo, hi) = match (known.boolean(), &op, known.num(), known.point()) {
                (Some(b), ..) => return self.leaf(Op::ConstBool(b)),
                (_, Op::Span, Some(iv), _) => A::bounds(iv),
                (_, _, _, Some(p)) => (p, p),
                _ if points && A::range_error(&op) => {
                    let shown: Vec<String> = args.iter().filter_map(|a| self.point(*a)).map(A::show).collect();
                    panic!("constant fold overflow: {op:?} of the literals {} leaves {} (overflow is an error)", shown.join(" and "), A::RANGE_NOTE)
                }
                _ => return self.add(op, args),
            };
            return self.leaf(Op::Const(A::lit(lo), A::lit(hi)));
        }
        match op {
            // A decided condition picks its arm.
            Op::Sel => {
                if let Some(c) = cbool(self, 0) {
                    return if c { args[1] } else { args[2] };
                }
                // Same arms: the condition cannot matter (keeps joins cheap).
                if args[1] == args[2] {
                    return args[1];
                }
                // A boolean select with a constant arm is boolean algebra,
                // exact in Kleene (`sel(c, true, x)` = `c or x`).
                let (c, t, f) = (args[0], args[1], args[2]);
                match (cbool(self, 1), cbool(self, 2)) {
                    (Some(true), Some(false)) => return c,
                    (Some(false), Some(true)) => return self.fold(Op::Not, vec![c]),
                    (Some(true), None) => return self.fold(Op::Or, vec![c, f]),
                    (Some(false), None) => {
                        let n = self.fold(Op::Not, vec![c]);
                        return self.fold(Op::And, vec![n, f]);
                    }
                    (None, Some(true)) => {
                        let n = self.fold(Op::Not, vec![c]);
                        return self.fold(Op::Or, vec![n, t]);
                    }
                    (None, Some(false)) => return self.fold(Op::And, vec![c, t]),
                    _ => {}
                }
            }
            Op::Not => {
                if let Some(b) = cbool(self, 0) {
                    return self.leaf(Op::ConstBool(!b));
                }
                let inner = self.nodes[args[0] as usize].clone();
                // Involution.
                if inner.op == Op::Not {
                    return inner.args[0];
                }
                // A negated comparison is the opposite comparison (exact on
                // intervals): `x < y` and `not (x >= y)` are one node.
                let flip = match inner.op {
                    Op::Lt => Some(Op::Ge),
                    Op::Le => Some(Op::Gt),
                    Op::Gt => Some(Op::Le),
                    Op::Ge => Some(Op::Lt),
                    _ => None,
                };
                if let Some(f) = flip {
                    return self.fold(f, inner.args);
                }
            }
            Op::Known => {
                if cbool(self, 0).is_some() {
                    return self.leaf(Op::ConstBool(true));
                }
                // Negation preserves decidedness.
                let inner = self.nodes[args[0] as usize].clone();
                if inner.op == Op::Not {
                    return self.fold(Op::Known, inner.args);
                }
            }
            Op::And | Op::Or => {
                let (x, y) = (args[0], args[1]);
                // The value that absorbs the other: `false` an AND's, `true` an OR's.
                let absorbing = op == Op::Or;
                if self.complements(x, y) {
                    return self.leaf(Op::ConstBool(absorbing));
                }
                match (cbool(self, 0), cbool(self, 1)) {
                    _ if x == y => return x,
                    (Some(b), _) => return if b == absorbing { x } else { y },
                    (_, Some(b)) => return if b == absorbing { y } else { x },
                    _ => {}
                }
                // `(g and c) or (g and not c)` is `g` (a complement rule,
                // `fold`'s doc); otherwise `live` would pull every split fork
                // into the configuration product. The result is `g` for every
                // value of `c`, a wrapped one included.
                let and_args = |g: &Graph<A>, n: NodeId| -> Option<[NodeId; 2]> {
                    let node = &g.nodes[n as usize];
                    (node.op == Op::And).then(|| [node.args[0], node.args[1]])
                };
                if let (Op::Or, Some(a), Some(b)) = (&op, and_args(self, x), and_args(self, y)) {
                    for (i, j) in [(0, 0), (0, 1), (1, 0), (1, 1)] {
                        if a[i] == b[j] && self.complements(a[1 - i], b[1 - j]) {
                            return a[i];
                        }
                    }
                }
            }
            _ => {}
        }
        self.add(op, args)
    }

    /// Is `y` the negation of `x` (`Not(x)` or the opposite comparison)?
    pub fn complements(&self, x: NodeId, y: NodeId) -> bool {
        let (nx, ny) = (&self.nodes[x as usize], &self.nodes[y as usize]);
        if (nx.op == Op::Not && nx.args[0] == y) || (ny.op == Op::Not && ny.args[0] == x) {
            return true;
        }
        let opposite = matches!(
            (&nx.op, &ny.op),
            (Op::Lt, Op::Ge) | (Op::Ge, Op::Lt) | (Op::Le, Op::Gt) | (Op::Gt, Op::Le)
        );
        opposite && nx.args == ny.args
    }
}

/// A GRAPH UNDER FORK CONFIGURATIONS, imaged into one arena: each fork
/// resolved as the configuration says (its fragment; `OPEN` leaves it
/// standing), folding as it goes. The arena is hash-consed, so
/// configurations computing the same thing share nodes. A node's image
/// depends only on what a configuration says of the forks it READS: it is
/// folded once per such reading, whatever else the configurations differ in.
pub struct Specialized<'g, A: GraphArith> {
    of: &'g Graph<A>,
    pub out: Graph<A>,
    /// Per node of `of`, its class (the nodes that read the same forks) and
    /// its place there.
    place: Vec<(u32, u32)>,
    classes: Vec<Class>,
    cones: u32,
}

#[derive(Default)]
struct Class {
    forks: Vec<u8>,
    nodes: usize,
    /// Per reading of its forks, where its nodes' images start in `images`,
    /// and the last cone imaged there.
    readings: rustc_hash2::FxHashMap<Vec<u8>, (usize, u32)>,
    images: Vec<NodeId>,
    /// Where the images of the configuration asked for last start.
    now: usize,
}

/// The nodes some roots read, by class (`Specialized::cone`).
pub struct Cone {
    id: u32,
    nodes: Vec<(u32, Vec<NodeId>)>,
}

impl<'g, A: GraphArith> Specialized<'g, A> {
    pub fn new(of: &'g Graph<A>) -> Self {
        let mut s = Specialized { of, out: of.like(), place: Vec::with_capacity(of.len()), classes: Vec::new(), cones: 0 };
        let mut index: rustc_hash2::FxHashMap<[u64; 4], u32> = Default::default();
        let mut reads: Vec<[u64; 4]> = Vec::new();
        for node in &of.nodes {
            let mut r = [0; 4];
            if let Op::Fork(_, d) | Op::ForkValid(_, d) = node.op {
                r[d as usize / 64] |= 1 << (d % 64);
            }
            for a in node.args.iter() {
                let of_arg = reads[s.place[*a as usize].0 as usize];
                r.iter_mut().zip(of_arg).for_each(|(x, y)| *x |= y);
            }
            let c = *index.entry(r).or_insert_with(|| {
                reads.push(r);
                let forks = (0..=u8::MAX).filter(|d| r[*d as usize / 64] >> (d % 64) & 1 == 1).collect();
                s.classes.push(Class { forks, ..Default::default() });
                s.classes.len() as u32 - 1
            });
            let class = &mut s.classes[c as usize];
            s.place.push((c, class.nodes as u32));
            class.nodes += 1;
        }
        s
    }

    /// The nodes `roots` read.
    pub fn cone(&mut self, roots: &[NodeId]) -> Cone {
        let mut nodes: Vec<Vec<NodeId>> = vec![Vec::new(); self.classes.len()];
        let need = self.of.reachable(roots);
        for n in (0..need.len()).filter(|n| need[*n]) {
            nodes[self.place[n].0 as usize].push(n as NodeId);
        }
        self.cones += 1;
        Cone { id: self.cones, nodes: (0..).zip(nodes).filter(|(_, n)| !n.is_empty()).collect() }
    }

    /// `cone` under the configuration `cfg` (`image`).
    pub fn under(&mut self, cfg: &[u8], cone: &Cone) {
        // Its nodes not imaged under their reading of `cfg` yet, in order (an
        // operand before its user).
        let mut todo: Vec<NodeId> = Vec::new();
        for (c, nodes) in &cone.nodes {
            let c = &mut self.classes[*c as usize];
            let end = c.images.len();
            let reading = c.readings.entry(c.forks.iter().map(|d| cfg[*d as usize]).collect()).or_insert((end, 0));
            c.now = reading.0;
            if c.now == end {
                c.images.resize(end + c.nodes, UNBUILT);
            }
            if std::mem::replace(&mut reading.1, cone.id) != cone.id {
                todo.extend(nodes.iter().filter(|n| c.images[c.now + self.place[**n as usize].1 as usize] == UNBUILT));
            }
        }
        todo.sort();
        for n in todo {
            let node = self.of.get(n);
            let args: Args = node.args.iter().map(|a| self.image(*a)).collect();
            let s = |d: u8| cfg[d as usize];
            let m = match node.op {
                Op::Fork(cut, d) if s(d) != OPEN => self.out.fold(Op::Frag(cut, s(d) & !ANY_VALID), args),
                Op::ForkValid(_, d) if s(d) != OPEN && s(d) & ANY_VALID != 0 => self.out.leaf(Op::ConstBool(true)),
                Op::ForkValid(grid, d) if s(d) != OPEN => self.out.fold(Op::FragOk(grid, s(d)), args),
                _ => self.out.fold(node.op.clone(), args),
            };
            let (c, i) = self.place[n as usize];
            let c = &mut self.classes[c as usize];
            c.images[c.now + i as usize] = m;
        }
    }

    /// Node `n`'s image under the last configuration its cone was asked for.
    pub fn image(&self, n: NodeId) -> NodeId {
        let (c, i) = self.place[n as usize];
        let c = &self.classes[c as usize];
        c.images[c.now + i as usize]
    }
}

/// A numeric operation whose operands are literal POINTS but one, `operand`
/// (an argument index): `x + k`, `k + x`, `x - k`, `k - x`, `-x`, `abs(x)`,
/// `x * k`, `k * x`, `x / k`. Its exact result fits the 16.16 range iff the
/// operand lies in `fits` (raw, inclusive; `None`: nowhere, `x / 0`): each
/// map is monotone in `x` (`abs`: in `|x|`), so `Op::NoWrap` of one is at
/// most two compares. Not `k / x`: the divisors that fit are no interval.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct OneOperand {
    pub operand: usize,
    pub fits: Option<(i32, i32)>,
}

/// `x` as a `OneOperand`, if it is one (the first operand where both are
/// literal points).
pub fn one_operand(g: &Graph<Fixed>, x: NodeId) -> Option<OneOperand> {
    let node = g.get(x);
    let point = |k: usize| match g.get(node.args[k]).op {
        Op::Const(lo, hi) if lo == hi => Some(lo as i64),
        _ => None,
    };
    let (min, max) = (i32::MIN as i64, i32::MAX as i64);
    // The operand's values `[lo, hi]` inside the range: never empty below.
    let clip = |lo: i64, hi: i64| Some((lo.max(min) as i32, hi.min(max) as i32));
    let p8 = |k: i64| Pico8Num::from_raw(k as i32);
    let raw = |(lo, hi): (Pico8Num, Pico8Num)| (lo.as_raw_u32() as i32, hi.as_raw_u32() as i32);
    let (operand, fits) = match node.op {
        Op::Neg | Op::Abs => (0, Some((i32::MIN + 1, i32::MAX))),
        Op::Add => match (point(0), point(1)) {
            (_, Some(k)) => (0, clip(min - k, max - k)),
            (Some(k), None) => (1, clip(min - k, max - k)),
            _ => return None,
        },
        Op::Sub => match (point(0), point(1)) {
            (_, Some(k)) => (0, clip(min + k, max + k)),
            (Some(k), None) => (1, clip(k - max, k - min)),
            _ => return None,
        },
        Op::Mul => match (point(0), point(1)) {
            (_, Some(k)) => (0, Some(raw(Pico8Num::mul_fits(p8(k))))),
            (Some(k), None) => (1, Some(raw(Pico8Num::mul_fits(p8(k))))),
            _ => return None,
        },
        Op::Div => (0, Pico8Num::div_fits(p8(point(1)?)).map(raw)),
        _ => return None,
    };
    Some(OneOperand { operand, fits })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::transpile::eval::{eval, Lanes, Val};
    use celeste_core::pico8_num::Pico8NumInterval;
    use std::collections::HashMap;

    /// Every `fold` rule is EXACT: `fold` and `add` evaluate alike at every
    /// leaf assignment, but where a complement rule refines (the folded value
    /// decided, the unfolded unknown: `fold`'s doc), which only an unknown
    /// leaf allows.
    #[test]
    fn folding_is_exact_not_merely_sound() {
        let mut g = Graph::<Fixed>::default();
        let b: Vec<NodeId> = (0..3).map(|i| g.leaf(Op::Cell(i))).collect();
        let nums: Vec<NodeId> = (10..12).map(|i| g.leaf(Op::Cell(i))).collect();
        // Subexpressions built unfolded, for the rules to bite on.
        let not0 = g.add(Op::Not, [b[0]]);
        let not1 = g.add(Op::Not, [b[1]]);
        let bools = [
            b[0],
            b[1],
            b[2],
            g.leaf(Op::ConstBool(true)),
            g.leaf(Op::ConstBool(false)),
            not0,
            g.add(Op::Not, [not1]),
            g.add(Op::Lt, [nums[0], nums[1]]),
            g.add(Op::Ge, [nums[0], nums[1]]),
            g.add(Op::And, [b[0], b[1]]),
            g.add(Op::And, [not0, b[1]]),
            g.add(Op::Known, [b[2]]),
        ];
        let numexprs = [nums[0], nums[1], g.add(Op::Add, [nums[0], nums[1]]), g.leaf(Op::Const(3 << 16, 3 << 16))];
        // (folded, unfolded)
        let mut pairs: Vec<(NodeId, NodeId)> = Vec::new();
        let mut both = |op: Op<Fixed>, args: &[NodeId]| pairs.push((g.fold(op.clone(), args), g.add(op, args)));
        for x in bools {
            for op in [Op::Not, Op::Known] {
                both(op, &[x]);
            }
            for y in bools {
                for op in [Op::And, Op::Or, Op::Eq] {
                    both(op, &[x, y]);
                }
                for z in bools {
                    both(Op::Sel, &[x, y, z]);
                }
            }
            for y in numexprs {
                for z in numexprs {
                    both(Op::Sel, &[x, y, z]);
                }
            }
        }
        for x in numexprs {
            for y in numexprs {
                for op in [Op::Add, Op::Min, Op::Max, Op::Lt, Op::Le, Op::Gt, Op::Ge, Op::Eq] {
                    both(op, &[x, y]);
                }
            }
        }
        let n = Pico8Num::from_i16;
        let tri = [Some(true), Some(false), None];
        let ivals = [(0, 0), (1, 1), (0, 2)].map(|(lo, hi)| Pico8NumInterval::new(n(lo), n(hi)));
        let (mut checked, mut refinements) = (0usize, 0usize);
        for k in 0..3usize.pow(5) {
            let digit = |i: u32| k / 3usize.pow(i) % 3;
            let (bs, is) = ([0, 1, 2].map(|i| tri[digit(i)]), [3, 4].map(|i| ivals[digit(i)]));
            let cells: HashMap<u32, Val<Fixed>> = (0..).zip(bs.map(Val::Bool)).chain((10..).zip(is.map(Val::Num))).collect();
            let out = eval(&g, &cells, Lanes::One, None);
            let unknown_leaf = bs.contains(&None) || is.contains(&ivals[2]);
            for (f, p) in &pairs {
                let (folded, plain) = (out[*f as usize], out[*p as usize]);
                let refined = unknown_leaf && plain == Val::Bool(None) && matches!(folded, Val::Bool(Some(_)));
                assert!(folded == plain || refined, "fold changed the value of {:?} at {:?}: {plain:?} -> {folded:?}", g.get(*p), cells);
                refinements += refined as usize;
                checked += 1;
            }
        }
        let fired = pairs.iter().filter(|(f, p)| f != p).count();
        assert!(fired > 500, "only {fired} of {} pairs were folded", pairs.len());
        assert!(refinements > 0 && refinements < checked / 50, "{refinements} of {checked} values refined: the complement rules fire, and only there");
    }

    /// `NoWrap` of an operation with one operand not a literal point, every
    /// form, literals of both signs: `fits` is exactly where the checked
    /// operation has an answer, `fold` decides it where every operand fits or
    /// none does, and `eval` answers it on an interval with the checked
    /// operation.
    #[test]
    fn one_operand_no_wrap_fits_exactly_where_the_checked_operation_does() {
        let p = Pico8Num::from_raw;
        let ks = [0, 1, -1, 0x8000, -0x8000, 0xffff, 0x1_0000, -0x1_0000, 0x1_0001, -0x1_0001, 0x2_0000, -0x2_0000, 0x7fff_0000, i32::MAX, i32::MIN];
        // (op, the literal first)
        let forms = [(Op::Add, false), (Op::Add, true), (Op::Sub, false), (Op::Sub, true), (Op::Mul, false), (Op::Mul, true), (Op::Div, false)];
        let mut checked_forms = 0;
        for (op, first) in forms {
            for k in ks {
                let mut g = Graph::<Fixed>::default();
                let x = g.leaf(Op::Cell(0));
                let c = g.leaf(Op::Const(k, k));
                let m = g.add(op.clone(), if first { vec![c, x] } else { vec![x, c] });
                let o = one_operand(&g, m).expect("one operand");
                assert_eq!(o.operand, first as usize, "{op:?} {k:#x}");
                let exact = |v: i32| {
                    let (a, b) = if first { (p(k), p(v)) } else { (p(v), p(k)) };
                    match op {
                        Op::Add => a.checked_add(b),
                        Op::Sub => a.checked_sub(b),
                        Op::Mul => a.checked_mul(b),
                        _ => a.checked_div(b),
                    }
                    .is_some()
                };
                let nw = g.fold(Op::NoWrap, vec![m]);
                let Some((lo, hi)) = o.fits else {
                    assert!(op == Op::Div && k == 0, "{op:?} {k:#x}: only `x / 0` fits nowhere");
                    assert!([i32::MIN, -1, 0, 1, i32::MAX].iter().all(|v| !exact(*v)));
                    assert_eq!(g.get(nw).op, Op::ConstBool(false));
                    continue;
                };
                assert!(exact(lo) && exact(hi), "{op:?} {k:#x}: the ends fit");
                assert!(lo == i32::MIN || !exact(lo - 1), "{op:?} {k:#x}: below {lo:#x}");
                assert!(hi == i32::MAX || !exact(hi + 1), "{op:?} {k:#x}: above {hi:#x}");
                let everywhere = (lo, hi) == (i32::MIN, i32::MAX);
                assert_eq!(g.get(nw).op == Op::ConstBool(true), everywhere, "{op:?} {k:#x}: decided iff every value fits");
                let at = |a: i32, b: i32| {
                    let cells = HashMap::from([(0u32, Val::Num(Pico8NumInterval::new(p(a), p(b))))]);
                    eval(&g, &cells, Lanes::Over, None)[nw as usize]
                };
                assert_eq!(at(lo, hi), Val::Bool(Some(true)), "{op:?} {k:#x}: the whole fitting range");
                if lo > i32::MIN {
                    assert_eq!(at(lo - 1, hi), Val::Bool(None), "{op:?} {k:#x}: one past the low end");
                }
                if hi < i32::MAX {
                    assert_eq!(at(lo, hi + 1), Val::Bool(None), "{op:?} {k:#x}: one past the high end");
                    // A point past it: the lane's check fails.
                    let cells = HashMap::from([(0u32, Val::exact_num(p(hi + 1)))]);
                    assert_eq!(eval(&g, &cells, Lanes::One, None)[nw as usize], Val::Bool(Some(false)), "{op:?} {k:#x}");
                }
                checked_forms += !everywhere as usize;
            }
        }
        assert!(checked_forms > 40, "{checked_forms} forms that can overflow");
        // Negation and `abs`: everything but MIN.
        for op in [Op::Neg, Op::Abs] {
            let mut g = Graph::<Fixed>::default();
            let x = g.leaf(Op::Cell(0));
            let m = g.add(op.clone(), vec![x]);
            assert_eq!(one_operand(&g, m), Some(OneOperand { operand: 0, fits: Some((i32::MIN + 1, i32::MAX)) }));
        }
        // `k / x` is no `OneOperand`, nor is an operation of two cells.
        let mut g = Graph::<Fixed>::default();
        let (x, y, c) = (g.leaf(Op::Cell(0)), g.leaf(Op::Cell(1)), g.leaf(Op::Const(0x1_0000, 0x1_0000)));
        for (op, args) in [(Op::Div, vec![c, x]), (Op::Add, vec![x, y]), (Op::Mul, vec![x, y])] {
            let m = g.add(op, args);
            assert_eq!(one_operand(&g, m), None);
            let nw = g.fold(Op::NoWrap, vec![m]);
            assert_eq!(g.get(nw).op, Op::NoWrap, "stays for the lanes");
        }
    }

    /// Literal POINT arithmetic folds exactly, to the range's ends; past them
    /// (where PICO-8 wraps or saturates) it is an error, never a wrapped constant.
    #[test]
    fn a_literal_fold_is_exact_or_an_error() {
        let fold = |op: Op<Fixed>, xs: &[i32]| {
            let mut g = Graph::<Fixed>::default();
            let args: Vec<NodeId> = xs.iter().map(|x| g.leaf(Op::Const(*x, *x))).collect();
            let r = g.fold(op, args);
            g.get(r).op.clone()
        };
        let (a, b) = (3 << 16, -(5 << 16));
        for (op, xs, want) in [
            (Op::Add, vec![a, b], -2 << 16),
            (Op::Sub, vec![a, b], 8 << 16),
            (Op::Mul, vec![a, b], -15 << 16),
            (Op::Div, vec![a, b], -0x9999),
            (Op::Add, vec![i32::MAX - 1, 1], i32::MAX),
            (Op::Neg, vec![i32::MIN + 1], i32::MAX),
        ] {
            assert_eq!(fold(op, &xs), Op::Const(want, want), "{xs:?}");
        }
        for (op, xs) in [(Op::Add, vec![i32::MAX, 1]), (Op::Div, vec![1 << 16, 0]), (Op::Abs, vec![i32::MIN])] {
            let e = std::panic::catch_unwind(|| fold(op, &xs)).expect_err("an error");
            assert!(e.downcast_ref::<String>().is_some_and(|m| m.contains("constant fold overflow")), "{xs:?}");
        }
    }
}
