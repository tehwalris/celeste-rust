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

impl std::ops::DerefMut for Args {
    fn deref_mut(&mut self) -> &mut [NodeId] {
        &mut self.of[..self.n as usize]
    }
}

/// Where each node of an arena is, by its hash: an open-addressed table of
/// hashes and ids (`UNBUILT`: none), at most half full.
#[derive(Clone, Default)]
struct Index {
    slots: Vec<(u32, NodeId)>,
    len: usize,
}

impl Index {
    /// The id of the node `is` says, hashed `hash`, or where it goes.
    fn find(&self, hash: u32, is: impl Fn(NodeId) -> bool) -> Result<NodeId, usize> {
        let mut i = hash as usize;
        loop {
            i &= self.slots.len().wrapping_sub(1);
            match self.slots.get(i) {
                None | Some(&(_, UNBUILT)) => return Err(i),
                Some(&(h, id)) if h == hash && is(id) => return Ok(id),
                _ => i += 1,
            }
        }
    }

    fn insert(&mut self, hash: u32, id: NodeId) {
        self.len += 1;
        if 2 * self.len > self.slots.len() {
            let slots = vec![(0, UNBUILT); 4 * self.len.next_power_of_two()];
            for (h, id) in std::mem::replace(&mut self.slots, slots) {
                if id != UNBUILT {
                    let at = self.find(h, |_| false).expect_err("a new table");
                    self.slots[at] = (h, id);
                }
            }
        }
        let at = self.find(hash, |_| false).expect_err("a new node");
        self.slots[at] = (hash, id);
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
    /// Not stored: a graph read back is only read (`add` asserts it).
    #[serde(skip)]
    index: Index,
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
        // (rustc-hash 2: 1.1's ends in a bare multiply, its low bits poor.)
        let hash = std::hash::BuildHasher::hash_one(&rustc_hash2::FxBuildHasher, &node) as u32;
        if let Ok(id) = self.index.find(hash, |id| self.nodes[id as usize] == node) {
            return id;
        }
        let id = self.nodes.len() as NodeId;
        assert_eq!(self.nodes.len(), self.index.len, "a graph read back is only read");
        self.tys.push(self.type_of(&node.op, &node.args));
        self.nodes.push(node);
        self.index.insert(hash, id);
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

    /// Is `n` a fork over a LITERAL, one every lane takes both ways?
    pub fn is_literal_fork(&self, n: NodeId) -> bool {
        let node = self.get(n);
        matches!(node.op, Op::Fork(Cut::Floors | Cut::Ints, _)) && matches!(self.get(node.args[0]).op, Op::Const(lo, hi) if lo != hi)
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
                    args.swap(0, 1);
                }
            } else if op == Op::Mul {
                let konst = |g: &Graph<A>, a: NodeId| matches!(g.nodes[a as usize].op, Op::Const(..));
                if konst(self, args[0]) && !konst(self, args[1]) {
                    args.swap(0, 1);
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
        // panics with its operands (`overflow`): `fold` has no error to
        // return, the traced Lua's constant arithmetic errs in the domain
        // (`Symbolic::arith`), and what a specialization or a substitution
        // folds overflows nowhere.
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
                _ if points && A::range_error(&op) => overflow::<A>(&op, args.iter().map(|a| self.point(*a).expect("a point")).collect()),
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
            Op::And => {
                if args[0] == args[1] {
                    return args[0];
                }
                if self.complements(args[0], args[1]) {
                    return self.leaf(Op::ConstBool(false));
                }
                let (x, y) = (cbool(self, 0), cbool(self, 1));
                // `false AND anything` is false.
                if x == Some(false) || y == Some(false) {
                    return self.leaf(Op::ConstBool(false));
                }
                match (x, y) {
                    (Some(_), Some(_)) => return self.leaf(Op::ConstBool(true)),
                    (Some(_), None) => return args[1],
                    (None, Some(_)) => return args[0],
                    _ => {}
                }
            }
            Op::Or => {
                if args[0] == args[1] {
                    return args[0];
                }
                if self.complements(args[0], args[1]) {
                    return self.leaf(Op::ConstBool(true));
                }
                let (x, y) = (cbool(self, 0), cbool(self, 1));
                // `true OR anything` is true.
                if x == Some(true) || y == Some(true) {
                    return self.leaf(Op::ConstBool(true));
                }
                match (x, y) {
                    (Some(_), Some(_)) => return self.leaf(Op::ConstBool(false)),
                    (Some(_), None) => return args[1],
                    (None, Some(_)) => return args[0],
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
                if let (Some(a), Some(b)) = (and_args(self, args[0]), and_args(self, args[1])) {
                    for i in 0..2 {
                        for j in 0..2 {
                            if a[i] == b[j] && self.complements(a[1 - i], b[1 - j]) {
                                return a[i];
                            }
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::transpile::eval::{eval, Lanes, Val};
    use celeste_core::pico8_num::Pico8NumInterval;
    use std::collections::HashMap;

    fn n(v: i16) -> Pico8Num {
        Pico8Num::from_i16(v)
    }

    #[test]
    fn interning_shares_identical_nodes() {
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let b = g.leaf(Op::Cell(2));
        let s1 = g.add(Op::Add, vec![a, b]);
        let s2 = g.add(Op::Add, vec![a, b]);
        assert_eq!(s1, s2, "identical op over identical operands is one node");
        assert_eq!(g.len(), 3);
        // `add` does not normalize (`fold` does).
        let s3 = g.add(Op::Add, vec![b, a]);
        assert_ne!(s1, s3);
    }

    #[test]
    fn evaluates_exact_arithmetic() {
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let k = g.leaf(Op::Const(n(3).as_raw_u32() as i32, n(3).as_raw_u32() as i32));
        let sum = g.add(Op::Add, vec![a, k]);
        let cells = HashMap::from([(1u32, Val::exact_num(n(4)))]);
        let out = eval(&g, &cells, Lanes::One, None);
        assert_eq!(out[sum as usize], Val::exact_num(n(7)));
    }

    #[test]
    fn comparison_of_overlapping_intervals_is_unknown() {
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let b = g.leaf(Op::Cell(2));
        let lt = g.add(Op::Lt, vec![a, b]);
        // [0,10] < [5,15] is neither always true nor always false.
        let cells = HashMap::from([
            (1u32, Val::Num(Pico8NumInterval::new(n(0), n(10)))),
            (2u32, Val::Num(Pico8NumInterval::new(n(5), n(15)))),
        ]);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[lt as usize], Val::Bool(None));
        // Disjoint boxes decide it.
        let cells = HashMap::from([
            (1u32, Val::Num(Pico8NumInterval::new(n(0), n(3)))),
            (2u32, Val::Num(Pico8NumInterval::new(n(5), n(15)))),
        ]);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[lt as usize], Val::Bool(Some(true)));
    }

    #[test]
    fn validity_is_an_ordinary_node() {
        // Validity is an ordinary node: a select is valid only where `known(c)`.
        let mut g = Graph::<Fixed>::default();
        let c = g.leaf(Op::Cell(1));
        let t = g.leaf(Op::Const(n(1).as_raw_u32() as i32, n(1).as_raw_u32() as i32));
        let f = g.leaf(Op::Const(n(2).as_raw_u32() as i32, n(2).as_raw_u32() as i32));
        let sel = g.add(Op::Sel, vec![c, t, f]);
        let known = g.add(Op::Known, vec![c]);
        let all = g.leaf(Op::ConstBool(true));
        let valid = g.add(Op::And, vec![all, known]);

        // Decided condition: the lane is valid and picks an arm.
        let cells = HashMap::from([(1u32, Val::Bool(Some(true)))]);
        let out = eval(&g, &cells, Lanes::One, None);
        assert_eq!(out[valid as usize], Val::Bool(Some(true)));
        assert_eq!(out[sel as usize], Val::exact_num(n(1)));

        // Undecided: the lane is INVALID, and the value is the sound join.
        let cells = HashMap::from([(1u32, Val::Bool(None))]);
        let out = eval(&g, &cells, Lanes::One, None);
        assert_eq!(out[valid as usize], Val::Bool(Some(false)));
        assert_eq!(
            out[sel as usize],
            Val::Num(Pico8NumInterval::new(n(1), n(2)))
        );
    }

    #[test]
    fn and_short_circuits_through_unknown() {
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let b = g.leaf(Op::Cell(2));
        let and = g.add(Op::And, vec![a, b]);
        // false AND unknown is FALSE, not unknown.
        let cells = HashMap::from([(1u32, Val::Bool(Some(false))), (2u32, Val::Bool(None))]);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[and as usize], Val::Bool(Some(false)));
    }

    #[test]
    fn folding_is_exact_not_merely_sound() {
        // Every `fold` rule must be EXACT: `fold` and `add` evaluate alike at
        // every leaf assignment, but where a complement rule refines (the
        // folded value decided, the unfolded unknown: `fold`'s doc), which
        // only an unknown leaf allows.
        let mut g = Graph::<Fixed>::default();
        let b: Vec<NodeId> = (0..3).map(|i| g.leaf(Op::Cell(i))).collect();
        let nums: Vec<NodeId> = (10..12).map(|i| g.leaf(Op::Cell(i))).collect();
        let tt = g.leaf(Op::ConstBool(true));
        let ff = g.leaf(Op::ConstBool(false));

        // Boolean subexpressions built unfolded, for the rules to bite on.
        let not0 = g.add(Op::Not, vec![b[0]]);
        let nn1 = g.add(Op::Not, vec![b[1]]);
        let notnot1 = g.add(Op::Not, vec![nn1]);
        let lt = g.add(Op::Lt, vec![nums[0], nums[1]]);
        let ge = g.add(Op::Ge, vec![nums[0], nums[1]]);
        let and01 = g.add(Op::And, vec![b[0], b[1]]);
        let kn = g.add(Op::Known, vec![b[2]]);
        let bools = vec![b[0], b[1], b[2], tt, ff, not0, notnot1, lt, ge, and01, kn];
        let numexprs = vec![
            nums[0],
            nums[1],
            g.add(Op::Add, vec![nums[0], nums[1]]),
            g.leaf(Op::Const(n(3).as_raw_u32() as i32, n(3).as_raw_u32() as i32)),
        ];

        // (folded, unfolded) pairs to compare.
        let mut pairs: Vec<(NodeId, NodeId)> = Vec::new();
        let both = |g: &mut Graph<Fixed>, op: Op<Fixed>, args: Vec<NodeId>| {
            let f = g.fold(op.clone(), args.clone());
            let p = g.add(op, args);
            (f, p)
        };
        for x in bools.clone() {
            for op in [Op::Not, Op::Known] {
                pairs.push(both(&mut g, op, vec![x]));
            }
            for y in bools.clone() {
                for op in [Op::And, Op::Or, Op::Eq] {
                    pairs.push(both(&mut g, op, vec![x, y]));
                }
                for z in bools.clone() {
                    pairs.push(both(&mut g, Op::Sel, vec![x, y, z]));
                }
            }
        }
        for c in bools.clone() {
            for x in numexprs.clone() {
                for y in numexprs.clone() {
                    pairs.push(both(&mut g, Op::Sel, vec![c, x, y]));
                    for op in [Op::Add, Op::Min, Op::Max, Op::Lt, Op::Le, Op::Gt, Op::Ge, Op::Eq] {
                        pairs.push(both(&mut g, op, vec![x, y]));
                    }
                }
            }
        }

        let tri = [Some(true), Some(false), None];
        let ivals = [
            Pico8NumInterval::from_number(n(0)),
            Pico8NumInterval::from_number(n(1)),
            Pico8NumInterval::new(n(0), n(2)),
        ];
        let (mut checked, mut refinements) = (0usize, 0usize);
        for p0 in tri {
            for p1 in tri {
                for p2 in tri {
                    for i0 in ivals {
                        for i1 in ivals {
                            let cells = HashMap::from([
                                (0u32, Val::Bool(p0)),
                                (1u32, Val::Bool(p1)),
                                (2u32, Val::Bool(p2)),
                                (10u32, Val::Num(i0)),
                                (11u32, Val::Num(i1)),
                            ]);
                            let out = eval(&g, &cells, Lanes::One, None);
                            let unknown_leaf = [p0, p1, p2].contains(&None) || [i0, i1].iter().any(|i| <Fixed as Arithmetic>::as_point(*i).is_none());
                            for (f, p) in &pairs {
                                let (folded, plain) = (out[*f as usize], out[*p as usize]);
                                let refined = unknown_leaf && plain == Val::Bool(None) && matches!(folded, Val::Bool(Some(_)));
                                assert!(folded == plain || refined, "fold changed the value of {:?} at {:?}: {plain:?} -> {folded:?}", g.get(*p), cells);
                                refinements += refined as usize;
                                checked += 1;
                            }
                        }
                    }
                }
            }
        }
        assert!(pairs.len() > 1_000, "pool collapsed to {} pairs", pairs.len());
        let fired = pairs.iter().filter(|(f, p)| f != p).count();
        assert!(fired > 500, "only {} of {} pairs were folded", fired, pairs.len());
        assert!(refinements > 0 && refinements < checked / 50, "{refinements} of {checked} values refined: the complement rules fire, and only there");
    }

    /// The complement rules (`fold`'s doc) only REFINE: at every tri-state
    /// assignment the folded form equals the unfolded one or is decided
    /// where it is unknown, and it reads no `c`. Over ancestors `g` that
    /// are compounds too.
    #[test]
    fn a_complement_rule_only_refines() {
        let mut g = Graph::<Fixed>::default();
        let cells: Vec<NodeId> = (0..3).map(|i| g.leaf(Op::Cell(i))).collect();
        let tt = g.leaf(Op::ConstBool(true));
        let ancestors = vec![tt, cells[0], g.fold(Op::And, vec![cells[0], cells[1]]), g.fold(Op::Or, vec![cells[1], cells[2]])];
        let lt = {
            let (x, y) = (g.leaf(Op::Cell(10)), g.leaf(Op::Cell(11)));
            g.fold(Op::Lt, vec![x, y])
        };
        // (unfolded, folded, `c`, what the result may read `c` through)
        let mut forms: Vec<(NodeId, NodeId, NodeId, NodeId)> = Vec::new();
        for c in [cells[2], g.fold(Op::Not, vec![cells[0]]), lt] {
            let nc = g.fold(Op::Not, vec![c]);
            for a in &ancestors {
                let (l, r) = (g.add(Op::And, vec![*a, c]), g.add(Op::And, vec![*a, nc]));
                let plain = g.add(Op::Or, vec![l, r]);
                let (l, r) = (g.fold(Op::And, vec![*a, c]), g.fold(Op::And, vec![*a, nc]));
                forms.push((plain, g.fold(Op::Or, vec![l, r]), c, *a));
            }
            forms.push((g.add(Op::Or, vec![c, nc]), g.fold(Op::Or, vec![c, nc]), c, tt));
            forms.push((g.add(Op::And, vec![c, nc]), g.fold(Op::And, vec![c, nc]), c, tt));
        }
        for (_, folded, c, a) in &forms {
            assert!(!g.reachable(&[*folded])[*c as usize] || g.reachable(&[*a])[*c as usize], "{:?} still reads its complement", g.get(*folded));
        }
        let tri = [Some(true), Some(false), None];
        let ivals = [Pico8NumInterval::new(n(0), n(1)), Pico8NumInterval::new(n(2), n(3))];
        let mut refined = 0;
        let assignments: Vec<[Option<bool>; 3]> = (0..27).map(|k| [tri[k % 3], tri[k / 3 % 3], tri[k / 9]]).collect();
        for [b0, b1, b2] in assignments {
            for (x, y) in [(ivals[0], ivals[0]), (ivals[0], ivals[1])] {
                let cells = HashMap::from([(0u32, Val::Bool(b0)), (1, Val::Bool(b1)), (2, Val::Bool(b2)), (10, Val::Num(x)), (11, Val::Num(y))]);
                let out = eval(&g, &cells, Lanes::One, None);
                for (plain, folded, _, _) in &forms {
                    let (p, f) = (out[*plain as usize], out[*folded as usize]);
                    assert!(p == f || (p == Val::Bool(None) && f != Val::Bool(None)), "{:?} at {cells:?}: {p:?} folded to {f:?}", g.get(*plain));
                    refined += (p != f) as usize;
                }
            }
        }
        assert!(refined > 0, "the rules refine somewhere");
    }

    #[test]
    fn commutative_operands_are_put_in_a_canonical_order() {
        // `add` stays the raw constructor (the control above).
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let b = g.leaf(Op::Cell(2));
        for op in [Op::Add, Op::Min, Op::Max, Op::Eq, Op::And, Op::Or] {
            assert_eq!(
                g.fold(op.clone(), vec![a, b]),
                g.fold(op.clone(), vec![b, a]),
                "{:?} did not normalize its operand order",
                op
            );
        }
        // Subtraction does not commute, and must not be normalized.
        assert_ne!(g.fold(Op::Sub, vec![a, b]), g.fold(Op::Sub, vec![b, a]));
        // `Mul` commutes but `eval` is monotone only with the exact side
        // second: a constant moves right.
        let k = g.leaf(Op::Const(0, 0));
        assert_eq!(g.fold(Op::Mul, vec![k, a]), g.fold(Op::Mul, vec![a, k]));
        assert_ne!(g.fold(Op::Mul, vec![a, b]), g.fold(Op::Mul, vec![b, a]));
    }

    #[test]
    fn a_select_between_boolean_constants_is_boolean_algebra() {
        // `if c then true else x` is `c or x`.
        let mut g = Graph::<Fixed>::default();
        let c = g.leaf(Op::Cell(1));
        let x = g.leaf(Op::Cell(2));
        let tt = g.leaf(Op::ConstBool(true));
        let ff = g.leaf(Op::ConstBool(false));
        assert_eq!(g.fold(Op::Sel, vec![c, tt, ff]), c, "select of true/false is the condition");
        assert_eq!(
            g.fold(Op::Sel, vec![c, ff, tt]),
            g.fold(Op::Not, vec![c]),
            "select of false/true is its negation"
        );
        assert_eq!(g.fold(Op::Sel, vec![c, tt, x]), g.fold(Op::Or, vec![c, x]));
        assert_eq!(g.fold(Op::Sel, vec![c, x, ff]), g.fold(Op::And, vec![c, x]));
        let nc = g.fold(Op::Not, vec![c]);
        assert_eq!(g.fold(Op::Sel, vec![c, ff, x]), g.fold(Op::And, vec![nc, x]));
        assert_eq!(g.fold(Op::Sel, vec![c, x, tt]), g.fold(Op::Or, vec![nc, x]));
    }

    #[test]
    fn a_split_guard_merged_back_is_the_guard() {
        // `(g and c) or (g and not c)` is `g` and must not read `c`.
        let mut g = Graph::<Fixed>::default();
        let guard = g.leaf(Op::Cell(1));
        let c = g.leaf(Op::Cell(2));
        let nc = g.fold(Op::Not, vec![c]);
        let t = g.fold(Op::And, vec![guard, c]);
        let f = g.fold(Op::And, vec![nc, guard]);
        assert_eq!(g.fold(Op::Or, vec![t, f]), guard);
        // The negation of a comparison folds into the opposite comparison.
        let (a, b) = (g.leaf(Op::Cell(3)), g.leaf(Op::Cell(4)));
        let gt = g.fold(Op::Gt, vec![a, b]);
        let le = g.fold(Op::Not, vec![gt]);
        let t = g.fold(Op::And, vec![guard, gt]);
        let f = g.fold(Op::And, vec![guard, le]);
        assert_eq!(g.fold(Op::Or, vec![t, f]), guard);
        // Two different conditions are not complements.
        let d = g.leaf(Op::Cell(5));
        let f = g.fold(Op::And, vec![guard, d]);
        assert_ne!(g.fold(Op::Or, vec![t, f]), guard);
    }

    #[test]
    fn a_negated_comparison_is_the_opposite_comparison() {
        // Makes `x < y` and `not (x >= y)` the SAME node.
        let mut g = Graph::<Fixed>::default();
        let (x, y) = (g.leaf(Op::Cell(1)), g.leaf(Op::Cell(2)));
        for (op, opp) in [
            (Op::Lt, Op::Ge),
            (Op::Le, Op::Gt),
            (Op::Gt, Op::Le),
            (Op::Ge, Op::Lt),
        ] {
            let a = g.fold(op.clone(), vec![x, y]);
            assert_eq!(g.fold(Op::Not, vec![a]), g.fold(opp.clone(), vec![x, y]));
        }
        // Equality has no negation in the vocabulary, so it keeps its Not.
        let e = g.fold(Op::Eq, vec![x, y]);
        let ne = g.fold(Op::Not, vec![e]);
        assert_eq!(g.get(ne).op, Op::Not);
        // ... and double negation is the identity.
        assert_eq!(g.fold(Op::Not, vec![ne]), e);
    }

    #[test]
    fn a_select_between_equal_arms_is_not_a_select() {
        // A join proposes a select per cell, almost all untouched: free.
        let mut g = Graph::<Fixed>::default();
        let c = g.leaf(Op::Cell(1));
        let x = g.leaf(Op::Cell(2));
        assert_eq!(g.fold(Op::Sel, vec![c, x, x]), x);
        // A genuine difference still costs a node.
        let y = g.leaf(Op::Cell(3));
        let sel = g.fold(Op::Sel, vec![c, x, y]);
        assert_ne!(sel, x);
        assert_ne!(sel, y);
        // And a decided condition still picks its arm.
        let t = g.leaf(Op::ConstBool(true));
        assert_eq!(g.fold(Op::Sel, vec![t, x, y]), x);
    }

    #[test]
    fn specializing_the_button_forks_collapses_the_configurations_that_agree() {
        // `input` is Sel(right, 1, Sel(left, -1, 0)) over two buttons: with
        // right = true, {left,right} and {right} share a node.
        let mut d = crate::trace::domain::Symbolic::<Fixed>::default();
        let left = d.both_values("left");
        let right = d.both_values("right");
        // Its coverage premise (`trace::error`) holds on every lane.
        let fork = d.graph.get(left).args[0];
        assert!(d.graph.is_literal_fork(fork), "a button is a fork over a literal");
        let literal = d.graph.get(fork).args[0];
        let covered = d.graph.fold(Op::ForkOk(Cut::Floors, 2), vec![literal]);
        assert_eq!(d.graph.get(covered).op, Op::ConstBool(true), "the literal fits two ways");
        let g = &mut d.graph;
        let one = g.leaf(Op::Const(n(1).as_raw_u32() as i32, n(1).as_raw_u32() as i32));
        let neg = g.leaf(Op::Const(n(-1).as_raw_u32() as i32, n(-1).as_raw_u32() as i32));
        let zero = g.leaf(Op::Const(0, 0));
        let inner = g.add(Op::Sel, vec![left, neg, zero]);
        let input = g.add(Op::Sel, vec![right, one, inner]);

        let mut shared = Specialized::new(&d.graph);
        let cone = shared.cone(&[input, left, right]);
        let mut sig = |l: u8, r: u8| {
            shared.under(&[l, r], &cone);
            (shared.image(input), shared.image(left), shared.image(right))
        };
        let r_only = sig(0, 1);
        let both = sig(1, 1);
        assert_eq!(r_only.0, both.0, "right dominates left; these are one configuration");
        let l_only = sig(1, 0);
        let none = sig(0, 0);
        assert_ne!(l_only.0, none.0);
        assert_ne!(l_only.0, both.0);
        // Each configuration resolves a button to a constant.
        for (cfg, want) in [(none, (false, false)), (l_only, (true, false)), (both, (true, true))] {
            assert_eq!(shared.out.get(cfg.1).op, Op::ConstBool(want.0), "left");
            assert_eq!(shared.out.get(cfg.2).op, Op::ConstBool(want.1), "right");
        }
    }

    /// One lane, an operation its kernel computes on EXACT operands only is
    /// unknown on a set - never approximated; over the lanes the product of
    /// two hulls bounds every lane's.
    #[test]
    fn an_exact_only_operation_on_a_lanes_set_is_unknown() {
        let mut g = Graph::<Fixed>::default();
        let a = g.leaf(Op::Cell(1));
        let b = g.leaf(Op::Cell(2));
        let m = g.add(Op::Mul, vec![a, b]);
        let cells = HashMap::from([
            (1u32, Val::Num(Pico8NumInterval::new(n(0), n(10)))),
            (2u32, Val::Num(Pico8NumInterval::new(n(2), n(3)))),
        ]);
        assert_eq!(eval(&g, &cells, Lanes::One, None)[m as usize], Val::Num(<Fixed as Arithmetic>::unknown()));
        assert_eq!(eval(&g, &cells, Lanes::Over, None)[m as usize], Val::Num(Pico8NumInterval::new(n(0), n(30))));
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

    /// Literal POINT arithmetic folds exactly; a result past the 16.16
    /// range (which PICO-8 wraps or saturates) is an error, never a wrapped
    /// constant: `fold` panics with the operation and its operands.
    #[test]
    fn a_literal_fold_folds_exactly() {
        let mut g = Graph::<Fixed>::default();
        let k = |g: &mut Graph<Fixed>, v: i32| g.leaf(Op::Const(v, v));
        let (a, b) = (k(&mut g, 3 << 16), k(&mut g, -(5 << 16)));
        for (op, want) in [(Op::Add, -2 << 16), (Op::Sub, 8 << 16), (Op::Mul, -15 << 16), (Op::Div, -0x9999)] {
            let r = g.fold(op.clone(), vec![a, b]);
            assert_eq!(g.get(r).op, Op::Const(want, want), "{op:?}");
        }
        // One step inside the edges is exact.
        let (max, one) = (k(&mut g, i32::MAX - 1), k(&mut g, 1));
        let r = g.fold(Op::Add, vec![max, one]);
        assert_eq!(g.get(r).op, Op::Const(i32::MAX, i32::MAX));
        let min = k(&mut g, i32::MIN + 1);
        let r = g.fold(Op::Neg, vec![min]);
        assert_eq!(g.get(r).op, Op::Const(i32::MAX, i32::MAX));
    }

    #[test]
    #[should_panic(expected = "constant fold overflow: + of the literals 32767.99998")]
    fn a_literal_fold_that_overflows_is_an_error() {
        let mut g = Graph::<Fixed>::default();
        let (max, eps) = (g.leaf(Op::Const(i32::MAX, i32::MAX)), g.leaf(Op::Const(1, 1)));
        g.fold(Op::Add, vec![max, eps]);
    }

    #[test]
    #[should_panic(expected = "constant fold overflow: / of the literals 1 and 0 leaves the 16.16 range")]
    fn a_literal_division_by_zero_is_an_error() {
        let mut g = Graph::<Fixed>::default();
        let (one, zero) = (g.leaf(Op::Const(1 << 16, 1 << 16)), g.leaf(Op::Const(0, 0)));
        g.fold(Op::Div, vec![one, zero]);
    }

    #[test]
    #[should_panic(expected = "constant fold overflow: abs of the literals -32768 and -32768")]
    fn a_literal_abs_of_min_is_an_error() {
        let mut g = Graph::<Fixed>::default();
        let min = g.leaf(Op::Const(i32::MIN, i32::MIN));
        g.fold(Op::Abs, vec![min]);
    }

}

/// `Graph::fold`'s literal arithmetic past the arithmetic: a panic naming
/// the operation and its operands (`fold` cannot return an error; see there).
fn overflow<A: Arithmetic>(op: &Op<A>, xs: Vec<A>) -> ! {
    let sym = match op {
        Op::Add => "+",
        Op::Sub => "-",
        Op::Mul => "*",
        Op::Div => "/",
        Op::Neg => "unary -",
        _ => "abs",
    };
    let (x, y) = (xs[0], *xs.last().expect("an operand"));
    panic!("constant fold overflow: {sym} of the literals {} and {} leaves {} (overflow is an error)", A::show(x), A::show(y), A::RANGE_NOTE)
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

