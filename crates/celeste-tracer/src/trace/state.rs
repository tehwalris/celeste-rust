//! A traced state, and MERGE: at an undecided branch the tracer runs both
//! arms from a copy of the state; two results whose SHAPES agree differ only
//! in symbolic values and become one state with a `Sel` at every slot that
//! differs. States whose shapes differ are different successors.

use anyhow::{bail, ensure, Result};

use super::domain::Domain;
use super::heap::{Heap, Root, ScopeId, Shape, TableId, Value};
use super::name::Name;

#[derive(Clone)]
pub struct State<D: Domain> {
    pub heap: Heap<D>,
    /// The globals table: always root 0, so canonical numbering agrees.
    pub globals: TableId,
    pub scope: ScopeId,
    /// The scopes of the callers waiting on this one - the CALL STACK. They
    /// must be GC roots: a callee's scope parent is the closure's captured
    /// scope, not the caller's, so a merge inside a call would otherwise
    /// collect the scope the caller returns to.
    pub stack: Vec<ScopeId>,
    /// WHEN does this state apply: `g and c` / `g and not c` at every branch,
    /// OR-ed together at every merge; downstream the emitted lane mask. NOT
    /// what a merge selects on (`path`): selecting on the guard put the whole
    /// path guard into every merged value, a node per button combination.
    /// INVARIANT: the guards of one frontier's outcomes are pairwise DISJOINT
    /// (every fan-out is a split). `merge` relies on it: where the merged guard
    /// holds, exactly one side's does, and the separating decision is known.
    pub guard: D::Bool,
    /// Where this path's MODEL ENDED: the lanes on which an unrolled loop's
    /// bound ran out while the path still looped. An error of the path, merged
    /// per case and OR-ed into the outcome's error at the frame's end. Per path,
    /// not frame-global: a frame-global one makes every outcome's error read
    /// every path's forks.
    pub ended: D::Bool,
    /// The branch decisions taken since the frame started, `(condition, which
    /// way)`: `split` pushes one, `merge` keeps the common prefix. The first
    /// entry where two siblings differ is what a merge selects on. NOT the guard
    /// (a fork narrows the guard without a split): the guard says WHEN, the path
    /// only WHICH WAY.
    pub path: Vec<(D::Bool, bool)>,
    /// The LITERAL SPLITS this state is a fragment of, `(call depth, split id,
    /// fragment)`, innermost last: states of different fragments never merge in
    /// `collapse`, and rejoin when the call that split them returns.
    pub frag: Vec<(usize, usize, u16)>,
    /// THE ARC CAPTURE (`search::rem::decode`): per axis, what this path's split
    /// of the PLAYER's own remainder did. `None` unless the trace captures. Not
    /// in the heap, so no shape, key or fingerprint sees it; merged per case.
    pub arc: Option<Box<[ArcAxis<D>; 2]>>,
}

/// One axis of the arc capture: whether the path took the player's split on
/// it, and if so the split's argument (`rem + ox + 1/2`), the fragment it
/// took, and the move's `ox` (`search::rem::Capture`).
#[derive(Clone)]
pub struct ArcAxis<D: Domain> {
    pub took: D::Bool,
    pub pre: D::Num,
    pub frag: D::Num,
    pub ox: D::Num,
}

impl<D: Domain> ArcAxis<D> {
    pub fn none(d: &mut D) -> Self {
        let zero = d.int(0);
        ArcAxis { took: d.boolean(false), pre: zero.clone(), frag: zero.clone(), ox: zero }
    }
}

/// THE TRANSFER'S `fin`: the player's remainder on each axis at the
/// frame's end, before any widening; `None` without a player. Two players
/// are refused (the capture is the one player's).
pub fn arc_fins<D: Domain>(st: &State<D>) -> Result<Option<[D::Num; 2]>> {
    use super::game::{AXES, PLAYER, REM};
    let players = super::widen::objects_of_type(st, PLAYER);
    anyhow::ensure!(players.len() <= 1, "arc capture: {} player objects at the frame's end", players.len());
    let Some(pl) = players.first() else { return Ok(None) };
    let rem = |k: usize| match super::iface::get(st, &super::widen::field(pl, &[REM, AXES[k]])) {
        Some(Value::Num(n)) => Ok(n),
        other => bail!("arc capture: the player's {REM}.{} is {other:?}", AXES[k]),
    };
    Ok(Some([rem(0)?, rem(1)?]))
}

impl<D: Domain> PartialEq for ArcAxis<D> {
    fn eq(&self, o: &Self) -> bool {
        self.took == o.took && self.pre == o.pre && self.frag == o.frag && self.ox == o.ox
    }
}

pub fn common_prefix<D: Domain>(a: &State<D>, b: &State<D>) -> usize {
    a.path.iter().zip(b.path.iter()).take_while(|(x, y)| x == y).count()
}

/// The order in which `collapse` TRIES to merge pairs: every joinable `(i,
/// j)`, longest common prefix (siblings) first, so `merge` finds a single
/// separating decision; ties on `(i, j)`, so the graph is deterministic.
pub fn merge_order<D: Domain>(
    states: &[&State<D>],
    joinable: impl Fn(usize, usize) -> bool,
) -> Vec<(usize, usize)> {
    let mut pairs: Vec<(usize, usize, usize)> = Vec::new();
    for i in 0..states.len() {
        for j in (i + 1)..states.len() {
            if joinable(i, j) {
                pairs.push((common_prefix(states[i], states[j]), i, j));
            }
        }
    }
    pairs.sort_by(|a, b| b.0.cmp(&a.0).then(a.1.cmp(&b.1)).then(a.2.cmp(&b.2)));
    pairs.into_iter().map(|(_, i, j)| (i, j)).collect()
}

pub struct Merged<D: Domain> {
    pub state: State<D>,
    /// The condition every merged value selects on - true on `t`'s lanes.
    pub cond: D::Bool,
    /// A select survived the merge in a heap value, so the kernel reads
    /// `cond`'s value bit on this state's lanes.
    pub selects: bool,
    /// The first slot whose join left a select, with its two values: what a
    /// refused rejoin names (`Interp::rejoin_fragments`).
    pub first_select: Option<String>,
}

impl<D: Domain> State<D> {
    pub fn new(d: &mut D) -> Self {
        let mut heap = Heap::default();
        let globals = heap.new_table();
        let scope = heap.new_scope(None, &[]);
        let guard = d.boolean(true);
        State { heap, globals, scope, stack: Vec::new(), guard, ended: d.boolean(false), path: Vec::new(), frag: Vec::new(), arc: None }
    }

    pub fn global(&self, name: &str) -> Option<&Value<D>> {
        self.heap.tables[&self.globals].hash.get(&Name::of(name))
    }
    pub fn set_global(&mut self, name: &str, v: Value<D>) {
        self.heap.tables.get_mut(&self.globals).expect("the globals").set_global(Name::of(name), v);
    }

    pub fn roots(&self) -> Vec<Root> {
        let mut r = vec![Root::Table(self.globals), Root::Scope(self.scope)];
        r.extend(self.stack.iter().map(|s| Root::Scope(*s)));
        r
    }
    pub fn gc(&mut self) {
        let r = self.roots();
        self.heap.gc(&r);
    }
    pub fn shape(&self) -> Result<Shape> {
        self.heap.shape(&self.roots())
    }

    /// The DECISIONS this state's path took, as one condition: where an
    /// operator evaluated on it means anything (`trace::error`). A superset of
    /// `guard`'s lanes, so an error scoped to it errs on no fewer lanes; scoping
    /// to `guard` would make every fork site's guard a kernel root.
    pub fn decided(&self, d: &mut D) -> D::Bool {
        let mut at = d.boolean(true);
        for (c, way) in &self.path {
            let lit = if *way { c.clone() } else { d.not(c) };
            at = d.and(&at, &lit);
        }
        at
    }
}

/// Merge `t` (condition true) and `f` (condition false) if their shapes
/// allow it; `None` means they are different successors. The condition is
/// the separating decision (`State::path`), else `t.guard`; the merged guard
/// is the OR, which needs the guards disjoint (`State::guard`).
pub fn merge<D: Domain>(d: &mut D, t: &State<D>, f: &State<D>) -> Result<Option<Merged<D>>> {
    if same_heap(t, f) {
        return merge_inner(d, t, f, Sides::Same, None, &[]);
    }
    merge_inner(d, t, f, Sides::Canon(&Canon::of(t)?, &Canon::of(f)?), None, &[])
}

/// `merge` on a GIVEN condition instead of the separating decision: what a
/// literal split's fragments rejoin on (`Interp::rejoin_fragments`), whose
/// paths do not diverge at a decision.
pub fn merge_on<D: Domain>(d: &mut D, t: &State<D>, f: &State<D>, cond: D::Bool, held: &[Root]) -> Result<Option<Merged<D>>> {
    if same_heap(t, f) {
        return merge_inner(d, t, f, Sides::Same, Some(cond), held);
    }
    merge_inner(d, t, f, Sides::Canon(&Canon::of(t)?, &Canon::of(f)?), Some(cond), held)
}

/// `merge` with the sides already paired: `Interp::collapse` tries many pairs
/// of the same outcomes, so it computes each `Canon` once.
pub fn merge_canon<D: Domain>(d: &mut D, t: &State<D>, f: &State<D>, sides: Sides<'_>, held: &[Root]) -> Result<Option<Merged<D>>> {
    merge_inner(d, t, f, sides, None, held)
}

/// Do both states hold the same `room`? A PROGRAM CONSTANT that everything
/// downstream reads as one: merged, `room.x` would be a select, and the walk
/// would skip the outcome as "another room", losing its in-room arm.
fn same_room<D: Domain>(t: &State<D>, f: &State<D>) -> bool {
    fn room<D: Domain>(s: &State<D>) -> Option<&std::collections::BTreeMap<Name, Value<D>>> {
        match s.global(super::game::ROOM)? {
            Value::Table(r) => s.heap.tables.get(r).map(|tab| &tab.hash),
            _ => None,
        }
    }
    room(t) == room(f)
}

/// How a merge pairs its two sides' objects: by their `Canon`s, or - where
/// both hold the same heap by id (`same_heap`) - each object with itself.
#[derive(Clone, Copy)]
pub enum Sides<'c> {
    Same,
    Canon(&'c Canon, &'c Canon),
}

/// The two states hold the same heap, object by object BY ID, with the same
/// roots (they forked and neither wrote since): the merge skips the `Canon`s.
pub fn same_heap<D: Domain>(t: &State<D>, f: &State<D>) -> bool {
    t.globals == f.globals && t.scope == f.scope && t.stack == f.stack && t.frag == f.frag && t.heap.same_as(&f.heap)
}

/// What a merge compares and pairs a state by: its shape, and the canonical
/// BFS order of its reachable objects (independent of allocation history
/// and of garbage).
pub struct Canon {
    shape: Shape,
    order: Vec<Root>,
}

impl Canon {
    pub fn of<D: Domain>(s: &State<D>) -> Result<Canon> {
        let (shape, order) = s.heap.shape_and_order(&s.roots())?;
        Ok(Canon { shape, order })
    }

    pub fn shape(&self) -> &Shape {
        &self.shape
    }
}

/// Both sides are only READ until the merge is known to happen: `collapse`
/// tries every pair and most refuse.
///
/// `held`: the objects both paths refer to BY ID outside their states (the
/// value they return, the operands of an expression not yet evaluated). Each
/// must pair with ITSELF: the merged state keeps `t`'s numbering, so an id
/// that is another object on `f`'s side (one path swapped two of a shape, or
/// made one under the same number) would name the wrong one on `f`'s lanes.
/// That is an ERROR, never a merge.
fn merge_inner<D: Domain>(
    d: &mut D,
    t: &State<D>,
    f: &State<D>,
    sides: Sides<'_>,
    over: Option<D::Bool>,
    held: &[Root],
) -> Result<Option<Merged<D>>> {
    // Two fragments of one literal split are different successors until the
    // call that split them returns.
    if t.frag != f.frag {
        return Ok(None);
    }
    if matches!(sides, Sides::Canon(ct, cf) if ct.shape != cf.shape) {
        return Ok(None);
    }
    // Two rooms are two successors, whatever their shapes.
    if !same_room(t, f) {
        return Ok(None);
    }

    let l = common_prefix(&t, &f);
    let rejoin = over.is_some();
    // Paths not diverging at one shared decision (not siblings) select on
    // `t.guard`, which is always correct.
    let cond = match (over, t.path.get(l), f.path.get(l)) {
        (Some(c), _, _) => c,
        (None, Some((ct, pt)), Some((cf, pf))) if ct == cf && pt != pf => {
            if *pt { ct.clone() } else { d.not(ct) }
        }
        _ => t.guard.clone(),
    };
    let cond = &cond;
    let path: Vec<(D::Bool, bool)> = t.path[..l].to_vec();

    // The result keeps the T SIDE'S NUMBERING: every id the caller holds (the
    // scope to return to, a half-built table) stays valid. Canonical order
    // only PAIRS the two sides.
    let (t_order, f_order): (&[Root], &[Root]) = match sides {
        Sides::Same => (&[], &[]),
        Sides::Canon(ct, cf) => (&ct.order, &cf.order),
    };
    if t_order.len() != f_order.len() {
        // Equal shapes guarantee this; if not, the shape misses something.
        bail!("merge: canonical orders disagree after equal shapes");
    }

    // A condition that reads an unknown atom cannot be selected on (its lanes
    // would decline the `Known` premise), nor one reading an input the trace
    // refuses merges on: two successors. A rejoin (`merge_on`) reports it.
    let refuse_selects = !rejoin && (d.reads_unknown_atom(cond) || d.reads_merge_refused(cond));
    let mut joined = Joined { writes: Vec::new(), selects: false, first_select: None };
    for (rt, rf) in t_order.iter().zip(f_order.iter()) {
        match (rt, rf) {
            (Root::Table(a), Root::Table(b)) => {
                let (ta, tb) = (&t.heap.tables[a], &f.heap.tables[b]);
                for (k, va) in &ta.hash {
                    let vb = tb.hash.get(k).ok_or_else(|| {
                        anyhow::anyhow!("merge: key {:?} missing after equal shapes", k)
                    })?;
                    joined.slot(d, cond,*rt, || SlotKey::Hash(*k), va, vb)?;
                }
                for (i, va) in ta.arr.iter().enumerate() {
                    joined.slot(d, cond,*rt, || SlotKey::Arr(i), va, &tb.arr[i])?;
                }
                for (k, va) in &ta.ints {
                    let vb = tb.ints.get(k).ok_or_else(|| {
                        anyhow::anyhow!("merge: index {} missing after equal shapes", k)
                    })?;
                    joined.slot(d, cond,*rt, || SlotKey::Int(*k), va, vb)?;
                }
            }
            (Root::Scope(a), Root::Scope(b)) => {
                // Equal shapes declare the same locals.
                let (sa, sb) = (&t.heap.scopes[a], &f.heap.scopes[b]);
                for ((i, va), (_, vb)) in sa.declared().zip(sb.declared()) {
                    joined.slot(d, cond, *rt, || SlotKey::Var(i, sa.locals[i]), va, vb)?;
                }
            }
            // A closure is immutable; it is in the order only so its scope
            // is visited.
            (Root::Closure(_), Root::Closure(_)) => {}
            _ => bail!("merge: canonical orders disagree in kind after equal shapes"),
        }
        if refuse_selects && joined.selects {
            return Ok(None);
        }
    }

    let Joined { writes, selects, first_select } = joined;
    if selects && refuse_selects {
        return Ok(None);
    }
    // The merge happens: t's heap, collected, with the joined slots written.
    let mut heap = t.heap.clone();
    heap.gc(&t.roots());
    for (root, key, v) in writes {
        match (root, key) {
            (Root::Table(a), SlotKey::Hash(k)) => {
                heap.tables.get_mut(&a).unwrap().hash.insert(k, v);
            }
            (Root::Table(a), SlotKey::Arr(i)) => heap.tables.get_mut(&a).unwrap().arr[i] = v,
            (Root::Table(a), SlotKey::Int(k)) => {
                heap.tables.get_mut(&a).unwrap().ints.insert(k, v);
            }
            (Root::Scope(a), SlotKey::Var(i, _)) => heap.declare(a, i, v),
            (root, key) => bail!("merge: slot {} written into {root:?}", key.at(root)),
        }
    }
    // The arc capture, per case: selected like the heap's values (refused
    // on an undecided condition); literal-split fragments must agree on it.
    let arc = match (&t.arc, &f.arc) {
        (None, None) => None,
        (Some(a), Some(b)) if a == b => Some(a.clone()),
        (Some(_), Some(_)) if rejoin => bail!("merge: a literal split's fragments differ in the player's remainder split (the arc capture)"),
        (Some(_), Some(_)) if refuse_selects => return Ok(None),
        (Some(a), Some(b)) => {
            let axis = |d: &mut D, x: &ArcAxis<D>, y: &ArcAxis<D>| ArcAxis {
                took: d.sel_bool(cond, &x.took, &y.took),
                pre: d.sel_num(cond, &x.pre, &y.pre),
                frag: d.sel_num(cond, &x.frag, &y.frag),
                ox: d.sel_num(cond, &x.ox, &y.ox),
            };
            Some(Box::new([axis(d, &a[0], &b[0]), axis(d, &a[1], &b[1])]))
        }
        _ => bail!("merge: one side captures the player's remainder split and the other does not"),
    };
    for r in held {
        let at = |order: &[Root]| order.iter().position(|o| o == r);
        ensure!(
            at(t_order) == at(f_order),
            "merge: {r:?}, which both paths hold outside their states, is two objects: the merge would pair each with another (one path reordered or replaced objects of one shape)"
        );
    }
    let state = State {
        heap,
        globals: t.globals,
        scope: t.scope,
        stack: t.stack.clone(),
        guard: d.or(&t.guard, &f.guard),
        ended: d.sel_bool(cond, &t.ended, &f.ended),
        path,
        frag: t.frag.clone(),
        arc,
    };
    Ok(Some(Merged { state, cond: cond.clone(), selects, first_select }))
}

/// A slot of a merge, in `t`'s numbering.
enum SlotKey {
    Hash(Name),
    Arr(usize),
    Int(i16),
    /// A local's slot, and its name.
    Var(usize, Name),
}

impl SlotKey {
    fn at(&self, root: Root) -> String {
        let id = match root {
            Root::Table(a) => a as u64,
            Root::Scope(a) => a as u64,
            Root::Closure(a) => a as u64,
        };
        match self {
            SlotKey::Hash(k) => format!("table {id} [{k:?}]"),
            SlotKey::Arr(i) => format!("table {id} [{i}]"),
            SlotKey::Int(k) => format!("table {id} [int {k}]"),
            SlotKey::Var(_, k) => format!("local {k:?}"),
        }
    }
}

/// A merge's joined slots before the heap is copied: those whose join
/// differs from `t`'s value, and whether a select survived.
struct Joined<D: Domain> {
    writes: Vec<(Root, SlotKey, Value<D>)>,
    selects: bool,
    /// The first slot whose join left a select, with its two values.
    first_select: Option<String>,
}

impl<D: Domain> Joined<D> {
    #[allow(clippy::too_many_arguments)]
    fn slot(
        &mut self,
        d: &mut D,
        cond: &D::Bool,
        root: Root,
        key: impl FnOnce() -> SlotKey,
        a: &Value<D>,
        b: &Value<D>,
    ) -> Result<()> {
        let j = join(d, cond, a, b)?;
        // Only the selects THIS merge made read `cond`'s value bit: a select an
        // earlier merge left in a slot both sides share reads its own condition.
        let sel = a != b && d.is_select(&j);
        let first = sel && self.first_select.is_none();
        let changed = j != *a;
        if first || changed {
            let key = key();
            if first {
                let show = |d: &D, v: &Value<D>| match v {
                    Value::Num(n) => d.describe(n),
                    other => format!("{other:?}"),
                };
                self.first_select = Some(format!("{} = {} against {}", key.at(root), show(d, a), show(d, b)));
            }
            if changed {
                self.writes.push((root, key, j));
            }
        }
        self.selects |= sel;
        Ok(())
    }
}

/// Merge one slot. Only numbers and booleans can differ (the shapes agreed),
/// so this is where `Sel` nodes come from; `Graph::fold` collapses equal arms.
pub fn join<D: Domain>(d: &mut D, cond: &D::Bool, a: &Value<D>, b: &Value<D>) -> Result<Value<D>> {
    Ok(match (a, b) {
        // A condition no lane decides, over values every lane holds alike: the
        // join, not a select (`Domain::join_num_independent`).
        (Value::Num(x), Value::Num(y)) => Value::Num(match d.join_num_independent(cond, x, y) {
            Some(j) => j,
            None => d.sel_num(cond, x, y),
        }),
        (Value::Bool(x), Value::Bool(y)) => Value::Bool(match d.join_bool_independent(cond, x, y) {
            Some(j) => j,
            None => d.sel_bool(cond, x, y),
        }),
        // The shapes agreed, and the result keeps t's structure.
        (x, Value::Table(_) | Value::Func(_) | Value::Nil | Value::Str(_)
            | Value::Builtin(_)) => x.clone(),
        (x, y) => bail!("merge: {:?} and {:?} after equal shapes", x, y),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::pico8_num::Pico8Num as P8;
    use crate::trace::domain::{Cmp, Symbolic};
    use crate::transpile::graph::Op;

    /// Where a path's model ended is merged PER CASE: the lanes the merged
    /// state takes from one side ended where that side's did, and no more.
    #[test]
    fn where_a_path_ended_merges_per_case() {
        let mut d = Symbolic::default();
        let mut t: State<Symbolic<P8>> = State::new(&mut d);
        let mut f = t.clone();
        let sym = d.graph.leaf(Op::Cell(1));
        let zero = d.num(P8::from_i16(0));
        let cond = d.compare(Cmp::Gt, &sym, &zero).unwrap();
        t.guard = cond;
        f.guard = d.not(&cond);
        t.path.push((cond, true));
        f.path.push((cond, false));
        // Only `t`'s loop ran out, where some other condition holds.
        let over = d.graph.leaf(Op::Cell(2));
        t.ended = over;
        let m = merge(&mut d, &t, &f).unwrap().expect("same shape merges").state;
        assert_eq!(m.ended, d.graph.fold(Op::And, vec![cond, over]), "ended only on t's lanes");
    }

    /// Two states that differ in one field merge with one select; everything
    /// they agree on stays a single node.
    #[test]
    fn merging_costs_a_select_only_where_the_arms_disagree() {
        let mut d = Symbolic::default();
        let mut s: State<Symbolic<P8>> = State::new(&mut d);
        let player = s.heap.new_table();
        s.set_global("p", Value::Table(player));

        let same = d.num(P8::from_i16(7));
        let a = d.num(P8::from_i16(1));
        let b = d.num(P8::from_i16(2));
        {
            let t = s.heap.tables.get_mut(&player).unwrap();
            t.hash.insert(Name::of("untouched"), Value::Num(same));
            t.hash.insert(Name::of("x"), Value::Num(a));
        }
        let mut f = s.clone();
        f.heap.tables.get_mut(&player).unwrap().hash.insert(Name::of("x"), Value::Num(b));

        let sym = d.graph.leaf(Op::Cell(1));
        let zero = d.num(P8::from_i16(0));
        let cond = d.compare(Cmp::Gt, &sym, &zero).unwrap();
        assert_eq!(d.decide(&cond), None);
        s.guard = cond.clone();
        f.guard = d.not(&cond);

        let m = merge(&mut d, &s, &f).unwrap().expect("same shape merges").state;
        let Some(&Value::Table(player_m)) = m.global("p") else { panic!("expected a table") };
        let tab = &m.heap.tables[&player_m];
        // The agreed field is the SAME node, not a select of it with itself.
        assert_eq!(tab.hash[&Name::of("untouched")], Value::Num(same));
        let x = match tab.hash[&Name::of("x")] {
            Value::Num(n) => n,
            ref v => panic!("expected a number, got {:?}", v),
        };
        assert_eq!(d.graph.get(x).op, Op::Sel);
        assert_eq!(d.graph.get(x).args, vec![cond, a, b]);
    }

    /// The merge selects on the separating DECISION `c`, not on the guards
    /// (both under an outer `g`); the merged guard is still their OR.
    #[test]
    fn a_merge_selects_on_the_separating_decision_not_the_guard() {
        let mut d = Symbolic::default();
        let mut s: State<Symbolic<P8>> = State::new(&mut d);
        let a = d.num(P8::from_i16(1));
        let b = d.num(P8::from_i16(2));
        s.set_global("x", Value::Num(a));
        let zero = d.num(P8::from_i16(0));
        let cell1 = d.graph.leaf(Op::Cell(1));
        let cell2 = d.graph.leaf(Op::Cell(2));
        let g = d.compare(Cmp::Gt, &cell1, &zero).unwrap();
        let c = d.compare(Cmp::Gt, &cell2, &zero).unwrap();
        s.guard = g;
        s.path.push((g, true));
        let (t, f) = split(&mut d, s, &c);
        let (mut t, f) = (t.unwrap(), f.unwrap());
        t.set_global("x", Value::Num(b));
        let (tg, fg) = (t.guard, f.guard);

        let m = merge(&mut d, &t, &f).unwrap().expect("same shape merges");
        assert_eq!(m.cond, c, "siblings share a split: the select condition is the branch condition");
        let Some(&Value::Num(x)) = m.state.global("x") else { panic!("expected a number") };
        assert_eq!(d.graph.get(x).args, vec![c, b, a]);
        assert_eq!(m.state.guard, d.or(&tg, &fg), "the guard is still the OR of both sides");
        assert_eq!(m.state.path, vec![(g, true)], "the merged path is the common prefix");

        // Paths not diverging at one shared decision fall back to the guard.
        let mut p: State<Symbolic<P8>> = State::new(&mut d);
        (p.guard, p.path) = (g, vec![(g, true)]);
        let mut q = p.clone();
        q.guard = c;
        q.path = vec![(c, false)];
        let m = merge(&mut d, &p, &q).unwrap().expect("same shape merges");
        assert_eq!(m.cond, g);
    }

    /// Different shapes are different successors, not a merge failure.
    #[test]
    fn differing_shapes_do_not_merge() {
        let mut d = Symbolic::default();
        let mut s: State<Symbolic<P8>> = State::new(&mut d);
        let obj = s.heap.new_table();
        s.heap.tables.get_mut(&s.globals).unwrap().arr.push(Value::Table(obj));

        // The other arm killed it: a shorter array, a different shape.
        let mut f = s.clone();
        f.heap.tables.get_mut(&f.globals).unwrap().arr.clear();

        let sym = d.graph.leaf(Op::Cell(1));
        let zero = d.num(P8::from_i16(0));
        let cond = d.compare(Cmp::Gt, &sym, &zero).unwrap();
        s.guard = cond.clone();
        f.guard = d.not(&cond);
        assert!(merge(&mut d, &s, &f).unwrap().is_none());
    }

    /// Garbage left by different routes does not make two shapes differ.
    #[test]
    fn garbage_does_not_prevent_a_merge() {
        let mut d = Symbolic::default();
        let mut s: State<Symbolic<P8>> = State::new(&mut d);
        let mut f = s.clone();
        // One arm allocated a temporary nothing points at.
        let _garbage = f.heap.new_table();
        assert_ne!(s.heap.tables.len(), f.heap.tables.len());

        let sym = d.graph.leaf(Op::Cell(1));
        let zero = d.num(P8::from_i16(0));
        let cond = d.compare(Cmp::Gt, &sym, &zero).unwrap();
        s.guard = cond.clone();
        f.guard = d.not(&cond);
        assert!(merge(&mut d, &s, &f).unwrap().is_some());
    }
}

/// Split a state on an undecided condition. Each side's guard picks up the
/// literal; a side whose guard folds to false is DEAD and not returned.
pub fn split<D: Domain>(
    d: &mut D,
    s: State<D>,
    cond: &D::Bool,
) -> (Option<State<D>>, Option<State<D>>) {
    let ncond = d.not(cond);
    let gt = d.and(&s.guard, cond);
    let gf = d.and(&s.guard, &ncond);
    let live = |d: &D, g: &D::Bool| d.decide(g) != Some(false);
    let t = if live(d, &gt) {
        let mut x = s.clone();
        x.guard = gt;
        x.path.push((cond.clone(), true));
        Some(x)
    } else {
        None
    };
    let f = if live(d, &gf) {
        let mut x = s;
        x.guard = gf;
        x.path.push((cond.clone(), false));
        Some(x)
    } else {
        None
    };
    (t, f)
}
