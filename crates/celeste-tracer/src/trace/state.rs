//! A traced state, and MERGE: at an undecided branch the tracer runs both
//! arms from a copy of the state; two results whose SHAPES agree differ only
//! in symbolic values and become one state with a `Sel` at every slot that
//! differs. States whose shapes differ are different successors.

use anyhow::{bail, ensure, Result};

use super::domain::Domain;
use super::heap::{Heap, Root, ScopeId, Shape, SlotKey, TableId, Value};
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
    let players = st.objects_of_type(PLAYER);
    anyhow::ensure!(players.len() <= 1, "arc capture: {} player objects at the frame's end", players.len());
    let Some(pl) = players.first() else { return Ok(None) };
    let rem = |k: usize| match st.at(*pl, &[REM, AXES[k]]) {
        Some(Value::Num(n)) => Ok(n.clone()),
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
    pairs.sort_by_key(|p| std::cmp::Reverse(p.0));
    pairs.into_iter().map(|(_, i, j)| (i, j)).collect()
}

pub struct Merged<D: Domain> {
    pub state: State<D>,
    /// The condition every merged value selects on - true on `t`'s lanes.
    pub cond: D::Bool,
    /// The first slot whose join left a select (so the kernel reads `cond`'s
    /// value bit on this state's lanes), with its two values: what a refused
    /// rejoin names (`Interp::rejoin_fragments`).
    pub select: Option<String>,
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

    /// What is `fields` down from the table `t`.
    pub fn at(&self, t: TableId, fields: &[&str]) -> Option<&Value<D>> {
        let (f, rest) = fields.split_first()?;
        match (self.heap.tables[&t].hash.get(&Name::of(f))?, rest) {
            (v, []) => Some(v),
            (Value::Table(t), rest) => self.at(*t, rest),
            _ => None,
        }
    }

    /// The objects whose `type` is the global `ty`'s table (not a list
    /// position: which object is the player changes).
    pub fn objects_of_type(&self, ty: &str) -> Vec<TableId> {
        let (Some(ty @ Value::Table(_)), Some(Value::Table(objects))) = (self.global(ty), self.global("objects")) else { return Vec::new() };
        let tables = self.heap.tables[objects].arr.iter().filter_map(|o| if let Value::Table(t) = o { Some(*t) } else { None });
        tables.filter(|t| self.at(*t, &["type"]) == Some(ty)).collect()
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

/// `merge` of two states not yet paired, on a GIVEN condition: what a literal
/// split's fragments rejoin on (`Interp::rejoin_fragments`), whose paths do
/// not diverge at a decision.
pub fn merge_on<D: Domain>(d: &mut D, t: &State<D>, f: &State<D>, cond: D::Bool, held: &[Root]) -> Result<Option<Merged<D>>> {
    if aligned(t, f) {
        return merge(d, t, f, Sides::Aligned, Some(cond), held);
    }
    merge(d, t, f, Sides::Canon(&Canon::of(t), &Canon::of(f)), Some(cond), held)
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

/// How a merge pairs its two sides' objects: each with itself where the two
/// are `aligned`, else by their `Canon`s.
#[derive(Clone, Copy)]
pub enum Sides<'c> {
    Aligned,
    Canon(&'c Canon, &'c Canon),
}

/// Do two states hold the same objects BY ID, but for their numbers and
/// booleans? Two forks of one state that only wrote data do; their shapes and
/// canonical orders are then equal, and a merge needs neither. (Where every
/// object both hold is alike, or reachable from neither's roots, so is
/// everything reachable: a root is in both, and what an object refers to is
/// in each heap that holds it.)
pub fn aligned<D: Domain>(t: &State<D>, f: &State<D>) -> bool {
    if t.globals != f.globals || t.scope != f.scope || t.stack != f.stack {
        return false;
    }
    let unlike: Vec<Root> = t.heap.differing(&f.heap).into_iter().filter(|r| !t.heap.alike(&f.heap, *r)).collect();
    unlike.is_empty() || !t.heap.reachable(&t.roots()).order.iter().any(|r| unlike.contains(r))
}

/// What a merge compares and pairs a state by: its shape, and the canonical
/// order of its reachable objects.
#[derive(PartialEq)]
pub struct Canon {
    shape: Shape,
    order: Vec<Root>,
}

impl Canon {
    pub fn of<D: Domain>(s: &State<D>) -> Canon {
        let (shape, order) = s.heap.shape_and_order(&s.roots());
        Canon { shape, order }
    }

    pub fn shape(&self) -> &Shape {
        &self.shape
    }
}

/// Merge `t` (condition true) and `f` (condition false), paired by `sides`, if
/// their shapes allow it; `None` means they are different successors. The
/// condition is `over`, else the separating decision (`State::path`), else
/// `t.guard`; the merged guard is the OR, which needs the guards disjoint
/// (`State::guard`). Both sides are only READ until the merge is known to
/// happen: `collapse` tries every pair and most refuse.
///
/// `held`: the objects both paths refer to BY ID outside their states (the
/// value they return, the operands of an expression not yet evaluated). Each
/// must pair with ITSELF: the merged state keeps `t`'s numbering, so an id
/// that is another object on `f`'s side (one path swapped two of a shape, or
/// made one under the same number) would name the wrong one on `f`'s lanes.
/// That is an ERROR, never a merge.
pub fn merge<D: Domain>(d: &mut D, t: &State<D>, f: &State<D>, sides: Sides<'_>, over: Option<D::Bool>, held: &[Root]) -> Result<Option<Merged<D>>> {
    // Two fragments of one literal split are different successors until the
    // call that split them returns.
    if t.frag != f.frag {
        return Ok(None);
    }
    match sides {
        Sides::Canon(ct, cf) if ct.shape != cf.shape => return Ok(None),
        Sides::Canon(..) => {}
        Sides::Aligned => debug_assert!(Canon::of(t) == Canon::of(f), "aligned states are of one shape, numbered alike"),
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
        Sides::Aligned => (&[], &[]),
        Sides::Canon(ct, cf) => (&ct.order, &cf.order),
    };
    // Equal shapes guarantee this; if not, the shape misses something.
    ensure!(t_order.len() == f_order.len(), "merge: canonical orders disagree after equal shapes");
    // The pairs whose slots may differ (one both sides hold alike joins to
    // itself), in canonical order.
    let written = t.heap.differing(&f.heap);
    let pairs: Vec<(Root, Root)> = match sides {
        Sides::Aligned if written.is_empty() => Vec::new(),
        Sides::Aligned => t.heap.reachable(&t.roots()).order.into_iter().filter(|r| written.contains(r)).map(|r| (r, r)).collect(),
        Sides::Canon(..) => t_order.iter().copied().zip(f_order.iter().copied()).filter(|(a, b)| a != b || written.contains(a)).collect(),
    };

    // A condition that reads an unknown atom cannot be selected on (its lanes
    // would decline the `Known` premise), nor one reading an input the trace
    // refuses merges on: two successors. A rejoin (`merge_on`) reports it.
    let refuse_selects = !rejoin && (d.reads_unknown_atom(cond) || d.reads_merge_refused(cond));
    let mut joined = Joined { writes: Vec::new(), select: None };
    for (rt, rf) in pairs {
        for ((k, a), (l, b)) in t.heap.slots(rt).into_iter().zip(f.heap.slots(rf)) {
            ensure!(k == l, "merge: {k:?} against {l:?} after equal shapes");
            if a != b {
                joined.slot(d, cond, rt, k, a, b)?;
            }
        }
        if refuse_selects && joined.select.is_some() {
            return Ok(None);
        }
    }

    let Joined { writes, select } = joined;
    // The merge happens: t's heap with the joined slots written.
    let mut heap = t.heap.clone();
    heap.tidy(&[&t.roots()[..], held].concat());
    for (root, key, v) in writes {
        heap.write(root, key, v);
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
    Ok(Some(Merged { state, cond: cond.clone(), select }))
}

/// A merge's joined slots before the heap is copied: those whose join
/// differs from `t`'s value, and `Merged::select`.
struct Joined<D: Domain> {
    writes: Vec<(Root, SlotKey, Value<D>)>,
    select: Option<String>,
}

impl<D: Domain> Joined<D> {
    /// The slot `key` of `t`'s object `root`, `a` there and `b` in `f`.
    fn slot(&mut self, d: &mut D, cond: &D::Bool, root: Root, key: SlotKey, a: &Value<D>, b: &Value<D>) -> Result<()> {
        let j = join(d, cond, a, b)?;
        // Only the selects THIS merge made read `cond`'s value bit: a select an
        // earlier merge left in a slot both sides share reads its own condition.
        if d.is_select(&j) {
            self.select.get_or_insert_with(|| {
                let show = |v: &Value<D>| match v {
                    Value::Num(n) => d.describe(n),
                    other => format!("{other:?}"),
                };
                format!("{root:?} {key:?} = {} against {}", show(a), show(b))
            });
        }
        if j != *a {
            self.writes.push((root, key, j));
        }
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

/// Split a state on an undecided condition. Each side's guard picks up the
/// literal; a side whose guard folds to false is DEAD and not returned.
pub fn split<D: Domain>(d: &mut D, s: State<D>, cond: &D::Bool) -> (Option<State<D>>, Option<State<D>>) {
    let ncond = d.not(cond);
    let guards = [d.and(&s.guard, cond), d.and(&s.guard, &ncond)];
    let [t, f] = guards.map(|g| (d.decide(&g) != Some(false)).then_some(g));
    let side = |mut s: State<D>, guard, way| {
        s.guard = guard;
        s.path.push((cond.clone(), way));
        s
    };
    (t.map(|g| side(s.clone(), g, true)), f.map(|g| side(s, g, false)))
}
