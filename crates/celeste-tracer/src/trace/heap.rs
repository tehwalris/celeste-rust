//! The CONCRETE heap the tracer keeps while the values go symbolic: tables,
//! fields, lengths, closure identity and scope structure are facts at trace
//! time; only game DATA is symbolic, and nothing indexes the heap with it
//! (where something does, the tracer REFUSES: `domain::refuse_unknown`).
//! Every lexical scope is a heap object and a closure captures it by id, so
//! writing through an upvalue needs no capture analysis.

use std::collections::BTreeMap;
use std::sync::Arc;

use super::ast::{Body, Local, Locals};
use super::domain::Domain;
use super::name::Name;

pub type TableId = u32;
pub type ScopeId = u32;
pub type ClosureId = u32;

#[derive(Clone)]
pub enum Value<D: Domain> {
    Nil,
    Num(D::Num),
    Bool(D::Bool),
    Str(Arc<str>),
    Table(TableId),
    /// A closure: a HEAP OBJECT with identity, referred to by id. PICO-8 (Lua
    /// 5.2, measured) CACHES closures: identity is (prototype, upvalue cells),
    /// so two calls of a body with no upvalues return the SAME closure. This
    /// model approximates the cells by the enclosing scope, so `==` on two
    /// closures is refused rather than answered.
    Func(ClosureId),
    Builtin(&'static str),
}

impl<D: Domain> PartialEq for Value<D> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value::Nil, Value::Nil) => true,
            (Value::Num(a), Value::Num(b)) => a == b,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Str(a), Value::Str(b)) => a == b,
            (Value::Table(a), Value::Table(b)) => a == b,
            // Reference equality, which is Lua's.
            (Value::Func(a), Value::Func(b)) => a == b,
            (Value::Builtin(a), Value::Builtin(b)) => a == b,
            _ => false,
        }
    }
}

impl<D: Domain> std::fmt::Debug for Value<D> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Value::Nil => write!(f, "nil"),
            // Tag the kind: domains render a Num and a Bool alike.
            Value::Num(n) => write!(f, "num({:?})", n),
            Value::Bool(b) => write!(f, "bool({:?})", b),
            Value::Str(s) => write!(f, "{:?}", s),
            Value::Table(t) => write!(f, "table#{}", t),
            Value::Func(c) => write!(f, "closure#{}", c),
            Value::Builtin(n) => write!(f, "builtin:{}", n),
        }
    }
}

/// A Lua table: a string part, an ARRAY part and an integer part, the split
/// Lua itself has. The integer part must exist because `#` depends on it: on
/// a real PICO-8 (`lua/probe/tables.lua`), `t={} t[3]="c"` has `#t == 0`,
/// and `t[1]="a" t[2]="b"` then gives 3 once the array part absorbs the gap.
#[derive(Clone, Default)]
pub struct Table<D: Domain> {
    pub hash: BTreeMap<Name, Value<D>>,
    /// The array part. May contain explicit `Nil`s (Lua does not shrink it).
    pub arr: Vec<Value<D>>,
    /// Integer keys OUTSIDE the array part, absorbed into `arr` when an append
    /// closes the gap.
    pub ints: BTreeMap<i16, Value<D>>,
}

impl<D: Domain> Table<D> {
    /// Every value the table holds: the ONE place that knows a table has
    /// three parts (`gc` and `shape` go through it).
    pub fn values(&self) -> impl Iterator<Item = &Value<D>> {
        self.hash.values().chain(self.arr.iter()).chain(self.ints.values())
    }

    /// `#t`, when this model can answer it exactly; `None` means raise. Lua's
    /// `luaH_getn` depends on the array part's CAPACITY (the table's history),
    /// which this model does not track; the answer is exact when the integer
    /// part is empty and the array part has no INTERIOR hole. Trailing holes are
    /// fine (`__array_table_drop_last` leaves them, and `del` takes `#` next).
    pub fn len(&self) -> Option<usize> {
        if !self.ints.is_empty() {
            return None;
        }
        let last = self
            .arr
            .iter()
            .rposition(|v| !matches!(v, Value::Nil))
            .map_or(0, |i| i + 1);
        if self.arr[..last].iter().any(|v| matches!(v, Value::Nil)) {
            return None;
        }
        Some(last)
    }

    /// `name = v` for a GLOBAL, Lua's way: assigning nil removes the key (an
    /// explicit `Nil` global is a structural slot: a cleared global would be a
    /// different SHAPE from a never-set one). Globals only: an object FIELD
    /// assigned nil keeps its slot (the cart does it to every object of a type
    /// alike); removing it would move every key for no merge.
    pub fn set_global(&mut self, name: Name, v: Value<D>) {
        if matches!(v, Value::Nil) {
            self.hash.remove(&name);
        } else {
            self.hash.insert(name, v);
        }
    }

    pub fn get_index(&self, i: i16) -> Option<&Value<D>> {
        if i >= 1 && (i as usize) <= self.arr.len() {
            Some(&self.arr[i as usize - 1])
        } else {
            self.ints.get(&i)
        }
    }

    pub fn set_index(&mut self, i: i16, v: Value<D>) {
        if i >= 1 && (i as usize) <= self.arr.len() {
            self.arr[i as usize - 1] = v;
            return;
        }
        if i >= 1 && i as usize == self.arr.len() + 1 {
            self.arr.push(v);
            // The array part absorbs the integer keys right after it.
            while let Ok(k) = i16::try_from(self.arr.len() + 1) {
                match self.ints.remove(&k) {
                    Some(next) => self.arr.push(next),
                    None => break,
                }
            }
            return;
        }
        // Assigning nil to an absent key is not a key.
        if matches!(v, Value::Nil) {
            self.ints.remove(&i);
        } else {
            self.ints.insert(i, v);
        }
    }
}

#[derive(Clone)]
pub struct Scope<D: Domain> {
    pub locals: Locals,
    /// Per local its value, once declared.
    pub vars: Vec<Option<Value<D>>>,
    pub parent: Option<ScopeId>,
}

impl<D: Domain> Scope<D> {
    /// The locals declared so far, by slot.
    pub fn declared(&self) -> impl Iterator<Item = (usize, &Value<D>)> {
        self.vars.iter().enumerate().filter_map(|(i, v)| Some((i, v.as_ref()?)))
    }
}

/// A closure object: its function body and captured scope, both immutable.
#[derive(Clone)]
pub struct Closure<D: Domain> {
    pub body: &'static Body<D::A>,
    pub env: ScopeId,
}

/// Objects by id, COPY ON WRITE: a clone shares every object until one side
/// writes it, so a fork costs what its two sides write.
#[derive(Clone)]
pub struct Objects<T>(Arc<Vec<(u32, Arc<T>)>>);

impl<T> Default for Objects<T> {
    fn default() -> Self {
        Objects(Default::default())
    }
}

impl<T> Objects<T> {
    fn find(&self, id: u32) -> Option<usize> {
        self.0.binary_search_by_key(&id, |o| o.0).ok()
    }

    pub fn get(&self, id: &u32) -> Option<&T> {
        Some(&self.0[self.find(*id)?].1)
    }

    pub fn iter(&self) -> impl Iterator<Item = (u32, &T)> {
        self.0.iter().map(|(id, o)| (*id, &**o))
    }
}

impl<T> Objects<T> {
    /// The ids of the objects both hold and one has written since they were
    /// one.
    fn differing(&self, o: &Self) -> Vec<u32> {
        if Arc::ptr_eq(&self.0, &o.0) {
            return Vec::new();
        }
        let mut theirs = o.0.iter().peekable();
        let mut out = Vec::new();
        for (id, x) in &*self.0 {
            while theirs.next_if(|y| y.0 < *id).is_some() {}
            if theirs.next_if(|y| y.0 == *id).is_some_and(|y| !Arc::ptr_eq(x, &y.1)) {
                out.push(*id);
            }
        }
        out
    }
}

impl<T: Clone> Objects<T> {
    pub fn get_mut(&mut self, id: &u32) -> Option<&mut T> {
        let i = self.find(*id)?;
        Some(Arc::make_mut(&mut Arc::make_mut(&mut self.0)[i].1))
    }

    /// A new object: its id is past every one before.
    fn push(&mut self, id: u32, o: T) {
        Arc::make_mut(&mut self.0).push((id, Arc::new(o)));
    }

    fn retain(&mut self, live: impl Fn(u32) -> bool) {
        if !self.0.iter().all(|o| live(o.0)) {
            Arc::make_mut(&mut self.0).retain(|o| live(o.0));
        }
    }
}

impl<T> std::ops::Index<&u32> for Objects<T> {
    type Output = T;
    fn index(&self, id: &u32) -> &T {
        self.get(id).expect("a live object")
    }
}

#[derive(Clone, Default)]
pub struct Heap<D: Domain> {
    pub tables: Objects<Table<D>>,
    pub scopes: Objects<Scope<D>>,
    pub closures: Objects<Closure<D>>,
    next: u32,
    /// The objects past which a merge collects the heap (`tidy`).
    tidy_at: usize,
}

impl<D: Domain> Heap<D> {
    fn fresh(&mut self) -> u32 {
        let id = self.next;
        self.next += 1;
        id
    }

    pub fn new_table(&mut self) -> TableId {
        let id = self.fresh();
        self.tables.push(id, Table::default());
        id
    }

    pub fn new_closure(&mut self, body: &'static Body<D::A>, env: ScopeId) -> ClosureId {
        let id = self.fresh();
        self.closures.push(id, Closure { body, env });
        id
    }

    /// A scope of `locals`, none declared yet.
    pub fn new_scope(&mut self, parent: Option<ScopeId>, locals: Locals) -> ScopeId {
        let id = self.fresh();
        self.scopes.push(id, Scope { locals, vars: vec![None; locals.len()], parent });
        id
    }

    /// The scope the local `l` is in, as seen from `scope`.
    fn scope_of(&self, mut scope: ScopeId, l: Local) -> ScopeId {
        for _ in 0..l.hops {
            scope = self.scopes[&scope].parent.expect("a local's scope is around its reader's");
        }
        scope
    }

    pub fn local(&self, scope: ScopeId, l: Local) -> &Value<D> {
        self.scopes[&self.scope_of(scope, l)].vars[l.slot].as_ref().expect("a local is declared before it is read")
    }

    pub fn set_local(&mut self, scope: ScopeId, l: Local, v: Value<D>) {
        let scope = self.scope_of(scope, l);
        self.declare(scope, l.slot, v);
    }

    pub fn declare(&mut self, scope: ScopeId, slot: usize, v: Value<D>) {
        self.scopes.get_mut(&scope).expect("a live scope").vars[slot] = Some(v);
    }

    /// Drop everything unreachable from `roots`.
    pub fn gc(&mut self, roots: &[Root]) {
        let live = self.reachable(roots);
        let live = |id: u32| live.number(id).is_some();
        self.tables.retain(live);
        self.scopes.retain(live);
        self.closures.retain(live);
    }

    /// `gc` where the heap has doubled since the last one.
    pub fn tidy(&mut self, roots: &[Root]) {
        let len = |h: &Self| h.tables.0.len() + h.scopes.0.len() + h.closures.0.len();
        if len(self) > self.tidy_at {
            self.gc(roots);
            self.tidy_at = 2 * len(self);
        }
    }

    /// Every object reachable from `roots`, in canonical order.
    pub fn reachable(&self, roots: &[Root]) -> Reached {
        let mut out = Reached { order: Vec::new(), numbers: vec![0; self.next as usize] };
        roots.iter().for_each(|r| out.see(*r));
        let mut i = 0;
        while let Some(&r) = out.order.get(i) {
            i += 1;
            match r {
                Root::Closure(c) => out.see(Root::Scope(self.closures[&c].env)),
                Root::Table(t) => self.tables[&t].values().for_each(|v| out.see_value(v)),
                Root::Scope(s) => {
                    let sc = &self.scopes[&s];
                    sc.vars.iter().flatten().for_each(|v| out.see_value(v));
                    sc.parent.into_iter().for_each(|p| out.see(Root::Scope(p)));
                }
            }
        }
        out
    }

    /// The objects both heaps hold BY ID that one has written since the two
    /// were one.
    pub fn differing(&self, o: &Self) -> Vec<Root> {
        let tables = self.tables.differing(&o.tables).into_iter().map(Root::Table);
        let scopes = self.scopes.differing(&o.scopes).into_iter().map(Root::Scope);
        tables.chain(scopes).chain(self.closures.differing(&o.closures).into_iter().map(Root::Closure)).collect()
    }

    /// Is object `r` the same in both heaps, but for its numbers and booleans?
    pub fn alike(&self, o: &Self, r: Root) -> bool {
        let data = |a: &Value<D>, b: &Value<D>| matches!((a, b), (Value::Num(_), Value::Num(_)) | (Value::Bool(_), Value::Bool(_)));
        let (mine, theirs) = (self.slots(r), o.slots(r));
        let slots = || mine.len() == theirs.len() && mine.iter().zip(&theirs).all(|((k, a), (l, b))| k == l && (data(a, b) || a == b));
        match r {
            Root::Table(_) => slots(),
            Root::Scope(s) => self.scopes[&s].parent == o.scopes[&s].parent && slots(),
            Root::Closure(c) => std::ptr::eq(self.closures[&c].body, o.closures[&c].body) && self.closures[&c].env == o.closures[&c].env,
        }
    }

    /// The id the next object will have (`drop_scopes`).
    pub fn mark(&self) -> u32 {
        self.next
    }

    /// Drop the scopes made since the `mark`, all of them left: unless a
    /// closure made since may hold one.
    pub fn drop_scopes(&mut self, mark: u32) {
        let made = |id: Option<u32>| id.is_some_and(|id| id >= mark);
        if made(self.scopes.0.last().map(|s| s.0)) && !made(self.closures.0.last().map(|c| c.0)) {
            let scopes = Arc::make_mut(&mut self.scopes.0);
            scopes.truncate(scopes.partition_point(|s| s.0 < mark));
        }
    }

    /// The slots of object `r`, in order (a closure has none: it is immutable).
    pub fn slots(&self, r: Root) -> Vec<(SlotKey, &Value<D>)> {
        match r {
            Root::Table(t) => {
                let t = &self.tables[&t];
                let (hash, arr, ints) = (t.hash.iter().map(|(k, v)| (SlotKey::Hash(*k), v)), t.arr.iter().enumerate().map(|(i, v)| (SlotKey::Arr(i), v)), t.ints.iter().map(|(k, v)| (SlotKey::Int(*k), v)));
                hash.chain(arr).chain(ints).collect()
            }
            Root::Scope(s) => {
                let s = &self.scopes[&s];
                s.declared().map(|(i, v)| (SlotKey::Var(i, s.locals[i]), v)).collect()
            }
            Root::Closure(_) => Vec::new(),
        }
    }

    /// Write the slot `k` of object `r` (one it has).
    pub fn write(&mut self, r: Root, k: SlotKey, v: Value<D>) {
        if let (Root::Scope(s), SlotKey::Var(i, _)) = (r, k) {
            return self.declare(s, i, v);
        }
        let Root::Table(t) = r else { unreachable!("{k:?} is no slot of {r:?}") };
        let t = self.tables.get_mut(&t).expect("a live table");
        match k {
            SlotKey::Hash(k) => drop(t.hash.insert(k, v)),
            SlotKey::Arr(i) => t.arr[i] = v,
            SlotKey::Int(k) => drop(t.ints.insert(k, v)),
            SlotKey::Var(..) => unreachable!("a local of a table"),
        }
    }
}

/// A slot of an object (`Heap::slots`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SlotKey {
    Hash(Name),
    Arr(usize),
    Int(i16),
    /// A local's slot, and its name.
    Var(usize, Name),
}

/// The objects reachable from some roots (`Heap::reachable`), BREADTH-FIRST:
/// the CANONICAL order, independent of allocation history and of garbage; an
/// object's NUMBER is its place in it, from 1 (by id; 0: not reached. An id
/// is one object's, of whatever kind).
pub struct Reached {
    pub order: Vec<Root>,
    numbers: Vec<u32>,
}

impl Reached {
    pub fn number(&self, id: u32) -> Option<u32> {
        self.numbers.get(id as usize).copied().filter(|n| *n > 0)
    }

    fn see(&mut self, r: Root) {
        let (Root::Table(id) | Root::Scope(id) | Root::Closure(id)) = r;
        let n = &mut self.numbers[id as usize];
        if *n == 0 {
            self.order.push(r);
            *n = self.order.len() as u32;
        }
    }

    fn see_value<D: Domain>(&mut self, v: &Value<D>) {
        refers(v).into_iter().for_each(|r| self.see(r));
    }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub enum Root {
    Closure(ClosureId),
    Table(TableId),
    Scope(ScopeId),
}

/// The object a value refers to: the ONE place that knows which value kinds
/// are references.
pub fn refers<D: Domain>(v: &Value<D>) -> Option<Root> {
    match v {
        Value::Table(t) => Some(Root::Table(*t)),
        Value::Func(c) => Some(Root::Closure(*c)),
        _ => None,
    }
}

/// The part of a state that decides whether two states can MERGE: structure,
/// not data (which objects exist, their keys, array lengths and closure
/// bodies), as words: each reachable object in canonical order, a reference
/// by its number, a string and a builtin by its address (an AST never moves).
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Shape(Vec<u32>);

impl Shape {
    fn address<T: ?Sized>(&mut self, p: *const T) {
        let a = p as *const u8 as usize as u64;
        self.0.extend([a as u32, (a >> 32) as u32]);
    }

    fn slots<'v, D: Domain>(&mut self, at: &Reached, slots: impl ExactSizeIterator<Item = (u32, &'v Value<D>)>) where D: 'v {
        self.0.push(slots.len() as u32);
        for (key, v) in slots {
            let number = |id: &u32| at.numbers[*id as usize] << 3;
            self.0.push(key);
            self.0.push(match v {
                Value::Nil => 0,
                Value::Num(_) => 1,
                Value::Bool(_) => 2,
                Value::Str(_) => 3,
                Value::Builtin(_) => 4,
                Value::Table(t) => 5 | number(t),
                Value::Func(c) => 6 | number(c),
            });
            match v {
                Value::Str(s) => self.address(Arc::as_ptr(s)),
                Value::Builtin(n) => self.address(n.as_ptr()),
                _ => {}
            }
        }
    }
}

impl<D: Domain> Heap<D> {
    /// The shape from `roots`, and the canonical order it numbers objects by
    /// (the order a merge pairs the two sides' objects in).
    pub fn shape_and_order(&self, roots: &[Root]) -> (Shape, Vec<Root>) {
        let at = self.reachable(roots);
        let mut s = Shape(Vec::with_capacity(16 * at.order.len()));
        for r in &at.order {
            match r {
                Root::Table(t) => {
                    let t = &self.tables[t];
                    s.slots(&at, t.hash.iter().map(|(k, v)| (k.id(), v)));
                    s.slots(&at, t.arr.iter().map(|v| (0, v)));
                    s.slots(&at, t.ints.iter().map(|(k, v)| (*k as u32, v)));
                }
                Root::Scope(sc) => {
                    let sc = &self.scopes[sc];
                    let declared: Vec<_> = sc.declared().map(|(i, v)| (sc.locals[i].id(), v)).collect();
                    s.slots(&at, declared.into_iter());
                    s.0.push(sc.parent.map_or(0, |p| at.numbers[p as usize]));
                }
                Root::Closure(c) => {
                    let c = &self.closures[c];
                    s.address(c.body);
                    s.0.push(at.numbers[c.env as usize]);
                }
            }
        }
        (s, at.order)
    }
}
