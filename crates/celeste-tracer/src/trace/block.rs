//! A STATE IS A BLOCK (`Rt2`); the interpreter's heap is the working memory of
//! one frame. ONE converter each way, for every domain: `Base::load` makes a
//! heap of a block's lane (a frame's start), `to_rt2` a block of a heap (a
//! frame's end) - the tracer's outcomes (over `Symbolic`) and the reference
//! engine's rows (over `RefDomain`), so a kernel row and a reference row of
//! one state have one structure and one key; the domain supplies only what a
//! number and a boolean become. Both say which slot of the heap each cell is
//! (`Slots`).
//!
//! A block BOXES every slot: each global, field and array element is a `Val`
//! cell. A table or a closure is ONE cell (every slot holding it points at
//! it, `AV::Ptr`); a builtin is a `Bi` cell AT every slot holding it (it is
//! its name, with nothing to share).
//!
//! THE CANONICAL ORDER: the cells are numbered as a breadth-first walk from
//! the globals (in `GLOBAL_NAMES`' order) meets them, an object's fields by
//! name, so two states alike but for their heaps' ids are one block. Every
//! block's structure is made here, so every block is canonical.
//!
//! What a block keeps of a state: the `GLOBAL_NAMES` globals and the
//! `FIELD_NAMES` fields (a number, a boolean or a table at any other name is
//! refused; the dropped builtins are the `Base`'s); integer keys
//! past an array part as a dense array with explicit nils; a closure's
//! captures, tables only. The buttons are written `UBool`, as the kernels
//! write them; `load` reads every `UBool` as a placeholder `false`: a button
//! is reset before it is read, and any other is a slot the widening table
//! widens, which the level's input side reads (`widen::read_inputs`).

use std::collections::HashMap;
use std::sync::LazyLock;

use anyhow::{anyhow, bail, ensure, Result};
use celeste_core::room::Room;
use celeste_core::arith::Arithmetic;
use celeste_engine::runtime2::{Col, Rt2, AV, NONE};
use celeste_engine::shape::{Cell, Shape};
use celeste_names as gen;

use crate::builtins::BUILTIN_NAMES;
use crate::trace::ast::Body;
use crate::trace::domain::Domain;
use crate::trace::heap::{ClosureId, Heap, SlotKey, Table, TableId, Value};
use crate::trace::name::Name;
use crate::trace::state::State;

/// The frozen tables (`gen::GLOBAL_NAMES`, `gen::FIELD_NAMES`) as ids.
static GLOBALS: LazyLock<Vec<Name>> = LazyLock::new(|| gen::GLOBAL_NAMES.iter().map(|n| Name::of(n)).collect());
static FIELDS: LazyLock<Vec<Name>> = LazyLock::new(|| gen::FIELD_NAMES.iter().map(|n| Name::of(n)).collect());
/// Per name (its id) which of `GLOBALS`, and of `FIELDS`, it is.
static GLOBAL_OF: LazyLock<Vec<Option<u32>>> = LazyLock::new(|| places(&GLOBALS));
static FIELD_OF: LazyLock<Vec<Option<u32>>> = LazyLock::new(|| places(&FIELDS));

fn places(names: &[Name]) -> Vec<Option<u32>> {
    let mut of = vec![None; names.iter().map(|n| n.id() as usize + 1).max().unwrap_or(0)];
    names.iter().zip(0..).for_each(|(n, i)| of[n.id() as usize] = Some(i));
    of
}

/// Which of a frozen table's names (`of`) `k` is, whose slot holds `v`. A name
/// it lacks is dropped from the block, so it may hold only what is no state: a
/// function, a builtin. Anything else is REFUSED.
fn kept<D: Domain>(of: &[Option<u32>], k: Name, v: &Value<D>) -> Result<Option<u32>> {
    let place = of.get(k.id() as usize).copied().flatten();
    ensure!(place.is_some() || matches!(v, Value::Nil | Value::Func(_) | Value::Builtin(_)), "`{k}` holds {v:?}, and is no frozen name (celeste_names::gen): its block would lose it");
    Ok(place)
}

/// WHERE A STATE HOLDS ITS BLOCK: per cell, the slot of the heap it is
/// (`None`: a table's, a closure's). A table's integer keys are the items of
/// its dense array, wherever the heap has them.
pub struct Slots<'b, N> {
    pub block: &'b Rt2<N>,
    at: Vec<Option<(TableId, SlotKey)>>,
}

impl<'b, N: Arithmetic> Slots<'b, N> {
    pub fn new(block: &'b Rt2<N>, at: Vec<Option<(TableId, SlotKey)>>) -> Self {
        Slots { block, at }
    }

    /// What `st` holds at cell `c`.
    pub fn get<'s, D: Domain>(&self, st: &'s State<D>, c: u32) -> Option<&'s Value<D>> {
        let (t, key) = self.at[c as usize]?;
        held(&st.heap.tables[&t], key)
    }

    pub fn set<D: Domain>(&self, st: &mut State<D>, c: u32, v: Value<D>) {
        let (t, key) = self.at[c as usize].expect("a slot's cell");
        let table = st.heap.tables.get_mut(&t).expect("a live table");
        match key {
            SlotKey::Arr(i) => table.set_index(i as i16 + 1, v),
            SlotKey::Hash(k) => drop(table.hash.insert(k, v)),
            _ => unreachable!("a block's slot is a field or an item"),
        }
    }

    pub fn num<D: Domain>(&self, st: &State<D>, c: u32) -> Result<D::Num> {
        match self.get(st, c) {
            Some(Value::Num(n)) => Ok(n.clone()),
            other => bail!("{}: {other:?}, not a number", self.name(c)),
        }
    }

    pub fn boolean<D: Domain>(&self, st: &State<D>, c: u32) -> Result<D::Bool> {
        match self.get(st, c) {
            Some(Value::Bool(b)) => Ok(b.clone()),
            other => bail!("{}: {other:?}, not a boolean", self.name(c)),
        }
    }

    /// The cell of the slot `fields` below the object `obj`.
    pub fn below(&self, obj: u32, fields: &[&str]) -> Result<u32> {
        self.block.slot(Some(obj), fields).ok_or_else(|| anyhow!("{}: no `{}`", self.name(obj), fields.join(".")))
    }

    pub fn name(&self, c: u32) -> String {
        self.block.name_of(c)
    }
}

fn held<D: Domain>(table: &Table<D>, key: SlotKey) -> Option<&Value<D>> {
    match key {
        SlotKey::Arr(i) => table.get_index(i as i16 + 1),
        SlotKey::Hash(k) => table.hash.get(&k),
        _ => unreachable!("a block's slot is a field or an item"),
    }
}

/// What a cell is OF: a slot of a table (what it holds), a table, a closure.
enum Of<'s, D: Domain> {
    Slot(TableId, SlotKey, Option<&'s Value<D>>),
    Table(TableId),
    Closure(ClosureId),
}

/// The block of `st`, one lane: its structure, and its values by `num` and
/// `boolean` (the domain's part); and where `st` holds it (`Slots::new`). Its
/// shape interned, no row keys.
pub fn to_rt2<D: Domain, N: Arithmetic>(
    st: &State<D>,
    room: &'static Room,
    num: impl Fn(&D::Num) -> Result<AV<N>>,
    boolean: impl Fn(&D::Bool) -> Result<AV<N>>,
) -> Result<(Rt2<N>, Vec<Option<(TableId, SlotKey)>>)> {
    use celeste_engine::stages::{time, St};
    let buttons = match st.global(super::game::BUTTONS) {
        Some(Value::Table(t)) => Some(*t),
        _ => None,
    };
    let mut cx = ToRt2 { st, of: Vec::new(), objects: vec![NONE; st.heap.mark() as usize] };
    let present = &st.heap.tables[&st.globals].hash;
    for (k, v) in present {
        kept(&GLOBAL_OF, *k, v)?;
    }
    let globals = GLOBALS.iter().map(|g| present.get(g).map_or(NONE, |v| cx.met(Of::Slot(st.globals, SlotKey::Hash(*g), Some(v))))).collect();
    let (mut cells, mut cols): (Vec<Cell>, Vec<AV<N>>) = (Vec::new(), Vec::new());
    // (Each cell as the walk meets it, in order: `of` is its queue.)
    while let Some(of) = cx.of.get(cells.len()) {
        let (cell, value) = match *of {
            Of::Table(t) => (cx.table(t)?, AV::Nil),
            Of::Closure(c) => (cx.function(c)?, AV::Nil),
            Of::Slot(_, _, Some(Value::Builtin(name))) => {
                let i = BUILTIN_NAMES.iter().position(|n| n == name).ok_or_else(|| anyhow!("unknown builtin {name:?}"))?;
                (Cell::Bi(i as u32), AV::Nil)
            }
            Of::Slot(t, _, v) => {
                let value = match v {
                    None | Some(Value::Nil | Value::Builtin(_)) => AV::Nil,
                    Some(Value::Num(n)) => num(n)?,
                    Some(Value::Bool(_)) if Some(t) == buttons => AV::UBool,
                    Some(Value::Bool(b)) => boolean(b)?,
                    Some(Value::Str(s)) => bail!("a state holds the string {s:?}, which no block does"),
                    Some(Value::Table(u)) => AV::Ptr(cx.object(*u, Of::Table(*u))),
                    Some(Value::Func(c)) => AV::Ptr(cx.closure(*c, t)?),
                };
                (Cell::Val, value)
            }
        };
        cells.push(cell);
        cols.push(value);
    }
    let shape = time(St::to_block_intern, || Shape::intern(cells, globals));
    shape.points_as(cols.iter().map(|v| if let AV::Ptr(t) = v { *t } else { NONE }));
    let at = cx.of.into_iter().map(|of| if let Of::Slot(t, key, _) = of { Some((t, key)) } else { None }).collect();
    Ok((Rt2::new(1, shape, cols.into_iter().map(Col::U).collect(), room), at))
}

struct ToRt2<'a, D: Domain> {
    st: &'a State<D>,
    /// Per cell met so far, what it is of.
    of: Vec<Of<'a, D>>,
    /// By id, each table's and closure's cell (an id is one object's).
    objects: Vec<u32>,
}

impl<'a, D: Domain> ToRt2<'a, D> {
    /// A new cell.
    fn met(&mut self, of: Of<'a, D>) -> u32 {
        self.of.push(of);
        self.of.len() as u32 - 1
    }

    /// The cell of the table or closure `id`.
    fn object(&mut self, id: u32, of: Of<'a, D>) -> u32 {
        if self.objects[id as usize] == NONE {
            self.objects[id as usize] = self.met(of);
        }
        self.objects[id as usize]
    }

    /// A table is an object OR an array to the engine, never both; an EMPTY one
    /// has no kind yet: `Unk`, not an object with no fields (a different cell
    /// to the shape hash). Integer keys past the array part
    /// (`got_fruit[1 + level_index()]` on an empty table) are at their places
    /// in a dense array with explicit nils.
    fn table(&mut self, t: TableId) -> Result<Cell> {
        let st = self.st;
        let table = &st.heap.tables[&t];
        ensure!(table.ints.keys().all(|k| *k >= 1), "table #{t} has a non-positive integer key: it has no place in a dense array part");
        let len = table.ints.keys().next_back().map_or(0, |k| *k as usize).max(table.arr.len());
        ensure!(len == 0 || table.hash.is_empty(), "table #{t} has both named fields and integer keys");
        Ok(if !table.hash.is_empty() {
            let mut fields = Vec::with_capacity(table.hash.len());
            for (k, v) in &table.hash {
                if let Some(f) = kept(&FIELD_OF, *k, v)? {
                    fields.push((f, self.met(Of::Slot(t, SlotKey::Hash(*k), Some(v)))));
                }
            }
            Cell::Obj(fields.into())
        } else if len > 0 {
            Cell::Arr((0..len).map(|i| self.met(Of::Slot(t, SlotKey::Arr(i), held(table, SlotKey::Arr(i))))).collect())
        } else {
            Cell::Unk
        })
    }

    /// The cell of closure `c`, which the table `holder` holds. Its captures'
    /// targets are the cell's (its shape's), but a state's EXACT identity
    /// reads none of them (`exact::exact_rows` reads `Val` cells; the
    /// signature counts them): the block is exact only because every
    /// capture IS the closure's OWNER, the one table holding it (`obj.move`
    /// captures `obj`), which the block's structure already says. Any other
    /// capture - another table, a closure held by two tables or by a global
    /// - is refused, naming the closure (plans/correctness.md C6).
    fn closure(&mut self, c: ClosureId, holder: TableId) -> Result<u32> {
        let cl = &self.st.heap.closures[&c];
        for cap in &cl.body.captures {
            let v = self.st.heap.local(cl.env, *cap);
            ensure!(holder != self.st.globals && matches!(v, Value::Table(t) if *t == holder), "closure {:?} (#{c}): its capture {cap:?} is {v:?}, not its owner #{holder} (the table holding it): a capture is identity no key reads (plans/correctness.md C6)", cl.body.fn_id.map(|f| gen::FN_NAMES[f as usize]));
        }
        Ok(self.object(c, Of::Closure(c)))
    }

    fn function(&mut self, c: ClosureId) -> Result<Cell> {
        let cl = &self.st.heap.closures[&c];
        // The engine names a closure by `FN_NAMES` index; the cart's anonymous
        // functions never outlive their frame.
        let f = cl.body.fn_id.ok_or_else(|| anyhow!("anonymous closure #{c} at a frame boundary"))?;
        let owner = |v: &Value<D>| if let Value::Table(t) = v { self.objects[*t as usize] } else { unreachable!("`closure` checked its captures") };
        Ok(Cell::Clo { f, caps: cl.body.captures.iter().map(|cap| owner(self.st.heap.local(cl.env, *cap))).collect() })
    }
}

/// What a block does not hold of a program's states: per function
/// (`gen::FN_NAMES` index) its body, and the globals that are builtins.
pub struct Base<A: Arithmetic> {
    bodies: HashMap<u32, &'static Body<A>>,
    builtins: Vec<(Name, &'static str)>,
}

impl<A: Arithmetic> Base<A> {
    /// Off a state the interpreter built (the cart toplevel + `_init`). Every
    /// closure of one function has one body; a disagreement is a bug.
    pub fn of<D: Domain<A = A>>(st: &State<D>) -> Result<Self> {
        let mut bodies = HashMap::new();
        for (_, cl) in st.heap.closures.iter() {
            let Some(f) = cl.body.fn_id else { continue };
            ensure!(std::ptr::eq(*bodies.entry(f).or_insert(cl.body), cl.body), "fn {} has two bodies", gen::FN_NAMES[f as usize]);
        }
        let globals = &st.heap.tables[&st.globals].hash;
        Ok(Base { bodies, builtins: globals.iter().filter_map(|(k, v)| if let Value::Builtin(n) = v { Some((*k, *n)) } else { None }).collect() })
    }

    /// Lane `lane` of block `rt2` as a state in domain `d`, and where it holds
    /// the block.
    pub fn load<'b, D: Domain<A = A>>(&self, d: &mut D, rt2: &'b Rt2<A>, lane: usize) -> Result<(State<D>, Slots<'b, A>)> {
        ensure!(lane < rt2.width, "lane {lane} of a {}-lane block", rt2.width);
        let mut st = State::new(d);
        let mut cx = Load { base: self, d, rt2, lane, heap: std::mem::take(&mut st.heap), objects: vec![None; rt2.cols.len()], at: vec![None; rt2.cols.len()] };
        // By name (the order the heap's ids are in, which a trace's numbering follows).
        let mut named: Vec<(Name, u32)> = GLOBALS.iter().copied().zip(rt2.shape.globals().iter().copied()).filter(|g| g.1 != NONE).collect();
        named.sort();
        let mut globals = Table::default();
        for (name, c) in named {
            globals.hash.insert(name, cx.slot(st.globals, SlotKey::Hash(name), c)?);
        }
        for (k, n) in &self.builtins {
            globals.hash.entry(*k).or_insert(Value::Builtin(n));
        }
        *cx.heap.tables.get_mut(&st.globals).expect("the globals") = globals;
        st.heap = cx.heap;
        Ok((st, Slots { block: rt2, at: cx.at }))
    }
}

struct Load<'a, A: Arithmetic, D: Domain> {
    base: &'a Base<A>,
    d: &'a mut D,
    rt2: &'a Rt2<A>,
    lane: usize,
    heap: Heap<D>,
    /// Per cell, the table or closure made of it.
    objects: Vec<Option<Value<D>>>,
    at: Vec<Option<(TableId, SlotKey)>>,
}

impl<A: Arithmetic, D: Domain<A = A>> Load<'_, A, D> {
    /// What the slot at cell `c`, `key` of the table `t`, holds.
    fn slot(&mut self, t: TableId, key: SlotKey, c: u32) -> Result<Value<D>> {
        self.at[c as usize] = Some((t, key));
        if let Cell::Bi(b) = self.rt2.cells()[c as usize] {
            return Ok(Value::Builtin(BUILTIN_NAMES[b as usize]));
        }
        Ok(match self.rt2.cols[c as usize].at(self.lane) {
            AV::Num(n) => Value::Num(self.d.num(n)),
            AV::Ival(lo, hi) => Value::Num(self.d.range_num(lo, hi)),
            // The whole range; a straddling comparison forks.
            AV::UNum => {
                let all = A::unknown();
                Value::Num(self.d.range_num(all.lo, all.hi))
            }
            AV::Bool(b) => Value::Bool(self.d.boolean(b)),
            AV::UBool => Value::Bool(self.d.boolean(false)),
            AV::Nil => Value::Nil,
            AV::Ptr(p) => self.object(p)?,
        })
    }

    /// The table or closure at cell `c`.
    fn object(&mut self, c: u32) -> Result<Value<D>> {
        if let Some(v) = &self.objects[c as usize] {
            return Ok(v.clone());
        }
        let rt2 = self.rt2;
        let cell = &rt2.cells()[c as usize];
        if let Cell::Clo { f, caps } = cell {
            let name = gen::FN_NAMES[*f as usize];
            let body = *self.base.bodies.get(f).ok_or_else(|| anyhow!("no registered body for {name}"))?;
            ensure!(body.captures.len() == caps.len(), "{name}: {} captures in the block, {} in its body", caps.len(), body.captures.len());
            let env = self.heap.new_scope(None, body.env);
            for (local, &cap) in body.captures.iter().zip(caps.iter()) {
                ensure!(local.hops == 0, "{name} captures {} from outside the scope it is made in", local.name);
                let v = self.object(cap)?;
                self.heap.declare(env, local.slot, v);
            }
            let v = Value::Func(self.heap.new_closure(body, env));
            self.objects[c as usize] = Some(v.clone());
            return Ok(v);
        }
        let t = self.heap.new_table();
        self.objects[c as usize] = Some(Value::Table(t));
        let mut table = Table::default();
        match cell {
            Cell::Obj(fields) => {
                for &(f, c) in fields {
                    let k = FIELDS[f as usize];
                    table.hash.insert(k, self.slot(t, SlotKey::Hash(k), c)?);
                }
            }
            Cell::Arr(items) => {
                for (i, &c) in items.iter().enumerate() {
                    table.arr.push(self.slot(t, SlotKey::Arr(i), c)?);
                }
            }
            // A `{}` that never had a field stored.
            Cell::Unk => {}
            Cell::Val | Cell::Bi(_) | Cell::Clo { .. } => bail!("a pointer to {cell:?}"),
        }
        *self.heap.tables.get_mut(&t).expect("just made") = table;
        Ok(Value::Table(t))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::trace::cart;
    use crate::trace::interp::Interp;
    use crate::trace::refdomain::RefDomain;
    use celeste_core::arith::{Fixed, Interval};

    /// A number at a name the frozen tables lack, a global's or a field's, is
    /// REFUSED: the block would silently lose it.
    #[test]
    fn state_at_a_name_no_block_holds_is_refused() {
        let s = crate::settings::Settings::default();
        let mut it = Interp::new(RefDomain::<Fixed>::new());
        let start = cart::boot(&mut it, &cart::Chunks::parse(&s).expect("chunks"), s.room).expect("boot");
        let block = |st: &State<RefDomain<Fixed>>| to_rt2::<_, Fixed>(st, it.room.expect("the room"), |_| Ok(AV::Nil), |_| Ok(AV::Nil)).map(drop);
        block(&start).expect("the start converts");
        for t in [start.globals, start.objects_of_type(super::super::game::PLAYER_SPAWN)[0]] {
            let mut st = start.clone();
            st.heap.tables.get_mut(&t).expect("a table").hash.insert(Name::of("no_such_name"), Value::Num(Interval::point(Fixed::from_i16(1))));
            assert!(block(&st).is_err_and(|e| e.to_string().contains("no_such_name")));
        }
    }
}
