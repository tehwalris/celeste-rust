//! An interpreter state and a block: ONE converter each way, for every
//! domain. `to_rt2` makes the engine's block of a state - the tracer's output
//! skeletons (over `Symbolic`) and the reference engine's rows (over
//! `RefDomain`) - so a kernel row and a reference row of one state have one
//! structure and one key; the domain supplies only what a number and a
//! boolean become. `from_block` is the inverse, one lane as a state. A
//! traced slot binds to the cell the converter made for it
//! (`skeleton_bound`).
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
//! `FIELD_NAMES` fields (`from_block` restores the dropped builtins from its
//! base state); integer keys past an array part as a dense array with
//! explicit nils (a frame's outcomes hold them so, `dense_ints`); a closure's captures, tables only. The buttons are
//! written `UBool`, as the kernels write them; `from_block` reads every
//! `UBool` as a placeholder `false`: a button is reset before it is read,
//! and any other is a slot the widening table widens, which the level's
//! input side reads (`widen::read_inputs`).

use std::collections::HashMap;
use std::sync::{Arc, LazyLock};

use anyhow::{anyhow, bail, ensure, Result};
use celeste_core::room::Room;
use celeste_core::arith::Arithmetic;
use celeste_engine::runtime2::{Col, Rt2, AV, NONE};
use celeste_engine::shape::{Cell, Shape};
use celeste_names as gen;

use crate::builtins::BUILTIN_NAMES;
use crate::trace::ast::Body;
use crate::trace::domain::Domain;
use crate::trace::heap::{ClosureId, Heap, TableId, Value};
use crate::trace::iface::{self, show, Path, Step};
use crate::trace::name::Name;
use crate::trace::state::State;

/// The frozen tables (`gen::GLOBAL_NAMES`, `gen::FIELD_NAMES`) as ids.
static GLOBALS: LazyLock<Vec<Name>> = LazyLock::new(|| gen::GLOBAL_NAMES.iter().map(|n| Name::of(n)).collect());
static FIELDS: LazyLock<Vec<Name>> = LazyLock::new(|| gen::FIELD_NAMES.iter().map(|n| Name::of(n)).collect());
/// Per name (its id) which of `FIELDS` it is.
static FIELD_OF: LazyLock<Vec<Option<u32>>> = LazyLock::new(|| {
    let mut of = vec![None; FIELDS.iter().map(|n| n.id() as usize + 1).max().unwrap_or(0)];
    FIELDS.iter().zip(0..).for_each(|(n, f)| of[n.id() as usize] = Some(f));
    of
});

/// The block of `st`, one lane: its structure, and its values by `num` and
/// `boolean` (the domain's part). Its shape interned, no row keys.
pub fn to_rt2<D: Domain, N: Arithmetic>(
    st: &State<D>,
    room: &'static Room,
    num: impl Fn(&D::Num) -> Result<AV<N>>,
    boolean: impl Fn(&D::Bool) -> Result<AV<N>>,
) -> Result<Rt2<N>> {
    Ok(converted(st, room, num, boolean)?.0)
}

/// What a cell is OF: a slot of a table (its key there, an array item's
/// `Step::Idx`), a table, a closure.
#[derive(Clone, Copy)]
enum Of {
    Slot(TableId, Step),
    Table(TableId),
    Closure(ClosureId),
}

/// `to_rt2`, and what each of its cells is of.
fn converted<D: Domain, N: Arithmetic>(
    st: &State<D>,
    room: &'static Room,
    num: impl Fn(&D::Num) -> Result<AV<N>>,
    boolean: impl Fn(&D::Bool) -> Result<AV<N>>,
) -> Result<(Rt2<N>, Vec<Of>)> {
    use celeste_engine::stages::{time, St};
    let buttons = match st.global(super::game::BUTTONS) {
        Some(Value::Table(t)) => Some(*t),
        _ => None,
    };
    let mut cx = ToRt2 { st, of: Vec::new(), objects: vec![NONE; st.heap.mark() as usize] };
    let held = &st.heap.tables[&st.globals].hash;
    let globals = GLOBALS.iter().map(|g| if held.contains_key(g) { cx.met(Of::Slot(st.globals, Step::Key(*g))) } else { NONE }).collect();
    let (mut cells, mut cols): (Vec<Cell>, Vec<AV<N>>) = (Vec::new(), Vec::new());
    let mut strings = gen::STRINGS.iter().map(|s| s.to_string()).collect::<Vec<_>>();
    // (Each cell as the walk meets it, in order: `of` is its queue.)
    while let Some(&of) = cx.of.get(cells.len()) {
        let (cell, value) = match of {
            Of::Table(t) => (cx.table(t)?, AV::Nil),
            Of::Closure(c) => (cx.function(c)?, AV::Nil),
            Of::Slot(t, key) => match held_at(st, t, key) {
                Value::Builtin(name) => {
                    let i = BUILTIN_NAMES.iter().position(|n| *n == name).ok_or_else(|| anyhow!("unknown builtin {name:?}"))?;
                    (Cell::Bi(i as u32), AV::Nil)
                }
                v => {
                    let value = match v {
                        Value::Num(n) => num(&n)?,
                        Value::Bool(_) if Some(t) == buttons => AV::UBool,
                        Value::Bool(b) => boolean(&b)?,
                        Value::Str(s) => {
                            strings.push(s.to_string());
                            AV::Str((strings.len() - 1) as u32)
                        }
                        Value::Table(u) => AV::Ptr(cx.object(u, Of::Table(u))),
                        Value::Func(c) => AV::Ptr(cx.closure(c, t)?),
                        Value::Nil | Value::Builtin(_) => AV::Nil,
                    };
                    (Cell::Val, value)
                }
            },
        };
        cells.push(cell);
        cols.push(value);
    }
    let shape = time(St::to_block_intern, || Shape::intern(cells, globals));
    shape.points_as(cols.iter().map(|v| if let AV::Ptr(t) = v { *t } else { NONE }));
    Ok((Rt2::new(1, shape, cols.into_iter().map(Col::U).collect(), strings.into(), room), cx.of))
}

/// The tracer's block of `st`: its shape, every number and boolean `Nil`
/// (the kernels compute them). What a traced frame's input and outcomes bind
/// against.
pub fn skeleton<D: Domain, N: Arithmetic>(st: &State<D>, room: &'static Room) -> Result<Rt2<N>> {
    to_rt2(st, room, |_| Ok(AV::Nil), |_| Ok(AV::Nil))
}

/// `skeleton`, and the cell each of `paths` (scalar slots of `st`, by
/// path) lands on: the one the converter made for the slot, so a kernel
/// binds where its block holds the slot (`Op::Cell(i)` of `paths[i]`). A
/// path to no slot the block holds (a name the boundary drops, an absent
/// one), one landing on a cell that is not a value's, and two landing on
/// one cell (two outputs in one column: a silently well-formed wrong
/// block) are REFUSED.
pub fn skeleton_bound<D: Domain, N: Arithmetic>(st: &State<D>, room: &'static Room, paths: &[Path]) -> Result<(Rt2<N>, Vec<u32>)> {
    let (rt2, of) = converted(st, room, |_| Ok(AV::Nil), |_| Ok(AV::Nil))?;
    let slots: HashMap<(TableId, Step), u32> = of.into_iter().zip(0..).filter_map(|(of, c)| if let Of::Slot(t, key) = of { Some(((t, key), c)) } else { None }).collect();
    let mut seen: HashMap<u32, usize> = HashMap::new();
    let mut cells = Vec::with_capacity(paths.len());
    for (i, p) in paths.iter().enumerate() {
        let (last, init) = p.split_last().ok_or_else(|| anyhow!("_G is no slot"))?;
        let t = match iface::get(st, init) {
            Some(Value::Table(t)) => t,
            _ => bail!("{}: not a slot of a table", show(p)),
        };
        // A block holds an integer key in its dense array part.
        let key = match last {
            Step::Int(k) if *k >= 1 => Step::Idx(*k as usize - 1),
            s => *s,
        };
        let c = *slots.get(&(t, key)).ok_or_else(|| anyhow!("{}: no slot of the block (absent, or a name the boundary drops)", show(p)))?;
        ensure!(rt2.cells()[c as usize] == Cell::Val, "{} lands on {:?}, not a value cell", show(p), rt2.cells()[c as usize]);
        if let Some(j) = seen.insert(c, i) {
            bail!("{} and {} both land on cell {c} - the structure merged two slots", show(&paths[j]), show(p));
        }
        cells.push(c);
    }
    Ok((rt2, cells))
}

/// What the slot `key` of table `t` holds, an integer key at its place in the
/// dense array a block makes of them (`dense_len`).
fn held_at<D: Domain>(st: &State<D>, t: TableId, key: Step) -> Value<D> {
    let table = &st.heap.tables[&t];
    let v = match key {
        Step::Key(k) => table.hash.get(&k),
        Step::Idx(i) => table.get_index(i as i16 + 1),
        Step::Int(i) => table.get_index(i),
    };
    v.cloned().unwrap_or(Value::Nil)
}

/// The length of table `t`'s array part as a block holds it: integer keys
/// past it (`got_fruit[1 + level_index()]` on an empty table) at their places
/// in a dense array with explicit nils.
fn dense_len<D: Domain>(st: &State<D>, t: TableId) -> Result<usize> {
    let table = &st.heap.tables[&t];
    ensure!(table.ints.keys().all(|k| *k >= 1), "table #{t} has a non-positive integer key: it has no place in a dense array part");
    let len = table.ints.keys().next_back().map_or(0, |k| *k as usize).max(table.arr.len());
    ensure!(len == 0 || table.hash.is_empty(), "table #{t} has both named fields and integer keys");
    Ok(len)
}

/// Every table of `st` with integer keys past its array part made the dense
/// array a block holds (`dense_len`): a frame's outcome, so a state traced from
/// its block (`from_block`) names every slot as the state itself does.
pub fn dense_ints<D: Domain>(st: &mut State<D>) -> Result<()> {
    let sparse: Vec<TableId> = st.heap.tables.iter().filter(|(_, t)| !t.ints.is_empty()).map(|(id, _)| id).collect();
    for t in sparse {
        let arr = (0..dense_len(st, t)?).map(|i| held_at(st, t, Step::Idx(i))).collect();
        let table = st.heap.tables.get_mut(&t).expect("a live table");
        table.arr = arr;
        table.ints.clear();
    }
    Ok(())
}

struct ToRt2<'a, D: Domain> {
    st: &'a State<D>,
    /// Per cell met so far, what it is of.
    of: Vec<Of>,
    /// By id, each table's and closure's cell (an id is one object's).
    objects: Vec<u32>,
}

impl<D: Domain> ToRt2<'_, D> {
    /// A new cell.
    fn met(&mut self, of: Of) -> u32 {
        self.of.push(of);
        self.of.len() as u32 - 1
    }

    /// The cell of the table or closure `id`.
    fn object(&mut self, id: u32, of: Of) -> u32 {
        if self.objects[id as usize] == NONE {
            self.objects[id as usize] = self.met(of);
        }
        self.objects[id as usize]
    }

    fn table(&mut self, t: TableId) -> Result<Cell> {
        // A table is an object OR an array to the engine, never both; an EMPTY
        // one has no kind yet: `Unk`, not an object with no fields (a
        // different cell to the shape hash).
        let len = dense_len(self.st, t)?;
        let st = self.st;
        let fields = &st.heap.tables[&t].hash;
        Ok(if !fields.is_empty() {
            let kept = fields.keys().filter_map(|k| Some(((*FIELD_OF.get(k.id() as usize)?)?, *k)));
            Cell::Obj(kept.map(|(f, k)| (f, self.met(Of::Slot(t, Step::Key(k))))).collect())
        } else if len > 0 {
            Cell::Arr((0..len).map(|i| self.met(Of::Slot(t, Step::Idx(i)))).collect())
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

/// Per function (`gen::FN_NAMES` index): its body, which a block does not
/// record.
pub type FnInfo<A> = HashMap<u32, &'static Body<A>>;

/// `FnInfo` off a state the interpreter built (the cart toplevel + `_init`).
/// Every closure of one function has one body; a disagreement is a bug.
pub fn fn_info_of<D: Domain>(base: &State<D>) -> Result<FnInfo<D::A>> {
    let mut map = FnInfo::new();
    for (_, cl) in base.heap.closures.iter() {
        let Some(f) = cl.body.fn_id else { continue };
        ensure!(std::ptr::eq(*map.entry(f).or_insert(cl.body), cl.body), "fn {} has two bodies", gen::FN_NAMES[f as usize]);
    }
    Ok(map)
}

/// Lane `lane` of a block as a state in domain `d` (plus the builtins of
/// `base`'s globals, which a block drops).
pub fn from_block<N: Arithmetic, D: Domain<A = N>, E: Domain>(d: &mut D, rt2: &Rt2<N>, lane: usize, fn_info: &FnInfo<N>, base: &State<E>) -> Result<State<D>> {
    ensure!(lane < rt2.width, "lane {lane} of a {}-lane block", rt2.width);
    let mut cx = FromBlock { d, rt2, lane, fn_info, heap: Heap::default(), memo: HashMap::new() };
    let globals = cx.heap.new_table();
    let scope = cx.heap.new_scope(None, &[]);
    let mut named: Vec<(Name, u32)> = GLOBALS.iter().zip(rt2.shape.globals()).filter(|(_, &c)| c != NONE).map(|(n, &c)| (*n, c)).collect();
    named.sort();
    for (name, c) in named {
        let v = cx.slot(c)?;
        cx.heap.tables.get_mut(&globals).expect("just made").hash.insert(name, v);
    }
    for (k, v) in &base.heap.tables[&base.globals].hash {
        if let Value::Builtin(n) = v {
            cx.heap.tables.get_mut(&globals).expect("just made").hash.entry(*k).or_insert(Value::Builtin(n));
        }
    }
    let (guard, ended) = (cx.d.boolean(true), cx.d.boolean(false));
    let st = State {
        heap: cx.heap,
        globals,
        scope,
        stack: Vec::new(),
        guard,
        ended,
        path: Vec::new(),
        frag: Vec::new(),
        arc: None,
    };
    Ok(st)
}

struct FromBlock<'a, N: Arithmetic, D: Domain> {
    d: &'a mut D,
    rt2: &'a Rt2<N>,
    lane: usize,
    fn_info: &'a FnInfo<N>,
    heap: Heap<D>,
    memo: HashMap<u32, Value<D>>,
}

impl<N: Arithmetic, D: Domain<A = N>> FromBlock<'_, N, D> {
    fn slot(&mut self, cell: u32) -> Result<Value<D>> {
        match self.rt2.cells()[cell as usize] {
            Cell::Val => self.value(self.rt2.cols[cell as usize].at(self.lane)),
            _ => self.target(cell),
        }
    }

    fn value(&mut self, v: AV<N>) -> Result<Value<D>> {
        Ok(match v {
            AV::Num(n) => Value::Num(self.d.num(n)),
            AV::Ival(lo, hi) => Value::Num(self.d.range_num(lo, hi)),
            // The whole range; a straddling comparison forks.
            AV::UNum => {
                let all = N::unknown();
                Value::Num(self.d.range_num(all.lo, all.hi))
            }
            AV::Bool(b) => Value::Bool(self.d.boolean(b)),
            AV::UBool => Value::Bool(self.d.boolean(false)),
            AV::Str(s) => Value::Str(Arc::from(self.rt2.strings[s as usize].as_str())),
            AV::Nil => Value::Nil,
            AV::Ptr(p) => self.target(p)?,
        })
    }

    fn target(&mut self, cell: u32) -> Result<Value<D>> {
        if let Some(v) = self.memo.get(&cell) {
            return Ok(v.clone());
        }
        let rt2 = self.rt2;
        Ok(match &rt2.cells()[cell as usize] {
            Cell::Obj(fields) => {
                let t = self.heap.new_table();
                self.memo.insert(cell, Value::Table(t));
                let mut named: Vec<(Name, u32)> = fields.iter().map(|&(f, c)| (FIELDS[f as usize], c)).collect();
                named.sort();
                for (name, c) in named {
                    let v = self.slot(c)?;
                    self.heap.tables.get_mut(&t).expect("just made").hash.insert(name, v);
                }
                Value::Table(t)
            }
            Cell::Arr(items) => {
                let t = self.heap.new_table();
                self.memo.insert(cell, Value::Table(t));
                for &c in items.iter() {
                    let v = self.slot(c)?;
                    self.heap.tables.get_mut(&t).expect("just made").arr.push(v);
                }
                Value::Table(t)
            }
            // A `{}` that never had a field stored.
            Cell::Unk => {
                let t = self.heap.new_table();
                self.memo.insert(cell, Value::Table(t));
                Value::Table(t)
            }
            Cell::Clo { f, caps } => {
                let name = gen::FN_NAMES[*f as usize];
                let body = *self.fn_info.get(f).ok_or_else(|| anyhow!("no registered body for {name}"))?;
                ensure!(body.captures.len() == caps.len(), "{name}: {} captures in the block, {} in its body", caps.len(), body.captures.len());
                let env = self.heap.new_scope(None, body.env);
                for (local, &cap) in body.captures.iter().zip(caps.iter()) {
                    ensure!(local.hops == 0, "{name} captures {} from outside the scope it is made in", local.name);
                    let v = self.target(cap)?;
                    self.heap.declare(env, local.slot, v);
                }
                let c = self.heap.new_closure(body, env);
                self.memo.insert(cell, Value::Func(c));
                Value::Func(c)
            }
            Cell::Bi(b) => {
                let v = Value::Builtin(BUILTIN_NAMES[*b as usize]);
                self.memo.insert(cell, v.clone());
                v
            }
            Cell::Val => self.value(rt2.cols[cell as usize].at(self.lane))?,
        })
    }
}
