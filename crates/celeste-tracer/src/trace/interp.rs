//! The interpreter of the resolved Lua (`ast`), generic over the domain.
//! Control flow is recursion (a call hands the callee the state and gets it
//! back; nothing is inlined). Anything that runs code returns a LIST of
//! outcomes: an undecided branch runs both arms, which do not always merge
//! back.

use anyhow::{anyhow, bail, ensure, Result};

use celeste_core::arith::Arithmetic;

use super::ast::{Block, Expr, For, Op, Split, Stmt, Var};
use super::domain::{refuse_unknown, Arith, Cmp, Domain, Fun1, Fun2};
use super::game::{AXES, MOVE_STEP, PLAYER, ROOM};
use super::heap::{push_value, Root, TableId, Value};
use super::iface;
use super::name::Name;
use super::state::{merge_canon, split, Canon, Sides, State};
use crate::transpile::graph::Cut;

#[derive(Clone)]
pub enum Flow<D: Domain> {
    Normal,
    Break,
    Return(Value<D>),
}

impl<D: Domain> Flow<D> {
    fn is_normal(&self) -> bool {
        matches!(self, Flow::Normal)
    }
}

/// Can these two values be joined? Only numbers and booleans may differ.
fn joinable<D: Domain>(a: &Value<D>, b: &Value<D>) -> bool {
    matches!(
        (a, b),
        (Value::Num(_), Value::Num(_)) | (Value::Bool(_), Value::Bool(_))
    ) || a == b
}

/// A number of the domain's arithmetic, outside the domain.
type Num<D> = <D as Domain>::A;

/// One or more `(state, thing)` outcomes; expressions return these too.
pub type Multi<D, T> = Vec<(State<D>, T)>;
pub type Outcome<D> = Multi<D, Flow<D>>;

/// The interpreter. Cloneable so workers can trace from copies of one
/// walked tracer.
#[derive(Clone)]
pub struct Interp<D: Domain> {
    pub d: D,
    /// Paths poisoned by `poison` (a Lua error), counted by reason so a
    /// modelling gap stays visible.
    pub illegal: std::collections::BTreeMap<String, usize>,
    /// Each poisoned path's guard and reason; their OR is the raise row's
    /// liveness. Reset per trace by `frame::trace_frame`.
    pub raised: Vec<(D::Bool, String)>,
    /// The room whose tiles `tile_flag_at` reads (`cart::boot`; none in
    /// unit tests).
    pub room: Option<&'static celeste_core::room::Room>,
    /// Budgets, so a blow-up is a DIAGNOSIS naming the construct, not a hang.
    pub max_states: usize,
    pub max_nodes: usize,
    /// Graph size when this trace began: `max_nodes` bounds ONE trace.
    pub trace_start_nodes: usize,
    /// What `printh` printed, compared against real PICO-8 (`lua/probe/`).
    pub prints: Vec<String>,
    room_flags: std::collections::HashMap<(i16, i16, i16), bool>,
    /// Literal splits handed out: the ids in `State::frag`.
    next_split: usize,
    /// What the operands of the expressions being evaluated refer to: ids held
    /// outside the state (`state::merge_canon`'s `held`).
    held: Vec<Root>,
    /// THE ARC CAPTURE (`search::rem::decode`), set per level-0 trace: every
    /// split of a remainder (`__split_by_round`, `__split_by_flr`) must name
    /// its site and the player's record what they did (`State::arc`).
    pub arc_capture: bool,
    /// THE BUTTON READS (`ReferenceEngine::frame_reads`): the button table and a
    /// mask of the buttons the frame read from it (bit `i - 1` for
    /// `[i]`; any other read of the table sets every bit).
    pub button_reads: Option<(TableId, u8)>,
}

impl<D: Domain> Interp<D> {
    pub fn new(d: D) -> Self {
        Interp {
            d,
            illegal: Default::default(),
            raised: Vec::new(),
            room: None,
            max_states: 256,
            max_nodes: 2_000_000,
            trace_start_nodes: 0,
            prints: Vec::new(),
            room_flags: std::collections::HashMap::new(),
            next_split: 0,
            held: Vec::new(),
            arc_capture: false,
            button_reads: None,
        }
    }

    pub fn exec_block(&mut self, block: &Block<D::A>, mut st: State<D>) -> Result<Outcome<D>> {
        let outer = st.scope;
        if !block.locals.is_empty() {
            st.scope = st.heap.new_scope(Some(outer), block.locals);
        }
        let mut live: Outcome<D> = vec![(st, Flow::Normal)];
        for stmt in &block.stmts {
            let mut next: Outcome<D> = Vec::with_capacity(live.len());
            for (mut s, f) in live {
                match stmt {
                    _ if !f.is_normal() => next.push((s, f)),
                    // A RAISED path executes no further (its lanes are in the
                    // raise row).
                    _ if self.d.decide(&s.guard) == Some(false) => {}
                    Stmt::Do(e) if e.straight => {
                        self.value(e, &mut s)?;
                        next.push((s, f));
                    }
                    _ => next.extend(self.exec_stmt(stmt, s)?),
                }
            }
            live = next;
            if matches!(stmt, Stmt::Return(_) | Stmt::Break) {
                break;
            }
            live = self.collapse(live)?;
            if live.len() > self.max_states {
                bail!(
                    "frontier grew to {} states (limit {}, {} of them returned) - something is fanning out \
                     without merging back",
                    live.len(),
                    self.max_states,
                    live.iter().filter(|(_, f)| matches!(f, Flow::Return(_))).count()
                );
            }
            if self.d.node_count().saturating_sub(self.trace_start_nodes) > self.max_nodes {
                bail!(
                    "the trace grew the graph by {} nodes (limit {}; {} in the arena)",
                    self.d.node_count().saturating_sub(self.trace_start_nodes),
                    self.max_nodes,
                    self.d.node_count()
                );
            }
            if live.iter().all(|(_, f)| !f.is_normal()) {
                break;
            }
        }
        for (s, _) in &mut live {
            s.scope = outer;
        }
        Ok(live)
    }

    fn exec_stmt(&mut self, stmt: &Stmt<D::A>, st: State<D>) -> Result<Outcome<D>> {
        Ok(match stmt {
            Stmt::Do(e) => self.eval(e, st)?.into_iter().map(|(s, _)| (s, Flow::Normal)).collect(),
            Stmt::Return(e) => self.eval(e, st)?.into_iter().map(|(s, v)| (s, Flow::Return(v))).collect(),
            Stmt::Break => vec![(st, Flow::Break)],
            Stmt::If(arms, els) => self.exec_arms(arms, els.as_ref(), st)?,
            Stmt::For(f) => self.exec_for(f, st)?,
        })
    }

    fn exec_arms(&mut self, arms: &[(Expr<D::A>, Block<D::A>)], els: Option<&Block<D::A>>, st: State<D>) -> Result<Outcome<D>> {
        let Some(((cond, block), rest)) = arms.split_first() else {
            return match els {
                Some(b) => self.exec_block(b, st),
                None => Ok(vec![(st, Flow::Normal)]),
            };
        };
        let mut out = Vec::new();
        for (s, v) in self.eval(cond, st)? {
            let c = self.truthy(&v);
            out.extend(self.branch(s, &c, |it, s| it.exec_block(block, s), |it, s, _| it.exec_arms(rest, els, s), Self::collapse)?);
        }
        Ok(out)
    }

    /// Run `then` where `cond` holds and `els` where it does not: a decided
    /// condition runs its side, an undecided one SPLITS the state (`els` is
    /// told) and merges what the two come to.
    fn branch<T>(
        &mut self,
        st: State<D>,
        cond: &D::Bool,
        then: impl FnOnce(&mut Self, State<D>) -> Result<Multi<D, T>>,
        els: impl FnOnce(&mut Self, State<D>, bool) -> Result<Multi<D, T>>,
        collapse: fn(&mut Self, Multi<D, T>) -> Result<Multi<D, T>>,
    ) -> Result<Multi<D, T>> {
        match self.d.decide(cond) {
            Some(true) => return then(self, st),
            Some(false) => return els(self, st, false),
            None => {}
        }
        let (ts, fs) = split(&mut self.d, st, cond);
        let mut t = ts.map_or(Ok(Vec::new()), |s| then(self, s))?;
        let f = fs.map_or(Ok(Vec::new()), |s| els(self, s, true))?;
        let one_sided = t.is_empty() || f.is_empty();
        t.extend(f);
        if one_sided { Ok(t) } else { collapse(self, t) }
    }

    /// Merge every mergeable pair of outcomes to a fixpoint, not only siblings
    /// (an `elseif` ladder in a loop leaves one `return` per rung). Run after
    /// every statement.
    pub fn collapse(&mut self, outs: Outcome<D>) -> Result<Outcome<D>> {
        let value = |f: &Flow<D>| if let Flow::Return(v) = f { Some(v.clone()) } else { None };
        self.collapse_by(outs, Self::can_join, value, Self::join_flow)
    }

    /// The same fixpoint for a fanned-out EXPRESSION's value outcomes.
    pub fn collapse_values(&mut self, outs: Multi<D, Value<D>>) -> Result<Multi<D, Value<D>>> {
        self.collapse_by(outs, |_, a, b| joinable(a, b), |v| Some(v.clone()), Self::join_value)
    }

    /// `collapse` of outcomes carrying a `T` (a flow, a value): pairs whose
    /// `T`s are `joinable` merge, siblings first, where their values (`value`)
    /// may join on the merge's condition; `join` joins them.
    fn collapse_by<T>(
        &mut self,
        mut outs: Multi<D, T>,
        joinable: fn(&Self, &T, &T) -> bool,
        value: fn(&T) -> Option<Value<D>>,
        join: fn(&mut Self, &D::Bool, &T, &T) -> T,
    ) -> Result<Multi<D, T>> {
        self.drop_raised(&mut outs);
        if outs.len() < 2 {
            return Ok(outs);
        }
        let mut pairing = Pairing::new(outs.len());
        'again: loop {
            let states: Vec<&State<D>> = outs.iter().map(|o| &o.0).collect();
            pairing.prepare(&states)?;
            let pairs = super::state::merge_order(&states, |i, j| pairing.may_merge(i, j) && joinable(self, &outs[i].1, &outs[j].1));
            for (i, j) in pairs {
                // Joinable values that refer to an object are one id.
                let values = value(&outs[i].1).zip(value(&outs[j].1));
                let mut held = self.held.clone();
                values.iter().for_each(|(v, _)| push_value(v, &mut held));
                let Some(m) = merge_canon(&mut self.d, &outs[i].0, &outs[j].0, pairing.sides(i, j), &held)? else {
                    pairing.refuse(i, j);
                    continue;
                };
                if values.is_some_and(|(a, b)| !self.joins_independent(&m.cond, &a, &b)) {
                    pairing.refuse(i, j);
                    continue;
                }
                let t = join(self, &m.cond, &outs[i].1, &outs[j].1);
                outs.remove(j);
                outs.remove(i);
                pairing.replace(i, j);
                outs.push((m.state, t));
                continue 'again;
            }
            break;
        }
        Ok(outs)
    }

    /// Drop states live nowhere (a raise cleared their guard): merged they
    /// would add selects no lane can take.
    fn drop_raised<T>(&mut self, outs: &mut Vec<(State<D>, T)>) {
        outs.retain(|(s, _)| self.d.decide(&s.guard) != Some(false));
    }

    /// Can these two flows be joined? Builds no nodes, so rejections are free.
    fn can_join(&self, a: &Flow<D>, b: &Flow<D>) -> bool {
        match (a, b) {
            (Flow::Return(x), Flow::Return(y)) => joinable(x, y),
            (Flow::Break, Flow::Break) | (Flow::Normal, Flow::Normal) => true,
            _ => false,
        }
    }

    /// Can two values be joined on `cond` without a select some lane cannot
    /// take? On a condition reading an unknown atom, only an independent join
    /// can; on one reading an input the trace refuses merges on, none.
    fn joins_independent(&mut self, cond: &D::Bool, a: &Value<D>, b: &Value<D>) -> bool {
        if a == b {
            return true;
        }
        if self.d.reads_merge_refused(cond) {
            return false;
        }
        if !self.d.reads_unknown_atom(cond) {
            return true;
        }
        match (a, b) {
            (Value::Num(x), Value::Num(y)) => self.d.join_num_independent(cond, x, y).is_some(),
            _ => true,
        }
    }

    fn join_flow(&mut self, cond: &D::Bool, a: &Flow<D>, b: &Flow<D>) -> Flow<D> {
        match (a, b) {
            (Flow::Return(x), Flow::Return(y)) => Flow::Return(self.join_value(cond, x, y)),
            (Flow::Break, _) => Flow::Break,
            _ => Flow::Normal,
        }
    }

    fn join_value(&mut self, cond: &D::Bool, a: &Value<D>, b: &Value<D>) -> Value<D> {
        super::state::join(&mut self.d, cond, a, b).expect("`joinable` values join")
    }

    /// Numeric `for`; a symbolic bound is unrolled (`run_for_symbolic`).
    fn exec_for(&mut self, f: &For<D::A>, st: State<D>) -> Result<Outcome<D>> {
        // Bounds can fan out: each combination is its own loop.
        let mut loops = Vec::new();
        for (s, from) in self.eval(&f.from, st)? {
            for (s, to) in self.eval(&f.to, s)? {
                let (Value::Num(a), Value::Num(b)) = (&from, &to) else {
                    bail!("numeric for bounds must be numbers");
                };
                loops.push((s, a.clone(), b.clone()));
            }
        }
        let mut all: Outcome<D> = Vec::new();
        for (s, from, to) in loops {
            all.extend(match (self.d.as_const(&from), self.d.as_const(&to)) {
                (Some(from), Some(to)) => self.run_for(f, from, to, s)?,
                // Either end unknown: the variable is `start + k`.
                _ => self.run_for_symbolic(f, from, to, s)?,
            });
        }
        Ok(all)
    }

    /// Unroll a loop whose limit is unknown at trace time, masking each
    /// iteration by `i <= limit`. A lane still looping when the bound runs
    /// out is an error (`State::ended`), so the bound is performance only.
    fn run_for_symbolic(&mut self, f: &For<D::A>, start: D::Num, limit: D::Num, s: State<D>) -> Result<Outcome<D>> {
        let bound = f.unroll.ok_or_else(|| {
            anyhow!("numeric for with symbolic limit `{}` has no unroll bound - annotate the loop in the cart (`do --@unroll N`)", f.to.text)
        })?;
        // A state LEAVES the loop and never re-enters: the guard is opaque,
        // so a re-tested `i <= limit` would split under `g and c and not c`.
        let mut running: Outcome<D> = vec![(s, Flow::Normal)];
        let mut done: Outcome<D> = Vec::new();
        for k in 0..bound {
            if running.is_empty() {
                break;
            }
            let mut next: Outcome<D> = Vec::new();
            for (s, fl) in std::mem::take(&mut running) {
                debug_assert!(fl.is_normal(), "only a running state re-enters the body");
                let off = self.d.int(k as i16);
                let iv = self.d.arith(Arith::Add, &start, &off)?;
                let cond = self.d.compare(Cmp::Le, &iv, &limit)?;
                match self.d.decide(&cond) {
                    Some(false) => done.push((s, Flow::Normal)),
                    Some(true) => next.extend(self.for_body(f, &iv, s)?),
                    None => {
                        let (ts, fs) = split(&mut self.d, s, &cond);
                        if let Some(x) = ts {
                            next.extend(self.for_body(f, &iv, x)?);
                        }
                        if let Some(x) = fs {
                            done.push((x, Flow::Normal));
                        }
                    }
                }
            }
            leave_loop(self.collapse(next)?, &mut done, &mut running);
        }
        // Where the model ENDS, for states still running only.
        let off = self.d.int(bound as i16);
        let iv = self.d.arith(Arith::Add, &start, &off)?;
        let over = self.d.compare(Cmp::Le, &iv, &limit)?;
        for (s, _) in running.iter_mut() {
            s.ended = self.d.or(&s.ended, &over);
        }
        done.extend(running);
        self.collapse(done)
    }

    /// `Flow::Break` passes THROUGH: the caller ends the loop.
    fn for_body(&mut self, f: &For<D::A>, iv: &D::Num, mut s: State<D>) -> Result<Outcome<D>> {
        let outer = s.scope;
        s.scope = s.heap.new_scope(Some(outer), f.var);
        s.heap.declare(s.scope, 0, Value::Num(iv.clone()));
        let mut out = self.exec_block(&f.body, s)?;
        for (s, _) in &mut out {
            s.scope = outer;
        }
        Ok(out)
    }

    fn run_for(&mut self, f: &For<D::A>, from: Num<D>, to: Num<D>, s: State<D>) -> Result<Outcome<D>> {
        let mut running: Outcome<D> = vec![(s, Flow::Normal)];
        let mut done: Outcome<D> = Vec::new();
        let mut i = from;
        while D::A::le(i, to) && !running.is_empty() {
            let mut next: Outcome<D> = Vec::new();
            for (cur, _) in std::mem::take(&mut running) {
                let iv = self.d.num(i);
                next.extend(self.for_body(f, &iv, cur)?);
            }
            leave_loop(next, &mut done, &mut running);
            // Past 32767 the console's counter WRAPS (and the loop never
            // ends): an error, as every overflow.
            i = D::A::add(i, D::A::from_i16(1)).ok_or_else(|| anyhow!("`for {}={from:?},{to:?}`: the counter overflows past {i:?} (PICO-8 would wrap it)", f.var[0]))?;
        }
        done.extend(running);
        Ok(done)
    }

    fn truthy(&mut self, v: &Value<D>) -> D::Bool {
        // Lua: only nil and false are falsy.
        match v {
            Value::Nil => self.d.boolean(false),
            Value::Bool(b) => b.clone(),
            _ => self.d.boolean(true),
        }
    }

    /// `e`'s value, per outcome.
    fn eval(&mut self, e: &Expr<D::A>, mut st: State<D>) -> Result<Multi<D, Value<D>>> {
        if e.straight {
            let v = self.value(e, &mut st)?;
            return Ok(vec![(st, v)]);
        }
        self.eval_forking(e, st).map_err(|err| within(e, err))
    }

    /// A STRAIGHT expression's value.
    fn value(&mut self, e: &Expr<D::A>, st: &mut State<D>) -> Result<Value<D>> {
        let v = match &e.args[..] {
            [] => self.apply(e, &[], st),
            [a] => {
                let a = self.value(a, st)?;
                self.apply(e, &[a], st)
            }
            [a, b] => {
                let (a, b) = (self.value(a, st)?, self.value(b, st)?);
                self.apply(e, &[a, b], st)
            }
            args => {
                let vs = args.iter().map(|a| self.value(a, st)).collect::<Result<Vec<_>>>()?;
                self.apply(e, &vs, st)
            }
        };
        v.map_err(|err| within(e, err))
    }

    fn eval_forking(&mut self, e: &Expr<D::A>, st: State<D>) -> Result<Multi<D, Value<D>>> {
        let mut out = Vec::new();
        // `and`/`or` short-circuit and return VALUES (`btn(r) and 1`): an
        // undecided condition fans out; sides merge only if kinds agree.
        if let Op::And | Op::Or = e.op {
            let is_and = matches!(e.op, Op::And);
            for (st, a) in self.eval(&e.args[0], st)? {
                let t = self.truthy(&a);
                let goes_on = if is_and { t } else { self.d.not(&t) };
                let keep = |it: &mut Self, st: State<D>, split: bool| {
                    // Hand on the CONSTANT `!is_and`, not the node just
                    // split on, or an enclosing `or` splits on it again.
                    let v = if split && matches!(a, Value::Bool(_)) { Value::Bool(it.d.boolean(!is_and)) } else { a };
                    Ok(vec![(st, v)])
                };
                out.extend(self.branch(st, &goes_on, |it, st| it.eval(&e.args[1], st), keep, Self::collapse_values)?);
            }
            return Ok(out);
        }
        // Each operand in every outcome of those before it.
        let mut cur: Multi<D, Vec<Value<D>>> = vec![(st, Vec::with_capacity(e.args.len()))];
        for a in &e.args {
            if a.straight {
                for (st, vs) in &mut cur {
                    vs.push(self.value(a, st)?);
                }
                continue;
            }
            let mut next = Vec::new();
            for (st, vs) in cur {
                let held = self.held.len();
                vs.iter().for_each(|v| push_value(v, &mut self.held));
                let outs = self.eval(a, st);
                self.held.truncate(held);
                for (st, v) in outs? {
                    next.push((st, [&vs[..], &[v]].concat()));
                }
            }
            cur = next;
        }
        for (mut st, vs) in cur {
            if let Op::Call(split) = e.op {
                out.extend(self.call(&vs[0], &vs[1..], split, st)?);
            } else {
                let v = self.apply(e, &vs, &mut st)?;
                out.push((st, v));
            }
        }
        Ok(out)
    }

    /// `e` of its operands' values `vs` (a call and a short circuit aside:
    /// `eval_forking`).
    fn apply(&mut self, e: &Expr<D::A>, vs: &[Value<D>], st: &mut State<D>) -> Result<Value<D>> {
        Ok(match (&e.op, vs) {
            (Op::Nil, _) => Value::Nil,
            (Op::Bool(b), _) => Value::Bool(self.d.boolean(*b)),
            (Op::Num(n), _) => Value::Num(self.d.num(*n)),
            (Op::Str(s), _) => Value::Str(s.clone()),
            (Op::Var(v), _) => read(*v, st),
            (Op::Field(f), [t]) => self.get(t, Key::Field(*f), st)?,
            (Op::Index, [t, k]) => {
                let k = self.index_key(k)?;
                self.get(t, k, st)?
            }
            (Op::Neg, [Value::Num(n)]) => Value::Num(self.d.fun1(Fun1::Neg, n)?),
            (Op::Neg, _) => bail!("unary minus on a non-number"),
            (Op::Len, [Value::Table(t)]) => {
                // `Table::len`, NOT `arr.len()` (holes).
                let len = st.heap.tables[t].len().ok_or_else(|| {
                    anyhow!(
                        "# of a table this model cannot measure exactly: PICO-8's \
                         length searches the array part's CAPACITY, which depends \
                         on rehash history, not on the keys"
                    )
                })?;
                Value::Num(self.d.int(len as i16))
            }
            (Op::Len, _) => bail!("# of a non-table"),
            (Op::Not, [v]) => {
                let t = self.truthy(v);
                Value::Bool(self.d.not(&t))
            }
            (Op::Arith(op), [Value::Num(x), Value::Num(y)]) => Value::Num(self.d.arith(*op, x, y)?),
            (Op::Arith(_), [a, b]) => {
                self.poison(st, e, format!("arithmetic on {} and {}", kind_of(a), kind_of(b)));
                Value::Num(self.d.int(0))
            }
            (Op::Cmp(op), [Value::Num(x), Value::Num(y)]) => Value::Bool(self.d.compare(*op, x, y)?),
            // Booleans compare by VALUE, not by node id.
            (Op::Cmp(Cmp::Eq), [Value::Bool(x), Value::Bool(y)]) => {
                let both = self.d.and(x, y);
                let (nx, ny) = (self.d.not(x), self.d.not(y));
                let neither = self.d.and(&nx, &ny);
                Value::Bool(self.d.or(&both, &neither))
            }
            // Distinct closures may be one object in PICO-8, so refuse; the
            // cart compares functions only against nil.
            (Op::Cmp(Cmp::Eq), [Value::Func(x), Value::Func(y)]) if x != y => bail!(
                "comparing two closures: PICO-8 caches them on (prototype, \
                 upvalue cells) and this model approximates the cells by the \
                 enclosing scope, so it cannot tell whether these are one object"
            ),
            (Op::Cmp(Cmp::Eq), [a, b]) => Value::Bool(self.d.boolean(a == b)),
            (Op::Cmp(_), [a, b]) => {
                self.poison(st, e, format!("comparison of {} and {}", kind_of(a), kind_of(b)));
                Value::Bool(self.d.boolean(false))
            }
            (Op::Table(keys), vs) => {
                let t = st.heap.new_table();
                let table = st.heap.tables.get_mut(&t).expect("just made");
                for (k, v) in keys.iter().zip(vs.iter().cloned()) {
                    match k {
                        Some(k) => {
                            table.hash.insert(*k, v);
                        }
                        None => table.arr.push(v),
                    }
                }
                Value::Table(t)
            }
            (Op::Function(body), _) => Value::Func(st.heap.new_closure(body, st.scope)),
            (Op::Declare(slot), [v]) => {
                st.heap.declare(st.scope, *slot, v.clone());
                Value::Nil
            }
            (Op::Set(Var::Local(l)), [v]) => {
                st.heap.set_local(st.scope, *l, v.clone());
                Value::Nil
            }
            (Op::Set(Var::Global(g)), [v]) => {
                st.heap.tables.get_mut(&st.globals).expect("the globals").set_global(*g, v.clone());
                Value::Nil
            }
            (Op::SetField(f), [t, v]) => {
                set(t, Key::Field(*f), v, st)?;
                Value::Nil
            }
            (Op::SetIndex, [t, k, v]) => {
                set(t, self.index_key(k)?, v, st)?;
                Value::Nil
            }
            _ => unreachable!("`{}`: not an operation on {} values", e.text, vs.len()),
        })
    }

    /// A LUA RAISE on this path (e.g. `nil > 0`): these lanes have NO
    /// successor and `guard` is cleared. Not a silent drop: the guard goes to
    /// `raised`, whose OR is the raise row's liveness, so every lane ends in
    /// exactly one row. Counted in `illegal`.
    fn poison(&mut self, st: &mut State<D>, e: &Expr<D::A>, why: String) {
        let why = format!("`{}`: {why}", &e.text[..e.text.len().min(48)]);
        self.raised.push((st.guard.clone(), why.clone()));
        st.guard = self.d.boolean(false);
        *self.illegal.entry(why).or_default() += 1;
    }

    /// The key a `[..]` index denotes; it must be CONCRETE (the heap is).
    fn index_key(&mut self, v: &Value<D>) -> Result<Key> {
        Ok(match v {
            Value::Str(s) => {
                // The lowering (`ast::refuse_absent`) sees only `.field`, so
                // refuse a computed key naming an absent-as-zero field here.
                let absent = celeste_engine::widening::absent_as_zero().any(|(_, f)| **s == *f);
                ensure!(!absent, "`[\"{s}\"]` indexes an absent-as-zero field (`Stored::AbsentAsZero`)");
                Key::Field(Name::of(s))
            }
            Value::Num(n) => {
                let c = self
                    .d
                    .as_const(n)
                    .ok_or_else(|| refuse_unknown("a table index"))?;
                let i = D::A::as_i16(c).ok_or_else(|| anyhow!("fractional table index"))?;
                Key::Index(i)
            }
            other => bail!("unsupported table key {:?}", other),
        })
    }

    fn get(&mut self, tab: &Value<D>, k: Key, st: &State<D>) -> Result<Value<D>> {
        let Value::Table(t) = tab else {
            bail!("indexing a non-table: {:?}", tab)
        };
        if let Some((bt, mask)) = &mut self.button_reads {
            if bt == t {
                *mask |= match k {
                    Key::Index(i @ 1..=6) => 1 << (i - 1),
                    _ => 0x3f,
                };
            }
        }
        let table = &st.heap.tables[t];
        let v = match k {
            Key::Field(f) => table.hash.get(&f),
            Key::Index(i) => table.get_index(i),
        };
        Ok(v.cloned().unwrap_or(Value::Nil))
    }

    fn room_has_flag(&mut self, st: &State<D>, flag: i16) -> Result<bool> {
        let coord = |k: &str| match iface::get(st, &[iface::key(ROOM), iface::key(k)]) {
            Some(Value::Num(n)) => self.d.as_const(&n).and_then(D::A::as_i16).ok_or_else(|| anyhow!("tile_flag_at: room.{k} is not a known integer")),
            other => bail!("tile_flag_at: room.{k} is {other:?}"),
        };
        let (rx, ry) = (coord("x")?, coord("y")?);
        if let Some(v) = self.room_flags.get(&(rx, ry, flag)) {
            return Ok(*v);
        }
        let cart = &celeste_core::cart_data::CART;
        let mut found = false;
        'scan: for i in 0..16i16 {
            for j in 0..16i16 {
                let t = cart.mget_whole(rx * 16 + i, ry * 16 + j);
                if cart.fget_whole(t, flag)? {
                    found = true;
                    break 'scan;
                }
            }
        }
        self.room_flags.insert((rx, ry, flag), found);
        Ok(found)
    }

    /// A call is RECURSION: hand the callee the state, get it back.
    fn call(&mut self, f: &Value<D>, args: &[Value<D>], split: Option<Split>, mut st: State<D>) -> Result<Multi<D, Value<D>>> {
        let c = match f {
            Value::Func(c) => c,
            Value::Builtin(name) => return self.call_builtin(name, args, split, st),
            other => bail!("calling a non-function: {:?}", other),
        };
        let closure = st.heap.closures.get(c).ok_or_else(|| anyhow!("calling a collected closure #{}", c))?;
        let (body, env) = (closure.body, closure.env);
        let frame = st.heap.new_scope(Some(env), body.locals);
        for (i, slot) in body.params.iter().enumerate() {
            st.heap.declare(frame, *slot, args.get(i).cloned().unwrap_or(Value::Nil));
        }
        let outer = st.scope;
        // The caller's scope stays a GC ROOT (`State::stack`).
        st.stack.push(outer);
        st.scope = frame;
        let atoms_before = self.d.atoms_minted();
        let mut out = Vec::new();
        for (mut s, flow) in self.exec_block(&body.block, st)? {
            s.stack.pop();
            s.scope = outer;
            out.push(match flow {
                Flow::Return(v) => (s, v),
                Flow::Normal => (s, Value::Nil),
                Flow::Break => bail!("break outside a loop"),
            });
        }
        // Literal splits made inside this call rejoin as it returns.
        if out.iter().any(|(s, _)| s.frag.last().is_some_and(|f| f.0 > s.stack.len())) {
            out = self.rejoin_fragments(out)?;
        }
        // Atoms made inside this call do not escape it.
        if self.d.atoms_minted() > atoms_before {
            out = out.into_iter().map(|(s, v)| self.fork_escaped_atoms(s, v, atoms_before)).collect();
        }
        Ok(out)
    }

    /// Heap booleans and the returned value holding an atom minted at or
    /// after `since` become that atom's fork of both values.
    fn fork_escaped_atoms(&mut self, mut s: State<D>, v: Value<D>, since: u32) -> (State<D>, Value<D>) {
        // Only what the caller can reach: fork ids are scarce.
        let mut roots = s.roots();
        super::heap::push_value(&v, &mut roots);
        let (tables, scopes, _) = s.heap.reachable(&roots);
        let d = &mut self.d;
        // The origin is named when a fork is minted (a table's key, `x`/`y`).
        let swap = |d: &mut D, x: &mut Value<D>, origin: &dyn Fn(&D) -> String| {
            if let Value::Bool(b) = x {
                if let Some(f) = d.escaped_atom(b, since, origin) {
                    *b = f;
                }
            }
        };
        let [px, py] = AXES.map(Name::of);
        for (_, t) in s.heap.tables.iter_mut().filter(|(id, _)| tables.contains(id)) {
            let num = |k: Name| match t.hash.get(&k) {
                Some(Value::Num(n)) => Some(n.clone()),
                _ => None,
            };
            let at = (num(px), num(py));
            for (k, x) in t.hash.iter_mut() {
                swap(&mut *d, x, &|d: &D| match &at {
                    (Some(x), Some(y)) => format!("{k} at x {} y {}", d.describe(x), d.describe(y)),
                    _ => k.to_string(),
                });
            }
            for x in t.arr.iter_mut() {
                swap(&mut *d, x, &|_: &D| "[array]".to_string());
            }
            for x in t.ints.values_mut() {
                swap(&mut *d, x, &|_: &D| "[int]".to_string());
            }
        }
        for (_, sc) in s.heap.scopes.iter_mut().filter(|(id, _)| scopes.contains(id)) {
            for (k, x) in sc.locals.iter().zip(&mut sc.vars) {
                if let Some(x) = x {
                    swap(&mut *d, x, &|_: &D| k.to_string());
                }
            }
        }
        let mut v = v;
        swap(&mut *d, &mut v, &|_: &D| "[returned]".to_string());
        (s, v)
    }

    /// Rejoin the fragments of literal splits made inside a call that just
    /// returned: no lane picks a fragment, so the states of one split merge on
    /// an undecided atom and everything else must JOIN (a hull or the unknown
    /// number). A surviving select, an unjoinable return or two shapes refuse.
    fn rejoin_fragments(&mut self, out: Multi<D, Value<D>>) -> Result<Multi<D, Value<D>>> {
        let mut rest: Multi<D, Value<D>> = Vec::new();
        type Tags = Vec<(usize, usize, u16)>;
        let mut groups: Vec<(Tags, usize, Multi<D, Value<D>>)> = Vec::new();
        for (mut s, v) in out {
            match s.frag.last().copied() {
                Some((depth, id, _)) if depth > s.stack.len() => {
                    s.frag.pop();
                    match groups.iter_mut().find(|g| g.0 == s.frag && g.1 == id) {
                        Some(g) => g.2.push((s, v)),
                        None => groups.push((s.frag.clone(), id, vec![(s, v)])),
                    }
                }
                _ => rest.push((s, v)),
            }
        }
        for (_, id, group) in groups {
            let mut states = group.into_iter();
            let mut acc = states.next().expect("a split has a fragment");
            for (s, v) in states {
                let cond = self.d.undecided_atom()?;
                let mut held = self.held.clone();
                push_value(&v, &mut held);
                let m = super::state::merge_on(&mut self.d, &acc.0, &s, cond.clone(), &held)?
                    .ok_or_else(|| anyhow!("literal split {id}: its fragments end in different shapes"))?;
                anyhow::ensure!(
                    !m.selects,
                    "literal split {id}: its fragments did not rejoin, {} differs by more than a literal",
                    m.first_select.as_deref().unwrap_or("a value")
                );
                let v = match (&acc.1, &v) {
                    (a, b) if a == b => a.clone(),
                    (Value::Num(x), Value::Num(y)) => Value::Num(
                        self.d.join_num_independent(&cond, x, y).ok_or_else(|| anyhow!("literal split {id}: the call's return value did not rejoin"))?,
                    ),
                    (Value::Bool(x), Value::Bool(y)) => Value::Bool(
                        self.d.join_bool_independent(&cond, x, y).ok_or_else(|| anyhow!("literal split {id}: the call's return value did not rejoin"))?,
                    ),
                    _ => bail!("literal split {id}: its fragments return different kinds"),
                };
                acc = (m.state, v);
            }
            rest.push(acc);
        }
        Ok(rest)
    }

    /// THE ARC CAPTURE: the axis of the PLAYER's remainder `split` splits, and
    /// the move's step on it; `None` for another object's remainder (compared BY
    /// IDENTITY). A split spelled otherwise than `<obj>.rem.<x|y>` is refused.
    fn player_split(&mut self, split: Option<Split>, st: &State<D>) -> Result<Option<(usize, D::Num)>> {
        if !self.arc_capture {
            return Ok(None);
        }
        let Some(Split { obj, axis, step }) = split else {
            bail!("arc capture: a split whose argument is not `<obj>.rem.<x|y>`: no way to tell whose remainder it splits")
        };
        let players = super::widen::objects_of_type(st, PLAYER);
        ensure!(players.len() <= 1, "arc capture: {} player objects", players.len());
        if players.first().and_then(|p| iface::get(st, p)) != Some(read(obj, st)) {
            return Ok(None);
        }
        let Value::Num(ox) = read(step, st) else { bail!("arc capture: the player's split on axis {axis} has no number `{}` in scope", MOVE_STEP[axis]) };
        Ok(Some((axis, ox)))
    }

    /// THE ARC CAPTURE: the player's split took fragment `v` of `x`; record it
    /// with the move's `ox`/`oy`. A second on one axis in one path (a
    /// platform carrying the player) is refused: an arc edge is one rotation per
    /// axis per frame.
    fn capture_player_split(&mut self, st: &mut State<D>, (axis, ox): (usize, D::Num), x: &D::Num, v: &D::Num) -> Result<()> {
        let Some(arc) = st.arc.as_mut() else { bail!("arc capture: a player split on a path that does not capture") };
        let a = &mut arc[axis];
        anyhow::ensure!(
            self.d.decide(&a.took) == Some(false),
            "arc capture: a second split of the player's remainder on axis {axis} in one path (a moving platform carrying the player?) - one rotation per axis per frame is all an arc edge describes"
        );
        a.took = self.d.boolean(true);
        a.pre = x.clone();
        a.frag = v.clone();
        a.ox = ox;
        Ok(())
    }

    /// A split of a value every lane holds alike (`Domain::literal_fragments`):
    /// each fragment its own trace state, rejoined when the call returns.
    fn literal_split(&mut self, st: State<D>, frags: Vec<D::Num>, player: Option<(usize, D::Num)>) -> Result<Multi<D, Value<D>>> {
        // Its fragments rejoin into one hull: no body keeps the piece.
        ensure!(player.is_none(), "arc capture: the player's remainder split {player:?} is a literal split");
        if frags.len() == 1 {
            return Ok(vec![(st, Value::Num(frags[0].clone()))]);
        }
        let (id, depth) = (self.next_split, st.stack.len());
        self.next_split += 1;
        Ok(frags
            .into_iter()
            .enumerate()
            .map(|(c, v)| {
                let mut s = st.clone();
                s.frag.push((depth, id, c as u16));
                (s, Value::Num(v))
            })
            .collect())
    }

    /// `__split_by_flr(x)` (`round`: `__split_by_round(x)` at the round's own
    /// cut points): the fork at `flr`, a CHOICE, not a state fan-out (one node
    /// whose value depends on the fragment). Validity goes in the GUARD
    /// (fragments partition the lane); coverage is the fork's own error.
    fn split_floor(&mut self, st: State<D>, x: D::Num, player: Option<(usize, D::Num)>, round: bool) -> Result<Multi<D, Value<D>>> {
        if let Some(frags) = self.d.literal_fragments(&x, round)? {
            return self.literal_split(st, frags, player);
        }
        let mut st = st;
        let v = if self.d.is_interval(&x) {
            let cut = if round { Cut::Rounds } else { Cut::Floors };
            let ways = self.d.split_ways(cut, &x);
            let (v, valid) = self.d.split(cut, &x, ways)?;
            // The coverage error is derived where evaluated.
            let at = st.decided(&mut self.d);
            self.d.evaluated_at(&v, &at);
            st.guard = self.d.and(&st.guard, &valid);
            v
        } else {
            x.clone()
        };
        if let Some(player) = player {
            self.capture_player_split(&mut st, player, &x, &v)?;
        }
        Ok(vec![(st, Value::Num(v))])
    }

    fn call_builtin(&mut self, name: &'static str, args: &[Value<D>], split: Option<Split>, st: State<D>) -> Result<Multi<D, Value<D>>> {
        // A missing argument raises (PICO-8 would coerce nil to 0; the cart
        // always passes them).
        let num = |i: usize| -> Result<D::Num> {
            let v = args.get(i).ok_or_else(|| {
                anyhow!("{}: needs at least {} arguments, got {}", name, i + 1, args.len())
            })?;
            match v {
                Value::Num(n) => Ok(n.clone()),
                other => bail!("{}: expected a number, got {:?}", name, other),
            }
        };
        let one = match name {
            "abs" | "flr" | "sin" => {
                let f = match name {
                    "abs" => Fun1::Abs,
                    "flr" => Fun1::Flr,
                    _ => Fun1::Sin,
                };
                let a = num(0)?;
                let v = self.d.fun1(f, &a)?;
                let at = st.decided(&mut self.d);
                self.d.evaluated_at(&v, &at);
                (st, Value::Num(v))
            }
            // The map is concrete data: concrete coordinates fold.
            "mget" | "fget" => {
                let cart = &celeste_core::cart_data::CART;
                let (a, b) = (num(0)?, num(1)?);
                let int = |v, what| D::A::as_i16(v).ok_or_else(|| anyhow!("{name}: {what} is not an integer"));
                match (self.d.as_const(&a), self.d.as_const(&b)) {
                    (Some(x), Some(y)) => {
                        let (x, y) = (int(x, "the first argument")?, int(y, "the second argument")?);
                        if name == "mget" {
                            let t = cart.mget_whole(x, y);
                            (st, Value::Num(self.d.int(t as i16)))
                        } else {
                            let t = u8::try_from(x).map_err(|_| anyhow!("fget: i is out of range"))?;
                            let r = cart.fget_whole(t, y)?;
                            (st, Value::Bool(self.d.boolean(r)))
                        }
                    }
                    _ if name == "mget" => (st, Value::Num(self.d.mget(&a, &b)?)),
                    _ => bail!("fget with unknown arguments is not modelled"),
                }
            }
            // Native: folds on concrete coordinates, else one graph node.
            "tile_flag_at" => {
                let (x, y, w, h, fl) = (num(0)?, num(1)?, num(2)?, num(3)?, num(4)?);
                let gi = |v| D::A::as_i16(v).ok_or_else(|| anyhow!("tile_flag_at: non-integer"));
                // THE FLAG DECIDES FIRST: a flag no tile of the room carries
                // is false everywhere, exactly; others are answered like solid.
                let Some(fi) = self.d.as_const(&fl).map(gi).transpose()? else {
                    bail!("tile_flag_at with an unknown flag");
                };
                if fi != 0 && !self.room_has_flag(&st, fi)? {
                    let b = self.d.boolean(false);
                    (st, Value::Bool(b))
                } else {
                    match (
                        self.d.as_const(&x),
                        self.d.as_const(&y),
                        self.d.as_const(&w),
                        self.d.as_const(&h),
                    ) {
                        (Some(x), Some(y), Some(w), Some(h)) => {
                            let room = self.room.ok_or_else(|| anyhow!("tile_flag_at: no room"))?;
                            let r = room.flag_at(gi(x)?, gi(y)?, gi(w)?, gi(h)?, fi)?;
                            (st, Value::Bool(self.d.boolean(r)))
                        }
                        _ => {
                            let b = self.d.tile_flag_at(&x, &y, &w, &h, &fl)?;
                            (st, Value::Bool(b))
                        }
                    }
                }
            }
            "print" | "__print" => (st, Value::Nil),
            // Rendered as PICO-8's `printh` does (the `lua/probe/` goldens).
            "printh" => {
                let text = match args.first() {
                    None | Some(Value::Nil) => "[nil]".to_string(),
                    Some(Value::Str(s)) => s.to_string(),
                    Some(Value::Bool(b)) => match self.d.decide(b) {
                        Some(v) => v.to_string(),
                        None => bail!("printh of an undecided boolean"),
                    },
                    Some(Value::Num(n)) => match self.d.as_const(n) {
                        Some(v) => D::A::printh(v)?,
                        None => bail!("printh of a symbolic number"),
                    },
                    Some(other) => bail!("printh of {:?}", other),
                };
                self.prints.push(text);
                (st, Value::Nil)
            }
            // A number's exact 16.16 bits, as PICO-8's `tostr(x, true)` prints them
            // (`0x0000.5555`): the probe corpora's print; the game has no such global.
            "__hex" => {
                let Some(Value::Num(n)) = args.first() else { bail!("__hex of a non-number: {:?}", args.first()) };
                let Some(v) = self.d.as_const(n) else { bail!("__hex of a symbolic number") };
                self.prints.push(D::A::hex(v));
                (st, Value::Nil)
            }
            // A SHAPE change.
            "__array_table_drop_last" => {
                let Value::Table(t) = &args[0] else {
                    bail!("__array_table_drop_last on a non-table: {:?}", args[0])
                };
                let mut st = st;
                let tab = st.heap.tables.get_mut(t).unwrap();
                // Exactly `list[#list] = nil`, NOT `arr.pop()`: after a hole
                // the last slot is not the last element.
                let n = tab.len().ok_or_else(|| {
                    anyhow!("__array_table_drop_last on a table whose length is not exact")
                })?;
                if n == 0 {
                    bail!("__array_table_drop_last on an empty table");
                }
                tab.set_index(n as i16, Value::Nil);
                (st, Value::Nil)
            }
            // The forks (`split_floor`; `__split_by_round` below).
            "__split_by_flr" | "__split_by_round" => {
                let x = num(0)?;
                let player = self.player_split(split, &st)?;
                // `__split_by_round(v)`: the fragments of `v` on which `flr(v + 1/2)` is
                // one integer (`move`'s pixel amount). In 16.16 `v + 1/2 - 1/2` is exact,
                // so they are the floor fork's of `v + 1/2` shifted back, and the arc
                // capture records the split of `v + 1/2`; doubles fork at the exact cuts.
                let round = name == "__split_by_round";
                if !round || !D::A::ROUND_BY_SHIFTED_FLOOR {
                    return self.split_floor(st, x, player, round);
                }
                let half = self.d.num(D::A::div(D::A::from_i16(1), D::A::from_i16(2)).expect("1/2"));
                let t = self.d.arith(Arith::Add, &x, &half)?;
                return self
                    .split_floor(st, t, player, false)?
                    .into_iter()
                    .map(|(s, v)| {
                        let Value::Num(v) = v else { bail!("__split_by_round: a fragment that is not a number") };
                        Ok((s, Value::Num(self.d.arith(Arith::Sub, &v, &half)?)))
                    })
                    .collect();
            }
            "__new_unknown_boolean" => (st, Value::Bool(self.d.unknown_bool()?)),
            // `rnd(x)`: the whole range [0, x), a sound over-approximation of an
            // unmodelled seed; a bound that is not a positive constant is refused.
            "rnd" => {
                let x = match args.first() {
                    None => D::A::from_i16(1),
                    Some(Value::Num(n)) => self
                        .d
                        .as_const(n)
                        .ok_or_else(|| anyhow!("rnd: a non-constant bound is not modelled"))?,
                    Some(other) => bail!("rnd: expected a number, got {:?}", other),
                };
                let hi = D::A::rnd_top(x).ok_or_else(|| anyhow!("rnd: a non-positive bound {x:?} is not modelled"))?;
                (st, Value::Num(self.d.range_num(D::A::from_i16(0), hi)?))
            }
            "min" | "max" => {
                let f = if name == "min" { Fun2::Min } else { Fun2::Max };
                let (a, b) = (num(0)?, num(1)?);
                (st, Value::Num(self.d.fun2(f, &a, &b)?))
            }
            other => bail!("unsupported builtin {:?}", other),
        };
        Ok(vec![one])
    }
}

/// The variable's value in `st`.
fn read<D: Domain>(v: Var, st: &State<D>) -> Value<D> {
    match v {
        Var::Local(l) => st.heap.local(st.scope, l).clone(),
        Var::Global(g) => st.heap.tables[&st.globals].hash.get(&g).cloned().unwrap_or(Value::Nil),
    }
}

fn set<D: Domain>(tab: &Value<D>, k: Key, v: &Value<D>, st: &mut State<D>) -> Result<()> {
    let Value::Table(t) = tab else {
        bail!("assigning through a non-table: {:?}", tab)
    };
    let table = st.heap.tables.get_mut(t).expect("a live table");
    match k {
        Key::Field(f) => {
            table.hash.insert(f, v.clone());
        }
        Key::Index(i) => table.set_index(i, v.clone()),
    }
    Ok(())
}

/// `err`, with the source it happened in.
fn within<A>(e: &Expr<A>, err: anyhow::Error) -> anyhow::Error {
    match &e.text[..] {
        "" => err,
        text => anyhow!("in `{}`: {err:#}", text.chars().take(60).collect::<String>()),
    }
}

/// A loop body's outcomes: a `break` ends the LOOP (its state carries on
/// after it) and a `return` the function, both `done`; the rest loop again.
fn leave_loop<D: Domain>(outs: Outcome<D>, done: &mut Outcome<D>, running: &mut Outcome<D>) {
    for (s, fl) in outs {
        match fl {
            Flow::Break => done.push((s, Flow::Normal)),
            Flow::Return(v) => done.push((s, Flow::Return(v))),
            Flow::Normal => running.push((s, Flow::Normal)),
        }
    }
}

/// A resolved table key, concrete by construction (`index_key`).
#[derive(Clone, Copy)]
enum Key {
    Field(Name),
    Index(i16),
}

/// Which pairs of a `collapse` frontier to try merging. Different shapes
/// never merge, and a refused pair stays refused (`merge` is a function of
/// the two states), so each pair is tried once.
struct Pairing {
    /// Per outcome: its id, and its shape hash and `Canon` once computed.
    keys: Vec<(usize, Option<(u64, Canon)>)>,
    /// Every outcome holds the first one's heap: pair by object, no `Canon`.
    same: bool,
    /// Whether `same` can still hold.
    same_possible: bool,
    next: usize,
    refused: std::collections::HashSet<(usize, usize)>,
}

impl Pairing {
    fn new(n: usize) -> Self {
        Pairing { keys: (0..n).map(|i| (i, None)).collect(), same: false, same_possible: true, next: n, refused: Default::default() }
    }

    fn prepare<D: Domain>(&mut self, states: &[&State<D>]) -> Result<()> {
        use std::hash::{Hash, Hasher};
        self.same = self.same_possible && states.iter().skip(1).all(|s| super::state::same_heap(states[0], s));
        self.same_possible = self.same;
        if self.same || states.len() < 2 {
            return Ok(());
        }
        for (k, s) in self.keys.iter_mut().zip(states) {
            if k.1.is_none() {
                let canon = Canon::of(s)?;
                let mut h = rustc_hash::FxHasher::default();
                canon.shape().hash(&mut h);
                k.1 = Some((h.finish(), canon));
            }
        }
        Ok(())
    }

    fn may_merge(&self, i: usize, j: usize) -> bool {
        let alike = self.same || matches!((&self.keys[i].1, &self.keys[j].1), (Some((a, _)), Some((b, _))) if a == b);
        alike && !self.refused.contains(&(self.keys[i].0, self.keys[j].0))
    }

    /// How outcomes `i` and `j` pair, for `merge_canon`.
    fn sides(&self, i: usize, j: usize) -> Sides<'_> {
        match (&self.keys[i].1, &self.keys[j].1) {
            _ if self.same => Sides::Same,
            (Some((_, a)), Some((_, b))) => Sides::Canon(a, b),
            _ => unreachable!("`prepare` computed every canon of a differing frontier"),
        }
    }

    fn refuse(&mut self, i: usize, j: usize) {
        self.refused.insert((self.keys[i].0, self.keys[j].0));
    }

    /// Outcomes `i < j` merged into `merged`, which goes last.
    fn replace(&mut self, i: usize, j: usize) {
        self.keys.remove(j);
        self.keys.remove(i);
        self.keys.push((self.next, None));
        self.next += 1;
        // The merged heap is collected: recheck.
        self.same_possible = true;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::pico8_num::Pico8Num as P8;
    use crate::trace::domain::Symbolic;
    use crate::trace::refdomain::RefDomain;
    use crate::transpile::graph::Op;

    fn parse(src: &str) -> &'static Block<P8> {
        crate::trace::ast::parse(src).expect("parse")
    }

    fn run<D: Domain>(d: D, ast: &Block<D::A>) -> (Interp<D>, Value<D>) {
        let mut it = Interp::new(d);
        let st = State::new(&mut it.d);
        let out = it.exec_block(ast, st).expect("exec");
        assert_eq!(out.len(), 1, "expected one outcome");
        let s = &out[0].0;
        let v = s.global("result").cloned().unwrap_or(Value::Nil);
        (it, v)
    }

    /// The reference domain interprets Lua: closures, recursion, tables, `for`.
    #[test]
    fn the_reference_domain_runs_lua() {
        let ast = parse(
            r#"
            local t = {a = 3, b = 4}
            function hyp2(p)
              return p.a * p.a + p.b * p.b
            end
            local acc = 0
            for i = 1, 3 do
              acc = acc + i
            end
            result = hyp2(t) + acc
            "#,
        );
        let (it, v) = run(RefDomain::<celeste_core::arith::Fixed>::new(), ast);
        let Value::Num(n) = v else { panic!("expected a number, got {:?}", v) };
        assert_eq!(it.d.as_const(&n), Some(P8::from_i16(31)));
    }

    /// The tracing domain folds the same program to the same constant.
    #[test]
    fn the_symbolic_domain_agrees_when_nothing_is_unknown() {
        let ast = parse(
            r#"
            local t = {a = 3, b = 4}
            function hyp2(p)
              return p.a * p.a + p.b * p.b
            end
            local acc = 0
            for i = 1, 3 do
              acc = acc + i
            end
            result = hyp2(t) + acc
            "#,
        );
        let (it, v) = run(Symbolic::<celeste_core::arith::Fixed>::default(), ast);
        let Value::Num(n) = v else { panic!("expected a number, got {:?}", v) };
        assert_eq!(it.d.as_const(&n), Some(P8::from_i16(31)));
    }

    /// A branch condition's checks are owed exactly where an outcome reads
    /// the condition: an overflow in it (`input * 2`) is owed when the arms
    /// differ (the merge selects on it) and by nothing when they agree (the
    /// re-merged guard folds to the outer one, `Graph::fold`): no outcome
    /// root reads `input` then, so every value of the condition, a wrapped
    /// one included, gives the same outcome.
    #[test]
    fn a_condition_owes_its_checks_only_where_an_outcome_reads_it() {
        let traced = |inner_else: i16| {
            let ast = parse(&format!("result = 0\nif other > 0 then\n if input * 2 > 0 then\n  result = 1\n else\n  result = {inner_else}\n end\nend"));
            let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
            let (input, other) = (d.graph.leaf(Op::Cell(1)), d.graph.leaf(Op::Cell(2)));
            let mut it = Interp::new(d);
            let mut st = State::new(&mut it.d);
            st.set_global("input", Value::Num(input));
            st.set_global("other", Value::Num(other));
            let out = it.exec_block(ast, st).expect("exec");
            assert_eq!(out.len(), 1, "the arms merged");
            let s = &out[0].0;
            let Some(&Value::Num(r)) = s.global("result") else { panic!("expected a number") };
            let roots = [r, s.guard];
            let error = super::super::error::of(&mut it.d, &roots);
            let reads_input = it.d.graph.cone(&roots).contains(&input);
            let owes_overflow = it.d.graph.cone(&[error]).iter().any(|n| it.d.graph.get(*n).op == Op::NoWrap);
            (reads_input, owes_overflow)
        };
        assert_eq!(traced(2), (true, true), "arms that differ select on the condition and owe its overflow");
        assert_eq!(traced(1), (false, false), "arms that agree: nothing reads the condition, nothing is owed");
    }

    /// An unknown branch runs BOTH arms and merges them into one select.
    #[test]
    fn an_unknown_branch_becomes_a_select() {
        let ast = parse(
            r#"
            if input > 0 then
              result = 10
            else
              result = 20
            end
            "#,
        );
        let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
        let sym = d.graph.leaf(Op::Cell(1));
        let mut it = Interp::new(d);
        let mut st = State::new(&mut it.d);
        st.set_global("input", Value::Num(sym));

        let out = it.exec_block(ast, st).expect("exec");
        assert_eq!(out.len(), 1, "the arms agreed on shape, so they merged");
        let s = &out[0].0;
        let Some(&Value::Num(r)) = s.global("result") else { panic!("expected a number") };
        let node = it.d.graph.get(r);
        assert_eq!(node.op, Op::Sel);
        assert_eq!(it.d.graph.get(node.args[1]).op, Op::Const(10 << 16, 10 << 16));
        assert_eq!(it.d.graph.get(node.args[2]).op, Op::Const(20 << 16, 20 << 16));
    }

    /// Branches alike in heap returning different numbers: a select whose
    /// error is its undecided condition.
    #[test]
    fn a_returned_select_owns_its_condition_being_decided() {
        let ast = parse(
            r#"
            function f()
              if input > 0 then
                return 10
              else
                return 20
              end
            end
            result = f()
            "#,
        );
        let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
        // An interval input: a lane can hold `input > 0` both ways.
        d.graph.set_cell_kind(1, crate::transpile::graph::Ty::Ival);
        d.forget_intervals();
        let sym = d.graph.leaf(Op::Cell(1));
        let mut it = Interp::new(d);
        let mut st = State::new(&mut it.d);
        st.set_global("input", Value::Num(sym));

        let out = it.exec_block(ast, st).expect("exec");
        assert_eq!(out.len(), 1, "the returns merged");
        let s = &out[0].0;
        let Some(&Value::Num(r)) = s.global("result") else { panic!("expected a number") };
        assert_eq!(it.d.graph.get(r).op, Op::Sel, "the returned value is a select");
        let cond = it.d.graph.get(r).args[0];
        let e = super::super::error::of(&mut it.d, &[r]);
        let known = it.d.graph.fold(Op::Known, vec![cond]);
        assert_eq!(e, it.d.graph.fold(Op::Not, vec![known]), "and its error is the condition undecided");
    }

    /// AN ID OUTSIDE THE STATE IS ONE OBJECT on both sides of a merge, or the
    /// merge is refused: one path swaps two objects of one shape, so the
    /// merge pairs each with the other, and the id both paths return (or an
    /// unfinished expression holds) is each path's own object no more.
    #[test]
    fn a_merge_refuses_an_id_that_is_two_objects() {
        let traced = |arms: &str, call: &str| {
            let ast = parse(&format!(
                "list = {{{{n = 1}}, {{n = 2}}}}
                 function swap() local t = list[1] list[1] = list[2] list[2] = t end
                 function add(o, k) return o.n + k end
                 function f() if input > 0 then {arms} end end
                 result = {call}"
            ));
            let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
            let input = d.graph.leaf(Op::Cell(1));
            let mut it = Interp::new(d);
            let mut st = State::new(&mut it.d);
            st.set_global("input", Value::Num(input));
            it.exec_block(ast, st).map(|out| out.len())
        };
        // Returned; held for a call whose next argument forks.
        for (arms, swapped, call) in [
            ("return list[1] else return list[1]", "return list[1] else swap() return list[2]", "f()"),
            ("list[1].n = 3 return 0 else return 0", "return 0 else swap() return 0", "add(list[1], f())"),
        ] {
            assert_eq!(traced(arms, call).expect("the paths' objects pair"), 1, "{call}: merged");
            let e = traced(swapped, call).err().unwrap_or_else(|| panic!("{call}: the swapped objects merged"));
            assert!(format!("{e:#}").contains("is two objects"), "{call}: {e:#}");
        }
    }

    /// Two states of one shape in DIFFERENT rooms stay two successors.
    #[test]
    fn states_in_different_rooms_stay_apart() {
        let ast = parse(
            r#"
            room = {x = 6, y = 2}
            o = {y = 0}
            if input > 0 then
              room.x = 7
              o.y = 1
            else
              o.y = 2
            end
            "#,
        );
        let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
        let sym = d.graph.leaf(Op::Cell(1));
        let mut it = Interp::new(d);
        let mut st = State::new(&mut it.d);
        st.set_global("input", Value::Num(sym));

        let out = it.exec_block(ast, st).expect("exec");
        assert_eq!(out.len(), 2, "one successor per room");
        let mut rooms: Vec<i16> = out
            .iter()
            .map(|(s, _)| {
                let Some(Value::Num(x)) = crate::trace::iface::get(s, &[crate::trace::iface::key("room"), crate::trace::iface::key("x")]) else {
                    panic!("room.x is not a number")
                };
                it.d.as_const(&x).expect("room.x is a constant in every outcome").as_i16_or_err().expect("a whole room")
            })
            .collect();
        rooms.sort();
        assert_eq!(rooms, vec![6, 7]);
    }

    /// `__split_by_flr` of a literal splits on the integers and rejoins into
    /// one literal, no error, no fork.
    #[test]
    fn a_literal_split_rejoins_without_error() {
        let ast = parse(
            r#"
            function mv(r)
              r = __split_by_flr(r + 0.5)
              local amount = flr(r)
              return r - 0.5 - amount
            end
            result = mv(input)
            "#,
        );
        let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
        d.level.fruit = true;
        // The literal [-4, 1): the fruit's `rem.y + spd.y`.
        let input = d.graph.leaf(Op::Const(-4 << 16, (1 << 16) - 1));
        let mut it = Interp::new(d);
        let mut st = State::new(&mut it.d);
        st.set_global("input", Value::Num(input));
        for b in ["__split_by_flr", "flr"] {
            st.set_global(b, Value::Builtin(b));
        }
        let out = it.exec_block(ast, st).expect("exec");
        assert_eq!(out.len(), 1, "the fragments rejoined");
        let s = &out[0].0;
        let Some(&Value::Num(r)) = s.global("result") else { panic!("expected a number") };
        // + 0.5 is [-3.5, 1.5): six fragments hulled back to one literal.
        assert_eq!(it.d.graph.get(r).op, Op::Const(-0x8000, 0x7fff), "the remainder is the literal [-0.5, 0.5)");
        let e = super::super::error::of(&mut it.d, &[r]);
        assert_eq!(it.d.graph.get(e).op, Op::ConstBool(false), "no lane errs");
        assert_eq!(it.d.frame.forks, 0, "no per-lane fork");
    }

    /// THE TRACER'S CONSTANT FOLDING never wraps: Lua arithmetic on
    /// constants whose result leaves the 16.16 range (where PICO-8 wraps or
    /// saturates) is an error at trace time naming the operation, its
    /// operands and the source - in the tracer's constant folding as in the
    /// reference domain. One step inside the range is the exact value.
    #[test]
    fn an_overflowing_constant_fold_is_an_error_with_its_source() {
        fn refused<D: Domain>(d: D, src: &str) -> Result<()> {
            let ast = crate::trace::ast::parse(src)?;
            let mut it = Interp::new(d);
            let mut st = State::new(&mut it.d);
            st.set_global("abs", Value::Builtin("abs"));
            it.exec_block(ast, st).map(|_| ())
        }
        for (src, what) in [
            ("x = 32767 + 1", "32767 + 1"),
            ("x = -32767 - 2", "-32767 - 2"),
            ("x = 200 * 200", "200 * 200"),
            ("x = 20000 / 0.5", "20000 / 0.5"),
            ("x = 1 / 0", "1 / 0"),
            ("local m = -32767 - 1\n x = -m", "-(-32768)"),
            ("local m = -32767 - 1\n x = abs(m)", "abs(-32768)"),
        ] {
            for err in [refused(Symbolic::<celeste_core::arith::Fixed>::default(), src).err(), refused(RefDomain::<celeste_core::arith::Fixed>::new(), src).err()] {
                let e = format!("{:#}", err.unwrap_or_else(|| panic!("{src}: refused")));
                assert!(e.contains("arithmetic overflow") && e.contains("leaves the 16.16 range"), "{src}: {e}");
                let shown = what.replace("-(-32768)", "--32768");
                assert!(e.contains(&shown), "{src}: names {shown}: {e}");
            }
        }
        // A counter past the range, a literal past it.
        for (src, what) in [("for i = 32760, 32767 do end", "the counter overflows"), ("x = 32768", "leaves the 16.16 range")] {
            let e = format!("{:#}", refused(RefDomain::<celeste_core::arith::Fixed>::new(), src).expect_err(src));
            assert!(e.contains(what), "{src}: {e}");
        }
        // One step inside: exact.
        let ast = parse("x = 32766.99998 + 1\n y = -32767 - 1\n z = 181 * 181");
        let mut it = Interp::new(Symbolic::<celeste_core::arith::Fixed>::default());
        let st = State::new(&mut it.d);
        let out = it.exec_block(ast, st).expect("in range");
        let s = &out[0].0;
        let num = |k: &str| match s.global(k) {
            Some(Value::Num(n)) => it.d.as_const(n).expect("a constant"),
            other => panic!("{k}: {other:?}"),
        };
        assert_eq!((num("x"), num("y"), num("z")), (P8::from_raw(i32::MAX - 1), P8::from_raw(i32::MIN), P8::from_i16(32761)));
    }

    /// A literal spanning too many integers is refused while tracing.
    #[test]
    fn a_literal_split_past_max_ways_is_refused() {
        let ast = parse("result = __split_by_flr(input)");
        let mut d = Symbolic::<celeste_core::arith::Fixed>::default();
        d.level.fruit = true;
        let input = d.graph.leaf(Op::Const(0, (300 << 16) - 1));
        let mut it = Interp::new(d);
        let mut st = State::new(&mut it.d);
        st.set_global("input", Value::Num(input));
        st.set_global("__split_by_flr", Value::Builtin("__split_by_flr"));
        let err = it.exec_block(ast, st).err().expect("refused");
        assert!(format!("{err:#}").contains("more than 255 fragments"), "{err:#}");
    }
}

/// A value's Lua type name, for `poison` (one gap regardless of operands).
fn kind_of<D: Domain>(v: &Value<D>) -> &'static str {
    match v {
        Value::Nil => "nil",
        Value::Num(_) => "number",
        Value::Bool(_) => "boolean",
        Value::Str(_) => "string",
        Value::Table(_) => "table",
        Value::Func(_) => "function",
        Value::Builtin(_) => "builtin",
    }
}

