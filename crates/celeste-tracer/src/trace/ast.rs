//! THE LUA, RESOLVED: a source parsed once (by `full_moon`, which only this
//! file reads) into the small AST the interpreter runs. Every name is
//! resolved: a local to a slot of a scope, a global or a field to its id.
//! What the interpreter does not model is refused HERE, wherever it stands.
//! An AST lives forever: the heaps' closures refer to their bodies in it.

use std::sync::Arc;

use anyhow::{anyhow, bail, ensure, Result};
use full_moon::ast as lua;
use full_moon::tokenizer::{Symbol, TokenReference, TokenType};

use celeste_core::arith::Arithmetic;

use super::domain::{Arith, Cmp};
use super::game::{AXES, MOVE_STEP, REM};
use super::name::Name;

/// A block, run in a scope of its own where it declares a local (as in Lua:
/// a leaked one is part of `Shape::scopes` and would keep arms from merging).
pub struct Block<A: 'static> {
    pub locals: Locals,
    pub stmts: Vec<Stmt<A>>,
}

/// A scope's locals, in the order of their texts: a local's SLOT.
pub type Locals = &'static [Name];

pub enum Stmt<A: 'static> {
    /// A call, an assignment, a declaration: an expression run for its effect.
    Do(Expr<A>),
    /// The `if` and `elseif` arms, and the `else`.
    If(Vec<(Expr<A>, Block<A>)>, Option<Block<A>>),
    For(For<A>),
    Return(Expr<A>),
    Break,
}

/// `for var=from,to do .. end`: an iteration is a scope of `var` alone.
pub struct For<A: 'static> {
    pub var: Locals,
    pub from: Expr<A>,
    pub to: Expr<A>,
    /// How far to unroll a limit unknown while tracing: the cart's annotation
    /// after the `do` (`--@unroll N`: `move_x`/`move_y`'s pixel steppers 8, the
    /// tile scans 3). Performance only: a lane looping past it is an error, and
    /// an unannotated such loop is refused.
    pub unroll: Option<u32>,
    pub body: Block<A>,
}

pub struct Expr<A: 'static> {
    pub op: Op<A>,
    /// Its operands, in the order they are evaluated.
    pub args: Vec<Expr<A>>,
    /// No call and no short circuit in it: it runs no other code and ends in
    /// the one state it began in (`Interp::value`).
    pub straight: bool,
    /// Its source, for messages.
    pub text: String,
}

pub enum Op<A: 'static> {
    Nil,
    Bool(bool),
    Num(A),
    Str(Arc<str>),
    Var(Var),
    /// `t.name`, `t[k]`
    Field(Name),
    Index,
    Neg,
    Len,
    Not,
    And,
    Or,
    Arith(Arith),
    Cmp(Cmp),
    /// `{..}`: per operand, the field it is, or an array item.
    Table(Vec<Option<Name>>),
    Function(&'static Body<A>),
    /// `f(x, ..)`, the function the first operand.
    Call(Option<Split>),
    /// `local x = v`: its slot in the current scope.
    Declare(usize),
    /// `x = v`, `t.name = v`, `t[k] = v`
    Set(Var),
    SetField(Name),
    SetIndex,
}

#[derive(Clone, Copy)]
pub enum Var {
    Local(Local),
    Global(Name),
}

/// A local: how many scopes out from the current one it is declared, and its
/// slot there.
#[derive(Clone, Copy, PartialEq, Debug)]
pub struct Local {
    pub hops: usize,
    pub slot: usize,
    pub name: Name,
}

/// A `__split_by_..(obj.rem.x)` call, spelled as the cart's `move` does, for
/// the arc capture: whose remainder it splits, its axis, and the move's step.
#[derive(Clone, Copy)]
pub struct Split {
    pub obj: Var,
    pub axis: usize,
    pub step: Var,
}

/// A function's body. A call runs it in a scope of its parameters.
pub struct Body<A: 'static> {
    pub locals: Locals,
    /// The parameters' slots.
    pub params: Vec<usize>,
    pub block: Block<A>,
    /// Its index in `celeste_names::gen::FN_NAMES` (what `shape::Cell::Clo`
    /// carries). `None`: an anonymous function (the cart's `foreach`
    /// callbacks), refused in a block.
    pub fn_id: Option<u32>,
    /// The locals of the scope it is made in.
    pub env: Locals,
    /// The locals it CAPTURES of that scope and those around it, as seen from
    /// it (`shape::Cell::Clo`'s captures).
    pub captures: Vec<Local>,
}

/// A source as one block.
pub fn parse<A: Arithmetic>(src: &str) -> Result<&'static Block<A>> {
    let ast = full_moon::parse(src).map_err(|e| anyhow!("{e:?}"))?;
    let mut lower = Lower { scopes: Vec::new(), functions: Vec::new() };
    Ok(Box::leak(Box::new(lower.block(ast.nodes())?)))
}

/// The lowering: the scopes and the functions around where it is.
struct Lower {
    /// Each scope's locals, and those declared so far.
    scopes: Vec<(Locals, Vec<Name>)>,
    /// Each function's first scope, and what it captures so far.
    functions: Vec<(usize, Vec<Local>)>,
}

impl Lower {
    fn block<A: Arithmetic>(&mut self, b: &lua::Block) -> Result<Block<A>> {
        let declares = b.stmts().filter_map(|s| if let lua::Stmt::LocalAssignment(l) = s { Some(l.names()) } else { None });
        let locals = locals(declares.flatten().map(ident).collect::<Result<_>>()?);
        if !locals.is_empty() {
            self.scopes.push((locals, Vec::new()));
        }
        let mut stmts = b.stmts().map(|s| self.stmt(s)).collect::<Result<Vec<_>>>()?;
        match b.last_stmt() {
            None => {}
            Some(lua::LastStmt::Break(_)) => stmts.push(Stmt::Break),
            Some(lua::LastStmt::Return(r)) if r.returns().len() <= 1 => stmts.push(Stmt::Return(match r.returns().iter().next() {
                Some(e) => self.whole(e)?,
                None => node(Op::Nil, vec![], "")?,
            })),
            Some(other) => bail!("unsupported: `{other}`"),
        }
        if !locals.is_empty() {
            self.scopes.pop();
        }
        Ok(Block { locals, stmts })
    }

    fn stmt<A: Arithmetic>(&mut self, s: &lua::Stmt) -> Result<Stmt<A>> {
        Ok(match s {
            lua::Stmt::LocalAssignment(l) if l.names().len() == 1 && l.expressions().len() <= 1 => {
                let name = ident(l.names().iter().next().expect("one name"))?;
                let value = match l.expressions().iter().next() {
                    Some(e) => self.expr(e, name.text())?,
                    None => node(Op::Nil, vec![], "")?,
                };
                let (locals, declared) = self.scopes.last_mut().expect("a block that declares a local is a scope");
                declared.push(name);
                Stmt::Do(node(Op::Declare(slot(locals, name)), vec![value], "")?)
            }
            lua::Stmt::Assignment(a) if a.variables().len() == 1 && a.expressions().len() == 1 => {
                let var = a.variables().iter().next().expect("one variable");
                // The target's operands, then the value.
                let Expr { op, mut args, text, .. } = self.var(var)?;
                args.push(self.expr(a.expressions().iter().next().expect("one value"), &text)?);
                let op = match op {
                    Op::Var(v) => Op::Set(v),
                    Op::Field(f) => Op::SetField(f),
                    Op::Index => Op::SetIndex,
                    _ => bail!("cannot assign through `{var}`"),
                };
                Stmt::Do(node(op, args, "")?)
            }
            lua::Stmt::FunctionDeclaration(f) if f.name().names().len() == 1 && f.name().method_name().is_none() => {
                let name = ident(f.name().names().iter().next().expect("one name"))?;
                let body = self.function(f.body(), name.text())?;
                Stmt::Do(node(Op::Set(self.resolve(name)), vec![body], "")?)
            }
            lua::Stmt::FunctionCall(c) => Stmt::Do(self.chain(c.prefix(), c.suffixes())?),
            lua::Stmt::If(i) => {
                let mut arms = vec![(self.whole(i.condition())?, self.block(i.block())?)];
                for e in i.else_if().into_iter().flatten() {
                    arms.push((self.whole(e.condition())?, self.block(e.block())?));
                }
                Stmt::If(arms, i.else_block().map(|b| self.block(b)).transpose()?)
            }
            lua::Stmt::NumericFor(f) if f.step().is_none() => {
                let name = ident(f.index_variable())?;
                let (var, from, to) = (locals(vec![name]), self.whole(f.start())?, self.whole(f.end())?);
                let unroll = f.do_token().trailing_trivia().find_map(|t| match t.token_type() {
                    TokenType::SingleLineComment { comment } => comment.trim().strip_prefix("@unroll ")?.trim().parse().ok(),
                    _ => None,
                });
                self.scopes.push((var, vec![name]));
                let body = self.block(f.block())?;
                self.scopes.pop();
                Stmt::For(For { var, from, to, unroll, body })
            }
            other => bail!("unsupported: `{}`", other.to_string().trim()),
        })
    }

    /// An expression a statement reads whole.
    fn whole<A: Arithmetic>(&mut self, e: &lua::Expression) -> Result<Expr<A>> {
        let e = self.expr(e, "")?;
        refuse_absent(&e)?;
        Ok(e)
    }

    /// `name`: where it is stored, for a function's `FN_NAMES` name (`player
    /// = { init = function .. }` is `player.init`).
    fn expr<A: Arithmetic>(&mut self, e: &lua::Expression, name: &str) -> Result<Expr<A>> {
        let text = e.to_string();
        let (op, args) = match e {
            lua::Expression::Parentheses { expression, .. } => return self.expr(expression, name),
            lua::Expression::Var(v) => return self.var(v),
            lua::Expression::FunctionCall(c) => return self.chain(c.prefix(), c.suffixes()),
            lua::Expression::Function((_, body)) => return self.function(body, name),
            lua::Expression::Number(t) | lua::Expression::String(t) | lua::Expression::Symbol(t) => {
                let op = match t.token_type() {
                    TokenType::Number { text } => Op::Num(A::parse_literal(text)?),
                    TokenType::StringLiteral { literal, multi_line, .. } => {
                        ensure!(!literal.contains('\\') && multi_line.is_none(), "unsupported: `{t}` (a string's escape sequences and long brackets are not decoded)");
                        Op::Str(literal.as_str().into())
                    }
                    TokenType::Symbol { symbol: Symbol::True } => Op::Bool(true),
                    TokenType::Symbol { symbol: Symbol::False } => Op::Bool(false),
                    TokenType::Symbol { symbol: Symbol::Nil } => Op::Nil,
                    other => bail!("unsupported literal {other:?}"),
                };
                (op, vec![])
            }
            lua::Expression::UnaryOperator { unop, expression } => {
                let op = match unop {
                    lua::UnOp::Minus(_) => Op::Neg,
                    lua::UnOp::Hash(_) => Op::Len,
                    lua::UnOp::Not(_) => Op::Not,
                    other => bail!("unsupported operator `{other}`"),
                };
                (op, vec![self.expr(expression, "")?])
            }
            lua::Expression::BinaryOperator { lhs, binop, rhs } => {
                let args = vec![self.expr(lhs, "")?, self.expr(rhs, "")?];
                let op = match binop {
                    lua::BinOp::And(_) => Op::And,
                    lua::BinOp::Or(_) => Op::Or,
                    lua::BinOp::Plus(_) => Op::Arith(Arith::Add),
                    lua::BinOp::Minus(_) => Op::Arith(Arith::Sub),
                    lua::BinOp::Star(_) => Op::Arith(Arith::Mul),
                    lua::BinOp::Slash(_) => Op::Arith(Arith::Div),
                    lua::BinOp::Percent(_) => Op::Arith(Arith::Rem),
                    lua::BinOp::LessThan(_) => Op::Cmp(Cmp::Lt),
                    lua::BinOp::LessThanEqual(_) => Op::Cmp(Cmp::Le),
                    lua::BinOp::GreaterThan(_) => Op::Cmp(Cmp::Gt),
                    lua::BinOp::GreaterThanEqual(_) => Op::Cmp(Cmp::Ge),
                    lua::BinOp::TwoEqual(_) => Op::Cmp(Cmp::Eq),
                    lua::BinOp::TildeEqual(_) => return node(Op::Not, vec![node(Op::Cmp(Cmp::Eq), args, &text)?], &text),
                    other => bail!("unsupported operator `{other}`"),
                };
                (op, args)
            }
            lua::Expression::TableConstructor(t) => {
                let (mut keys, mut args) = (Vec::new(), Vec::new());
                for field in t.fields() {
                    let (key, value) = match field {
                        lua::Field::NameKey { key, value, .. } => (Some(ident(key)?), value),
                        lua::Field::NoKey(value) => (None, value),
                        other => bail!("unsupported field `{other}`"),
                    };
                    args.push(self.expr(value, &key.map_or(name.to_string(), |k| format!("{name}.{k}")))?);
                    keys.push(key);
                }
                (Op::Table(keys), args)
            }
            other => bail!("unsupported: `{other}`"),
        };
        node(op, args, &text)
    }

    fn var<A: Arithmetic>(&mut self, v: &lua::Var) -> Result<Expr<A>> {
        match v {
            lua::Var::Name(t) => self.name(t),
            lua::Var::Expression(e) => self.chain(e.prefix(), e.suffixes()),
            other => bail!("unsupported: `{other}`"),
        }
    }

    fn name<A: Arithmetic>(&mut self, t: &TokenReference) -> Result<Expr<A>> {
        let name = ident(t)?;
        node(Op::Var(self.resolve(name)), vec![], name.text())
    }

    /// What `name` names here. A local of a scope outside a function around
    /// here is that function's capture.
    fn resolve(&mut self, name: Name) -> Var {
        let Some(at) = self.scopes.iter().rposition(|(_, declared)| declared.contains(&name)) else { return Var::Global(name) };
        let slot = slot(self.scopes[at].0, name);
        let seen_below = |scope: usize| Local { hops: scope - 1 - at, slot, name };
        for (first, captures) in self.functions.iter_mut().filter(|f| at < f.0) {
            if !captures.contains(&seen_below(*first)) {
                captures.push(seen_below(*first));
            }
        }
        Var::Local(seen_below(self.scopes.len()))
    }

    /// `a.b[c](d)`: a prefix and its suffixes.
    fn chain<'l, A: Arithmetic>(&mut self, prefix: &lua::Prefix, suffixes: impl Iterator<Item = &'l lua::Suffix>) -> Result<Expr<A>> {
        let mut e = match prefix {
            lua::Prefix::Name(t) => self.name(t)?,
            lua::Prefix::Expression(e) => self.expr(e, "")?,
            other => bail!("unsupported: `{other}`"),
        };
        for suffix in suffixes {
            let text = format!("{}{suffix}", e.text);
            let mut args = vec![e];
            let op = match suffix {
                lua::Suffix::Index(lua::Index::Dot { name, .. }) => Op::Field(ident(name)?),
                lua::Suffix::Index(lua::Index::Brackets { expression, .. }) => {
                    args.push(self.expr(expression, "")?);
                    Op::Index
                }
                lua::Suffix::Call(lua::Call::AnonymousCall(lua::FunctionArgs::Parentheses { arguments, .. })) => {
                    for a in arguments {
                        args.push(self.expr(a, "")?);
                    }
                    Op::Call(self.split(&args))
                }
                other => bail!("unsupported: `{other}`"),
            };
            e = node(op, args, &text)?;
        }
        Ok(e)
    }

    /// The `Split` a call on `args` is, if it is spelled as one.
    fn split<A>(&mut self, args: &[Expr<A>]) -> Option<Split> {
        let [Expr { op: Op::Var(Var::Global(f)), .. }, Expr { op: Op::Field(axis), args: rem, .. }] = args else { return None };
        let [Expr { op: Op::Field(field), args: obj, .. }] = &rem[..] else { return None };
        let [Expr { op: Op::Var(obj), .. }] = obj[..] else { return None };
        let axis = AXES.iter().position(|a| *a == axis.text())?;
        (f.text().starts_with("__split_by_") && field.text() == REM).then(|| Split { obj, axis, step: self.resolve(Name::of(MOVE_STEP[axis])) })
    }

    fn function<A: Arithmetic>(&mut self, f: &lua::FunctionBody, name: &str) -> Result<Expr<A>> {
        let params = f.parameters().iter().map(|p| if let lua::Parameter::Name(t) = p { ident(t) } else { bail!("unsupported parameter `{p}`") });
        let params = params.collect::<Result<Vec<Name>>>()?;
        let (env, locals) = (self.scopes.last().map_or(&[][..], |s| s.0), locals(params.clone()));
        self.functions.push((self.scopes.len(), Vec::new()));
        self.scopes.push((locals, params.clone()));
        let block = self.block(f.block())?;
        self.scopes.pop();
        let (_, captures) = self.functions.pop().expect("pushed above");
        let params = params.iter().map(|p| slot(locals, *p)).collect();
        node(Op::Function(Box::leak(Box::new(Body { locals, params, block, fn_id: fn_id_of(name), env, captures }))), vec![], name)
    }
}

fn node<A>(op: Op<A>, args: Vec<Expr<A>>, text: &str) -> Result<Expr<A>> {
    // Arithmetic and an ordering comparison raise on nil.
    if !matches!(op, Op::Arith(_) | Op::Cmp(Cmp::Lt | Cmp::Le | Cmp::Gt | Cmp::Ge)) {
        args.iter().try_for_each(refuse_absent)?;
    }
    let straight = !matches!(op, Op::Call(_) | Op::And | Op::Or) && args.iter().all(|a| a.straight);
    Ok(Expr { op, args, straight, text: text.trim().to_string() })
}

/// Refuse an expression that could tell an ABSENT-AS-ZERO field's missing
/// value (nil) from the 0 every frame writes there: every such `.field` must
/// be an assignment's target or an operand of what raises on nil (`node`). A
/// bracketed `t["field"]` is refused while running (`Interp::index_key`).
fn refuse_absent<A>(e: &Expr<A>) -> Result<()> {
    if let Op::Field(f) = e.op {
        let absent = celeste_engine::widening::absent_as_zero().any(|(_, a)| a == f.text());
        ensure!(!absent, "`{}`: `.{f}` is absent-as-zero (`Stored::AbsentAsZero`), and this use could tell nil from 0 (not an assignment target, arithmetic or an ordering comparison)", e.text);
    }
    Ok(())
}

/// The engine's index for function `name` (`FN_NAMES` spells `base_N`): a
/// unique BASE (`anonymous` is not).
fn fn_id_of(name: &str) -> Option<u32> {
    let mut named = celeste_names::FN_NAMES.iter().enumerate().filter(|(_, f)| match f.rsplit_once('_') {
        Some((base, n)) if n.chars().all(|c| c.is_ascii_digit()) => base == name,
        _ => **f == name,
    });
    let (i, _) = named.next()?;
    named.next().is_none().then_some(i as u32)
}

fn locals(mut names: Vec<Name>) -> Locals {
    names.sort_by_key(|n| n.text());
    names.dedup();
    names.leak()
}

fn slot(locals: Locals, name: Name) -> usize {
    locals.iter().position(|n| *n == name).expect("a scope's locals are all it declares")
}

fn ident(t: &TokenReference) -> Result<Name> {
    match t.token_type() {
        TokenType::Identifier { identifier } => Ok(Name::of(identifier)),
        other => bail!("expected an identifier, got {other:?}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use celeste_core::arith::Fixed;

    /// An absent-as-zero field (`delay`) is read only where nil would raise.
    #[test]
    fn an_absent_field_is_read_only_where_nil_raises() {
        for src in ["o.delay = 3", "x = o.delay - 1", "if o.delay <= 0 and y then x = 1 end"] {
            assert!(parse::<Fixed>(src).is_ok(), "{src}");
        }
        for src in ["x = o.delay", "o.x = o.delay", "x = o.delay == 0", "x = o.delay.y", "f(o.delay)", "if o.delay then x = 1 end", "return o.delay"] {
            let e = parse::<Fixed>(src).err().unwrap_or_else(|| panic!("{src}: refused")).to_string();
            assert!(e.contains("absent-as-zero"), "{src}: {e}");
        }
    }

    /// A string is its source's characters: an escape sequence or a long
    /// bracket (which skips a first newline), undecoded, is refused.
    #[test]
    fn a_string_to_decode_is_refused() {
        assert!(parse::<Fixed>("x = \"a b\" y = 'c'").is_ok());
        for src in [r#"x = "a\nb""#, r"x = 'a\'b'", r#"x = "\\""#, "x = [[a]]", "x = [=[\na]=]"] {
            let e = parse::<Fixed>(src).err().unwrap_or_else(|| panic!("{src}: refused")).to_string();
            assert!(e.contains("not decoded"), "{src}: {e}");
        }
    }

    /// A function captures the locals it reads of the scopes around it: those
    /// declared by then (`z` is a global yet), no field, no local of its own.
    #[test]
    fn a_function_captures_the_locals_around_it() {
        let block = parse::<Fixed>("local o = {} local y = 1 f = function(a) local b = y return o.a + a + b + z.o end local z = 2").expect("parse");
        let Stmt::Do(Expr { op: Op::Set(Var::Global(_)), args, .. }) = &block.stmts[2] else { panic!("`f` is a global") };
        let Op::Function(body) = args[0].op else { panic!("`f` is a function") };
        assert_eq!(body.captures.iter().map(|c| (c.name.text(), c.hops, body.env[c.slot].text())).collect::<Vec<_>>(), [("y", 0, "y"), ("o", 0, "o")]);
    }
}
