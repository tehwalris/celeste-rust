//! A block as the walk sees it: which of its cells are STATE (`state_cells`,
//! what a trace symbolizes: so two states of one shape trace identically),
//! and its shape's representative (`blank`).
//!
//! FROZEN (program constants, not symbolized): `types` and the prototypes it
//! holds (a symbolic `type.tile` would make `load_room` try every type for
//! every tile), `room`, and the button indices. The rule is "no frame writes
//! it", not "set at toplevel" (`freeze`, `has_key` are state). Over-freezing
//! would miss a shape, hence a kernel: a loud fatal coverage gap, the safe
//! direction.

use std::sync::LazyLock;

use anyhow::{bail, Result};
use celeste_core::arith::Arithmetic;
use celeste_engine::runtime2::{Col, Rt2, AV, NONE};
use celeste_engine::shape::Cell;
use celeste_names::GLOBAL_NAMES;

/// The globals that are program constants, with everything below them
/// (`btn(k)` asserts its argument is one of the six).
const FROZEN: [&str; 8] = ["types", super::game::ROOM, "k_left", "k_right", "k_up", "k_down", "k_jump", "k_dash"];

/// The globals by name, the frozen ones told.
static BY_NAME: LazyLock<Vec<(usize, bool)>> = LazyLock::new(|| {
    let mut by_name: Vec<(usize, bool)> = GLOBAL_NAMES.iter().enumerate().map(|(g, n)| (g, FROZEN.contains(n))).collect();
    by_name.sort_by_key(|g| GLOBAL_NAMES[g.0]);
    by_name
});

/// A DEPTH-FIRST walk of a block's numbers and booleans by name: the order a
/// trace numbers its inputs and outputs in (its kernel's text follows it). A
/// table is walked where it is first met (cycles and aliases are real: the
/// `type` tables).
struct Scalars<'b, N> {
    b: &'b Rt2<N>,
    met: Vec<bool>,
    out: Vec<u32>,
}

impl<N: Arithmetic> Scalars<'_, N> {
    fn walk(&mut self, c: u32) {
        match (&self.b.cells()[c as usize], &self.b.cols[c as usize]) {
            (Cell::Val, Col::U(AV::Ptr(t))) => self.walk(*t),
            (Cell::Val, Col::U(AV::Nil | AV::Str(_))) => {}
            (Cell::Val, _) => self.out.push(c),
            _ if std::mem::replace(&mut self.met[c as usize], true) => {}
            (Cell::Obj(fields), _) => fields.iter().for_each(|f| self.walk(f.1)),
            (Cell::Arr(items), _) => items.iter().for_each(|i| self.walk(*i)),
            _ => {}
        }
    }
}

fn walked<N: Arithmetic>(b: &Rt2<N>, walk: impl FnOnce(&mut Scalars<N>)) -> Vec<u32> {
    let mut s = Scalars { b, met: vec![false; b.cols.len()], out: Vec::new() };
    walk(&mut s);
    s.out
}

fn globals<'b, N: Arithmetic>(b: &'b Rt2<N>, pick: impl Fn(bool) -> bool + 'b) -> impl Iterator<Item = u32> + 'b {
    BY_NAME.iter().filter(move |g| pick(g.1)).map(|g| b.shape.globals()[g.0]).filter(|c| *c != NONE)
}

/// Every cell of `b` holding a number or a boolean, in a trace's order.
pub fn scalars<N: Arithmetic>(b: &Rt2<N>) -> Vec<u32> {
    walked(b, |s| globals(b, |_| true).for_each(|c| s.walk(c)))
}

/// Those that are STATE: a kernel's inputs, what the tracer symbolizes.
pub fn state_cells<N: Arithmetic>(b: &Rt2<N>) -> Vec<u32> {
    walked(b, |s| {
        globals(b, |frozen| frozen).for_each(|c| s.walk(c));
        s.out.clear();
        globals(b, |frozen| !frozen).for_each(|c| s.walk(c));
    })
}

/// Those below the object `obj`.
pub fn below<N: Arithmetic>(b: &Rt2<N>, obj: u32) -> Vec<u32> {
    walked(b, |s| s.walk(obj))
}

/// Is cell `c` a button's: dead at the boundary (every frame resets them
/// before reading)?
pub fn is_button<N: Arithmetic>(b: &Rt2<N>, c: u32) -> bool {
    b.cols[c as usize] == Col::U(AV::UBool)
}

/// The player's x and y, if `b` has one.
pub fn player_xy<N: Arithmetic>(b: &Rt2<N>) -> Result<Option<[u32; 2]>> {
    let Some(obj) = b.player_objects().first().copied() else { return Ok(None) };
    match super::game::AXES.map(|k| b.slot(Some(obj), &[k])) {
        [Some(x), Some(y)] => Ok(Some([x, y])),
        _ => bail!("a player has no x and y"),
    }
}

/// Erase `b`'s state, the cells `state` (about to be symbolized anyway).
pub fn blank<N: Arithmetic>(b: &mut Rt2<N>, state: &[u32]) {
    for &c in state {
        let blank = match &b.cols[c as usize] {
            Col::U(AV::UBool) => AV::UBool,
            Col::U(AV::Bool(_)) => AV::Bool(false),
            _ => AV::Num(N::from_i16(0)),
        };
        b.cols[c as usize] = Col::U(blank);
    }
}
