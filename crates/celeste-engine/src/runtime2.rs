//! The columnar block, the kernels' input and output: structure shared by
//! every lane (one interned `shape::Shape`), values in per-lane columns. Row
//! keys are the storage's (`exact::KeySpace`).

use std::sync::Arc;

use celeste_core::arith::Arithmetic;
use celeste_core::room::Room;
use serde::{Deserialize, Serialize};

use crate::shape::{Cell, Shape};

/// The hash mixer: slot functions and fingerprints only (a state's
/// identity is its exact key, `exact`).
#[inline]
pub fn mix64(mut x: u64) -> u64 {
    x = (x ^ (x >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    x ^ (x >> 31)
}

/// The whole pixels of a position coordinate (raw 16.16): the bits the
/// CELL holds (`flr` of the low end), so the key takes the rest only
/// (`exact::Code::of_pos`).
pub const POS_WHOLE: u32 = 0xffff_0000;

/// One lane's abstract value, its numbers of type `N` (the arithmetic's).
/// `Copy`, 12 bytes + tag in 16.16.
#[derive(Clone, Copy, PartialEq, Debug, Serialize, Deserialize)]
pub enum AV<N> {
    Num(N),
    Ival(N, N),
    Bool(bool),
    UBool,
    /// An UNKNOWN number (a fully widened field); no kernel reads it.
    UNum,
    Str(u32),
    Nil,
    Ptr(u32),
}

/// A column: one value per lane, or one value for every lane (`U`, which
/// costs nothing per lane).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum Col<N> {
    U(AV<N>),
    V(Vec<AV<N>>),
    /// An all-Num column stored raw: 4 B/lane, branchless op loops.
    N(Vec<N>),
    /// An all-interval column stored raw: (low, high) pairs, 8 B/lane.
    I(Vec<(N, N)>),
}

impl<N: Copy + PartialEq> Col<N> {
    #[inline]
    pub fn at(&self, lane: usize) -> AV<N> {
        match self {
            Col::U(a) => *a,
            Col::V(v) => v[lane],
            Col::N(v) => AV::Num(v[lane]),
            Col::I(v) => AV::Ival(v[lane].0, v[lane].1),
        }
    }

    /// The one number every lane of a `width`-lane column holds, if any.
    pub fn uniform_num(&self, width: usize) -> Option<N> {
        let AV::Num(n) = self.at(0) else { return None };
        (0..width).all(|lane| self.at(lane) == AV::Num(n)).then_some(n)
    }
}

/// How a column holds its rows' values, in a block of no rows (a
/// `Template`): one value in every row, or per row a number, an interval,
/// a boolean (known or not), any value.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
pub enum ColRepr<N> {
    Uniform(AV<N>),
    Num,
    Ival,
    Bool,
    Other,
}

impl<N: Arithmetic> ColRepr<N> {
    /// A column's representation: uniform, numbers, intervals, or per row
    /// any values (`V`).
    pub fn of(col: &Col<N>) -> ColRepr<N> {
        match col {
            Col::U(v) => ColRepr::Uniform(*v),
            Col::N(_) => ColRepr::Num,
            Col::I(_) => ColRepr::Ival,
            Col::V(_) => ColRepr::Other,
        }
    }

    /// The column of a template's row of value `v`: a number, an interval
    /// or a boolean per row, any other value uniform.
    pub fn of_value(v: AV<N>) -> ColRepr<N> {
        match v {
            AV::Num(_) => ColRepr::Num,
            AV::Ival(..) => ColRepr::Ival,
            AV::Bool(_) | AV::UBool => ColRepr::Bool,
            v => ColRepr::Uniform(v),
        }
    }

    /// As the decode builds a value column from codes (the code merges
    /// `Num(n)` and `Ival(n, n)`): numbers, intervals, or any value.
    pub fn decoded(self) -> ColRepr<N> {
        match self {
            ColRepr::Num | ColRepr::Uniform(AV::Num(_)) => ColRepr::Num,
            ColRepr::Ival | ColRepr::Uniform(AV::Ival(..)) => ColRepr::Ival,
            _ => ColRepr::Other,
        }
    }

    /// The per-row kind the column's rows have, or a uniform value could
    /// (`None`: neither a number, an interval nor a boolean).
    fn kind(self) -> Option<ColRepr<N>> {
        match self {
            ColRepr::Num | ColRepr::Uniform(AV::Num(_)) => Some(ColRepr::Num),
            ColRepr::Ival | ColRepr::Uniform(AV::Ival(..)) => Some(ColRepr::Ival),
            ColRepr::Bool | ColRepr::Uniform(AV::Bool(_)) | ColRepr::Uniform(AV::UBool) => Some(ColRepr::Bool),
            _ => None,
        }
    }

    /// One column for the rows of both: the same uniform value, else their
    /// kind (a number and an interval: an interval); `None` where they
    /// cannot share a typed column.
    pub fn join(self, other: ColRepr<N>) -> Option<ColRepr<N>> {
        if let (ColRepr::Uniform(x), ColRepr::Uniform(y)) = (self, other) {
            if x == y {
                return Some(self);
            }
        }
        match (self.kind()?, other.kind()?) {
            (a, b) if a == b => Some(a),
            (ColRepr::Num, ColRepr::Ival) | (ColRepr::Ival, ColRepr::Num) => Some(ColRepr::Ival),
            _ => None,
        }
    }

    /// An empty column of the representation.
    pub fn empty(self) -> Col<N> {
        match self {
            ColRepr::Uniform(v) => Col::U(v),
            ColRepr::Num => Col::N(Vec::new()),
            ColRepr::Ival => Col::I(Vec::new()),
            ColRepr::Bool | ColRepr::Other => Col::V(Vec::new()),
        }
    }
}

/// A TEMPLATE: a block of no rows - its shape, strings and room, and per
/// cell how its rows hold their values (`ColRepr`; a non-value cell's
/// uniform). A kernel outcome's rows, a reference row's, a stored shape's.
#[derive(Clone)]
pub struct Template<N> {
    pub shape: Arc<Shape>,
    pub strings: Arc<[String]>,
    pub room: &'static Room,
    pub cols: Box<[ColRepr<N>]>,
}

impl<N: Arithmetic> Template<N> {
    /// The template of block `b` (its columns as they are: `ColRepr::of`).
    pub fn of_block(b: &Rt2<N>) -> Template<N> {
        Template { shape: b.shape.clone(), strings: b.strings.clone(), room: b.room, cols: b.cols.iter().map(ColRepr::of).collect() }
    }

    /// The template of one-row block `row`'s rows: by its values
    /// (`ColRepr::of_value`), the static strings.
    pub fn of_row(row: &Rt2<N>) -> Template<N> {
        Template { shape: row.shape.clone(), strings: static_strings(), room: row.room, cols: row.cols.iter().map(|c| ColRepr::of_value(c.at(0))).collect() }
    }

    #[inline]
    pub fn shape_hash(&self) -> u64 {
        self.shape.hash()
    }

    /// As a block of no rows (`ColRepr::empty`).
    pub fn empty(&self) -> Rt2<N> {
        Rt2::new(0, self.shape.clone(), self.cols.iter().map(|c| c.empty()).collect(), self.strings.clone(), self.room)
    }
}

/// The names the engine reads itself, as their ids (`celeste_names`): the
/// anchors' (`shape::Anchors`: the position object, the player, else the
/// player spawn, in `objects` by its `type`; the `room`) and their fields.
/// The game's other names are its caller's.
pub struct Names {
    pub objects: u32,
    pub player: u32,
    pub player_spawn: u32,
    pub room: u32,
    pub type_: u32,
    pub x: u32,
    pub y: u32,
}

/// The engine's `Names`, resolved once.
pub fn names() -> &'static Names {
    static N: std::sync::OnceLock<Names> = std::sync::OnceLock::new();
    N.get_or_init(|| {
        let (g, f) = (celeste_names::global, celeste_names::field);
        Names { objects: g("objects"), player: g("player"), player_spawn: g("player_spawn"), room: g("room"), type_: f("type"), x: f("x"), y: f("y") }
    })
}

pub struct Rt2<N> {
    pub width: usize,
    /// The structure every lane shares (its hash the block's shape key).
    pub shape: Arc<Shape>,
    /// Per-cell value columns, parallel to the shape's cells (a non-value
    /// cell's uniform and unread).
    pub cols: Vec<Col<N>>,
    /// The strings a `Str` value names: `celeste_names::STRINGS`, then the
    /// block's own.
    pub strings: Arc<[String]>,
    /// The search's start room (the kernels read its tiles; a row's cell
    /// is relative to it).
    pub room: &'static Room,
    /// A stored piece's per-lane EXACT keys (its tree's `exact::KeySpace`);
    /// empty elsewhere (a boundary clears them).
    pub row_keys: Vec<(u64, u64)>,
}

pub const NONE: u32 = u32::MAX;

/// `vs` as a column: `N` or `I` where every lane is a number or an interval.
pub(crate) fn col_of<N: Copy>(vs: Vec<AV<N>>) -> Col<N> {
    let nums: Option<Vec<N>> = vs.iter().map(|v| if let AV::Num(n) = v { Some(*n) } else { None }).collect();
    let ivals = || -> Option<Vec<(N, N)>> { vs.iter().map(|v| if let AV::Ival(a, b) = v { Some((*a, *b)) } else { None }).collect() };
    match nums {
        Some(v) => Col::N(v),
        None => ivals().map_or_else(|| Col::V(vs.clone()), Col::I),
    }
}

/// A column whose lanes all agree becomes `Col::U`. Kernel binding requires
/// `Col::U` for uniform inputs, so every producer must apply it.
pub fn collapse_uniform<N: Copy + PartialEq>(c: Col<N>) -> Col<N> {
    let lanes = match &c {
        Col::U(_) => return c,
        Col::N(v) => v.len(),
        Col::I(v) => v.len(),
        Col::V(v) => v.len(),
    };
    if lanes > 0 && (1..lanes).all(|l| c.at(l) == c.at(0)) {
        Col::U(c.at(0))
    } else {
        c
    }
}

/// The static strings (`celeste_names::STRINGS`), shared.
pub fn static_strings() -> Arc<[String]> {
    static S: std::sync::OnceLock<Arc<[String]>> = std::sync::OnceLock::new();
    S.get_or_init(|| celeste_names::STRINGS.iter().map(|s| s.to_string()).collect()).clone()
}

impl<N: Arithmetic> Rt2<N> {
    /// A block of `shape` with `cols`, no row keys.
    pub fn new(width: usize, shape: Arc<Shape>, cols: Vec<Col<N>>, strings: Arc<[String]>, room: &'static Room) -> Rt2<N> {
        debug_assert_eq!(cols.len(), shape.cells().len(), "a block's columns are its shape's cells");
        Rt2 { width, shape, cols, strings, room, row_keys: Vec::new() }
    }

    /// The block of `cells`, `cols` and `globals` in any numbering, made
    /// CANONICAL (`canonical_ids`) and its shape interned (its pointers the
    /// shape's: `Shape::points_as`); and each given cell's canonical id
    /// (`NONE`: unreachable, dropped).
    pub fn canonical_of(width: usize, cells: Vec<Cell>, cols: Vec<Col<N>>, globals: Vec<u32>, strings: Arc<[String]>, room: &'static Room) -> (Rt2<N>, Vec<u32>) {
        let (cells, cols, globals, new_id) = canonical_ids(cells, &cols, &globals);
        let shape = Shape::intern(cells, globals);
        shape.points_as(cols.iter().map(|c| if let Col::U(AV::Ptr(t)) = c { *t } else { NONE }));
        (Rt2::new(width, shape, cols, strings, room), new_id)
    }

    /// The shape's cells.
    #[inline]
    pub fn cells(&self) -> &[Cell] {
        self.shape.cells()
    }

    /// The shape's key, its hash.
    #[inline]
    pub fn shape_hash(&self) -> u64 {
        self.shape.hash()
    }
}

/// CANONICAL ORDER: every cell renumbered by breadth-first discovery from the
/// globals (an object's fields by name, whatever order they were made in) and
/// the unreachable dropped, every pointer remapped - so isomorphic heaps are
/// identical; a value column typed (`col_of`) and collapsed where uniform, a
/// non-value cell's column `Nil`. Last, each old cell's new id (`NONE`:
/// dropped).
fn canonical_ids<N: Arithmetic>(mut cells: Vec<Cell>, cols: &[Col<N>], globals: &[u32]) -> (Vec<Cell>, Vec<Col<N>>, Vec<u32>, Vec<u32>) {
    for c in &mut cells {
        if let Cell::Obj(fields) = c {
            fields.sort_by_key(|f| celeste_names::FIELD_NAMES[f.0 as usize]);
        }
    }
    fn visit(t: u32, order: &mut Vec<u32>, new_id: &mut [u32]) {
        if new_id[t as usize] == NONE {
            new_id[t as usize] = order.len() as u32;
            order.push(t);
        }
    }
    // The live cells in discovery order, the queue of the search too.
    let mut order: Vec<u32> = Vec::new();
    let mut new_id = vec![NONE; cells.len()];
    for &cell in globals.iter().filter(|&&c| c != NONE) {
        visit(cell, &mut order, &mut new_id);
    }
    let mut next = 0;
    while next < order.len() {
        let c = order[next] as usize;
        next += 1;
        let mut visit = |t: u32| visit(t, &mut order, &mut new_id);
        match &cells[c] {
            Cell::Val => match &cols[c] {
                Col::U(AV::Ptr(t)) => visit(*t),
                Col::V(vs) => vs.iter().for_each(|v| if let AV::Ptr(t) = v { visit(*t) }),
                Col::U(_) | Col::N(_) | Col::I(_) => {}
            },
            Cell::Obj(fields) => fields.iter().for_each(|f| visit(f.1)),
            Cell::Arr(ts) | Cell::Clo { caps: ts, .. } => ts.iter().for_each(|&t| visit(t)),
            Cell::Unk | Cell::Bi(_) => {}
        }
    }
    let id = |t: u32| new_id[t as usize];
    let value = |v: AV<N>| if let AV::Ptr(t) = v { AV::Ptr(id(t)) } else { v };
    let new_cells = order
        .iter()
        .map(|&old| match &cells[old as usize] {
            Cell::Obj(fields) => Cell::Obj(fields.iter().map(|&(k, t)| (k, id(t))).collect()),
            Cell::Arr(items) => Cell::Arr(items.iter().map(|&t| id(t)).collect()),
            Cell::Clo { f, caps } => Cell::Clo { f: *f, caps: caps.iter().map(|&t| id(t)).collect() },
            c => c.clone(),
        })
        .collect();
    let new_cols = order
        .iter()
        .map(|&old| match (&cells[old as usize], &cols[old as usize]) {
            (Cell::Val, Col::U(v)) => Col::U(value(*v)),
            (Cell::Val, Col::V(vs)) => collapse_uniform(col_of(vs.iter().map(|v| value(*v)).collect())),
            (Cell::Val, col) => collapse_uniform(col.clone()),
            _ => Col::U(AV::Nil),
        })
        .collect();
    let new_globals = globals.iter().map(|&g| if g == NONE { NONE } else { id(g) }).collect();
    (new_cells, new_cols, new_globals, new_id)
}

impl<N: Arithmetic> Rt2<N> {
    /// What slot `cell` holds: the cell a pointer value points at, or the
    /// slot's own cell (a builtin); `None`: no such value.
    fn target(&self, cell: u32) -> Option<u32> {
        match (&self.cells()[cell as usize], &self.cols[cell as usize]) {
            (Cell::Val, Col::U(AV::Ptr(t))) => Some(*t),
            (Cell::Val, _) => None,
            _ => Some(cell),
        }
    }

    /// The cell a table-valued global points at, if any.
    pub fn global_target(&self, g: u32) -> Option<u32> {
        Some(self.shape.globals()[g as usize]).filter(|&c| c != NONE).and_then(|c| self.target(c))
    }

    /// The cell holding field `f` of object `obj`, if the object has it.
    pub fn obj_field_cell(&self, obj: u32, f: u32) -> Option<u32> {
        match &self.cells()[obj as usize] {
            Cell::Obj(fields) => fields.iter().find(|(k, _)| *k == f).map(|(_, c)| *c),
            _ => None,
        }
    }

    /// The player INSTANCES in `objects` (the global `player` is the type
    /// table).
    pub fn player_objects(&self) -> Vec<u32> {
        self.objects_of_type(names().player)
    }

    /// Instances in `objects` whose `type` is global `type_global`'s table.
    pub fn objects_of_type(&self, type_global: u32) -> Vec<u32> {
        let (Some(arr), Some(table)) = (self.global_target(names().objects), self.global_target(type_global)) else { return Vec::new() };
        let Cell::Arr(items) = &self.cells()[arr as usize] else { return Vec::new() };
        let of_type = |o: &u32| self.obj_field_cell(*o, names().type_).and_then(|c| self.target(c)) == Some(table);
        items.iter().filter_map(|&i| self.target(i)).filter(of_type).collect()
    }

    /// The `x`/`y` cells of the table at `obj`'s field `f` (`rem`, `spd`).
    pub fn xy_cells(&self, obj: u32, f: u32) -> Option<(u32, u32)> {
        let sub = self.target(self.obj_field_cell(obj, f)?)?;
        Some((self.obj_field_cell(sub, names().x)?, self.obj_field_cell(sub, names().y)?))
    }

    /// The block as it is, CANONICAL (`canonical_ids`; no widening), its row
    /// keys cleared: what a key space keys (`exact::KeySpace::row_keys`,
    /// `exact::exact_rows`).
    pub fn canonical(&mut self) {
        let (cells, cols, globals, _) = canonical_ids(self.cells().to_vec(), &self.cols, self.shape.globals());
        self.shape = Shape::intern(cells, globals);
        self.cols = cols;
        self.row_keys.clear();
    }

    /// `canonical`, by value.
    pub fn canonicalized(mut self) -> Self {
        self.canonical();
        self
    }

    /// Keep only the given lanes (ascending) in every column and row key.
    pub fn retain_lanes(&mut self, keep: &[u32]) {
        fn pick<T: Copy>(vs: &mut Vec<T>, keep: &[u32]) {
            *vs = keep.iter().map(|&i| vs[i as usize]).collect();
        }
        for col in self.cols.iter_mut() {
            match col {
                Col::U(_) => {}
                Col::V(vs) => pick(vs, keep),
                Col::N(vs) => pick(vs, keep),
                Col::I(vs) => pick(vs, keep),
            }
        }
        if !self.row_keys.is_empty() {
            pick(&mut self.row_keys, keep);
        }
        self.width = keep.len();
    }

    /// A clone (its shape, strings and room shared).
    pub fn clone_block(&self) -> Rt2<N> {
        Rt2 { width: self.width, shape: self.shape.clone(), cols: self.cols.clone(), strings: self.strings.clone(), room: self.room, row_keys: self.row_keys.clone() }
    }

    /// The BOUNDARY: level-0 widenings (`level`'s: an exact bob stays) and the
    /// canonical form.
    pub fn boundary_canonicalize(&mut self, level: crate::widening::Level) {
        self.widen_to(crate::widening::Level { bob_exact: level.bob_exact, ..crate::widening::Level::EXACT });
        self.canonical();
    }
}
