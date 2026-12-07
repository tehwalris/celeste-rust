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
            Col::V(vs) if vs.iter().all(|v| matches!(v, AV::Ival(..))) => ColRepr::Ival,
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

/// The names the engine reads itself (`shape::Anchors`), as their ids.
pub struct Names {
    pub objects: u32,
    pub player: u32,
    pub player_spawn: u32,
    pub room: u32,
    pub type_: u32,
    pub x: u32,
    pub y: u32,
}

pub fn names() -> &'static Names {
    static N: std::sync::OnceLock<Names> = std::sync::OnceLock::new();
    N.get_or_init(|| {
        let (g, f) = (celeste_names::global, celeste_names::field);
        Names { objects: g("objects"), player: g("player"), player_spawn: g("player_spawn"), room: g("room"), type_: f("type"), x: f("x"), y: f("y") }
    })
}

#[derive(Clone)]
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
    pub fn new(width: usize, shape: Arc<Shape>, cols: Vec<Col<N>>, strings: Arc<[String]>, room: &'static Room) -> Rt2<N> {
        assert_eq!(cols.len(), shape.cells().len(), "a block's columns are its shape's cells");
        Rt2 { width, shape, cols, strings, room, row_keys: Vec::new() }
    }

    #[inline]
    pub fn cells(&self) -> &[Cell] {
        self.shape.cells()
    }

    #[inline]
    pub fn shape_hash(&self) -> u64 {
        self.shape.hash()
    }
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
        let Some(table) = self.global_target(type_global) else { return Vec::new() };
        let of_type = |o: &u32| self.obj_field_cell(*o, names().type_).and_then(|c| self.target(c)) == Some(table);
        self.objects().filter(of_type).collect()
    }

    /// The objects in `objects`, in order.
    pub fn objects(&self) -> impl Iterator<Item = u32> + '_ {
        let items = match self.global_target(names().objects).map(|t| &self.cells()[t as usize]) {
            Some(Cell::Arr(items)) => &items[..],
            _ => &[],
        };
        items.iter().filter_map(|&i| self.target(i))
    }

    /// The cell of a slot: `fields` below the object `base`, else from the
    /// globals.
    pub(crate) fn slot_cell(&self, base: Option<u32>, fields: &[u32]) -> Option<u32> {
        let (first, rest) = fields.split_first()?;
        let mut cell = match base {
            Some(obj) => self.obj_field_cell(obj, *first)?,
            None => Some(self.shape.globals()[*first as usize]).filter(|c| *c != NONE)?,
        };
        for f in rest {
            cell = self.obj_field_cell(self.target(cell)?, *f)?;
        }
        Some(cell)
    }

    /// `slot_cell` by name.
    pub fn slot(&self, base: Option<u32>, fields: &[&str]) -> Option<u32> {
        let id = |(i, n): (usize, &&str)| if i == 0 && base.is_none() { celeste_names::global_id(n) } else { celeste_names::field_id(n) };
        self.slot_cell(base, &fields.iter().enumerate().map(id).collect::<Option<Vec<u32>>>()?)
    }

    /// Cell `c`'s name from the globals (`objects[0].spd.x`), for messages.
    pub fn name_of(&self, c: u32) -> String {
        if let Some(g) = self.shape.globals().iter().position(|g| *g == c) {
            return celeste_names::GLOBAL_NAMES[g].to_string();
        }
        let key = |(up, cell): (usize, &Cell)| match cell {
            Cell::Obj(fields) => fields.iter().find(|f| f.1 == c).map(|f| format!(".{}", celeste_names::FIELD_NAMES[f.0 as usize])),
            Cell::Arr(items) => items.iter().position(|i| *i == c).map(|i| format!("[{i}]")),
            _ => (self.target(up as u32) == Some(c) && up as u32 != c).then(String::new),
        }
        .map(|key| self.name_of(up as u32) + &key);
        self.cells().iter().enumerate().find_map(key).unwrap_or_else(|| format!("cell {c}"))
    }

    /// The `x`/`y` cells of the table at `obj`'s field `f` (`rem`, `spd`).
    pub fn xy_cells(&self, obj: u32, f: u32) -> Option<(u32, u32)> {
        let sub = self.target(self.obj_field_cell(obj, f)?)?;
        Some((self.obj_field_cell(sub, names().x)?, self.obj_field_cell(sub, names().y)?))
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
}
