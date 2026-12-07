//! A block's rows by NAME, for the diagnostics that compare rows across
//! shapes and levels (shapes number their cells differently).

use celeste_core::arith::Arithmetic;
use crate::compiled::BoundaryIds;
use celeste_engine::runtime2::{Col, Rt2, AV};
use celeste_engine::shape::Cell;
use std::collections::{BTreeMap, HashMap};

/// A row's named value cells, each shown (`av_show`).
pub type Proj = BTreeMap<String, String>;

/// A value cell for a diagnostic: numbers as decimals, intervals as ranges.
pub(crate) fn av_show<N: Arithmetic>(v: AV<N>) -> String {
    match v {
        AV::Num(n) => format!("{}", n.to_f64()),
        AV::Ival(a, b) => format!("[{}, {}]", a.to_f64(), b.to_f64()),
        other => format!("{other:?}"),
    }
}

/// A block's value cells by NAME: the player's (`player.x`, `spd.x`,
/// `rem.y`, `dash_effect_time`), every object's as `type[i].field[.sub]`,
/// then the globals' (a table's entries as `name[i]`, 1-based as in Lua, or
/// `name.field`).
pub fn cell_names<N: Arithmetic>(rt2: &Rt2<N>, ids: &BoundaryIds) -> HashMap<usize, String> {
    let mut names = HashMap::new();
    let cells = rt2.cells();
    let target = |c: u32| match rt2.cols[c as usize] {
        Col::U(AV::Ptr(t)) => Some(t),
        _ => None,
    };
    let field = |f: u32| celeste_names::FIELD_NAMES.get(f as usize).copied().unwrap_or("?");
    // The value in cell `c` named `n`, or the entries of the table there;
    // the first name a cell gets is its.
    let mut name = |c: u32, n: &str| match target(c).map(|t| &cells[t as usize]) {
        Some(Cell::Obj(fields)) => fields.iter().for_each(|&(f, c)| {
            names.entry(c as usize).or_insert_with(|| format!("{n}.{}", field(f)));
        }),
        Some(Cell::Arr(items)) => items.iter().enumerate().for_each(|(i, &c)| {
            names.entry(c as usize).or_insert_with(|| format!("{n}[{}]", i + 1));
        }),
        _ => {
            names.entry(c as usize).or_insert_with(|| n.to_string());
        }
    };
    if let Some(obj) = celeste_engine::shape::Anchors::of(rt2).position.map(|p| p.obj) {
        for (n, f) in [("player.x", ids.f_x), ("player.y", ids.f_y), ("dash_effect_time", ids.f_dash_effect_time), ("spd", ids.f_spd), ("rem", ids.f_rem)] {
            if let Some(c) = rt2.obj_field_cell(obj, f) {
                name(c, n);
            }
        }
    }
    let globals = || celeste_names::GLOBAL_NAMES.iter().enumerate().map(|(g, n)| (g as u32, *n));
    if let Some(Cell::Arr(items)) = rt2.global_target(ids.g_objects).map(|a| &cells[a as usize]) {
        for (i, &item) in items.iter().enumerate() {
            let Some(obj) = target(item) else { continue };
            let Cell::Obj(fields) = &cells[obj as usize] else { continue };
            let ty = rt2.obj_field_cell(obj, ids.f_type).and_then(target);
            let ty = globals().find(|(g, _)| ty.is_some() && rt2.global_target(*g) == ty).map_or("?", |(_, n)| n);
            for &(f, c) in fields {
                name(c, &format!("{ty}[{i}].{}", field(f)));
            }
        }
    }
    for (g, n) in globals() {
        if let Some(&c) = rt2.shape.globals().get(g as usize).filter(|&&c| (c as usize) < cells.len()) {
            name(c, n);
        }
    }
    names
}

/// Row `r`'s named value cells, less the pointers (renumbered between
/// shapes).
pub fn project_row<N: Arithmetic>(rt2: &Rt2<N>, names: &HashMap<usize, String>, r: u32) -> Proj {
    let value = |c: usize| matches!(rt2.cells()[c], Cell::Val).then(|| rt2.cols[c].at(r as usize)).filter(|v| !matches!(v, AV::Ptr(_)));
    names.iter().filter_map(|(&c, n)| Some((n.clone(), av_show(value(c)?)))).collect()
}

/// Every row of `rt2` projected (`project_row`).
pub fn project_all<N: Arithmetic>(rt2: &Rt2<N>) -> Vec<Proj> {
    let names = cell_names(rt2, crate::compiled::ids());
    (0..rt2.width).map(|r| project_row(rt2, &names, r as u32)).collect()
}

/// Every row of `rt2` widened onto `level` (`Rt2::widen_to`), projected.
pub fn project_onto<N: Arithmetic>(rt2: &mut Rt2<N>, level: crate::abstraction::Level) -> Vec<Proj> {
    rt2.widen_to(level);
    project_all(rt2)
}

/// The player's fields of a projection, for reading.
pub fn brief(p: &Proj) -> String {
    p.iter()
        .filter(|(n, _)| {
            (n.starts_with("player") || n.starts_with("spd") || n.starts_with("rem") || n.starts_with("dash"))
                && !n.contains("hitbox")
                && !n.contains(".type")
                && !n.ends_with(".solids")
                && !n.ends_with(".collideable")
                && !n.contains(".flip.y")
        })
        .map(|(n, v)| format!("{n}={v}"))
        .collect::<Vec<_>>()
        .join(" ")
}

/// `"x,y"` as a pair (a clap `value_parser`).
pub fn parse_xy(s: &str) -> Result<(i32, i32), String> {
    let (a, b) = s.split_once(',').ok_or_else(|| format!("{s:?}: expected x,y"))?;
    let n = |t: &str| t.trim().parse::<i32>().map_err(|e| format!("{s:?}: {e}"));
    Ok((n(a)?, n(b)?))
}
