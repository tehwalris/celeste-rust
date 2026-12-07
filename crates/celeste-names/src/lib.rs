//! The name tables, and nothing else.
//!
//! `gen.rs` is checked in and FROZEN: its generator is gone, so it is edited
//! by hand, APPEND-ONLY, and only if the Lua grows a name. It is its own crate
//! because `celeste-engine` needs `FIELD_NAMES` below it.
//!
//! The ORDER is load-bearing: `FIELD_NAMES`' order is the field ordering
//! `shape::Cell::Obj` interns against, so it feeds the shape hash and the row key
//! the search dedups on. A reorder is a different search.

pub mod gen;

pub use gen::{FIELD_NAMES, FN_NAMES, GLOBAL_NAMES, STRINGS};

/// The id of global `name`, if the frozen table has it.
pub const fn global_id(name: &str) -> Option<u32> {
    id(GLOBAL_NAMES, name)
}

/// The id of field `name` (`global_id`'s for the fields).
pub const fn field_id(name: &str) -> Option<u32> {
    id(FIELD_NAMES, name)
}

/// The id of global `name`, which the code names as one of the frozen table's:
/// a name it lacks is a bug of the caller's (in a constant, a build error).
pub const fn global(name: &str) -> u32 {
    match global_id(name) {
        Some(g) => g,
        None => panic!("{}", name),
    }
}

/// The id of field `name` (`global`'s for the fields).
pub const fn field(name: &str) -> u32 {
    match field_id(name) {
        Some(f) => f,
        None => panic!("{}", name),
    }
}

const fn id(names: &[&str], name: &str) -> Option<u32> {
    let mut i = 0;
    while i < names.len() {
        if same(names[i].as_bytes(), name.as_bytes()) {
            return Some(i as u32);
        }
        i += 1;
    }
    None
}

const fn same(a: &[u8], b: &[u8]) -> bool {
    let mut i = 0;
    while i < a.len() && i < b.len() && a[i] == b[i] {
        i += 1;
    }
    i == a.len() && i == b.len()
}
