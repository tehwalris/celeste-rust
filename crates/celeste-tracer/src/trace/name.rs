//! The Lua's names as ids.

use std::sync::{Mutex, OnceLock};

/// A name of the Lua: a global's, a field's, a local's. Names are ORDERED,
/// and a table's slots walked, as the frozen tables' texts are
/// (`celeste_names`: every global and field the cart stores to; the order a
/// trace's numbering follows); any other name comes after them.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, serde::Serialize, serde::Deserialize)]
#[serde(from = "String", into = "String")]
pub struct Name(u32);

/// (A name is stored as its text: its id is a process's own.)
impl From<String> for Name {
    fn from(text: String) -> Name {
        Name::of(&text)
    }
}

impl From<Name> for String {
    fn from(n: Name) -> String {
        n.text().to_string()
    }
}

/// The frozen names, sorted.
fn frozen() -> &'static [&'static str] {
    static FROZEN: OnceLock<Vec<&'static str>> = OnceLock::new();
    FROZEN.get_or_init(|| {
        let mut names = [celeste_names::GLOBAL_NAMES, celeste_names::FIELD_NAMES].concat();
        names.sort();
        names.dedup();
        names
    })
}

/// Every other name, in the order they were first named.
static OTHERS: Mutex<Vec<&'static str>> = Mutex::new(Vec::new());

impl Name {
    pub fn of(text: &str) -> Name {
        if let Ok(i) = frozen().binary_search(&text) {
            return Name(i as u32);
        }
        let mut others = OTHERS.lock().expect("the names");
        let i = others.iter().position(|t| *t == text).unwrap_or_else(|| {
            others.push(text.to_string().leak());
            others.len() - 1
        });
        Name((frozen().len() + i) as u32)
    }

    pub fn id(self) -> u32 {
        self.0
    }

    pub fn text(self) -> &'static str {
        let (i, frozen) = (self.0 as usize, frozen());
        frozen.get(i).copied().unwrap_or_else(|| OTHERS.lock().expect("the names")[i - frozen.len()])
    }
}

impl std::fmt::Display for Name {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.text())
    }
}

impl std::fmt::Debug for Name {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.text())
    }
}
