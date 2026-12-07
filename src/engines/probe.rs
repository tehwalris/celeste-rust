//! Differential corpora against REAL PICO-8: the numerics the concrete
//! search relies on (16.16 `+ - * / %`, `flr`, `abs`, `min`/`max`, `sin`,
//! literals), the sequence builtins (`add`, `del`, `count`, `foreach`) and
//! questions another model could get wrong the same way (`#` on a table with
//! a hole depends on how the table was BUILT, not on what it holds).
//!
//! Each `lua/probe/*.lua` runs unchanged in the tracer (after the game's
//! Lua builtins, as the cart does) and in PICO-8; its real stdout is checked
//! in beside it (`rewrite pico8 probe-goldens` needs a PICO-8 install,
//! the tests do not). A corpus prints one value per call: `printh` for strings,
//! booleans and integers (the tracer has no `tostr` or `..`), and `__hex(x)`
//! for any number, its exact 16.16 bits as `tostr(x, true)` prints them
//! (`0x0000.5555`; `printh(tostr(x, true))` in the regen script's cart):
//! printing the raw bits puts no arithmetic under test into the print.
//!
//! A corpus uses only what the tracer has (`cart::NATIVE`, the Lua
//! builtins; no `sqrt`, `cos`, `sgn`, `mid`, `..`), runs concretely (it must
//! end in exactly one state), and keeps one divergence per file, so a
//! known-bad line cannot hide the good ones after it. Its name says what the
//! tracer must do of it (plans/architecture.md, "match PICO-8 exactly, or
//! raise"):
//! - `len_*`: REFUSE it (each is a `#` that depends on the table's rehash
//!   history, not its keys: `heap::Table::len`);
//! - `*_overflow`: RAISE on every `__hex` in it (the console wraps or
//!   saturates there);
//! - any other: print what PICO-8 printed.

use anyhow::Result;
use celeste_core::arith::Fixed;

use crate::trace::cart::{fresh_state, run_one};
use crate::trace::domain::Symbolic;
use crate::trace::heap::Value;
use crate::trace::interp::Interp;

/// What a corpus prints in the tracer, run after the game's Lua builtins.
fn printed(corpus: &str) -> Result<Vec<String>> {
    let src = format!("{}\n{}\n{corpus}", crate::trace::cart::BUILTIN_LEVEL_3, crate::trace::cart::BUILTIN_LEVEL_4);
    let chunk = crate::trace::ast::parse(&src)?;
    let mut it: Interp<Symbolic<Fixed>> = Interp::new(Symbolic::default());
    let mut st = fresh_state::<Symbolic<Fixed>>(&mut it.d);
    st.set_global("__hex", Value::Builtin("__hex"));
    run_one(&mut it, chunk, st)?;
    Ok(std::mem::take(&mut it.prints))
}

/// Every corpus that `is` of a kind: its name, its source and the golden
/// lines (what real PICO-8 printed).
fn corpora(is: impl Fn(&str) -> bool) -> Vec<(String, String, Vec<String>)> {
    let mut names: Vec<String> = std::fs::read_dir("lua/probe").expect("lua/probe").filter_map(|e| e.expect("an entry").file_name().to_string_lossy().strip_suffix(".lua").map(str::to_string)).filter(|n| is(n)).collect();
    names.sort();
    assert!(!names.is_empty(), "no corpus");
    let read = |name: &str, ext: &str| std::fs::read_to_string(format!("lua/probe/{name}.{ext}")).unwrap_or_else(|e| panic!("{name}.{ext}: {e}"));
    names.into_iter().map(|n| (read(&n, "lua"), read(&n, "expected"), n)).map(|(src, golden, n)| (n, src, golden.lines().map(str::to_string).collect())).collect()
}

#[test]
fn corpora_match_pico8() {
    for (name, src, golden) in corpora(|n| !n.starts_with("len_") && !n.ends_with("_overflow")) {
        assert_eq!(printed(&src).unwrap_or_else(|e| panic!("{name}: {e:#}")), golden, "{name}: the tracer's lines, PICO-8's");
    }
}

#[test]
fn corpora_that_cannot_be_answered_are_refused() {
    for (name, src, golden) in corpora(|n| n.starts_with("len_")) {
        let e = printed(&src).expect_err(&format!("{name}: PICO-8 says {golden:?}, and this model cannot know it"));
        assert!(format!("{e:#}").contains("length"), "{name}: refused, but for the wrong reason: {e:#}");
    }
}

/// Every case of an overflow corpus RAISES, as an overflow: each `__hex`
/// line run on its own (the corpus with the other cases dropped, its setup
/// kept), so the first refusal cannot hide the rest. The setup alone runs.
#[test]
fn overflowing_corpora_raise_on_every_case() {
    for (name, src, golden) in corpora(|n| n.ends_with("_overflow")) {
        let is_case = |l: &&str| l.trim().starts_with("__hex(");
        let cases: Vec<&str> = src.lines().filter(is_case).collect();
        assert_eq!(cases.len(), golden.len(), "{name}: one golden line per case");
        let setup: String = src.lines().filter(|l| !is_case(l)).flat_map(|l| [l, "\n"]).collect();
        assert_eq!(printed(&setup).expect("the setup runs"), Vec::<String>::new(), "{name}: the setup prints nothing");
        for (case, console) in cases.iter().zip(&golden) {
            let e = printed(&(setup.clone() + case)).expect_err(&format!("{name}: `{case}`, which PICO-8 overflows to {console}"));
            assert!(format!("{e:#}").contains("leaves the 16.16 range"), "{name}: `{case}` raised, but not as an overflow: {e:#}");
        }
    }
}

/// Is the checked-in golden file still what PICO-8 says? Regenerates
/// them (`tools::pico8::probe_goldens`, `rewrite pico8 probe-goldens`)
/// and fails on any that moved. Machine-local (it needs PICO-8, and
/// rewrites `lua/probe/` in the checkout): without PICO-8 it says
/// SKIPPED, which `./check.sh local` reports.
#[test]
#[ignore = "local, ./check.sh local runs it: needs a PICO-8 at ~/pico-8/pico8, rewrites lua/probe/*.expected where PICO-8 now says something else"]
fn the_golden_files_are_current() {
    let p8 = crate::tools::pico8::default_pico8();
    if !p8.exists() {
        println!("[local goldens] the probe corpora: SKIPPED, no PICO-8 at {}", p8.display());
        return;
    }
    let changed = crate::tools::pico8::probe_goldens(&p8, std::path::Path::new(env!("CARGO_MANIFEST_DIR"))).expect("PICO-8 runs the corpora");
    assert!(changed.is_empty(), "lua/probe/{{{}}}.expected are stale - real PICO-8 now says something else, and they have been rewritten with it so the diff is readable", changed.join(","));
    println!("[local goldens] the probe corpora: every golden is what PICO-8 says");
}
