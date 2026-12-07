//! The repository's own conventions, checked: check.sh finds its tiers'
//! ignored tests (every `#[ignore]` names its tier), every function is
//! called, the core names no tool, no type parameter defaults to an
//! arithmetic, and the tests run with every check a release build leaves out.
//! (That every run is under a memory cap is checked at run time:
//! `settings::refuse_uncapped`, one-cargo.sh.)

/// The `.rs` files under `dir` (`target/` aside).
fn sources(dir: &std::path::Path, out: &mut Vec<std::path::PathBuf>) {
    for e in std::fs::read_dir(dir).expect("read_dir") {
        let p = e.expect("entry").path();
        if p.is_dir() {
            if p.file_name().is_some_and(|n| n != "target") {
                sources(&p, out);
            }
        } else if p.extension().is_some_and(|x| x == "rs") {
            out.push(p);
        }
    }
}

/// Every `#[ignore]`d test names the tier that runs it: its reason starts
/// with `slow, ` (`./check.sh t2`), `pre-merge, ` (`./check.sh all`) or
/// `local, ` (`./check.sh local`). check.sh selects the ignored tests by
/// it; a test ignored otherwise would run in no tier.
#[test]
fn every_ignored_test_names_the_tier_that_runs_it() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    sources(&root.join("src"), &mut files);
    sources(&root.join("crates"), &mut files);
    let (mut bad, mut named) = (Vec::new(), 0);
    for p in &files {
        for (n, line) in std::fs::read_to_string(p).expect("read").lines().enumerate() {
            let t = line.trim_start();
            if !t.starts_with("#[ignore") {
                continue;
            }
            if ["slow, ", "pre-merge, ", "local, "].iter().any(|tier| t.starts_with(&format!("#[ignore = \"{tier}"))) {
                named += 1;
            } else {
                bad.push(format!("{}:{}: {t}", p.strip_prefix(root).unwrap_or(p).display(), n + 1));
            }
        }
    }
    assert!(named > 0, "the scan found the ignored tests");
    assert!(bad.is_empty(), "an #[ignore] reason starts with its tier (`slow, `, `pre-merge, ` or `local, `: plans/devloop.md):\n{}", bad.join("\n"));
}

/// The tests run with DEBUG ASSERTIONS and OVERFLOW CHECKS on, as the tiers'
/// binary does (Cargo.toml's `quick` profile builds both): a release build has
/// neither, so without them here nothing would (plans/devloop.md "The build").
#[test]
fn the_tests_check_what_release_does_not() {
    assert!(cfg!(debug_assertions), "a test build without debug assertions");
    let max = std::hint::black_box(u8::MAX);
    assert!(std::panic::catch_unwind(|| max + 1).is_err(), "a test build without overflow checks");
}

/// A line's code: `None` for a comment line, else the line less a trailing
/// `//` comment (one outside a string literal).
fn code_of(line: &str) -> Option<&str> {
    let t = line.trim_start();
    if t.starts_with("//") {
        return None;
    }
    let (mut in_str, mut escaped) = (false, false);
    let b = line.as_bytes();
    for i in 0..b.len() {
        match b[i] {
            _ if escaped => escaped = false,
            b'\\' if in_str => escaped = true,
            b'"' => in_str = !in_str,
            b'/' if !in_str && b.get(i + 1) == Some(&b'/') => return Some(&line[..i]),
            _ => {}
        }
    }
    Some(line)
}

/// The identifiers of a code line.
fn words(code: &str) -> impl Iterator<Item = &str> {
    code.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_')).filter(|w| w.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_'))
}

/// NOTHING UNCALLED: every function of the workspace (a `#[test]` aside)
/// is named on some other code line. The warning-free build cannot see
/// three kinds of dead code: a `pub` item of a library crate, a trait
/// method, and a reachable call whose callee can never fail; this sees the
/// first two. A name is matched as a word on any code line but its own
/// declarations (a trait method's every `fn` line is one), so a common
/// name (`pos`, `new`) passes on any use of the word: the check misses
/// some dead code, and never flags a called function. Trait methods called
/// only by their trait's machinery (`fmt` by `{}`, `drop`) are named in
/// `CALLED_BY_THEIR_TRAIT`.
#[test]
fn every_function_is_called() {
    const CALLED_BY_THEIR_TRAIT: &[&str] = &["main", "fmt", "drop", "hash", "deref", "add_assign", "from_iter"];
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    sources(&root.join("src"), &mut files);
    sources(&root.join("crates"), &mut files);
    // Per code line: its file and number, and the function it declares.
    let mut decls: Vec<(String, String)> = Vec::new();
    let mut named: std::collections::HashMap<String, usize> = Default::default();
    for p in &files {
        let text = std::fs::read_to_string(p).expect("read");
        let mut test_attr = false;
        for (n, line) in text.lines().enumerate() {
            let Some(code) = code_of(line) else { continue };
            let t = code.trim_start();
            // An attribute names functions too (`value_parser = parse_region`).
            if t.starts_with("#[") {
                test_attr |= t.starts_with("#[test]");
                for w in words(code) {
                    *named.entry(w.to_string()).or_default() += 1;
                }
                continue;
            }
            let mut ws = words(code).peekable();
            let mut declared = None;
            while let Some(w) = ws.next() {
                if w == "fn" {
                    declared = ws.peek().map(|n| n.to_string());
                    break;
                }
            }
            match declared {
                Some(name) => {
                    if !std::mem::take(&mut test_attr) {
                        decls.push((name.clone(), format!("{}:{}", p.strip_prefix(root).unwrap_or(p).display(), n + 1)));
                    }
                    // The declaration's other words are uses (a parameter's type).
                    for w in words(code).filter(|w| *w != name) {
                        *named.entry(w.to_string()).or_default() += 1;
                    }
                }
                None => {
                    test_attr = false;
                    for w in words(code) {
                        *named.entry(w.to_string()).or_default() += 1;
                    }
                }
            }
        }
    }
    assert!(decls.len() > 1000, "the scan found the functions ({})", decls.len());
    let uncalled: Vec<String> = decls
        .iter()
        .filter(|(name, _)| !named.contains_key(name) && !CALLED_BY_THEIR_TRAIT.contains(&name.as_str()) && !name.starts_with("visit_"))
        .map(|(name, at)| format!("{at}: fn {name}"))
        .collect();
    assert!(uncalled.is_empty(), "functions no code line names (delete them, or name a trait's in CALLED_BY_THEIR_TRAIT):\n{}", uncalled.join("\n"));
}

/// The lines of `text` that are not test code, numbered: a `#[cfg(test)]`
/// item (a `mod tests { .. }`, a `use ..;`) is skipped to its end by its
/// braces, comments by `code_of`.
fn non_test_lines(text: &str) -> Vec<(usize, &str)> {
    let (mut out, mut skip, mut depth, mut pending) = (Vec::new(), false, 0i64, false);
    for (n, line) in text.lines().enumerate() {
        let Some(code) = code_of(line) else { continue };
        let t = code.trim();
        if !skip && t.starts_with("#[cfg(test)]") {
            pending = true;
            continue;
        }
        if pending && t.starts_with("#[") {
            continue;
        }
        if pending {
            (pending, skip, depth) = (false, true, 0);
        }
        if skip {
            depth += code.matches('{').count() as i64 - code.matches('}').count() as i64;
            if depth <= 0 && (t.ends_with('}') || t.ends_with(';')) {
                skip = false;
            }
            continue;
        }
        out.push((n + 1, code));
    }
    out
}

/// THE CORE NAMES NO TOOL (plans/architecture.md "Code layout"): no file
/// outside `src/check/`, `src/estimate/`, `src/site/`, `src/ui_export.rs` and
/// `src/bin/` names one of them in code that is not a test (a test may hold
/// the core against a tool: `engines::oracle`), nor does a test-only
/// module file count; the tools are the core's users, never the reverse.
#[test]
fn the_core_names_no_tool() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    sources(&root.join("src"), &mut files);
    sources(&root.join("crates"), &mut files);
    // The module files declared `#[cfg(test)] mod NAME;` (test-only).
    let mut test_only: Vec<std::path::PathBuf> = Vec::new();
    for p in &files {
        let text = std::fs::read_to_string(p).expect("read");
        let lines: Vec<&str> = text.lines().map(str::trim).collect();
        for w in lines.windows(2) {
            if let (true, Some(name)) = (w[0] == "#[cfg(test)]", w[1].strip_prefix("mod ").and_then(|m| m.strip_suffix(';'))) {
                let dir = if p.file_name().is_some_and(|f| f == "mod.rs" || f == "lib.rs") { p.parent().expect("a dir").to_path_buf() } else { p.with_extension("") };
                test_only.extend([dir.join(format!("{name}.rs")), dir.join(name).join("mod.rs")]);
            }
        }
    }
    let tools = ["src/check/", "src/estimate/", "src/site/", "src/ui_export.rs", "src/bin/"];
    let (mut bad, mut users) = (Vec::new(), 0);
    for p in &files {
        let rel = p.strip_prefix(root).unwrap_or(p).to_string_lossy().into_owned();
        let text = std::fs::read_to_string(p).expect("read");
        for (n, code) in non_test_lines(&text) {
            let names = ["check", "estimate", "site", "ui_export"].iter().any(|t| code.contains(&format!("crate::{t}")) || code.contains(&format!("celeste_rust::{t}")));
            if !names {
                continue;
            }
            if tools.iter().any(|t| rel.starts_with(t)) {
                users += 1;
            } else if !test_only.contains(p) {
                bad.push(format!("{rel}:{n}: {}", code.trim()));
            }
        }
    }
    assert!(users > 0, "the scan found the tools' users");
    assert!(bad.is_empty(), "the core names a tool (the tools use the core, never the reverse):\n{}", bad.join("\n"));
}

/// The arithmetics' number types and remainder circles, by every name the
/// code gives them: 16.16's and the doubles'.
const ARITHMETICS: &[&str] = &["P8", "Pico8Num", "Fixed", "Fixed16", "Float", "LuaF64", "Doubles"];

/// `code` with its string literals' contents blanked.
fn blank_strings(code: &str) -> String {
    let (mut in_str, mut escaped) = (false, false);
    code.chars()
        .map(|c| {
            let inside = in_str && !(c == '"' && !escaped);
            match c {
                _ if escaped => escaped = false,
                '\\' if in_str => escaped = true,
                '"' => in_str = !in_str,
                _ => {}
            }
            if inside { ' ' } else { c }
        })
        .collect()
}

/// The arithmetics a code line's type parameters default to (`<N: Rem =
/// P8>`, `<A = Fixed>`, `= super::arcs::Fixed16,`): every `=` that is no
/// comparison, match arm or compound assignment, followed by a path whose
/// last segment is one of `ARITHMETICS` and then `,`, `>` or the line's
/// end. String literals do not count.
fn arithmetic_defaults(code: &str) -> Vec<&'static str> {
    let code = blank_strings(code);
    let b = code.as_bytes();
    let mut out = Vec::new();
    for i in 0..b.len() {
        let (prev, next) = (if i > 0 { b[i - 1] } else { b' ' }, b.get(i + 1).copied().unwrap_or(b' '));
        if b[i] != b'=' || b"=!<>+-*/%&|^".contains(&prev) || next == b'=' || next == b'>' {
            continue;
        }
        let rest = code[i + 1..].trim_start();
        let (path, after) = rest.split_at(rest.find(|c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == ':')).unwrap_or(rest.len()));
        let after = after.trim_start();
        if let Some(a) = ARITHMETICS.iter().find(|a| path.rsplit("::").next() == Some(**a)) {
            if after.is_empty() || after.starts_with([',', '>']) {
                out.push(*a);
            }
        }
    }
    out
}

/// NO TYPE PARAMETER DEFAULTS TO AN ARITHMETIC (plans/float.md, "The
/// parameter"): code that holds numbers or remainders names its arithmetic
/// (`Tree<Fixed>`, `ReferenceEngine<Float>`). A default (`<N: Rem = P8>`)
/// let 16.16-only code run on a float tree by omission (plans/correctness.md
/// (f)). Refused: a default to either arithmetic's number type or circle,
/// under any of its names (`ARITHMETICS`).
#[test]
fn no_type_parameter_defaults_to_an_arithmetic() {
    // The scan sees a default however it is written, and nothing else.
    for (line, default) in [
        ("pub struct Tree<N: Arithmetic = P8> {", true),
        ("pub(crate) struct NodeKeys<'w, C: Circle = super::arcs::Fixed16> {", true),
        ("pub type InputRanges<A = Fixed> = Vec<A>;", true),
        ("    N: Rem = celeste_core::pico8_num::Pico8Num,", true),
        ("struct Twin<A = LuaF64, C = Doubles>(A, C);", true),
        ("    type C = Fixed16;", false),
        ("let x = Fixed::from_i16(1);", false),
        ("ensure!(s.arith == Arith::Fixed, \"not = P8> \\\" = Fixed>\");", false),
        ("Arith::Float => P8,", false),
        ("pub(crate) struct RegionSet<T: Table = PlainTable> {", false),
    ] {
        assert_eq!(!arithmetic_defaults(line).is_empty(), default, "{line}");
    }
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    sources(&root.join("src"), &mut files);
    sources(&root.join("crates"), &mut files);
    assert!(files.len() > 100, "the scan found the sources ({})", files.len());
    let mut bad = Vec::new();
    for p in &files {
        for (n, line) in std::fs::read_to_string(p).expect("read").lines().enumerate() {
            if code_of(line).is_some_and(|code| !arithmetic_defaults(code).is_empty()) {
                bad.push(format!("{}:{}: {}", p.strip_prefix(root).unwrap_or(p).display(), n + 1, line.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "a type parameter defaults to an arithmetic (name it at the instantiation: `Tree<Fixed>`):\n{}", bad.join("\n"));
}

/// THE KERNEL CACHE'S KEY COVERS WHAT A KERNEL IS A FUNCTION OF (build.rs):
/// every file the COMPILER read of the crates below this one (its dep-info:
/// the modules, `include_str!`'s Lua, `#[path]`s) is in a tree the key
/// hashes, and it read no environment variable but the crates' own. This
/// crate depends on those, never the reverse, so nothing of `src/` can reach
/// a kernel's recipe (`celeste_tracer::recipe`).
#[test]
fn the_kernel_key_covers_what_the_compiler_read() {
    let exe = std::env::current_exe().expect("the test's binary");
    let deps = exe.parent().expect("target/PROFILE/deps");
    let trees: Vec<&str> = env!("KERNEL_TREES").split(' ').collect();
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    for krate in std::fs::read_dir(root.join("crates")).expect("crates/") {
        let name = krate.expect("a crate").file_name().to_string_lossy().replace('-', "_");
        // The last build's (a directory keeps every build's).
        let last = std::fs::read_dir(deps)
            .expect("the dep-info's directory")
            .flatten()
            .filter(|e| e.file_name().to_str().is_some_and(|f| f.starts_with(&format!("{name}-")) && f.ends_with(".d")))
            .max_by_key(|e| e.metadata().and_then(|m| m.modified()).expect("its time"))
            .unwrap_or_else(|| panic!("no dep-info of {name} in {}", deps.display()));
        let text = std::fs::read_to_string(last.path()).expect("the dep-info");
        let read: Vec<&str> = text.lines().filter_map(|l| l.strip_suffix(':')).collect();
        assert!(read.len() > 1, "{name}: the files it read: {read:?}");
        for f in read {
            let mut at: Vec<&str> = Vec::new();
            for part in f.split('/') {
                if part == ".." { at.pop(); } else { at.push(part); }
            }
            assert!(trees.contains(&at[0]), "{name} reads {f}, no file of the kernel cache's key ({}): add its tree to build.rs", trees.join(", "));
        }
        for var in text.lines().filter_map(|l| l.strip_prefix("# env-dep:")) {
            assert!(var.starts_with("CARGO_"), "{name} reads the variable {var}, no part of the kernel cache's key");
        }
    }
}
