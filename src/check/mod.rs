//! THE TOOLS that check, fingerprint and explain the core from outside it
//! (plans/architecture.md "Code layout"): each reads trees and records or
//! rebuilds through the core's entry points; none is a build option or a
//! field of a production type, and the core names none of them
//! (`conventions`).
#![warn(unreachable_pub)]
pub mod arcs;
pub mod differential;
pub mod explain;
pub mod gate;
pub mod keys;
pub mod reference;
pub mod replay;

/// A PIN: `got` against the file at `path`, every difference returned
/// (`line_moves`; none: as pinned), or written there instead (`write`).
pub fn pin(path: &std::path::Path, got: &str, write: bool) -> anyhow::Result<Vec<String>> {
    use anyhow::Context;
    if write {
        if let Some(d) = path.parent() {
            std::fs::create_dir_all(d)?;
        }
        std::fs::write(path, got).with_context(|| path.display().to_string())?;
        return Ok(Vec::new());
    }
    let want = std::fs::read_to_string(path).with_context(|| format!("{}: the pin (--pin writes it)", path.display()))?;
    Ok(line_moves(&want, got))
}

/// The printed lines against the pinned ones of their kinds (a line's
/// first letter: `f`, `h`, `e`, `b`, ...): every line of both where they
/// differ.
fn line_moves(want: &str, got: &str) -> Vec<String> {
    let kinds: Vec<char> = got.lines().filter_map(|l| l.chars().next()).collect();
    let want: Vec<&str> = want.lines().filter(|l| l.chars().next().is_some_and(|c| kinds.contains(&c))).collect();
    let got: Vec<&str> = got.lines().collect();
    if want == got {
        return Vec::new();
    }
    want.iter().map(|l| format!("  pinned {l}")).chain(got.iter().map(|l| format!("  now    {l}"))).collect()
}
