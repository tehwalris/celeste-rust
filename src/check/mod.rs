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

/// A PIN: `got` against the file at `path`, both without their lines of the
/// kinds in `omit` (a line's first letter: those this run does not print or
/// compare), every difference returned (`line_moves`; none: as pinned), or
/// written there instead (`write`).
pub fn pin(path: &std::path::Path, got: &str, omit: &str, write: bool) -> anyhow::Result<Vec<String>> {
    use anyhow::Context;
    if write {
        if let Some(d) = path.parent() {
            std::fs::create_dir_all(d)?;
        }
        std::fs::write(path, got).with_context(|| path.display().to_string())?;
        return Ok(Vec::new());
    }
    let want = std::fs::read_to_string(path).with_context(|| format!("{}: the pin (--pin writes it)", path.display()))?;
    Ok(line_moves(&want, got, omit))
}

/// The printed lines against the pinned ones but those of the kinds in
/// `omit`: every line of both where they differ (a missing line, or none
/// printed, is a difference).
fn line_moves(want: &str, got: &str, omit: &str) -> Vec<String> {
    let kept = |text| str::lines(text).filter(|l| !l.starts_with(|c| omit.contains(c))).collect::<Vec<&str>>();
    let (want, got) = (kept(want), kept(got));
    if want == got {
        return Vec::new();
    }
    want.iter().map(|l| format!("  pinned {l}")).chain(got.iter().map(|l| format!("  now    {l}"))).collect()
}

#[cfg(test)]
mod tests {
    use super::line_moves;

    /// A run that prints less than its pin, or nothing, differs from it; only
    /// the kinds it says it does not print are left out.
    #[test]
    fn a_missing_line_is_a_difference() {
        let want = "f1 a\nh1 b\nb1 c\n";
        assert!(line_moves(want, want, "").is_empty());
        assert!(line_moves(want, "f1 a\nh1 b\n", "b").is_empty());
        for got in ["", "f1 a\nh1 b\n", "f1 a\nb1 c\n"] {
            assert!(!line_moves(want, got, "").is_empty(), "{got:?}");
        }
    }
}
