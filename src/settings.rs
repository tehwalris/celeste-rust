//! THE TREE'S SETTINGS AND A BINARY'S FIRST STEPS: the settings themselves
//! are the tracer's (`celeste_tracer::settings`, re-exported here: what a
//! kernel set is a function of); a tree RECORDS the run that changes it, its
//! level included (plans/architecture.md "Per-tree records"), and refuses
//! another (`check`). A resume does NOT default the flags to the record: the
//! same command line would then mean another search depending on what is on
//! disk. Only a command that reads a finished tree takes its run from the
//! record (`of_tree`).

use anyhow::{Context, Result};
use clap::Parser;
use std::path::{Path, PathBuf};

pub use celeste_tracer::settings::*;

/// The tree record's format (`storage::record`): a tree without one, or
/// with another, is refused where its settings are checked
/// (tools/fixtures.sh rebuilds its fixtures on a change). 7: level -1's line
/// `h H table FP` (the table from the traced frames as they are).
pub const VERSION: u32 = 7;

/// The order of a tree's transfer table (`storage::edges::XferTable`):
/// a frame's new transfers are numbered at each slice's GATHER (the pairs
/// first met in the slice, by content: `XferTable::merge`). A frame check
/// encodes a fixture's transfers by their ids, so its edge bytes follow it.
const XFER_ORDER: &str = "gather";

/// THE FILE FORMATS a tree is written in: what a stored tree, a fixture
/// among them, is a function of besides its settings and the code
/// (`rewrite --version` prints it; tools/fixtures.sh keys its store and
/// rebuilds its fixtures by it).
pub fn formats() -> String {
    format!("checkpoint {} edges {} settings {VERSION} xfers {XFER_ORDER}", crate::storage::file::FORMAT_VERSION, crate::storage::edges::VERSION)
}

/// Record `run` as the tree's: its record's settings lines (the level
/// among them), the forward's lines kept (atomic).
pub fn write(run: &Run, dir: &Path) -> Result<()> {
    use crate::storage::record::{Record, TREE_KEYS};
    anyhow::ensure!(!run.settings.seed_chests, "{}: a tree is never searched with its chests seeded (a witness replay's setting)", dir.display());
    let mut rec = Record::read(dir)?.unwrap_or_default();
    rec.retain(|k| TREE_KEYS.contains(&k));
    let forward: Vec<(String, String)> = rec.lines().map(|(k, v)| (k.to_string(), v.to_string())).collect();
    let mut rec = Record::default();
    for (k, v) in run.settings.recorded(&run.level.to_string()) {
        rec.set(k, v);
    }
    for (k, v) in forward {
        rec.set(&k, v);
    }
    rec.write(dir)
}

/// THE RUN OF A FINISHED TREE, for a command that reads it: its record
/// read back (each line its flag's text; the level) and its level -1
/// filter (`prune::TreeL1`), with the run's own settings from `run`
/// (the threads, the concrete phase's seeds and whether its chests are
/// seeded, `--phases`).
pub fn of_tree(dir: &Path, run: &Settings) -> Result<Run> {
    let rec = read_record(dir)?;
    let mut args = vec!["tree".to_string()];
    for r in Settings::default().rows().into_iter().filter(|r| r.recorded) {
        let text = match rec.get(r.key) {
            Some(v) => v.to_string(),
            // A fixed tree's record has no `arith` line.
            None if r.key == "arith" => "fixed".to_string(),
            None => anyhow::bail!("{}: the record has no `{}`", path(dir).display(), r.key),
        };
        args.extend(Row { text, ..r }.flag());
    }
    let flags = Flags::try_parse_from(&args).map_err(|e| anyhow::anyhow!("{}: the record does not read back: {e}", path(dir).display()))?;
    let level = crate::abstraction::Level::parse(rec.get("level").with_context(|| format!("{}: the record names no level", path(dir).display()))?).map_err(|e| anyhow::anyhow!(e))?;
    // The filter's H, recorded in steps, as `--level-minus-one` takes it
    // (frames).
    let per_frame = flags.s.clock().per_frame;
    let minus_one = match crate::prune::TreeL1::recorded(dir)? {
        Some((m, _)) => {
            anyhow::ensure!(m.h % per_frame == 0, "{}: the level -1 horizon {} steps is no whole frame", dir.display(), m.h);
            Some(m.h / per_frame)
        }
        None => None,
    };
    let s = Settings {
        level_minus_one: minus_one,
        concrete_balloon_seeds: run.concrete_balloon_seeds.clone(),
        seed_chests: run.seed_chests,
        threads: run.threads,
        region: run.region,
        phases: run.phases,
        ..flags.s
    };
    let tree = Run { settings: std::sync::Arc::new(s), level };
    check(&tree, dir)?;
    Ok(tree)
}

/// The tree in `dir` was built under these settings, at this level:
/// else an error that names every difference.
pub fn check(run: &Run, dir: &Path) -> Result<()> {
    let level = run.level.to_string();
    let rec = read_record(dir)?;
    let rec: std::collections::BTreeMap<&str, &str> = rec.iter().map(|(k, v)| (k.as_str(), v.as_str())).collect();
    let mine = run.settings.recorded(&level);
    let mut diffs: Vec<(&str, String)> = mine
        .iter()
        .filter(|(k, v)| rec.get(k) != Some(&v.as_str()))
        .map(|(k, v)| (*k, format!("{k}: the tree's {}, this run's {v}", rec.get(k).copied().unwrap_or("(missing)"))))
        .collect();
    let forward = |k: &str| crate::storage::record::TREE_KEYS.contains(&k);
    diffs.extend(rec.keys().filter(|k| !forward(k) && !mine.iter().any(|(m, _)| m == *k)).map(|k| (*k, format!("{k}: in the tree's record, not a setting"))));
    if diffs.is_empty() {
        return Ok(());
    }
    anyhow::bail!(
        "{}: the tree was built under other settings than this run's:\n  {}\n(a tree's frames are one search: delete it, or run with its flags)",
        dir.display(),
        diffs.iter().map(|(_, s)| s.as_str()).collect::<Vec<_>>().join("\n  ")
    )
}

/// The settings a tree decides (its record's, and the level -1 filter's),
/// by key: a command that reads a finished tree refuses them as flags.
pub fn tree_keys() -> Vec<&'static str> {
    Settings::default().rows().into_iter().filter(|r| r.recorded).map(|r| r.key).chain(["level_minus_one"]).collect()
}

/// A tree's record (`storage::record`): its lines, `key value`, by key.
fn read_record(dir: &Path) -> Result<std::collections::BTreeMap<String, String>> {
    let rec = crate::storage::record::Record::of(dir)?;
    Ok(rec.lines().map(|(k, v)| (k.to_string(), v.to_string())).collect())
}

/// The record's file in a level's tree.
fn path(dir: &Path) -> PathBuf {
    crate::storage::record::path(dir)
}

/// The arithmetic the tree in `dir` was built in (its record's `arith`
/// line; none: fixed point), for a reader that is not a search's run (the
/// UI export, which reads a dual search's halves both).
pub fn recorded_arith(dir: &Path) -> Result<Arith> {
    match read_record(dir)?.get("arith") {
        None => Ok(Arith::Fixed),
        Some(a) => parse_arith(a).map_err(|e| anyhow::anyhow!("{}: {e}", path(dir).display())),
    }
}

/// The long flags a command line defines twice, per (sub)command, the
/// shared settings' global ones included: a binary's own flag must not
/// shadow a setting. Checked by the binary's test in every profile
/// (`clap`'s own assertion of it runs only with debug assertions).
pub fn duplicate_flags(cmd: &clap::Command) -> Vec<String> {
    fn walk(cmd: &clap::Command, inherited: &[String], out: &mut Vec<String>) {
        let mut seen: Vec<String> = inherited.to_vec();
        let mut globals = inherited.to_vec();
        for a in cmd.get_arguments() {
            let Some(l) = a.get_long() else { continue };
            if inherited.iter().any(|g| g == l) && a.is_global_set() {
                continue;
            }
            if seen.iter().any(|s| s == l) {
                out.push(format!("{}: --{l}", cmd.get_name()));
            }
            seen.push(l.to_string());
            if a.is_global_set() {
                globals.push(l.to_string());
            }
        }
        for sub in cmd.get_subcommands() {
            walk(sub, &globals, out);
        }
    }
    let mut out = Vec::new();
    walk(cmd, &[], &mut out);
    out
}

/// A binary's first step: refuse every `CELESTE_*` variable in the
/// environment (a stale script must not run with its knobs silently
/// ignored; settings are flags). `CELESTE_FIXTURES` (read by
/// tools/fixtures.sh only) is allowed.
pub fn refuse_env() -> Result<()> {
    let mut bad: Vec<String> = std::env::vars_os().filter_map(|(k, _)| k.to_str().map(str::to_string)).filter(|k| k.starts_with("CELESTE_") && k != "CELESTE_FIXTURES").collect();
    bad.sort();
    anyhow::ensure!(bad.is_empty(), "the environment sets {}: settings are flags (--help)", bad.join(", "));
    Ok(())
}

/// A binary's second step: refuse to run without a MEMORY CAP - a finite
/// `memory.max` on the process's cgroup or an ancestor's (cgroup v2), what
/// `./safe-run.sh` gives it (CLAUDE.md "Running safely": an uncapped run
/// once took the machine down). Checked at run time, so no script can
/// forget the wrapper.
pub fn refuse_uncapped() -> Result<()> {
    let own = std::fs::read_to_string("/proc/self/cgroup").context("reading /proc/self/cgroup (the memory cap's cgroup)")?;
    capped(&own, Path::new("/sys/fs/cgroup"))
}

/// `refuse_uncapped` of a `/proc/self/cgroup` text over the cgroup tree at
/// `root`.
fn capped(own: &str, root: &Path) -> Result<()> {
    let path = own.lines().find_map(|l| l.strip_prefix("0::")).with_context(|| format!("no cgroup v2 line in /proc/self/cgroup ({own:?}): the memory cap cannot be checked"))?;
    let mut dir = Some(Path::new(path));
    while let Some(d) = dir {
        let max = std::fs::read_to_string(root.join(d.strip_prefix("/").unwrap_or(d)).join("memory.max")).unwrap_or_default();
        if max.trim().parse::<u64>().is_ok() {
            return Ok(());
        }
        dir = d.parent();
    }
    anyhow::bail!("no memory cap: cgroup {path} and every ancestor have memory.max `max`. Run it under ./safe-run.sh (CLAUDE.md \"Running safely\")")
}

/// A binary's settings from its flags (the environment refused), logged:
/// one `[settings]` line with every setting not at its default. `float`:
/// whether the command runs in float; one that does not REFUSES `--arith
/// float` (it would run fixed under a float flag).
pub fn startup(args: &Settings, float: bool, adjust: impl FnOnce(&mut Settings)) -> Result<Settings> {
    refuse_env()?;
    refuse_uncapped()?;
    let mut s = args.clone().resolved()?;
    anyhow::ensure!(float || s.arith == Arith::Fixed, "--arith {}: this command runs in fixed only so far (plans/float.md, Open gaps)", s.arith);
    adjust(&mut s);
    let set: Vec<String> = s.rows().into_iter().zip(Settings::default().rows()).filter(|(a, d)| a.text != d.text).flat_map(|(a, _)| a.flag()).collect();
    if !set.is_empty() {
        eprintln!("[settings] {}", set.join(" "));
        crate::search::events::record(crate::search::events::Event::Settings(set.join(" ")));
    }
    Ok(s)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A tree's record reads back into the settings it was written from
    /// (`of_tree`), every recorded setting off its default, fixed and float;
    /// the run's own settings (the region grid among them) come from the
    /// run.
    #[test]
    fn a_record_reads_back() {
        let dir = std::env::temp_dir().join(format!("celeste-settings-back-{}", std::process::id()));
        let lvl = crate::abstraction::Level::parse("r0sxf").expect("a level");
        let run = Settings { threads: Some(3), region: Some((8, 6)), phases: true, ..Settings::default() };
        let all = Settings { room: (6, 2), win_at: Some((8, 10, 64, 64)), split_frame: true, category: Category::GemskipNodiag, loading_jank: Some(2), balloon_seeds: Some("0,1".into()), ..run.clone() };
        let float = Settings { arith: Arith::Float(FloatTool::Uct), loading_jank: None, category: Category::Onlydiag, ..all.clone() };
        for s in [Settings { threads: Some(3), ..run.clone() }, all, float] {
            let _ = std::fs::remove_dir_all(&dir);
            write(&Run::new(&s, lvl), &dir).expect("write");
            crate::storage::record::update(&dir, "level_minus_one", "off").expect("the filter's record");
            assert_eq!(of_tree(&dir, &run).expect("read back"), Run::new(&s, lvl));
        }
        // Level -1's H: frames on the command line, steps in the record (two
        // a frame under the split frame).
        let split = Settings { split_frame: true, level_minus_one: Some(84), ..run.clone() };
        assert_eq!(crate::prune::MinusOne::of(&split).map(|m| m.h), Some(168));
        let _ = std::fs::remove_dir_all(&dir);
        write(&Run::new(&split, lvl), &dir).expect("write");
        for (record, back) in [("h 168 table 0", Ok(Some(84))), ("h 167 table 0", Err("no whole frame"))] {
            crate::storage::record::update(&dir, "level_minus_one", record).expect("the filter's record");
            match (of_tree(&dir, &run), back) {
                (Ok(tree), Ok(want)) => assert_eq!(tree.settings.level_minus_one, want),
                (Err(e), Err(why)) => assert!(e.to_string().contains(why), "{e}"),
                (got, want) => panic!("{record:?}: {:?}, wanted {want:?}", got.map(|t| t.settings.level_minus_one)),
            }
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A process runs only under a memory cap: its cgroup's, or an
    /// ancestor's, finite `memory.max`.
    #[test]
    fn a_run_without_a_memory_cap_is_refused() {
        let root = std::env::temp_dir().join(format!("celeste-cgroup-{}", std::process::id()));
        let scope = root.join("user.slice/run.scope");
        std::fs::create_dir_all(&scope).expect("mkdir");
        let own = "0::/user.slice/run.scope\n";
        for (slice, run, ok) in [("max", "max", false), ("max", "2147483648", true), ("8589934592", "max", true)] {
            std::fs::write(root.join("user.slice/memory.max"), format!("{slice}\n")).expect("write");
            std::fs::write(scope.join("memory.max"), format!("{run}\n")).expect("write");
            assert_eq!(capped(own, &root).is_ok(), ok, "slice {slice}, scope {run}");
        }
        assert!(capped("1:name=systemd:/x\n", &root).is_err(), "no cgroup v2 line");
        let _ = std::fs::remove_dir_all(&root);
    }

    /// The record round-trips; every differing setting is named; a tree
    /// without a record is refused; what never changes a tree is not in it.
    #[test]
    fn a_tree_is_refused_under_other_settings() {
        let dir = std::env::temp_dir().join(format!("celeste-settings-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("mkdir");
        let lvl = |l: &str| crate::abstraction::Level::parse(l).expect("a level");
        let sample = Settings { room: (6, 2), category: Category::Hundred, loading_jank: Some(2), ..Settings::default() };
        let e = check(&Run::new(&sample, lvl("r0sxf")), &dir).expect_err("no record");
        assert!(e.to_string().contains("has no record"), "{e}");
        write(&Run::new(&sample, lvl("r0sxf")), &dir).expect("write");
        check(&Run::new(&sample, lvl("r0sxf")), &dir).expect("the same settings");
        let harmless = Settings { threads: Some(3), level_minus_one: Some(94), phases: true, ..sample.clone() };
        check(&Run::new(&harmless, lvl("r0sxf")), &dir).expect("threads, level -1 and --phases are not a tree's settings");
        let other = Settings { category: Category::Any, split_frame: true, win_at: Some((8, 8, 64, 64)), ..sample.clone() };
        let e = check(&Run::new(&other, lvl("r0sx")), &dir).expect_err("other settings").to_string();
        for k in ["category: the tree's 100, this run's any", "split_frame: the tree's 0, this run's 1", "win_at: the tree's none, this run's 8..8,64..64", "level: the tree's r0sxf, this run's r0sx"] {
            assert!(e.contains(k), "{k} not in {e}");
        }
        assert!(!e.contains("room:"), "{e}");
        // The arithmetic: a fixed record has no line for it; either way
        // across is refused.
        assert!(!sample.recorded("r0sxf").iter().any(|(k, _)| *k == "arith"));
        let float = Settings { arith: Arith::Float(FloatTool::Uct), ..sample.clone() };
        let e = check(&Run::new(&float, lvl("r0sxf")), &dir).expect_err("a float run on a fixed tree").to_string();
        assert!(e.contains("arith: the tree's (missing), this run's float-uct"), "{e}");
        write(&Run::new(&float, lvl("r0sxf")), &dir).expect("write");
        let e = check(&Run::new(&sample, lvl("r0sxf")), &dir).expect_err("a fixed run on a float tree").to_string();
        assert!(e.contains("arith: in the tree's record"), "{e}");
        // A reader that is not the run (the UI export) reads it back.
        assert_eq!(recorded_arith(&dir).expect("a record"), Arith::Float(FloatTool::Uct));
        write(&Run::new(&sample, lvl("r0sxf")), &dir).expect("write");
        assert_eq!(recorded_arith(&dir).expect("a record"), Arith::Fixed);
        // The kernels' region grid is no tree's setting: a tree is the same
        // under every grid (plans/correctness.md C14), read and extended
        // under any.
        assert!(!sample.recorded("r0sxf").iter().any(|(k, _)| *k == "region"));
        check(&Run::new(&Settings { region: None, ..sample.clone() }, lvl("r0sxf")), &dir).expect("another grid");
        // A line that is no setting is refused.
        crate::storage::record::update(&dir, "storage_region", "8").expect("write");
        let e = check(&Run::new(&sample, lvl("r0sxf")), &dir).expect_err("an unknown line").to_string();
        assert!(e.contains("storage_region: in the tree's record, not a setting"), "{e}");
        let _ = std::fs::remove_dir_all(&dir);
    }
}
