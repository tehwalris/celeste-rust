//! LEVEL -1 (plans/level-minus-one.md): a lower bound on the frames to a win
//! from each (heap shape, player cell) of the start room, the search's
//! filter (`--level-minus-one H`: a row at step t is dropped where t + d >
//! H). The table (`CostToGo`), built (`build`) or read back: from its cache
//! (`table`), or a tree's own (`tree_table`).

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};

use anyhow::{anyhow, ensure, Result};
use celeste_core::arith::Fixed;

use crate::settings::Settings;
use crate::storage::cells::{block_cells, cell_xy};
use crate::storage::file;

mod build;

/// THE LEVEL -1 FILTER's table (`prune::MinusOne`): per (block shape hash,
/// player cell), a lower bound on the frames to an exit (plans/level-minus-one.md
/// "Why it is sound").
pub struct CostToGo {
    /// Fx, not SipHash: probed per emitted row (`UnitSink::minus_one_drop`).
    /// Every iteration sorts first (`fingerprint`, `save`).
    d: rustc_hash::FxHashMap<(u64, i16, i16), u32>,
    /// The start state's d: no exit is sooner than this.
    pub start_d: u32,
    /// The step its moving platforms' tuples were enumerated to
    /// (`build::settle`): it judges horizons up to that step alone. `None`:
    /// every horizon (no platforms; a tree's own table, judged at the tree's
    /// horizon).
    bound: Option<u32>,
}

impl CostToGo {
    pub fn len(&self) -> usize {
        self.d.len()
    }

    /// A hash of every entry and the start's d (equal hashes filter alike):
    /// `mix64` folded over the start's d and the entries in order, stable
    /// across builds and toolchains (a tree records it).
    pub fn fingerprint(&self) -> u64 {
        fingerprint_of(self.start_d, &self.entries())
    }

    /// Its entries `(shape hash, x, y, d)`, sorted.
    fn entries(&self) -> Vec<(u64, i16, i16, u32)> {
        let mut es: Vec<(u64, i16, i16, u32)> = self.d.iter().map(|(&(h, x, y), &v)| (h, x, y, v)).collect();
        es.sort_unstable();
        es
    }

    /// Is a row provably unable to exit by `horizon`? Only table nodes are
    /// refused; a row outside the window the table's soundness assumes a
    /// player never leaves (`build::WINDOW`) panics, as does a horizon past
    /// the table's `bound`.
    pub fn too_late(&self, shape: u64, cell: u32, frame: u32, horizon: u32) -> bool {
        if let Some(b) = self.bound {
            assert!(horizon <= b, "level -1: a table built for step {b} judges a row against step {horizon}: its moving platforms' tuples past step {b} were never enumerated");
        }
        let Some((x, y)) = cell_xy(cell).filter(|(x, _)| *x < 128) else { return false };
        let window = build::WINDOW.0 as i32..=build::WINDOW.1 as i32;
        assert!(window.contains(&x) && window.contains(&y), "level -1 filter: a row of shape {shape:#x} at ({x}, {y}), frame {frame}, lies outside the window {window:?} the table assumes a player never leaves");
        self.d_of(shape, cell).is_some_and(|d| frame.saturating_add(d) > horizon)
    }

    /// A row's d (`u32::MAX`: no exit), `None` where the table has no node
    /// (no player cell, outside the room, a shape or cell never reached).
    pub fn d_of(&self, shape: u64, cell: u32) -> Option<u32> {
        let (x, y) = cell_xy(cell).filter(|(x, _)| *x < 128)?;
        self.d.get(&(shape, x as i16, y as i16)).copied()
    }
}

/// The filter's horizon in search steps (`--level-minus-one H`, `Clock`).
fn steps(s: &Settings) -> Option<u32> {
    s.level_minus_one.map(|h| s.clock().steps(h))
}

/// THE LEVEL -1 TABLE of the start room, the one builder: built or read
/// from `cache_file` once per process and key, on a big-stack thread;
/// leaked (a process holds 1-2). A room with moving platforms has a table
/// per horizon (`--level-minus-one H`, `CostToGo::bound`).
pub fn table(s: &Settings) -> Result<&'static CostToGo> {
    // In doubles `move`'s remainder is not proven to stay in its range: no
    // fact says so (`build::cone`'s remainder is 16.16's), and the table does
    // not assume it.
    ensure!(
        s.arith == crate::settings::Arith::Fixed,
        "level -1 is built in 16.16 only: in {} the remainder's range is not proven (search without --level-minus-one)",
        s.arith
    );
    static TABLES: std::sync::Mutex<Vec<(String, &'static CostToGo)>> = std::sync::Mutex::new(Vec::new());
    let key = s.cart_key();
    let mut tables = TABLES.lock().unwrap();
    if let Some((_, t)) = tables.iter().find(|(k, t)| *k == key && t.bound.is_none_or(|b| Some(b) == steps(s))) {
        return Ok(t);
    }
    let t = std::time::Instant::now();
    let owned = s.clone();
    let table = std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(move || cached(&owned))
        .expect("spawn the level -1 builder")
        .join()
        .map_err(|p| anyhow!("the level -1 builder panicked: {}", p.downcast_ref::<String>().map(String::as_str).or_else(|| p.downcast_ref::<&str>().copied()).unwrap_or("?")))??;
    eprintln!("[level -1] table ready in {:.1} s: the start state's d = {}", t.elapsed().as_secs_f64(), table.start_d);
    super::events::record(super::events::Event::LevelMinusOne(t.elapsed().as_secs_f64()));
    let table: &'static _ = Box::leak(Box::new(table));
    tables.push((key, table));
    Ok(table)
}

/// The table under `s`: cached for every horizon, or for this one (a room
/// with moving platforms), else built and cached under the one it serves.
fn cached(s: &Settings) -> Result<CostToGo> {
    for bound in std::iter::once(None).chain(steps(s).map(Some)) {
        let path = cache_file(s, bound)?;
        match CostToGo::load(&path) {
            Ok(Some(t)) => {
                eprintln!("[level -1] table read from {} ({} entries)", path.display(), t.len());
                super::events::record(super::events::Event::LevelMinusOneRead);
                return Ok(CostToGo { bound, ..t });
            }
            Ok(None) => {}
            Err(e) => eprintln!("[level -1] the cached table {} is unreadable ({e:#}): building it", path.display()),
        }
    }
    let t = build::build(s, steps(s))?;
    let path = cache_file(s, t.bound)?;
    match t.save(&path) {
        Ok(()) => eprintln!("[level -1] table cached at {}", path.display()),
        Err(e) => eprintln!("[level -1] could not cache the table at {} ({e:#})", path.display()),
    }
    Ok(t)
}

/// The table cache's format (its names' key; a file's own format is the
/// container's: `storage::file`); bump it when what a file holds changes.
const CACHE_FORMAT: u32 = 3;

/// The cached table of `s` (of one horizon, its step `bound`: a room with
/// moving platforms), named by all it is a function of: every source file
/// (`ALL_SOURCES`: the builder calls the frame's win, the replay and the
/// concrete search, which the kernels' sources leave out), the program
/// under the settings, and the settings themselves but the threads, the
/// filter's horizon and the diagnostics (`Settings::cart_key`).
fn cache_file(s: &Settings, bound: Option<u32>) -> Result<PathBuf> {
    use crate::compiled::cache::name_of;
    let program = crate::trace::cart::program(s)?;
    let name = name_of((CACHE_FORMAT, (env!("ALL_SOURCES"), cfg!(debug_assertions)), program.code, program.start, s.cart_key(), s.room, bound));
    let step = bound.map_or(String::new(), |b| format!("s{b}_"));
    Ok(PathBuf::from(format!("/var/tmp/celeste-l1-cache/room{}_{}_{step}{name}.bin", s.room.0, s.room.1)))
}

/// A tree's own table, beside its record (`TreeL1`): the table its
/// frames were filtered by, whatever binary extends or reads the tree.
pub(crate) const TABLE_FILE: &str = "l1-table.bin";

/// The tree `dir`'s own table (`TABLE_FILE`), its fingerprint `fp` (the
/// tree record's) checked; once per process and table.
pub(crate) fn tree_table(dir: &Path, fp: u64) -> Result<&'static CostToGo> {
    static TABLES: std::sync::Mutex<Vec<(u64, &'static CostToGo)>> = std::sync::Mutex::new(Vec::new());
    let mut tables = TABLES.lock().unwrap();
    if let Some((_, t)) = tables.iter().find(|(f, _)| *f == fp) {
        return Ok(t);
    }
    let path = dir.join(TABLE_FILE);
    let t = CostToGo::load(&path)?.ok_or_else(|| anyhow!("{}: the tree is filtered by level -1 (table {fp:016x}) but holds no table", path.display()))?;
    ensure!(t.fingerprint() == fp, "{}: the table's fingerprint {:016x} is not the tree's {fp:016x}", path.display(), t.fingerprint());
    eprintln!("[level -1] the tree's table: {} ({} entries)", path.display(), t.len());
    let t: &'static CostToGo = Box::leak(Box::new(t));
    tables.push((fp, t));
    Ok(t)
}

/// The table files' magic (`storage::file`).
const MAGIC: &[u8; 4] = b"C8L1";

/// A table file's header: the start's d, the entries sorted, the
/// fingerprint (`CostToGo::fingerprint`).
#[derive(serde::Serialize, serde::Deserialize)]
struct TableHead {
    start_d: u32,
    entries: Vec<(u64, i16, i16, u32)>,
    fingerprint: u64,
}

fn fingerprint_of(start_d: u32, entries: &[(u64, i16, i16, u32)]) -> u64 {
    use celeste_engine::runtime2::mix64;
    entries.iter().fold(mix64(start_d as u64 ^ (entries.len() as u64) << 32), |h, &(s, x, y, d)| mix64(mix64(h ^ s) ^ (x as u16 as u64) << 48 ^ (y as u16 as u64) << 32 ^ d as u64))
}

impl CostToGo {
    /// The table at `path`, `None` when there is none; its `bound` the
    /// reader's to set (a file does not record it: its cache name does, a
    /// tree's record its horizon).
    fn load(path: &Path) -> Result<Option<CostToGo>> {
        if !path.exists() {
            return Ok(None);
        }
        let m = file::Mapped::open(path, *MAGIC, file::FORMAT_VERSION, "a level -1 table")?;
        m.ends_at(0)?;
        let h: TableHead = m.header()?;
        ensure!(h.entries.windows(2).all(|w| w[0] < w[1]), "{}: the entries are not sorted", path.display());
        ensure!(fingerprint_of(h.start_d, &h.entries) == h.fingerprint, "{}: the fingerprint does not match the entries", path.display());
        let d = h.entries.iter().map(|&(s, x, y, v)| ((s, x, y), v)).collect();
        Ok(Some(CostToGo { d, start_d: h.start_d, bound: None }))
    }

    /// Write the table to `path`, atomically even beside another process
    /// writing the same cache file (through a name of its own).
    fn save(&self, path: &Path) -> Result<()> {
        let entries = self.entries();
        let head = TableHead { start_d: self.start_d, fingerprint: fingerprint_of(self.start_d, &entries), entries };
        let mut own = path.as_os_str().to_owned();
        own.push(format!(".{}", std::process::id()));
        let own = PathBuf::from(own);
        file::write(&own, *MAGIC, file::FORMAT_VERSION, &head, |_| Ok(()))?;
        std::fs::rename(&own, path)?;
        Ok(())
    }

    /// Save it as the tree `dir`'s own (`TABLE_FILE`).
    pub(crate) fn save_in(&self, dir: &Path) -> Result<()> {
        self.save(&dir.join(TABLE_FILE))
    }
}

/// A KNOWN SOLUTION against the table (`rewrite l1 check`): `inputs`
/// replayed (`search::replay`: every `rnd` leaf, the run's seeds), every
/// state checked, and one on a lineage that exits that the table calls too
/// late for the exit `horizon` (a FRAME) makes the table UNSOUND: an error.
/// The replay, the table's d and the forward's filter count search STEPS
/// (two a frame under `--split-frame`: `settings::Clock`), so the horizon
/// is judged in steps, as the forward's filter judges it (`TreeL1::drops`).
/// The table is the search's at that horizon (`--level-minus-one H`). The
/// report, a line per step.
pub fn check_route(inputs: &[u8], horizon: u32, s: &Settings) -> Result<String> {
    use std::fmt::Write as _;
    let mut rep = String::new();
    ensure!(s.level_minus_one.is_none_or(|h| h == horizon), "the table is judged at the solution's exit frame {horizon}, not --level-minus-one {:?}", s.level_minus_one);
    let table = table(&Settings { level_minus_one: Some(horizon), ..s.clone() })?;
    let clock = s.clock();
    writeln!(rep, "[l1 check] table: {} entries, start d {}, fingerprint {:016x}", table.len(), table.start_d, table.fingerprint())?;
    let run = super::replay::Replay::<Fixed>::of(inputs, None, s)?;
    let (exit, won) = run.exit.as_ref().ok_or_else(|| anyhow!("the inputs never exit the room"))?;
    let on = run.on_a_win();
    let h = clock.steps(horizon);
    let (mut checked, mut unknown, mut late) = (0usize, 0usize, BTreeSet::new());
    for (f, layer) in run.layers.iter().enumerate() {
        let mut line = Vec::new();
        for ((_, b), &on) in layer.iter().zip(&on[f]) {
            let shape = b.shape_hash();
            for cell in block_cells(b)? {
                let at = cell_xy(cell);
                match table.d_of(shape, cell) {
                    None => {
                        unknown += 1;
                        line.push(format!("{at:?} not a table node"));
                    }
                    Some(d) => {
                        checked += 1;
                        let bad = table.too_late(shape, cell, f as u32, h);
                        if bad && on {
                            late.insert(f);
                        }
                        line.push(format!("{at:?} d {}{}", if d == u32::MAX { "inf".to_string() } else { d.to_string() }, if bad { " too late" } else { "" }));
                    }
                }
            }
        }
        writeln!(rep, "[l1 check] step {f} ({}): {}", clock.show(f as u32), line.join(", "))?;
    }
    writeln!(rep, "[l1 check] exit during frame {} (step {exit}; {} winning leaves)", clock.frame_of(*exit), won.len())?;
    writeln!(rep, "[l1 check] {checked} states checked, {unknown} not table nodes; on the exiting lineages TOO LATE for horizon f{horizon} (step {h}) at steps {late:?}")?;
    ensure!(late.is_empty(), "{rep}the level -1 table calls states of a known solution too late at steps {late:?}: UNSOUND");
    Ok(rep)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A table saved in a tree reads back as the tree's (its fingerprint
    /// checked against the record's); its fingerprint is a fixed function
    /// of its entries (pinned: a tree records it, and a toolchain's hasher
    /// must not move it).
    #[test]
    fn a_trees_table_reads_back_under_its_fingerprint() {
        let dir = crate::testutil::TestDir::new("l1-tree");
        let d: rustc_hash::FxHashMap<(u64, i16, i16), u32> = [((7, 3, -4), 12), ((7, 3, 5), u32::MAX), ((0x9e37_79b9_7f4a_7c15, -16, 140), 0)].into_iter().collect();
        let t = CostToGo { d: d.clone(), start_d: 49, bound: None };
        assert_eq!(t.fingerprint(), 0x8475_2014_f2ed_1e20);
        assert_ne!(CostToGo { d, start_d: 48, bound: None }.fingerprint(), t.fingerprint(), "the start's d counts");
        assert!(tree_table(&dir, t.fingerprint()).is_err(), "no table in the tree");
        t.save_in(&dir).expect("save");
        assert!(tree_table(&dir, t.fingerprint() ^ 1).is_err(), "another fingerprint than the record's");
        let back = tree_table(&dir, t.fingerprint()).expect("the tree's table");
        assert_eq!((&back.d, back.start_d), (&t.d, t.start_d));
    }

    /// IN DOUBLES THE TABLE IS REFUSED, before anything is traced: no fact
    /// keeps `move`'s remainder in its range there.
    #[test]
    fn a_float_table_is_refused() {
        let s = Settings { arith: crate::settings::Arith::Float(crate::settings::FloatTool::Uct), ..Default::default() };
        let e = table(&s).map(|_| ()).expect_err("a table in doubles");
        assert!(format!("{e:#}").contains("16.16 only"), "{e:#}");
    }

    /// ROOM (1,0)'s TABLE IS PROVEN and admits the known 99: every frame's
    /// model stays whole, the start's d is 44, and no state of the route is too
    /// late at f99 - while at f98, a horizon the route cannot meet, one is (the
    /// check is live).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s walk and the table, ~40 CPU-s"]
    fn room_10_table_is_proven_and_admits_its_known_route() {
        let s = Settings::default();
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = check_route(&inputs, 99, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("start d 44,"), "{rep}");
        let e = check_route(&inputs, 98, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }

    /// THE KNOWN ROUTE AGAINST A SPLIT TABLE: room (1,0) under
    /// `--split-frame` (the table's d, the replay and the forward's filter
    /// all in steps, two a frame), its any% 99 route judged at its exit frame.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s split walk and table, ~60 CPU-s"]
    fn a_split_rooms_known_route_is_judged_in_steps() {
        let s = Settings { room: (1, 0), split_frame: true, ..Default::default() };
        let inputs = crate::concrete::read_inputs("tas/room_1_0_exit_frame_99.txt").expect("the route");
        let rep = check_route(&inputs, 99, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("exit during frame 99 (step 198;"), "{rep}");
        let e = check_route(&inputs, 98, &s).expect_err("the route judged at f98");
        assert!(format!("{e:#}").contains("UNSOUND"), "{e:#}");
    }

    /// A PLATFORM ROOM'S TABLE IS PROVEN FOR ITS HORIZON: room (1,2)'s
    /// carries read `x - last`, a number at each of its platform's tuples.
    /// Without a horizon the table is refused, loudly; at f103 it admits the
    /// known 103 (the IL load's) with the start's d pinned; a horizon past
    /// the step its tuples reach panics.
    #[test]
    #[ignore = "pre-merge, ./check.sh all runs it: room (1,2)'s walk, tuples and reach, ~40 CPU-s"]
    fn a_platform_rooms_table_is_proven_for_its_horizon() {
        let s = Settings { room: (1, 2), ..Default::default() };
        let e = table(&s).map(|_| ()).expect_err("room (1,2) without a horizon");
        assert!(format!("{e:#}").contains("none is given"), "{e:#}");
        let inputs = crate::concrete::read_inputs("tas/room_1_2_exit_frame_103.txt").expect("the route");
        let rep = check_route(&inputs, 103, &s).unwrap_or_else(|e| panic!("{e:#}"));
        assert!(rep.contains("start d 45,"), "{rep}");
        let t = table(&Settings { level_minus_one: Some(103), ..s }).expect("the process's table");
        assert!(std::panic::catch_unwind(|| t.too_late(0, 0, 0, 104)).is_err(), "a horizon past its tuples");
    }
}
