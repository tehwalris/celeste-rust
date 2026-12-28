//! THE PUBLIC SITE'S DATA (`rewrite site`, `ui/v2/`): per room a run and the
//! community's best replayed on a real PICO-8 as draw calls, and what the
//! search tried. Every frame is a game frame, counted from the room's load.
//!
//! `OUT/CAT/LEVEL.json` (`Replay`) and the screens it checks against,
//! `LEVEL.screens.json`; where a search's tree was there to read, what it
//! tried, `LEVEL.heat.json` and `.layers` (`heat`, `layers`), and
//! `LEVEL.routes.json` (`routes`); and `OUT/site.json` (`Site`), made from
//! them. The draw calls and the routes are small (`code`). OUT holds private
//! runs and the game's graphics: never the repository. What of it the public
//! may see: `publish`.

mod code;
mod coder;
mod heat;
mod layers;
pub(crate) mod marks;
mod publish;
mod routes;

pub use publish::publish;

use anyhow::{Context, Result};
use serde::Serialize;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use crate::search::result::SearchResult;
use crate::settings::Settings;
use crate::tools::tasdb::{self, Cat};
use crate::tools::{chain, draws, pico8, uploads};

/// The site's categories.
const CATEGORIES: &[&str] = &["any", "100"];

/// A room's runs.
#[derive(Serialize)]
struct Replay {
    /// `map`.
    map: String,
    /// The frames before the player's first: the clock is 0 at `start`.
    start: u32,
    /// How the room ends (`Goal`).
    goal: Goal,
    ours: Run,
    /// The community database's run.
    record: Option<Run>,
    /// The count the database lists for its run (`tasdb::listed`; none at
    /// the summit, which its tools cannot time), whatever `record` counts.
    listed: Option<u64>,
}

/// How a room ends: its player leaves it (`exit`), or at the summit, which
/// has no exit, touches the flag (`flag`). A run's last frame is the one
/// before its exit (which draws the next room), or the flag's own.
#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
enum Goal {
    Exit,
    Flag,
}

#[derive(Serialize)]
struct Run {
    /// The TAS file, as the database takes it.
    tas: String,
    /// Its length as the community counts it: from its player's first frame
    /// to the one it leaves the room during (at the summit: touches the flag).
    frames: u32,
    /// Per frame from the room's load its draw calls (`draws`), as their code
    /// (`code::frames`, base64); the record's are its player's alone, and
    /// none where it is `ours` or does not run.
    draws: String,
}

impl Run {
    fn new(tas: String, frames: u32, draws: &[String]) -> Result<Run> {
        Ok(Run { tas, frames, draws: code::base64(&code::frames(draws)?) })
    }
}

/// A run's draw calls (`Run::draws`) as JSON holds them.
fn draws(run: &serde_json::Value) -> Result<Vec<String>> {
    code::unframes(&code::unbase64(run["draws"].as_str().context("a run without its draws")?)?)
}

/// `site.json`: what the pages share, and which runs there are.
#[derive(Serialize)]
struct Site {
    /// `draws::graphics`.
    sprites: Vec<String>,
    /// Per tile its flags.
    flags: Vec<u8>,
    /// Per level its 16x16 tiles, two hex digits each.
    rooms: Vec<String>,
    /// The levels with a strawberry (`berries`): 100% plays the others as any%
    /// does. The game's, whatever runs are public.
    berries: Vec<i16>,
    /// Per category and level the run's frames, the record's, whether what
    /// the search tried is there, how many other runs as fast are, and the
    /// draw calls of the first frame with its player.
    runs: BTreeMap<&'static str, BTreeMap<i16, (u64, Option<u64>, bool, usize, String)>>,
}

/// The rooms of the game, the title aside.
const LEVELS: i16 = 31;

/// The file in real play (the category's boot chain): `screens`.
fn play(cat: Cat, level: i16, tas: &str) -> Result<Played> {
    let (seeds, inputs) = crate::concrete::parse_tas(tas)?;
    let mut r = pico8::Runner::new(None, None)?;
    r.draws = true;
    let lines = chain::chain(&r, cat, level, &seeds.unwrap_or_default(), &inputs, 1, false, false)?;
    screens(cat, &lines, level as usize)
}

/// A run's room as a chain played it.
struct Played {
    /// The frames before its player's first.
    start: u32,
    /// Its length as the community counts it (`Run::frames`).
    frames: u32,
    goal: Goal,
    /// From the room's load to its last frame (`Goal`).
    screens: Vec<draws::Frame>,
}

/// The last of a chain's `rooms` rooms, to its exit or its flag (with the
/// berry, in 100%).
fn screens(cat: Cat, lines: &[String], rooms: usize) -> Result<Played> {
    let (summary, exit) = chain::summary("boot", lines, rooms);
    let exit = exit.with_context(|| summary.clone())?;
    let num = |k: &str| -> Result<u32> { exit.get(k).and_then(|v| v.parse().ok()).with_context(|| format!("{summary}: no {k}")) };
    let (start, count) = (num("start")?, num("count")?);
    anyhow::ensure!(!cat.search()?.hundred() || exit.get("berry").is_some_and(|b| b == "true"), "{summary}: without the berry");
    let goal = if chain::at_flag(&exit) { Goal::Flag } else { Goal::Exit };
    let last = start + count - u32::from(goal == Goal::Exit);
    let screens: Vec<draws::Frame> = draws::frames(lines)?.into_iter().filter(|f| f.f <= last).collect();
    let first = screens.first().context("no frame drawn")?.f;
    Ok(Played { start: start - first, frames: count, goal, screens })
}

/// The player's part of a frame's draw calls.
fn player(calls: &str) -> String {
    calls.split_once('<').and_then(|(_, c)| c.split_once('>')).map_or("", |(c, _)| c.trim_matches(';')).to_string()
}

/// The game this build plays: its map and flags, hashed. A private map's data
/// says so wherever it is copied (`publish`).
fn map() -> String {
    let cart = &celeste_core::cart_data::CART;
    let bytes = cart.map_grid().iter().chain(cart.flag_bytes());
    format!("{:016x}", bytes.fold(0xcbf2_9ce4_8422_2325u64, |h, &b| (h ^ u64::from(b)).wrapping_mul(0x100_0000_01b3)))
}

/// A file's inputs less the blank ones at its end: the run it is.
fn inputs(tas: &str) -> Result<Vec<u8>> {
    let mut inputs = crate::concrete::parse_tas(tas)?.1;
    inputs.truncate(inputs.iter().rposition(|&b| b != 0).map_or(0, |i| i + 1));
    Ok(inputs)
}

/// The replay of `file` (`CAT/TASn.tas`) against the database's, to `out`.
fn replay(file: &Path, out: &Path) -> Result<()> {
    let (cat, level) = (uploads::cat_of(file, None)?, tasdb::level_of_file(file)?);
    let tas = std::fs::read_to_string(file)?.trim().to_string();
    let p = play(cat, level, &tas)?;
    // (At the summit both runs are timed to the flag, whatever the database lists.)
    let record = match tasdb::published(cat, level)? {
        None => None,
        Some(theirs) if inputs(&theirs)? == inputs(&tas)? => Some(Run::new(theirs.trim().to_string(), p.frames, &[])?),
        Some(theirs) => {
            let q = play(cat, level, &theirs).context("the database's run")?;
            anyhow::ensure!((q.start, q.goal) == (p.start, p.goal), "the runs enter the room differently or end it differently: {} and {} frames before the player's first, {:?} and {:?}", p.start, q.start, p.goal, q.goal);
            Some(Run::new(theirs.trim().to_string(), q.frames, &q.screens.iter().map(|f| player(&f.calls)).collect::<Vec<_>>())?)
        }
    };
    let listed = tasdb::listed(cat, level)?;
    eprintln!("[site] {cat} {level}: {} frames to its {:?}, the database's {:?} (listed {listed:?})", p.frames, p.goal, record.as_ref().map(|r| r.frames));
    let ours = Run::new(tas, p.frames, &p.screens.iter().map(|f| f.calls.clone()).collect::<Vec<_>>())?;
    // Our run's screens, hashed (`draws::Frame`): the page's renderer is
    // checked against them (`npm run check:v2`); the page needs none.
    let screens: Vec<String> = p.screens.into_iter().map(|f| f.screen).collect();
    write(&path(out, cat.name(), level, "screens.json"), &screens)?;
    write(&path(out, cat.name(), level, "json"), &Replay { map: map(), start: p.start, goal: p.goal, ours, record, listed })
}

/// THE REPLAYS of `files` (`CAT/TASn.tas`, in the database's format), `jobs`
/// at a time, and the site's index. One that fails is reported, the rest go on.
pub fn replays(files: &[PathBuf], out: &Path, jobs: usize) -> Result<()> {
    let failed = crate::par::map(files, jobs, |f| replay(f, out).map_err(|e| eprintln!("[site] {}: {e:#}", f.display())).is_err());
    index(out, draws::graphics()?)?;
    let n = failed.iter().filter(|f| **f).count();
    anyhow::ensure!(n == 0, "{n} of {} replays failed", files.len());
    Ok(())
}

/// WHAT THE SEARCH IN `dir` TRIED (`heat`), and the site's index.
pub fn heat(dir: &Path, out: &Path, cfg: &Settings) -> Result<()> {
    let res = SearchResult::read(dir)?;
    let tree = dir.join(&res.levels.first().context("a search without a level")?.dir);
    let run = crate::search::tree::TreeDir::open(&tree, cfg)?.run;
    let cat = Cat::try_from(run.settings.category)?;
    // (A win that is a place in the room, the summit's flag, is in the room.)
    let t = heat::heat(dir, &res, crate::frame::win_rect(&run.settings).is_some(), cfg.threads())?;
    let to = |ext: &str| path(out, cat.name(), tasdb::level_of(res.room), ext);
    save(&to("layers"), &t.layers)?;
    write(&to("heat.json"), &t.heat)?;
    index(out, draws::graphics()?)
}

/// OTHER RUNS AS FAST (`routes`) as the search in `dir` found, and the site's
/// index.
pub fn routes(dir: &Path, out: &Path, cfg: &Settings, jobs: usize) -> Result<()> {
    routes::routes(dir, out, cfg, jobs)?;
    index(out, draws::graphics()?)
}

fn path(out: &Path, cat: &str, level: i16, ext: &str) -> PathBuf {
    out.join(cat).join(format!("{level}.{ext}"))
}

fn write(path: &Path, value: &impl Serialize) -> Result<()> {
    save(path, serde_json::to_string(value)?.as_bytes())
}

/// Whole or not at all: the page and other exports read these files meanwhile.
fn save(path: &Path, bytes: &[u8]) -> Result<()> {
    let tmp = path.with_extension(format!("{}.tmp", std::process::id()));
    std::fs::create_dir_all(path.parent().expect("a directory"))?;
    std::fs::write(&tmp, bytes).with_context(|| format!("writing {}", tmp.display()))?;
    std::fs::rename(&tmp, path).with_context(|| format!("writing {}", path.display()))
}

/// A data file (`None`: not there).
fn read(p: &Path) -> Result<Option<serde_json::Value>> {
    p.exists().then(|| serde_json::from_str(&std::fs::read_to_string(p)?).with_context(|| format!("parsing {}", p.display()))).transpose()
}

/// The levels with a strawberry: an object that is or gives one (a fruit, a
/// flying one, a fake wall's, a chest's).
fn berries() -> Vec<i16> {
    const BERRY: [&str; 4] = ["fruit", "fly_fruit", "fake_wall", "chest"];
    (1..=LEVELS).filter(|&l| crate::trace::cart::room_objects(tasdb::room_of(l)).iter().any(|o| BERRY.contains(&o.kind))).collect()
}

/// `OUT/site.json` from the files there.
fn index(out: &Path, sprites: Vec<String>) -> Result<()> {
    let cart = &celeste_core::cart_data::CART;
    let tiles = |level: i16| -> String {
        let (x, y) = tasdb::room_of(level);
        (0..16).flat_map(|ty| (0..16).map(move |tx| (tx, ty))).map(|(tx, ty)| format!("{:02x}", cart.map_grid()[(y as usize * 16 + ty) * 128 + x as usize * 16 + tx])).collect()
    };
    let mut runs: BTreeMap<_, BTreeMap<_, _>> = Default::default();
    for cat in CATEGORIES {
        for level in 1..=LEVELS {
            let Some(r) = read(&path(out, cat, level, "json"))? else { continue };
            let ours = draws(&r["ours"]).with_context(|| format!("{cat} {level}"))?;
            let heat = read(&path(out, cat, level, "heat.json"))?;
            if let Some(h) = &heat {
                // The frame it ends during: an exit's is not drawn (`Goal`).
                let end = ours.len() as u64 + u64::from(r["goal"] != "flag");
                anyhow::ensure!(h["frames"] == end, "{cat} {level}: the run ends on frame {end}, the search's record on {}", h["frames"]);
            }
            let start = r["start"].as_u64().unwrap_or(0) as usize;
            // (A run that dashes at once freezes its first frames.)
            let poster = ours.into_iter().skip(start).find(|d| !d.is_empty());
            let (Some(frames), Some(poster)) = (r["ours"]["frames"].as_u64(), poster) else { anyhow::bail!("{cat} {level}: no replay") };
            let routes = read(&path(out, cat, level, "routes.json"))?.map_or(0, |r| r["runs"].as_u64().unwrap_or(0) as usize);
            let tried = heat.is_some() && path(out, cat, level, "layers").exists();
            runs.entry(*cat).or_default().insert(level, (frames, r["record"]["frames"].as_u64(), tried, routes, poster));
        }
    }
    write(&out.join("site.json"), &Site { sprites, flags: cart.flag_bytes()[..128].to_vec(), rooms: (1..=LEVELS).map(tiles).collect(), berries: berries(), runs })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The game's 18 strawberries are in these rooms, whatever runs are
    /// public: 100% shows a withheld one's room as without a run, not as
    /// without a berry.
    #[test]
    fn eighteen_rooms_have_a_strawberry() {
        assert_eq!(berries(), [1, 3, 4, 5, 7, 9, 12, 13, 14, 15, 17, 19, 23, 25, 26, 28, 29, 30]);
    }

    #[test]
    fn a_frame_gives_its_player_and_a_file_its_run() {
        assert_eq!(player("r0,0,127,127,0;<;p8,12;s3,16,120;>;m8"), "p8,12;s3,16,120");
        assert_eq!((player("m8"), player("")), (String::new(), String::new()));
        assert_eq!(inputs("[0.5]0,16,0,2,0,0").expect("a file"), [0, 16, 0, 2]);
    }
}
