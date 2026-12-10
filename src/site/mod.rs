//! THE PUBLIC SITE'S DATA (`rewrite site`, `ui/v2/`): per room a run and the
//! community's best replayed on a real PICO-8 as draw calls, and what the
//! search tried. Every frame is a game frame, counted from the room's load.
//!
//! `OUT/CAT/LEVEL.json` (`Replay`); where a search's tree was there to read,
//! what it tried, `LEVEL.heat.json`, `.field.gz`, `.probe.gz` and `.states.json`
//! (`heat`), and `LEVEL.routes.json` (`routes`); and `OUT/site.json` (`Site`),
//! made from them. OUT holds private runs and the game's graphics: never the
//! repository. What of it the public may see: `publish`.

mod heat;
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
    ours: Run,
    /// The community database's run.
    record: Option<Run>,
    /// `ours`' screens, hashed (`draws::Frame`): the page's renderer is
    /// checked against them (`npm run check`).
    screens: Vec<String>,
}

#[derive(Serialize)]
struct Run {
    /// The TAS file, as the database takes it.
    tas: String,
    /// Its length as the community counts it.
    frames: u32,
    /// Per frame from the room's load its draw calls (`draws`); the record's
    /// are its player's alone, and none where it is `ours` or does not run.
    draws: Vec<String>,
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
    /// Per category and level the run's frames, the record's, whether what
    /// the search tried is there, how many other runs as fast are, and the
    /// draw calls of the first frame with its player.
    runs: BTreeMap<&'static str, BTreeMap<i16, (u64, Option<u64>, bool, usize, String)>>,
}

/// The rooms of the game, the title aside.
const LEVELS: i16 = 31;

/// The file in real play (the category's boot chain): `screens`.
fn play(cat: Cat, level: i16, tas: &str) -> Result<(u32, Vec<draws::Frame>)> {
    let (seeds, inputs) = crate::concrete::parse_tas(tas)?;
    let mut r = pico8::Runner::new(None, None)?;
    r.draws = true;
    let lines = chain::chain(&r, cat, level, &seeds.unwrap_or_default(), &inputs, 1, false, false)?;
    screens(cat, &lines, level as usize)
}

/// The last of a chain's `rooms` rooms: its frames before the player's first,
/// its screens from the room's load to the exit (with the berry, in 100%).
fn screens(cat: Cat, lines: &[String], rooms: usize) -> Result<(u32, Vec<draws::Frame>)> {
    let (summary, exit) = chain::summary("boot", lines, rooms);
    let exit = exit.with_context(|| summary.clone())?;
    let num = |k: &str| -> Result<u32> { exit.get(k).and_then(|v| v.parse().ok()).with_context(|| format!("{summary}: no {k}")) };
    let (start, count) = (num("start")?, num("count")?);
    anyhow::ensure!(!cat.search()?.hundred() || exit.get("berry").is_some_and(|b| b == "true"), "{summary}: without the berry");
    let frames: Vec<draws::Frame> = draws::frames(lines)?.into_iter().filter(|f| f.f < start + count).collect();
    let first = frames.first().context("no frame drawn")?.f;
    Ok((start - first, frames))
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
    let (start, frames) = play(cat, level, &tas)?;
    let length = frames.len() as u32 - start;
    let record = match tasdb::published(cat, level)? {
        None => None,
        Some(theirs) if inputs(&theirs)? == inputs(&tas)? => Some(Run { tas: theirs.trim().to_string(), frames: length, draws: Vec::new() }),
        Some(theirs) => {
            let (s, frames) = play(cat, level, &theirs).context("the database's run")?;
            anyhow::ensure!(s == start, "the runs enter the room differently: {start} and {s} frames before the player's first");
            Some(Run { tas: theirs.trim().to_string(), frames: frames.len() as u32 - s, draws: frames.iter().map(|f| player(&f.calls)).collect() })
        }
    };
    eprintln!("[site] {cat} {level}: {length} frames, the database's {:?}", record.as_ref().map(|r| r.frames));
    let ours = Run { tas, frames: length, draws: frames.iter().map(|f| f.calls.clone()).collect() };
    write(&path(out, cat.name(), level, "json"), &Replay { map: map(), start, ours, record, screens: frames.into_iter().map(|f| f.screen).collect() })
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
    let cat = Cat::try_from(crate::search::tree::TreeDir::open(&tree, cfg)?.run.settings.category)?;
    let t = heat::heat(dir, &res, cfg.threads())?;
    let to = |ext: &str| path(out, cat.name(), tasdb::level_of(res.room), ext);
    save(&to("field.gz"), &t.field)?;
    save(&to("probe.gz"), &t.probe)?;
    write(&to("states.json"), &t.states)?;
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
            let heat = read(&path(out, cat, level, "heat.json"))?;
            if let Some(h) = &heat {
                let exit = r["screens"].as_array().map_or(0, |s| s.len() as u64 + 1);
                anyhow::ensure!(h["frames"] == exit, "{cat} {level}: the run leaves on frame {exit}, the search's record on {}", h["frames"]);
            }
            let (ours, start) = (&r["ours"], r["start"].as_u64().unwrap_or(0) as usize);
            // (A run that dashes at once freezes its first frames.)
            let poster = ours["draws"].as_array().and_then(|d| d.iter().skip(start).filter_map(|d| d.as_str()).find(|d| !d.is_empty()));
            let (Some(frames), Some(poster)) = (ours["frames"].as_u64(), poster) else { anyhow::bail!("{cat} {level}: no replay") };
            let routes = read(&path(out, cat, level, "routes.json"))?.map_or(0, |r| r["runs"].as_array().map_or(0, Vec::len));
            let tried = heat.is_some() && ["field.gz", "probe.gz", "states.json"].iter().all(|ext| path(out, cat, level, ext).exists());
            runs.entry(*cat).or_default().insert(level, (frames, r["record"]["frames"].as_u64(), tried, routes, poster.to_string()));
        }
    }
    write(&out.join("site.json"), &Site { sprites, flags: cart.flag_bytes()[..128].to_vec(), rooms: (1..=LEVELS).map(tiles).collect(), runs })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_frame_gives_its_player_and_a_file_its_run() {
        assert_eq!(player("r0,0,127,127,0;<;p8,12;s3,16,120;>;m8"), "p8,12;s3,16,120");
        assert_eq!((player("m8"), player("")), (String::new(), String::new()));
        assert_eq!(inputs("[0.5]0,16,0,2,0,0").expect("a file"), [0, 16, 0, 2]);
    }
}
