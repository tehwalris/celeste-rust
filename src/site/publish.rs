//! WHAT THE PUBLIC MAY SEE (`rewrite site publish`): the page and the data of
//! the runs that are public already, in a new folder. A run is public when it
//! is, input by input and seed by seed, the file the community database
//! holds at this moment (blank inputs at its end aside); one that is not is
//! withheld WHOLE: its heat too (the places on record pace are the route), and
//! the other runs as fast.
//! Nothing overrides this, and data of any map but the released game's is
//! refused. Nothing is uploaded.

use anyhow::{ensure, Context, Result};
use serde_json::Value;
use std::path::Path;

use super::{index, inputs, map, path, read, CATEGORIES, LEVELS};
use crate::tools::tasdb::{self, Cat};

/// `map` of the released game.
const GAME: &str = "9c1254a9d80b7834";

/// A file as what it plays: its seeds, its inputs less the blank ones at its
/// end.
fn run(tas: &str) -> Result<(Vec<String>, Vec<u8>)> {
    Ok((crate::concrete::parse_tas(tas)?.0.unwrap_or_default(), inputs(tas)?))
}

/// Why a room's replay (or its `others`: heat, routes, states) may not be public;
/// `None`: it may. `published`: the database's file.
fn withheld(replay: &Value, others: &[Value], published: Option<&str>) -> Result<Option<&'static str>> {
    let of = |v: &Value| v["map"].as_str() == Some(GAME);
    if !of(replay) || !others.iter().all(of) {
        return Ok(Some("not the released game's map"));
    }
    let Some(published) = published else { return Ok(Some("the database has no run of this room")) };
    let public = |tas: &Value| -> Result<bool> { Ok(run(tas.as_str().context("a replay without its file")?)? == run(published)?) };
    if !public(&replay["ours"]["tas"])? {
        return Ok(Some("not the database's run"));
    }
    if !replay["record"].is_null() && !public(&replay["record"]["tas"])? {
        return Ok(Some("its ghost is not the database's run any more (replay it again)"));
    }
    Ok(None)
}

/// The public part of `data` to `out` (a new folder); `published`: the
/// database's file of a category's level.
fn build(data: &Path, out: &Path, sprites: Vec<String>, published: impl Fn(Cat, i16) -> Result<Option<String>>) -> Result<()> {
    let mut shown = 0;
    for cat in CATEGORIES {
        let dbcat: Cat = cat.parse().map_err(|e: String| anyhow::anyhow!(e))?;
        for level in 1..=LEVELS {
            let files = ["json", "heat.json", "routes.json", "states.json", "field.gz", "probe.gz"].map(|ext| path(data, cat, level, ext));
            let Some(replay) = read(&files[0])? else { continue };
            let others: Vec<Value> = [read(&files[1])?, read(&files[2])?, read(&files[3])?].into_iter().flatten().collect();
            if let Some(why) = withheld(&replay, &others, published(dbcat, level)?.as_deref())? {
                println!("WITHHELD {cat} {level}: {why}");
                continue;
            }
            shown += 1;
            for file in files.iter().filter(|f| f.exists()) {
                let to = out.join(cat).join(file.file_name().expect("a name"));
                std::fs::create_dir_all(to.parent().expect("a directory"))?;
                std::fs::copy(file, &to)?;
            }
        }
    }
    println!("{shown} runs are public");
    index(out, sprites)
}

/// THE PUBLIC FOLDER `out`, which must not exist: the built page `page` and the
/// public part of `data`, against the database fetched now.
pub fn publish(data: &Path, page: &Path, out: &Path) -> Result<()> {
    ensure!(map() == GAME, "this build plays another map than the released game's: nothing of it is public");
    ensure!(!out.exists(), "{}: there already (a public folder is made new, so nothing is left in it)", out.display());
    ensure!(page.join("index.html").exists(), "{}: no built page (npm run build:v2)", page.display());
    ensure!(!page.join("data").exists(), "{}: a page with data beside it (private runs?); give the built one", page.display());
    tasdb::fetch().context("the community database as it is now")?;
    crate::tools::love::copy_dir(page, out)?;
    build(data, &out.join("data"), crate::tools::draws::graphics()?, tasdb::published)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn replay(tas: &str, record: Option<&str>) -> Value {
        json!({ "map": GAME, "start": 0, "screens": ["0", "0"], "ours": { "tas": tas, "frames": 2, "draws": ["r0,0,127,127,0", "m2"] }, "record": record.map(|t| json!({ "tas": t, "frames": 2, "draws": [] })) })
    }

    /// Only the database's own file is public: not another input, seed or
    /// length, not a room it lacks, not a stale ghost, not another map.
    #[test]
    fn a_run_the_database_does_not_hold_is_withheld() {
        let file = "[0.5]0,16,2,2,0";
        let why = |r: &Value, h: Option<&Value>, db: Option<&str>| withheld(r, h.map_or(&[], std::slice::from_ref), db).expect("readable");
        assert_eq!(why(&replay(file, Some(file)), None, Some(file)), None);
        assert_eq!(why(&replay("[0.5]0,16,2,2", None), None, Some("[0.5]0,16,2,2,0,0,0\n")), None, "blank inputs at the end");
        for other in ["[0.5]0,16,2,2,1", "[0.5]0,16,2", "[0.5]0,0,16,2,2", "[0.25]0,16,2,2,0", "[]0,16,2,2,0", "[0.5]0,16,2,2,0,0,4"] {
            assert_eq!(why(&replay(other, None), None, Some(file)), Some("not the database's run"), "{other}");
        }
        assert!(why(&replay(file, None), None, None).is_some(), "the database has no file");
        assert!(why(&replay(file, Some("[0.5]0,16,2,1")), None, Some(file)).is_some(), "a ghost the database no longer holds");
        let mut mine = replay(file, None);
        mine["map"] = json!("feedfacefeedface");
        assert!(why(&mine, None, Some(file)).is_some() && why(&replay(file, None), Some(&json!({ "map": "feedfacefeedface" })), Some(file)).is_some(), "a private map");
        mine.as_object_mut().expect("an object").remove("map");
        assert!(why(&mine, None, Some(file)).is_some(), "a file that does not say its map");
        assert!(why(&replay(file, None), Some(&json!({})), Some(file)).is_some(), "a heat that does not");
        assert!(withheld(&json!({ "map": GAME }), &[], Some(file)).is_err(), "no file to compare");
    }

    /// A withheld run leaves nothing in the folder: no replay, no heat, no
    /// other run as fast, no line of the index.
    #[test]
    fn a_withheld_run_leaves_no_trace() {
        let dir = crate::testutil::TestDir::new("site-publish");
        let (data, out) = (dir.join("data"), dir.join("public"));
        let (public, private) = ("[]0,16,2", "[]0,16,34");
        for (level, tas) in [(3, public), (7, private)] {
            super::super::write(&path(&data, "100", level, "json"), &replay(tas, None)).unwrap();
            super::super::write(&path(&data, "100", level, "heat.json"), &json!({ "map": GAME, "frames": 3, "left": [1, 1, 1] })).unwrap();
            super::super::write(&path(&data, "100", level, "routes.json"), &json!({ "map": GAME, "runs": [{ "tas": tas }] })).unwrap();
            super::super::write(&path(&data, "100", level, "states.json"), &json!({ "map": GAME, "frames": [] })).unwrap();
            super::super::save(&path(&data, "100", level, "field.gz"), &[0x0b, 0xad]).unwrap();
            super::super::save(&path(&data, "100", level, "probe.gz"), &[0x0b, 0xad]).unwrap();
        }
        build(&data, &out, vec![], |_, _| Ok(Some(public.to_string()))).unwrap();
        let mut files: Vec<String> = std::fs::read_dir(out.join("100")).unwrap().map(|e| e.unwrap().file_name().into_string().unwrap()).collect();
        files.sort();
        assert_eq!(files, ["3.field.gz", "3.heat.json", "3.json", "3.probe.gz", "3.routes.json", "3.states.json"]);
        let site = read(&out.join("site.json")).unwrap().unwrap();
        assert_eq!(site["runs"]["100"].as_object().unwrap().keys().collect::<Vec<_>>(), ["3"]);
        // Nothing to compare with, nothing published.
        build(&data, &dir.join("none"), vec![], |_, _| Ok(None)).unwrap();
        assert!(!dir.join("none/100").exists());
        // A database that cannot be read stops the build.
        assert!(build(&data, &dir.join("failed"), vec![], |_, _| anyhow::bail!("offline")).is_err());
    }
}
