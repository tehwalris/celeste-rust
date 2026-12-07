//! THE RUN'S SETTINGS: every setting of a run, from its COMMAND LINE
//! (`Settings`, the flags' struct), in ONE value (made by `startup`) that the
//! binary PASSES to what reads it: no global, no environment (`refuse_env`).
//! The kernel registry and the level -1 table, cached per process, are keyed
//! on them.
//!
//! ONE TABLE: the fields are the flags, and `rows` is every setting as text:
//! the tree's record (`recorded`), the startup log, the level -1 table's
//! cache key (`cart_key`), a record read back (`of_tree`).
//!
//! A `Run` is the settings and the level a forward, its engines and its tree
//! are at; a tree's record of it, and a binary's startup, are the search crate's
//! (`celeste_rust::settings`).

use anyhow::Result;
use clap::Parser;

/// The game's arithmetic (`--arith`): 16.16, or the float tools' doubles
/// with the tool (which decides the room's start and the seeds' meaning).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Arith {
    Fixed,
    Float(FloatTool),
}

/// `$body` with `$N` the type of `$arith`'s numbers (`Fixed`: `Pico8Num`,
/// `Float`: `LuaF64`): THE dispatch from a run's setting to the code
/// monomorphized for it.
#[macro_export]
macro_rules! with_arith {
    ($arith:expr, $N:ident => $body:expr) => {
        match $arith {
            $crate::settings::Arith::Fixed => {
                type $N = $crate::arith::Fixed;
                $body
            }
            $crate::settings::Arith::Float(_) => {
                type $N = $crate::arith::Float;
                $body
            }
        }
    };
}

/// The float tool a float run models (`--arith float-celia|float-uct`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, clap::ValueEnum)]
pub enum FloatTool {
    /// UniversalClassicTas: the room loaded alone (the IL load), the file's
    /// seeds set on its balloons and chests (`set_seeds`). A secondary
    /// report (plans/float.md).
    Uct,
    /// Celia, THE float tool (the community's): the room entered with its
    /// loading jank (`--loading-jank J`, by default its IL load's:
    /// `cart::celia_jank`), the seeds set after it (`init_seed_objs`,
    /// `set_seed`).
    Celia,
}

impl std::fmt::Display for Arith {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Arith::Fixed => write!(f, "fixed"),
            Arith::Float(FloatTool::Uct) => write!(f, "float-uct"),
            Arith::Float(FloatTool::Celia) => write!(f, "float-celia"),
        }
    }
}

/// THE CATEGORY (`--category`), as the tasdatabase names it: what wins a
/// room (100%: the exit with the berry), which dash starts are moves
/// (nodiag: no diagonal one, onlydiag: only diagonal ones; the forbidden
/// arm raises, so it is no move, exactly) and the dashes past the orb
/// (gemskip: the orb room won without the orb, one dash after it).
#[derive(Clone, Copy, Debug, PartialEq, Eq, clap::ValueEnum)]
pub enum Category {
    #[value(name = "any")]
    Any,
    #[value(name = "100")]
    Hundred,
    #[value(name = "nodiag")]
    Nodiag,
    #[value(name = "onlydiag")]
    Onlydiag,
    #[value(name = "gemskipany")]
    GemskipAny,
    #[value(name = "gemskip100")]
    Gemskip100,
    #[value(name = "gemskipnodiag")]
    GemskipNodiag,
}

impl Category {
    /// A room is won only with its berry taken.
    pub fn hundred(self) -> bool {
        matches!(self, Category::Hundred | Category::Gemskip100)
    }
    /// A dash may not start diagonal.
    pub fn nodiag(self) -> bool {
        matches!(self, Category::Nodiag | Category::GemskipNodiag)
    }
    /// A dash must start diagonal.
    pub fn onlydiag(self) -> bool {
        self == Category::Onlydiag
    }
    /// The orb room won without the orb; one dash after it.
    pub fn gemskip(self) -> bool {
        matches!(self, Category::GemskipAny | Category::Gemskip100 | Category::GemskipNodiag)
    }
}

impl std::str::FromStr for Category {
    type Err = String;
    /// A category by its tasdatabase name (as `--category` takes it).
    fn from_str(s: &str) -> std::result::Result<Self, String> {
        <Category as clap::ValueEnum>::from_str(s, false).map_err(|_| format!("{s:?} is not a category the search models (any, 100, nodiag, onlydiag, gemskipany, gemskip100, gemskipnodiag)"))
    }
}

impl std::fmt::Display for Category {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use clap::ValueEnum;
        f.write_str(self.to_possible_value().expect("no variant is skipped").get_name())
    }
}

/// THE FLAGS (every binary flattens them; `global`: given anywhere on a
/// `rewrite` command line), and the run's settings.
#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub struct Settings {
    // RECORDED in a tree.
    /// The game's arithmetic: `fixed` (PICO-8's 16.16, the real game), or
    /// the TAS tools' Lua doubles (plans/float.md): `float` or `float-celia`
    /// (Celia's float mode: its IL load's loading jank unless
    /// `--loading-jank` is given, its seeds), `float-uct`
    /// (UniversalClassicTas: the IL load, its seeds). Recorded where not
    /// `fixed`.
    #[arg(long, global = true, default_value = "fixed", value_parser = parse_arith)]
    pub arith: Arith,
    /// The start room "x,y".
    #[arg(long, global = true, default_value = "1,0", value_parser = |s: &str| pair::<i16>(s, "--room"))]
    pub room: (i16, i16),
    /// A synthetic win: the player at "x,y", or in "x0..x1,y0..y1" (a test
    /// configuration: a tree under it is another search), or `none`.
    #[arg(long, global = true, default_value = "none", value_parser = parse_win_at)]
    pub win_at: std::option::Option<(i16, i16, i16, i16)>,
    /// Two search steps a frame (the split cart, `Clock`).
    #[arg(long, global = true)]
    pub split_frame: bool,
    /// The category, as the tasdatabase names it (`Category`): `100` and
    /// `gemskip100` win a room only with its berry, `nodiag` and
    /// `gemskipnodiag` forbid a diagonal dash start, `onlydiag` a straight
    /// one, the `gemskip` ones skip the orb (one dash after it).
    #[arg(long, global = true, default_value = "any")]
    pub category: Category,
    /// The room as real play enters it: its loading frame from object J
    /// (`rewrite pico8 entry-jank`), or `none` (the IL load).
    #[arg(long, global = true, default_value = "none", value_parser = parse_jank)]
    pub loading_jank: std::option::Option<usize>,
    /// The start room's balloons' phases fixed, "s1,s2,..", or `none`.
    #[arg(long, global = true, default_value = "none", value_parser = parse_seeds)]
    pub balloon_seeds: std::option::Option<String>,
    // NOT recorded.
    /// The kernels' region grid "px,S" (px a multiple of 8, 1 <= S <= 7),
    /// or `off`. It specializes the kernels only: a tree is the same under
    /// every grid (measured, plans/correctness.md C14), so a run extends or
    /// reads one under any grid; one the kernels cannot be built on fails
    /// at their build.
    #[arg(long, global = true, default_value = "16,6", value_parser = parse_region)]
    pub region: std::option::Option<(i32, i32)>,
    /// The level -1 filter's horizon H, in game frames (the search's
    /// horizon; the tree records it in steps, as `prune::TreeL1`:
    /// `minus_one`).
    #[arg(long, global = true, value_parser = parse_minus_one)]
    pub level_minus_one: Option<u32>,
    /// The balloons' phases of the concrete phase only (a tasdatabase file's
    /// seeds): the witness is one real run under them.
    #[arg(long, global = true)]
    pub concrete_balloon_seeds: Option<String>,
    /// Worker threads (default: one per physical core).
    #[arg(long, global = true, value_parser = parse_threads)]
    pub threads: Option<usize>,
    /// The start room's CHESTS seeded by `--balloon-seeds` too, in 16.16,
    /// as the TAS tools seed them (each one's last shake draws its seed + 1:
    /// `trace::cart::tool_seeds`): a tool file replayed as the tools play it
    /// (`concrete::witness`), other runs under its seeds (`site::routes`).
    /// Not a flag, and never a tree's (`write` refuses it).
    #[arg(skip)]
    pub seed_chests: bool,
    /// DIAGNOSTIC: the wave workers' phase timings and the `[mem]` lines
    /// (no result changes; `bench frame` turns it on). The other checks are
    /// tools, not flags: `rewrite check ...`, `explain`, `gate`, the census.
    #[arg(long, global = true)]
    pub phases: bool,
}

/// The flags alone, parsed (the defaults; a record read back).
#[derive(Parser)]
pub struct Flags {
    #[command(flatten)]
    pub s: Settings,
}

impl Default for Settings {
    /// The flags' defaults.
    fn default() -> Self {
        Flags::parse_from(["settings"]).s
    }
}

/// One setting as text (`Settings::rows`): its key (the flag is `--key`,
/// `_` as `-`), its value as the flag takes it (a switch's "1" or "0"),
/// and whether a tree records it.
pub struct Row {
    pub key: &'static str,
    pub text: String,
    pub switch: bool,
    pub recorded: bool,
}

impl Row {
    /// The flag that gives it (none for a switch that is off).
    pub fn flag(&self) -> Vec<String> {
        let f = format!("--{}", self.key.replace('_', "-"));
        match (self.switch, self.text.as_str()) {
            (true, "1") => vec![f],
            (true, _) => vec![],
            (false, _) => vec![f, self.text.clone()],
        }
    }
}

impl Settings {
    /// THE TABLE: every setting as text, the recorded ones in the record's
    /// order (`arith`'s line goes after the level's, and only where not
    /// fixed: `recorded`).
    pub fn rows(&self) -> Vec<Row> {
        let none = |v: Option<String>| v.unwrap_or_else(|| "none".to_string());
        let row = |key, text, recorded| Row { key, text, switch: false, recorded };
        let switch = |key, on: bool, recorded| Row { key, text: u8::from(on).to_string(), switch: true, recorded };
        vec![
            row("room", format!("{},{}", self.room.0, self.room.1), true),
            row("win_at", none(self.win_at.map(|(x0, x1, y0, y1)| format!("{x0}..{x1},{y0}..{y1}"))), true),
            switch("split_frame", self.split_frame, true),
            row("region", none(self.region.map(|(px, s)| format!("{px},{s}"))), false),
            row("category", self.category.to_string(), true),
            row("loading_jank", none(self.loading_jank.map(|j| j.to_string())), true),
            row("balloon_seeds", none(self.balloon_seeds.clone()), true),
            row("arith", self.arith.to_string(), true),
            row("level_minus_one", none(self.level_minus_one.map(|h| h.to_string())), false),
            row("concrete_balloon_seeds", none(self.concrete_balloon_seeds.clone()), false),
            row("threads", none(self.threads.map(|t| t.to_string())), false),
            switch("phases", self.phases, false),
        ]
    }

    /// Setting `key`'s text, as the record holds it (`rows`; a prune's
    /// record line, `prune::Prune::record`).
    pub fn row(&self, key: &str) -> String {
        self.rows().into_iter().find(|r| r.key == key).unwrap_or_else(|| panic!("no setting {key:?}")).text
    }

    /// The settings the flags give, validated and resolved: Celia's loading
    /// jank by default its IL load's.
    pub fn resolved(mut self) -> Result<Settings> {
        if let Some((px, _)) = self.region {
            let side = crate::trace::walk::STORAGE_REGION;
            anyhow::ensure!(px % side == 0, "--region {px},..: a kernel region must hold whole storage regions ({side} px)");
        }
        anyhow::ensure!(
            !(self.arith == Arith::Float(FloatTool::Uct) && self.loading_jank.is_some()),
            "--arith float-uct loads a room alone: no --loading-jank (Celia models the jank: --arith float)"
        );
        if self.arith == Arith::Float(FloatTool::Celia) && self.loading_jank.is_none() {
            self.loading_jank = crate::trace::cart::celia_jank(self.room)?;
        }
        Ok(self)
    }

    /// The settings a CONCRETE run uses (the concrete searches, the known
    /// route's check, `l1 check`, the dual witness's replay): the balloons'
    /// phases fixed - `--concrete-balloon-seeds`, else `--balloon-seeds`,
    /// else, for a float tool (which always seeds), every seed 0 - and
    /// whether a concrete state keys through `search::concrete::lookup_view`
    /// (its balloons are seeded where the tree's hold the phase an interval).
    pub fn concrete(&self) -> (Settings, bool) {
        let float = matches!(self.arith, Arith::Float(_));
        let seeds = self.concrete_balloon_seeds.clone().or_else(|| self.balloon_seeds.clone()).or_else(|| float.then(String::new));
        let seeded = self.concrete_balloon_seeds.is_some() || (float && self.balloon_seeds.is_none());
        (Settings { balloon_seeds: seeds, ..self.clone() }, seeded)
    }

    /// The FLOAT half of a dual search (`search::dual`): these settings (the
    /// fixed half's) under the float tool `tool`, from the tool's own start:
    /// Celia's IL load's jank unless `jank` gives one, UCT's IL load.
    pub fn float_half(&self, tool: FloatTool, jank: Option<usize>) -> Result<Settings> {
        anyhow::ensure!(self.arith == Arith::Fixed, "the dual search's settings are the fixed half's (no --arith float)");
        let loading_jank = match tool {
            FloatTool::Celia => match jank {
                Some(j) => Some(j),
                None => crate::trace::cart::celia_jank(self.room)?,
            },
            FloatTool::Uct => {
                anyhow::ensure!(jank.is_none(), "UCT loads a room alone: no float loading jank");
                None
            }
        };
        Ok(Settings { arith: Arith::Float(tool), loading_jank, ..self.clone() })
    }

    /// Worker threads: `--threads`, else one per physical core (AVX-512
    /// units are shared by SMT siblings).
    pub fn threads(&self) -> usize {
        self.threads.unwrap_or_else(|| (std::thread::available_parallelism().map(|n| n.get()).unwrap_or(2) / 2).max(1))
    }

    /// The run's frames and search steps (`Clock`).
    pub fn clock(&self) -> Clock {
        Clock { per_frame: if self.split_frame { 2 } else { 1 } }
    }

    /// The room that means "won" (`game_runner::win_room` of `--room`).
    pub fn win_room(&self) -> (i16, i16) {
        crate::game_runner::win_room(self.room)
    }

    /// The kernels' region grid (`--region`; `None`: off).
    pub fn region_grid(&self) -> Option<crate::trace::walk::RegionGrid> {
        self.region.map(|(px, speed)| crate::trace::walk::RegionGrid { px, speed })
    }

    /// The record's lines, `(key, value)`, in a fixed order: what changes a
    /// tree. `level`: the tree's level spec.
    pub fn recorded(&self, level: &str) -> Vec<(&'static str, String)> {
        let rows = self.rows();
        let mut lines: Vec<(&'static str, String)> = rows.iter().filter(|r| r.recorded && r.key != "arith").map(|r| (r.key, r.text.clone())).collect();
        lines.push(("level", level.to_string()));
        if self.arith != Arith::Fixed {
            lines.push(("arith", self.arith.to_string()));
            // A float tree's balloons: the phase an interval unless seeded
            // (`trace::cart::program`).
            lines.push(("float_balloon_phase", (if self.balloon_seeds.is_some() { "seeded" } else { "interval" }).to_string()));
        }
        lines
    }

    /// What the cart (so the level -1 table) is a function of, besides the
    /// sources: the cache key of a level -1 table.
    pub fn cart_key(&self) -> String {
        let s: Vec<String> = self.recorded("").into_iter().filter(|(k, _)| *k != "level").map(|(k, v)| format!("{k}={v}")).collect();
        s.join(" ")
    }
}

/// A RUN: the settings and the level a forward, its engines, its tree and
/// its arc phase are at - one value, which each of them is checked against
/// (a tree's record, an engine's).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Run {
    pub settings: std::sync::Arc<Settings>,
    pub level: crate::abstraction::Level,
}

impl Run {
    pub fn new(settings: &Settings, level: crate::abstraction::Level) -> Run {
        Run { settings: std::sync::Arc::new(settings.clone()), level }
    }

    /// The start room's tiles.
    pub fn room(&self) -> &'static celeste_core::room::Room {
        celeste_core::room::Room::of(self.settings.room)
    }
}

/// `"a,b"` (`what` names it in a refusal).
pub fn pair<T: std::str::FromStr>(s: &str, what: &str) -> std::result::Result<(T, T), String> {
    let (a, b) = s.split_once(',').ok_or_else(|| format!("{what}: \"a,b\", not {s:?}"))?;
    let p = |t: &str| t.trim().parse::<T>().map_err(|_| format!("{what}: {t:?} is not a number"));
    Ok((p(a)?, p(b)?))
}

/// `--arith`: `fixed`, `float` (Celia's), `float-celia`, `float-uct`.
pub fn parse_arith(s: &str) -> std::result::Result<Arith, String> {
    match s {
        "fixed" => Ok(Arith::Fixed),
        "float" | "float-celia" => Ok(Arith::Float(FloatTool::Celia)),
        "float-uct" => Ok(Arith::Float(FloatTool::Uct)),
        _ => Err(format!("--arith: `fixed`, `float` (`float-celia`) or `float-uct`, not {s:?}")),
    }
}

/// `x,y` or `x0..x1,y0..y1` (inclusive) -> `(x0, x1, y0, y1)`; `none`.
fn parse_win_at(s: &str) -> std::result::Result<Option<(i16, i16, i16, i16)>, String> {
    if s == "none" {
        return Ok(None);
    }
    let (x, y) = s.split_once(',').ok_or_else(|| format!("--win-at: \"x,y\" or \"x0..x1,y0..y1\", not {s:?}"))?;
    let range = |t: &str| -> std::result::Result<(i16, i16), String> {
        let one = |u: &str| u.trim().parse::<i16>().map_err(|e| format!("--win-at: {u:?}: {e}"));
        let (lo, hi) = match t.split_once("..") {
            Some((lo, hi)) => (one(lo)?, one(hi)?),
            None => (one(t)?, one(t)?),
        };
        if lo > hi {
            return Err(format!("--win-at: {lo}..{hi} is empty"));
        }
        Ok((lo, hi))
    };
    let ((x0, x1), (y0, y1)) = (range(x)?, range(y)?);
    Ok(Some((x0, x1, y0, y1)))
}

/// `px,S` with px >= 1 and 1 <= S <= 7; `off` (`none`: the record's).
fn parse_region(s: &str) -> std::result::Result<Option<(i32, i32)>, String> {
    if s == "off" || s == "none" {
        return Ok(None);
    }
    let (px, sp) = pair::<i32>(s, "--region")?;
    if px < 1 || !(1..=7).contains(&sp) {
        return Err(format!("--region \"px,S\" with px >= 1 and 1 <= S <= 7, not {s:?}"));
    }
    Ok(Some((px, sp)))
}

/// An object index >= 1, or `none`.
fn parse_jank(s: &str) -> std::result::Result<Option<usize>, String> {
    match s {
        "none" => Ok(None),
        _ => match s.trim().parse::<usize>() {
            Ok(j) if j >= 1 => Ok(Some(j)),
            _ => Err(format!("--loading-jank: an object index >= 1 or `none`, not {s:?}")),
        },
    }
}

/// "s1,s2,..", or `none`.
fn parse_seeds(s: &str) -> std::result::Result<Option<String>, String> {
    Ok((s != "none").then(|| s.to_string()))
}

/// Worker threads, at least one.
fn parse_threads(s: &str) -> std::result::Result<usize, String> {
    match s.parse::<usize>() {
        Ok(n) if n >= 1 => Ok(n),
        _ => Err(format!("--threads: a count >= 1, not {s:?}")),
    }
}

/// "H" (H < 2^32 - 1). The forks' table's "H,S" is refused with a hint.
fn parse_minus_one(s: &str) -> std::result::Result<u32, String> {
    if s.contains(',') {
        return Err(format!("--level-minus-one {s}: the table has no speed bound any more: --level-minus-one H"));
    }
    match s.parse::<u32>() {
        Ok(h) if h != u32::MAX => Ok(h),
        _ => Err(format!("--level-minus-one {s}: not a horizon in frames")),
    }
}

/// The settings a `[settings]` line names (`startup`'s log: the flags not
/// at their defaults), resolved as `startup` resolves them.
pub fn from_logged(flags: &str) -> Result<Settings> {
    // A valued flag's value may be empty (`--concrete-balloon-seeds `): the
    // table says which flags take one.
    let switches: Vec<String> = Settings::default().rows().into_iter().filter(|r| r.switch).map(|r| format!("--{}", r.key.replace('_', "-"))).collect();
    let words: Vec<&str> = flags.split(' ').filter(|w| !w.is_empty()).collect();
    let mut args = vec!["settings".to_string()];
    let mut i = 0;
    while i < words.len() {
        let w = words[i];
        anyhow::ensure!(w.starts_with("--"), "a logged setting `{w}` is not a flag");
        if switches.iter().any(|s| s == w) {
            args.push(w.to_string());
            i += 1;
        } else {
            let value = words.get(i + 1).filter(|v| !v.starts_with("--")).copied();
            // A log of the forks' table names its speed bound (`H,S`): its H.
            let value = if w == "--level-minus-one" { value.map(|v| v.split(',').next().unwrap_or(v)) } else { value };
            args.push(format!("{w}={}", value.unwrap_or("")));
            i += if value.is_some() { 2 } else { 1 };
        }
    }
    Flags::try_parse_from(args)?.s.resolved()
}


/// FRAMES AND SEARCH STEPS (plans/architecture.md "The split frame"): a
/// game frame is `per_frame` search steps - 2 under `--split-frame` (part a
/// up to and including the player's move, part b the rest; step `2k` ends
/// frame `k`), else 1. Steps are the internal unit: the tree and its
/// files, the edges, W, the marks and level -1's recorded `H` count them
/// (a mid-frame state is a node of its own), as the flags named so do
/// (`--steps`, `--step`, `--from-step`, `--to-step`). The search's horizon
/// (`--frames`), `--level-minus-one`'s `H`, its bounds, witnesses and
/// `result.json` count frames. Every conversion is here.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Clock {
    pub per_frame: u32,
}

impl Default for Clock {
    /// A step a frame (no `--split-frame`).
    fn default() -> Self {
        Clock { per_frame: 1 }
    }
}

impl Clock {
    /// `frames` frames in steps.
    pub fn steps(self, frames: u32) -> u32 {
        frames * self.per_frame
    }
    /// The frame step `step` ends or is inside (a mid-frame step's frame
    /// is the one it completes).
    pub fn frame_of(self, step: u32) -> u32 {
        step.div_ceil(self.per_frame)
    }
    /// Does step `step` end a frame?
    pub fn boundary(self, step: u32) -> bool {
        step % self.per_frame == 0
    }
    /// Step `step` for a report: "frame F", or "mid-frame F".
    pub fn show(self, step: u32) -> String {
        if self.boundary(step) {
            format!("frame {}", step / self.per_frame)
        } else {
            format!("mid-frame {}", self.frame_of(step))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;


    /// A `[settings]` line reads back as the settings it logged: a valued
    /// flag with an empty value, a switch, values.
    #[test]
    fn a_logged_settings_line_reads_back() {
        let s = Settings { room: (6, 1), split_frame: true, loading_jank: Some(2), concrete_balloon_seeds: Some(String::new()), level_minus_one: Some(93), ..Settings::default() };
        let line: Vec<String> = s.rows().into_iter().zip(Settings::default().rows()).filter(|(a, d)| a.text != d.text).flat_map(|(a, _)| a.flag()).collect();
        let back = from_logged(&line.join(" ")).unwrap();
        assert_eq!(back.rows().iter().map(|r| r.text.clone()).collect::<Vec<_>>(), s.rows().iter().map(|r| r.text.clone()).collect::<Vec<_>>());
        assert_eq!(from_logged("--loading-jank 2 --concrete-balloon-seeds ").unwrap().concrete_balloon_seeds.as_deref(), Some(""));
        assert_eq!(from_logged("--room 5,3 --level-minus-one 79,5").unwrap().level_minus_one, Some(79), "a log of the forks' table: its H");
        assert!(from_logged("2").is_err());
    }
    fn parse(args: &[&str]) -> Result<Settings> {
        let mut v = vec!["x"];
        v.extend(args);
        Flags::try_parse_from(v).map_err(|e| anyhow::anyhow!("{e}"))?.s.resolved()
    }

    /// The flags parse into the settings and refuse what is malformed.
    #[test]
    fn flags_make_the_settings() {
        assert_eq!(parse(&[]).expect("defaults"), Settings::default());
        let s = parse(&["--room", "6,2", "--category", "100", "--loading-jank", "2", "--level-minus-one", "94", "--win-at", "8..10,64"]).expect("flags");
        assert_eq!((s.room, s.category, s.loading_jank, s.level_minus_one, s.win_at), ((6, 2), Category::Hundred, Some(2), Some(94), Some((8, 10, 64, 64))));
        assert!(parse(&["--level-minus-one", "94,5"]).unwrap_err().to_string().contains("no speed bound"), "the forks' table's flag");
        // Every category by its tasdatabase name, and what it means.
        let rules = |c: &str| {
            let c = parse(&["--category", c]).expect("a category").category;
            (c.to_string(), c.hundred(), c.nodiag(), c.onlydiag(), c.gemskip())
        };
        for (name, hundred, nodiag, onlydiag, gemskip) in [
            ("any", false, false, false, false),
            ("100", true, false, false, false),
            ("nodiag", false, true, false, false),
            ("onlydiag", false, false, true, false),
            ("gemskipany", false, false, false, true),
            ("gemskip100", true, false, false, true),
            ("gemskipnodiag", false, true, false, true),
        ] {
            assert_eq!(rules(name), (name.to_string(), hundred, nodiag, onlydiag, gemskip));
        }
        for bad in [&["--room", "6"][..], &["--region", "16,9"], &["--category", "hundred"], &["--category", "mindashes"], &["--hundred"], &["--loading-jank", "0"], &["--win-at", "9..8,1"], &["--threads", "0"], &["--region", "12,6"]] {
            assert!(parse(bad).is_err(), "{bad:?}");
        }
        assert_eq!(parse(&["--region", "off"]).expect("off").region, None);
        // Celia by default, from its IL load: room (1,0)'s J is room (0,0)'s
        // two objects; the first room has no jank; `--loading-jank` overrides.
        let celia = parse(&["--arith", "float"]).expect("float");
        assert_eq!((celia.arith, celia.loading_jank), (Arith::Float(FloatTool::Celia), Some(2)));
        assert_eq!(parse(&["--arith", "float", "--room", "0,0"]).expect("float").loading_jank, None);
        assert_eq!(parse(&["--arith", "float-celia", "--loading-jank", "5"]).expect("celia").loading_jank, Some(5));
        let uct = parse(&["--arith", "float-uct"]).expect("uct");
        assert_eq!((uct.arith, uct.loading_jank), (Arith::Float(FloatTool::Uct), None));
        for bad in [&["--arith", "double"][..], &["--arith", "float-pico8"], &["--arith", "float-uct", "--loading-jank", "2"]] {
            assert!(parse(bad).is_err(), "{bad:?}");
        }
    }
}
