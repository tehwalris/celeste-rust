//! `<search-dir>/result.json`: what `rewrite search` decided, as a
//! record, so nothing parses its log (the category runner, `export-ui`).
//! Written at every outcome, before the exit code says it; a run's start
//! removes the previous run's.

use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};

/// The record's format; a reader refuses another (2: the witness's path
/// and the marks record).
pub(crate) const FORMAT: u32 = 2;

pub(crate) fn path(checkpoint_dir: &Path) -> PathBuf {
    checkpoint_dir.join("result.json")
}

/// THE MARKS RECORD of a search in `dir`, written by its final level's arc
/// phase (`SearchResult::marks`) and read by the UIs' exports: `support` W's
/// support, each node with its last frame in W; `arc` the nodes reached inside
/// W from the start (`reach::inside_w`), each with the last frame it is reached
/// - marks files (`frame::save_marks`) in that tree's key space and arithmetic.
pub fn marks_path(dir: &Path, which: Marks) -> PathBuf {
    dir.join(match which {
        Marks::Support => "support.marks.bin",
        Marks::Arc => "arc.marks.bin",
    })
}

/// The two files of the marks record (`marks_path`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Marks {
    Support,
    Arc,
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, Default, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Verdict {
    /// A concrete win at the optimum (`optimal`, `witness`).
    Optimal,
    /// No win by the horizon at some level's arc phase: the optimum is past
    /// it. Under `--ceiling` an error (the exit code is non-zero).
    Refuted,
    /// The arc bound holds, but the exhaustive concrete search found no win
    /// by the horizon. Under `--ceiling` an error.
    NoConcreteWin,
    /// `--no-witness`: the last level's arc bound only.
    #[default]
    BoundOnly,
    /// The level -1 table could not be built (`error`): rerun without
    /// `--level-minus-one`. The exit code is non-zero.
    LevelMinusOneRefused,
}

/// One level of `--level`, in order.
#[derive(Serialize, Deserialize, Clone, Debug)]
pub struct LevelResult {
    pub spec: String,
    /// Its tree, under the search's directory (`level00`).
    pub dir: String,
    /// The forward's wall time in this run (0 for a reused tree), seconds.
    pub(crate) forward_s: f64,
    /// The tree's first win, in search steps.
    pub(crate) first_win: Option<u32>,
    /// The arc phase's bound, in frames (`None`: the horizon refuted).
    pub arc_bound: Option<u32>,
}

#[derive(Serialize, Deserialize, Clone, Debug, Default)]
pub struct SearchResult {
    pub(crate) format: u32,
    pub(crate) room: (i16, i16),
    /// `--level`, as given (`r0sxn,r0sx`).
    pub(crate) level: String,
    /// The horizon in frames, and whether it was a `--ceiling`.
    pub horizon: u32,
    pub ceiling: bool,
    /// Search steps per frame (2 under `--split-frame`): the trees, the
    /// first wins and the marks count steps.
    pub(crate) steps_per_frame: u32,
    /// The levels the search reached, in order.
    pub levels: Vec<LevelResult>,
    pub verdict: Verdict,
    /// The concrete optimum, frames.
    pub optimal: Option<u32>,
    /// Its inputs (`witness_file` holds them too).
    pub(crate) witness: Option<Vec<u8>>,
    pub witness_file: Option<String>,
    /// Its path: per frame from the start the player's cell
    /// (`storage::cells`; a dual witness's in the float half).
    pub(crate) witness_path: Option<Vec<u32>>,
    /// THE MARKS RECORD (`marks_path`): the tree its rows key into (a level's
    /// `dir`, its final level's: the last, or the one that refuted the
    /// horizon; a dual search's float half), when the search wrote it.
    pub(crate) marks: Option<String>,
    /// The search's wall time and peak resident set (`VmHWM`, GB).
    pub wall_s: f64,
    pub(crate) peak_gb: f64,
    /// Why the search stopped short (the level -1 refusal's error).
    pub error: Option<String>,
    /// A DUAL search's (`rewrite dual`; absent otherwise): `optimal` is the
    /// float half's exit (rule (b)), the levels' dirs under `fixed/`, `float/`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub dual: Option<DualResult>,
}

#[derive(Serialize, Deserialize, Clone, Debug)]
pub struct DualResult {
    /// The float half's arithmetic and tool (`float-celia`), and its start.
    pub(crate) float: String,
    pub(crate) float_loading_jank: Option<usize>,
    /// The frame real play (the fixed half) leaves on, with the witness.
    pub fixed_exit: Option<u32>,
}

/// Write `text` at `p`: a reader never sees a part of it.
pub(crate) fn write_atomic(p: &Path, text: &str) -> Result<()> {
    let mut tmp = p.as_os_str().to_owned();
    tmp.push(".tmp");
    std::fs::write(&tmp, text).and_then(|()| std::fs::rename(&tmp, p)).with_context(|| format!("writing {}", p.display()))
}

impl SearchResult {
    pub(crate) fn write(&self, checkpoint_dir: &Path) -> Result<()> {
        write_atomic(&path(checkpoint_dir), &(serde_json::to_string(self)? + "\n"))
    }

    pub(crate) fn read(checkpoint_dir: &Path) -> Result<Self> {
        let p = path(checkpoint_dir);
        let text = std::fs::read_to_string(&p).with_context(|| format!("reading {} (a `rewrite search` directory records its result there)", p.display()))?;
        let r: SearchResult = serde_json::from_str(&text).with_context(|| format!("parsing {}", p.display()))?;
        anyhow::ensure!(r.format == FORMAT, "{}: format {}, this binary reads {FORMAT}", p.display(), r.format);
        Ok(r)
    }
}
