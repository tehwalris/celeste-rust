//! THE SEARCH'S STATISTICS AS A RECORD (`<search-dir>/stats.jsonl`, an
//! event a line): what the estimate's profiles count
//! (`estimate::profile`), so nothing parses the log. Each event is
//! recorded where its log line is printed, kept for the process, and
//! written by the search before its `result.json` (a result implies its
//! statistics). A reader refuses a line it does not know.

use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};
use std::sync::Mutex;

use crate::compiled::KernelSet;
use crate::search::backward::ArcStats;
use crate::storage::stats::Stats;

/// One event of a search, in the order it happened.
#[derive(Clone, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub enum Event {
    /// The run's flags not at their defaults (`[settings]`).
    Settings(String),
    /// A kernel set built, or loaded from the kernel cache (`[asm build]`).
    Kernels(KernelSet),
    /// Level -1's table ready, in seconds (`[level -1] table ready`).
    LevelMinusOne(f64),
    /// Level -1's table read from its cache (before it is ready).
    LevelMinusOneRead,
    /// A forward's engine built before its wave, in seconds (`[warm]`).
    Warm(f64),
    /// A forward frame's statistics (`[fwd] fF`).
    Frame { frame: u32, stats: Stats },
    /// A level's forward done (`[search] level`): its spec, its wall.
    Level { spec: String, forward_s: f64 },
    /// A backward step (`[arc] fT`): its statistics.
    Arc { t: u32, stats: ArcStats },
    /// The backward's wall (`[arc] backward X s`).
    Backward(f64),
    /// W at the backward's end: its nodes and spans (`[arc] backward:`).
    W { nodes: u64, spans: u64 },
    /// The reach's wall (`[arc] reach X s`).
    Reach(f64),
    /// The known route's check's wall (`[known] level`).
    Known(f64),
    /// The concrete search begun (`[concrete] N nodes`).
    Concrete,
    /// Its depth-first try: steps, seconds.
    DepthFirst { steps: u64, s: f64 },
    /// A breadth-first layer `k`: its states before, the steps so far,
    /// seconds, the anonymous resident set after it (GB).
    Layer { k: u32, before: u64, steps_so_far: u64, s: f64, rss_gb: f64 },
    /// The memory at a phase boundary (`[mem]`, `metrics::mem_phase`), GB:
    /// the anonymous resident set, its peak since the last boundary, the
    /// file-backed pages.
    Mem { tag: String, anon_gb: f64, phase_peak_gb: f64, file_gb: f64 },
}

static EVENTS: Mutex<Vec<Event>> = Mutex::new(Vec::new());

/// `e`, recorded for this process.
pub(crate) fn record(e: Event) {
    EVENTS.lock().expect("the events").push(e);
}

pub fn path(dir: &Path) -> PathBuf {
    dir.join("stats.jsonl")
}

/// The process's events so far, written to `dir`.
pub(crate) fn write(dir: &Path) -> Result<()> {
    write_events(dir, &EVENTS.lock().expect("the events"))
}

/// `events` written to `dir` (atomically).
pub(crate) fn write_events(dir: &Path, events: &[Event]) -> Result<()> {
    let mut text = String::new();
    for e in events {
        text += &serde_json::to_string(e)?;
        text.push('\n');
    }
    let (p, tmp) = (path(dir), path(dir).with_extension("jsonl.tmp"));
    std::fs::write(&tmp, text).with_context(|| format!("writing {}", tmp.display()))?;
    std::fs::rename(&tmp, &p).with_context(|| format!("writing {}", p.display()))
}

/// The events of the search in `dir`.
pub fn read(dir: &Path) -> Result<Vec<Event>> {
    let p = path(dir);
    let text = std::fs::read_to_string(&p).with_context(|| format!("reading {} (a `rewrite search` directory records its statistics there)", p.display()))?;
    text.lines().enumerate().map(|(n, l)| serde_json::from_str(l).with_context(|| format!("{}:{}", p.display(), n + 1))).collect()
}
