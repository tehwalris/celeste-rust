//! THE MEASUREMENTS of an estimate's run: every sample's raw timings and
//! counts, from which the model fits its costs (`plan::evaluate`). A run
//! can save them (`rewrite estimate run --save FILE`) and a later one
//! evaluate them again (`--measured FILE`) against other profiles or
//! another model, without measuring.

use serde::{Deserialize, Serialize};

use super::sample::{ArcRun, FrameRun};
use crate::storage::stats::{Registry, Stats, ALL};

/// One sampled forward frame: its stats by name (the registry's raw
/// units), its wall, the load, the hardware counts, the span peaks and the
/// visited set after it.
#[derive(Clone, Serialize, Deserialize)]
pub struct Frame {
    pub frame: u32,
    pub stats: Vec<(String, u64)>,
    pub wall_s: f64,
    pub load: f64,
    pub counts: Option<[u64; 4]>,
    pub peak_gb: (f64, f64),
    pub visited: (u64, u64),
}

impl Frame {
    pub fn of(f: &FrameRun) -> Frame {
        Frame { frame: f.frame, stats: ALL.iter().map(|&s| (s.name().to_string(), f.stats.get(s))).collect(), wall_s: f.wall_s, load: f.load, counts: f.counts, peak_gb: f.peak_gb, visited: f.visited }
    }

    /// As the sample ran it (a stat this binary's registry does not hold is
    /// refused: measurements of another registry).
    pub fn run(&self) -> anyhow::Result<FrameRun> {
        let mut stats = Stats::new(true);
        for (name, v) in &self.stats {
            let s = ALL.iter().find(|s| s.name() == name).ok_or_else(|| anyhow::anyhow!("a measured stat `{name}` this binary does not have"))?;
            stats.set(*s, *v);
        }
        Ok(FrameRun { frame: self.frame, stats, counts: self.counts, wall_s: self.wall_s, load: self.load, peak_gb: self.peak_gb, visited: self.visited })
    }
}

/// A forward sample's measurements.
#[derive(Clone, Serialize, Deserialize)]
pub struct Forward {
    pub name: String,
    pub threads: usize,
    pub kernels_s: f64,
    #[serde(default)]
    pub cold_kernels_s: Option<f64>,
    pub load_s: f64,
    pub frames: Vec<Frame>,
    /// Its places, with the structures' sizes there.
    #[serde(default)]
    pub places: Vec<super::sample::Place>,
}

/// A backward sample's.
#[derive(Clone, Serialize, Deserialize)]
pub struct Backward {
    pub name: String,
    pub steps: Vec<ArcRun>,
    pub finish_s: f64,
    pub w: (u64, u64),
}

/// A concrete sample's.
#[derive(Clone, Serialize, Deserialize)]
pub struct Concrete {
    pub profile: String,
    pub steps: u64,
    pub work_s: f64,
    pub one_step_s: f64,
    pub wall_s: f64,
}

/// A cold kernel build's: the tracing, the assembly on its workers, per
/// kernel its fused nodes and build wall.
#[derive(Clone, Serialize, Deserialize)]
pub struct Kernels {
    pub profile: String,
    pub trace_s: f64,
    pub assemble_s: f64,
    pub workers: usize,
    pub kernels: Vec<(usize, f64)>,
}

/// Every sample's measurements, and the run's own: when, at what load,
/// in how long.
#[derive(Clone, Default, Serialize, Deserialize)]
pub struct Measurements {
    pub forward: Vec<Forward>,
    pub backward: Vec<Backward>,
    pub concrete: Vec<Concrete>,
    pub kernels: Vec<Kernels>,
    pub load: f64,
    pub wall_s: f64,
}
