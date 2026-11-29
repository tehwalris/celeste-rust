//! THE MEASUREMENTS of an estimate's run: every sample's raw timings and
//! counts, from which the model fits its costs (`plan::evaluate`). A run
//! can save them (`rewrite estimate run --save FILE`) and a later one
//! evaluate them again (`--measured FILE`) against other profiles or
//! another model, without measuring.

use serde::{Deserialize, Serialize};

use super::sample::{BackwardRun, ConcreteRun, FrameRun};

/// A forward sample's measurements.
#[derive(Clone, Serialize, Deserialize)]
pub struct Forward {
    pub name: String,
    pub threads: usize,
    pub kernels_s: f64,
    #[serde(default)]
    pub cold_kernels_s: Option<f64>,
    pub load_s: f64,
    pub frames: Vec<FrameRun>,
    /// Its places, with the structures' sizes there.
    #[serde(default)]
    pub places: Vec<super::sample::Place>,
}

/// A backward sample's.
#[derive(Clone, Serialize, Deserialize)]
pub struct Backward {
    pub name: String,
    pub run: BackwardRun,
}

/// A concrete sample's.
#[derive(Clone, Serialize, Deserialize)]
pub struct Concrete {
    pub profile: String,
    pub run: ConcreteRun,
}

/// A start-up sample's (`compiled::KernelSet`s): its kernel set built
/// cold, and loaded back from the kernel cache.
#[derive(Clone, Serialize, Deserialize)]
pub struct Kernels {
    pub profile: String,
    pub set: crate::compiled::KernelSet,
    pub hit: crate::compiled::KernelSet,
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
