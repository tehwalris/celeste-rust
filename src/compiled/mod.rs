//! ONE frame of the abstract search: `FrameEngine`, the runtime-assembled
//! ASM kernels (`asm_kernel`) over the engine's columnar blocks.

use anyhow::Result;
use celeste_engine::runtime2;

pub(crate) mod asm_kernel;
pub use asm_kernel::KernelSet;
pub(crate) mod cache;
#[cfg(test)]
mod asm_tests;

pub(crate) use asm_kernel::ir_digest;
pub use asm_kernel::{bench_build, KernelCost, KernelLanes, Registry, Scratch};

/// `mi_option_purge_delay` (unbound in libmimalloc-sys 0.1.44).
const MI_OPTION_PURGE_DELAY: libmimalloc_sys::mi_option_t = 15;

/// `set_purge_delay` at `rewrite`'s start (mimalloc v2's default is 10; the
/// environment's `MIMALLOC_PURGE_DELAY` is overridden): a wave unit takes ~12
/// ms and frees its buffers on whatever thread finishes them; at 0 every unit
/// faulted them in again (9x the faults), at 100 ms the wave is 6-10% faster
/// for a 10% higher anonymous peak, at 10 ms half of both.
pub const PURGE_DELAY_MS: std::os::raw::c_long = 100;

/// mimalloc's PURGE DELAY: freed pages go back to the OS `ms` after they
/// are freed.
pub fn set_purge_delay(ms: std::os::raw::c_long) {
    // SAFETY: a plain option write, mimalloc's documented API.
    unsafe { libmimalloc_sys::mi_option_set(MI_OPTION_PURGE_DELAY, ms) };
}

/// THE GAME'S NAMES the search reads off a block, as ids (`celeste_names`).
macro_rules! boundary_ids {
    ($($(#[$doc:meta])* $id:ident: $table:ident $name:literal,)*) => {
        pub struct BoundaryIds {
            $($(#[$doc])* pub $id: u32,)*
        }

        pub fn ids() -> &'static BoundaryIds {
            static IDS: std::sync::OnceLock<BoundaryIds> = std::sync::OnceLock::new();
            IDS.get_or_init(|| BoundaryIds { $($id: celeste_names::$table($name),)* })
        }
    };
}

boundary_ids! {
    g_objects: global "objects",
    /// 2 once the orb is taken (`frame::wins_of`).
    g_max_djump: global "max_djump",
    f_type: field "type",
    f_rem: field "rem",
    f_spd: field "spd",
    f_x: field "x",
    f_y: field "y",
    f_dash_effect_time: field "dash_effect_time",
    /// The berry's sources (`prune::berry_lost`): the strawberry, the fly
    /// fruit, the key, the chest the key opens (its `state`), and the fake
    /// wall that drops one when broken.
    g_fruit: global "fruit",
    g_fly_fruit: global "fly_fruit",
    g_key: global "key",
    g_chest: global "chest",
    g_fake_wall: global "fake_wall",
    f_state: field "state",
    /// The orb room's big chest (`prune::orb_deadline_skip`).
    g_big_chest: global "big_chest",
    /// The balloon's phase and bob (`concrete::lookup_view`, a seeded state).
    g_balloon: global "balloon",
    f_offset: field "offset",
    f_start: field "start",
}

/// The kernels of one LEVEL under the run's settings
/// (`asm_kernel::registry`, built on first use), in the arithmetic of `N`.
pub struct Kernels<N: KernelLanes> {
    run: crate::settings::Run,
    registry: std::sync::OnceLock<Registry<N>>,
}

/// 16.16's kernels: the real game's.
pub type FrameEngine = Kernels<celeste_core::pico8_num::Pico8Num>;

impl<N: KernelLanes> Kernels<N> {
    /// The engine of `run` (its start room, its frames at its level).
    pub fn new(run: &crate::settings::Run) -> Result<Self> {
        Ok(Kernels { run: run.clone(), registry: std::sync::OnceLock::new() })
    }

    fn registry(&self) -> &Registry<N> {
        self.registry.get_or_init(|| asm_kernel::registry::<N>(&self.run))
    }

    /// The set's cold build (tracing and assembly, seconds), where this
    /// process built it; none where the kernel cache held it.
    pub(crate) fn cold_build_s(&self) -> Option<f64> {
        let s = self.registry().set();
        (!s.hit).then_some(s.trace_s + s.assemble_s)
    }

    /// Kernel `k`'s text digest: a rebuilding tool's identity check.
    pub(crate) fn digest_of(&self, k: (u64, Option<crate::trace::walk::Region>)) -> Option<u64> {
        self.registry().digest_of(k)
    }
}

/// The `kernel lanes:`, `kernel calls:` and `kernel utilization:` lines of
/// `st`, the stats of the frames the kernels ran. `missed` is the lanes
/// given the kernels that no slice ran: 0 in every log (a miss is FATAL in
/// `Kernels::step`), and an error otherwise.
pub fn print_kernel_stats(st: &crate::storage::stats::Stats) -> Result<()> {
    use crate::storage::stats::S;
    let [lanes_in, calls, rows, slices, bodies, taken, takes, emitted] =
        [S::KernelLanesIn, S::KernelCalls, S::KernelRows, S::KernelSlices, S::KernelBodies, S::KernelBodiesTaken, S::KernelTakes, S::Emissions].map(|k| st.get(k));
    if calls == 0 {
        return Ok(());
    }
    let slice_lanes = 16 * slices;
    let missed = lanes_in.checked_sub(rows).ok_or_else(|| anyhow::anyhow!("the kernels ran {rows} rows of the {lanes_in} lanes given them"))?;
    eprintln!("kernel lanes: traced {rows} missed {missed}");
    eprintln!(
        "kernel calls: {calls} calls, {rows} rows ({:.1} rows/call), {slice_lanes} slice-lanes executed ({:.1}% padding)",
        rows as f64 / calls as f64,
        100.0 * (slice_lanes - rows) as f64 / slice_lanes as f64
    );
    eprintln!(
        "kernel utilization: {bodies} (body, slice) evaluations, {taken} ({:.1}%) took a lane; \
         {takes} lane emissions ({:.1} per input row), {emitted} past level -1 ({:.1}%)",
        100.0 * taken as f64 / bodies.max(1) as f64,
        takes as f64 / rows.max(1) as f64,
        100.0 * emitted as f64 / takes.max(1) as f64
    );
    anyhow::ensure!(missed == 0, "the kernels missed {missed} of the {lanes_in} lanes given them");
    Ok(())
}

/// The compiled `FrameStep` (the reference's: `ReferenceEngine`).
impl<N: KernelLanes> crate::frame::FrameStep<N> for Kernels<N> {
    fn step(
        &self,
        block: &runtime2::Rt2<N>,
        cell_in: &[u32],
        lanes: &[usize],
        sink: &mut crate::storage::unit::UnitSink<N>,
    ) -> anyhow::Result<()> {
        sink.stats.add(crate::storage::stats::S::KernelLanesIn, lanes.len() as u64);
        // A COVERAGE GAP, not a degraded mode: there is no fallback. The
        // search resumes from the last completed frame's checkpoint.
        assert!(
            self.registry().run_chunk(block, cell_in, lanes, sink),
            "KERNEL COVERAGE GAP: {} lanes of a {}-row block of shape {:#018x} have no kernel or were declined (the reasons above); \
             trace the missing shape and resume from the last checkpoint",
            lanes.len(),
            block.width,
            block.shape_hash(),
        );
        Ok(())
    }

    fn warm(&self) {
        let _ = self.registry();
    }

    fn run(&self) -> &crate::settings::Run {
        &self.run
    }
}
