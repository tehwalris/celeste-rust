
pub mod check;
pub mod compiled;
pub mod frame;
pub mod concrete;
pub mod engines;
pub mod estimate;
pub mod metrics;
pub mod prune;
pub mod search;
pub mod settings;
pub mod site;
pub mod starts;
pub mod storage;
pub mod tools;
pub mod ui_export;

#[cfg(test)]
mod conventions;
#[cfg(test)]
mod testutil;

// The tracer is its own crate (the kernel cache's key): its modules, here.
pub use celeste_tracer::{abstraction, game_runner, par, trace, transpile, with_arith};

// The leaf types live in `celeste-core` (so the engine crates can use them);
// re-exported here so `celeste_rust::pico8_num` etc. resolve.
pub use celeste_core::{arith, pico8_num};

pub use celeste_core::builtins;

