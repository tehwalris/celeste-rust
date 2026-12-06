//! THE TRACER: from the cart's Lua to a start room's kernels (`trace` to the
//! graph IR `transpile`, to LLVM IR, to code: `recipe`), for the run the
//! settings name (`settings`). Everything a kernel is a function of is this
//! crate and those below it, `lua/` and `cart/`: no file of `src/` can
//! change one, so the kernel cache keys on these alone (`build.rs`).

pub mod abstraction;
pub mod game_runner;
pub mod par;
pub mod recipe;
pub mod settings;
pub mod trace;
pub mod transpile;

pub use celeste_core::{arith, builtins, pico8_num};
