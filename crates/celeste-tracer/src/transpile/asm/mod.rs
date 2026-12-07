//! The AVX-512 backend: a traced kernel graph is emitted as LLVM IR
//! (`llvm`), built into a shared object by `llc`, GNU `as` and `ld` and
//! loaded with `dlopen` (`jit`). Ops it does not vectorise inline go through
//! call-outs (`callout`). `tests` checks every op, in both arithmetics, bit
//! for bit against the arithmetic's own scalar operations.

mod callout;
mod jit;
mod llvm;

pub use callout::{AsmCtx, CallLanes, CollisionEnv};
pub use jit::{build, check_mxcsr, toolchain, BuildSecs, Code, KernelFn, Loaded};
pub use llvm::{compile, compile_fixed, compile_float, Compiled, OverBudget, Read, Root};

/// The function every kernel of a set is (each in its own shared object): a
/// kernel's IR, so its code, names neither its shape nor its place in the
/// set, and the kernel cache keeps code by its IR.
pub const SYM: &str = "kernel";
