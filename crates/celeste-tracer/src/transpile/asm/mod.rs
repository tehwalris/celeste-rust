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
pub use llvm::{compile_fixed, compile_float};
pub use llvm::{compile, compile_cut, Compiled, OverBudget, PartSize};

use anyhow::Result;

/// The function every kernel of a set is (each in its own shared object): a
/// kernel's IR, so its code, names neither its shape nor its place in the
/// set, and the kernel cache keeps code by its IR.
pub const SYM: &str = "kernel";

/// Compile `roots` of `g` to the function `sym`, build it, and load it: the
/// layout metadata (each input cell's by its type in `g`), the digest of
/// `llc`'s text and the stack frame; the loaded function.
pub fn compile_and_load<A: crate::transpile::garith::GraphArith>(
    g: &crate::transpile::graph::Graph<A>,
    roots: &[crate::transpile::graph::NodeId],
    sym: &str,
) -> Result<(Compiled, Loaded)> {
    let (compiled, ll) = compile(g, roots, sym)?;
    load(compiled, &ll, sym)
}

/// The kernel `compiled` from its IR `ll`, built and loaded (`compile_and_load`).
pub fn load(mut compiled: Compiled, ll: &str, sym: &str) -> Result<(Compiled, Loaded)> {
    let (code, _) = build(ll, sym)?;
    compiled.built(&code);
    Ok((compiled, Loaded::of(&code, sym, sym)?))
}
