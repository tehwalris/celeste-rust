//! The graph IR the tracer builds and its lowering to kernels.
//!
//! `graph` is the value graph the tracer (`trace`) builds, `garith` what it
//! needs of an arithmetic, `eval` the one abstract evaluation every decision and
//! fold reads, `lower` specializes it into the fused fork-free frame, `kernel`
//! holds the lowering's records, `gates` takes a kernel's error out of its code,
//! `share` says which kernels are one function, `asm` builds the result into
//! AVX-512 kernels (LLVM IR, `llc`), and `why` explains a graph for diagnostics.

pub mod eval;
pub mod garith;
pub mod gates;
pub mod graph;
pub mod kernel;
pub mod lower;
pub mod share;
pub mod why;

/// The AVX-512 backend: graph -> LLVM IR -> llc + as + ld -> dlopen.
pub mod asm;
