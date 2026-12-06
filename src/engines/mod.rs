//! The frame steps beside the compiled kernels (`compiled`): the reference
//! engine.

pub mod reference;

#[cfg(test)]
mod oracle;
#[cfg(test)]
mod probe;
#[cfg(test)]
mod tracer_tests;
