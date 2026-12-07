//! The block engine: states as `(shape, rows)`. It does not know the
//! interpreter: translating states into blocks is the tracer's (`trace::block`).

pub mod exact;
pub mod runtime2;
pub mod shape;
pub mod stages;
pub mod widening;

pub use runtime2::{Col, ColRepr, Rt2, Template, AV, NONE};
pub use shape::{Cell, Shape};
