//! The tracer: an interpreter over the cart's Lua that leaves a graph IR
//! behind, with no rewrites in between. It runs the resolved AST (`ast`: every
//! name a slot or an id), not a CFG: a join point is
//! syntactic (the end of an `if`), so "trace both arms and merge" is
//! ordinary recursion, and calls are recursion too. The cart uses no
//! `while`, `repeat`, generic `for`, `goto`, varargs or metatables. The heap
//! stays concrete (`heap`); only game DATA is symbolic. A heap is a frame's
//! working memory: the state a frame starts from and ends in is a block
//! (`block`).
//!
//! One interpreter, two domains: `domain::Symbolic` (the tracer) and
//! `refdomain::RefDomain` (the reference engine, the independent oracle)
//! share the code, so they cannot drift. A `Symbolic` value is a `NodeId`,
//! so cloning a state to run the other arm clones only the heap, and both
//! arms emit into one hash-consed arena: a merge costs a select only where
//! the arms disagree.

pub mod refdomain;
pub mod ast;
pub mod block;
pub mod cart;
pub mod domain;
pub mod error;
pub mod heap;
pub mod lower;
pub mod split;
pub mod walk;
pub mod interp;
pub mod name;
pub mod shapes;
pub mod start;
pub mod state;
pub mod frame;
pub mod game;
pub mod widen;
