//! THE START OF A WALK: everything a room's walk, so its kernel set, is a
//! function of besides this crate's code and data. The walk takes a `Start`
//! and no settings, and the kernel cache's key is its `content`: what is not
//! in here cannot change a kernel (the category's win, the seeds of the
//! concrete runs, level -1), and two settings that start alike (a loading
//! frame from object 3 or 4 where that object's update changes nothing) are
//! one set.

use anyhow::Result;

use celeste_core::room::Room;
use celeste_engine::runtime2::{Rt2, AV};

use super::block::{to_rt2, Base, Slots};
use super::cart::{self, Chunks, Program};
use super::domain::{Domain as _, Symbolic};
use super::frame::Tracer;
use super::heap::Value;
use super::interp::Interp;
use super::walk::RegionGrid;
use crate::abstraction::Level;
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{Node, NodeId};

pub struct Start<A: GraphArith> {
    /// The traced program's code (`cart::Program::code`).
    code: String,
    /// The start room, the level every frame is traced at, the kernels'
    /// region grid.
    pub(super) room: (i16, i16),
    pub(super) level: Level,
    pub(super) grid: Option<RegionGrid>,
    /// The start state (what `cart::Program::start` made), one lane, and its
    /// cells that hold no constant (an `rnd` draw, what was computed from it:
    /// 0 in the block), each a node of `arena`.
    pub(super) block: Rt2<A>,
    pub(super) draws: Vec<(u32, NodeId)>,
    /// The graph making it left, every node in order. The walk's traces add to
    /// it, so it decides the order of a kernel's instructions (not what they
    /// compute).
    arena: Vec<Node<A>>,
}

impl<A: GraphArith> Start<A> {
    pub fn of(run: &crate::settings::Run) -> Result<Start<A>> {
        let s = &*run.settings;
        let program = cart::program(s)?;
        let mut it = Interp::new(Symbolic::<A>::default());
        it.d.level = run.level;
        let st = cart::boot(&mut it, &Chunks::of(&program)?, s.room)?;
        let num = |n: &NodeId| Ok(AV::Num(it.d.as_const(n).unwrap_or_default()));
        let boolean = |b: &NodeId| it.d.decide(b).map(AV::Bool).ok_or_else(|| anyhow::anyhow!("the start holds a boolean that is no constant"));
        let (block, at) = to_rt2(&st, Room::of(s.room), num, boolean)?;
        let slots = Slots::new(&block, at);
        let draw = |c: u32| match slots.get(&st, c) {
            Some(Value::Num(n)) if it.d.as_const(n).is_none() => Some((c, *n)),
            _ => None,
        };
        let draws = (0..block.cols.len() as u32).filter_map(draw).collect();
        let arena = (0..it.d.graph.len()).map(|n| it.d.graph.get(n as NodeId).clone()).collect();
        Ok(Start { code: program.code, room: s.room, level: run.level, grid: s.region_grid(), block, draws, arena })
    }

    pub fn level(&self) -> Level {
        self.level
    }

    /// Every field, to be hashed (the kernel cache's key).
    pub fn content(&self) -> impl serde::Serialize + '_ {
        let Start { code, room, level, grid, block, draws, arena } = self;
        let Rt2 { width: _, shape, cols, strings, room: _, row_keys: _ } = block;
        let grid = grid.map(|RegionGrid { px, speed }| (px, speed));
        (code, room, level.to_string(), grid, shape.cells(), shape.globals(), cols, &strings[..], draws, format!("{arena:?}"))
    }

    /// The walk's tracer, the start's graph in its arena.
    pub(super) fn boot(&self) -> Result<Tracer<A>> {
        let chunks = Chunks::of(&Program { code: self.code.clone(), start: "_init()".to_string() })?;
        let base = cart::boot(&mut Interp::new(Symbolic::<A>::default()), &chunks, self.room)?;
        let mut it = Interp::new(Symbolic::<A>::default());
        it.room = Some(Room::of(self.room));
        it.d.level = self.level;
        for Node { op, args } in &self.arena {
            it.d.graph.add(op.clone(), args.clone());
        }
        Ok(Tracer { it, chunks, base: std::sync::Arc::new(Base::of(&base)?) })
    }
}

impl<A: GraphArith> std::fmt::Display for Start<A> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let Start { code, room, level, grid, .. } = self;
        write!(f, "room {room:?}, level {level}, {grid:?}, {} bytes of code", code.len())
    }
}
