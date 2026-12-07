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

use super::cart::{self, Chunks, Program};
use super::domain::{Domain as _, Symbolic};
use super::heap::Value;
use super::iface::{self, Path};
use super::interp::Interp;
use super::state::State;
use super::walk::{RegionGrid, Tracer};
use crate::abstraction::Level;
use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{Node, NodeId};

pub struct Start<A: GraphArith> {
    /// The traced program's code (`cart::Program::code`).
    code: String,
    /// The start room, the level every frame is traced at, the kernels'
    /// region grid.
    room: (i16, i16),
    pub(super) level: Level,
    pub(super) grid: Option<RegionGrid>,
    /// The start state (what `cart::Program::start` made), one lane, and its
    /// slots that hold no constant (an `rnd` draw, what was computed from it:
    /// 0 in the block), each a node of `arena`.
    block: Rt2<A>,
    draws: Vec<(Path, NodeId)>,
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
        let mut draws = Vec::new();
        for p in iface::scalars(&st, &[])? {
            if let Some(Value::Num(n)) = iface::get(&st, &p) {
                if it.d.as_const(&n).is_none() {
                    draws.push((p, n));
                }
            }
        }
        let num = |n: &NodeId| Ok(AV::Num(it.d.as_const(n).unwrap_or_default()));
        let boolean = |b: &NodeId| it.d.decide(b).map(AV::Bool).ok_or_else(|| anyhow::anyhow!("the start holds a boolean that is no constant"));
        let block = super::block::to_rt2(&st, Room::of(s.room), num, boolean)?;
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
        let draws: Vec<(String, NodeId)> = draws.iter().map(|(p, n)| (iface::show(p), *n)).collect();
        (code, room, level.to_string(), grid, shape.cells(), shape.globals(), cols, &strings[..], draws, format!("{arena:?}"))
    }

    /// The walk's tracer, the start in its arena, and the state the program's
    /// own `_init()` makes (what a block does not carry: `block::from_block`;
    /// its numbers are another arena's).
    pub(super) fn boot(&self) -> Result<(Tracer<A>, State<Symbolic<A>>, State<Symbolic<A>>)> {
        let chunks = Chunks::of(&Program { code: self.code.clone(), start: "_init()".to_string() })?;
        let base = cart::boot(&mut Interp::new(Symbolic::<A>::default()), &chunks, self.room)?;
        let mut it = Interp::new(Symbolic::<A>::default());
        it.room = Some(Room::of(self.room));
        it.d.level = self.level;
        for Node { op, args } in &self.arena {
            it.d.graph.add(op.clone(), args.clone());
        }
        let mut start = super::block::from_block(&mut it.d, &self.block, 0, &super::block::fn_info_of(&base)?, &base)?;
        for (p, n) in &self.draws {
            iface::set(&mut start, p, Value::Num(*n))?;
        }
        Ok((Tracer { it, chunks }, start, base))
    }
}

impl<A: GraphArith> std::fmt::Display for Start<A> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let Start { code, room, level, grid, .. } = self;
        write!(f, "room {room:?}, level {level}, {grid:?}, {} bytes of code", code.len())
    }
}
