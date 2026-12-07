//! A KERNEL'S ERROR, COMPUTED OUTSIDE ITS CODE. A lane some body is live on
//! and in error ends the run (a coverage gap), so what a kernel has to say of
//! it is where ANY body is. That is and-or logic over comparisons, half of
//! room (3,0)'s kernels and three quarters of (6,1)'s, which `llc` compiled to
//! mask registers (there are seven) and their spills. So a kernel stores the
//! logic's LEAVES, and its GATES are run over many slices' masks at once
//! (`asm_kernel`).

use std::collections::{BTreeMap, BTreeSet, HashMap};

use super::garith::GraphArith;
use super::graph::{Graph, NodeId, Op};
use super::kernel::Body;

/// Which of a boolean's two planes (`asm::llvm`): where it MUST hold, or where
/// it MAY.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub enum Plane {
    Must,
    May,
}

/// A gate over lane masks, its operands `V`.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, serde::Serialize, serde::Deserialize)]
pub enum Gate<V> {
    And(V, V),
    Or(V, V),
    Not(V),
    /// Every lane.
    Every,
}

/// WHERE A KERNEL DECLINES, as logic over `slots` lane masks: the leaves in the
/// first of them, each gate in turn of some into one (a slot is another value's
/// once its own is read for the last time), then the answer in `declines`
/// (`None`: nowhere).
#[derive(Clone, Default, Debug, serde::Serialize, serde::Deserialize)]
pub struct Gates<L> {
    pub leaves: Vec<L>,
    pub gates: Vec<(Gate<u32>, u32)>,
    pub slots: u32,
    pub declines: Option<u32>,
}

impl Gate<u32> {
    fn reads(self) -> impl Iterator<Item = u32> {
        let (x, y) = match self {
            Gate::And(x, y) | Gate::Or(x, y) => (Some(x), Some(y)),
            Gate::Not(x) => (Some(x), None),
            Gate::Every => (None, None),
        };
        x.into_iter().chain(y)
    }
}

impl<L> Gates<L> {
    /// The gates `gates` over `leaves`, gate `k` the value `leaves.len() + k`, the
    /// answer `declines`: each value given its slot.
    fn new(leaves: Vec<L>, gates: Vec<Gate<u32>>, declines: Option<u32>) -> Gates<L> {
        let n = leaves.len() as u32;
        // The gate that reads each value last.
        let mut last: HashMap<u32, u32> = HashMap::new();
        for (k, g) in (0..).zip(&gates) {
            last.extend(g.reads().map(|v| (v, k)));
        }
        last.extend(declines.map(|d| (d, u32::MAX)));
        let mut slot: Vec<u32> = (0..n).collect();
        let (mut slots, mut free) = (n, Vec::new());
        let mut placed = Vec::with_capacity(gates.len());
        for (k, g) in (0..).zip(&gates) {
            let at = |v: u32| slot[v as usize];
            let of = match *g {
                Gate::And(x, y) => Gate::And(at(x), at(y)),
                Gate::Or(x, y) => Gate::Or(at(x), at(y)),
                Gate::Not(x) => Gate::Not(at(x)),
                Gate::Every => Gate::Every,
            };
            // (An operand read twice is freed once.)
            let mut done: Vec<u32> = g.reads().filter(|v| last[v] == k).map(at).collect();
            done.dedup();
            free.extend(done);
            let to = free.pop().unwrap_or_else(|| {
                slots += 1;
                slots - 1
            });
            slot.push(to);
            placed.push((of, to));
        }
        Gates { leaves, gates: placed, slots, declines: declines.map(|d| slot[d as usize]) }
    }
}

/// A value while the gates are made.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum V {
    Const(bool),
    Leaf(u32),
    Gate(u32),
}

#[derive(Default)]
struct Maker {
    leaves: Vec<(NodeId, Plane)>,
    leaf: HashMap<(NodeId, Plane), u32>,
    gates: Vec<Gate<V>>,
    gate: HashMap<Gate<V>, u32>,
}

impl Maker {
    fn gate(&mut self, g: Gate<V>) -> V {
        match g {
            Gate::Not(V::Const(b)) => V::Const(!b),
            Gate::And(V::Const(true), x) | Gate::And(x, V::Const(true)) | Gate::Or(V::Const(false), x) | Gate::Or(x, V::Const(false)) => x,
            Gate::And(V::Const(b), _) | Gate::And(_, V::Const(b)) | Gate::Or(V::Const(b), _) | Gate::Or(_, V::Const(b)) => V::Const(b),
            Gate::And(x, y) | Gate::Or(x, y) if x == y => x,
            g => V::Gate(*self.gate.entry(g).or_insert_with(|| {
                self.gates.push(g);
                self.gates.len() as u32 - 1
            })),
        }
    }

    /// A node's plane as the kernel computes it.
    fn leaf<A: GraphArith>(&mut self, g: &Graph<A>, at: (NodeId, Plane)) -> V {
        match g.get(at.0).op {
            Op::ConstBool(b) => V::Const(b),
            Op::UnknownBool(_) => V::Const(at.1 == Plane::May),
            _ => V::Leaf(*self.leaf.entry(at).or_insert_with(|| {
                self.leaves.push(at);
                self.leaves.len() as u32 - 1
            })),
        }
    }
}

impl Gates<(NodeId, Plane)> {
    /// Where one of `bodies` is live and in error (each where it MAY be). Its
    /// leaves are what their rows and lives read anyway, and whatever else is
    /// not and-or logic.
    pub fn of<A: GraphArith>(g: &Graph<A>, bodies: &[Body]) -> Self {
        let kept = g.reachable(&bodies.iter().flat_map(|b| b.roots.row().into_iter().chain([b.roots.live])).collect::<Vec<_>>());
        // What a plane is logic of: an `and`'s and an `or`'s operands' same
        // plane, a `not`'s operand's other one.
        let logic = |(n, plane): (NodeId, Plane)| -> Option<Gate<(NodeId, Plane)>> {
            let node = g.get(n);
            let arg = |i: usize| (node.args[i], plane);
            match (&node.op, plane) {
                _ if kept[n as usize] => None,
                (Op::And, _) => Some(Gate::And(arg(0), arg(1))),
                (Op::Or, _) => Some(Gate::Or(arg(0), arg(1))),
                (Op::Not, Plane::Must) => Some(Gate::Not((node.args[0], Plane::May))),
                (Op::Not, Plane::May) => Some(Gate::Not((node.args[0], Plane::Must))),
                _ => None,
            }
        };
        let mut errors: BTreeMap<NodeId, BTreeSet<NodeId>> = BTreeMap::new();
        for b in bodies {
            errors.entry(b.roots.error).or_default().insert(b.roots.live);
        }
        let mut need: BTreeSet<(NodeId, Plane)> = BTreeSet::new();
        let mut stack: Vec<(NodeId, Plane)> = errors.keys().map(|e| (*e, Plane::May)).collect();
        while let Some(at) = stack.pop() {
            if need.insert(at) {
                match logic(at) {
                    Some(Gate::And(x, y) | Gate::Or(x, y)) => stack.extend([x, y]),
                    Some(Gate::Not(x)) => stack.push(x),
                    Some(Gate::Every) | None => {}
                }
            }
        }
        let mut m = Maker::default();
        let mut v: HashMap<(NodeId, Plane), V> = HashMap::new();
        // (Ascending: a node after its operands.)
        for at in need {
            let value = match logic(at) {
                Some(Gate::And(x, y)) => m.gate(Gate::And(v[&x], v[&y])),
                Some(Gate::Or(x, y)) => m.gate(Gate::Or(v[&x], v[&y])),
                Some(Gate::Not(x)) => m.gate(Gate::Not(v[&x])),
                Some(Gate::Every) | None => m.leaf(g, at),
            };
            v.insert(at, value);
        }
        let mut declines = V::Const(false);
        for (error, lives) in errors {
            let mut live = V::Const(false);
            for l in lives {
                let l = m.leaf(g, (l, Plane::May));
                live = m.gate(Gate::Or(live, l));
            }
            let here = m.gate(Gate::And(live, v[&(error, Plane::May)]));
            declines = m.gate(Gate::Or(declines, here));
        }
        let place = |v: V| match v {
            V::Leaf(i) => i,
            V::Gate(i) => m.leaves.len() as u32 + i,
            V::Const(_) => unreachable!("a gate folds its constants"),
        };
        let gates = m.gates.iter().map(|g| match *g {
            Gate::And(x, y) => Gate::And(place(x), place(y)),
            Gate::Or(x, y) => Gate::Or(place(x), place(y)),
            Gate::Not(x) => Gate::Not(place(x)),
            Gate::Every => Gate::Every,
        });
        let mut gates: Vec<Gate<u32>> = gates.collect();
        let declines = match declines {
            V::Const(false) => None,
            V::Const(true) => {
                gates.push(Gate::Every);
                Some((m.leaves.len() + gates.len() - 1) as u32)
            }
            v => Some(place(v)),
        };
        Gates::new(m.leaves, gates, declines)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::transpile::eval::{eval, Lanes, Val};
    use crate::transpile::graph::Ty;
    use crate::transpile::kernel::Roots;
    use celeste_core::arith::Fixed;

    /// THE GATES SAY WHERE A BODY IS LIVE AND IN ERROR, each where it may be,
    /// as the graph evaluates them: random logic over inputs known, unknown
    /// and never unknown, some of it read by the rows too.
    #[test]
    fn the_gates_say_where_a_body_is_live_and_in_error() {
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut below = move |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed >> 20) as usize % n
        };
        let (mut declined, mut gates_made, mut slots) = (0, 0, 0);
        for _ in 0..300 {
            let mut g = Graph::<Fixed>::default();
            g.set_cell_kinds((0..8).map(|c| (c, if c < 5 { Ty::UBool } else { Ty::Bool })));
            let mut nodes: Vec<NodeId> = (0..8).map(|c| g.leaf(Op::Cell(c))).collect();
            nodes.extend([g.leaf(Op::ConstBool(true)), g.leaf(Op::ConstBool(false)), g.leaf(Op::UnknownBool(crate::transpile::graph::Unknown::Output))]);
            for _ in 0..40 {
                let (x, y) = (nodes[below(nodes.len())], nodes[below(nodes.len())]);
                nodes.push(match below(5) {
                    0 => g.add(Op::Not, [x]),
                    1 | 2 => g.add(Op::And, [x, y]),
                    _ => g.add(Op::Or, [x, y]),
                });
            }
            let mut pick = || nodes[below(nodes.len())];
            let bodies: Vec<Body> = (0..2).map(|_| Body { outcome: 0, splits: Vec::new(), roots: Roots { fields: vec![pick()], live: pick(), error: pick(), arc: None } }).collect();
            let gates = Gates::of(&g, &bodies);
            gates_made += gates.gates.len();
            slots += gates.slots as usize - gates.leaves.len();
            for _ in 0..40 {
                let cells = (0..8).map(|c| (c, Val::Bool([Some(true), Some(false), None][below(if c < 5 { 3 } else { 2 })]))).collect();
                let vals = eval(&g, &cells, Lanes::One, None);
                let plane = |(n, p): (NodeId, Plane)| match vals[n as usize] {
                    Val::Bool(Some(b)) => b,
                    _ => p == Plane::May,
                };
                let mut v: Vec<bool> = gates.leaves.iter().map(|l| plane(*l)).collect();
                v.resize(gates.slots as usize, false);
                for (gate, to) in &gates.gates {
                    v[*to as usize] = match *gate {
                        Gate::And(x, y) => v[x as usize] & v[y as usize],
                        Gate::Or(x, y) => v[x as usize] | v[y as usize],
                        Gate::Not(x) => !v[x as usize],
                        Gate::Every => true,
                    };
                }
                let want = bodies.iter().any(|b| plane((b.roots.live, Plane::May)) && plane((b.roots.error, Plane::May)));
                assert_eq!(gates.declines.is_some_and(|d| v[d as usize]), want, "{cells:?}");
                declined += want as usize;
            }
        }
        assert!((3000..9000).contains(&declined) && gates_made > 1000 && slots < gates_made / 4, "{declined} lanes declined, {gates_made} gates in {slots} slots more than their leaves'");
    }
}
