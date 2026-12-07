//! SHARED CODE. The regions of one shape compute mostly the same things (a
//! room's tiles decide a kernel's tests, not its arithmetic: of the
//! instructions of room (1,0)'s 102 kernels, 9% are distinct), so regions
//! whose kernels are nearly alike are ONE FUNCTION, computing the roots of
//! each of them; a kernel's lanes read their own. `llc` compiles the nodes
//! they share once, and a lane computes at most `MORE` of its own kernel's
//! work again for the others.

use std::hash::{BuildHasher, Hash, Hasher};

use anyhow::{ensure, Result};
use rustc_hash2::{FxBuildHasher, FxHashMap};

use super::garith::GraphArith;
use super::graph::{Graph, NodeId, Op};
use crate::par::Pool;
use crate::trace::lower::LoweredFrame;

/// How much larger than any one of its kernels a function may be. Measured
/// 2026-12-07, rooms (5,3) / (1,0) / (6,0) / (6,2): `llc`'s CPU-s with no
/// sharing 44 / 7.6 / 32 / 19, at 0.1 37 / 2.5 / 12.3 / 8.2, at 0.25 27 / 1.5 /
/// 10.4 / 5.9, at 0.4 24 / 1.2 / 9.4 / 5.3; the instructions a slice executes
/// more than its own kernel's, at 0.1 1 / 9 / 2 / 4%, at 0.25 15 / 22 / 5 / 15%,
/// at 0.4 29 / 27 / 12 / 29% (of the few percent of a frame that kernels are).
const MORE: f64 = 0.25;

/// A call-out's work, in nodes: sixteen lanes' look-ups, and the registers
/// live across it spilled.
const CALL: u32 = 12;

/// The operand node `n` computes unchanged, if it does: a `Restrict`'s range
/// (a region's own) is an assumption, checked elsewhere.
fn unchanged<A: GraphArith>(g: &Graph<A>, n: NodeId) -> Option<NodeId> {
    let node = g.get(n);
    match node.op {
        Op::Restrict(..) => Some(node.args[0]),
        _ => None,
    }
}

/// A frame's nodes by STRUCTURE (a name two frames of one shape share), each
/// with its work; a constant and an input are none.
fn names<A: GraphArith>(f: &LoweredFrame<A>) -> Vec<(u64, u32)> {
    let g = &f.fused;
    let live = g.reachable(&f.roots());
    let mut name = vec![0u64; g.len()];
    let mut out = Vec::new();
    for n in (0..g.len()).filter(|n| live[*n]) {
        if let Some(a) = unchanged(g, n as NodeId) {
            name[n] = name[a as usize];
            continue;
        }
        let node = g.get(n as NodeId);
        let mut h = FxBuildHasher.build_hasher();
        node.op.hash(&mut h);
        for a in node.args.iter() {
            name[*a as usize].hash(&mut h);
        }
        name[n] = h.finish();
        match node.op {
            Op::Const(..) | Op::ConstBool(_) | Op::UnknownBool(_) | Op::Cell(_) => {}
            Op::TileFlagAt | Op::Mget | Op::Sin => out.push((name[n], CALL)),
            _ => out.push((name[n], 1)),
        }
    }
    out
}

/// A set of a shape's nodes, a bit a unit of work.
struct Work {
    bits: Vec<u64>,
    n: u32,
}

impl Work {
    fn with(&self, o: &Work) -> u32 {
        self.bits.iter().zip(&o.bits).map(|(a, b)| (a | b).count_ones()).sum()
    }
}

/// One function's kernels: their frames, and all their work.
struct Function {
    frames: Vec<usize>,
    work: Work,
}

/// THE FUNCTIONS of a set's kernels: the frames of each, ascending. Per
/// shape, its frames from the largest, each into the function it adds the
/// least to of those that stay within `MORE` of every one of their kernels,
/// else a function of its own.
pub fn functions<A: GraphArith>(frames: &[LoweredFrame<A>], threads: usize) -> Result<Vec<Vec<usize>>> {
    let pool = Pool::new(threads);
    let names = pool.map(frames.len(), |i| Ok(names(&frames[i])))?;
    let mut shapes: std::collections::BTreeMap<u64, Vec<usize>> = Default::default();
    for (i, f) in frames.iter().enumerate() {
        shapes.entry(f.node.0).or_default().push(i);
    }
    let shapes: Vec<Vec<usize>> = shapes.into_values().collect();
    let functions = pool.map(shapes.len(), |s| {
        let (mut at, mut next): (FxHashMap<u64, u32>, u32) = Default::default();
        for &(name, work) in shapes[s].iter().flat_map(|i| &names[*i]) {
            at.entry(name).or_insert_with(|| {
                next += work;
                next - work
            });
        }
        let mut works: Vec<(usize, Work)> = Vec::with_capacity(shapes[s].len());
        for &i in &shapes[s] {
            let mut bits = vec![0u64; next.div_ceil(64) as usize];
            for (name, work) in &names[i] {
                for b in (at[name]..).take(*work as usize) {
                    bits[b as usize / 64] |= 1 << (b % 64);
                }
            }
            let n = bits.iter().map(|b| b.count_ones()).sum();
            works.push((i, Work { bits, n }));
        }
        works.sort_by_key(|(i, w)| (std::cmp::Reverse(w.n), *i));
        let mut functions: Vec<Function> = Vec::new();
        for (i, w) in works {
            // (The least of the function's, the largest being first.)
            let most = (w.n as f64 * (1.0 + MORE)) as u32;
            let fits = functions.iter().enumerate().filter(|(_, f)| f.work.n <= most).map(|(k, f)| (f.work.with(&w), k)).filter(|(n, _)| *n <= most);
            match fits.min_by_key(|(n, k)| (n - functions[*k].work.n, *k)) {
                Some((n, k)) => {
                    let f = &mut functions[k];
                    f.work.bits.iter_mut().zip(&w.bits).for_each(|(a, b)| *a |= b);
                    f.work.n = n;
                    f.frames.push(i);
                }
                None => functions.push(Function { frames: vec![i], work: w }),
            }
        }
        Ok(functions.into_iter().map(|f| f.frames).collect::<Vec<_>>())
    })?;
    let mut functions: Vec<Vec<usize>> = functions.into_iter().flatten().collect();
    functions.iter_mut().for_each(|f| f.sort_unstable());
    functions.sort_unstable();
    Ok(functions)
}

/// The frames' graphs as ONE, what they read alike once; per frame, where its
/// nodes are in it.
pub fn one_graph<A: GraphArith>(frames: &[&LoweredFrame<A>]) -> Result<(Graph<A>, Vec<Vec<NodeId>>)> {
    let mut g = Graph::default();
    let mut kinds: std::collections::BTreeMap<u32, super::graph::Ty> = Default::default();
    for (c, k) in frames.iter().flat_map(|f| f.fused.cell_kinds()) {
        ensure!(*kinds.entry(c).or_insert(k) == k, "cell {c} is {:?} in one region of its shape and {k:?} in another", kinds[&c]);
    }
    g.set_cell_kinds(kinds);
    let maps = frames.iter().map(|f| {
        f.fused.rebuild_into(Some(&f.fused.reachable(&f.roots())), &mut g, |n, node, args, g| Some(if unchanged(&f.fused, n).is_some() { args[0] } else { g.add(node.op.clone(), args) }))
    });
    let maps = maps.collect();
    Ok((g, maps))
}
