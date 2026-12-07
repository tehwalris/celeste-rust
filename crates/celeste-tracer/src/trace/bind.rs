//! A traced graph in the ENGINE's numbering.

use anyhow::{bail, ensure, Result};

use crate::transpile::garith::GraphArith;
use crate::transpile::graph::{Graph, NodeId, Op, Ty};

/// Rebuild a traced graph with the ENGINE's cell ids: the tracer numbers its
/// input cells densely, `Op::Cell(0..n)` in `Iface` order; `canon[i]` is the
/// canonical cell the converter made for slot `i` (`block::skeleton_bound`).
/// `canon` must be INJECTIVE (checked), or two input slots silently become
/// one cell. Returns the graph over what `roots` reach and the old -> new
/// node map (`graph::UNBUILT` off that cone).
pub fn renumber_cells<A: GraphArith>(g: &Graph<A>, canon: &[u32], roots: &[NodeId]) -> Result<(Graph<A>, Vec<NodeId>)> {
    let mut seen: std::collections::HashMap<u32, usize> = Default::default();
    for (i, c) in canon.iter().enumerate() {
        if let Some(j) = seen.insert(*c, i) {
            bail!("input slots {} and {} both map to cell {}", j, i, c);
        }
    }
    // Only what the ROOTS reach: the arena is shared between frames, whose
    // `Op::Cell` ids are each frame's own.
    let live = g.reachable(roots);
    for id in (0..g.len()).filter(|&id| live[id]) {
        if let Op::Cell(i) = g.get(id as NodeId).op {
            ensure!((i as usize) < canon.len(), "Op::Cell({i}) is not an interface slot ({} slots)", canon.len());
        }
    }
    let mut out = g.like();
    // The kinds follow the cells to their engine numbers.
    let kinds: Vec<(u32, Ty)> = g.cell_kinds().filter_map(|(c, k)| Some((*canon.get(c as usize)?, k))).collect();
    out.set_cell_kinds(kinds);
    let map = g.rebuild_into(Some(&live), &mut out, |_, node, _, out| match node.op {
        Op::Cell(i) => Some(out.leaf(Op::Cell(canon[i as usize]))),
        _ => None,
    });
    Ok((out, map))
}

#[cfg(test)]
mod tests {
    use celeste_core::arith::Fixed;

    use crate::trace::block::skeleton_bound;
    use crate::trace::iface::{key, show, Step};
    use crate::trace::{cart, domain::Symbolic, interp::Interp};

    /// A slot bound twice (two slots on one cell would be silent corruption)
    /// and a slot the block does not hold are REFUSED.
    #[test]
    fn a_slot_bound_twice_or_not_held_is_refused() {
        let s = crate::settings::Settings::default();
        let mut it = Interp::new(Symbolic::<Fixed>::default());
        let st = cart::boot(&mut it, &cart::Chunks::parse(&s).expect("chunks"), s.room).expect("boot");
        let x = vec![key("objects"), Step::Idx(0), key("x")];
        let bound = |paths: &[Vec<Step>]| skeleton_bound::<_, Fixed>(&st, it.room.expect("the room"), paths).map(|b| b.1);
        assert_eq!(bound(std::slice::from_ref(&x)).expect("one slot").len(), 1);
        assert!(bound(&[x.clone(), x]).is_err_and(|e| e.to_string().contains("merged two slots")));
        for bad in [vec![key("no_such_global")], vec![key("objects"), Step::Idx(99), key("x")], vec![key("objects"), Step::Idx(0), key("no_such_field")]] {
            assert!(bound(std::slice::from_ref(&bad)).is_err(), "{} should not bind", show(&bad));
        }
    }
}
