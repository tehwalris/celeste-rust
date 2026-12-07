//! ERROR, derived from the operators (plans/architecture.md, "Error is
//! derived, never carried", has the table of own errors): an operator whose
//! input has error has error, and an operator the kernel computes only
//! partially adds an own error (`own_error`). An outcome's error is that of
//! what it stores, of its guard and of its transfer roots, so an obligation
//! of a value nothing reads contributes nothing.
//!
//! AN OWN ERROR HOLDS WHERE ITS OPERATOR IS EVALUATED. The kernel computes
//! every node on every lane, but off the tracer's path a node's operands are
//! whatever the other path left (a `move` fork's operand spans three floors
//! on a lane that dashed the other way). So a source's error is `own and
//! at`, `at` the OR of the path guards it was evaluated under; without a
//! recorded site `at` is true, so it declines rather than drops.
//!
//! A RESTRICTION's own error is charged to EVERY outcome of the frame: a
//! comparison its range decided folded to a constant that no longer reads
//! it, so reachability cannot see the use (it reads only the raw input,
//! which nothing seeds, so no fold removes it). A PIN has no data output:
//! its check is the frame's own (`pins_hold`), ORed into every outcome's
//! error. A fork's VALIDITY owns nothing: a row that does not read a
//! fragment's value is the right row for an unenumerated part too.

use crate::transpile::graph::{Cut, NodeId, Op};

use super::domain::Symbolic;
use crate::transpile::garith::GraphArith;

/// Every PIN of the frame holds: the conjunction of `x` inside `c` on the
/// raw inputs. Its negation is an error of the whole frame, never a guard: a
/// disagreeing lane is real and must decline loudly.
pub fn pins_hold<A: GraphArith>(d: &mut Symbolic<A>) -> NodeId {
    use crate::transpile::graph::Pinned;
    let pins: Vec<(NodeId, Pinned<A>)> = d
        .frame
        .assumptions
        .iter()
        .filter_map(|a| match d.graph.get(*a).op {
            Op::Pin(c) => Some((d.graph.get(*a).args[0], c)),
            _ => None,
        })
        .collect();
    let mut acc = d.graph.leaf(Op::ConstBool(true));
    for (x, c) in pins {
        let t = match c {
            Pinned::Num(v, w) if v == w => {
                let k = d.graph.leaf(Op::Const(v, v));
                d.graph.fold(if A::EQ_IS_IDENTITY { Op::Eq } else { Op::Same }, vec![x, k])
            }
            // Inside a literal interval: both ends, on the raw input, by value (a
            // double's `-0` lies in a range from `-1/2`).
            Pinned::Num(lo, hi) => {
                let (klo, khi) = (d.graph.leaf(Op::Const(lo, lo)), d.graph.leaf(Op::Const(hi, hi)));
                let (xlo, xhi) = (d.graph.fold(Op::Lo, vec![x]), d.graph.fold(Op::Hi, vec![x]));
                let above = d.graph.fold(Op::Ge, vec![xlo, klo]);
                let below = d.graph.fold(Op::Le, vec![xhi, khi]);
                d.graph.fold(Op::And, vec![above, below])
            }
            Pinned::Bool(true) => x,
            Pinned::Bool(false) => d.graph.fold(Op::Not, vec![x]),
        };
        acc = d.graph.fold(Op::And, vec![acc, t]);
    }
    acc
}

/// The error of each outcome's values: the OR, over every operator with an
/// own error that they reach, of `own and at`; the conditions those
/// operators were evaluated under are read too. One bottom-up pass for all
/// outcomes: each node's set of sources below it, interned (a cone walk per
/// outcome would be outcomes x graph).
pub fn for_outcomes<A: GraphArith>(d: &mut Symbolic<A>, outcomes: &[Vec<NodeId>]) -> Vec<NodeId> {
    let sites: Vec<NodeId> = d.frame.evaluated.values().collect();
    // Every outcome reads every restriction; the pins are charged once for the
    // frame.
    let assumed: Vec<NodeId> = d.frame.assumptions.iter().copied().filter(|a| matches!(d.graph.get(*a).op, Op::Restrict(..))).collect();
    let all: Vec<NodeId> = outcomes.iter().flatten().copied().chain(sites).chain(assumed.iter().copied()).collect();
    let reach = d.graph.reachable(&all);
    let mut sources: Vec<(NodeId, NodeId)> = Vec::new();
    let mut index: rustc_hash::FxHashMap<NodeId, usize> = Default::default();
    for n in 0..reach.len() as NodeId {
        if reach[n as usize] {
            if let Some(own) = own_error(d, n) {
                index.insert(n, sources.len());
                sources.push((n, own));
            }
        }
    }
    let words = sources.len().div_ceil(64);
    // Per node, the id of its source set in `sets`; set 0 is the empty one.
    let mut sets: Vec<Vec<u64>> = vec![vec![0; words]];
    let mut interned: rustc_hash::FxHashMap<Vec<u64>, u32> = Default::default();
    interned.insert(vec![0; words], 0);
    let mut set_of: Vec<u32> = vec![0; reach.len()];
    for n in 0..reach.len() {
        if !reach[n] {
            continue;
        }
        let args = &d.graph.get(n as NodeId).args;
        let mine = index.get(&(n as NodeId)).copied();
        let first = args.first().map_or(0, |a| set_of[*a as usize]);
        if mine.is_none() && args.iter().all(|a| set_of[*a as usize] == first) {
            set_of[n] = first;
            continue;
        }
        let mut u = sets[first as usize].clone();
        for a in args.iter() {
            for (w, x) in u.iter_mut().zip(&sets[set_of[*a as usize] as usize]) {
                *w |= x;
            }
        }
        if let Some(i) = mine {
            u[i / 64] |= 1 << (i % 64);
        }
        set_of[n] = *interned.entry(u.clone()).or_insert_with(|| {
            sets.push(u);
            (sets.len() - 1) as u32
        });
    }
    let at: Vec<Option<NodeId>> = sources.iter().map(|(n, _)| d.frame.evaluated.get(*n)).collect();
    outcomes
        .iter()
        .map(|roots| {
            let mut have = vec![0u64; words];
            for r in roots.iter().chain(&assumed) {
                for (w, x) in have.iter_mut().zip(&sets[set_of[*r as usize] as usize]) {
                    *w |= x;
                }
            }
            // Close over the conditions the sources were evaluated under.
            let mut done = vec![0u64; words];
            while have != done {
                let fresh: Vec<usize> = (0..sources.len()).filter(|i| have[i / 64] >> (i % 64) & 1 == 1 && done[i / 64] >> (i % 64) & 1 == 0).collect();
                done.clone_from(&have);
                for i in fresh {
                    if let Some(a) = at[i] {
                        for (w, x) in have.iter_mut().zip(&sets[set_of[a as usize] as usize]) {
                            *w |= x;
                        }
                    }
                }
            }
            let mut error = d.graph.leaf(Op::ConstBool(false));
            for (i, (_, own)) in sources.iter().enumerate() {
                if have[i / 64] >> (i % 64) & 1 == 0 {
                    continue;
                }
                let term = match at[i] {
                    Some(a) => d.graph.fold(Op::And, vec![a, *own]),
                    None => *own,
                };
                error = d.graph.fold(Op::Or, vec![error, term]);
            }
            error
        })
        .collect()
}

fn own_error<A: GraphArith>(d: &mut Symbolic<A>, n: NodeId) -> Option<NodeId> {
    let node = d.graph.get(n);
    let (op, a) = (node.op.clone(), node.args.first().copied());
    // "Can a lane's value here be a SET?" assumes every other operator's own
    // error holds (an inner `Flr` is a singleton): where one does not, that
    // operator is itself a source in the same cone. Plain abstractness would
    // make every floor of the player's position after a `move` a runtime check.
    let own = match op {
        Op::Flr if d.abstract_beneath_lane_ops(a?) && !within_one_integer(d, a?) => undecided(d, n),
        // A fork's coverage: the lane spans at most its arity's cells.
        Op::Fork(cut, k) if d.abstract_beneath_lane_ops(a?) => {
            let ways = d.graph.fork_ways(k);
            let covered = d.graph.fold(Op::ForkOk(cut.grid(), ways), vec![a?]);
            d.graph.fold(Op::Not, vec![covered])
        }
        // Only where a LANE can hold `c` both ways (`Symbolic::lane_undecidable`):
        // a condition the kernel decides per lane owns nothing.
        Op::Sel if d.lane_undecidable(a?) => undecided(d, a?),
        // Overflow is an assertion: a wrapped or saturated result (or endpoint)
        // is not the result, so the lane declines, never wraps or widens silently.
        // Not where the static ranges put the exact result inside the range;
        // `NoWrap` folds to true where the literal operand cannot overflow
        // (`one_operand`) and the lowering's interval fold decides it where the
        // hulls do.
        ref op if A::range_error(op) && !d.bounded(n) => {
            let fits = d.graph.fold(Op::NoWrap, vec![n]);
            d.graph.fold(Op::Not, vec![fits])
        }
        // The assumption, checked on the raw operand: `Lo`/`Hi` of a number
        // are the number.
        Op::Restrict(lo, hi) => {
            let x = a?;
            let (klo, khi) = (d.graph.leaf(Op::Const(lo, lo)), d.graph.leaf(Op::Const(hi, hi)));
            let (vlo, vhi) = (d.graph.fold(Op::Lo, vec![x]), d.graph.fold(Op::Hi, vec![x]));
            let below = d.graph.fold(Op::Lt, vec![vlo, klo]);
            let above = d.graph.fold(Op::Gt, vec![vhi, khi]);
            d.graph.fold(Op::Or, vec![below, above])
        }
        _ => return None,
    };
    (d.graph.get(own).op != Op::ConstBool(false)).then_some(own)
}

/// Does every lane's value of `n` lie within one integer, so that its floor
/// is exact by construction (a floor fork's fragment, a literal whose ends
/// share a floor, a select of such values, a point)?
fn within_one_integer<A: GraphArith>(d: &Symbolic<A>, n: NodeId) -> bool {
    let node = d.graph.get(n);
    match node.op {
        Op::Fork(Cut::Floors, _) => true,
        Op::Const(lo, hi) => A::num_eq(A::flr(A::from_lit(lo)), A::flr(A::from_lit(hi))),
        Op::Sel => within_one_integer(d, node.args[1]) && within_one_integer(d, node.args[2]),
        _ => !d.abstract_beneath_lane_ops(n),
    }
}

/// `not Known(b)`: the lane holds `b` undecided.
fn undecided<A: GraphArith>(d: &mut Symbolic<A>, b: NodeId) -> NodeId {
    let k = d.graph.fold(Op::Known, vec![b]);
    d.graph.fold(Op::Not, vec![k])
}

#[cfg(test)]
mod tests {
    use super::super::domain::Domain;
    use super::*;
    use crate::transpile::graph::Ty;
    use celeste_core::arith::Fixed;

    fn interval(d: &mut Symbolic<Fixed>, i: u32) -> NodeId {
        d.graph.set_cell_kind(i, Ty::Ival);
        d.forget_intervals();
        d.graph.leaf(Op::Cell(i))
    }

    /// Where a source was evaluated is read for sources too: where `g` is
    /// undefined, so is the site `g > 0` of `f`.
    #[test]
    fn the_guard_a_source_was_evaluated_under_is_read_for_sources_too() {
        let mut d = Symbolic::default();
        let (x, y) = (interval(&mut d, 0), interval(&mut d, 1));
        let (f, g, zero) = (d.graph.fold(Op::Flr, [x]), d.graph.fold(Op::Flr, [y]), d.graph.leaf(Op::Const(0, 0)));
        let at = d.graph.fold(Op::Gt, [g, zero]);
        d.evaluated_at(&f, &at);
        let e = for_outcomes(&mut d, &[vec![f]])[0];
        let (own_f, own_g) = (undecided(&mut d, f), undecided(&mut d, g));
        let there = d.graph.fold(Op::And, [at, own_f]);
        assert_eq!(e, d.graph.fold(Op::Or, [there, own_g]));
    }

    /// A select on a condition a lane can hold both ways owns its being
    /// decided (the split pass leaves none: a net under it).
    #[test]
    fn a_select_on_a_set_owns_its_condition_being_decided() {
        let mut d = Symbolic::default();
        let (x, zero, p) = (interval(&mut d, 0), d.graph.leaf(Op::Const(0, 0)), d.graph.leaf(Op::Cell(1)));
        let c = d.graph.fold(Op::Gt, [x, zero]);
        let sel = d.graph.fold(Op::Sel, [c, p, zero]);
        let e = for_outcomes(&mut d, &[vec![sel]])[0];
        assert_eq!(e, undecided(&mut d, c));
    }
}
