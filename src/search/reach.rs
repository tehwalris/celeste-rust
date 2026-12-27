//! FORWARD REACHABILITY over a finished tree's recorded edges, one dataflow
//! (`forward` over a `Flow`); out-edges are read at a node's first reach and
//! kept (decoding them every frame made a frame's cost grow with the reach).
//! Its flows: `inside_w` (the next level's filter), `exact` (a test oracle of
//! the hull forward's soundness) and `check::replay`.

use anyhow::Result;
use rustc_hash::FxHashMap;

use super::arcs::{Circle, Piece, Region, RegionRef, Seg};
use super::backward::Winning;
use super::rem::{Pair, Point, Rem};
use crate::storage::edges::EdgeStore;
use crate::storage::Sk;

/// A FORWARD DATAFLOW over recorded edges (`forward`): nodes (a state, or
/// W's node), each with its out-edges `(target, transfer)` read once; a
/// node's set at a frame pushed along them, the pushes into a target closed
/// into its set at the next.
pub(crate) trait Flow: Sync {
    type Node: Copy + Ord + Send + Sync;
    /// A node's set of remainders at a frame.
    type Set: Send + Sync;
    /// What one push gives its target (pieces of an image; a hull).
    type Part: Send + Sync;
    /// A closing worker's scratch.
    type Scratch: Default;
    /// Read the out-edges of `nodes` (reached at frame `t`) not read yet.
    fn load(&mut self, t: u32, nodes: &[Self::Node]) -> Result<()>;
    /// Node `n`'s out-edges `(target, transfer)`.
    fn out(&self, n: Self::Node) -> &[(Self::Node, u32)];
    /// Node `n`'s `set` at `t` pushed along transfer `x` into target `m`:
    /// its parts into `out` (none: nothing passes).
    fn push(&self, t: u32, n: Self::Node, set: &Self::Set, m: Self::Node, x: u32, out: &mut Vec<Self::Part>);
    /// Target `m`'s set at `t + 1` from its pushes `(m, part)` (`None`:
    /// none).
    fn close(&self, t: u32, m: Self::Node, parts: &[(Self::Node, Self::Part)], sc: &mut Self::Scratch) -> Result<Option<Self::Set>>;
    /// The sets made at frame `t` (a flow that keeps its sets keeps them).
    fn made(&mut self, _t: u32, _sets: &[(Self::Node, Self::Set)]) -> Result<()> {
        Ok(())
    }
}

/// The out-edges `(target, transfer)` of `sources`, each with the frame its
/// edges are recorded at (its layer + 1, once: a later visit has the same
/// successors), in any order.
pub(crate) fn out_edges<N: Rem>(store: &EdgeStore<N>, mut sources: Vec<(u32, Sk)>, threads: usize) -> Result<Vec<((u32, Sk), Vec<(Sk, u32)>)>> {
    sources.sort_unstable();
    let mut out: Vec<((u32, Sk), Vec<(Sk, u32)>)> = Vec::with_capacity(sources.len());
    for at in sources.chunk_by(|a, b| a.0 == b.0) {
        let first = out.len();
        out.extend(at.iter().map(|&s| (s, Vec::new())));
        let ids: Vec<Sk> = at.iter().map(|s| s.1).collect();
        for (k, dst, x) in store.out_of(at[0].0, &ids, threads)? {
            out[first + k].1.push((dst, x));
        }
    }
    Ok(out)
}

/// Nodes a pushing task takes; targets a closing task takes.
const PUSH_CHUNK: usize = 64;
const CLOSE_CHUNK: usize = 256;

/// THE FORWARD of `flow` from `start` (frame 0) to `horizon`: per frame
/// every node with a set pushes along its out-edges, the pushes into each
/// target closed (both in parallel; the pushes' order is no matter: a
/// close is order-free). `visit(t, sets)` sees each frame's sets (by
/// node) up to the last with one, at most `horizon`.
pub(crate) fn forward<F: Flow>(flow: &mut F, start: Vec<(F::Node, F::Set)>, horizon: u32, threads: usize, mut visit: impl FnMut(u32, &[(F::Node, F::Set)]) -> Result<()>) -> Result<()> {
    let pool = crate::par::Pool::new(threads);
    let mut cur = start;
    for t in 0..=horizon {
        visit(t, &cur)?;
        if t == horizon || cur.is_empty() {
            break;
        }
        flow.load(t, &cur.iter().map(|c| c.0).collect::<Vec<F::Node>>())?;
        let (fl, cur_ref) = (&*flow, &cur);
        let mut pushed: Vec<(F::Node, F::Part)> = pool
            .chunks(cur.len(), PUSH_CHUNK, |lo, hi| {
                let (mut out, mut tmp) = (Vec::new(), Vec::new());
                for (n, set) in &cur_ref[lo..hi] {
                    for &(m, x) in fl.out(*n) {
                        fl.push(t, *n, set, m, x, &mut tmp);
                        out.extend(tmp.drain(..).map(|p| (m, p)));
                    }
                }
                out
            })
            .into_iter()
            .flatten()
            .collect();
        pushed.sort_unstable_by_key(|e| e.0);
        // The targets, each with its pushes.
        let mut groups: Vec<(usize, usize)> = Vec::new();
        let mut a = 0;
        while a < pushed.len() {
            let b = a + pushed[a..].partition_point(|e| e.0 == pushed[a].0);
            groups.push((a, b));
            a = b;
        }
        let (pushed_ref, groups_ref) = (&pushed, &groups);
        let next: Vec<(F::Node, F::Set)> = pool
            .map_with(groups.len().div_ceil(CLOSE_CHUNK), || Ok(F::Scratch::default()), |sc, c| {
                let mut out = Vec::new();
                for &(a, b) in &groups_ref[c * CLOSE_CHUNK..((c + 1) * CLOSE_CHUNK).min(groups_ref.len())] {
                    let m = pushed_ref[a].0;
                    if let Some(set) = fl.close(t, m, &pushed_ref[a..b], sc)? {
                        out.push((m, set));
                    }
                }
                Ok(out)
            })?
            .into_iter()
            .flatten()
            .collect();
        drop(pushed);
        flow.made(t + 1, &next)?;
        cur = next;
    }
    Ok(())
}

/// A reached set past this many segments becomes its node's W (`inside_w`), for
/// the next level's filter.
pub(crate) const REACH_SEGS: usize = 32;

/// `inside_w`'s flow: a node a W node, its set its own (`Some`) or its W at
/// the frame (`None`). Its out-edges: from a non-win source to a node with
/// a set at or past the edge's frame (the others carry nothing), 8 B each.
struct InsideW<'a, N: Rem> {
    store: &'a EdgeStore<N>,
    /// The transfers, by id.
    pairs: &'a [Pair<N>],
    w: &'a Winning<N::C>,
    /// The win states, sorted: never expanded, so never left.
    wins: Vec<Sk>,
    segs: usize,
    threads: usize,
    out: FxHashMap<u32, Box<[(u32, u32)]>>,
}

impl<N: Rem> Flow for InsideW<'_, N> {
    type Node = u32;
    type Set = Option<Region<N::C>>;
    type Part = Piece<Point<N>>;
    type Scratch = (Vec<Piece<Point<N>>>, Vec<Seg<Point<N>>>);

    fn load(&mut self, _t: u32, nodes: &[u32]) -> Result<()> {
        let new = nodes.iter().filter(|i| !self.out.contains_key(i)).map(|&i| self.w.node(i)).map(|n| (n.layer + 1, n.id)).collect();
        for ((f, s), edges) in out_edges(self.store, new, self.threads)? {
            let mut l: Vec<(u32, u32)> = Vec::new();
            if self.wins.binary_search(&s).is_err() {
                l.extend(edges.into_iter().filter_map(|(dst, x)| Some((self.w.index(dst).filter(|&m| self.w.node(m).last() >= f)?, x))));
            }
            l.sort_unstable();
            l.dedup();
            self.out.insert(self.w.index(s).expect("a reached node"), l.into_boxed_slice());
        }
        Ok(())
    }

    fn out(&self, n: u32) -> &[(u32, u32)] {
        &self.out[&n]
    }

    /// Into the targets with a set at `t + 1`.
    fn push(&self, t: u32, n: u32, set: &Self::Set, m: u32, x: u32, out: &mut Vec<Self::Part>) {
        if self.w.at(t + 1, m).is_none() {
            return;
        }
        let r: RegionRef<N::C> = match set {
            Some(r) => r.as_ref(),
            None => self.w.at(t, n).expect("a node reached in W has a set"),
        };
        let (x, y) = self.pairs[x as usize];
        r.push(x, y, out);
    }

    /// Clipped into `W_{t+1}(m)`, united.
    fn close(&self, t: u32, m: u32, parts: &[(u32, Self::Part)], (clipped, scratch): &mut Self::Scratch) -> Result<Option<Self::Set>> {
        let wm = self.w.at(t + 1, m).expect("a target has a winning set");
        clipped.clear();
        for &(_, pc) in parts {
            wm.clip_into(pc, clipped);
        }
        // (Past the most a set holds, as past `segs`: W's.)
        Ok(match Region::try_from_pieces(clipped, scratch, N::C::MAX_SEGS) {
            Some(r) if r.is_empty() => None,
            Some(r) if r.n_segs() <= self.segs => Some(Some(r)),
            _ => Some(None),
        })
    }
}

/// FORWARD inside W: `R_t(i)`, the remainders with which node `i` is reached
/// at frame `t` from the start (at `point`) and still wins: `R_0 = {point}`,
/// `R_{t+1}(m) = U push_e(R_t(p)) ∩ W_{t+1}(m)`, over the edges' transfers
/// `pairs` (as `w`'s backward); `each(t, i)` every non-empty one. Per node the
/// LAST frame its `R` is non-empty (`u32::MAX`: never), and the nodes and
/// out-edges loaded. Sound as a filter where W's deadline is: a concrete
/// winner's remainder at `t` is in `W_t` of its node and is the image of its
/// remainder at `t - 1` along the recorded edge (the arc model `check arcs`
/// probes), so by induction it is in `R_t`; tighter, as a node W lets win only
/// from remainders no path brings is not marked. A set past `segs` segments
/// becomes `W_t` (a superset: the filter only loosens), which bounds the memory
/// (W's sets are shared).
#[allow(clippy::too_many_arguments)]
pub(crate) fn inside_w<N: Rem>(store: &EdgeStore<N>, pairs: &[Pair<N>], w: &Winning<N::C>, wins: Vec<Sk>, start: Option<u32>, point: (Point<N>, Point<N>), horizon: u32, segs: usize, threads: usize, mut each: impl FnMut(u32, u32)) -> Result<(Vec<u32>, [usize; 2])> {
    let mut last = vec![u32::MAX; w.len()];
    let mut cur: Vec<(u32, Option<Region<N::C>>)> = Vec::new();
    if let Some(s) = start.filter(|&s| w.at(0, s).is_some_and(|r| r.contains(point.0, point.1))) {
        cur.push((s, Some(Region::point(point))));
    }
    let mut flow = InsideW { store, pairs, w, wins, segs, threads, out: FxHashMap::default() };
    forward(&mut flow, cur, horizon, threads, |t, cur| {
        for (m, _) in cur {
            last[*m as usize] = t;
            each(t, *m);
        }
        if t < horizon && t % 16 == 0 && !cur.is_empty() {
            let own: Vec<usize> = cur.iter().filter_map(|c| c.1.as_ref()).map(|r| r.n_segs()).collect();
            eprintln!("[arc] reach f{t:03}: {} nodes ({} own sets, {} segments; the rest W's)", cur.len(), own.len(), own.iter().sum::<usize>());
        }
        Ok(())
    })?;
    let marked = last.iter().filter(|&&l| l != u32::MAX).count();
    eprintln!("[arc] reach: {marked} of {} nodes reached inside W from the start", w.len());
    Ok((last, [flow.out.len(), flow.out.values().map(|l| l.len()).sum()]))
}

/// THE EXACT REACH, a test oracle (the hull forward is checked against
/// it): over the tree in `dir` up to `horizon` (search steps) from its start
/// at `point` (`concrete::rem_of`'s encoding), `R_{t+1}(m) = U_e
/// push_e(R_t(p))` over the edges recorded at `t + 1`; `visit(t, states)`
/// sees each frame (by state). Per state the LAST frame it is reached at.
/// Exact in the remainder the tree's rows widen: an empty `R_t` means no
/// path of the level's game reaches the state at `t`; bounded by what the
/// tree kept (a level -1 drop, a filter). A set past `MAX_SEGS` segments
/// FAILS (the oracle never coarsens).
#[cfg(test)]
pub(crate) mod exact {
    use crate::search::arcs::Fixed16;
    use anyhow::Result;
    use rustc_hash::FxHashMap;

    use super::super::arcs::{Piece, Region, Seg};
    use super::Flow;
    use crate::storage::Sk;
    use celeste_core::pico8_num::Pico8Num as P8;

    /// The most x segments a reached set holds.
    const MAX_SEGS: usize = 1 << 10;

    /// The exact reach's flow: a node a state, its out-edges read at its
    /// layer + 1 (the tree's), a win's none.
    struct Exact {
        seeds: super::super::backward::Seeds<P8>,
        tree: crate::storage::layer::Tree<P8>,
        layers: Vec<crate::storage::layer::Layer<P8>>,
        wins: Vec<Sk>,
        out: FxHashMap<Sk, Box<[(Sk, u32)]>>,
        threads: usize,
    }

    impl Flow for Exact {
        type Node = Sk;
        type Set = Region<Fixed16>;
        type Part = Piece;
        type Scratch = Vec<Seg>;

        fn load(&mut self, t: u32, nodes: &[Sk]) -> Result<()> {
            while self.layers.len() <= t as usize {
                self.layers.push(self.tree.layer(self.layers.len() as u32, None, self.threads)?);
            }
            let mut new = Vec::new();
            for &s in nodes.iter().filter(|s| self.wins.binary_search(s).is_err() && !self.out.contains_key(s)) {
                match (0..=t as usize).rev().find(|&f| self.layers[f].contains(s)) {
                    Some(f) => new.push((f as u32 + 1, s)),
                    None => anyhow::bail!("f{t}: state {} is reached with an EXACT remainder set but is in no layer of the tree: the hull forward lost it", s.show()),
                }
            }
            for ((_, s), edges) in super::out_edges(&self.seeds.store, new, self.threads)? {
                self.out.insert(s, edges.into_boxed_slice());
            }
            Ok(())
        }

        fn out(&self, s: Sk) -> &[(Sk, u32)] {
            self.out.get(&s).map_or(&[], |l| l)
        }

        fn push(&self, _t: u32, _s: Sk, set: &Region<Fixed16>, _m: Sk, x: u32, out: &mut Vec<Piece>) {
            let (tx, ty) = self.seeds.store.pairs()[x as usize];
            set.as_ref().push(tx, ty, out);
        }

        /// United (which must fit `MAX_SEGS` segments).
        fn close(&self, _t: u32, _m: Sk, parts: &[(Sk, Piece)], scratch: &mut Vec<Seg>) -> Result<Option<Region<Fixed16>>> {
            let mut v: Vec<Piece> = parts.iter().map(|p| p.1).collect();
            let u = Region::try_from_pieces(&mut v, scratch, MAX_SEGS).ok_or_else(|| anyhow::anyhow!("an exactly reached set past {MAX_SEGS} segments"))?;
            Ok((!u.is_empty()).then_some(u))
        }
    }

    pub(crate) fn reach(dir: &std::path::Path, horizon: u32, point: (u32, u32), threads: usize, mut visit: impl FnMut(u32, &[(Sk, Region<Fixed16>)]) -> Result<()>) -> Result<FxHashMap<Sk, u32>> {
        let seeds = super::super::backward::Seeds::<P8>::load(dir, horizon)?;
        let tree = crate::storage::layer::Tree::open(dir, horizon)?;
        let wins = seeds.win_ids();
        let start = seeds.start;
        let mut flow = Exact { seeds, tree, layers: Vec::new(), wins, out: FxHashMap::default(), threads };
        let mut last: FxHashMap<Sk, u32> = FxHashMap::default();
        super::forward(&mut flow, vec![(start, Region::point(point))], horizon, threads, |t, cur| {
            for (s, _) in cur {
                last.insert(*s, t);
            }
            visit(t, cur)
        })?;
        Ok(last)
    }
}

#[cfg(test)]
mod tests {
    use super::super::backward::backward;
    use super::super::backward::tests::{random_graph, rng, sid, TestTree};
    use super::super::arcs::CIRCLE;
    use rustc_hash::FxHashSet;

    /// THE EXACT REACH HOLDS THE KNOWN ROUTE, its state at every frame with its
    /// exact remainder, room (1,0) to its synthetic gate win: an oracle that
    /// reached less would hold the hull forward to nothing.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s kernels and a forward, ~25 CPU-s"]
    fn the_exact_reach_holds_the_known_route_inside_the_tree() {
        use crate::engines::reference::ReferenceEngine;
        use celeste_core::arith::Fixed;
        let s = crate::settings::Settings { win_at: Some((9, 9, 101, 101)), threads: Some(4), ..Default::default() };
        let dir = crate::testutil::TestDir::new("reach");
        let run = crate::settings::Run::new(&s, crate::abstraction::Level::EXACT);
        let mut eng = ReferenceEngine::<Fixed>::new(&s).expect("engine");
        let mut row = eng.initial().expect("initial");
        crate::frame::grow_tree(&dir, crate::frame::Grow::to(35), None, None, &run, || Ok(Box::new(crate::compiled::Kernels::<Fixed>::new(&run))), || Ok(vec![row.clone()])).expect("forward");
        let tree = crate::storage::layer::Tree::<Fixed>::open(&dir, 35).expect("tree");
        let start = super::super::arcs::point(0);
        let mut reached = Vec::new();
        let last = super::exact::reach(&dir, 35, (start, start), 4, |_, cur| {
            reached.push(cur.to_vec());
            Ok(())
        })
        .expect("reach");
        assert!(reached[0].len() == 1 && last[&reached[0][0].0] == 0, "the start, at frame 0 only");
        assert!((last.len() as u64) < (0..=35).map(|f| tree.file(f).map_or(0, |x| x.header.states())).sum::<u64>(), "fewer states than the tree's");
        let known = crate::concrete::read_inputs(concat!(env!("CARGO_MANIFEST_DIR"), "/gates/known_room10_win9-101.txt")).expect("known route");
        for (t, &b) in (1..).zip(&known[..33]) {
            row = eng.step_one(&row, b).expect("one successor");
            let (shape, keys, cells) = crate::frame::widened_keys(&row, run.level, &tree.space).expect("keys");
            let sk = keys[0].and_then(|k| tree.sk(shape, k, cells[0])).expect("a tree state");
            let (x, y) = super::super::concrete::rem_of(&row).expect("rem");
            assert!(reached[t as usize].iter().any(|(s, r)| *s == sk && r.as_ref().contains(x, y)), "f{t}: the known route's state is not reached with its exact remainder");
        }
    }

    /// `inside_w` against the points themselves: from one start point every
    /// frame's reached set is finite, so walk every (node, point) through the
    /// edges whose guards take it, keeping those inside W.
    #[test]
    fn reach_is_the_forward_of_the_start_point_inside_w() {
        let mut r = rng(23);
        let mut nonempty = 0;
        for _ in 0..80 {
            let n = 3 + r(14);
            let (layers, edges, wins) = random_graph(&mut r, n);
            if edges.is_empty() {
                continue;
            }
            let horizon = 7;
            let tree = TestTree::new("reach", layers, &edges, wins.clone());
            let (store, seeds) = tree.open(horizon);
            let w = backward(&store, store.pairs(), &seeds, horizon, 2, None).expect("backward");
            let start = w.index(sid(0));
            let p0 = (r(CIRCLE), r(CIRCLE));
            let got = super::inside_w(&store, store.pairs(), &w, tree.win_ids(), start, p0, horizon, super::REACH_SEGS, 2, |_, _| {}).expect("reach").0;
            let mut want = vec![u32::MAX; w.len()];
            let inside = |t: u32, i: u32, p: (u32, u32)| w.index(sid(i)).and_then(|k| w.at(t, k)).is_some_and(|reg| reg.contains(p.0, p.1));
            let mut cur: FxHashSet<(u32, (u32, u32))> = FxHashSet::default();
            if inside(0, 0, p0) {
                cur.insert((0, p0));
                want[start.expect("a node") as usize] = 0;
            }
            for t in 0..horizon {
                let mut next = FxHashSet::default();
                for &(i, p) in &cur {
                    if wins.contains(&i) {
                        continue;
                    }
                    for e in edges.iter().filter(|e| e.0 == i) {
                        if let Some(q) = e.2.at(p.0).zip(e.3.at(p.1)).filter(|q| inside(t + 1, e.1, *q)) {
                            next.insert((e.1, q));
                            want[w.index(sid(e.1)).expect("inside W") as usize] = t + 1;
                        }
                    }
                }
                cur = next;
            }
            nonempty += want.iter().filter(|&&l| l != u32::MAX).count();
            assert_eq!(got, want);
        }
        assert!(nonempty > 50, "only {nonempty} reached nodes over the cases");
    }
}
