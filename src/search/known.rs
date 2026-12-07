//! A KNOWN solution against the search's pruning (plans/architecture.md
//! "Checks"; `check known`, and `search --prefer` when it wins by the
//! horizon): a wrong pruning step drops real winners silently, so the route
//! is stepped through the reference engine and checked at every step `s`:
//! * EVERY PRUNE of the level's forward (`prune::Prunes::each`), by its
//!   projection of the level's row (the state widened as the tree holds it):
//!   every FILTER keeps it at every step past the start, its winning leaf
//!   too; every CUT expands it at every step before its exit. (A mid-frame row also carries the split frame's
//!   cut widening, which `Rt2::widen_to` does not: of the floors' `state`
//!   and `collideable`, which no cut reads; the ladder admits mid-frame
//!   rows by construction, and level -1 decides by the shape and the cell,
//!   which no widening moves);
//! * at a frame boundary: its projection is a node of W's support whose
//!   `W_s` holds its exact remainder (the concrete search's admission test)
//!   and, where the level filters the next, it is REACHED
//!   (`reach::inside_w`) with a deadline >= s;
//! * with `Route::hulls` (whole frames only), THE HULL FORWARD'S CLAIM.
//!
//! The route survives when ONE winning `rnd` lineage passes everywhere (the
//! concrete search is exhaustive over leaves); else each lineage's first
//! failing step is reported (`explain`), naming the prune or the check, and
//! the search FAILS.

use std::path::Path;

use anyhow::{anyhow, ensure, Result};
use celeste_engine::runtime2::Rt2;

use super::concrete::{rem_of, rem_raw, Side};
use super::driver::Arcs;
use super::rem::Rem;
use super::replay::Replay;
use crate::compiled::KernelLanes;
use crate::frame::Visited;
use crate::prune::{MarkFilter, Prunes, Recorded};
use crate::storage::Sk;

/// A known solution to check, and the filter the level's forward ran under.
pub(crate) struct Route<'a, N: Rem> {
    pub(crate) inputs: &'a [u8],
    pub(crate) filter: Option<&'a MarkFilter<'a, N>>,
    /// Also the hull forward's claim (`Hulls`): `rewrite check known`.
    pub(crate) hulls: bool,
}

/// What the hull forward's claim is checked against: tree, hulls, edges.
struct Hulls<N: Rem> {
    tree: crate::storage::layer::Tree<N>,
    visited: crate::storage::visited::VisitedSet<N>,
    edges: crate::storage::edges::EdgeStore<N>,
    /// The tree's start (its one frame-0 state, stored as the engine made it).
    start: Sk,
}

impl<N: Rem> Hulls<N> {
    /// The tree in `dir` through step `horizon`.
    fn open(dir: &Path, horizon: u32, s: &crate::settings::Settings) -> Result<Self> {
        let tree = crate::storage::layer::Tree::<N>::open(dir, horizon)?;
        let (visited, ..) = crate::frame::restore_visited::<N>(dir, horizon, s.room, s.threads(), None)?;
        let edges = crate::storage::edges::EdgeStore::<N>::open(dir, horizon)?;
        let starts: Vec<Sk> = tree.layer(0, None, s.threads())?.states_iter().collect();
        ensure!(starts.len() == 1, "{}: {} states at frame 0", dir.display(), starts.len());
        Ok(Hulls { tree, visited, edges, start: starts[0] })
    }
}

/// One level's pruning, as a route is checked against it.
struct Pruning<'a, N: Rem> {
    /// The level's W as the concrete search admits states; its arc phase.
    side: Side<'a, N>,
    arcs: &'a Arcs<N>,
    /// This level's reached nodes (the next level's filter), if it has one.
    reached: Option<&'a Visited<N>>,
    /// THE FORWARD'S PRUNES: the tree's (`Recorded::read`), the ladder's
    /// filter (`Route::filter`), the cuts its settings imply.
    prunes: Prunes<'a, N>,
    dir: &'a Path,
    hulls: Option<Hulls<N>>,
}

/// A failed check: its report line, and whether the FORWARD lost the state
/// (a prune, not in the tree), not the arc phase.
struct Miss {
    forward: bool,
    /// The tree does not hold it: the report explains (`explain`).
    lost: bool,
    what: String,
}

fn forward(what: String) -> Option<Miss> {
    Some(Miss { forward: true, lost: false, what })
}

fn lost(what: String) -> Option<Miss> {
    Some(Miss { forward: true, lost: true, what })
}

fn backward(what: String) -> Option<Miss> {
    Some(Miss { forward: false, lost: false, what })
}

/// A route state in the tree, with its exact remainder (`None`: no player).
type Held<N> = (Sk, Option<(N, N)>);

/// THE CHECK of a level's arc phase (`driver::arc_level`): the route against
/// its W (`arcs`), its reach marks (`reached`, if the level filters the
/// next) and every prune of the forward of the tree in `dir`; with
/// `Route::hulls` (whole frames only), against the hull forward's claim.
/// `Ok(None)`: no win by the horizon; `Ok(Some(f))`: it wins in frame `f` and
/// survives; an error: PRUNED.
pub(super) fn check_level<N: KernelLanes>(route: &Route<N>, arcs: &Arcs<N>, reached: Option<&Visited<N>>, dir: &Path) -> Result<Option<u32>> {
    let t0 = std::time::Instant::now();
    let (s, level, horizon) = (&*arcs.run.settings, arcs.run.level, arcs.horizon);
    let clock = s.clock();
    // The hull forward's claim keys every step's state: whole frames only.
    if route.hulls && s.split_frame {
        eprintln!("[known] the hull forward's claim is checked on whole frames only: not under --split-frame");
    }
    let hulls = (route.hulls && !s.split_frame).then(|| Hulls::open(dir, horizon, s)).transpose()?;
    let p = Pruning { side: arcs.side()?, arcs, reached, prunes: Prunes::of(s, Recorded::read(dir)?, route.filter), dir, hulls };
    let prunes = p.recorded_prunes()?;
    let run = Replay::<N>::of(route.inputs, Some(horizon), s)?;
    let Some((exit, winners)) = &run.exit else {
        eprintln!("[known] the known route does not exit by f{} ({} inputs): not checked", clock.frame_of(horizon), route.inputs.len());
        return Ok(None);
    };
    let frame = clock.frame_of(*exit);
    // A seeded run's winning leaf may be the next room just loaded, its
    // balloons' `y` not yet bobbed: their seeded phases have no view in the
    // tree (`Side::view`), so the winning step is taken as the tree takes it.
    let unseeded: Vec<(u32, Rt2<N>)> = if p.side.seeded { tree_leaves(&run, *exit, winners, route.inputs, s)? } else { Vec::new() };
    let winners = if p.side.seeded { &unseeded } else { winners };
    // Per step and state: the first check it fails (`None`: it passes), and
    // where the tree holds it (with `hulls`: its state and remainder).
    let mut verdicts: Vec<Vec<(Option<Miss>, Option<Held<N>>)>> = Vec::with_capacity(run.layers.len());
    for (s, layer) in run.layers.iter().enumerate() {
        let from = |parent: u32| if s == 0 { None } else { verdicts[s - 1][parent as usize].1 };
        let row = layer.iter().map(|(parent, b)| p.verdict(b, s as u32, *exit, from(*parent))).collect::<Result<_>>()?;
        verdicts.push(row);
    }
    // The winning leaves, made at the exit's step: the filters keep them.
    let leaves: Vec<Option<Miss>> = winners.iter().map(|(_, b)| p.pruned(b, *exit, true)).collect::<Result<_>>()?;
    // A winner survives when its leaf and every state of its lineage pass.
    let last = run.layers.len() - 1;
    let lineages: Vec<Vec<usize>> = winners.iter().map(|(w, _)| run.lineage(last, *w as usize)).collect();
    if lineages.iter().zip(&leaves).any(|(idx, leaf)| leaf.is_none() && idx.iter().enumerate().all(|(s, &i)| verdicts[s][i].0.is_none())) {
        let t = t0.elapsed().as_secs_f64();
        eprintln!(
            "[known] level {level}: the known route (exit f{frame}) survives every pruning step at h{horizon}: {} states over {exit} steps; every prune ({}), node and W at every frame boundary{}{}; {t:.2} s",
            run.layers.iter().map(Vec::len).sum::<usize>(),
            prunes.join(", "),
            if p.hulls.is_some() { ", in the tree, inside its hull, by a recorded edge at every step" } else { "" },
            if reached.is_some() { ", reached (the next level's filter)" } else { "" },
        );
        super::events::record(super::events::Event::Known(t));
        return Ok(Some(frame));
    }
    // Per winning lineage (at most 3): where the FORWARD lost the route (the
    // arc phase's misses after it follow from it), else its first failure;
    // step `exit` is its winning leaf's.
    let mut first: Option<(u32, String)> = None;
    for (k, idx) in lineages.iter().enumerate().take(3).filter(|(k, idx)| !lineages[..*k].contains(idx)) {
        let miss = |s: usize| if s <= last { verdicts[s][idx[s]].0.as_ref() } else { leaves[k].as_ref() };
        let state = |s: usize| if s <= last { &run.layers[s][idx[s]].1 } else { &winners[k].1 };
        let (s, what) = match (0..=last + 1).find(|&s| miss(s).is_some_and(|m| m.forward)) {
            Some(s) => (s, "is LOST BY THE FORWARD"),
            None => ((0..=last + 1).find(|&s| miss(s).is_some()).expect("a pruned lineage fails somewhere"), "is dropped by the arc phase"),
        };
        if first.as_ref().is_none_or(|(f, _)| (s as u32) < *f) {
            first = Some((s as u32, miss(s).expect("its miss").what.clone()));
        }
        eprintln!("[known] PRUNED at level {level}: the known route (exit f{frame}) {what} at step {s} ({}):", clock.show(s as u32));
        let per_frame = clock.per_frame as usize;
        for t in s.saturating_sub(per_frame)..=(s + per_frame).min(last + 1) {
            let (x, y) = rem_of::<N>(state(t))?;
            eprintln!(
                "[known]   step {t} ({}){}: {}\n[known]     state {} (remainder point ({x:?}, {y:?}))",
                clock.show(t as u32),
                if t > last { ", the winning leaf" } else { "" },
                miss(t).map_or("passes", |m| m.what.as_str()),
                crate::search::inspect::brief(&crate::search::inspect::project_all(state(t))[0])
            );
        }
        if s > last || miss(s).is_some_and(|m| m.lost) {
            match p.explain(&run, idx, s, state(s)) {
                Ok(lines) => lines.iter().for_each(|l| eprintln!("[known]   {l}")),
                Err(e) => eprintln!("[known]   (the kernels' successors could not be shown: {e:#})"),
            }
        }
    }
    let (first, text) = first.expect("a lineage");
    anyhow::bail!("the known route (exit f{frame}) is PRUNED at level {level} by step {first} ({}): {text} - a real winner the search drops (the [known] report above)", clock.show(first))
}

/// The winning leaves of a seeded run's exit at step `exit`, made by the
/// tree's own engine (unseeded: its `rnd` an interval) from the same
/// parents: what the forward's filters saw.
fn tree_leaves<N: KernelLanes>(run: &Replay<N>, exit: u32, winners: &[(u32, Rt2<N>)], inputs: &[u8], s: &crate::settings::Settings) -> Result<Vec<(u32, Rt2<N>)>> {
    let mut eng = crate::engines::reference::ReferenceEngine::<N>::new(s)?;
    let byte = inputs[s.clock().frame_of(exit) as usize - 1];
    let mut parents: Vec<u32> = winners.iter().map(|w| w.0).collect();
    parents.dedup();
    let mut out = Vec::new();
    for w in parents {
        for b in eng.step(&run.layers[exit as usize - 1][w as usize].1, byte)? {
            if crate::frame::wins_of(&b, s)?.iter().any(|&x| x) {
                out.push((w, b));
            }
        }
    }
    ensure!(!out.is_empty(), "the route's exit at step {exit} does not win under the tree's own engine");
    Ok(out)
}

impl<N: KernelLanes> Pruning<'_, N> {
    /// The prunes' names, once they are known to be the ones the tree's forward
    /// applied: the ladder's filter is the tree's (for an earlier horizon its
    /// marks are fewer, a stricter filter; the others are the tree's record's),
    /// and every horizon serves the check's.
    fn recorded_prunes(&self) -> Result<Vec<&'static str>> {
        let (dir, horizon) = (self.dir.display(), self.arcs.horizon);
        if let Some(f) = self.prunes.ladder {
            let (rec, want) = (crate::storage::record::Record::of(self.dir)?, f.record_line(&self.side.run.settings));
            let have = rec.get(MarkFilter::<N>::KEY);
            if have != Some(want.as_str()) {
                let stricter = have.and_then(MarkFilter::<N>::recorded_steps).is_some_and(|h| horizon < h);
                ensure!(stricter, "{dir}: the tree was filtered for {have:?}, the check's filter is {want:?}");
                eprintln!("[known] the ladder's filter for step {horizon}, the tree's for a later horizon ({have:?}): a stricter filter");
            }
        }
        for q in &self.prunes.each {
            if let Some(h) = q.horizon() {
                ensure!(horizon <= h, "{dir}: {} is for step {h}, below the check's step {horizon}", q.name());
            }
        }
        Ok(self.prunes.each.iter().map(|q| q.name()).collect())
    }

    /// Why the forward lost the route's state `want` at step `s` (no prune
    /// drops it): the tree's row a frame before, stepped by the level's
    /// kernels; the state among the successors (made, not kept) or not (a
    /// SOUNDNESS gap in the kernels), and the nearest ones.
    fn explain(&self, run: &Replay<N>, idx: &[usize], s: usize, want: &Rt2<N>) -> Result<Vec<String>> {
        use crate::search::inspect::{brief, project_onto, Proj};
        let (level, settings) = (self.side.run.level, &*self.side.run.settings);
        let per_frame = settings.clock().per_frame as usize;
        let s0 = s.checked_sub(per_frame).ok_or_else(|| anyhow!("the start is the tree's"))?;
        let tree = crate::storage::layer::Tree::<N>::open(self.dir, s as u32)?;
        let (sk, layer) = if s0 == 0 {
            (tree.layer(0, None, 1)?.states_iter().next().ok_or_else(|| anyhow!("no frame-0 state"))?, 0)
        } else {
            let (shape, key, cell) = self.side.key(&run.layers[s0][idx[s0]].1)?;
            let sk = key.and_then(|k| tree.sk(shape, k, cell)).ok_or_else(|| anyhow!("its state at step {s0} is not in the tree either"))?;
            (sk, tree.layer_of(sk, s0 as u32)?.ok_or_else(|| anyhow!("its state at step {s0} is not in the tree by then"))?)
        };
        let kernels = crate::compiled::Kernels::<N>::new(self.side.run)?;
        let mut blocks = vec![tree.row(layer, sk, settings.room)?];
        for k in 0..per_frame {
            blocks = crate::storage::wave::one_frame(&kernels, blocks, layer + 1 + k as u32)?.0;
        }
        let made: std::collections::BTreeSet<Proj> = blocks.into_iter().flat_map(|mut b| project_onto(&mut b, level)).collect();
        let want = project_onto(&mut self.side.view(want)?, level).remove(0);
        let one = made.contains(&want);
        let mut out = vec![
            format!(
                "the kernels from its state at step {s0} (the tree's row, layer {layer}, state {}): {} successors at step {s}; the route's state is {}",
                sk.show(),
                made.len(),
                if one { "ONE OF THEM (the forward made it and did not keep it, by no prune's verdict on its projection: the visited set, or a prune deciding otherwise in the forward)" } else { "NOT one of them: a SOUNDNESS gap in the kernels" }
            ),
            format!("  the route's state: {}", brief(&want)),
        ];
        let diff = |k: &Proj| -> Vec<String> {
            let names: std::collections::BTreeSet<&String> = k.keys().chain(want.keys()).collect();
            let show = |v: Option<&String>| v.map_or("-", String::as_str).to_string();
            names.into_iter().filter(|n| k.get(*n) != want.get(*n)).map(|n| format!("{n}: kernel {}, route {}", show(k.get(n)), show(want.get(n)))).collect()
        };
        let mut near: Vec<Vec<String>> = if one { Vec::new() } else { made.iter().map(diff).collect() };
        near.sort_by_key(Vec::len);
        out.extend(near.iter().take(5).map(|d| format!("  a kernel successor at distance {}: {}", d.len(), d.join("; "))));
        Ok(out)
    }

    /// THE HULL FORWARD'S CLAIM for `b` at step `s`: in the tree by `s`, its
    /// remainder inside its hull, and a recorded edge mapping its parent's
    /// (`from`) remainder to its own. Where the tree holds it, or the miss.
    fn hull_claim(&self, h: &Hulls<N>, b: &Rt2<N>, s: u32, sk: Option<Sk>, from: Option<Held<N>>, node: &str) -> Result<(Option<Miss>, Option<Held<N>>)> {
        let layer = sk.map(|sk| h.tree.layer_of(sk, s)).transpose()?.flatten();
        let Some((sk, layer)) = sk.zip(layer) else {
            return Ok((lost(format!("NOT IN THE TREE by step {s} ({node})")), None));
        };
        let r = rem_raw(b)?;
        let zero = N::from_i16(0);
        let (x, y) = r.unwrap_or((zero, zero));
        // (A full hull is not stored: it holds every remainder.)
        if let Some(info) = h.visited.state(sk.region, sk.key, sk.local as u32) {
            if !super::rem::holds::<N>(&info.hull, x, y) {
                return Ok((forward(format!("its remainder ({x:?}, {y:?}) is OUTSIDE its state's hull {:?} (state {}, layer {layer}; {node})", info.hull, sk.show())), None));
            }
        }
        if let Some((ps, pr)) = from {
            let pl = h.tree.layer_of(ps, s - 1)?.expect("a held parent is in the tree");
            let edges: Vec<_> = h.edges.out_of(pl + 1, &[ps], 1)?.into_iter().filter(|e| e.1 == sk).map(|e| h.edges.pair(e.2)).collect();
            let pfrom = pr.unwrap_or((zero, zero));
            if !edges.iter().flatten().any(|t| super::rem::maps::<N>(t, pfrom, r)) {
                return Ok((forward(format!("no recorded edge from its parent (state {}, layer {pl}) takes the parent's remainder {pfrom:?} to {r:?}: {edges:?} ({node})", ps.show())), None));
            }
        }
        Ok((None, Some((sk, r))))
    }

    /// The first prune that prunes the state `b` at step `s`, of the filters
    /// (dropped where made) or the cuts (not expanded), decided on the level's
    /// row (`Side::view`, widened as the tree holds it) as the forward decides
    /// it.
    fn pruned(&self, b: &Rt2<N>, s: u32, filters: bool) -> Result<Option<Miss>> {
        let mut row = self.side.view(b)?;
        row.widen_to(self.side.run.level);
        for q in self.prunes.each.iter().filter(|q| q.is_filter() == filters) {
            if q.prunes(&row, s, &self.side.run.settings)?[0] {
                let does = if filters { "DROPS" } else { "does NOT EXPAND" };
                return Ok(forward(format!("{} {does} it at step {s}, horizon {:?} ({})", q.name(), q.horizon(), self.node_of(b)?)));
            }
        }
        Ok(None)
    }

    /// The state `b`'s node as a report names it.
    fn node_of(&self, b: &Rt2<N>) -> Result<String> {
        let (shape, key, cell) = self.side.key(b)?;
        let key = key.map_or("a code the tree never stored".to_string(), |k| format!("key {:#x}:{:#x}", k.0, k.1));
        Ok(format!("node shape {shape:#x} {key} cell {cell} {:?}", crate::storage::cells::cell_xy(cell)))
    }

    /// The first check state `b` at step `s` (its parent held at `from`; the
    /// route exits at step `exit`) fails, and where the tree holds it (with
    /// `hulls`). In the order the forward could lose it: a filter where it is
    /// made; not in the tree (the hull claim, W's support); a cut that leaves
    /// it unexpanded; then the arc phase's.
    fn verdict(&self, b: &Rt2<N>, s: u32, exit: u32, from: Option<Held<N>>) -> Result<(Option<Miss>, Option<Held<N>>)> {
        let (shape, key, cell) = self.side.key(b)?;
        // Level -1 looks a state up by its SHAPE, which no widening moves (it
        // writes number and boolean columns only, never the structure): the
        // forward's lookup (the widened row's) is then `l1 check`'s (the
        // state's own, `level_minus_one::check_route`).
        ensure!(shape == b.shape_hash(), "step {s}: the level's widening moved the state's shape {:#x} to {shape:#x}: level -1's lookups by shape would disagree", b.shape_hash());
        let node = self.node_of(b)?;
        // The filters run where rows are made, so on every step but the start
        // (the initial block is never made).
        if s > 0 {
            if let Some(m) = self.pruned(b, s, true)? {
                return Ok((Some(m), None));
            }
        }
        // The hull forward's claim, at every step (whole frames only).
        let mut held = None;
        if let Some(h) = &self.hulls {
            let sk = if s == 0 { Some(h.start) } else { key.and_then(|k| h.tree.sk(shape, k, cell)) };
            let (miss, at) = self.hull_claim(h, b, s, sk, from, &node)?;
            if miss.is_some() {
                return Ok((miss, None));
            }
            held = at;
        }
        // Every state before the exit's step is expanded on the route.
        let cut = if s < exit { self.pruned(b, s, false)? } else { None };
        if !self.side.run.settings.clock().boundary(s) {
            return Ok((cut, held));
        }
        // (The start is not looked up by its projection: the tree holds it
        // unwidened.)
        let Some(i) = (if s == 0 { self.arcs.start } else { self.side.node.get(shape, key, cell) }) else {
            let tree = crate::storage::layer::Tree::<N>::open(self.dir, s)?;
            let sk = key.and_then(|key| tree.sk(shape, key, cell));
            let layer = sk.map(|sk| tree.layer_of(sk, s)).transpose()?.flatten();
            let miss = match sk.zip(layer) {
                // In the tree, its W empty: a cut's (its successors never made) first.
                Some((sk, layer)) => cut.or_else(|| {
                    backward(format!("NOT IN W's SUPPORT: in the tree (layer {layer}, state {}) but its winning set is empty at every step by {} - a successor on the route was lost ({node})", sk.show(), self.arcs.horizon))
                }),
                None => lost(format!("NOT IN THE TREE by step {s}: the forward lost it since the step before (the kernels or the visited set: no prune drops it) ({node})")),
            };
            return Ok((miss, held));
        };
        if cut.is_some() {
            return Ok((cut, held));
        }
        let (x, y) = rem_of::<N>(b)?;
        let in_w = match self.side.w.at(s, i) {
            None => backward(format!("W_{s} of its node is EMPTY ({node})")),
            Some(r) if !r.contains(x, y) => backward(format!("its remainder ({x:?}, {y:?}) is OUTSIDE W_{s} of its node, {r:?} ({node})")),
            Some(_) => None,
        };
        if in_w.is_some() {
            return Ok((in_w, held));
        }
        // The start is reached whenever its W holds it (`reach::inside_w`).
        if let Some(m) = self.reached.filter(|_| s > 0) {
            let d = key.and_then(|key| m.deadline(shape, key, cell));
            if !d.is_some_and(|d| u32::from(d) >= s) {
                return Ok((backward(format!("NOT REACHED inside W (`reach::inside_w`): deadline {d:?}, step {s} needs one >= {s} - the next level's filter drops it ({node})")), held));
            }
        }
        Ok((None, held))
    }
}

#[cfg(test)]
mod tests {
    use crate::settings::Settings;
    use celeste_core::pico8_num::Pico8Num as P8;

    /// A BALLOON JUST LOADED IS THE TREE'S ALREADY: its `rnd` phase an
    /// interval and its `y` exact (not yet bobbed), so the seeded view leaves
    /// it. Seeding it looked up the winning leaf of a route into room (6,1)
    /// at a `y` the tree never stored: `[known] PRUNED` for a live route.
    #[test]
    fn the_seeded_view_leaves_a_loaded_balloon() {
        let s = Settings { room: (6, 1), ..Default::default() };
        let start = crate::engines::reference::ReferenceEngine::<P8>::new(&s).expect("engine").initial().expect("start");
        assert!(!start.objects_of_type(celeste_names::global("balloon")).is_empty(), "the room has balloons");
        let view = super::super::concrete::lookup_view(&start, &s).expect("a view");
        assert_eq!(celeste_engine::exact::exact_rows(&view), celeste_engine::exact::exact_rows(&start));
    }

    /// A SEEDED CHEST'S BERRY IS LOOKED UP AS THE TREE'S: room (1,3)'s 100%
    /// upload with its chest seeded (0.5) and not, until the player may touch
    /// the berry. Its `x` is all they differ in, and the seeded view does not.
    #[test]
    fn the_seeded_view_has_a_chests_berry_wherever_it_may_appear() {
        use crate::engines::reference::ReferenceEngine;
        let (seeds, inputs) = crate::concrete::parse_tas(&std::fs::read_to_string("tas/tasdatabase/100/upload/TAS26.tas").expect("the upload")).expect("a TAS");
        let tree = Settings { room: (1, 3), category: crate::settings::Category::Hundred, loading_jank: Some(6), balloon_seeds: seeds.map(|s| s.join(",")), ..Default::default() };
        let seeded = Settings { seed_chests: true, ..tree.clone() };
        let mut engines = [&tree, &seeded].map(|s| ReferenceEngine::<P8>::new(s).expect("an engine"));
        let mut at = engines.each_ref().map(|e| e.initial().expect("the start"));
        let bytes = celeste_engine::exact::exact_rows::<P8>;
        let mut berry = 0;
        for b in vec![0; crate::concrete::spawn_frame(&tree).expect("the spawn") as usize - 1].into_iter().chain(inputs) {
            let next = [0, 1].map(|i| engines[i].frame(&at[i], b).expect("a frame"));
            if next[0].len() > 1 {
                break;
            }
            at = next.map(|mut n| n.remove(0));
            berry += usize::from(bytes(&at[1]) != bytes(&at[0]));
            assert_eq!(bytes(&super::super::concrete::lookup_view(&at[1], &seeded).expect("a view")), bytes(&at[0]));
        }
        assert!(berry > 0, "no berry came out");
    }

    /// A WRONG CUT IS NAMED, WITH ITS STEP: room (1,0)'s arc gate (the win
    /// at (9,101), h35, its known route) passes `search --prefer` and
    /// `check known`; searched again with a deliberately wrong exit cut
    /// (`prune::FAULT`: the rows at the route's cell at step 30 not
    /// expanded, in the forward and the check alike, as a bug in the cut
    /// would be), its tree loses the route there, and `check known` FAILS
    /// at step 30, naming the cut - where it once said only "not in the
    /// tree" a step later. At step 20 the cut takes every state and ends
    /// the tree, which the check reads and names alike.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s kernels, three searches and three checks to h35, ~25 CPU-s"]
    fn check_known_names_a_wrong_cut_and_its_step() {
        let inputs = crate::concrete::read_inputs("gates/known_room10_win9-101.txt").expect("the known route");
        let s = Settings { win_at: Some((9, 9, 101, 101)), ..Settings::default() };
        let search = |dir: &std::path::Path, prefer: Option<&[u8]>| {
            let spec = super::super::SearchSpec { settings: &s, level: "r0sx", horizon: 35, ceiling: false, dir, bound_only: true, prefer, dual: None };
            super::super::run(&spec).expect("the search")
        };
        let base = crate::testutil::TestDir::new("known-fault");
        let clean = base.join("clean");
        search(&clean, Some(&inputs));
        super::super::check_known(&clean, &inputs, None, &s).expect("the known route survives the clean search");
        // The route's state at step 30 (one: the room draws no `rnd`).
        let run = super::super::replay::Replay::<P8>::of(&inputs, Some(35), &s).expect("the replay");
        assert_eq!(run.layers[30].len(), 1, "one state at step 30");
        let cell = crate::storage::cells::block_cells(&run.layers[30][0].1).expect("its cell")[0];
        *crate::prune::FAULT.lock().expect("the fault") = Some((30, cell));
        let faulted = base.join("faulted");
        search(&faulted, None);
        let err = super::super::check_known(&faulted, &inputs, None, &s).expect_err("the faulted cut drops the known route");
        let text = format!("{err:#}");
        assert!(text.contains("PRUNED at level r0sx by step 30"), "{text}");
        assert!(text.contains("the exit cut does NOT EXPAND it at step 30"), "{text}");
        // At step 20 the route's cell is every state's: the cut ends the
        // tree there, and the check still reads it and names the cut.
        let cell = crate::storage::cells::block_cells(&run.layers[20][0].1).expect("its cell")[0];
        *crate::prune::FAULT.lock().expect("the fault") = Some((20, cell));
        let dead = base.join("dead");
        search(&dead, None);
        assert_eq!(crate::frame::tree_first_win_through::<P8>(&dead.join("level00"), 35).expect("the tree"), None, "the faulted tree ends before step 35");
        let err = super::super::check_known(&dead, &inputs, None, &s).expect_err("the faulted cut drops the known route");
        let text = format!("{err:#}");
        assert!(text.contains("PRUNED at level r0sx by step 20") && text.contains("the exit cut does NOT EXPAND it at step 20"), "{text}");
    }
}
