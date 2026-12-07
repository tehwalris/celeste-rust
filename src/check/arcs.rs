//! THE TRANSFERS AGAINST THE REFERENCE ENGINE (`rewrite check arcs`): every
//! record of frames `from..=to` has a transfer, and a sample per frame is
//! probed. From the source row at a remainder INSIDE its guards (corners and
//! middle: the cut points), the 64 inputs must reach the target at the
//! remainder the action predicts, and only at remainders some record of the
//! pair predicts; one point past a guard's end (doubles: one ulp), OUTSIDE
//! every guard of the pair, not at all. The probe steps the row at the level
//! (`ReferenceEngine::step_at`: the row read as the kernels read it).

use anyhow::{anyhow, Result};
use celeste_engine::runtime2::{Col, Rt2, AV};

use super::differential::{run as run_samples, spread, verdict, Ran};
use crate::engines::reference::ReferenceEngine;
use crate::frame::widened_keys;
use crate::search::arcs::{Act, Circle, Seg, Transfer};
use crate::search::concrete::{rem_of, rem_raw, Covered};
use crate::search::rem::{Pair, Point, Rem};
use crate::storage::edges::EdgeStore;
use crate::storage::layer::Tree;
use crate::storage::Sk;

pub struct Opts<'a> {
    pub dir: &'a std::path::Path,
    pub from: u32,
    pub to: u32,
    pub samples: usize,
    /// Check the CHECK: every x transfer's images moved, which must fail.
    pub fault: bool,
    /// At most this many reference fork paths a step (a sample past it is
    /// SKIPPED and counted).
    pub path_cap: Option<usize>,
    /// The tree's run.
    pub run: &'a crate::settings::Run,
}

struct Rec<N: Rem> {
    target: Sk,
    src: Sk,
    t: Pair<N>,
}

/// One sampled record's probes inside and outside its guards, the reference
/// steps they took, and every disagreement.
#[derive(Default)]
struct Sampled {
    inside: usize,
    outside: usize,
    steps: usize,
    bad: Vec<String>,
}

/// A point per axis.
type At<N> = (Point<N>, Point<N>);

/// A successor: its projection onto the level (shape, key, cell; no key: a
/// code the tree never stored) and its player's remainder (`None`: no player).
type Succ<N> = ((u64, Option<(u64, u64)>, u32), Option<At<N>>);

fn image<N: Rem>(t: &Pair<N>, p: At<N>) -> Option<At<N>> {
    t.0.at(p.0).zip(t.1.at(p.1))
}

/// Does `t` take `p` to `q` (`None`: no player at the end, so any)?
fn predicts<N: Rem>(t: &Pair<N>, p: At<N>, q: Option<At<N>>) -> bool {
    image::<N>(t, p).is_some_and(|i| q.is_none_or(|q| q == i))
}

/// `t` with its images moved: a monotone action collapsed onto its lowest
/// point's image, a constant moved by one point.
fn faulty<C: Circle>(t: Transfer<C>) -> Transfer<C> {
    let p = match &t.act {
        Act::Mono(m) => C::apply(m, t.guard.lo),
        Act::Const(c) => C::narrow((C::wide(*c) + 1) % C::wide(C::SIZE)),
    };
    Transfer { act: Act::Const(p), ..t }
}

struct Check<'a, N: Rem> {
    o: &'a Opts<'a>,
    tree: Tree<N>,
}

impl<N: Rem> Check<'_, N> {
    fn rem_cells(&self, b: &Rt2<N>) -> Option<(u32, u32)> {
        celeste_engine::shape::Anchors::of(b).player_xy(b, crate::compiled::ids().f_rem)
    }

    /// Every successor of `row` at remainder `rem`, over all 64 inputs.
    fn successors(&self, eng: &mut ReferenceEngine<N>, row: &Rt2<N>, rem: At<N>) -> Result<Vec<Succ<N>>> {
        let level = self.o.run.level;
        // As the kernels read it: projected onto the level (the start row is
        // stored exact), then the probe's remainder.
        let mut rt2 = row.clone_block();
        rt2.widen_to(level);
        if let Some((cx, cy)) = self.rem_cells(&rt2) {
            rt2.cols[cx as usize] = Col::U(AV::Num(N::at_point(rem.0)));
            rt2.cols[cy as usize] = Col::U(AV::Num(N::at_point(rem.1)));
        }
        let (mut out, mut ran) = (Vec::new(), Covered::default());
        for b in 0..64u8 {
            if ran.covers(b) {
                continue;
            }
            let (blocks, read) = eng.step_at(&rt2, b, level)?;
            ran.push(b, read);
            for blk in blocks {
                let q = rem_raw(&blk)?.map(|_| rem_of(&blk)).transpose()?;
                let (shape, keys, cells) = widened_keys(&blk, level, &self.tree.space)?;
                out.push(((shape, keys[0], cells[0]), q));
            }
        }
        Ok(out)
    }

    /// Record `r` of `frame`'s `recs`, probed.
    fn sample(&self, eng: &mut ReferenceEngine<N>, frame: u32, r: &Rec<N>, recs: &[Rec<N>]) -> Result<Sampled> {
        let mut out = Sampled::default();
        let (src, to) = (r.src, self.o.to);
        let layer = self.tree.layer_of(src, to)?.ok_or_else(|| anyhow!("state {}: in no frame through f{to}", src.show()))?;
        let row = self.tree.row(layer, src, self.o.run.settings.room)?;
        // The target by what it is (a hull tree records edges into states
        // it reaches later or never: not every target has a frame).
        let target = (self.tree.shape_of(r.target.region)?, Some(r.target.key), r.target.cell());
        let edge = format!("[check arcs] f{frame} pred {} -> {}", src.show(), r.target.show());
        let pair: Vec<&Rec<N>> = recs.iter().filter(|q| q.target == r.target && q.src == src).collect();
        let (gx, gy) = (r.t.0.guard, r.t.1.guard);
        let mid = |g: Seg<Point<N>>| N::C::narrow((N::C::wide(g.lo) + N::C::wide(g.hi)) / 2);
        let last = |g: Seg<Point<N>>| N::C::prev(g.hi);
        let has_player = self.rem_cells(&row).is_some();
        let inside = if has_player {
            vec![(gx.lo, gy.lo), (last(gx), last(gy)), (mid(gx), mid(gy)), (gx.lo, last(gy))]
        } else {
            vec![crate::search::rem::start_point::<N>()]
        };
        for p in inside {
            out.inside += 1;
            let succs = self.successors(eng, &row, p)?;
            out.steps += succs.len();
            let reached: Vec<Option<At<N>>> = succs.into_iter().filter(|(id, _)| *id == target).map(|(_, q)| q).collect();
            if !reached.iter().any(|q| predicts::<N>(&r.t, p, *q)) {
                out.bad.push(format!("{edge}: inside {p:?} the transfer {:?} predicts {:?}; the reference reaches the target with remainders {reached:?}", r.t, image::<N>(&r.t, p)));
            }
            let stray: Vec<At<N>> = reached.into_iter().flatten().filter(|q| !pair.iter().any(|o| predicts::<N>(&o.t, p, Some(*q)))).collect();
            if !stray.is_empty() {
                out.bad.push(format!("{edge}: inside {p:?} the reference reaches the target at {stray:?}, which no record of the pair taking the point predicts"));
            }
        }
        if has_player {
            let before = |v: Point<N>| (v > Point::<N>::default()).then(|| N::C::prev(v));
            let after = |v: Point<N>| (v < N::C::SIZE).then_some(v);
            let (mx, my) = (Some(mid(gx)), Some(mid(gy)));
            let past = [(before(gx.lo), my), (after(gx.hi), my), (mx, before(gy.lo)), (mx, after(gy.hi)), (after(gx.hi), after(gy.hi))];
            for p in past.into_iter().filter_map(|(x, y)| x.zip(y)).filter(|p| !pair.iter().any(|q| image::<N>(&q.t, *p).is_some())) {
                out.outside += 1;
                let succs = self.successors(eng, &row, p)?;
                out.steps += succs.len();
                if succs.iter().any(|(id, _)| *id == target) {
                    out.bad.push(format!("{edge}: OUTSIDE every guard of the pair at {p:?}, the reference reaches the target"));
                }
            }
        }
        Ok(out)
    }
}

pub fn run<N: Rem>(o: &Opts) -> Result<()> {
    let cfg = &*o.run.settings;
    crate::settings::check(o.run, o.dir)?;
    let graph = EdgeStore::<N>::open(o.dir, o.to)?;
    let check = Check { o, tree: Tree::<N>::open(o.dir, o.to)? };
    let (mut records, mut missing, mut sampled, mut skipped, mut bad) = (0, 0, 0, 0, 0);
    let mut total = Sampled::default();
    let t0 = std::time::Instant::now();
    for frame in o.from..=o.to {
        let all = graph.edges_at(frame, cfg.threads())?;
        let recs: Vec<Rec<N>> = all
            .iter()
            .filter_map(|e| graph.pair(e.xfer).map(|(x, y)| Rec { target: e.dst, src: e.src, t: (if o.fault { faulty(x) } else { x }, y) }))
            .collect();
        records += all.len();
        missing += all.len() - recs.len();
        // Checked in parallel (a reference engine per worker), reported in
        // record order.
        let picked: Vec<&Rec<N>> = spread(recs.len(), o.samples).into_iter().map(|k| &recs[k]).collect();
        let engine = || {
            let mut eng = ReferenceEngine::<N>::new(cfg)?;
            o.path_cap.inspect(|cap| eng.set_path_cap(*cap));
            Ok(eng)
        };
        sampled += picked.len();
        for ran in run_samples(cfg.threads(), picked.len(), engine, |eng, k| check.sample(eng, frame, picked[k], &recs))? {
            match ran {
                Ran::Skipped(why) => {
                    skipped += 1;
                    eprintln!("[check arcs] f{frame}: a record SKIPPED ({why})");
                }
                Ran::Done(s) => {
                    bad += s.bad.len();
                    s.bad.iter().for_each(|m| eprintln!("{m}"));
                    total = Sampled { inside: total.inside + s.inside, outside: total.outside + s.outside, steps: total.steps + s.steps, ..total };
                }
            }
        }
        eprintln!("[check arcs] f{frame:03}: {} records; so far {bad} disagreements, {} ref steps, {:.1} s", all.len(), total.steps, t0.elapsed().as_secs_f64());
    }
    println!("check arcs f{}-f{}: {records} records, {missing} without a transfer", o.from, o.to);
    println!(
        "agreement: {sampled} sampled records ({skipped} SKIPPED over the path cap); {} probes inside the guard, {} outside every guard, {bad} disagreements; {} reference steps",
        total.inside, total.outside, total.steps
    );
    verdict(sampled - skipped, missing + bad, || "check arcs: disagreement".into())
}
