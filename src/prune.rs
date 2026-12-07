//! THE FORWARD'S PRUNING (plans/architecture.md "The forward: hulls and
//! storage"): every row the forward drops or leaves unexpanded is one
//! `Prune`'s.
//! * FILTERS drop a row where it is made - an emission, a re-push, the
//!   frame's end - so at every step but the start.
//! * CUTS keep a row and never expand it: no successors, no edges, never
//!   re-pushed.
//!
//! The known-route check (`search::known`) holds a route against
//! `Prunes::each`, the list the forward's own forms come from: a prune the
//! forward applies is one the check sees.
//!
//! The prunes are the FORWARD's alone: the backward, the reach and the
//! concrete search are exact or exhaustive inside W and read none.
#![warn(unreachable_pub)]

use anyhow::{Context, Result};

use celeste_core::arith::Arithmetic;
use celeste_engine::runtime2::{Rt2, AV};

use crate::frame::Visited;
use crate::settings::Settings;

/// ONE PRUNING STEP of the forward, decided on the level's rows as the tree
/// holds them.
#[derive(Clone, Copy)]
pub(crate) enum Prune<'a, N: Arithmetic> {
    /// Filter, by shape and cell: no exit by the horizon.
    MinusOne(TreeL1),
    /// Filter, by the coarser level's node: not marked there.
    Ladder(&'a MarkFilter<'a, N>),
    /// Cut: the row left the start room or met the win rectangle
    /// (`frame::exits_of`). It is a win or a dying exit, and its next room
    /// has no kernels.
    Exit,
    /// Cut, under a win rectangle (`--win-at`, the summit's flag): a row
    /// that LEFT the room is no win, and its shape has no kernel.
    OutOfRoom,
    /// Cut, 100%: the berry can no longer be taken (`berry_lost`).
    BerryLost,
    /// Cut, the orb room: the chest opens too late.
    Orb(OrbCut),
}

impl<N: Arithmetic> Prune<'_, N> {
    pub(crate) fn name(&self) -> &'static str {
        match self {
            Prune::MinusOne(_) => "level -1",
            Prune::Ladder(_) => "the ladder's filter",
            Prune::Exit => "the exit cut",
            Prune::OutOfRoom => "the out-of-room cut",
            Prune::BerryLost => "the lost-berry cut",
            Prune::Orb(_) => "the orb cut",
        }
    }

    pub(crate) fn is_filter(&self) -> bool {
        matches!(self, Prune::MinusOne(_) | Prune::Ladder(_))
    }

    /// Its horizon in steps. The tree's frames depend on it, so the tree
    /// serves horizons up to it (`frame::grow_tree`).
    pub(crate) fn horizon(&self) -> Option<u32> {
        match self {
            Prune::MinusOne(l1) => Some(l1.h),
            Prune::Ladder(f) => Some(f.horizon),
            Prune::Orb(cut) => Some(cut.h),
            Prune::Exit | Prune::OutOfRoom | Prune::BerryLost => None,
        }
    }

    /// Per lane of `rows` (step `step`'s): does it prune the lane?
    pub(crate) fn prunes(&self, rows: &Rt2<N>, step: u32, s: &Settings) -> Result<Vec<bool>> {
        Ok(match self {
            Prune::MinusOne(l1) => {
                let shape = rows.shape_hash();
                crate::storage::cells::block_cells(rows)?.into_iter().map(|c| l1.drops(shape, c, step)).collect()
            }
            Prune::Ladder(f) => f.allowed(rows, step)?.into_iter().map(|ok| !ok).collect(),
            Prune::Exit => {
                let cut = crate::frame::exits_of(rows, s)?;
                #[cfg(test)]
                if let Some((at, cell)) = *FAULT.lock().expect("the fault") {
                    let cells = crate::storage::cells::block_cells(rows)?;
                    return Ok(cut.into_iter().zip(cells).map(|(cut, c)| cut || (at, cell) == (step, c)).collect());
                }
                cut
            }
            Prune::OutOfRoom => crate::frame::room_is(rows, s.room)?.into_iter().map(|here| !here).collect(),
            Prune::BerryLost => berry_lost(rows, s),
            Prune::Orb(cut) => orb_deadline_skip(rows, step, cut.h, s.clock()),
        })
    }
}

/// TESTS ONLY: a deliberately WRONG exit cut, which also cuts the rows of
/// step `.0` at cell `.1`. Process-global: nextest runs each test in its own
/// process.
#[cfg(test)]
pub(crate) static FAULT: std::sync::Mutex<Option<(u32, u32)>> = std::sync::Mutex::new(None);

/// THE PRUNES a TREE records, which its frames depend on (the others follow
/// from its settings and the ladder's marks).
#[derive(Clone, Copy, Default)]
pub(crate) struct Recorded {
    pub(crate) minus_one: Option<TreeL1>,
    pub(crate) orb: Option<OrbCut>,
}

impl Recorded {
    /// A new tree's in `dir`, for horizon `to` (steps) under `want` and `s`,
    /// recorded.
    pub(crate) fn start(dir: &std::path::Path, to: u32, want: Option<MinusOne>, s: &Settings) -> Result<Recorded> {
        Ok(Recorded { minus_one: TreeL1::start(want, dir, s)?, orb: OrbCut::start(to, dir, s)? })
    }

    /// The tree `dir`'s.
    pub(crate) fn read(dir: &std::path::Path) -> Result<Recorded> {
        Ok(Recorded { minus_one: TreeL1::read(dir)?, orb: OrbCut::recorded(dir)? })
    }
}

/// The tree `dir`'s record line `key`: `None` where it is `off`; an error
/// without the line (the prune is unknown) or where `parse` does not read it.
fn recorded<T>(dir: &std::path::Path, key: &str, parse: impl Fn(&[&str]) -> Option<T>) -> Result<Option<T>> {
    let rec = crate::storage::record::Record::of(dir)?;
    let v = rec.get(key).with_context(|| format!("{}: no `{key}` record: what its forward pruned is unknown", dir.display()))?;
    if v == "off" {
        return Ok(None);
    }
    let parsed = parse(&v.split_whitespace().collect::<Vec<_>>());
    Ok(Some(parsed.with_context(|| format!("{}: not a `{key}` line of this binary's: {v:?} (build the tree again)", dir.display()))?))
}

/// A FORWARD'S PRUNES under its settings.
pub(crate) struct Prunes<'a, N: Arithmetic> {
    s: &'a Settings,
    /// Every prune, filters first.
    pub(crate) each: Vec<Prune<'a, N>>,
    /// The filters as the wave reads them: level -1 per lane at every
    /// emission and re-push, the ladder per batch.
    pub(crate) minus_one: Option<TreeL1>,
    pub(crate) ladder: Option<&'a MarkFilter<'a, N>>,
}

impl<'a, N: Arithmetic> Prunes<'a, N> {
    /// Under `s`: the tree's `tree`, the coarser level's marks `ladder`.
    pub(crate) fn of(s: &'a Settings, tree: Recorded, ladder: Option<&'a MarkFilter<'a, N>>) -> Self {
        let each = [
            tree.minus_one.map(Prune::MinusOne),
            ladder.map(Prune::Ladder),
            Some(Prune::Exit),
            crate::frame::win_rect(s).map(|_| Prune::OutOfRoom),
            s.category.hundred().then_some(Prune::BerryLost),
            tree.orb.map(Prune::Orb),
        ];
        Prunes { s, each: each.into_iter().flatten().collect(), minus_one: tree.minus_one, ladder }
    }

    /// Per lane of a frame's rows: NOT expanded further, by some cut. The one
    /// place it is decided, on every unit's decoded rows (`wave::run_unit`),
    /// so a resume expands exactly what an uninterrupted run does. `step`:
    /// the rows' layer. A state not expanded has no edges, so it is never
    /// re-pushed; one expanded is re-pushed whatever a cut says later (the
    /// orb's deadline): sound, less pruned.
    pub(crate) fn not_expanded(&self, rows: &Rt2<N>, step: u32) -> Result<Vec<bool>> {
        let mut skip = vec![false; rows.width];
        for p in self.each.iter().filter(|p| !p.is_filter()) {
            for (w, cut) in skip.iter_mut().zip(p.prunes(rows, step, self.s)?) {
                *w |= cut;
            }
        }
        Ok(skip)
    }
}

/// 100%, per lane: can no successor take the room's berry any more? Not
/// taken (`got_fruit` false, not unknown) and nothing left that holds or
/// drops it - the fruit, the fly fruit (gone once it flew off), the key and
/// its chest, a fake wall. Exact: every state the row stands for is lost.
fn berry_lost<N: Arithmetic>(rt2: &Rt2<N>, s: &Settings) -> Vec<bool> {
    let ids = crate::compiled::ids();
    let sources = [ids.g_fruit, ids.g_fly_fruit, ids.g_key, ids.g_chest, ids.g_fake_wall];
    if sources.iter().any(|&g| !rt2.objects_of_type(g).is_empty()) {
        return vec![false; rt2.width];
    }
    crate::frame::got_fruit(rt2, s.room).into_iter().map(|taken| !taken).collect()
}

/// A SOUND LOWER BOUND on the frames from the big chest's opening to a win
/// (frames, split or not): the cart's is 79
/// (`tests::the_orb_deadline_is_below_the_carts_chest_to_orb_time`); 70
/// keeps a margin.
const ORB_MIN_FRAMES_AFTER_CHEST: u32 = 70;

/// Per lane in the orb room: is the chest still CLOSED too late to win by
/// the horizon, step `h`? Closed after step `step`, the chest opens at the
/// earliest in the draw of the frame the next step ends or is inside
/// (`Clock::frame_of(step + 1)`), and a win comes at least
/// `ORB_MIN_FRAMES_AFTER_CHEST` frames after: both counted in frames.
fn orb_deadline_skip<N: Arithmetic>(rt2: &Rt2<N>, step: u32, h: u32, clock: crate::settings::Clock) -> Vec<bool> {
    let ids = crate::compiled::ids();
    let late = clock.frame_of(step + 1) + ORB_MIN_FRAMES_AFTER_CHEST > clock.frame_of(h);
    let chest = rt2.objects_of_type(ids.g_big_chest).first().and_then(|&o| rt2.obj_field_cell(o, ids.f_state));
    match chest {
        Some(state) if late => (0..rt2.width).map(|l| rt2.cols[state as usize].at(l) == AV::Num(N::from_i16(0))).collect(),
        _ => vec![false; rt2.width],
    }
}

/// THE ORB CUT: in the orb room, where a win needs the orb, a row whose big
/// chest is still closed too late for the tree's horizon is not expanded
/// (`orb_deadline_skip`). The horizon is the step the tree was started for,
/// its record's `orb_cut` line (`off` elsewhere, or `h H`).
#[derive(Clone, Copy)]
pub(crate) struct OrbCut {
    pub(crate) h: u32,
}

impl OrbCut {
    const KEY: &'static str = "orb_cut";

    /// A new tree's cut for horizon `to` (steps) under `s`, recorded.
    fn start(to: u32, dir: &std::path::Path, s: &Settings) -> Result<Option<OrbCut>> {
        let cut = crate::frame::orb_required(s).then_some(OrbCut { h: to });
        crate::storage::record::update(dir, Self::KEY, cut.map_or("off".to_string(), |c| format!("h {}", c.h)))?;
        Ok(cut)
    }

    /// The cut the tree `dir` records (`None`: off).
    pub(crate) fn recorded(dir: &std::path::Path) -> Result<Option<OrbCut>> {
        recorded(dir, Self::KEY, |words| match words {
            ["h", h] => Some(OrbCut { h: h.parse().ok()? }),
            _ => None,
        })
    }
}

/// THE LEVEL -1 FILTER a run asks for (`--level-minus-one H`, `h` in
/// steps): a row is dropped at emission where the table proves its cell
/// cannot win by `h` (`search::level_minus_one`). A tree records it with
/// its table (`TreeL1`).
#[derive(Clone, Copy)]
pub struct MinusOne {
    pub(crate) h: u32,
}

impl MinusOne {
    /// The run's, if given.
    pub fn of(s: &Settings) -> Option<MinusOne> {
        s.level_minus_one.map(|h| MinusOne { h: s.clock().steps(h) })
    }

    /// Its table as this binary builds it under `s` (a new tree's; a tree's
    /// own is `TreeL1::read`): an error where the table cannot be built
    /// (the search records the refusal before anything else needs it).
    pub(crate) fn table(&self, s: &Settings) -> Result<&'static crate::search::level_minus_one::CostToGo> {
        crate::search::level_minus_one::table(s)
    }

    /// As a record names it: `off`, or `h H`.
    fn text(this: Option<MinusOne>) -> String {
        this.map_or("off".to_string(), |m| format!("h {}", m.h))
    }
}

/// A TREE'S LEVEL -1 FILTER: its record's `level_minus_one` line (`off`, or
/// `h H table FP`) and its table (beside the record,
/// `level_minus_one::TABLE_FILE`, its fingerprint FP). A forward extends a
/// tree under ITS filter and table, and a check of the tree applies them:
/// every frame of a tree is filtered alike, whatever binary reads it.
#[derive(Clone, Copy)]
pub(crate) struct TreeL1 {
    pub(crate) h: u32,
    pub(crate) table: &'static crate::search::level_minus_one::CostToGo,
}

impl TreeL1 {
    const KEY: &'static str = "level_minus_one";

    /// A new tree's filter: `want`'s table built under `s` and saved in the
    /// tree `dir`; the record's line written.
    fn start(want: Option<MinusOne>, dir: &std::path::Path, s: &Settings) -> Result<Option<TreeL1>> {
        let l1 = match want {
            None => None,
            Some(m) => {
                let table = m.table(s)?;
                table.save_in(dir)?;
                Some(TreeL1 { h: m.h, table })
            }
        };
        crate::storage::record::update(dir, Self::KEY, Self::text(l1.as_ref()))?;
        Ok(l1)
    }

    /// The filter the tree `dir` records and its table's fingerprint
    /// (`None`: off).
    pub(crate) fn recorded(dir: &std::path::Path) -> Result<Option<(MinusOne, u64)>> {
        recorded(dir, Self::KEY, |words| match words {
            ["h", h, "table", fp] => Some((MinusOne { h: h.parse().ok()? }, u64::from_str_radix(fp, 16).ok()?)),
            _ => None,
        })
    }

    /// The tree `dir`'s filter with the TREE's table, checked against the
    /// record's fingerprint.
    pub(crate) fn read(dir: &std::path::Path) -> Result<Option<TreeL1>> {
        Self::recorded(dir)?.map(|(m, fp)| Ok(TreeL1 { h: m.h, table: crate::search::level_minus_one::tree_table(dir, fp)? })).transpose()
    }

    /// The record line's value (`None`: off).
    pub(crate) fn text(this: Option<&TreeL1>) -> String {
        match this {
            None => MinusOne::text(None),
            Some(l) => format!("{} table {:016x}", MinusOne::text(Some(MinusOne { h: l.h })), l.table.fingerprint()),
        }
    }

    /// Does it drop every row of `shape` at `cell` at step `step` (the
    /// table proves no exit by `h`)?
    #[inline]
    pub(crate) fn drops(&self, shape: u64, cell: u32, step: u32) -> bool {
        self.table.too_late(shape, cell, step, self.h)
    }
}

/// THE OBJECTS LADDER's link: a finer forward keeps a row at frame t only if
/// its projection (`Rt2::widen_to`) is a coarse node ARC-MARKED with deadline
/// >= t. Sound: a fine state winning from t with remainder r projects to a
/// coarse node winning from t with r (coarse over-approximates, r exact).
/// The projection is keyed in the COARSE tree's key space (the marks'): a
/// code it lacks is a state the coarse tree never reached.
pub struct MarkFilter<'a, N: Arithmetic> {
    marked: &'a Visited<N>,
    coarser: crate::abstraction::Level,
    clock: crate::settings::Clock,
    /// The horizon the marks are for, in steps (the search's).
    horizon: u32,
}

impl<'a, N: Arithmetic> MarkFilter<'a, N> {
    /// The record's key: a ladder level's tree says what it was filtered for.
    pub(crate) const KEY: &'static str = "filtered_for";

    pub(crate) fn new(marked: &'a Visited<N>, coarser: crate::abstraction::Level, clock: crate::settings::Clock, horizon: u32) -> Self {
        MarkFilter { marked, coarser, clock, horizon }
    }

    /// Per lane of `rt2` (rows of step `frame`): admitted? Under the split
    /// frame only at frame boundaries: a mid-frame row's projection does not
    /// key as the coarser tree's mid-frame rows (`widen::widen_near_floors`
    /// keeps a near floor's computed `collideable` in the player's probe
    /// window there, `Rt2::widen_to` does not), so filtering it would drop
    /// marked paths. The next boundary filters its successors.
    pub(crate) fn allowed(&self, rt2: &Rt2<N>, frame: u32) -> Result<Vec<bool>> {
        if !self.clock.boundary(frame) {
            return Ok(vec![true; rt2.width]);
        }
        let (shape, keys, cells) = crate::frame::widened_keys(rt2, self.coarser, self.marked.keys())?;
        let deadline = |k: Option<(u64, u64)>, cell: u32| self.marked.deadline(shape, k?, cell);
        Ok(keys.iter().zip(&cells).map(|(&k, &c)| deadline(k, c).is_some_and(|d| u32::from(d) >= frame)).collect())
    }

    /// Its record line's value under `s`: the horizon, the run's level -1
    /// and the marks (their count and `Visited::filter_fingerprint`). A
    /// ladder level's tree is kept only for the same (`search::driver`).
    pub(crate) fn record_line(&self, s: &Settings) -> String {
        format!("steps {} level-1 {} marks {} {:016x}", self.horizon, MinusOne::text(MinusOne::of(s)), self.marked.len(), self.marked.filter_fingerprint())
    }

    /// The horizon (steps) a `record_line` value names.
    pub(crate) fn recorded_steps(value: &str) -> Option<u32> {
        value.strip_prefix("steps ")?.split_whitespace().next()?.parse().ok()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engines::reference::ReferenceEngine;
    use celeste_core::pico8_num::Pico8Num as P8;

    /// THE ORB DEADLINE AGAINST THE CART (plans/correctness.md C2), in
    /// frames, unsplit and split: from the big chest's opening to the first
    /// update a player with the orb runs is at least
    /// `ORB_MIN_FRAMES_AFTER_CHEST`. Room (5,2)'s any% witness is replayed to
    /// the frame its chest opens; from there, with no input (nothing
    /// freezes, so every draw ticks the chest's timer and the orb's rise:
    /// the shortest), to the frame the orb is collectable (`spd.y` 0: its
    /// draw takes it from then on). The witness's own collection gives the
    /// freeze: its frames to the first update that runs. A win (the exit, in
    /// the player's update) comes no sooner than the two together.
    #[test]
    fn the_orb_deadline_is_below_the_carts_chest_to_orb_time() {
        let ids = crate::compiled::ids();
        let num = |b: &Rt2<P8>, c: u32| match b.cols[c as usize].at(0) {
            AV::Num(n) => n,
            other => panic!("not a number: {other:?}"),
        };
        let global = |b: &Rt2<P8>, name: &str| num(b, b.shape.globals()[celeste_names::global(name) as usize]);
        let chest_state = |b: &Rt2<P8>| b.objects_of_type(ids.g_big_chest).first().map(|&o| num(b, b.obj_field_cell(o, ids.f_state).expect("a state")));
        let orb_still = |b: &Rt2<P8>| {
            b.objects_of_type(celeste_names::global("orb")).iter().any(|&o| {
                let AV::Ptr(spd) = b.cols[b.obj_field_cell(o, ids.f_spd).expect("spd") as usize].at(0) else { panic!("the orb's spd is no table") };
                num(b, b.obj_field_cell(spd, ids.f_y).expect("spd.y")) == P8::from_i16(0)
            })
        };
        let inputs = crate::concrete::read_inputs("tas/room_5_2_exit_frame_150.txt").expect("the witness");
        for split_frame in [false, true] {
            let s = Settings { room: (5, 2), split_frame, ..Default::default() };
            let mut eng = ReferenceEngine::<P8>::new(&s).expect("ref engine");
            let mut run = vec![eng.initial().expect("the start")];
            let mut frame = |b: &Rt2<P8>, input: u8| {
                let mut leaves = eng.frame(b, input).expect("a frame");
                assert_eq!(leaves.len(), 1, "one leaf");
                leaves.remove(0)
            };
            for &b in &inputs {
                run.push(frame(run.last().expect("a frame"), b));
            }
            // The first frame from `from` on.
            let first = |from: usize, is: &dyn Fn(&Rt2<P8>) -> bool| from + run[from..].iter().position(is).expect("a frame of the witness");
            let opened = first(0, &|b| chest_state(b) == Some(P8::from_i16(1)));
            let taken = first(opened, &|b| global(b, "max_djump") == P8::from_i16(2));
            // The last frame the collection's freeze holds, and the update after.
            let frozen = first(taken, &|b| global(b, "freeze") == P8::from_i16(0)) + 1 - taken;
            let exit = first(taken, &|b| crate::frame::exits_of(b, &s).expect("exits")[0]);
            let (mut st, mut still) = (run[opened].clone_block(), 0);
            while !orb_still(&st) {
                st = frame(&st, 0);
                still += 1;
                assert!(still < 200, "no orb comes to rest");
            }
            // The orb appears in the chest's 61st draw after its opening and
            // rests in its own 8th draw, the first in that same frame (68);
            // then 10 frozen frames and the update after them (11).
            assert_eq!((still, frozen), (68, 11), "split {split_frame}");
            assert!(exit - opened >= still + frozen, "split {split_frame}: the witness exits {} frames after the opening", exit - opened);
            assert!(ORB_MIN_FRAMES_AFTER_CHEST as usize <= still + frozen, "the deadline is UNSOUND");
        }
    }

    /// THE ORB CUT COUNTS FRAMES (plans/correctness.md C2): a closed chest
    /// after step k opens at the earliest in frame `frame_of(k + 1)`, so at
    /// horizon f100 the last closed state expanded is f29's unsplit (opening
    /// in f30, 30 + 70 = 100); split, its frame boundary (step 58) and the
    /// mid-frame step 59 inside f30 (still opening in f30), not step 60.
    #[test]
    fn the_orb_cut_counts_frames_under_the_split_frame() {
        let closed = ReferenceEngine::<P8>::new(&Settings { room: (5, 2), ..Default::default() }).expect("ref engine").initial().expect("the start");
        let skip = |step: u32, h: u32, per_frame: u32| orb_deadline_skip(&closed, step, h, crate::settings::Clock { per_frame })[0];
        assert!(!skip(29, 100, 1) && skip(30, 100, 1));
        assert!(!skip(58, 200, 2) && !skip(59, 200, 2) && skip(60, 200, 2));
    }

    /// A forward's prunes follow from its settings and its tree's record, and
    /// each prunes what it says: no other check would miss one left out.
    #[test]
    fn the_prunes_follow_from_the_settings_and_the_record() {
        let orb = Recorded { minus_one: None, orb: Some(OrbCut { h: 100 }) };
        let names = |p: &Prunes<P8>| p.each.iter().map(|p| p.name()).collect::<Vec<_>>();
        assert_eq!(names(&Prunes::of(&Settings::default(), Recorded::default(), None)), ["the exit cut"]);
        let rect = Settings { room: (5, 2), win_at: Some((9, 9, 101, 101)), ..Default::default() };
        let hundred = Settings { room: (5, 2), category: crate::settings::Category::Hundred, ..Default::default() };
        let start = ReferenceEngine::<P8>::new(&rect).expect("ref engine").initial().expect("the start");
        for (s, step, want) in [
            (&rect, 30, [("the exit cut", false), ("the out-of-room cut", false), ("the orb cut", true)]),
            (&hundred, 29, [("the exit cut", false), ("the lost-berry cut", true), ("the orb cut", false)]),
        ] {
            let p = Prunes::<P8>::of(s, orb, None);
            let got: Vec<(&str, bool)> = p.each.iter().map(|q| (q.name(), q.prunes(&start, step, s).expect("a verdict")[0])).collect();
            assert_eq!(got, want);
            assert_eq!(p.each[2].horizon(), Some(100));
        }
        let cuts = Prunes::<P8>::of(&rect, orb, None);
        assert_eq!((cuts.not_expanded(&start, 30).expect("cuts"), cuts.not_expanded(&start, 29).expect("cuts")), (vec![true], vec![false]));
    }

    /// A tree's level -1 line: one no forward of this binary writes is an
    /// error, as is a filtered tree without its table; none of it is "off".
    #[test]
    fn a_trees_level_minus_one_line_is_read_or_refused() {
        let dir = crate::testutil::TestDir::new("tree-filter");
        let set = |v: &str| crate::storage::record::update(&dir, TreeL1::KEY, v.to_string()).expect("write");
        assert!(TreeL1::recorded(&dir).is_err(), "no line: unknown");
        set("off");
        assert!(TreeL1::read(&dir).expect("off").is_none());
        set("h 186 table 0123456789abcdef");
        let (m, fp) = TreeL1::recorded(&dir).expect("a line").expect("on");
        assert_eq!((m.h, fp), (186, 0x0123_4567_89ab_cdef));
        assert!(TreeL1::read(&dir).is_err(), "a filtered tree without its table");
        for garbled in ["116", "h 3 speed", "h 186 speed 5 table 0123456789abcdef"] {
            set(garbled);
            assert!(TreeL1::recorded(&dir).is_err(), "{garbled}");
        }
    }
}
