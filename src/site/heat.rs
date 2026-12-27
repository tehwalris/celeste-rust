//! WHAT A SEARCH TRIED, per game frame and pixel of the room, from its trees: no
//! engine built. A STATE is a level's: its player's pixel and its key. At a
//! frame `f` it is
//!
//! - REACHED: by level 0's forward, first at `f`;
//! - ABSTRACT: on a path of `f` frames from the start, and on to the exit by
//!   the record's frame, over level 0's recorded edges, each taken by any
//!   remainder;
//! - EXACT: the same with the remainder carried along, per level: `R_f` of
//!   `search::reach::inside_w` is not empty.
//!
//! A won state is the room's where the win is a place in it (`in_room`: the
//! summit's flag), and left out where it is in the next room.

use anyhow::{Context, Result};
use celeste_engine::exact::{Code, FieldDict, Key, ShapeKeys};
use celeste_engine::runtime2::AV;
use celeste_engine::widening::{Kind, Level, Target};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet};
use std::io::Write;
use std::path::Path;

use crate::search::arcs::{Act, Circle, RegionRef, Seg, Transfer};
use crate::search::backward::{backward, Seeds, Winning};
use crate::search::inspect::cell_names;
use crate::search::reach::inside_w;
use crate::search::rem::{start_point, Pair, Rem};
use crate::search::result::SearchResult;
use crate::settings::Clock;
use crate::storage::cells::{cell, cell_xy, NO_CELL_SLOT, SLOTS};
use crate::storage::layer::{bits, last_frame, RegionIndex, Tree};
use crate::storage::Sk;

/// The screen's side, pixels; a player is at its sprite's middle.
const SIDE: usize = 128;
const MIDDLE: i32 = 4;

/// A room's `heat.json`. Frames count from the room's load, as the replay's.
#[derive(Serialize)]
pub(super) struct Heat {
    /// `super::map`.
    map: String,
    /// The frame the record run leaves the room on (at the summit: touches the flag).
    pub(super) frames: u32,
    /// The search's wall time, seconds.
    seconds: f64,
    /// Whether level -1 filtered its forwards (`plans/level-minus-one.md`).
    level_minus_one: bool,
    /// The edges level 0's forward recorded.
    edges: u64,
    /// Per frame the states reached; abstract; of these, with a remainder
    /// (any) that still wins at level 0.
    reached: Vec<u64>,
    abstractly: Vec<u64>,
    some: Vec<u64>,
    levels: Vec<LevelHeat>,
    /// Per frame, over the last level's exact states, the least and the
    /// largest share of the pixel (its remainders) that wins from there.
    share: Vec<Option<(f64, f64)>>,
    /// The fields that tell level 0's states of one pixel apart, with how many
    /// values each takes, the most first.
    fields: Vec<(String, usize)>,
    /// The over-approximations of level 0 (`widening::Entry::name`) that this
    /// room has anything for.
    merged: Vec<&'static str>,
}

#[derive(Serialize)]
struct LevelHeat {
    spec: String,
    /// The states its forward reached.
    states: u64,
    /// The first frame its forward leaves the room on, and its bound.
    first: Option<u32>,
    bound: Option<u32>,
    /// Per frame its exact states.
    exact: Vec<u64>,
}

/// A room's `states.json`: the last level's exact states, one by one.
#[derive(Serialize)]
pub(super) struct States {
    map: String,
    /// Per frame `[pixel, how many, PLAYER..., the largest share of the pixel
    /// that wins]`, those alike in all these together.
    frames: Vec<Vec<(usize, u32, [f64; PLAYER.len()], f64)>>,
}

/// What a search tried, as its files.
pub(super) struct Tried {
    pub(super) heat: Heat,
    /// The counts (`Grid::packed`, gzipped): of the states reached, the abstract
    /// ones, each level's exact ones.
    pub(super) field: Vec<u8>,
    /// What those reached are (`probe`, gzipped).
    pub(super) probe: Vec<u8>,
    pub(super) states: States,
}

/// The player's fields a state is told by.
const PLAYER: [&str; 5] = ["spd.x", "spd.y", "djump", "dash_time", "grace"];
const DJUMP: usize = 2;

/// The pixel of a cell (`SIDE * SIDE`: off the screen).
fn pixel(cell: u32) -> usize {
    let on = |v: i32| usize::try_from(v + MIDDLE).ok().filter(|&v| v < SIDE);
    cell_xy(cell).and_then(|(x, y)| Some(on(y)? * SIDE + on(x)?)).unwrap_or(SIDE * SIDE)
}

/// A number per frame and pixel (and off the screen).
struct Grid(Vec<u32>);

impl Grid {
    const FRAME: usize = SIDE * SIDE + 1;

    fn new(frames: usize) -> Self {
        Grid(vec![0; (frames + 1) * Self::FRAME])
    }

    fn at(&mut self, f: usize, p: usize) -> &mut u32 {
        &mut self.0[f * Self::FRAME + p]
    }

    /// Per frame, all pixels' sum.
    fn totals(&self) -> Vec<u64> {
        self.0.chunks(Self::FRAME).map(|f| f.iter().map(|&n| u64::from(n)).sum()).collect()
    }

    /// Pixel by pixel and frame by frame the number, seven bits a byte, the
    /// low ones first, 128 more on all but its last.
    fn packed(&self, out: &mut Vec<u8>) {
        for p in 0..SIDE * SIDE {
            for f in self.0.chunks(Self::FRAME) {
                crate::storage::codec::put_varint(out, u64::from(f[p]));
            }
        }
    }
}

fn gzip(raw: &[u8]) -> Result<Vec<u8>> {
    let mut gz = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::best());
    gz.write_all(raw)?;
    Ok(gz.finish()?)
}

/// About `v`: exactly below 16, its first four binary digits from there on.
fn about(v: u32) -> u8 {
    let e = v.max(8).ilog2() - 3;
    // (Rounded up to the next power of two, it is the next one's first.)
    ((e << 3) + ((v as u64 + (1 << e >> 1)) >> e) as u32) as u8
}

/// What the states reached so far are, pixel by pixel and frame by frame, as
/// the difference from the frame before's: how many sixteenths of them have a
/// dash left; then, `about` how many speeds they have.
fn probe([new, dash, speeds]: &[Grid; 3]) -> Vec<u8> {
    let mut out = [Vec::new(), Vec::new()];
    for p in 0..SIDE * SIDE {
        let (mut sum, mut last) = ([0u32; 3], [0u8; 2]);
        for f in 0..new.0.len() / Grid::FRAME {
            [new, dash, speeds].iter().zip(&mut sum).for_each(|(g, n)| *n += g.0[f * Grid::FRAME + p]);
            let now = [((16 * sum[1] as u64 + sum[0] as u64 / 2) / sum[0].max(1) as u64) as u8, about(sum[2])];
            (0..2).for_each(|k| out[k].push(now[k].wrapping_sub(last[k])));
            last = now;
        }
    }
    out.concat()
}

/// A number field's value in a key (0: no number).
fn number<N: Rem>(f: &FieldDict<N>, k: Key) -> f64 {
    match f.code(f.index_in(k)).value() {
        AV::Num(n) => n.to_f64(),
        _ => 0.,
    }
}

/// What a tree's keys say.
struct Keys<'a, N: Rem> {
    /// Per shape (by index) where its keys hold the player's `PLAYER`.
    player: Vec<[Option<&'a FieldDict<N>>; PLAYER.len()]>,
    /// The fields by name (of the objects of a type together), and the values
    /// each takes; the types.
    fields: BTreeMap<String, BTreeSet<Vec<Code<N>>>>,
    types: BTreeSet<String>,
}

impl<'a, N: Rem> Keys<'a, N> {
    fn of(tree: &'a Tree<N>, room: (i16, i16)) -> Result<Self> {
        // Per shape a state in the room, for its cells' names.
        let mut one: FxHashMap<u32, (u32, Sk)> = FxHashMap::default();
        for (f, file) in tree.frames.iter().enumerate().filter_map(|(f, x)| Some((f as u32, x.as_ref()?))) {
            for (i, r) in file.header.regions.iter().enumerate().filter(|(_, r)| r.wins < r.states) {
                if let std::collections::hash_map::Entry::Vacant(v) = one.entry(r.region / SLOTS) {
                    let e = file.region(i)?;
                    v.insert((f, Sk { region: r.region, key: e.keys[0], local: e.masks[0].trailing_zeros() as u8 }));
                }
            }
        }
        let mut keys = Keys { player: Vec::new(), fields: BTreeMap::new(), types: BTreeSet::new() };
        for (i, &hash) in tree.shapes.iter().enumerate() {
            let mut player = [None; PLAYER.len()];
            if let Some(&(f, s)) = one.get(&(i as u32)) {
                let names = cell_names(&tree.row(f, s, room)?);
                let plays = names.values().any(|n| n.starts_with("player["));
                let shape: &ShapeKeys<N> = tree.space.shape(hash).context("a shape of the tree's")?;
                for (c, cells, dict) in shape.fields() {
                    let Some(name) = names.get(&(c as usize)) else { continue };
                    let (ty, field) = name.split_once("].").map_or((None, &name[..]), |(o, f)| (o.split_once('[').map(|o| o.0), f));
                    keys.types.extend(ty.map(str::to_string));
                    if let Some(k) = PLAYER.iter().position(|p| *p == field).filter(|_| ty.is_none_or(|t| t == "player")) {
                        player[k] = Some(dict);
                    }
                    let name = match ty {
                        _ if cells.len() > 1 => "platforms".to_string(),
                        None | Some("player") => field.to_string(),
                        Some(ty) => format!("{ty}.{field}"),
                    };
                    let values: Vec<Vec<Code<N>>> = (0..dict.len() as u32).map(|k| dict.row(k).to_vec()).filter(|v| !matches!(v[0].value(), AV::Ptr(_))).collect();
                    // (What one shape's states all have alike tells none of them apart.)
                    if values.len() > 1 && plays && !name.starts_with("room.") {
                        keys.fields.entry(name).or_default().extend(values);
                    }
                }
            }
            keys.player.push(player);
        }
        Ok(keys)
    }

    fn player(&self, s: Sk) -> [f64; PLAYER.len()] {
        self.player[s.shape() as usize].map(|f| f.map_or(0., |f| number(f, s.key)))
    }
}

/// The region blocks of a tree's whole frames, by step and place in its file,
/// but those without a player.
fn blocks<N: Rem>(tree: &Tree<N>, clock: Clock) -> impl Iterator<Item = (usize, usize, &RegionIndex)> {
    let files = tree.frames.iter().enumerate().filter(move |(f, _)| clock.boundary(*f as u32)).filter_map(|(f, x)| Some((f, x.as_ref()?)));
    files.flat_map(|(f, x)| x.header.regions.iter().enumerate().map(move |(i, r)| (f, i, r))).filter(|(_, _, r)| r.region % SLOTS != NO_CELL_SLOT)
}

/// The states of `tree` by the frame it first reached them, the won ones left
/// out but `in_room`; of them those with a dash left; and the speeds no state
/// of the pixel had before.
fn reached<N: Rem>(tree: &Tree<N>, keys: &Keys<N>, clock: Clock, frames: usize, in_room: bool, threads: usize) -> Result<[Grid; 3]> {
    // The regions of one place, whatever their shape, frame by frame.
    let mut places: BTreeMap<u32, (u64, Vec<(usize, usize)>)> = Default::default();
    for (f, i, r) in blocks(tree, clock) {
        let e = places.entry(r.region % SLOTS).or_default();
        e.0 += u64::from(r.states);
        e.1.push((f, i));
    }
    let mut places: Vec<_> = places.into_iter().collect();
    let parts = crate::par::Pool::new(threads).map_mut(&mut places, |p| p.1 .0, |_, (slot, (_, blocks))| {
        let mut out: Vec<(usize, usize, [u32; 3])> = Vec::new();
        let mut known: Vec<FxHashSet<(u64, u64)>> = vec![Default::default(); 64];
        for &(step, i) in blocks.iter() {
            let file = tree.frames[step].as_ref().expect("a frame with a region block");
            let (mut e, shape) = (file.region(i)?, file.header.regions[i].region / SLOTS);
            file.release_region(i)?;
            if !in_room {
                e.wins.iter().for_each(|&(k, won)| e.masks[k as usize] &= !won);
            }
            let fields = &keys.player[shape as usize];
            let mut at = [[0u32; 3]; 64];
            for (&key, &mask) in e.keys.iter().zip(&e.masks) {
                let value = |k: usize| fields[k].map_or(0., |f| number(f, key));
                let (speed, dash) = ((value(0).to_bits(), value(1).to_bits()), value(DJUMP) > 0.);
                for l in bits(mask).map(|l| l as usize) {
                    at[l][0] += 1;
                    at[l][1] += u32::from(dash);
                    at[l][2] += u32::from(known[l].insert(speed));
                }
            }
            out.extend((0..64).filter(|&l| at[l][0] > 0).map(|l| (clock.frame_of(step as u32) as usize, pixel(cell(*slot, l as u32)), at[l])));
        }
        Ok(out)
    })?;
    let mut grids = [(); 3].map(|()| Grid::new(frames));
    for (f, p, n) in parts.into_iter().flatten() {
        grids.iter_mut().zip(n).for_each(|(g, n)| *g.at(f, p) += n);
    }
    Ok(grids)
}

/// The backward over a tree's edges, each taken as `pairs` say.
fn winning<N: Rem>(seeds: &Seeds<N>, pairs: &[Pair<N>], steps: u32, threads: usize, scratch: &Path) -> Result<Winning<N::C>> {
    let w = backward(&seeds.store, pairs, &seeds.wins, steps, threads, Some(scratch))?;
    if scratch.exists() {
        // (Its files are mapped and unlinked.)
        std::fs::remove_dir_all(scratch)?;
    }
    Ok(w)
}

/// A state's remainders are kept one by one (from the start's one point they
/// are points) up to this many: at the last level, at those before it.
const SEGS: [usize; 2] = [1 << 14, 1 << 8];

/// `each(frame, node, state)` of `w` (`pairs`' winning sets) reached inside it
/// from the start on a whole frame, the won ones left out but `in_room`.
#[allow(clippy::too_many_arguments)]
fn inside<N: Rem>(seeds: &Seeds<N>, pairs: &[Pair<N>], w: &Winning<N::C>, clock: Clock, steps: u32, segs: usize, in_room: bool, threads: usize, mut each: impl FnMut(usize, u32, Sk)) -> Result<()> {
    let (wins, ids): (_, Vec<Sk>) = (seeds.win_ids(), w.nodes_from(0, w.len()).map(|n| n.id).collect());
    inside_w(&seeds.store, pairs, w, wins.clone(), w.index(seeds.start), start_point::<N>(), steps, segs, threads, |t, n| {
        let id = ids[n as usize];
        if clock.boundary(t) && (in_room || wins.binary_search(&id).is_err()) {
            each(clock.frame_of(t) as usize, n, id);
        }
    })?;
    Ok(())
}

/// The share of the pixel that `w` is.
fn share<C: Circle>(w: RegionRef<C>) -> f64 {
    let long = |s: Seg<C::P>| (C::wide(s.hi) - C::wide(s.lo)) as f64 / C::wide(C::SIZE) as f64;
    w.slabs().map(|(y, xs)| long(y) * xs.map(long).sum::<f64>()).sum()
}

/// Three digits of it.
fn short(v: f64) -> f64 {
    format!("{v:.2e}").parse().expect("a number")
}

/// What the search in `dir` tried, its horizon its optimum; `in_room`: its win
/// is a place in the room (the summit's flag), its won states the room's.
pub(super) fn heat(dir: &Path, res: &SearchResult, in_room: bool, threads: usize) -> Result<Tried> {
    anyhow::ensure!(res.optimal == Some(res.horizon), "{}: searched to frame {}, its optimum {:?}: what is on pace is the record's only where they are one (search again with --frames OPTIMUM --ceiling)", dir.display(), res.horizon, res.optimal);
    let arith = crate::settings::recorded_arith(&dir.join(&res.levels.first().context("a level")?.dir))?;
    crate::with_arith!(arith, N => of::<N>(dir, res, in_room, threads))
}

fn of<N: Rem>(dir: &Path, res: &SearchResult, in_room: bool, threads: usize) -> Result<Tried> {
    let clock = Clock { per_frame: res.steps_per_frame };
    let (steps, frames) = (clock.steps(res.horizon), res.horizon as usize);
    let mut heat = Heat {
        map: super::map(),
        frames: res.horizon,
        seconds: short(res.wall_s),
        level_minus_one: false,
        edges: 0,
        reached: Vec::new(),
        abstractly: Vec::new(),
        some: vec![0; frames + 1],
        levels: Vec::new(),
        share: vec![None; frames + 1],
        fields: Vec::new(),
        merged: Vec::new(),
    };
    let mut states: Vec<BTreeMap<(usize, [i64; PLAYER.len()]), (u32, f64)>> = vec![Default::default(); frames + 1];
    let mut grids = Vec::new();
    let mut told = Vec::new();
    for (i, level) in res.levels.iter().enumerate() {
        let (tree_dir, last) = (dir.join(&level.dir), i + 1 == res.levels.len());
        let scratch = tree_dir.join("heat-scratch");
        // (A tree grown for a later horizon goes on past this search's.)
        let end = last_frame(&tree_dir).with_context(|| format!("{}: no frames", tree_dir.display()))?;
        let tree = Tree::<N>::open(&tree_dir, end.min(steps))?;
        let keys = Keys::of(&tree, res.room)?;
        let seeds = Seeds::<N>::load(&tree_dir, steps)?;
        let w = winning(&seeds, seeds.store.pairs(), steps, threads, &scratch)?;
        if i == 0 {
            let all = reached(&tree, &keys, clock, frames, in_room, threads)?;
            told = probe(&all);
            let [new, ..] = all;
            heat.reached = new.totals();
            let spec = Level::parse(&level.spec).map_err(anyhow::Error::msg)?;
            let there = |t: Target| match t {
                Target::Objects(g) => keys.types.contains(celeste_names::GLOBAL_NAMES[g as usize]),
                Target::Globals => true,
            };
            heat.merged = spec.entries().filter(|e| e.kind == Kind::Over && there(e.target)).map(|e| e.name).collect();
            heat.fields = keys.fields.iter().map(|(n, v)| (n.clone(), v.len())).collect();
            heat.fields.sort_by_key(|f| std::cmp::Reverse(f.1));
            heat.edges = seeds.store.edges;
            heat.level_minus_one = crate::storage::record::Record::of(&tree_dir)?.get("level_minus_one").is_some_and(|v| v != "off");
            // Each edge taken by every remainder: every set is the whole circle
            // or empty, and a constant pulls the whole to the whole.
            let any = Transfer { guard: Seg { lo: Default::default(), hi: N::C::SIZE }, act: Act::Const(Default::default()) };
            let any = vec![(any, any); seeds.pairs.len()];
            let rough = winning(&seeds, &any, steps, threads, &scratch)?;
            // Per node of it the last step the exact sets hold it (both by state).
            let mut exact = w.nodes_from(0, w.len()).peekable();
            let until: Vec<Option<u32>> = rough.nodes_from(0, rough.len()).map(|n| exact.next_if(|x| x.id == n.id).map(|x| x.last())).collect();
            anyhow::ensure!(exact.next().is_none(), "a state wins with a remainder, and with none");
            let mut grid = Grid::new(frames);
            inside(&seeds, &any, &rough, clock, steps, 1, in_room, threads, |f, n, id| {
                *grid.at(f, pixel(id.cell())) += 1;
                heat.some[f] += u64::from(until[n as usize].is_some_and(|t| clock.steps(f as u32) <= t));
            })?;
            heat.abstractly = grid.totals();
            grids.extend([new, grid]);
        }
        let mut grid = Grid::new(frames);
        inside(&seeds, seeds.store.pairs(), &w, clock, steps, SEGS[usize::from(!last)], in_room, threads, |f, n, id| {
            *grid.at(f, pixel(id.cell())) += 1;
            if last {
                let share = w.at(clock.steps(f as u32), n).map_or(0., share);
                let (lo, hi) = heat.share[f].unwrap_or((1., 0.));
                heat.share[f] = Some((lo.min(short(share)), hi.max(short(share))));
                let e = states[f].entry((pixel(id.cell()), keys.player(id).map(|v| (v * 65536.) as i64))).or_default();
                *e = (e.0 + 1, e.1.max(share));
            }
        })?;
        let states = blocks(&tree, clock).map(|(_, _, r)| u64::from(if in_room { r.states } else { r.states - r.wins })).sum();
        heat.levels.push(LevelHeat { spec: level.spec.clone(), states, first: level.first_win.map(|s| clock.frame_of(s)), bound: level.arc_bound, exact: grid.totals() });
        grids.push(grid);
    }
    let states = states.into_iter().map(|f| f.into_iter().map(|((p, player), (n, s))| (p, n, player.map(|v| (v as f64 / 6.5536).round() / 1e4), short(s))).collect()).collect();
    let mut counts = Vec::new();
    grids.iter().for_each(|g| g.packed(&mut counts));
    Ok(Tried { heat, field: gzip(&counts)?, probe: gzip(&told)?, states: States { map: super::map(), frames: states } })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `about` is exact below 16 and within a sixteenth above, and the page's
    /// reading of it (`ui/v2/field.ts`) undoes it.
    #[test]
    fn about_is_near() {
        let read = |c: u8| if c < 16 { u32::from(c) } else { u32::from(c & 7 | 8) << ((c >> 3) - 1) };
        for v in (0..5000).chain([65_535, 65_536, 509_027, 1 << 30]) {
            let got = read(about(v));
            assert!(got.abs_diff(v) * 16 <= v && (v >= 16 || got == v), "{v} read as {got}");
        }
    }

    /// Room (1,0) at the arc gate's synthetic win, to its optimum: each layer
    /// is inside the one before, and the search's own run inside all.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s kernels and a search, ~20 CPU-s"]
    fn every_layer_holds_the_run() {
        use crate::search::driver::{run, SearchSpec};
        let dir = crate::testutil::TestDir::new("site-heat");
        let s = crate::settings::Settings { win_at: Some((9, 9, 101, 101)), ..Default::default() };
        let res = run(&SearchSpec { settings: &s, level: "r0sx", horizon: 33, ceiling: true, dir: &dir, bound_only: false, prefer: None, dual: None }).expect("the search");
        let t = heat(&dir, &res, true, 2).expect("what it tried");
        let mut raw = Vec::new();
        std::io::Read::read_to_end(&mut flate2::read::GzDecoder::new(&t.field[..]), &mut raw).expect("gzip");
        let mut pos = 0;
        let counts: Vec<u64> = std::iter::from_fn(|| (pos < raw.len()).then(|| crate::storage::codec::get_varint(&raw, &mut pos))).collect();
        let at = |layer: usize, p: usize, f: usize| counts[(layer * SIDE * SIDE + p) * 34 + f];
        assert_eq!(counts.len(), 3 * SIDE * SIDE * 34);
        let (h, path) = (&t.heat, res.witness_path.expect("a witness"));
        let mut sum = 0;
        // (Through the win's frame: the win is a place in the room, as the summit's flag.)
        for f in 0..=33 {
            sum += h.reached[f];
            let exact = h.levels[0].exact[f];
            assert!(exact >= 1 && exact <= h.some[f] && h.some[f] <= h.abstractly[f] && h.abstractly[f] <= sum, "frame {f}");
            let p = pixel(path[f]);
            // (It starts below the screen.)
            assert!(p == SIDE * SIDE || (0..=f).any(|g| at(0, p, g) > 0) && at(1, p, f) >= at(2, p, f) && at(2, p, f) >= 1, "frame {f}: the run's pixel");
            let told: u32 = t.states.frames[f].iter().map(|s| s.1).sum();
            assert_eq!(u64::from(told), exact, "frame {f}: the states one by one");
        }
        assert_eq!(h.reached.iter().sum::<u64>(), h.levels[0].states);
    }
}
