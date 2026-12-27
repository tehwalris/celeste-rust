//! THE SITE'S RUNS, SMALL (`ui/v2/code.ts` reads them): the draw calls a real
//! PICO-8 made and the other runs as fast, re-encoded losslessly. Nothing of
//! the game is in it, only what the recordings themselves repeat.
//!
//! The site's range coder (`coder`) under two models, each written once for
//! both directions (`Bits`; decoding, a value to code is `None`), and each
//! encoding checked by decoding it:
//!
//! - `frames`: a run's frames, each as edits of the one drawn before: per
//!   call whether it stays, moves (by how much) or goes, and the new calls
//!   between them.
//! - `routes`: a room's runs as paths through what they pass through (per
//!   frame the player, the scene, the input), sorted: each the one before up
//!   to where it parts from it, then frame by frame the way earlier runs went
//!   on from the two frames before, else from the one before, else to another
//!   place a run is at on that frame, else to a new one, told by how it moved.
//!
//! The JSON files hold the bytes as base64. The staging data's 49 rooms
//! (2026-12-27): our runs' draw calls 1,020 KB of text, 32.7 KB here; the
//! other runs, 9,910 of 1.04M frames, 11.7 MB of JSON, 90.1 KB here (their
//! scenes 9.6). What else was tried: plans/lessons.md "The site".

use anyhow::{ensure, Context, Result};
use rustc_hash::FxHashMap;

use super::coder::{Bits, Decoder, Encoder, Prob};

/// How fast the probabilities settle (`coder::Prob`).
const LIMIT: u16 = 30;

/// A number's probabilities: whether it is 0 and its sign (signed ones), the
/// count of its binary digits less one (in unary), and the digits after the
/// first by that count and their place (from 16 digits on, each even odds).
struct Int {
    zero: Prob,
    sign: Prob,
    len: [Prob; 32],
    digits: [Prob; 120],
}

/// A model's probabilities, by context (`key`).
#[derive(Default)]
struct Model {
    bits: FxHashMap<u32, Prob>,
    ints: FxHashMap<u32, Box<Int>>,
}

/// A context: `tag` (1-15) and its parts (each below 16), as base-16 digits:
/// distinct for distinct lists.
fn key(tag: u32, parts: &[u32]) -> u32 {
    parts.iter().fold(tag, |k, &p| {
        assert!(p < 16 && tag < 16 && parts.len() < 7, "a context's part {p}");
        k * 16 + p
    })
}

impl Model {
    fn bit(&mut self, c: &mut impl Bits, key: u32, bit: Option<bool>) -> bool {
        c.bit(self.bits.entry(key).or_insert(Prob::NEW), LIMIT, bit.unwrap_or_default())
    }

    fn int(&mut self, key: u32) -> &mut Int {
        self.ints.entry(key).or_insert_with(|| Box::new(Int { zero: Prob::NEW, sign: Prob::NEW, len: [Prob::NEW; 32], digits: [Prob::NEW; 120] }))
    }

    /// `v`, below 2^30.
    fn uint(&mut self, c: &mut impl Bits, key: u32, v: Option<u32>) -> Result<u32> {
        ensure!(v.is_none_or(|v| v < 1 << 30), "{v:?}: too large a number to code");
        let int = self.int(key);
        let x = v.map(|v| v + 1);
        let len = x.map(|x| 31 - x.leading_zeros());
        let mut n = 0;
        while c.bit(&mut int.len[n as usize], LIMIT, len.is_some_and(|l| n < l)) {
            n += 1;
            ensure!(n < 31, "a number of {n} digits: not this model's code");
        }
        let mut got = 1u32;
        for i in (0..n).rev() {
            let (mut even, at) = (Prob::NEW, n * (n - 1) / 2 + i);
            let p = if n < 16 { &mut int.digits[at as usize] } else { &mut even };
            got = got << 1 | u32::from(c.bit(p, LIMIT, x.is_some_and(|x| x >> i & 1 == 1)));
        }
        Ok(got - 1)
    }

    fn sint(&mut self, c: &mut impl Bits, key: u32, v: Option<i32>) -> Result<i32> {
        let int = self.int(key);
        if !c.bit(&mut int.zero, LIMIT, v.is_some_and(|v| v != 0)) {
            return Ok(0);
        }
        let negative = c.bit(&mut int.sign, LIMIT, v.is_some_and(|v| v < 0));
        let size = self.uint(c, key, v.map(|v| v.unsigned_abs() - 1))? as i32 + 1;
        Ok(if negative { -size } else { size })
    }
}

// ---------------------------------------------------------------- frames

/// A draw call (`draws::call`): its kind (`OPS`) and its numbers; a sprite's
/// four, its flip 0 where the call has none.
#[derive(Clone, Debug, PartialEq)]
struct Call {
    op: u32,
    v: Vec<i32>,
}

const OPS: &[u8; 9] = b"rms<>pclt";
/// Each kind's count of numbers (`t`, text: as many as it has).
const ARITY: [Option<usize>; 9] = [Some(5), Some(1), Some(4), Some(0), Some(0), Some(2), Some(4), Some(5), None];
const SPRITE: u32 = 2;
const ENTER: u32 = 3;
const LEAVE: u32 = 4;
const CIRCLE: u32 = 6;
/// The end of a frame, as a kind.
const END: u32 = 15;

fn parse(c: &str) -> Result<Call> {
    let op = OPS.iter().position(|&o| c.as_bytes().first() == Some(&o)).with_context(|| format!("a draw call {c:?}"))? as u32;
    let mut v = if c.len() > 1 { c[1..].split(',').map(|n| n.parse().with_context(|| format!("a draw call {c:?}"))).collect::<Result<Vec<i32>>>()? } else { Vec::new() };
    if op == SPRITE && v.len() == 3 {
        v.push(0);
    }
    let call = Call { op, v };
    ensure!(ARITY[op as usize].is_none_or(|n| n == call.v.len()) && print(&call) == c, "a draw call {c:?} that would not come back the same");
    Ok(call)
}

fn print(c: &Call) -> String {
    let n = if c.op == SPRITE && c.v[3] == 0 { 3 } else { c.v.len() };
    let nums: Vec<String> = c.v[..n].iter().map(i32::to_string).collect();
    format!("{}{}", OPS[c.op as usize] as char, nums.join(","))
}

/// The tags of the frames model's contexts.
const COUNT: u32 = 1;
const FROZEN: u32 = 2;
const INSERT: u32 = 3;
const CHANGED: u32 = 4;
const GONE: u32 = 5;
const MOVE: u32 = 6;
const KIND: u32 = 7;
const LENGTH: u32 = 8;
const NEW: u32 = 9;

/// How a call of the frame before came to be.
#[derive(Clone)]
enum How {
    Kept,
    /// By these changes to its numbers.
    Moved(Vec<i32>),
    New,
}

impl How {
    fn index(&self) -> u32 {
        match self {
            How::Kept => 0,
            How::Moved(_) => 1,
            How::New => 2,
        }
    }
}

/// 0, more than 0, less.
fn sign(v: i32) -> u32 {
    match v.signum() {
        0 => 0,
        1 => 1,
        _ => 2,
    }
}

/// Where the calls of the frame before went (`align`): per call the one it
/// became (none: gone), and the new calls before each (and at the end).
struct Plan {
    became: Vec<Option<Call>>,
    before: Vec<Vec<Call>>,
}

/// The cheapest edits from `last` to `next`, roughly in bits: a call kept is
/// free, one moved costs its changed numbers (large changes more), one gone
/// or new its own.
fn align(last: &[Call], next: &[Call]) -> Plan {
    let (n, m) = (next.len(), last.len());
    let moved = |a: &Call, b: &Call| -> Option<u32> {
        (a.op == b.op && a.v.len() == b.v.len()).then(|| if a == b { 0 } else { 2 + a.v.iter().zip(&b.v).filter(|(x, y)| x != y).map(|(x, y)| if x.abs_diff(*y) > 8 { 6 } else { 2 }).sum::<u32>() })
    };
    let new = |c: &Call| 6 + 4 * (1 + c.v.len() as u32);
    // cost[i][j]: the first i calls of `next` from the first j of `last`; how: 1 moved, 2 gone, 3 new.
    let mut cost = vec![vec![u32::MAX; m + 1]; n + 1];
    let mut how = vec![vec![0u8; m + 1]; n + 1];
    cost[0][0] = 0;
    for i in 0..=n {
        for j in 0..=m {
            let mut best = (cost[i][j], how[i][j]);
            let mut offer = |c: u32, h: u8| {
                if c < best.0 {
                    best = (c, h);
                }
            };
            if i > 0 && j > 0 {
                if let Some(c) = moved(&last[j - 1], &next[i - 1]) {
                    offer(cost[i - 1][j - 1].saturating_add(c), 1);
                }
            }
            if j > 0 {
                offer(cost[i][j - 1].saturating_add(3), 2);
            }
            if i > 0 {
                offer(cost[i - 1][j].saturating_add(new(&next[i - 1])), 3);
            }
            (cost[i][j], how[i][j]) = best;
        }
    }
    let mut plan = Plan { became: vec![None; m], before: vec![Vec::new(); m + 1] };
    let (mut i, mut j) = (n, m);
    while i > 0 || j > 0 {
        match how[i][j] {
            1 => {
                plan.became[j - 1] = Some(next[i - 1].clone());
                (i, j) = (i - 1, j - 1);
            }
            2 => j -= 1,
            _ => {
                plan.before[j].insert(0, next[i - 1].clone());
                i -= 1;
            }
        }
    }
    plan
}

/// What the frames model remembers: the frame drawn last, how each of its
/// calls came to be, whether the frame before was frozen, where the player
/// was last drawn.
#[derive(Default)]
struct Frames {
    last: Vec<Call>,
    how: Vec<How>,
    frozen: bool,
    player: Option<(i32, i32)>,
}

/// A frame as it is made: its calls, how each came to be, whether the
/// player's are being drawn, the kind drawn last.
#[derive(Default)]
struct Drawing {
    calls: Vec<Call>,
    how: Vec<How>,
    inside: bool,
    kind: Option<u32>,
}

impl Drawing {
    fn push(&mut self, call: Call, how: How, player: &mut Option<(i32, i32)>) {
        self.inside = match call.op {
            ENTER => true,
            LEAVE => false,
            _ => self.inside,
        };
        if self.inside && call.op == SPRITE {
            *player = Some((call.v[1], call.v[2]));
        }
        self.kind = Some(call.op);
        self.calls.push(call);
        self.how.push(how);
    }
}

impl Frames {
    /// The next frame (encoding: `next`; empty: frozen, drawing nothing).
    fn frame(&mut self, m: &mut Model, c: &mut impl Bits, next: Option<&[Call]>) -> Result<Vec<Call>> {
        self.frozen = m.bit(c, key(FROZEN, &[u32::from(self.frozen)]), next.map(<[Call]>::is_empty));
        if self.frozen {
            return Ok(Vec::new());
        }
        let plan = next.map(|n| align(&self.last, n));
        // (A new call is placed by where the player was drawn on a frame before.)
        let player = self.player;
        let mut d = Drawing::default();
        let (mut circle, mut changed_before): (Option<Vec<i32>>, bool) = (None, false);
        for j in 0..=self.last.len() {
            let kind = self.last.get(j).map_or(END, |c| c.op);
            for t in 0.. {
                let more = plan.as_ref().map(|p| t < p.before[j].len());
                if !m.bit(c, key(INSERT, &[kind, u32::from(d.inside), u32::from(t > 0)]), more) {
                    break;
                }
                let call = Self::new_call(m, c, plan.as_ref().map(|p| &p.before[j][t]), &d, player)?;
                d.push(call, How::New, &mut self.player);
            }
            let Some(was) = self.last.get(j) else { break };
            let became = plan.as_ref().map(|p| p.became[j].as_ref());
            let inside = u32::from(d.inside);
            let changed = m.bit(c, key(CHANGED, &[kind, inside, self.how[j].index(), u32::from(changed_before)]), became.map(|b| b != Some(was)));
            changed_before = changed;
            if !changed {
                d.push(was.clone(), How::Kept, &mut self.player);
                continue;
            }
            if m.bit(c, key(GONE, &[kind, inside]), became.map(|b| b.is_none())) {
                continue;
            }
            let chained = kind == CIRCLE && d.inside;
            let mut by = Vec::with_capacity(was.v.len());
            for (k, &v) in was.v.iter().enumerate() {
                let last = match &self.how[j] {
                    How::Moved(by) => by[k],
                    _ => 0,
                };
                // (The player's hair: as the tuft before it moved.)
                let chain = if chained { circle.as_ref().map_or(3, |p| sign(p[k])) } else { 4 };
                let to = became.map(|b| b.expect("moved").v[k] - v);
                by.push(m.sint(c, key(MOVE, &[kind, k.min(7) as u32, inside, sign(last), chain]), to)?);
            }
            if chained {
                circle = Some(by.clone());
            }
            let call = Call { op: was.op, v: was.v.iter().zip(&by).map(|(v, b)| v + b).collect() };
            d.push(call, How::Moved(by), &mut self.player);
        }
        self.last = d.calls.clone();
        self.how = d.how;
        Ok(d.calls)
    }

    /// A call the frame before did not have: its kind, its count of numbers
    /// (text), its numbers (a sprite's place from the player's).
    fn new_call(m: &mut Model, c: &mut impl Bits, call: Option<&Call>, d: &Drawing, player: Option<(i32, i32)>) -> Result<Call> {
        let op = m.uint(c, key(KIND, &[d.kind.map_or(0, |k| k + 1)]), call.map(|c| c.op))?;
        let arity = *ARITY.get(op as usize).context("a draw call of no kind: not this model's code")?;
        let n = match arity {
            Some(n) => n,
            None => m.uint(c, key(LENGTH, &[op]), call.map(|c| c.v.len() as u32))? as usize,
        };
        ensure!(n <= 64, "a draw call of {n} numbers: not this model's code");
        let mut v = Vec::with_capacity(n);
        for k in 0..n {
            let from = match (op, k, player) {
                (SPRITE, 1, Some((x, _))) => Some(x),
                (SPRITE, 2, Some((_, y))) => Some(y),
                _ => None,
            };
            let parts = [op, k.min(7) as u32, u32::from(d.inside), u32::from(from.is_some())];
            let base = from.unwrap_or(0);
            v.push(base + m.sint(c, key(NEW, &parts), call.map(|c| c.v[k] - base))?);
        }
        Ok(Call { op, v })
    }
}

/// A run's frames (`draws::Frame::calls`), as their code.
pub(super) fn frames(draws: &[String]) -> Result<Vec<u8>> {
    let calls = draws.iter().map(|d| if d.is_empty() { Ok(Vec::new()) } else { d.split(';').map(parse).collect() }).collect::<Result<Vec<Vec<Call>>>>()?;
    let mut e = Encoder::new(Vec::new());
    frames_with(&mut Model::default(), &mut e, Some(&calls))?;
    let bytes = e.finish();
    ensure!(unframes(&bytes)? == draws, "frames that do not decode to themselves");
    Ok(bytes)
}

/// The frames of a code (`frames`).
pub(super) fn unframes(bytes: &[u8]) -> Result<Vec<String>> {
    let mut d = Decoder::new(bytes);
    let frames = frames_with(&mut Model::default(), &mut d, None)?;
    d.done()?;
    Ok(frames.iter().map(|f| f.iter().map(print).collect::<Vec<_>>().join(";")).collect())
}

fn frames_with(m: &mut Model, c: &mut impl Bits, frames: Option<&[Vec<Call>]>) -> Result<Vec<Vec<Call>>> {
    let n = m.uint(c, key(COUNT, &[]), frames.map(|f| f.len() as u32))?;
    ensure!(n <= 1 << 16, "{n} frames: not this model's code");
    let mut s = Frames::default();
    (0..n as usize).map(|i| s.frame(m, c, frames.map(|f| &f[i][..]))).collect()
}

// ---------------------------------------------------------------- routes

/// A run as the page plays it (`routes`): per frame from the room's load its
/// player (`routes::look`) and its scene; its inputs, from its player's first
/// frame (the last frames', one a frame).
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Route {
    pub looks: Vec<[u8; 5]>,
    pub scenes: Vec<u32>,
    pub inputs: Vec<u8>,
}

/// A frame of a run: its player, its scene, its input (none before the
/// inputs start).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
struct Sym {
    look: [u8; 5],
    scene: u32,
    input: Option<u8>,
}

/// The routes model's tag; its contexts' first part.
const ROUTE: u32 = 10;
const HEAD: u32 = 0;
const PARTS: u32 = 1;
const OFFER: u32 = 2;
const PICK: u32 = 3;
const ELSEWHERE: u32 = 4;
const WHICH: u32 = 5;
const FIRST: u32 = 6;
const DX: u32 = 7;
const DY: u32 = 8;
const CHANGE: u32 = 9;
const VALUE: u32 = 10;
const LIKELY: u32 = 11;
const SCENE: u32 = 12;
const INPUT: u32 = 13;

/// A place on a frame: what is there, the ways runs went on from it (most
/// taken first; of equals, the one that got there first), and the same by
/// the place on the frame before.
struct Node {
    sym: Sym,
    next: Vec<(u32, u32)>,
    after: FxHashMap<u32, Vec<(u32, u32)>>,
}

/// A frame's places, by what is there, and its scenes, each with how many
/// runs drew it on that frame, the first seen first.
#[derive(Default)]
struct At {
    nodes: Vec<Node>,
    ids: FxHashMap<Sym, u32>,
    scenes: Vec<(u32, u32)>,
}

/// One more run went to `id`.
fn taken(ways: &mut Vec<(u32, u32)>, id: u32) {
    let mut i = match ways.iter().position(|w| w.0 == id) {
        Some(i) => i,
        None => {
            ways.push((id, 0));
            ways.len() - 1
        }
    };
    ways[i].1 += 1;
    while i > 0 && ways[i - 1].1 < ways[i].1 {
        ways.swap(i - 1, i);
        i -= 1;
    }
}

/// A room's runs (all the same length, their inputs too) and the scenes they
/// draw (`routes::look`), as their code. The runs in any order: they are
/// coded sorted.
pub(super) fn routes(scenes: &[String], runs: &[Route]) -> Result<Vec<u8>> {
    let frames = runs.first().map_or(0, |r| r.looks.len());
    let inputs = runs.first().map_or(0, |r| r.inputs.len());
    ensure!(runs.iter().all(|r| r.looks.len() == frames && r.scenes.len() == frames && r.inputs.len() == inputs) && inputs <= frames, "runs of different lengths");
    ensure!(runs.iter().all(|r| r.scenes.iter().all(|&s| (s as usize) < scenes.len())), "a scene that is not there");
    let start = frames - inputs;
    let mut syms: Vec<Vec<Sym>> = runs.iter().map(|r| (0..frames).map(|f| Sym { look: r.looks[f], scene: r.scenes[f], input: f.checked_sub(start).map(|i| r.inputs[i]) }).collect()).collect();
    syms.sort();
    let table = scenes.iter().map(|d| if d.is_empty() { Ok(Vec::new()) } else { d.split(';').map(parse).collect() }).collect::<Result<Vec<Vec<Call>>>>()?;
    let mut e = Encoder::new(Vec::new());
    routes_with(&mut e, Some((&table, &syms)), runs.len())?;
    let bytes = e.finish();
    let (back, mut got) = unroutes(&bytes, runs.len())?;
    let mut want = runs.to_vec();
    (want.sort(), got.sort());
    ensure!(back == scenes && got == want, "runs that do not decode to themselves");
    Ok(bytes)
}

/// The scenes and the `count` runs of a code (`routes`), sorted.
pub(super) fn unroutes(bytes: &[u8], count: usize) -> Result<(Vec<String>, Vec<Route>)> {
    let mut d = Decoder::new(bytes);
    let (table, runs) = routes_with(&mut d, None, count)?;
    d.done()?;
    let scenes = table.iter().map(|f| f.iter().map(print).collect::<Vec<_>>().join(";")).collect();
    let runs = runs.into_iter().map(|r| Route { looks: r.iter().map(|s| s.look).collect(), scenes: r.iter().map(|s| s.scene).collect(), inputs: r.iter().filter_map(|s| s.input).collect() }).collect();
    Ok((scenes, runs))
}

/// The scenes and the runs (sorted), each run a symbol a frame.
type Runs<'a> = (&'a [Vec<Call>], &'a [Vec<Sym>]);

fn routes_with(c: &mut impl Bits, given: Option<Runs>, count: usize) -> Result<(Vec<Vec<Call>>, Vec<Vec<Sym>>)> {
    let mut m = Model::default();
    let table = frames_with(&mut m, c, given.map(|g| g.0))?;
    let runs = given.map(|g| g.1);
    let frames = m.uint(c, key(ROUTE, &[HEAD, 0]), runs.map(|r| r.first().map_or(0, Vec::len) as u32))? as usize;
    let start = m.uint(c, key(ROUTE, &[HEAD, 1]), runs.map(|r| r.first().map_or(0, |r| r.iter().take_while(|s| s.input.is_none()).count()) as u32))? as usize;
    ensure!(frames <= 1 << 16 && start <= frames, "{frames} frames, inputs from {start}: not this model's code");
    let mut at: Vec<At> = (0..frames).map(|_| At::default()).collect();
    let mut first: Vec<(u32, u32)> = Vec::new();
    let mut out: Vec<Vec<Sym>> = Vec::with_capacity(count);
    let mut paths: Vec<Vec<u32>> = Vec::with_capacity(count);
    for r in 0..count {
        let run = runs.map(|runs| &runs[r][..]);
        // Where it parts from the run before.
        let parts = match r {
            0 => 0,
            _ => m.uint(c, key(ROUTE, &[PARTS]), run.map(|run| run.iter().zip(&out[r - 1]).take_while(|(a, b)| a == b).count() as u32))? as usize,
        };
        ensure!(parts <= frames, "a run that parts after its end: not this model's code");
        let mut path: Vec<u32> = paths.last().map_or(Vec::new(), |p| p[..parts].to_vec());
        let mut syms: Vec<Sym> = out.last().map_or(Vec::new(), |s| s[..parts].to_vec());
        for f in parts..frames {
            // Not the way the run before went (where they part).
            let not = (r > 0 && f == parts).then(|| paths[r - 1][f]);
            let want = run.map(|run| at[f].ids.get(&run[f]).copied());
            let mut offered: Vec<u32> = not.into_iter().collect();
            let mut got = None;
            // The ways from the two frames before, then from the one before.
            for order in [2, 1] {
                if got.is_some() || (order == 2 && f < 2) {
                    continue;
                }
                let ways = match order {
                    2 => at[f - 1].nodes[path[f - 1] as usize].after.get(&path[f - 2]),
                    _ if f == 0 => Some(&first),
                    _ => Some(&at[f - 1].nodes[path[f - 1] as usize].next),
                };
                let ways: Vec<u32> = ways.map_or(Vec::new(), |w| w.iter().map(|w| w.0).filter(|w| !offered.contains(w)).collect());
                if ways.is_empty() {
                    continue;
                }
                let n = ways.len() as u32;
                let hit = m.bit(c, key(ROUTE, &[OFFER, order, n.min(3)]), want.map(|w| w.is_some_and(|w| ways.contains(&w))));
                if hit {
                    let i = if n > 1 { m.uint(c, key(ROUTE, &[PICK, order, n.min(4)]), want.map(|w| ways.iter().position(|&x| Some(x) == w).expect("offered") as u32))? } else { 0 };
                    got = Some(*ways.get(i as usize).context("a way that is not there: not this model's code")?);
                } else {
                    offered.extend(ways);
                }
            }
            let (us, moved) = match f {
                0 => (None, (0, 0)),
                _ => {
                    let us = syms[f - 1];
                    let moved = if f > 1 { (i32::from(us.look[0]) - i32::from(syms[f - 2].look[0]), i32::from(us.look[1]) - i32::from(syms[f - 2].look[1])) } else { (0, 0) };
                    (Some(us), moved)
                }
            };
            // Another place a run is at on this frame, the nearest where it would be first.
            if got.is_none() {
                let mut others: Vec<u32> = (0..at[f].nodes.len() as u32).filter(|i| !offered.contains(i)).collect();
                if let Some(us) = us {
                    let far = |s: Sym| (i32::from(s.look[0]) - i32::from(us.look[0]) - moved.0).abs() + (i32::from(s.look[1]) - i32::from(us.look[1]) - moved.1).abs() + i32::from(s.input != us.input);
                    others.sort_by_key(|&i| (far(at[f].nodes[i as usize].sym), i));
                }
                if !others.is_empty() && m.bit(c, key(ROUTE, &[ELSEWHERE]), want.map(|w| w.is_some())) {
                    let i = m.uint(c, key(ROUTE, &[WHICH]), want.map(|w| others.iter().position(|&x| Some(x) == w).expect("elsewhere") as u32))?;
                    got = Some(*others.get(i as usize).context("a place that is not there: not this model's code")?);
                }
            }
            let id = match got {
                Some(id) => id,
                None => {
                    let sym = new_sym(&mut m, c, run.map(|run| run[f]), us, moved, &at[f], f >= start)?;
                    ensure!((sym.scene as usize) < table.len() && !at[f].ids.contains_key(&sym), "a place that is not new or a scene that is not there: not this model's code");
                    let id = at[f].nodes.len() as u32;
                    at[f].nodes.push(Node { sym, next: Vec::new(), after: FxHashMap::default() });
                    at[f].ids.insert(sym, id);
                    id
                }
            };
            let sym = at[f].nodes[id as usize].sym;
            if f == 0 {
                taken(&mut first, id);
            } else {
                let from = &mut at[f - 1].nodes[path[f - 1] as usize];
                taken(&mut from.next, id);
                if f > 1 {
                    taken(from.after.entry(path[f - 2]).or_default(), id);
                }
            }
            match at[f].scenes.iter_mut().find(|s| s.0 == sym.scene) {
                Some(s) => s.1 += 1,
                None => at[f].scenes.push((sym.scene, 1)),
            }
            path.push(id);
            syms.push(sym);
        }
        paths.push(path);
        out.push(syms);
    }
    Ok((table, out))
}

/// A frame no run was at, from the one before (`us`; none: the first) and how
/// the player moved to it (`moved`).
fn new_sym(m: &mut Model, c: &mut impl Bits, sym: Option<Sym>, us: Option<Sym>, moved: (i32, i32), at: &At, input: bool) -> Result<Sym> {
    let byte = |v: u32| u8::try_from(v).ok().context("a number beyond a byte: not this model's code");
    let Some(us) = us else {
        let mut look = [0; 5];
        for (i, l) in look.iter_mut().enumerate() {
            *l = byte(m.uint(c, key(ROUTE, &[FIRST, i as u32]), sym.map(|s| u32::from(s.look[i])))?)?;
        }
        let scene = m.uint(c, key(ROUTE, &[FIRST, 5]), sym.map(|s| s.scene))?;
        let input = match input {
            true => Some(byte(m.uint(c, key(ROUTE, &[FIRST, 6]), sym.map(|s| u32::from(s.input.expect("an input"))))?)?),
            false => None,
        };
        return Ok(Sym { look, scene, input });
    };
    let mut look = us.look;
    for (i, (tag, by)) in [(DX, moved.0), (DY, moved.1)].into_iter().enumerate() {
        let from = i32::from(us.look[i]) + by;
        let v = from + m.sint(c, key(ROUTE, &[tag, sign(by)]), sym.map(|s| i32::from(s.look[i]) - from))?;
        look[i] = u8::try_from(v).ok().context("a place off the screen: not this model's code")?;
    }
    // The sprite, the hair's colour, the flip: as before, mostly.
    for i in 2..5 {
        if m.bit(c, key(ROUTE, &[CHANGE, i as u32]), sym.map(|s| s.look[i] != us.look[i])) {
            look[i] = byte(m.uint(c, key(ROUTE, &[VALUE, i as u32]), sym.map(|s| u32::from(s.look[i])))?)?;
        }
    }
    // The scene most runs drew on this frame, else told from the one before.
    let likely = at.scenes.iter().fold(None, |best: Option<(u32, u32)>, &s| if best.is_none_or(|b| s.1 > b.1) { Some(s) } else { best }).map(|s| s.0);
    let scene = match likely {
        Some(l) if m.bit(c, key(ROUTE, &[LIKELY]), sym.map(|s| s.scene == l)) => l,
        _ => {
            let v = us.scene as i64 + i64::from(m.sint(c, key(ROUTE, &[SCENE]), sym.map(|s| (i64::from(s.scene) - i64::from(us.scene)) as i32))?);
            u32::try_from(v).ok().context("a scene before the first: not this model's code")?
        }
    };
    let input = match input {
        true => {
            let before = us.input.map_or([0, 0, 0], |b| [1, u32::from(b >> 4), u32::from(b & 15)]);
            Some(byte(m.uint(c, key(ROUTE, &[INPUT, before[0], before[1], before[2]]), sym.map(|s| u32::from(s.input.expect("an input"))))?)?)
        }
        false => None,
    };
    Ok(Sym { look, scene, input })
}

// ---------------------------------------------------------------- base64

const DIGITS: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// `bytes` as base64 (`atob` reads it).
pub(super) fn base64(bytes: &[u8]) -> String {
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let n = chunk.iter().enumerate().fold(0u32, |n, (i, &b)| n | u32::from(b) << (16 - 8 * i));
        for i in 0..4 {
            out.push(if i <= chunk.len() { DIGITS[(n >> (18 - 6 * i) & 63) as usize] as char } else { '=' });
        }
    }
    out
}

pub(super) fn unbase64(text: &str) -> Result<Vec<u8>> {
    let digits: Vec<u32> = text.trim_end_matches('=').bytes().map(|b| DIGITS.iter().position(|&d| d == b).map(|i| i as u32).with_context(|| format!("not base64: {:?}", b as char))).collect::<Result<_>>()?;
    let mut out = Vec::with_capacity(digits.len() * 3 / 4);
    for chunk in digits.chunks(4) {
        let n = chunk.iter().enumerate().fold(0u32, |n, (i, &d)| n | d << (18 - 6 * i));
        out.extend((0..chunk.len() - 1).map(|i| (n >> (16 - 8 * i)) as u8));
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn strings(frames: &[&str]) -> Vec<String> {
        frames.iter().map(|f| f.to_string()).collect()
    }

    /// Frames come back call for call: frozen ones, a flipped sprite, text,
    /// calls that move, go and come; a frame drawn again costs next to
    /// nothing; a call that would not print back the same is refused.
    #[test]
    fn frames_come_back_the_same() {
        let run = strings(&[
            "r0,0,128,128,0;m4;m2;s26,8,47;<;p8,8;c9,124,2,8;s3,8,120;p8,8;>;s18,40,112;m8",
            "r0,0,128,128,0;m4;m2;s26,8,46;<;p8,8;c9,121,2,8;s3,8,116,1;p8,8;>;s18,40,112;s29,7,87;m8",
            "",
            "",
            "r0,0,128,128,0;m4;m2;s27,8,46;<;p8,12;c10,118,2,8;s3,9,113,1;p8,8;>;s29,8,86;t76,8,7,97,44,98;l1,2,1,9,-3;m8",
            "r-14,0,0,128,0",
        ]);
        let code = frames(&run).expect("a code");
        assert_eq!(unframes(&code).expect("its frames"), run);
        assert_eq!(unframes(&frames(&[]).expect("a code")).expect("no frames"), Vec::<String>::new());
        let once = frames(&run[..1]).expect("a code").len();
        let again = frames(&vec![run[0].clone(); 100]).expect("a code").len();
        assert!(again < once + 16, "a frame drawn again: {once} bytes once, {again} 100 times");
        for bad in ["s1,2,3,0", "t1,2,3,", "x1", "s1,2", "c1,2,3,04"] {
            assert!(frames(&[bad.to_string()]).is_err(), "{bad}");
        }
    }

    /// A room's runs come back, sorted: the same twice, parting late and
    /// early, the inputs and the scenes; and nothing decodes from a code
    /// that is not one.
    #[test]
    fn routes_come_back_the_same() {
        let scenes = strings(&["s26,8,47;s18,40,112", "s26,8,46;s18,40,112", ""]);
        let run = |xs: &[u8], scenes: &[u32], inputs: &[u8]| Route { looks: xs.iter().map(|&x| [x, 0x38, 3, 8, u8::from(x % 2 == 1)]).collect(), scenes: scenes.to_vec(), inputs: inputs.to_vec() };
        let runs = vec![
            run(&[72, 74, 77, 80, 82], &[0, 0, 1, 1, 2], &[2, 2, 2, 0]),
            run(&[72, 74, 77, 80, 83], &[0, 0, 1, 1, 2], &[2, 2, 2, 1]),
            run(&[72, 70, 67, 64, 60], &[0, 1, 1, 1, 2], &[1, 1, 17, 1]),
            run(&[72, 74, 77, 80, 82], &[0, 0, 1, 1, 2], &[2, 2, 2, 0]),
            run(&[72, 74, 76, 80, 82], &[0, 0, 1, 1, 1], &[2, 34, 2, 0]),
        ];
        let code = routes(&scenes, &runs).expect("a code");
        let mut sorted = runs.clone();
        sorted.sort();
        assert_eq!(unroutes(&code, runs.len()).expect("its runs"), (scenes.clone(), sorted));
        assert!(routes(&scenes, &[run(&[1, 2], &[0, 0], &[0])]).is_ok() && routes(&scenes, &[run(&[1, 2], &[0, 3], &[0])]).is_err(), "a scene that is not there");
        assert!(unroutes(&[0xff; 40], runs.len()).is_err(), "a code that is not one");
    }

    #[test]
    fn base64_is_the_standard_one() {
        assert_eq!([base64(b"Man"), base64(b"Ma"), base64(b"M"), base64(b"")], ["TWFu", "TWE=", "TQ==", ""]);
        let bytes: Vec<u8> = (0..=255).collect();
        for n in 0..8 {
            assert_eq!(unbase64(&base64(&bytes[n..])).expect("base64"), &bytes[n..]);
        }
        assert!(unbase64("TW!u").is_err());
    }
}
