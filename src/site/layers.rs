//! THE LAYERS AS THE PAGE DRAWS THEM (`LEVEL.layers`; its reader is
//! `ui/v2/layers.ts`, the same model step for step). The in-depth view colours
//! a count `n` of a layer by `round(255 ln n / ln most)` (`index`), `most` the
//! layer's largest: so this file holds, per layer, `most` and per frame and
//! pixel that colour index, and nothing finer. The layers, frame-major:
//!
//! - F, the states reached first on each frame, indexed by C's `most` (the
//!   page's "this frame only");
//! - C, those reached so far (blue), F's running sum per pixel;
//! - A, the abstract ones (yellow), each inside C;
//! - E, the last level's exact ones (red), each inside A.
//!
//! The format: varints (`put_varint`), `VERSION`, the frames, C's, A's and E's
//! `most`, the predictors' weights (zigzag: `WIDE`'s for F and A, `NARROW`'s
//! for E, each with a constant), the layers' FNV-1a (`checksum`), then one
//! range coder's bytes (`Encoder`, LZMA's) to the end. Every decision is a bit
//! coded with an adaptive probability (`Prob`). The layers in turn:
//!
//! - F, A and E (`Coder::layer`): per frame and pixel, where it may be lit
//!   (A: where C is, E: where A is), whether it is, from which neighbours are
//!   (`MASK`); where it is, its colour index as its RANK among those a count
//!   can have (`Scale`: under 20 or so most indices none can), predicted from
//!   the neighbours' ranks by weights the encoder fits to the room (least
//!   squares), the error coded by zero or not, sign, size class and bits
//!   (`residual`), in contexts of how wrong the neighbours' predictions were.
//! - C (`Coder::cumulative`): where F is lit (elsewhere it stays), from the
//!   interval its count is known to lie in: the frame before's plus F's, at
//!   most `most`. Three times in four that leaves one index, else two.
//!
//! The arithmetic is integers and IEEE doubles' + - * / only, so the reader
//! reproduces it in any browser; the logarithm is fdlibm's (`log`), V8's and
//! SpiderMonkey's `Math.log`, so the indices are the ones the page computed
//! from the counts. The staging data's 49 rooms (2026-12-27): 17.2 MB as
//! gzipped counts of every level, 7.34 MB here: F 6.36 MB (its mask 0.30), C
//! 0.21, A 0.74, E 0.02. A lit fresh pixel costs 4.2 bits, all but a little of
//! it the noise left after the prediction (plans/lessons.md "The site").

use anyhow::{ensure, Result};

use crate::storage::codec::{get_varint, put_varint};

/// A frame's pixels.
pub(super) const SIDE: usize = 128;
pub(super) const PIX: usize = SIDE * SIDE;

const VERSION: u64 = 1;

/// fdlibm's `__ieee754_log`, for `x >= 1` (the normal path): V8's and
/// SpiderMonkey's `Math.log`, bit for bit (glibc's differs on 27,619 of the
/// first 2M integers and 2M others below 2^32).
fn log(x: f64) -> f64 {
    const LN2_HI: f64 = 6.931_471_803_691_238_164_90e-01;
    const LN2_LO: f64 = 1.908_214_929_270_587_700_02e-10;
    const LG: [f64; 7] = [6.666_666_666_666_735_130e-01, 3.999_999_999_940_941_908e-01, 2.857_142_874_366_239_149e-01, 2.222_219_843_214_978_396e-01, 1.818_357_216_161_805_012e-01, 1.531_383_769_920_937_332e-01, 1.479_819_860_511_658_591e-01];
    debug_assert!(x >= 1.0 && x.is_finite());
    let bits = x.to_bits();
    let mut hx = (bits >> 32) as i32;
    let mut k = (hx >> 20) - 1023;
    hx &= 0x000f_ffff;
    let i = (hx + 0x95f64) & 0x10_0000;
    // x or x/2 normalized into [sqrt(2)/2, sqrt(2)).
    let x = f64::from_bits((u64::from((hx | (i ^ 0x3ff0_0000)) as u32) << 32) | (bits & 0xffff_ffff));
    k += i >> 20;
    let (f, dk) = (x - 1.0, f64::from(k));
    if (0x000f_ffff & (2 + hx)) < 3 {
        if f == 0.0 {
            return if k == 0 { 0.0 } else { dk * LN2_HI + dk * LN2_LO };
        }
        let r = f * f * (0.5 - 0.333_333_333_333_333_33 * f);
        return if k == 0 { f - r } else { dk * LN2_HI - ((r - dk * LN2_LO) - f) };
    }
    let s = f / (2.0 + f);
    let z = s * s;
    let w = z * z;
    let t1 = w * (LG[1] + w * (LG[3] + w * LG[5]));
    let t2 = z * (LG[0] + w * (LG[2] + w * (LG[4] + w * LG[6])));
    let r = t2 + t1;
    if ((hx - 0x6147a) | (0x6b851 - hx)) > 0 {
        let hfsq = 0.5 * f * f;
        if k == 0 { f - (hfsq - s * (hfsq + r)) } else { dk * LN2_HI - ((hfsq - (s * (hfsq + r) + dk * LN2_LO)) - f) }
    } else if k == 0 {
        f - s * (f - r)
    } else {
        dk * LN2_HI - ((s * (f - r) - dk * LN2_LO) - f)
    }
}

/// The page's colour index of a count `n > 0` of a layer whose largest is
/// `most`: `Math.round(255 * up)`, `up` = `ln n / ln most` (1 where `most` is).
fn index(n: u64, most: u64) -> u16 {
    let x = if most > 1 { 255.0 * (log(n as f64) / log(most as f64)) } else { 255.0 };
    // (Math.round: halves up, and exactly: `x - floor(x)` is.)
    let r = x.floor();
    (r as u16) + u16::from(x - r >= 0.5)
}

/// A layer's colour indices against its counts: `first[k]` is the least
/// count of index `k` or more (`first[256]`: past `most`); index `k` is a
/// count's when `first[k] < first[k + 1]`, the `rank`-th such.
struct Scale {
    first: [u64; 257],
    /// The indices counts have, in order.
    indices: Vec<u16>,
    /// Per index its place in `indices` (none: `u8::MAX` is never read).
    rank: [u8; 256],
}

impl Scale {
    fn new(most: u64) -> Self {
        let mut first = [0u64; 257];
        first[256] = most + 1;
        // (The least `n` with `index(n) >= k`, by bisection: `index` grows with `n`.)
        let mut lo = 1;
        for (k, f) in first.iter_mut().enumerate().take(256) {
            let mut hi = most + 1;
            while lo < hi {
                let mid = lo + (hi - lo) / 2;
                if usize::from(index(mid, most)) >= k { hi = mid } else { lo = mid + 1 }
            }
            *f = lo;
        }
        let indices: Vec<u16> = (0..256u16).filter(|&k| first[k as usize] < first[k as usize + 1]).collect();
        // (Index 1 is a count's only where `ln most > 177`: a rank + 1 is a byte.)
        assert!(indices.len() < 256, "a scale of every index");
        let mut rank = [u8::MAX; 256];
        indices.iter().enumerate().for_each(|(r, &k)| rank[k as usize] = r as u8);
        Scale { first, indices, rank }
    }

    /// The index of a count `1 <= n <= most`.
    fn of(&self, n: u64) -> u16 {
        // (The last index whose least count is at most `n`.)
        let r = self.indices.partition_point(|&k| self.first[k as usize] <= n);
        self.indices[r - 1]
    }
}

/// An adaptive probability: of a 1, in 1/65536ths; its rate falls as it
/// learns, to `1/(limit + 1.5)`.
#[derive(Clone, Copy)]
struct Prob {
    p: u16,
    n: u16,
}

impl Prob {
    const NEW: Prob = Prob { p: 32768, n: 0 };

    fn update(&mut self, bit: bool, limit: u16) {
        // 32768 / (n + 1.5), in integers.
        let rate = 65536 / (2 * u32::from(self.n) + 3);
        let p = u32::from(self.p);
        let p = if bit { p + (((65536 - p) * rate) >> 15) } else { p - ((p * rate) >> 15) };
        self.p = p.clamp(32, 65504) as u16;
        self.n += u16::from(self.n < limit);
    }
}

/// How fast the probabilities settle: whether a pixel is lit, and the rest.
const MASK_LIMIT: u16 = 60;
const LIMIT: u16 = 255;

/// The range coder's side: codes `bit` (encoding) or answers it (decoding).
trait Bits {
    fn bit(&mut self, p: &mut Prob, limit: u16, bit: bool) -> bool;
}

/// LZMA's range encoder, the probability that of a 1.
struct Encoder {
    out: Vec<u8>,
    low: u64,
    range: u32,
    cache: u8,
    pending: u64,
}

impl Encoder {
    fn new(out: Vec<u8>) -> Self {
        Encoder { out, low: 0, range: u32::MAX, cache: 0, pending: 1 }
    }

    fn shift(&mut self) {
        if self.low < 0xff00_0000 || self.low > 0xffff_ffff {
            let carry = (self.low >> 32) as u8;
            for _ in 0..self.pending {
                self.out.push(self.cache.wrapping_add(carry));
                self.cache = 0xff;
            }
            self.pending = 0;
            self.cache = (self.low >> 24) as u8;
        }
        self.pending += 1;
        self.low = (self.low & 0x00ff_ffff) << 8;
    }

    fn finish(mut self) -> Vec<u8> {
        for _ in 0..5 {
            self.shift();
        }
        self.out
    }
}

impl Bits for Encoder {
    fn bit(&mut self, p: &mut Prob, limit: u16, bit: bool) -> bool {
        let bound = (self.range >> 16) * u32::from(p.p);
        if bit {
            self.range = bound;
        } else {
            self.low += u64::from(bound);
            self.range -= bound;
        }
        while self.range < 1 << 24 {
            self.range <<= 8;
            self.shift();
        }
        p.update(bit, limit);
        bit
    }
}

struct Decoder<'a> {
    b: &'a [u8],
    pos: usize,
    code: u32,
    range: u32,
}

impl<'a> Decoder<'a> {
    fn new(b: &'a [u8]) -> Self {
        let mut d = Decoder { b, pos: 0, code: 0, range: u32::MAX };
        // (The encoder's first byte is its cache's 0.)
        for _ in 0..5 {
            d.code = (d.code << 8) | u32::from(d.next());
        }
        d
    }

    /// Past the end: zeros, as the encoder's flush implies.
    fn next(&mut self) -> u8 {
        self.pos += 1;
        self.b.get(self.pos - 1).copied().unwrap_or(0)
    }
}

impl Bits for Decoder<'_> {
    fn bit(&mut self, p: &mut Prob, limit: u16, _: bool) -> bool {
        let bound = (self.range >> 16) * u32::from(p.p);
        let bit = self.code < bound;
        if bit {
            self.range = bound;
        } else {
            self.code -= bound;
            self.range -= bound;
        }
        while self.range < 1 << 24 {
            self.range <<= 8;
            self.code = (self.code << 8) | u32::from(self.next());
        }
        p.update(bit, limit);
        bit
    }
}

/// A neighbour: `(dt, dy, dx)` frames before, rows above, columns left.
type At = (usize, isize, isize);

/// Whether a pixel is lit, from these neighbours' (and one more bit).
const MASK: [At; 15] = [(0, 0, 1), (0, 1, 0), (0, 1, 1), (0, 1, -1), (0, 0, 2), (0, 2, 0), (1, 0, 0), (1, 0, 1), (1, 0, -1), (1, 1, 0), (1, -1, 0), (0, 1, 2), (0, 1, -2), (2, 0, 0), (0, 0, 3)];
/// The predictors' neighbours: F's and A's this frame's three rows up to the
/// pixel, and 5x5 of the frame before; E's the nearest.
const WIDE: [At; 39] = {
    let mut o = [(0, 0, 0); 39];
    let now: [At; 14] = [(0, 0, 1), (0, 0, 2), (0, 0, 3), (0, 1, 0), (0, 2, 0), (0, 1, 1), (0, 1, -1), (0, 1, 2), (0, 1, -2), (0, 2, 1), (0, 2, -1), (0, 2, 2), (0, 2, -2), (0, 3, 0)];
    let mut i = 0;
    while i < 39 {
        o[i] = if i < 14 { now[i] } else { (1, (i as isize - 14) / 5 - 2, (i as isize - 14) % 5 - 2) };
        i += 1;
    }
    o
};
const NARROW: [At; 11] = [(0, 0, 1), (0, 0, 2), (0, 1, 0), (0, 2, 0), (0, 1, 1), (0, 1, -1), (1, 0, 0), (1, 0, 1), (1, 0, -1), (1, 1, 0), (1, -1, 0)];
/// A prediction's error is weighed against those of these neighbours (the
/// first three twice).
const NEAR: [At; 10] = [(0, 0, 1), (0, 1, 0), (1, 0, 0), (0, 0, 2), (0, 1, 1), (0, 1, -1), (1, 0, 1), (1, 0, -1), (1, 1, 0), (1, -1, 0)];
/// The weights' fixed point.
const ONE: i64 = 4096;

/// A frame-major plane's value at a neighbour of `(t, y, x)`; 0 off it.
fn at<T: Copy + Default>(v: &[T], t: usize, y: usize, x: usize, (dt, dy, dx): At) -> T {
    let (yy, xx) = (y as isize - dy, x as isize - dx);
    if dt > t || !(0..SIDE as isize).contains(&yy) || !(0..SIDE as isize).contains(&xx) {
        return T::default();
    }
    v[(t - dt) * PIX + yy as usize * SIDE + xx as usize]
}

/// The error's contexts: how wrong the neighbours were (16), the rank
/// predicted (4), how many neighbours are lit (4).
const CONTEXTS: usize = 16 * 4 * 4;
/// Size classes of an error, and bits under one.
const CLASSES: usize = 16;

/// A layer's model: its lit pixels, its errors' size and sign.
struct Model {
    mask: Vec<Prob>,
    zero: Vec<Prob>,
    sign: Vec<Prob>,
    class: Vec<Prob>,
    bits: Vec<Prob>,
}

impl Model {
    fn new() -> Self {
        Model { mask: vec![Prob::NEW; 1 << 16], zero: vec![Prob::NEW; CONTEXTS], sign: vec![Prob::NEW; 9], class: vec![Prob::NEW; CONTEXTS * CLASSES], bits: vec![Prob::NEW; CONTEXTS * CLASSES * CLASSES] }
    }
}

/// The error `e` of a prediction, in `lo..=hi` (`lo <= 0 <= hi`): zero or
/// not, its sign, its size class (Elias-gamma's, in unary), the class's
/// bits. Where the range leaves one answer nothing is coded.
fn residual<B: Bits>(b: &mut B, m: &mut Model, e: i32, (lo, hi): (i32, i32), ctx: usize, sign: usize) -> i32 {
    if lo == hi {
        return 0;
    }
    if b.bit(&mut m.zero[ctx], LIMIT, e == 0) {
        return 0;
    }
    let neg = if lo < 0 && hi > 0 { b.bit(&mut m.sign[sign], LIMIT, e < 0) } else { lo < 0 };
    let (size, most) = (e.unsigned_abs(), if neg { lo.unsigned_abs() } else { hi as u32 });
    let mut class = 0;
    while 2 << class <= most && b.bit(&mut m.class[ctx * CLASSES + class.min(CLASSES - 1)], LIMIT, size >> (class + 1) != 0) {
        class += 1;
    }
    let (top, mut v) = (most.min((2 << class) - 1), 1u32 << class);
    for bit in (0..class).rev() {
        if v + (1 << bit) <= top && b.bit(&mut m.bits[(ctx * CLASSES + class.min(CLASSES - 1)) * CLASSES + bit], LIMIT, size & (1 << bit) != 0) {
            v += 1 << bit;
        }
    }
    if neg { -(v as i32) } else { v as i32 }
}

/// Two steps an octave: `floor(2 log2(x))`, about.
fn octaves(x: u32) -> usize {
    let l = 31 - (x | 1).leading_zeros();
    (if l == 0 { 0 } else { 2 * l + ((x >> (l - 1)) & 1) - 1 }) as usize
}

/// A layer in the making: per frame and pixel its rank + 1 (0: unlit).
struct Plane<'a> {
    ranks: Vec<u8>,
    scale: &'a Scale,
    near: &'a [At],
    weights: &'a [i64],
}

/// The coder of the layers, the same steps encoding (the planes are given)
/// and decoding (they are filled).
struct Coder<B: Bits> {
    b: B,
    frames: usize,
}

impl<B: Bits> Coder<B> {
    /// A layer's lit pixels and ranks where `may` (by frame and pixel), the
    /// mask's last context bit `extra`'s (none: whether the pixel was lit
    /// before).
    fn layer(&mut self, l: &mut Plane, may: impl Fn(usize) -> bool, extra: Option<&[bool]>) {
        let mut m = Model::new();
        let mut before = vec![false; PIX];
        let n = self.frames * PIX;
        let (mut size, mut sign) = (vec![0u8; n], vec![0i8; n]);
        let r = l.scale.indices.len() as i32;
        let lit = |v: &[u8], t, y, x, o| at(v, t, y, x, o) > 0;
        for t in 0..self.frames {
            for y in 0..SIDE {
                for x in 0..SIDE {
                    let (p, i) = (y * SIDE + x, t * PIX + y * SIDE + x);
                    if !may(i) {
                        continue;
                    }
                    let mut c = usize::from(extra.map_or(before[p], |e| e[i])) << 15;
                    for (k, &o) in MASK.iter().enumerate() {
                        c |= usize::from(lit(&l.ranks, t, y, x, o)) << k;
                    }
                    if !self.b.bit(&mut m.mask[c], MASK_LIMIT, l.ranks[i] > 0) {
                        continue;
                    }
                    before[p] = true;
                    let mut s = l.weights[l.near.len()];
                    for (&o, &w) in l.near.iter().zip(l.weights) {
                        s += w * i64::from(at(&l.ranks, t, y, x, o));
                    }
                    let pr = ((s + ONE / 2).div_euclid(ONE) - 1).clamp(0, i64::from(r) - 1) as i32;
                    let energy: u32 = NEAR.iter().enumerate().map(|(k, &o)| u32::from(at(&size, t, y, x, o)) << u32::from(k < 3)).sum();
                    let lits = NEAR[..3].iter().chain(&[(0, 0, 2), (0, 1, 1), (0, 1, -1)]).filter(|&&o| lit(&l.ranks, t, y, x, o)).count();
                    let ctx = (octaves(energy + 1).min(15) * 4 + [8, 24, 64].iter().filter(|&&b| pr >= b).count()) * 4 + [2, 4, 5].iter().filter(|&&b| lits > b).count();
                    let sgn = (at(&sign, t, y, x, (0, 0, 1)) + 1) as usize * 3 + (at(&sign, t, y, x, (0, 1, 0)) + 1) as usize;
                    let e = residual(&mut self.b, &mut m, i32::from(l.ranks[i]) - 1 - pr, (-pr, r - 1 - pr), ctx, sgn);
                    l.ranks[i] = (pr + e + 1) as u8;
                    (size[i], sign[i]) = (e.unsigned_abs() as u8, e.signum() as i8);
                }
            }
        }
    }

    /// C's indices (+1), from F's: where F is lit, the one of the indices its
    /// count's interval allows (in turn, each by the share of the interval it
    /// holds).
    fn cumulative(&mut self, f: &[u16], c: &mut [u16], scale: &Scale, most: u64) {
        let mut probs = vec![Prob::NEW; 64 * 8];
        let (mut lo, mut hi) = (vec![0u64; PIX], vec![0u64; PIX]);
        for t in 0..self.frames {
            for p in 0..PIX {
                let i = t * PIX + p;
                if f[i] == 0 {
                    c[i] = if t > 0 { c[i - PIX] } else { 0 };
                    continue;
                }
                let k = usize::from(f[i] - 1);
                let (a, z) = (lo[p] + scale.first[k], (hi[p] + scale.first[k + 1] - 1).min(most));
                let (ra, rz) = (scale.rank[usize::from(scale.of(a))], scale.rank[usize::from(scale.of(z))]);
                let mut from = a;
                let mut r = ra;
                while r < rz {
                    let top = (scale.first[usize::from(scale.indices[usize::from(r)]) + 1] - 1).min(z);
                    let share = (64 * (top + 1 - from) / (z + 1 - from)).min(63) as usize;
                    if self.b.bit(&mut probs[share * 8 + usize::from(r - ra).min(7)], LIMIT, c[i] == scale.indices[usize::from(r)] + 1) {
                        break;
                    }
                    (from, r) = (top + 1, r + 1);
                }
                let k = usize::from(scale.indices[usize::from(r)]);
                c[i] = k as u16 + 1;
                (lo[p], hi[p]) = (a.max(scale.first[k]), z.min(scale.first[k + 1] - 1));
            }
        }
    }
}

/// The layers' indices + 1 (0: unlit), frame-major, and their `most`.
#[derive(Debug, PartialEq)]
pub(super) struct Layers {
    pub(super) frames: usize,
    /// C's, A's, E's.
    pub(super) most: [u64; 3],
    pub(super) fresh: Vec<u16>,
    pub(super) cumulative: Vec<u16>,
    pub(super) abstractly: Vec<u16>,
    pub(super) exact: Vec<u16>,
}

impl Layers {
    /// From the counts, frame-major: the states reached first on each frame,
    /// the abstract ones, the last level's exact ones.
    pub(super) fn of(frames: usize, fresh: &[u32], abstractly: &[u32], exact: &[u32]) -> Result<Self> {
        let n = frames * PIX;
        ensure!(fresh.len() == n && abstractly.len() == n && exact.len() == n, "layers of {} counts, not {frames} frames'", fresh.len());
        let mut cum = vec![0u64; n];
        for i in 0..n {
            cum[i] = u64::from(fresh[i]) + if i >= PIX { cum[i - PIX] } else { 0 };
        }
        let most = |v: &mut dyn Iterator<Item = u64>| v.max().unwrap_or(0).max(1);
        let most = [most(&mut cum.iter().copied()), most(&mut abstractly.iter().map(|&v| u64::from(v))), most(&mut exact.iter().map(|&v| u64::from(v)))];
        let of = |v: &mut dyn Iterator<Item = u64>, most| v.map(|n| if n == 0 { 0 } else { index(n, most) + 1 }).collect::<Vec<u16>>();
        let l = Layers {
            frames,
            most,
            fresh: of(&mut fresh.iter().map(|&v| u64::from(v)), most[0]),
            cumulative: of(&mut cum.into_iter(), most[0]),
            abstractly: of(&mut abstractly.iter().map(|&v| u64::from(v)), most[1]),
            exact: of(&mut exact.iter().map(|&v| u64::from(v)), most[2]),
        };
        let inside = |a: &[u16], b: &[u16]| a.iter().zip(b).position(|(&a, &b)| a > 0 && b == 0);
        if let Some(i) = inside(&l.abstractly, &l.cumulative) {
            anyhow::bail!("frame {}, pixel {}: an abstract state not reached", i / PIX, i % PIX);
        }
        if let Some(i) = inside(&l.exact, &l.abstractly) {
            anyhow::bail!("frame {}, pixel {}: an exact state not abstract", i / PIX, i % PIX);
        }
        Ok(l)
    }

    /// FNV-1a of the four layers' values.
    fn checksum(&self) -> u32 {
        let all = [&self.fresh, &self.cumulative, &self.abstractly, &self.exact];
        all.iter().flat_map(|l| l.iter()).fold(0x811c_9dc5u32, |h, &v| (h ^ u32::from(v)).wrapping_mul(0x0100_0193))
    }

    /// The file, checked: it reads back as these layers.
    pub(super) fn file(&self) -> Result<Vec<u8>> {
        let b = self.encode();
        ensure!(Layers::decode(&b)? == *self, "the layers' file reads back as other layers");
        Ok(b)
    }

    fn encode(&self) -> Vec<u8> {
        let scales = self.most.map(Scale::new);
        let ranks = |v: &[u16], s: &Scale| v.iter().map(|&k| if k == 0 { 0 } else { s.rank[usize::from(k - 1)] + 1 }).collect::<Vec<u8>>();
        let planes = [ranks(&self.fresh, &scales[0]), ranks(&self.abstractly, &scales[1]), ranks(&self.exact, &scales[2])];
        let near: [&[At]; 3] = [&WIDE, &WIDE, &NARROW];
        let weights: Vec<Vec<i64>> = planes.iter().zip(near).map(|(p, n)| fit(self.frames, p, n)).collect();
        let mut out = Vec::new();
        for v in [VERSION, self.frames as u64].into_iter().chain(self.most) {
            put_varint(&mut out, v);
        }
        for &w in weights.iter().flatten() {
            put_varint(&mut out, ((w << 1) ^ (w >> 63)) as u64);
        }
        put_varint(&mut out, u64::from(self.checksum()));
        let mut c = Coder { b: Encoder::new(out), frames: self.frames };
        let [f, a, e] = planes;
        let flit: Vec<bool> = self.fresh.iter().map(|&v| v > 0).collect();
        c.layer(&mut Plane { ranks: f, scale: &scales[0], near: &WIDE, weights: &weights[0] }, |_| true, None);
        c.cumulative(&self.fresh, &mut self.cumulative.clone(), &scales[0], self.most[0]);
        c.layer(&mut Plane { ranks: a, scale: &scales[1], near: &WIDE, weights: &weights[1] }, |i| self.cumulative[i] > 0, Some(&flit));
        c.layer(&mut Plane { ranks: e, scale: &scales[2], near: &NARROW, weights: &weights[2] }, |i| self.abstractly[i] > 0, Some(&flit));
        c.b.finish()
    }

    /// A file's layers.
    pub(super) fn decode(b: &[u8]) -> Result<Self> {
        let mut pos = 0;
        let mut next = || -> Result<u64> {
            ensure!(pos < b.len(), "the layers' file ends early");
            Ok(get_varint(b, &mut pos))
        };
        ensure!(next()? == VERSION, "the layers' file is not version {VERSION}");
        let frames = usize::try_from(next()?)?;
        let most = [next()?, next()?, next()?];
        let mut weights: [Vec<i64>; 3] = Default::default();
        for (w, n) in weights.iter_mut().zip([WIDE.len(), WIDE.len(), NARROW.len()]) {
            for _ in 0..=n {
                let z = next()?;
                w.push((z >> 1) as i64 ^ -((z & 1) as i64));
            }
        }
        let checksum = next()?;
        let scales = most.map(Scale::new);
        let n = frames * PIX;
        let mut c = Coder { b: Decoder::new(&b[pos..]), frames };
        let mut f = Plane { ranks: vec![0; n], scale: &scales[0], near: &WIDE, weights: &weights[0] };
        c.layer(&mut f, |_| true, None);
        let idx = |p: &Plane| p.ranks.iter().map(|&r| if r == 0 { 0 } else { p.scale.indices[usize::from(r - 1)] + 1 }).collect::<Vec<u16>>();
        let fresh = idx(&f);
        let mut cumulative = vec![0u16; n];
        c.cumulative(&fresh, &mut cumulative, &scales[0], most[0]);
        let flit: Vec<bool> = fresh.iter().map(|&v| v > 0).collect();
        let mut a = Plane { ranks: vec![0; n], scale: &scales[1], near: &WIDE, weights: &weights[1] };
        c.layer(&mut a, |i| cumulative[i] > 0, Some(&flit));
        let abstractly = idx(&a);
        let mut e = Plane { ranks: vec![0; n], scale: &scales[2], near: &NARROW, weights: &weights[2] };
        c.layer(&mut e, |i| abstractly[i] > 0, Some(&flit));
        let l = Layers { frames, most, fresh, cumulative, abstractly, exact: idx(&e) };
        ensure!(u64::from(l.checksum()) == checksum, "the layers' file decodes to other layers than were written");
        Ok(l)
    }
}

/// Least-squares weights (fixed point, the constant last) predicting a
/// plane's lit ranks + 1 from `near`'s.
fn fit(frames: usize, ranks: &[u8], near: &[At]) -> Vec<i64> {
    let k = near.len() + 1;
    let (mut a, mut b) = (vec![0f64; k * k], vec![0f64; k]);
    let mut x = vec![0f64; k];
    for t in 0..frames {
        for y in 0..SIDE {
            for xx in 0..SIDE {
                let v = ranks[t * PIX + y * SIDE + xx];
                if v == 0 {
                    continue;
                }
                for (j, &o) in near.iter().enumerate() {
                    x[j] = f64::from(at(ranks, t, y, xx, o));
                }
                x[k - 1] = 1.0;
                for i in 0..k {
                    b[i] += x[i] * f64::from(v);
                    if x[i] != 0.0 {
                        for j in 0..k {
                            a[i * k + j] += x[i] * x[j];
                        }
                    }
                }
            }
        }
    }
    solve(&mut a, &mut b, k).iter().map(|w| (w * ONE as f64).round().clamp(-1e6, 1e6) as i64).collect()
}

/// `a x = b` by elimination (a ridge keeps it regular); `x`.
fn solve(a: &mut [f64], b: &mut [f64], k: usize) -> Vec<f64> {
    for i in 0..k {
        a[i * k + i] += 1e-6 * (1.0 + a[i * k + i]);
    }
    for c in 0..k {
        let piv = (c..k).max_by(|&i, &j| a[i * k + c].abs().total_cmp(&a[j * k + c].abs())).expect("a row");
        for j in 0..k {
            a.swap(c * k + j, piv * k + j);
        }
        b.swap(c, piv);
        for r in c + 1..k {
            let f = a[r * k + c] / a[c * k + c];
            for j in c..k {
                a[r * k + j] -= f * a[c * k + j];
            }
            b[r] -= f * b[c];
        }
    }
    let mut x = vec![0f64; k];
    for c in (0..k).rev() {
        x[c] = (b[c] - (c + 1..k).map(|j| a[c * k + j] * x[j]).sum::<f64>()) / a[c * k + c];
    }
    x
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The logarithm is V8's (these bits are its `Math.log`'s), so the indices
    /// are the page's to the last tie: `ln 3 / ln 9` falls short of a half.
    #[test]
    fn the_logarithm_and_the_indices_are_the_pages() {
        let v8: [(u64, u64); 7] = [(2, 0x3fe6_2e42_fefa_39ef), (3, 0x3ff1_93ea_7aad_030a), (10, 0x4002_6bb1_bbb5_5516), (1000, 0x401b_a18a_998f_ffa0), (65537, 0x4026_2e44_fef9_39f0), (4_294_967_295, 0x4036_2e42_fef9_39ef), (123_456_789, 0x4032_a1a3_8bd0_540a)];
        for (n, bits) in v8 {
            assert_eq!(log(n as f64).to_bits(), bits, "log {n}");
        }
        assert_eq!((index(1, 1000), index(1000, 1000), index(1, 1), index(2, 4), index(3, 9)), (0, 255, 255, 128, 127));
        for most in [1, 2, 3, 9, 300, 70_000] {
            let s = Scale::new(most);
            assert!((1..=most.min(5000)).chain([most]).all(|n| s.of(n) == index(n, most) && s.indices.contains(&index(n, most))), "most {most}");
            assert_eq!((s.first[*s.indices.last().unwrap() as usize], s.first[256]), (if most > 1 { s.first[255] } else { 1 }, most + 1));
        }
    }

    /// A room that grows from a point, every layer inside the one before,
    /// reads back as it was written; and one where nothing is exact.
    #[test]
    fn layers_read_back_as_written() {
        let frames = 12;
        let (mut fresh, mut abs, mut exact) = (vec![0u32; frames * PIX], vec![0u32; frames * PIX], vec![0u32; frames * PIX]);
        let mut seed = 7u32;
        let mut rnd = |m: u32| {
            seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            (seed >> 8) % m
        };
        for t in 0..frames {
            for y in 0..SIDE {
                for x in 0..SIDE {
                    let (i, d) = (t * PIX + y * SIDE + x, (y.abs_diff(64) + x.abs_diff(40)) as u32);
                    // A front a few pixels wide that moves out, in rows of two.
                    if d <= 6 * t as u32 && d + 9 > 6 * t as u32 && y % 2 == 0 {
                        fresh[i] = 1 + rnd(if x % 2 == 0 { 3000 } else { 20 });
                    }
                    if t > 0 && fresh[i - PIX] > 0 && rnd(3) == 0 {
                        abs[i] = 1 + rnd(fresh[i - PIX]);
                        exact[i] = u32::from(rnd(4) == 0) * (1 + rnd(5));
                    }
                }
            }
        }
        let l = Layers::of(frames, &fresh, &abs, &exact).expect("layers");
        assert!(l.exact.iter().filter(|&&v| v > 0).count() > 100 && l.most == [l.most[0], abs.iter().copied().max().unwrap().into(), 5]);
        assert_eq!(Layers::decode(&l.file().expect("a file")).expect("read back"), l);
        let none = Layers::of(frames, &fresh, &abs, &vec![0; frames * PIX]).expect("layers");
        assert_eq!((none.most[2], Layers::decode(&none.file().expect("a file")).expect("read back")), (1, none));
        // An exact state that is not abstract has no place in the file.
        exact[5 * PIX] = 1;
        assert!(Layers::of(frames, &fresh, &abs, &exact).is_err());
    }
}
