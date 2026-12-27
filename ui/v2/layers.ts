// THE LAYERS AS THE PAGE DRAWS THEM, from a room's `LEVEL.layers`: per layer
// its largest count and per frame and pixel its colour index. The format and
// the model are src/site/layers.rs's, which this follows step for step: what
// it says, this does.

const SIDE = 128;
const PIX = SIDE * SIDE;
const VERSION = 1;

/** A layer's colour index + 1 per frame and pixel (frame `f`, pixel `p` at
 *  `f * PIX + p`), 0 where it is not lit. */
export type Indices = Uint16Array;

export interface Layers {
  frames: number;
  /** The largest count of C, A, E. */
  most: [number, number, number];
  /** F (the states reached first on each frame, indexed by C's `most`), C
   *  (reached so far), A (abstract), E (the last level's exact). */
  fresh: Indices;
  cumulative: Indices;
  abstractly: Indices;
  exact: Indices;
}

const view = new DataView(new ArrayBuffer(8));

/** fdlibm's log for x >= 1: `Math.log` in V8 and SpiderMonkey, here in every
 *  browser, so that the scales are the encoder's. */
function log(x: number): number {
  const [LN2_HI, LN2_LO] = [6.9314718036912381649e-1, 1.90821492927058770002e-10];
  const LG = [6.66666666666673513e-1, 3.999999999940941908e-1, 2.857142874366239149e-1, 2.222219843214978396e-1, 1.818357216161805012e-1, 1.531383769920937332e-1, 1.479819860511658591e-1];
  view.setFloat64(0, x);
  let hx = view.getInt32(0);
  let k = (hx >> 20) - 1023;
  hx &= 0xfffff;
  const i = (hx + 0x95f64) & 0x100000;
  view.setInt32(0, hx | (i ^ 0x3ff00000));
  k += i >> 20;
  const [f, dk] = [view.getFloat64(0) - 1, k];
  if ((0xfffff & (2 + hx)) < 3) {
    if (f === 0) return k === 0 ? 0 : dk * LN2_HI + dk * LN2_LO;
    const r = f * f * (0.5 - 0.33333333333333333 * f);
    return k === 0 ? f - r : dk * LN2_HI - (r - dk * LN2_LO - f);
  }
  const s = f / (2 + f);
  const z = s * s;
  const w = z * z;
  const r = z * (LG[0] + w * (LG[2] + w * (LG[4] + w * LG[6]))) + w * (LG[1] + w * (LG[3] + w * LG[5]));
  if (((hx - 0x6147a) | (0x6b851 - hx)) > 0) {
    const hfsq = 0.5 * f * f;
    return k === 0 ? f - (hfsq - s * (hfsq + r)) : dk * LN2_HI - (hfsq - (s * (hfsq + r) + dk * LN2_LO) - f);
  }
  return k === 0 ? f - s * (f - r) : dk * LN2_HI - (s * (f - r) - dk * LN2_LO - f);
}

/** A count's colour index (`Math.round`, exactly). */
function index(n: number, most: number): number {
  const x = most > 1 ? 255 * (log(n) / log(most)) : 255;
  const r = Math.floor(x);
  return r + (x - r >= 0.5 ? 1 : 0);
}

/** A layer's indices against its counts (layers.rs `Scale`). */
interface Scale {
  first: Float64Array;
  indices: Uint16Array;
  rank: Uint8Array;
}

function scale(most: number): Scale {
  const first = new Float64Array(257);
  first[256] = most + 1;
  for (let k = 0, lo = 1; k < 256; k++) {
    let hi = most + 1;
    while (lo < hi) {
      const mid = lo + Math.floor((hi - lo) / 2);
      if (index(mid, most) >= k) hi = mid;
      else lo = mid + 1;
    }
    first[k] = lo;
  }
  const indices = Uint16Array.from({ length: 256 }, (_, k) => k).filter((k) => first[k] < first[k + 1]);
  const rank = new Uint8Array(256).fill(255);
  indices.forEach((k, r) => (rank[k] = r));
  return { first, indices, rank };
}

const [MASK_LIMIT, LIMIT] = [60, 255];
/** 32768 / (n + 1.5). */
const RATE = Int32Array.from({ length: 256 }, (_, n) => Math.floor(65536 / (2 * n + 3)));

/** Adaptive probabilities (of a 1, in 1/65536ths) and how much each learned. */
class Probs {
  readonly p: Uint16Array;
  readonly n: Uint8Array;
  constructor(size: number) {
    this.p = new Uint16Array(size).fill(32768);
    this.n = new Uint8Array(size);
  }
}

/** LZMA's range decoder. */
class Decoder {
  private readonly b: Uint8Array;
  private pos: number;
  private code = 0;
  private range = 0xffffffff;
  constructor(b: Uint8Array, from: number) {
    [this.b, this.pos] = [b, from];
    for (let i = 0; i < 5; i++) this.code = ((this.code << 8) | this.next()) >>> 0;
  }
  private next(): number {
    return this.pos < this.b.length ? this.b[this.pos++] : (this.pos++, 0);
  }
  bit(m: Probs, i: number, limit: number): number {
    const p = m.p[i];
    const bound = (this.range >>> 16) * p;
    let bit: number;
    if (this.code < bound) {
      this.range = bound;
      bit = 1;
    } else {
      this.code -= bound;
      this.range -= bound;
      bit = 0;
    }
    while (this.range < 0x1000000) {
      this.range *= 256;
      this.code = this.code * 256 + this.next();
    }
    const n = m.n[i];
    const q = bit ? p + (((65536 - p) * RATE[n]) >> 15) : p - ((p * RATE[n]) >> 15);
    m.p[i] = q < 32 ? 32 : q > 65504 ? 65504 : q;
    if (n < limit) m.n[i] = n + 1;
    return bit;
  }
}

// The planes being decoded are padded, PAD pixels around and two frames
// before, so that a neighbour is one subtraction away.
const PAD = 3;
const W = SIDE + 2 * PAD;
const PLANE = W * W;
type At = [number, number, number];
const offset = ([dt, dy, dx]: At) => dt * PLANE + dy * W + dx;
const MASK = ([[0, 0, 1], [0, 1, 0], [0, 1, 1], [0, 1, -1], [0, 0, 2], [0, 2, 0], [1, 0, 0], [1, 0, 1], [1, 0, -1], [1, 1, 0], [1, -1, 0], [0, 1, 2], [0, 1, -2], [2, 0, 0], [0, 0, 3]] as At[]).map(offset);
const NOW: At[] = [[0, 0, 1], [0, 0, 2], [0, 0, 3], [0, 1, 0], [0, 2, 0], [0, 1, 1], [0, 1, -1], [0, 1, 2], [0, 1, -2], [0, 2, 1], [0, 2, -1], [0, 2, 2], [0, 2, -2], [0, 3, 0]];
const WIDE = [...NOW, ...Array.from({ length: 25 }, (_, i): At => [1, Math.floor(i / 5) - 2, (i % 5) - 2])].map(offset);
const NARROW = ([[0, 0, 1], [0, 0, 2], [0, 1, 0], [0, 2, 0], [0, 1, 1], [0, 1, -1], [1, 0, 0], [1, 0, 1], [1, 0, -1], [1, 1, 0], [1, -1, 0]] as At[]).map(offset);
/** The neighbours whose errors weigh (the first three twice); of the first
 *  six how many are lit, of the first two the errors' signs. */
const NEAR = ([[0, 0, 1], [0, 1, 0], [1, 0, 0], [0, 0, 2], [0, 1, 1], [0, 1, -1], [1, 0, 1], [1, 0, -1], [1, 1, 0], [1, -1, 0]] as At[]).map(offset);
const ONE = 4096;
const [CONTEXTS, CLASSES] = [16 * 4 * 4, 16];

/** Two steps an octave. */
function octaves(x: number): number {
  const l = 31 - Math.clz32(x | 1);
  return l === 0 ? 0 : 2 * l + ((x >> (l - 1)) & 1) - 1;
}

/** One layer's lit pixels and indices (+1, unpadded) where `may` (frame-major;
 *  null: everywhere); the mask's last context bit `extra`'s (null: whether the
 *  pixel was lit before). */
function layer(d: Decoder, frames: number, s: Scale, near: number[], weights: number[], may: Indices | null, extra: Indices | null): Indices {
  const mask = new Probs(1 << 16);
  const [zero, sign, cls, bits] = [new Probs(CONTEXTS), new Probs(9), new Probs(CONTEXTS * CLASSES), new Probs(CONTEXTS * CLASSES * CLASSES)];
  const total = (frames + 2) * PLANE;
  const ranks = new Uint8Array(total);
  const size = new Uint8Array(total);
  const sgn = new Int8Array(total);
  const before = new Uint8Array(PIX);
  const r = s.indices.length;
  const nn = near.length;
  const bias = weights[nn];
  const off = Int32Array.from(near);
  const w = Float64Array.from(weights.slice(0, nn));
  const mk = Int32Array.from(MASK);
  const [e0, e1, e2, e3, e4, e5, e6, e7, e8, e9] = NEAR;
  for (let t = 0; t < frames; t++)
    for (let y = 0; y < SIDE; y++) {
      const row = t * PIX + y * SIDE;
      for (let x = 0, i = (t + 2) * PLANE + (y + PAD) * W + PAD; x < SIDE; x++, i++) {
        const at = row + x;
        if (may !== null && may[at] === 0) continue;
        let c = (extra !== null ? extra[at] : before[at - t * PIX]) ? 1 << 15 : 0;
        for (let k = 0; k < 15; k++) if (ranks[i - mk[k]]) c |= 1 << k;
        if (!d.bit(mask, c, MASK_LIMIT)) continue;
        before[at - t * PIX] = 1;
        let sum = bias;
        for (let k = 0; k < nn; k++) sum += w[k] * ranks[i - off[k]];
        let pr = Math.floor((sum + ONE / 2) / ONE) - 1;
        pr = pr < 0 ? 0 : pr > r - 1 ? r - 1 : pr;
        const energy = 2 * (size[i - e0] + size[i - e1] + size[i - e2]) + size[i - e3] + size[i - e4] + size[i - e5] + size[i - e6] + size[i - e7] + size[i - e8] + size[i - e9];
        const lits = (ranks[i - e0] ? 1 : 0) + (ranks[i - e1] ? 1 : 0) + (ranks[i - e2] ? 1 : 0) + (ranks[i - e3] ? 1 : 0) + (ranks[i - e4] ? 1 : 0) + (ranks[i - e5] ? 1 : 0);
        const oc = octaves(energy + 1);
        const ctx = ((oc < 15 ? oc : 15) * 4 + (pr >= 8 ? 1 : 0) + (pr >= 24 ? 1 : 0) + (pr >= 64 ? 1 : 0)) * 4 + (lits > 2 ? 1 : 0) + (lits > 4 ? 1 : 0) + (lits > 5 ? 1 : 0);
        // The error, in -pr..=r-1-pr (layers.rs `residual`).
        const lo = -pr;
        const hi = r - 1 - pr;
        let e = 0;
        if (lo !== hi && !d.bit(zero, ctx, LIMIT)) {
          const neg = lo < 0 && hi > 0 ? d.bit(sign, (sgn[i - e0] + 1) * 3 + sgn[i - e1] + 1, LIMIT) : lo < 0 ? 1 : 0;
          const most = neg ? -lo : hi;
          let k = 0;
          while (2 << k <= most && d.bit(cls, ctx * CLASSES + (k < CLASSES - 1 ? k : CLASSES - 1), LIMIT)) k++;
          const top = most < (2 << k) - 1 ? most : (2 << k) - 1;
          let v = 1 << k;
          const base = (ctx * CLASSES + (k < CLASSES - 1 ? k : CLASSES - 1)) * CLASSES;
          for (let b = k - 1; b >= 0; b--) if (v + (1 << b) <= top && d.bit(bits, base + b, LIMIT)) v += 1 << b;
          e = neg ? -v : v;
        }
        ranks[i] = pr + e + 1;
        size[i] = e < 0 ? -e : e;
        sgn[i] = e < 0 ? -1 : e > 0 ? 1 : 0;
      }
    }
  const out = new Uint16Array(frames * PIX);
  const idx = s.indices;
  for (let t = 0, at = 0; t < frames; t++)
    for (let y = 0; y < SIDE; y++)
      for (let x = 0, i = (t + 2) * PLANE + (y + PAD) * W + PAD; x < SIDE; x++, i++, at++) if (ranks[i]) out[at] = idx[ranks[i] - 1] + 1;
  return out;
}

/** C's indices (+1) from F's (layers.rs `Coder::cumulative`). */
function cumulative(d: Decoder, frames: number, f: Indices, s: Scale, most: number): Indices {
  const probs = new Probs(64 * 8);
  const c = new Uint16Array(frames * PIX);
  const lo = new Float64Array(PIX);
  const hi = new Float64Array(PIX);
  const { first, indices, rank } = s;
  const last = indices.length - 1;
  for (let t = 0, i = 0; t < frames; t++)
    for (let p = 0; p < PIX; p++, i++) {
      if (f[i] === 0) {
        if (t > 0) c[i] = c[i - PIX];
        continue;
      }
      const k = f[i] - 1;
      const a = lo[p] + first[k];
      let z = hi[p] + first[k + 1] - 1;
      if (z > most) z = most;
      // (The indices of a and z, layers.rs' `Scale::of`: counted up from F's
      // and the frame before's, neither above a's.)
      let ra = t > 0 && c[i - PIX] ? rank[c[i - PIX] - 1] : rank[k];
      if (rank[k] > ra) ra = rank[k];
      while (ra < last && first[indices[ra + 1]] <= a) ra++;
      let rz = ra;
      while (rz < last && first[indices[rz + 1]] <= z) rz++;
      let from = a;
      let r = ra;
      while (r < rz) {
        const top = Math.min(first[indices[r] + 1] - 1, z);
        const share = Math.min(Math.floor((64 * (top + 1 - from)) / (z + 1 - from)), 63);
        if (d.bit(probs, share * 8 + Math.min(r - ra, 7), LIMIT)) break;
        from = top + 1;
        r++;
      }
      const j = indices[r];
      c[i] = j + 1;
      lo[p] = a > first[j] ? a : first[j];
      const h = first[j + 1] - 1;
      hi[p] = z < h ? z : h;
    }
  return c;
}

/** FNV-1a of the four layers. */
function checksum(all: Indices[]): number {
  let h = 0x811c9dc5;
  for (const l of all) for (let i = 0; i < l.length; i++) h = Math.imul(h ^ l[i], 0x01000193);
  return h >>> 0;
}

/** A `.layers` file's layers; it throws where the file is not one, or does
 *  not decode to what was written. */
export function decode(b: Uint8Array): Layers {
  let pos = 0;
  const next = () => {
    let [v, scale] = [0, 1];
    for (;;) {
      if (pos >= b.length) throw new Error("the layers' file ends early");
      const x = b[pos++];
      v += (x & 127) * scale;
      if (x < 128) return v;
      scale *= 128;
    }
  };
  if (next() !== VERSION) throw new Error(`the layers' file is not version ${VERSION}`);
  const frames = next();
  const most: [number, number, number] = [next(), next(), next()];
  const weights = [WIDE, WIDE, NARROW].map((n) =>
    Array.from({ length: n.length + 1 }, () => {
      const z = next();
      return z % 2 ? -(z + 1) / 2 : z / 2;
    }),
  );
  const sum = next();
  const scales = most.map(scale);
  const d = new Decoder(b, pos);
  const fresh = layer(d, frames, scales[0], WIDE, weights[0], null, null);
  const cum = cumulative(d, frames, fresh, scales[0], most[0]);
  const abstractly = layer(d, frames, scales[1], WIDE, weights[1], cum, fresh);
  const exact = layer(d, frames, scales[2], NARROW, weights[2], abstractly, fresh);
  if (checksum([fresh, cum, abstractly, exact]) !== sum) throw new Error("the layers' file decodes to other layers than were written");
  return { frames, most, fresh, cumulative: cum, abstractly, exact };
}
