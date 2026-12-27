// THE SITE'S RANGE CODER (src/site/coder.rs encodes): LZMA's decoder, each
// decision a bit with an adaptive probability. The layers (layers.ts) and the
// runs (code.ts) are decoded with it.

/** 32768 / (n + 1.5). */
const RATE = Int32Array.from({ length: 256 }, (_, n) => Math.floor(65536 / (2 * n + 3)));

/** Adaptive probabilities (of a 1, in 1/65536ths) and how much each learned. */
export class Probs {
  readonly p: Uint16Array;
  readonly n: Uint8Array;
  constructor(size: number) {
    this.p = new Uint16Array(size).fill(32768);
    this.n = new Uint8Array(size);
  }
}

/** LZMA's range decoder. */
export class Decoder {
  private readonly b: Uint8Array;
  private pos: number;
  private code = 0;
  private range = 0xffffffff;
  constructor(b: Uint8Array, from = 0) {
    [this.b, this.pos] = [b, from];
    for (let i = 0; i < 5; i++) this.code = ((this.code << 8) | this.next()) >>> 0;
  }
  /** The code was read to its end (a model other than its encoder's reads
   *  less of it, mostly). */
  done() {
    if (this.pos < this.b.length) throw new Error(`${this.pos} of ${this.b.length} bytes read: not this model's code`);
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
