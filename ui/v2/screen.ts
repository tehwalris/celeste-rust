// A PICO-8 screen: 128x128 palette colours, drawn by the calls the game made
// on a real one (src/tools/draws.rs names them).

export const SIDE = 128;

/** PICO-8's sixteen colours, `[r, g, b]`. */
export const COLOURS = ["000000", "1d2b53", "7e2553", "008751", "ab5236", "5f574f", "c2c3c7", "fff1e8", "ff004d", "ffa300", "ffec27", "00e436", "29adff", "83769c", "ff77a8", "ffccaa"].map((h) => [0, 2, 4].map((i) => parseInt(h.slice(i, i + 2), 16)));

/** No call has drawn here. */
export const CLEAR = 255;

/** The sprite sheet (a colour per pixel, 128 a row) and the tiles' flags. */
export interface Art {
  sheet: Uint8Array;
  flags: number[];
}

/** One call: its letter, its numbers. */
export type Call = [string, ...number[]];

export const parse = (frame: string): Call[] => (frame ? frame.split(";").map((c) => [c[0], ...(c.length > 1 ? c.slice(1).split(",").map(Number) : [])]) : []);

/** Two hex digits a byte. */
export const bytes = (hex: string) => Uint8Array.from({ length: hex.length / 2 }, (_, i) => parseInt(hex.slice(2 * i, 2 * i + 2), 16));

export class Screen {
  readonly px = new Uint8Array(SIDE * SIDE);
  private readonly pal = new Uint8Array(16);
  private readonly art: Art;
  private readonly tiles: Uint8Array;

  /** `tiles`: the room's 16x16. */
  constructor(art: Art, tiles: Uint8Array) {
    this.art = art;
    this.tiles = tiles;
  }

  /** Nothing but `calls`. */
  draw(calls: Call[]): this {
    this.px.fill(CLEAR);
    this.pal.forEach((_, i) => (this.pal[i] = i));
    for (const call of calls) {
      const [op, a, b, c, d, e] = call;
      if (op === "s") this.sprite(a, b, c, d);
      else if (op === "m") this.tiles.forEach((t, i) => t && this.art.flags[t] & a && this.sprite(t, (i % 16) * 8, (i >> 4) * 8));
      // The game's lines are all vertical.
      else if (op === "r" || op === "l") this.rect(a, b, c, d, e);
      else if (op === "c") this.disc(a, b, c, d);
      else if (op === "p") this.pal[a] = b & 15;
      else if (op === "t") (call.slice(4) as number[]).forEach((mask, i) => this.glyph(mask, a + 4 * i, b, c));
    }
    return this;
  }

  private put(x: number, y: number, c: number) {
    if (x >= 0 && y >= 0 && x < SIDE && y < SIDE) this.px[y * SIDE + x] = this.pal[c & 15];
  }

  private sprite(n: number, x: number, y: number, flip = 0) {
    const at = (n >> 4) * 8 * SIDE + (n & 15) * 8;
    for (let i = 0; i < 64; i++) {
      const [u, v] = [i & 7, i >> 3];
      const c = this.art.sheet[at + v * SIDE + u];
      if (c) this.put(x + (flip & 1 ? 7 - u : u), y + (flip & 2 ? 7 - v : v), c);
    }
  }

  private rect(x0: number, y0: number, x1: number, y1: number, c: number) {
    for (let y = Math.max(0, y0); y <= Math.min(SIDE - 1, y1); y++) for (let x = Math.max(0, x0); x <= Math.min(SIDE - 1, x1); x++) this.put(x, y, c);
  }

  /** Radius 1 or 2: a square less its corners. */
  private disc(x: number, y: number, r: number, c: number) {
    for (let v = -r; v <= r; v++) for (let u = -r; u <= r; u++) if (Math.abs(u) + Math.abs(v) < 2 * r) this.put(x + u, y + v, c);
  }

  private glyph(mask: number, x: number, y: number, c: number) {
    for (let i = 0; i < 15; i++) if ((mask >> i) & 1) this.put(x + (i % 3), y + Math.floor(i / 3), c);
  }

  /** As `draws::Frame::screen`: `h * 33 + w` over the screen's little-endian
   *  words (two pixels a byte, the left one low). */
  hash(): string {
    let h = 0;
    for (let i = 0; i < this.px.length; i += 8) {
      let w = 0;
      for (let k = 0; k < 8; k++) w |= this.px[i + k] << (4 * k);
      h = (Math.imul(h, 33) + w) | 0;
    }
    return (h >>> 0).toString(16).padStart(8, "0");
  }
}
