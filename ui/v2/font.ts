// THE DISPLAY FACE: every letter a sheet of card, 11 cells tall, with a few
// knife cuts. Made here, cut by cut, into a font the page sets real text in.

/** Per character its width in cells (9 unless given), then its cuts: x, y,
 *  width, height, a hex digit each. */
const CUTS: Record<string, string> = {
  A: "0011 8011 4313 4813", B: "8011 8a11 8511 4212 4712", C: "0011 8011 0a11 8a11 4551", D: "8011 8a11 4315", E: "4351 4751", F: "4351 4754",
  G: "0011 8011 0a11 8a11 4451 4413", H: "4014 4714", I: "w4", J: "0046 0a11 8a11", K: "4014 4714 7521", L: "5048", M: "wd 4318 8318", N: "3417 5017",
  O: "0011 8011 0a11 8a11 4315", P: "8011 8511 4212 4655", Q: "0011 8011 0a11 4315 6912", R: "8011 7521 4212 4714", S: "0011 8011 0a11 8a11 4351 0751",
  T: "0437 6437", U: "4017 0a11 8a11", V: "4016 0a21 7a21 0911 8911", W: "wd 4018 8018 0a11 ca11", X: "4014 4714 0521 7521", Y: "4014 0734 6734", Z: "0351 4751",
  0: "4315", 1: "w5 0328", 2: "8011 0351 4751", 3: "8511 0351 0751", 4: "4014 0744", 5: "4351 0751", 6: "4351 4712", 7: "0447", 8: "0511 8511 4212 4712", 9: "4212 0751",
  "%": "wb 1122 8822 4033 9023 4321 8331 0461 8431 0551 7541 0641 6651 0731 5721 0823 4833", ".": "w3 0038", ",": "w3 0038 0a21", "?": "8011 0351 0644 5544 0841", "'": "w3 0338", "’": "w3 0338", ":": "w3 0032 0533 0a31", "-": "w5 0054 0754", "−": "w5 0054 0754", "+": "0034 6034 0734 6734", "!": "w4 0841", " ": "w4 004b",
};
const ROWS = 11;
/** Font units: a cell, between letters. */
const [CELL, GAP] = [64, 34];

type Point = [number, number];

/** A letter's outlines: the edges of its card, traced, each corner a little
 *  off, as a hand cuts it. */
function outlines(code: number, cuts: string): { wide: number; loops: Point[][] } {
  const parts = cuts.split(" ").map((p) => (p[0] === "w" ? parseInt(p[1], 16) : [...p].map((c) => parseInt(c, 16))));
  const wide = typeof parts[0] === "number" ? parts[0] : 9;
  const paper = (x: number, y: number) => x >= 0 && y >= 0 && x < wide && y < ROWS && !parts.some((p) => typeof p !== "number" && x >= p[0] && x < p[0] + p[2] && y >= p[1] && y < p[1] + p[3]);
  // Each edge by where it starts, the card on its right (y down).
  const edges = new Map<string, Point>();
  for (let y = 0; y < ROWS; y++)
    for (let x = 0; x < wide; x++) {
      if (!paper(x, y)) continue;
      if (!paper(x, y - 1)) edges.set(`${x},${y}`, [x + 1, y]);
      if (!paper(x + 1, y)) edges.set(`${x + 1},${y}`, [x + 1, y + 1]);
      if (!paper(x, y + 1)) edges.set(`${x + 1},${y + 1}`, [x, y + 1]);
      if (!paper(x - 1, y)) edges.set(`${x},${y + 1}`, [x, y]);
    }
  const off = (x: number, y: number) => Math.round((Math.abs(Math.sin(x * 127.1 + y * 311.7 + code * 74.7) * 43758.5) % 1) * 22 - 11);
  const loops: Point[][] = [];
  while (edges.size) {
    const loop: Point[] = [];
    for (let at = edges.keys().next().value!.split(",").map(Number) as Point; edges.has(`${at}`); ) {
      const to = edges.get(`${at}`)!;
      edges.delete(`${at}`);
      loop.push(at);
      at = to;
    }
    const turn = (p: Point[], i: number) => {
      const [[ax, ay], [x, y], [bx, by]] = [p.at(i - 1)!, p[i], p[(i + 1) % p.length]];
      return { way: Math.sign((x - ax) * (by - y) - (y - ay) * (bx - x)), short: Math.abs(x - ax + y - ay) === 1 && Math.abs(bx - x + by - y) === 1 };
    };
    const bends = loop.filter((_, i) => turn(loop, i).way);
    // A cell cut off a corner is one cut across it.
    const corners = bends.filter((_, i) => { const t = turn(bends, i); return t.way > 0 || !t.short; });
    loops.push(corners.map(([x, y]) => [GAP / 2 + x * CELL + off(x, y), (ROWS - y) * CELL + off(y + 50, x)]));
  }
  return { wide, loops };
}

/** Big-endian bytes: `put(size, value)`. */
class Bytes {
  readonly b: number[] = [];
  put(size: number, ...values: number[]): this {
    for (const v of values) for (let i = size - 1; i >= 0; i--) this.b.push(Math.floor(v / 256 ** i) & 255);
    return this;
  }
  pad(): this {
    while (this.b.length % 4) this.b.push(0);
    return this;
  }
}
const w = () => new Bytes();

/** The font file (TrueType). */
function fontFile(): ArrayBuffer {
  // Glyph 0 is the missing one; small letters are the capitals.
  const chars = Object.keys(CUTS).map((c) => c.codePointAt(0)!).sort((a, b) => a - b);
  const shapes = chars.map((c) => outlines(c, CUTS[String.fromCodePoint(c)]));
  const pairs = chars.flatMap((c, i): Point[] => (c > 64 && c < 91 ? [[c, i + 1], [c + 32, i + 1]] : [[c, i + 1]])).sort((a, b) => a[0] - b[0]);
  const advance = (s: { wide: number }) => s.wide * CELL + GAP;
  const [glyf, loca, hmtx] = [w(), w().put(4, 0), w().put(2, 500, 0)];
  let [points, contours] = [4, 1];
  loca.put(4, 0);
  for (const s of shapes) {
    const all = s.loops.flat();
    if (all.length) {
      const [xs, ys] = [all.map((p) => p[0]), all.map((p) => p[1])];
      glyf.put(2, s.loops.length, Math.min(...xs), Math.min(...ys), Math.max(...xs), Math.max(...ys));
      let end = -1;
      for (const l of s.loops) glyf.put(2, (end += l.length));
      glyf.put(2, 0);
      for (const _ of all) glyf.put(1, 1);
      for (const v of [xs, ys]) v.forEach((x, i) => glyf.put(2, x - (v[i - 1] ?? 0)));
      glyf.pad();
      points = Math.max(points, all.length);
      contours = Math.max(contours, s.loops.length);
    }
    loca.put(4, glyf.b.length);
    hmtx.put(2, advance(s), Math.min(GAP / 2, ...all.map((p) => p[0])));
  }
  const n = shapes.length + 1;
  const [top, low, most] = [ROWS * CELL + 60, -60, Math.max(500, ...shapes.map(advance))];
  const segments = [...pairs, [0xffff, 0] as Point];
  const s2 = segments.length * 2;
  const log = Math.floor(Math.log2(segments.length));
  const map = w().put(2, 4, 16 + 4 * s2, 0, s2, 2 ** (log + 1), log, s2 - 2 ** (log + 1)).put(2, ...segments.map((p) => p[0]), 0, ...segments.map((p) => p[0]), ...segments.map(([c, g]) => (c === 0xffff ? 1 : g - c)), ...segments.map(() => 0));
  const name = [..."Cut"].flatMap((c) => [0, c.charCodeAt(0)]);
  const tables: [string, Bytes][] = [
    ["OS/2", w().put(2, 3, 400, 900, 5, 0, 300, 300, 0, 0, 300, 300, 0, 0, 50, 300, 0).put(1, ...Array(10).fill(0)).put(4, 1, 0, 0, 0).put(1, 32, 32, 32, 32).put(2, 64, 32, 0x2212, top, low, 0, top, -low).put(4, 1, 0).put(2, ROWS * CELL, ROWS * CELL, 0, 32, 1)],
    ["cmap", (() => { const b = w().put(2, 0, 1, 3, 1).put(4, 12); b.b.push(...map.b); return b; })()],
    ["glyf", glyf],
    ["head", w().put(4, 0x10000, 0x10000, 0, 0x5f0f3cf5).put(2, 3, 1000).put(4, 0, 0, 0, 0).put(2, 0, low, most, top, 0, 8, 2, 1, 0)],
    ["hhea", w().put(4, 0x10000).put(2, top, low, 0, most, 0, 0, most, 1, 0, 0, 0, 0, 0, 0, 0, n)],
    ["hmtx", hmtx],
    ["loca", loca],
    ["maxp", w().put(4, 0x10000).put(2, n, points, contours, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0)],
    ["name", (() => { const b = w().put(2, 0, 2, 30, 3, 1, 0x409, 1, 6, 0, 3, 1, 0x409, 4, 6, 0); b.b.push(...name); return b; })()],
    ["post", w().put(4, 0x30000, 0).put(2, -100, 50).put(4, 0, 0, 0, 0, 0)],
  ];
  const file = w().put(4, 0x10000).put(2, tables.length, 128, 3, tables.length * 16 - 128);
  let at = 12 + 16 * tables.length;
  for (const [tag, t] of tables) {
    file.put(1, ...[...tag].map((c) => c.charCodeAt(0))).put(4, 0, at, t.b.length);
    at += t.pad().b.length;
  }
  for (const [, t] of tables) for (const x of t.b) file.b.push(x);
  return Uint8Array.from(file.b).buffer;
}

/** The face `Cut`, there to set text in once this resolves. */
export async function loadFont() {
  document.fonts.add(await new FontFace("Cut", fontFile()).load());
}
