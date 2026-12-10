// THE PAPERS: the climb takes one night, dusk at 100 m, sunrise at the summit;
// every room's card is cut from the papers of its hour.

type Rgb = [number, number, number];

const rgb = (hex: string): Rgb => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16) / 255) as Rgb;
const css = (c: Rgb) => `rgb(${c.map((v) => Math.round(255 * v)).join(" ")})`;

/** The table the card lies on, the sky's top and foot, the far rock, the
 *  ground, its shade, the snow. */
const NAMES = ["table", "high", "low", "rock", "ground", "shade", "snow"] as const;
export type Papers = Record<(typeof NAMES)[number], Rgb>;

/** By level; between them, mixed. */
const HOURS: [number, string][] = [
  [1, "#ff7d5a #5b2a86 #ff9d66 #8a3a80 #33309a #1f1c66 #fff3e2"],
  [6, "#d13a74 #3a1f74 #ef5d83 #5a2a7c #4a4fd0 #2c2a86 #fff3ee"],
  [11, "#3346c7 #0d1140 #3b45b5 #242a78 #7a98ff #141b63 #f6f8ff"],
  [17, "#0b7f74 #04242f #1c9a86 #0d4c55 #5fdcb0 #04343c #f7fff6"],
  [22, "#5a4fcf #24206e #8f7df0 #4538a0 #b7a6ff #271a75 #fbf8ff"],
  [26, "#f58fbb #5640a8 #ffb0c4 #8f52b4 #ee5a97 #7d1c66 #fff5f7"],
  [31, "#ffd033 #ff8a5c #ffe78f #f2904f #dc4630 #a32a22 #fffdf2"],
];

const linear = (v: number) => (v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4);
const luminance = (c: Rgb) => 0.2126 * linear(c[0]) + 0.7152 * linear(c[1]) + 0.0722 * linear(c[2]);

export function papersOf(level: number): Papers {
  const i = Math.min(HOURS.length - 2, HOURS.findLastIndex(([at]) => at <= level));
  const [[a, from], [b, to]] = [HOURS[i], HOURS[i + 1]];
  const k = (level - a) / (b - a);
  const [x, y] = [from, to].map((s) => s.split(" ").map(rgb));
  return Object.fromEntries(NAMES.map((n, j) => [n, x[j].map((v, c) => Math.sqrt(v * v * (1 - k) + y[j][c] ** 2 * k))])) as Papers;
}

/** The colour of a level's table. */
export const table = (level: number) => css(papersOf(level).table);

/** The in-depth view's: none but its own. */
export const GRAY: Pick<Papers, "table" | "shade"> = { table: rgb("#19191c"), shade: rgb("#3a3a40") };

/** The page in the colours of `p`. */
export function lay(p: Pick<Papers, "table" | "shade">) {
  // Whichever reads better: 4.5 to 1 at least.
  const ink = luminance(p.table) > 0.179 ? "#0a0212" : "#ffffff";
  for (const [name, colour] of Object.entries({ table: css(p.table), ink, shade: css(p.shade) })) document.documentElement.style.setProperty(`--${name}`, colour);
  document.querySelector<HTMLMetaElement>("meta[name=theme-color]")!.content = css(p.table);
}

/** PICO-8's sixteen colours as the card's papers. */
export function swatch(p: Papers, pico: number[][]): Rgb[] {
  const own = pico.map((c) => c.map((v) => v / 255) as Rgb);
  const mix = (a: Rgb, b: Rgb, k: number) => a.map((v, i) => v + (b[i] - v) * k) as Rgb;
  const map: Partial<Record<number, Rgb>> = { 0: p.high, 1: p.shade, 2: mix(p.rock, p.high, 0.4), 5: p.rock, 6: mix(p.snow, p.ground, 0.28), 7: p.snow, 12: p.ground, 13: mix(p.ground, p.rock, 0.5) };
  return own.map((c, i) => map[i] ?? mix(c, p.ground, 0.12));
}
