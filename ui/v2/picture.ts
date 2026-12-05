// The room at a frame: our run as the game drew it, the database's player as a
// gray ghost, and what the search tried.

import type { Heat, Replay, Site } from "./data.ts";
import { CLEAR, COLOURS, SIDE, Screen, bytes, parse, type Call } from "./screen.ts";

/** A frozen frame draws nothing: the one before stays. */
const held = (draws: string[]): Call[][] => {
  let last: Call[] = [];
  return draws.map((d) => (d ? (last = parse(d)) : last));
};

/** The game's clouds and snow, which it scatters at random and the replay
 *  leaves out: the same ones every time, so that any frame can be drawn. */
const random = (i: number) => Math.abs(Math.sin(i * 12.9898) * 43758.5453) % 1;
const clouds = (f: number, pink: boolean): Call[] =>
  Array.from({ length: 17 }, (_, i) => {
    const w = 32 + 32 * random(i);
    const x = Math.floor((random(i + 20) * 128 + (1 + 4 * random(i + 40)) * f) % (128 + w)) - Math.floor(w);
    const y = Math.floor(random(i + 60) * 120);
    return ["r", x, y, x + Math.floor(w), y + Math.floor(4 + (1 - w / 64) * 12), pink ? 14 : 1];
  });
const snow = (f: number): Call[] =>
  Array.from({ length: 25 }, (_, i) => {
    const speed = 0.25 + 5 * random(i + 80);
    const x = Math.floor((random(i + 110) * 132 + speed * f) % 132) - 4;
    const y = Math.floor(random(i + 140) * 128 + 3 * Math.sin(speed * f * 0.05 + i));
    const size = random(i + 170) > 0.8 ? 1 : 0;
    return ["r", x, y, x + size, y + size, 6 + (i % 2)];
  });

const [BLUE, ORANGE] = [COLOURS[12], COLOURS[9]];

export class Picture {
  /** The frame both runs are out of the room. */
  readonly end: number;
  private readonly ours: { all: Call[]; room: Call[]; player: Call[] }[];
  private readonly theirs: Call[][];
  private readonly layers: { all: Screen; player: Screen; ghost: Screen };
  private heat: { reached: Uint8Array; pace: Uint8Array } | null = null;
  private readonly onPace = new Uint8Array(SIDE * SIDE);

  constructor(site: Site, level: number, replay: Replay) {
    this.ours = held(replay.ours.draws).map((all) => {
      const [a, b] = ["<", ">"].map((m) => Math.max(0, all.findIndex((c) => c[0] === m)));
      return { all, room: [...all.slice(0, a), ...all.slice(b)], player: all.slice(a, b) };
    });
    this.theirs = held(replay.record?.draws ?? []);
    this.end = Math.max(this.ours.length, this.theirs.length);
    const screen = () => new Screen(site.art, site.rooms[level - 1]);
    this.layers = { all: screen(), player: screen(), ghost: screen() };
  }

  set tried(h: Heat | null) {
    this.heat = h && { reached: bytes(h.reached), pace: bytes(h.on_pace) };
  }

  /** Frame `f`, from the room's load. */
  paint(f: number, image: ImageData) {
    const gone = f >= this.ours.length;
    const our = this.ours[Math.min(f, this.ours.length - 1)];
    // The first call fills the sky.
    const [sky, ...room] = gone ? our.room : our.all;
    const all = this.layers.all.draw(this.heat ? [sky, ...room] : [sky, ...clouds(f, sky?.[5] === 2), ...room, ...snow(f)]).px;
    const player = this.layers.player.draw(gone ? [] : our.player).px;
    const ghost = this.layers.ghost.draw(this.theirs[f] ?? []).px;
    // The search counts the room's first frame 1. Past frames' places on pace
    // stay, as the trail that leads here.
    const now = f + 1;
    if (this.heat) {
      this.onPace.fill(0);
      const p = this.heat.pace;
      for (let i = 0; i < p.length; i += 4) {
        const at = p[i + 1] * SIDE + p[i];
        if (p[i + 2] <= now) this.onPace[at] = Math.max(this.onPace[at], now <= p[i + 3] ? 2 : 1);
      }
    }
    for (let i = 0; i < all.length; i++) {
      let [r, g, b] = COLOURS[all[i] & 15];
      const mix = ([x, y, z]: number[], a: number) => ([r, g, b] = [r + (x - r) * a, g + (y - g) * a, b + (z - b) * a]);
      if (this.heat && player[i] === CLEAR) {
        const dim = 0.4 * (0.3 * r + 0.59 * g + 0.11 * b);
        [r, g, b] = [dim, dim, dim];
        const first = this.heat.reached[i];
        // The newest the brightest.
        if (first && first <= now) mix(BLUE, 0.35 + 0.5 * 0.85 ** (now - first));
        if (this.onPace[i]) mix(ORANGE, this.onPace[i] === 2 ? 1 : 0.75);
      }
      if (ghost[i] !== CLEAR && player[i] === CLEAR) {
        const c = COLOURS[ghost[i]];
        const gray = 110 + 0.5 * (0.3 * c[0] + 0.59 * c[1] + 0.11 * c[2]);
        mix([gray, gray, gray * 1.05], 0.85);
      }
      image.data.set([r, g, b, 255], 4 * i);
    }
  }
}
