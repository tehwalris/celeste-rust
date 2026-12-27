// The room at a frame, as the sheets its card is cut from: the far rock, the
// ground, the game's things, our player, the database's as a gray ghost.

import type { Run, Site } from "./data.ts";
import type { Sheet } from "./diorama.ts";
import { swatch, type Papers } from "./paper.ts";
import { CLEAR, COLOURS, SIDE, Screen, parse, type Call } from "./screen.ts";

/** A frozen frame draws nothing: the one before stays. */
const held = (draws: string[]): Call[][] => {
  let last: Call[] = [];
  return draws.map((d) => (d ? (last = parse(d)) : last));
};

/** Its sprites. */
const SMOKE = [29, 31];

export interface Frame {
  objects: Sheet;
  player: Sheet;
  ghost: Sheet;
  /** All that stands at the front. */
  front: Sheet;
}

/** A frame's calls that draw its player, and the rest. */
function part(calls: Call[]): { player: Call[]; rest: Call[] } {
  const [a, b] = ["<", ">"].map((m) => calls.findIndex((c) => c[0] === m));
  return a < 0 ? { player: [], rest: calls } : { player: calls.slice(a + 1, b), rest: [...calls.slice(0, a), ...calls.slice(b + 1)] };
}

export class Picture {
  /** The frame the run is out of the room (`stays`: its last, on the summit's
   *  flag), and the other is too. */
  readonly end: number;
  readonly far: Sheet;
  readonly ground: Sheet;
  /** Where its player is, frame by frame: its sprite's middle. */
  readonly path: [number, number][] = [];
  private readonly run: ReturnType<typeof part>[];
  private readonly ghost: Call[][];
  private readonly screen: Screen;

  /** `run`, and `other` as its ghost; `stays`: they end in the room. */
  constructor(site: Site, level: number, papers: Papers, run: Run, other: Run | null, stays: boolean) {
    this.screen = new Screen(site.art, site.rooms[level - 1]);
    this.run = held(run.draws).map(part);
    for (const { player } of this.run) {
      const body = player.findLast((c) => c[0] === "s");
      this.path.push(body ? [body[2] + 4, body[3] + 4] : (this.path.at(-1) ?? [0, 0]));
    }
    // (The database's run is told by its player's calls alone.)
    this.ghost = held(other?.draws ?? []).map((calls) => (calls[0]?.[0] === "r" ? part(calls).player : calls));
    this.end = Math.max(this.run.length, this.ghost.length) - Number(stays);
    const colours = swatch(papers, COLOURS);
    this.far = this.cut([["m", 4]], colours);
    this.ground = this.cut([["m", 2], ["m", 8]], colours);
  }

  /** What `calls` draw, in `colours` (0 to 1); `gray`: as a ghost. */
  private cut(calls: Call[], colours?: number[][], gray = false): Sheet {
    const px = this.screen.draw(calls).px;
    const out = new Uint8Array(4 * px.length);
    px.forEach((c, i) => {
      if (c === CLEAR) return;
      const [r, g, b] = colours ? colours[c & 15].map((v) => 255 * v) : COLOURS[c & 15];
      const y = 120 + 0.5 * (0.3 * r + 0.59 * g + 0.11 * b);
      out.set(gray ? [y, y, y, 255] : [r, g, b, 255], 4 * i);
    });
    return out;
  }

  /** Frame `f`, from the room's load; `smoke`: with the game's. */
  at(f: number, smoke = true): Frame {
    const { player: calls, rest } = this.run[Math.min(f, this.run.length - 1)];
    // The first call fills the sky; the tiles are sheets of their own.
    const objects = this.cut(rest.slice(1).filter((c) => c[0] !== "m" && (smoke || c[0] !== "s" || c[1] < SMOKE[0] || c[1] > SMOKE[1])));
    const player = this.cut(f < this.run.length ? calls : []);
    const ghost = this.cut(this.ghost[f] ?? [], undefined, true);
    const front = this.ground.slice();
    for (let i = 3; i < front.length; i += 4) front[i] = Math.max(front[i], objects[i], player[i]);
    return { objects, player, ghost, front };
  }
}

/** A whole room flat: the map's picture. */
export function flat(site: Site, level: number, poster: string | undefined, papers: Papers): ImageData {
  const calls = parse(poster ?? "r0,0,127,127,0;m4;m2;m8");
  const paper = swatch(papers, COLOURS);
  const image = new ImageData(SIDE, SIDE);
  const screen = new Screen(site.art, site.rooms[level - 1]);
  const tiles = screen.draw([["m", 4], ["m", 2], ["m", 8]]).px.slice();
  const things = screen.draw(calls.filter((c, i) => i && c[0] !== "m")).px;
  for (let i = 0; i < tiles.length; i++) {
    const k = Math.min(1, Math.max(0, Math.floor(i / SIDE) / SIDE + ((i % SIDE) + Math.floor(i / SIDE)) % 2 * 0.12 - 0.06));
    const sky = papers.high.map((v, j) => v + (papers.low[j] - v) * k);
    const c = things[i] !== CLEAR ? COLOURS[things[i] & 15].map((v) => v / 255) : tiles[i] !== CLEAR ? paper[tiles[i] & 15] : sky;
    image.data.set([...c.map((v) => 255 * v), 255], 4 * i);
  }
  return image;
}
