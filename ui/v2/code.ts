// THE RUNS, DECODED: the draw calls a real PICO-8 made and the other runs as
// fast, as src/site/code.rs encodes them (it says how; this follows it step
// by step). The site's range coder (coder.ts) under two models: a run's frames
// as edits of the frame before, a room's runs as paths through what they pass.

import { Decoder, Probs } from "./coder.ts";

/** Base64 (the JSON files') as bytes. */
export const bytesOf = (text: string) => Uint8Array.from(atob(text), (c) => c.charCodeAt(0));

/** How fast the probabilities settle (src/site/code.rs `LIMIT`). */
const LIMIT = 30;

/** A context: `tag` and its parts as base-16 digits. */
const key = (tag: number, ...parts: number[]) => parts.reduce((k, p) => k * 16 + p, tag);

/** A number's probabilities: is it 0, its sign, its length (unary), its digits. */
const [ZERO, SIGN, LEN, DIGITS, INT] = [0, 1, 2, 34, 154];

class Model {
  private readonly d: Decoder;
  private readonly bits = new Map<number, Probs>();
  private readonly ints = new Map<number, Probs>();

  constructor(d: Decoder) {
    this.d = d;
  }

  bit(key: number): number {
    let p = this.bits.get(key);
    if (!p) this.bits.set(key, (p = new Probs(1)));
    return this.d.bit(p, 0, LIMIT);
  }

  private int(key: number): Probs {
    let p = this.ints.get(key);
    if (!p) this.ints.set(key, (p = new Probs(INT)));
    return p;
  }

  uint(key: number): number {
    const p = this.int(key);
    let n = 0;
    while (this.d.bit(p, LEN + n, LIMIT)) if (++n >= 31) throw new Error("a number too long: not this model's code");
    let x = 1;
    for (let i = n - 1; i >= 0; i--) x = 2 * x + (n < 16 ? this.d.bit(p, DIGITS + (n * (n - 1)) / 2 + i, LIMIT) : this.d.bit(new Probs(1), 0, LIMIT));
    return x - 1;
  }

  sint(key: number): number {
    const p = this.int(key);
    if (!this.d.bit(p, ZERO, LIMIT)) return 0;
    const negative = this.d.bit(p, SIGN, LIMIT);
    const size = this.uint(key) + 1;
    return negative ? -size : size;
  }
}

// ------------------------------------------------------------------ frames

/** A draw call: its kind (`OPS`), its numbers (a sprite's four, flip 0 where
 *  it has none). */
type Call = number[];
const OPS = "rms<>pclt";
const ARITY = [5, 1, 4, 0, 0, 2, 4, 5, -1];
const [SPRITE, ENTER, LEAVE, CIRCLE, END] = [2, 3, 4, 6, 15];
const [COUNT, FROZEN, INSERT, CHANGED, GONE, MOVE, KIND, LENGTH, NEW] = [1, 2, 3, 4, 5, 6, 7, 8, 9];

const print = (c: Call) => OPS[c[0]] + c.slice(1, c[0] === SPRITE && c[4] === 0 ? 4 : c.length).join(",");
const sign = (v: number) => (v === 0 ? 0 : v > 0 ? 1 : 2);

/** How a call came to be: kept (0), new (2), moved by these changes. */
type How = 0 | 2 | number[];

class Frames {
  private last: Call[] = [];
  private how: How[] = [];
  private frozen = 0;
  private player: [number, number] | null = null;

  /** The next frame's calls (none: frozen, it draws nothing). */
  frame(m: Model): Call[] {
    this.frozen = m.bit(key(FROZEN, this.frozen));
    if (this.frozen) return [];
    const player = this.player;
    const calls: Call[] = [];
    const how: How[] = [];
    let [inside, kind, changedBefore] = [0, -1, 0];
    let circle: number[] | null = null;
    const push = (call: Call, h: How) => {
      if (call[0] === ENTER || call[0] === LEAVE) inside = Number(call[0] === ENTER);
      if (inside && call[0] === SPRITE) this.player = [call[2], call[3]];
      kind = call[0];
      calls.push(call);
      how.push(h);
    };
    for (let j = 0; j <= this.last.length; j++) {
      const k = j < this.last.length ? this.last[j][0] : END;
      for (let t = 0; m.bit(key(INSERT, k, inside, Number(t > 0))); t++) push(this.newCall(m, kind, inside, player), 2);
      if (j === this.last.length) break;
      const [was, h] = [this.last[j], this.how[j]];
      changedBefore = m.bit(key(CHANGED, k, inside, Array.isArray(h) ? 1 : h, changedBefore));
      if (!changedBefore) {
        push(was, 0);
        continue;
      }
      if (m.bit(key(GONE, k, inside))) continue;
      const chained = k === CIRCLE && inside;
      const by: number[] = [];
      for (let i = 1; i < was.length; i++) {
        const chain = chained ? (circle ? sign(circle[i - 1]) : 3) : 4;
        by.push(m.sint(key(MOVE, k, Math.min(i - 1, 7), inside, sign(Array.isArray(h) ? h[i - 1] : 0), chain)));
      }
      if (chained) circle = by;
      push(was.map((v, i) => (i ? v + by[i - 1] : v)), by);
    }
    [this.last, this.how] = [calls, how];
    return calls;
  }

  /** A call the frame before did not have. */
  private newCall(m: Model, kind: number, inside: number, player: [number, number] | null): Call {
    const op = m.uint(key(KIND, kind + 1));
    if (op >= ARITY.length) throw new Error("a draw call of no kind: not this model's code");
    const n = ARITY[op] >= 0 ? ARITY[op] : m.uint(key(LENGTH, op));
    if (n > 64) throw new Error("a draw call too long: not this model's code");
    const call = [op];
    for (let k = 0; k < n; k++) {
      const from = op === SPRITE && player && (k === 1 || k === 2) ? player[k - 1] : null;
      call.push((from ?? 0) + m.sint(key(NEW, op, Math.min(k, 7), inside, Number(from !== null))));
    }
    return call;
  }
}

function framesOf(m: Model): Call[][] {
  const n = m.uint(key(COUNT));
  if (n > 1 << 16) throw new Error(`${n} frames: not this model's code`);
  const s = new Frames();
  return Array.from({ length: n }, () => s.frame(m));
}

const text = (frame: Call[]) => frame.map(print).join(";");

/** A run's draw calls per frame (src/site/code.rs `frames`), "" where frozen. */
export function decodeFrames(bytes: Uint8Array): string[] {
  const d = new Decoder(bytes);
  const frames = framesOf(new Model(d));
  d.done();
  return frames.map(text);
}

// ------------------------------------------------------------------ routes

/** A frame of a run: where its player's sprite is drawn (64 more than it is),
 *  which sprite and hair colour (mod 16), 1 where it faces left (all 0: none
 *  drawn); its scene; its input (-1: before its first). */
export interface Look {
  x: number;
  y: number;
  sprite: number;
  colour: number;
  flip: number;
  scene: number;
  input: number;
}

/** A place: what is there, the ways runs went on from it (id, count; most
 *  taken first), the same by the place before. */
interface Node {
  look: Look;
  next: number[][];
  after: Map<number, number[][]>;
}

const [ROUTE, HEAD, PARTS, OFFER, PICK, ELSEWHERE, WHICH, FIRST, DX, DY, CHANGE, VALUE, LIKELY, SCENE, INPUT] = [10, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13];

function taken(ways: number[][], id: number) {
  let i = ways.findIndex((w) => w[0] === id);
  if (i < 0) i = ways.push([id, 0]) - 1;
  ways[i][1]++;
  for (; i > 0 && ways[i - 1][1] < ways[i][1]; i--) [ways[i - 1], ways[i]] = [ways[i], ways[i - 1]];
}

function pick(list: ArrayLike<number>, i: number): number {
  if (i >= list.length) throw new Error("a way that is not there: not this model's code");
  return list[i];
}

const byte = (v: number) => {
  if (v < 0 || v > 255) throw new Error("a number beyond a byte: not this model's code");
  return v;
};

/** A room's scenes (what a frame draws around the player) and its `count`
 *  runs, a look a frame (src/site/code.rs `routes`), sorted. */
export function decodeRoutes(bytes: Uint8Array, count: number): { scenes: string[]; runs: Look[][] } {
  const d = new Decoder(bytes);
  const m = new Model(d);
  const scenes = framesOf(m).map(text);
  const frames = m.uint(key(ROUTE, HEAD, 0));
  const start = m.uint(key(ROUTE, HEAD, 1));
  if (frames > 1 << 16 || start > frames || count >= 1 << 16) throw new Error("not this model's code");
  const at = Array.from({ length: frames }, () => ({ nodes: [] as Node[], scenes: [] as number[][] }));
  const first: number[][] = [];
  const runs: Look[][] = [];
  let before: number[] = [];
  for (let r = 0; r < count; r++) {
    const parts = r ? m.uint(key(ROUTE, PARTS)) : 0;
    if (parts > frames) throw new Error("a run that parts after its end: not this model's code");
    const path = before.slice(0, parts);
    const looks = runs[r - 1]?.slice(0, parts) ?? [];
    for (let f = parts; f < frames; f++) {
      const offered = r && f === parts ? [before[f]] : [];
      let got = -1;
      for (let order = 2; order >= 1 && got < 0; order--) {
        if (order === 2 && f < 2) continue;
        const from = f ? at[f - 1].nodes[path[f - 1]] : null;
        const list: number[] = [];
        for (const [w] of (order === 2 ? from!.after.get(path[f - 2]) : (from?.next ?? first)) ?? []) if (!offered.includes(w)) list.push(w);
        const n = list.length;
        if (!n) continue;
        if (m.bit(key(ROUTE, OFFER, order, Math.min(n, 3)))) got = pick(list, n > 1 ? m.uint(key(ROUTE, PICK, order, Math.min(n, 4))) : 0);
        else offered.push(...list);
      }
      const us = f ? looks[f - 1] : null;
      const moved = f > 1 ? [us!.x - looks[f - 2].x, us!.y - looks[f - 2].y] : [0, 0];
      // (The places not offered, the nearest first: sorted only when one is
      // taken. Those offered are distinct places of this frame.)
      const nodes = at[f].nodes;
      if (got < 0 && nodes.length > offered.length && m.bit(key(ROUTE, ELSEWHERE))) {
        const i = m.uint(key(ROUTE, WHICH));
        const sorted = new Int32Array(nodes.length - offered.length);
        for (let id = 0, k = 0; id < nodes.length; id++) {
          if (offered.includes(id)) continue;
          const { x, y, input } = nodes[id].look;
          sorted[k++] = (us ? Math.abs(x - us.x - moved[0]) + Math.abs(y - us.y - moved[1]) + Number(input !== us.input) : 0) * 65536 + id;
        }
        got = pick(sorted.sort(), i) & 0xffff;
      }
      if (got < 0) {
        const look = lookOf(m, us, moved, at[f].scenes, f >= start);
        if (look.scene >= scenes.length) throw new Error("a scene that is not there: not this model's code");
        got = at[f].nodes.push({ look, next: [], after: new Map() }) - 1;
      }
      const look = at[f].nodes[got].look;
      if (f) {
        const from = at[f - 1].nodes[path[f - 1]];
        taken(from.next, got);
        if (f > 1) {
          if (!from.after.has(path[f - 2])) from.after.set(path[f - 2], []);
          taken(from.after.get(path[f - 2])!, got);
        }
      } else taken(first, got);
      const seen = at[f].scenes.find((s) => s[0] === look.scene);
      if (seen) seen[1]++;
      else at[f].scenes.push([look.scene, 1]);
      path.push(got);
      looks.push(look);
    }
    before = path;
    runs.push(looks);
  }
  d.done();
  return { scenes, runs };
}

/** A frame no run was at, from the one before (`us`; none: the first) and how
 *  the player moved to it; `seen`: the frame's scenes, how many runs drew each. */
function lookOf(m: Model, us: Look | null, moved: number[], seen: number[][], input: boolean): Look {
  if (!us) {
    const [x, y, sprite, colour, flip] = [0, 1, 2, 3, 4].map((i) => byte(m.uint(key(ROUTE, FIRST, i))));
    return { x, y, sprite, colour, flip, scene: m.uint(key(ROUTE, FIRST, 5)), input: input ? byte(m.uint(key(ROUTE, FIRST, 6))) : -1 };
  }
  const x = byte(us.x + moved[0] + m.sint(key(ROUTE, DX, sign(moved[0]))));
  const y = byte(us.y + moved[1] + m.sint(key(ROUTE, DY, sign(moved[1]))));
  const [sprite, colour, flip] = ([2, 3, 4] as const).map((i) => (m.bit(key(ROUTE, CHANGE, i)) ? byte(m.uint(key(ROUTE, VALUE, i))) : [0, 0, us.sprite, us.colour, us.flip][i]));
  let likely: number[] | null = null;
  for (const s of seen) if (!likely || s[1] > likely[1]) likely = s;
  let scene = likely && m.bit(key(ROUTE, LIKELY)) ? likely[0] : -1;
  if (scene < 0) scene = us.scene + m.sint(key(ROUTE, SCENE));
  if (scene < 0) throw new Error("a scene before the first: not this model's code");
  const last = us.input >= 0 ? [1, us.input >> 4, us.input & 15] : [0, 0, 0];
  return { x, y, sprite, colour, flip, scene, input: input ? byte(m.uint(key(ROUTE, INPUT, ...last))) : -1 };
}
