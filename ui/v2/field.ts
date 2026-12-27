// WHAT THE SEARCH TRIED, per pixel and frame (src/site/heat.rs): the four
// layers of the in-depth view, as the colours they are drawn in.

import { binary, type Category } from "./data.ts";
import { decode, type Indices } from "./layers.ts";
import type { Route } from "./routes.ts";
import { SIDE } from "./screen.ts";

export const CELLS = SIDE * SIDE;

/** A layer: its colour index + 1 per frame and pixel (layers.ts), the
 *  largest count it was scaled to, and per pixel whether it is ever lit. */
export interface Layer {
  idx: Indices;
  most: number;
  ever: Uint8Array;
}

export interface Field {
  /** From the room's load to the record's exit. */
  frames: number;
  /** The states reached so far, the abstract ones, the exact ones, the runs. */
  layers: Layer[];
  /** The states reached first on each frame, on the scale of those so far. */
  fresh: Indices;
}

/** How far up its colours a count is, 0 to 1. */
export const up = (count: number, most: number) => (most > 1 ? Math.log(count) / Math.log(most) : 1);

function layer(idx: Indices, most: number): Layer {
  const ever = new Uint8Array(CELLS);
  // (Millions: hence the plain loops.)
  for (let at = 0; at < idx.length; ) for (let p = 0; p < CELLS; p++, at++) if (idx[at]) ever[p] = 1;
  return { idx, most, ever };
}

type Path = ([number, number] | null)[];

/** The pixel of a run on frame `f` of its replay: `path`'s, but where the
 *  screen is frozen. It then shows where the player was before; the exact layer,
 *  which every run is in, tells. */
function place({ layers }: Field, path: Path, f: number): [number, number] | null {
  const [at, was] = [path[f], path[f - 1]];
  if (!at || !was || at[0] !== was[0] || at[1] !== was[1]) return at;
  return path.slice(f, f + 4).find((p) => p && layers[2].idx[(f + 1) * CELLS + p[1] * SIDE + p[0]]) ?? at;
}

/** `exit`: the frame the record leaves on; `routes`: the sampled runs. */
export async function loadField(c: Category, level: number, exit: number, routes: Route[]): Promise<Field> {
  const l = decode(await binary(`${c}/${level}.layers`));
  if (l.frames !== exit + 1) throw new Error(`${c} ${level}: what the search tried ends on frame ${l.frames - 1}, the record on ${exit}`);
  const { frames } = l;
  const field: Field = { frames, fresh: l.fresh, layers: [layer(l.cumulative, l.most[0]), layer(l.abstractly, l.most[1]), layer(l.exact, l.most[2])] };
  const runs = new Uint32Array(CELLS * frames);
  // (A replay's first frame is the first after the load.)
  for (const { path } of routes)
    for (let f = 0; f < Math.min(path.length, exit); f++) {
      const [x, y] = place(field, path, f) ?? [-1, -1];
      if (x >= 0 && y >= 0 && x < SIDE && y < SIDE) runs[(f + 1) * CELLS + y * SIDE + x]++;
    }
  const most = runs.reduce((a, b) => Math.max(a, b), 1);
  field.layers.push(layer(Uint16Array.from(runs, (n) => (n ? Math.round(255 * up(n, most)) + 1 : 0)), most));
  return field;
}
