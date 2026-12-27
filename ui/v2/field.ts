// WHAT THE SEARCH TRIED, as counts per pixel and frame (src/site/heat.rs): the
// four layers of the in-depth view.

import { gunzip, type Category } from "./data.ts";
import type { Route } from "./routes.ts";
import { SIDE } from "./screen.ts";

export const CELLS = SIDE * SIDE;

/** A count per pixel and frame: frame `f` of pixel `p` at `p * frames + f`. */
export type Counts = Uint32Array;

/** A layer's counts, the largest of them, and per pixel the largest. */
export interface Layer {
  counts: Counts;
  most: number;
  ever: Uint32Array;
}

export interface Field {
  /** From the room's load to the record's exit. */
  frames: number;
  /** The states reached so far, the abstract ones, the exact ones, the runs. */
  layers: Layer[];
  /** The states reached first on each frame. */
  fresh: Counts;
  /** The states exact at the search's first level, where the last is another. */
  first: Counts | null;
}

/** A file's counts, one kind after the other: seven bits a byte, the low ones
 *  first, 128 more on all but a number's last. */
async function counts(file: string, frames: number): Promise<Counts[]> {
  const raw = await gunzip(file);
  const out: Counts[] = [];
  for (let i = 0; i < raw.length; ) {
    const c = new Uint32Array(CELLS * frames);
    for (let at = 0; at < c.length; at++) {
      let [v, shift, b] = [0, 0, 0];
      do {
        b = raw[i++];
        v |= (b & 127) << shift;
        shift += 7;
      } while (b & 128);
      c[at] = v;
    }
    out.push(c);
  }
  return out;
}

/** Per frame all that was so far. */
function soFar(fresh: Counts, frames: number): Counts {
  const out = fresh.slice();
  for (let p = 0, at = 0; p < CELLS; p++) for (let f = 0, sum = 0; f < frames; f++, at++) out[at] = sum += out[at];
  return out;
}

function layer(counts: Counts, frames: number): Layer {
  const ever = new Uint32Array(CELLS);
  // (Millions: hence the plain loops.)
  for (let p = 0, at = 0; p < CELLS; p++) for (let f = 0; f < frames; f++, at++) if (counts[at] > ever[p]) ever[p] = counts[at];
  return { counts, most: ever.reduce((a, b) => Math.max(a, b), 1), ever };
}

type Path = ([number, number] | null)[];

/** The pixel of a run on frame `f` of its replay: `path`'s, but where the
 *  screen is frozen. It then shows where the player was before; the exact layer,
 *  which every run is in, tells. */
function place({ frames, layers }: Field, path: Path, f: number): [number, number] | null {
  const [at, was] = [path[f], path[f - 1]];
  if (!at || !was || at[0] !== was[0] || at[1] !== was[1]) return at;
  return path.slice(f, f + 4).find((p) => p && layers[2].counts[(p[1] * SIDE + p[0]) * frames + f + 1]) ?? at;
}

/** `exit`: the frame the record leaves on; `routes`: the sampled runs. */
export async function loadField(c: Category, level: number, exit: number, routes: Route[]): Promise<Field> {
  const frames = exit + 1;
  const [fresh, abstract, ...exact] = await counts(`${c}/${level}.field.gz`, frames);
  const runs = new Uint32Array(CELLS * frames);
  // (A replay's first frame is the first after the load.)
  const field = { frames, fresh, first: exact.length > 1 ? exact[0] : null, layers: [soFar(fresh, frames), abstract, exact.at(-1)!].map((l) => layer(l, frames)) };
  for (const { path } of routes)
    for (let f = 0; f < Math.min(path.length, exit); f++) {
      const [x, y] = place(field, path, f) ?? [-1, -1];
      if (x >= 0 && y >= 0 && x < SIDE && y < SIDE) runs[(y * SIDE + x) * frames + f + 1]++;
    }
  field.layers.push(layer(runs, frames));
  return field;
}
