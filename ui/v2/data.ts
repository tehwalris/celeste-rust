// The site's data (`rewrite site`, src/site/mod.rs): its types, its fetches.

import { bytesOf, decodeFrames } from "./code.ts";
import { bytes, type Art } from "./screen.ts";
import type { categories } from "./text.ts";

export type Category = (typeof categories)[number]["id"];

/** A TAS, its length as the community counts it, what each frame draws. */
export interface Run {
  tas: string;
  frames: number;
  draws: string[];
}

export interface Replay {
  /** Frames before the player's first: the clock is 0 there. */
  start: number;
  /** How the room ends: its player leaves it, or at the summit touches the
   *  flag, on the run's last frame (src/site/mod.rs `Goal`; none: `exit`). */
  goal?: "exit" | "flag";
  ours: Run;
  record: Run | null;
  /** The frames the database lists for its run (null: none, as at the summit). */
  listed?: number | null;
}

/** What the search tried (src/site/heat.rs `Heat`, of which the page reads
 *  this), per frame from the room's load: the states first reached, the
 *  abstract ones; per level of the search the exact ones. */
export interface Heat {
  frames: number;
  reached: number[];
  abstractly: number[];
  levels: { exact: number[] }[];
}

/** A run in the index: its frames, the database's, whether what the search
 *  tried is there, how many other runs as fast are, the draw calls of its
 *  first frame. */
export interface Entry {
  frames: number;
  record: number | null;
  tried: boolean;
  routes: number;
  poster: string;
}

export interface Site {
  art: Art;
  rooms: Uint8Array[];
  /** The levels with a strawberry: 100% plays the others as any% does. */
  berries: Set<number>;
  runs: Partial<Record<Category, Record<number, Entry>>>;
}

/** The files inside the page, if it is one file (`v2/one.mjs`): a gzipped
 *  archive in base64, each file its name's length (2 bytes), its name, its
 *  length (4 bytes), itself; what it lacks is fetched beside it. */
const inside: Promise<Map<string, Uint8Array<ArrayBuffer>>> | null = (() => {
  const text = document.getElementById("data")?.textContent;
  if (!text) return null;
  const zipped = Uint8Array.from(atob(text), (c) => c.charCodeAt(0));
  return new Response(new Blob([zipped]).stream().pipeThrough(new DecompressionStream("gzip"))).arrayBuffer().then((buffer) => {
    const [all, view, files] = [new Uint8Array(buffer), new DataView(buffer), new Map<string, Uint8Array<ArrayBuffer>>()];
    for (let at = 0; at < all.length; ) {
      const name = new TextDecoder().decode(all.subarray(at + 2, (at += 2 + view.getUint16(at))));
      files.set(name, all.subarray(at + 4, (at += 4 + view.getUint32(at))));
    }
    return files;
  });
})();

async function get(file: string): Promise<Response> {
  const own = (await inside)?.get(file);
  if (own) return new Response(own);
  const r = await fetch(`data/${file}`);
  if (!r.ok) throw new Error(`${file}: ${r.status}`);
  return r;
}
const load = async <T>(file: string): Promise<T> => (await get(file)).json();

/** A file's bytes. */
export const binary = async (file: string): Promise<Uint8Array> => new Uint8Array(await (await get(file)).arrayBuffer());

export async function loadSite(): Promise<Site> {
  type Row = [number, number | null, boolean, number, string];
  const s = await load<{ sprites: string[]; flags: number[]; rooms: string[]; berries: number[]; runs: Record<Category, Record<string, Row>> }>("site.json");
  const entry = ([frames, record, tried, routes, poster]: Row): Entry => ({ frames, record, tried, routes, poster });
  const runs = Object.entries(s.runs).map(([c, of]) => [c, Object.fromEntries(Object.entries(of).map(([l, r]) => [l, entry(r)]))]);
  return { art: { sheet: Uint8Array.from(s.sprites.join(""), (c) => parseInt(c, 16)), flags: s.flags }, rooms: s.rooms.map(bytes), berries: new Set(s.berries), runs: Object.fromEntries(runs) };
}

/** A run as its file holds it: its draws as their code (`decodeFrames`). */
type Coded = Omit<Run, "draws"> & { draws: string };

export async function loadReplay(c: Category, level: number): Promise<Replay> {
  const r = await load<Omit<Replay, "ours" | "record"> & { ours: Coded; record: Coded | null }>(`${c}/${level}.json`);
  const run = (x: Coded): Run => ({ ...x, draws: decodeFrames(bytesOf(x.draws)) });
  return { ...r, ours: run(r.ours), record: r.record && run(r.record) };
}

/** A room's other runs as fast as its file holds them: their files' seeds,
 *  how many, their scenes and themselves as their code (`decodeRoutes`). */
export const loadRoutes = (c: Category, level: number) => load<{ seeds: string[]; runs: number; code: string }>(`${c}/${level}.routes.json`);
export const loadHeat = (c: Category, level: number) => load<Heat>(`${c}/${level}.heat.json`);

export const LEVELS = Array.from({ length: 31 }, (_, i) => i + 1);

/** The game runs at 30 frames a second. */
export const FPS = 30;

/** A TAS file's inputs, a byte a frame. */
export const inputsOf = (tas: string) => tas.slice(tas.indexOf("]") + 1).split(",").map(Number);
