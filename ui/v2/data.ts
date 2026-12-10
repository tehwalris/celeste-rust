// The site's data (`rewrite site`, src/site/mod.rs): its types, its fetches.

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
  ours: Run;
  record: Run | null;
}

/** What the search tried (src/site/heat.rs `Heat`), per frame from the room's
 *  load: the states first reached, the abstract ones, those of them with a
 *  remainder that wins; per level of the search the exact ones. */
export interface Heat {
  frames: number;
  seconds: number;
  level_minus_one: boolean;
  edges: number;
  reached: number[];
  abstractly: number[];
  some: number[];
  levels: { spec: string; states: number; first: number | null; bound: number | null; exact: number[] }[];
  share: ([number, number] | null)[];
  fields: [string, number][];
  merged: string[];
}

/** The exact states (src/site/heat.rs `States`): per frame the pixel, how many
 *  are alike, the player's speed, dashes and timers, the share that wins. */
export interface States {
  frames: [number, number, [number, number, number, number, number], number][][];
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
  runs: Partial<Record<Category, Record<number, Entry>>>;
}

async function get(file: string): Promise<Response> {
  const r = await fetch(`data/${file}`);
  if (!r.ok) throw new Error(`${file}: ${r.status}`);
  return r;
}
const load = async <T>(file: string): Promise<T> => (await get(file)).json();

/** A gzipped file's bytes. */
export async function gunzip(file: string): Promise<Uint8Array> {
  const r = await get(file);
  return new Uint8Array(await new Response(r.body!.pipeThrough(new DecompressionStream("gzip"))).arrayBuffer());
}

export async function loadSite(): Promise<Site> {
  type Row = [number, number | null, boolean, number, string];
  const s = await load<{ sprites: string[]; flags: number[]; rooms: string[]; runs: Record<Category, Record<string, Row>> }>("site.json");
  const entry = ([frames, record, tried, routes, poster]: Row): Entry => ({ frames, record, tried, routes, poster });
  const runs = Object.entries(s.runs).map(([c, of]) => [c, Object.fromEntries(Object.entries(of).map(([l, r]) => [l, entry(r)]))]);
  return { art: { sheet: Uint8Array.from(s.sprites.join(""), (c) => parseInt(c, 16)), flags: s.flags }, rooms: s.rooms.map(bytes), runs: Object.fromEntries(runs) };
}

export const loadReplay = (c: Category, level: number) => load<Replay>(`${c}/${level}.json`);
export const loadRoutes = (c: Category, level: number) => load<{ ways: string | null; scenes: string[]; runs: { tas: string; player: string; scenes: number[] }[] }>(`${c}/${level}.routes.json`);
export const loadHeat = (c: Category, level: number) => load<Heat>(`${c}/${level}.heat.json`);
export const loadStates = (c: Category, level: number) => load<States>(`${c}/${level}.states.json`);

export const LEVELS = Array.from({ length: 31 }, (_, i) => i + 1);

/** The game runs at 30 frames a second. */
export const FPS = 30;

/** A TAS file's luck: a number for each balloon and chest of its room, in the
 *  order the game makes them (none: 0). */
const seedsOf = (tas: string) => (/^\[(.*?)\]/.exec(tas)?.[1] ?? "").split(",").map(Number);

const [BALLOON, CHEST] = [22, 20];

/** Where the strawberry comes out of the room's chest in `tas`: how many pixels
 *  to the right (no chest: null). */
export function chestLuck(tiles: Uint8Array, tas: string): number | null {
  // (The game makes a room's objects column by column.)
  const lucky = Array.from(tiles, (_, i) => tiles[16 * (i % 16) + (i >> 4)]).filter((t) => t === BALLOON || t === CHEST);
  return lucky.includes(CHEST) ? (seedsOf(tas)[lucky.indexOf(CHEST)] ?? 0) : null;
}

/** A TAS file's inputs, a byte a frame. */
export const inputsOf = (tas: string) => tas.slice(tas.indexOf("]") + 1).split(",").map(Number);
