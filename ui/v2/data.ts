// The site's data (`rewrite site`, src/site/mod.rs): its types, its fetches,
// the rooms' names.

import { bytes, type Art } from "./screen.ts";

export type Category = "any" | "100";
export const CATEGORIES: { id: Category; label: string; what: string }[] = [
  { id: "any", label: "any%", what: "Reach the exit." },
  { id: "100", label: "100%", what: "Reach the exit with the room's strawberry." },
];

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

/** What the search tried: per frame the situations met so far, those that
 *  could roughly still make it, those that really can. */
export interface Heat {
  frames: number;
  met: number[];
  maybe: number[];
  left: number[];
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

export const LEVELS = Array.from({ length: 31 }, (_, i) => i + 1);
export const nameOf = (level: number) => (level === 31 ? "Summit" : `${level * 100} m`);

/** The game runs at 30 frames a second. */
export const FPS = 30;
export const seconds = (frames: number) => `${(frames / FPS).toFixed(2)} s`;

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
