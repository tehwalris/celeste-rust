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

export interface Heat {
  frames: number;
  reached: string;
  on_pace: string;
  met: number[];
  left: number[];
}

/** A run in the index: its frames, the database's, whether there is a heat
 *  file, the draw calls of its first frame. */
export type Entry = [frames: number, record: number | null, heat: boolean, poster: string];

export interface Site {
  art: Art;
  rooms: Uint8Array[];
  runs: Partial<Record<Category, Record<number, Entry>>>;
}

async function load<T>(file: string): Promise<T> {
  const r = await fetch(`data/${file}`);
  if (!r.ok) throw new Error(`${file}: ${r.status}`);
  return r.json();
}

export async function loadSite(): Promise<Site> {
  const s = await load<{ sprites: string[]; flags: number[]; rooms: string[]; runs: Site["runs"] }>("site.json");
  return { art: { sheet: Uint8Array.from(s.sprites.join(""), (c) => parseInt(c, 16)), flags: s.flags }, rooms: s.rooms.map(bytes), runs: s.runs };
}

export const loadReplay = (c: Category, level: number) => load<Replay>(`${c}/${level}.json`);
export const loadHeat = (c: Category, level: number) => load<Heat>(`${c}/${level}.heat.json`);

export const LEVELS = Array.from({ length: 31 }, (_, i) => i + 1);
export const nameOf = (level: number) => (level === 31 ? "Summit" : `${level * 100} m`);

/** The game runs at 30 frames a second. */
export const FPS = 30;
export const seconds = (frames: number) => `${(frames / FPS).toFixed(2)} s`;

/** A TAS file's inputs, a byte a frame. */
export const inputsOf = (tas: string) => tas.slice(tas.indexOf("]") + 1).split(",").map(Number);
