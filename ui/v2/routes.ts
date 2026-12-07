// OTHER RUNS AS FAST (src/site/routes.rs): each was played on a real PICO-8;
// the player's sprite and what was around it are told, its hair is grown here.

import { loadRoutes, type Category, type Run } from "./data.ts";

export interface Route extends Run {
  /** Where its player is, frame by frame: its sprite's middle (none yet:
   *  null). */
  path: ([number, number] | null)[];
}

export interface Routes {
  /** How many there are in all, where that is known. */
  ways: string | null;
  runs: Route[];
}

/** A player of `look` (seven hex digits), as the game draws it; `hair`: where
 *  its five tufts are, moved on a frame. */
function draw(look: string, hair: [number, number][]): string {
  const [x, y] = [0, 2].map((i) => parseInt(look.slice(i, i + 2), 16) - 64);
  const [sprite, colour, left] = [4, 5, 6].map((i) => parseInt(look[i], 16));
  let [u, v] = [x + (left ? 6 : 2), y + 3];
  const tufts = [2, 2, 1, 1, 1].map((size, i) => {
    const h = (hair[i] ??= [u, v]);
    h[0] += (u - h[0]) / 1.5;
    h[1] += (v + 0.5 - h[1]) / 1.5;
    [u, v] = h;
    return `c${Math.floor(u)},${Math.floor(v)},${size},8`;
  });
  return ["<", `p8,${colour}`, ...tufts, `s${sprite},${x},${y},${left}`, "p8,8", ">"].join(";");
}

export async function routesOf(c: Category, level: number, frames: number): Promise<Routes> {
  const { ways, scenes, runs } = await loadRoutes(c, level);
  return {
    ways,
    runs: runs.map((r) => {
      const looks = r.player.match(/.{7}/g) ?? [];
      const there = (look: string) => look !== "0000000";
      let draws: string[] | null = null;
      return {
        tas: r.tas,
        frames,
        path: looks.map((l) => (there(l) ? [parseInt(l.slice(0, 2), 16) - 60, parseInt(l.slice(2, 4), 16) - 60] : null)),
        // (Made when the run is played.)
        get draws() {
          const hair: [number, number][] = [];
          let scene = 0;
          return (draws ??= looks.map((l, f) => ["r0,0,128,128,0", there(l) && draw(l, hair), scenes[(scene += r.scenes[f])]].filter(Boolean).join(";")));
        },
      };
    }),
  };
}
