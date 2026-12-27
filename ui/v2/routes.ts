// OTHER RUNS AS FAST (src/site/routes.rs): each was played on a real PICO-8;
// the player's sprite and what was around it are told, its hair is grown here.

import { bytesOf, decodeRoutes, type Look } from "./code.ts";
import { loadRoutes, type Category, type Run } from "./data.ts";

export interface Route extends Run {
  /** Where its player is, frame by frame: its sprite's middle (none yet:
   *  null). */
  path: ([number, number] | null)[];
}

export interface Routes {
  runs: Route[];
}

/** A player of `look`, as the game draws it; `hair`: where its five tufts
 *  are, moved on a frame. */
function draw(look: Look, hair: [number, number][]): string {
  const [x, y, left] = [look.x - 64, look.y - 64, look.flip];
  let [u, v] = [x + (left ? 6 : 2), y + 3];
  const tufts = [2, 2, 1, 1, 1].map((size, i) => {
    const h = (hair[i] ??= [u, v]);
    h[0] += (u - h[0]) / 1.5;
    h[1] += (v + 0.5 - h[1]) / 1.5;
    [u, v] = h;
    return `c${Math.floor(u)},${Math.floor(v)},${size},8`;
  });
  return ["<", `p8,${look.colour}`, ...tufts, `s${look.sprite},${x},${y},${left}`, "p8,8", ">"].join(";");
}

/** A frame with a player drawn. */
const there = (l: Look) => l.x || l.y || l.sprite || l.colour || l.flip;

export async function routesOf(c: Category, level: number, frames: number): Promise<Routes> {
  const { seeds, runs: count, code } = await loadRoutes(c, level);
  const { scenes, runs } = decodeRoutes(bytesOf(code), count);
  return {
    runs: runs.map((looks) => {
      let draws: string[] | null = null;
      return {
        tas: `[${seeds.join(",")}]${looks.filter((l) => l.input >= 0).map((l) => l.input).join(",")}`,
        frames,
        path: looks.map((l) => (there(l) ? [l.x - 60, l.y - 60] : null)),
        // (Made when the run is played.)
        get draws() {
          const hair: [number, number][] = [];
          return (draws ??= looks.map((l) => ["r0,0,128,128,0", there(l) && draw(l, hair), scenes[l.scene]].filter(Boolean).join(";")));
        },
      };
    }),
  };
}
