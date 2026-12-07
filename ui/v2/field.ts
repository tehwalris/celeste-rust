// WHAT THE SEARCH TRIED, as the tissues' ink: per frame and pixel how many
// situations it met, how many of them could roughly still make it, how many
// really can (src/site/heat.rs).

import { gunzip, type Category } from "./data.ts";
import { SIDE } from "./screen.ts";

const CELLS = SIDE * SIDE;
/** How much of a frame's situations is still there on the next. */
const STAYS = 0.86;

/** RGBA, frame by frame and pixel by pixel: a byte a tissue. Where a player
 *  once could be stays, pale: the way that leads here. `frames`: from the
 *  room's load, the player's exit the last. */
export async function loadInk(c: Category, level: number, frames: number): Promise<Uint8Array> {
  const raw = await gunzip(`${c}/${level}.field.gz`);
  // Pixel by pixel and frame by frame, four bits: about how many, as the power
  // of two. (Read millions of times: hence the plain loops.)
  const sheet = (CELLS * frames) / 2;
  const some = (tissue: number, at: number) => (raw[tissue * sheet + (at >> 1)] >> (4 * (at & 1))) & 15;
  const gas = new Float32Array(CELLS * frames);
  let [most, maybe] = [1, 1];
  for (let p = 0, at = 0; p < CELLS; p++)
    for (let f = 0, many = 0; f < frames; f++, at++) {
      const n = some(0, at);
      many = many * STAYS + (n && 0.75 * (1 << n));
      gas[at] = Math.log2(1 + many);
      if (gas[at] > most) most = gas[at];
      if (some(1, at) > maybe) maybe = some(1, at);
    }
  const ink = new Uint8Array(4 * CELLS * frames);
  for (let p = 0, at = 0; p < CELLS; p++)
    for (let f = 0, a = 0, b = 0, c = 0; f < frames; f++, at++) {
      const [to, rough, real] = [4 * (f * CELLS + p), some(1, at), some(2, at)];
      if (gas[at]) a = 14;
      ink[to] = Math.max(a, (255 * gas[at]) / most);
      ink[to + 1] = rough ? 90 + (165 * rough) / maybe : b;
      ink[to + 2] = real ? 255 : c;
      if (rough) b = 50;
      if (real) c = 130;
    }
  return ink;
}
