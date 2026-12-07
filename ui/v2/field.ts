// WHAT THE SEARCH TRIED, as the tissues' ink: per frame and pixel how many
// situations it met, how many of them could roughly still make it, how many
// really can (src/site/heat.rs).

import { gunzip, type Category } from "./data.ts";
import { SIDE } from "./screen.ts";

const CELLS = SIDE * SIDE;
/** How much of a frame's situations is still there on the next. */
const STAYS = 0.86;

/** RGBA, pixel by pixel and frame by frame: a byte a tissue. `frames`: from
 *  the room's load, the player's exit the last. */
export async function loadInk(c: Category, level: number, frames: number): Promise<Uint8Array> {
  const raw = await gunzip(`${c}/${level}.field.gz`);
  const sheet = (CELLS * frames) / 2;
  /** About how many, as the power of two they are stored by. */
  const some = (tissue: number, at: number) => (raw[tissue * sheet + (at >> 1)] >> (4 * (at & 1))) & 15;
  const many = Array.from({ length: 16 }, (_, v) => v && 0.75 * 2 ** v);
  const ink = new Uint8Array(4 * CELLS * frames);
  const gas = new Float32Array(CELLS * frames);
  let [most, maybe] = [1, 1];
  for (let at = 0; at < gas.length; at++) {
    gas[at] = Math.log2(1 + (at % frames ? (2 ** gas[at - 1] - 1) * STAYS : 0) + many[some(0, at)]);
    most = Math.max(most, gas[at]);
    maybe = Math.max(maybe, some(1, at));
  }
  for (let p = 0; p < CELLS; p++) {
    const was = [0, 0, 0];
    for (let f = 0; f < frames; f++) {
      const [from, to] = [p * frames + f, 4 * (f * CELLS + p)];
      const now = [255 * (gas[from] / most), some(1, from) && 90 + (165 * some(1, from)) / maybe, some(2, from) && 255];
      now.forEach((v, i) => {
        ink[to + i] = Math.max(v, was[i]);
        // Where it once could be stays, pale: the way that leads here.
        if (v) was[i] = [14, 50, 130][i];
      });
    }
  }
  return ink;
}
