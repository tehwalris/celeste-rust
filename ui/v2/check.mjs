// The site's data: `npm run check:v2 DATA`. Every frame of every replay, drawn as
// the page draws it, against the hash of the real PICO-8's screen; and every run,
// ours and the sampled ones, frame by frame inside the exact layer of what the
// search tried, that layer inside the abstract one.

import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";
import { SIDE, Screen, bytes, parse } from "./screen.ts";

const dir = process.argv[2];
const read = (file) => JSON.parse(fs.readFileSync(path.join(dir, file), "utf8"));
const site = read("site.json");
const art = { sheet: Uint8Array.from(site.sprites.join(""), (c) => parseInt(c, 16)), flags: site.flags };
let [frames, runs, bad] = [0, 0, 0];
const wrong = (what) => console.log(what, bad++);

/** A field's counts (src/site/heat.rs `Grid::packed`). */
function counts(file) {
  const raw = zlib.gunzipSync(fs.readFileSync(path.join(dir, file)));
  const out = [];
  for (let i = 0, v = 0, shift = 1; i < raw.length; i++) {
    v += (raw[i] & 127) * shift;
    shift *= 128;
    if (raw[i] < 128) [v, shift] = [(out.push(v), 0), 1];
  }
  return out;
}

/** The pixel of a frame's player, the middle of its sprite (frozen: the one
 *  before's). */
function path_(draws) {
  let last = null;
  return draws.map((d) => {
    const body = d && parse(d.slice(d.indexOf("<"), d.indexOf(">"))).findLast((c) => c[0] === "s");
    return (last = d ? body && [body[2] + 4, body[3] + 4] : last);
  });
}

for (const [cat, levels] of Object.entries(site.runs)) {
  for (const [level, [, , tried, routes]] of Object.entries(levels)) {
    const { ours, screens } = read(`${cat}/${level}.json`);
    const screen = new Screen(art, bytes(site.rooms[Number(level) - 1]));
    ours.draws.forEach((d, f) => {
      // A frozen frame draws nothing: the screen stays.
      if (d) screen.draw(parse(d));
      frames++;
      if (screen.hash() !== screens[f]) wrong(`${cat} ${level} frame ${f}: ${screen.hash()}, PICO-8 ${screens[f]}`);
    });
    if (!tried) continue;
    const all = counts(`${cat}/${level}.field.gz`);
    const heat = read(`${cat}/${level}.heat.json`);
    const n = SIDE * SIDE * (heat.frames + 1);
    const [abstract, first, exact] = [n, 2 * n, all.length - n];
    if (all.length !== n * (2 + heat.levels.length)) wrong(`${cat} ${level}: ${all.length} counts`);
    for (let i = 0; i < n; i++) if (all[first + i] > all[abstract + i]) wrong(`${cat} ${level}: an exact state that is not abstract`);
    const others = routes ? read(`${cat}/${level}.routes.json`).runs.map((r) => r.player.match(/.{7}/g).map((l) => (l === "0000000" ? null : [0, 2].map((i) => parseInt(l.slice(i, i + 2), 16) - 60)))) : [];
    [path_(ours.draws), ...others].forEach((p, k) => {
      runs++;
      // (The search's frame 1 is the replay's first. A frozen screen shows where
      // the player was.)
      const still = (at, f) => p[f - 1] && at.every((v, i) => v === p[f - 1][i]);
      const f = p.findIndex((at, f) => at && at.every((v) => v >= 0 && v < SIDE) && !still(at, f) && !all[exact + (at[1] * SIDE + at[0]) * (heat.frames + 1) + f + 1]);
      if (f >= 0) wrong(`${cat} ${level} ${k ? `run ${k}` : "our run"}, frame ${f}: at ${p[f]}, not in the exact layer`);
    });
  }
}
console.log(`${frames} frames, ${runs} runs, ${bad} wrong`);
process.exitCode = bad ? 1 : 0;
