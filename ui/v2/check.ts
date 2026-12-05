// Every frame of every replay, drawn as the page draws it, against the hash of
// the real PICO-8's screen: `node v2/check.ts DATA`.

import fs from "node:fs";
import path from "node:path";
import { Screen, bytes, parse } from "./screen.ts";

const dir = process.argv[2];
const site = JSON.parse(fs.readFileSync(path.join(dir, "site.json"), "utf8"));
const art = { sheet: Uint8Array.from(site.sprites.join(""), (c: string) => parseInt(c, 16)), flags: site.flags };
let [frames, bad] = [0, 0];
for (const [cat, levels] of Object.entries<object>(site.runs)) {
  for (const level of Object.keys(levels)) {
    const { ours, screens } = JSON.parse(fs.readFileSync(path.join(dir, cat, `${level}.json`), "utf8"));
    const screen = new Screen(art, bytes(site.rooms[Number(level) - 1]));
    ours.draws.forEach((d: string, f: number) => {
      // A frozen frame draws nothing: the screen stays.
      if (d) screen.draw(parse(d));
      frames++;
      if (screen.hash() !== screens[f]) {
        bad++;
        console.log(`${cat} ${level} frame ${f}: ${screen.hash()}, PICO-8 ${screens[f]}`);
      }
    });
  }
}
console.log(`${frames} frames, ${bad} different`);
process.exitCode = bad ? 1 : 0;
