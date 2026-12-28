// The map: every room's postcard in the game's order, on the ridges of the
// night they were climbed in.

import { LEVELS, type Category, type Site } from "./data.ts";
import { h } from "./dom.ts";
import { lay, papersOf, table } from "./paper.ts";
import { flat } from "./picture.ts";
import { SIDE } from "./screen.ts";
import { categories, map as text, rooms, site as words } from "./text.ts";

/** Cards a ridge. */
const RIDGE = 6;

function card(site: Site, c: Category, level: number): HTMLElement {
  const own = site.runs[c]?.[level];
  // A room without a strawberry is played as in any%; one with it, only its own.
  const entry = own ?? (c !== "any" && site.berries.has(level) ? undefined : site.runs.any?.[level]);
  const art = h("canvas", { width: SIDE, height: SIDE, "aria-hidden": true });
  art.getContext("2d")!.putImageData(flat(site, level, entry?.poster, papersOf(level)), 0, 0);
  const name = h("span.name", {}, rooms.name(level));
  if (!entry) return h("li", {}, h("div.postcard.none", {}, art, name, h("span.time", {}, text.none)));
  const gain = (entry.record ?? entry.frames) - entry.frames;
  return h("li", {},
    h(own ? "a.postcard" : "a.postcard.noberry", { href: `#${own ? c : "any"}/${level}` },
      art,
      name,
      h("span.time", {}, text.time(entry.frames)),
      gain > 0 && h("span.gain", { title: text.gainTitle(gain) }, text.gain(gain)),
      !own && h("span.note", {}, text.noBerry),
    ),
  );
}

/** A mountain ridge's outline, cut off the top of a block. */
function ridge(seed: number): string {
  const n = 22;
  const up = (i: number) => Math.round(30 + 16 * Math.sin(seed * 2.1 + i * 0.55) + (Math.abs(Math.sin((i + 31 * seed) * 12.9898) * 43758.5) % 1) * 14 * (i % 2 ? 1 : -1));
  return `polygon(${Array.from({ length: n + 1 }, (_, i) => `${((100 * i) / n).toFixed(1)}% ${up(i)}px`).join(",")},100% 100%,0 100%)`;
}

export function mapPage(root: HTMLElement, site: Site, c: Category) {
  lay(papersOf(1));
  const tabs = categories.map((x) => h("a", { href: `#${x.id}`, "aria-current": x.id === c && "page" }, x.label));
  const ridges = LEVELS.filter((l) => l % RIDGE === 1).map((l, i) =>
    h("div.ridge", {}, h("ol.rooms", { start: l, style: `background-color:${table(Math.min(31, l + 4))};clip-path:${ridge(i)}` }, ...LEVELS.slice(l - 1, l - 1 + RIDGE).map((x) => card(site, c, x)))),
  );
  root.replaceChildren(
    h("main.map", {},
      h("header.cover", {},
        h("h1", {}, words.title),
        h("p.lead", {}, text.lead, h("a", { href: "#search" }, text.more)),
        h("div.switch", {}, h("nav", { "aria-label": text.category }, ...tabs)),
      ),
      ...ridges,
    ),
  );
}
