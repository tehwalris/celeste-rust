// The map: every room's postcard in the game's order, on the ridges of the
// night they were climbed in.

import { CATEGORIES, LEVELS, nameOf, type Category, type Site } from "./data.ts";
import { h } from "./dom.ts";
import { lay, papersOf, table } from "./paper.ts";
import { flat } from "./picture.ts";
import { SIDE } from "./screen.ts";

/** Cards a ridge. */
const RIDGE = 6;

function card(site: Site, c: Category, level: number): HTMLElement {
  const own = site.runs[c]?.[level];
  // A room without a strawberry is played as in any%.
  const entry = own ?? site.runs.any?.[level];
  const art = h("canvas", { width: SIDE, height: SIDE, "aria-hidden": true });
  art.getContext("2d")!.putImageData(flat(site, level, entry?.poster, papersOf(level)), 0, 0);
  const name = h("span.name", {}, nameOf(level));
  if (!entry) return h("li", {}, h("div.postcard.none", {}, art, name, h("span.time", {}, "no run yet")));
  const gain = (entry.record ?? entry.frames) - entry.frames;
  return h("li", {},
    h("a.postcard", { href: `#${own ? c : "any"}/${level}` },
      art,
      name,
      h("span.time", {}, `${entry.frames} frames`),
      gain > 0 && h("span.gain", { title: `${gain} faster than the best run in the community's database` }, `−${gain}`),
      !own && h("span.note", {}, "no strawberry here"),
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
  const tabs = CATEGORIES.map((x) => h("a", { href: `#${x.id}`, "aria-current": x.id === c && "page" }, x.label));
  const ridges = LEVELS.filter((l) => l % RIDGE === 1).map((l, i) =>
    h("div.ridge", {}, h("ol.rooms", { start: l, style: `background-color:${table(Math.min(31, l + 4))};clip-path:${ridge(i)}` }, ...LEVELS.slice(l - 1, l - 1 + RIDGE).map((x) => card(site, c, x)))),
  );
  root.replaceChildren(
    h("main.map", {},
      h("header.cover", {},
        h("h1", {}, "Celeste Classic's fastest known runs"),
        h("p.lead", {}, "A program searched every way to play each room, in a model of the game, and found nothing faster. ", h("a", { href: "#how" }, "How it works")),
        h("div.switch", {}, h("nav", { "aria-label": "Category" }, ...tabs), h("p", {}, CATEGORIES.find((x) => x.id === c)!.what)),
      ),
      ...ridges,
    ),
  );
}
