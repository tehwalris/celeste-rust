// The map: every room in the game's order, with its run's length.

import { CATEGORIES, LEVELS, nameOf, type Category, type Site } from "./data.ts";
import { h } from "./dom.ts";
import { COLOURS, SIDE, Screen, parse } from "./screen.ts";

/** The room as it looks when the player arrives. */
function thumb(site: Site, level: number, poster: string | undefined): HTMLCanvasElement {
  const canvas = h("canvas", { width: SIDE, height: SIDE, "aria-hidden": true });
  const image = new ImageData(SIDE, SIDE);
  const px = new Screen(site.art, site.rooms[level - 1]).draw(parse(poster ?? "r0,0,127,127,0;m4;m2;m8")).px;
  px.forEach((c, i) => image.data.set([...COLOURS[c & 15], 255], 4 * i));
  canvas.getContext("2d")!.putImageData(image, 0, 0);
  return canvas;
}

function card(site: Site, c: Category, level: number): HTMLElement {
  const own = site.runs[c]?.[level];
  // A room without a strawberry is played as in any%.
  const entry = own ?? site.runs.any?.[level];
  const name = h("span.name", {}, nameOf(level));
  if (!entry) return h("li.card.none", {}, thumb(site, level, undefined), name, h("span.time", {}, "no run yet"));
  const [frames, record] = entry;
  const gain = (record ?? frames) - frames;
  return h("li", {},
    h("a.card", { href: `#${own ? c : "any"}/${level}` },
      thumb(site, level, entry[3]),
      name,
      h("span.time", {}, h("b", {}, String(frames)), " frames"),
      gain > 0 && h("span.gain", { title: `${gain} faster than the best run in the community's database` }, `−${gain}`),
      !own && h("span.note", {}, "no strawberry"),
    ),
  );
}

export function mapPage(root: HTMLElement, site: Site, c: Category) {
  const tabs = CATEGORIES.map((x) => h("a", { href: `#${x.id}`, "aria-current": x.id === c && "page" }, x.label));
  root.replaceChildren(
    h("main.map", {},
      h("h1", {}, "Celeste Classic's fastest known runs"),
      h("p.lead", {}, "A program searched every way to play each room, in a model of the game, and found nothing faster. ", h("a", { href: "#how" }, "How it works")),
      h("div.switch", {}, h("nav", { "aria-label": "Category" }, ...tabs), h("p", {}, CATEGORIES.find((x) => x.id === c)!.what)),
      h("ol.rooms", {}, ...LEVELS.map((l) => card(site, c, l))),
    ),
  );
}
