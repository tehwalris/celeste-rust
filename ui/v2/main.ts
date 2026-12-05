// The pages: `#any` and `#100` the map, `#any/7` a room.

import { CATEGORIES, loadSite, nameOf } from "./data.ts";
import { h } from "./dom.ts";
import { mapPage } from "./map.ts";
import { roomPage } from "./room.ts";

const root = document.getElementById("app")!;
const site = loadSite();
let leave = () => {};
/** Where the map was scrolled to. */
let scroll = 0;

async function go() {
  const [id, level] = location.hash.slice(1).split("/");
  const category = CATEGORIES.find((c) => c.id === id)?.id ?? "any";
  leave();
  leave = () => {};
  try {
    if (level) {
      scroll = root.querySelector(".map") ? scrollY : scroll;
      leave = await roomPage(root, await site, category, Number(level));
      scrollTo(0, 0);
    } else {
      const back = !root.querySelector(".map") && root.childElementCount > 0;
      mapPage(root, await site, category);
      if (back) scrollTo(0, scroll);
    }
    document.title = `${level ? `${nameOf(Number(level))}, ` : ""}Celeste Classic's fastest runs`;
  } catch (e) {
    root.replaceChildren(h("p.empty", { role: "alert" }, `This page did not load (${(e as Error).message}).`));
  }
}

addEventListener("hashchange", () => void go());
void go();
