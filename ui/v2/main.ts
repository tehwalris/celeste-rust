// The pages: `#any` and `#100` the map, `#any/7` a room.

import { CATEGORIES, loadReplay, loadSite, nameOf } from "./data.ts";
import { h } from "./dom.ts";
import { mapPage } from "./map.ts";
import { roomPage } from "./room.ts";

const root = document.getElementById("app")!;
const site = loadSite();
let leave = () => {};
/** Where the map was scrolled to. */
let scroll = 0;
/** A page that loads after another was asked for is not shown. */
let asked = 0;

async function go() {
  const turn = ++asked;
  const [id, number] = location.hash.slice(1).split("/");
  const category = CATEGORIES.find((c) => c.id === id)?.id ?? "any";
  const level = Number(number);
  const map = () => root.querySelector(".map") !== null;
  if (map()) scroll = scrollY;
  try {
    const data = await site;
    const replay = data.runs[category]?.[level] ? await loadReplay(category, level) : null;
    if (turn !== asked) return;
    leave();
    leave = () => {};
    const stay = map() && !level;
    if (level) leave = roomPage(root, data, category, level, replay);
    else mapPage(root, data, category);
    if (!stay) scrollTo(0, level ? 0 : scroll);
    document.title = `${level ? `${nameOf(level)}, ` : ""}Celeste Classic's fastest runs`;
  } catch (e) {
    root.replaceChildren(h("p.empty", { role: "alert" }, `This page did not load (${(e as Error).message}).`));
  }
}

addEventListener("hashchange", () => void go());
void go();
