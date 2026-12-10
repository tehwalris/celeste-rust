// The pages: `#any` and `#100` the map, `#any/7` a room, `#any/7/depth` it in
// depth, `#how` and `#search` how it works.

import { loadReplay, loadSite } from "./data.ts";
import { h, icon } from "./dom.ts";
import { loadFont } from "./font.ts";
import { mapPage } from "./map.ts";
import { lay, papersOf } from "./paper.ts";
import { roomPage, type RoomPage } from "./room.ts";
import { categories, how, rooms, search, site as text } from "./text.ts";

const root = document.getElementById("app")!;
const site = loadSite();
const font = loadFont();
/** The room that is shown. */
let open: (RoomPage & { at: string }) | null = null;
/** Where the map was scrolled to. */
let scroll = 0;
/** A page that loads after another was asked for is not shown. */
let asked = 0;

const TEXTS: Partial<Record<string, typeof how>> = { how, search };

function textPage({ title, html }: typeof how) {
  const page = h("main.how");
  page.innerHTML = html;
  lay(papersOf(11));
  root.replaceChildren(h("header.bar", {}, h("a.home", { href: "#any" }, icon("back"), text.back)), h("h1.peak.long", {}, title), page);
}

async function go() {
  const turn = ++asked;
  const [id, number, view] = location.hash.slice(1).split("/");
  const category = categories.find((c) => c.id === id)?.id ?? "any";
  const level = Number(number);
  if (open?.at === `${id}/${number}`) return open.depth(view === "depth");
  const map = () => root.querySelector(".map") !== null;
  if (map()) scroll = scrollY;
  try {
    const data = await site;
    await font;
    const [replay] = await Promise.all([data.runs[category]?.[level] ? loadReplay(category, level) : null, open?.end()]);
    open = null;
    if (turn !== asked) return;
    root.classList.remove("deep");
    const words = TEXTS[id];
    const stay = map() && !level && !words;
    if (words) textPage(words);
    else if (level) open = { at: `${id}/${number}`, ...roomPage(root, data, category, level, replay, view === "depth") };
    else mapPage(root, data, category);
    if (!stay) scrollTo(0, level || words ? 0 : scroll);
    document.title = (words ? text.tab(words.title) : level ? text.tab(rooms.name(level)) : "") + text.title;
  } catch (e) {
    root.replaceChildren(h("p.empty", { role: "alert" }, text.failed((e as Error).message)));
  }
}

addEventListener("hashchange", () => void go());
void go();
