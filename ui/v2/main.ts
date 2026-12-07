// The pages: `#any` and `#100` the map, `#any/7` a room, `#how` how it works.

import { CATEGORIES, loadReplay, loadSite, nameOf } from "./data.ts";
import { h, icon } from "./dom.ts";
import { loadFont } from "./font.ts";
import how from "./how.html?raw";
import { mapPage } from "./map.ts";
import { lay, papersOf } from "./paper.ts";
import { roomPage } from "./room.ts";

const root = document.getElementById("app")!;
const site = loadSite();
const font = loadFont();
let leave = async () => {};
/** Where the map was scrolled to. */
let scroll = 0;
/** A page that loads after another was asked for is not shown. */
let asked = 0;

function howPage() {
  const text = h("main.how");
  text.innerHTML = how;
  lay(papersOf(11));
  root.replaceChildren(h("header.bar", {}, h("a.home", { href: "#any" }, icon("back"), "All rooms")), h("h1.peak.long", {}, "How it works"), text);
}

async function go() {
  const turn = ++asked;
  const [id, number] = location.hash.slice(1).split("/");
  const category = CATEGORIES.find((c) => c.id === id)?.id ?? "any";
  const level = Number(number);
  const map = () => root.querySelector(".map") !== null;
  if (map()) scroll = scrollY;
  try {
    const data = await site;
    await font;
    const [replay] = await Promise.all([data.runs[category]?.[level] ? loadReplay(category, level) : null, leave()]);
    leave = async () => {};
    if (turn !== asked) return;
    const text = id === "how";
    const stay = map() && !level && !text;
    if (text) howPage();
    else if (level) leave = roomPage(root, data, category, level, replay);
    else mapPage(root, data, category);
    if (!stay) scrollTo(0, level || text ? 0 : scroll);
    document.title = `${text ? "How it works, " : level ? `${nameOf(level)}, ` : ""}Celeste Classic's fastest known runs`;
  } catch (e) {
    root.replaceChildren(h("p.empty", { role: "alert" }, `This page did not load (${(e as Error).message}).`));
  }
}

addEventListener("hashchange", () => void go());
void go();
