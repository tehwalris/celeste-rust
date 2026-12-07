// A room's page: a postcard that pops up. The run plays at once, the
// database's as its ghost; under it, what the search tried, and other runs.

import { CATEGORIES, FPS, LEVELS, chestLuck, loadHeat, nameOf, seconds, type Category, type Entry, type Heat, type Replay, type Run, type Site } from "./data.ts";
import { h, icon, postmark } from "./dom.ts";
import { loadInk } from "./field.ts";
import { lay, papersOf } from "./paper.ts";
import { Picture, flat } from "./picture.ts";
import { routesOf, type Route, type Routes } from "./routes.ts";
import { SIDE } from "./screen.ts";
import { Stage } from "./stage.ts";
import { timeline, type Timeline } from "./timeline.ts";

/** The jump into the room is shown from this many frames before it ends. */
const LEAD = 10;
/** The last frame stays this long, seconds. */
const HOLD = 1.2;
const SLOW = 4;
/** A tap finds a run that passes this near, pixels. */
const NEAR = 5;

const count = new Intl.NumberFormat("en");
const frames = (n: number) => `${n} frame${n === 1 ? "" : "s"}`;

/** Where a chest's strawberry comes out, in words. */
function spot(luck: number): string {
  if (!luck) return "right above the chest";
  const far = Math.abs(luck);
  return `${far === 1 ? "a pixel" : far === 0.5 ? "half a pixel" : `${far} pixels`} to the ${luck < 0 ? "left" : "right"}`;
}

/** The page's sentences. */
function story(c: Category, level: number, { ours, record }: Replay, entry: Entry, luck: number | null): string[] {
  const berry = c === "100" ? " with the strawberry" : "";
  const gain = record && record.frames - ours.frames;
  const against = !record ? "." : gain ? `: ${frames(gain)} faster than the best run in the community's database, the gray ghost.` : record.draws.length ? ", as fast as the best run in the community's database (the gray ghost, where they part)." : ", and is the best run in the community's database.";
  return [
    `This run leaves ${nameOf(level)}${berry} after ${frames(ours.frames)} (${seconds(ours.frames)})${against}`,
    `A program searched every way to play the room, in a model of the game, and found nothing faster.${entry.tried ? " You can watch it do so." : ""}`,
    "The replay is a recording of the real game, running on a real PICO-8.",
    ...(luck === null ? [] : [`The strawberry comes out of its chest at a random spot, up to a pixel to the left or two to the right. In every run of this room it comes out ${spot(luck)}. The file you download says so too.`]),
  ];
}

/** The page into `root` (`found`: null where the room has no run yet); what it
 *  returns ends it. */
export function roomPage(root: HTMLElement, site: Site, c: Category, level: number, found: Replay | null): () => Promise<void> {
  const entry = site.runs[c]?.[level];
  const cat = CATEGORIES.find((x) => x.id === c)!;
  const papers = papersOf(level);
  lay(papers);
  const step = (d: number) => {
    const there = LEVELS.filter((l) => site.runs[c]?.[l] && (l - level) * d > 0);
    const to = there.at(d < 0 ? -1 : 0);
    const what = d < 0 ? "Previous" : "Next";
    return to ? h("a.icon", { href: `#${c}/${to}`, "aria-label": `${what} room: ${nameOf(to)}` }, icon(d < 0 ? "back" : "next")) : h("span.icon");
  };
  const header = h("header.bar", {}, h("a.home", { href: `#${c}` }, icon("back"), "All rooms"), h("nav", { "aria-label": "Rooms" }, step(-1), step(1)));
  const title = h("h1.peak", {}, h("span", {}, nameOf(level)));
  if (!entry || !found) {
    root.replaceChildren(header, title, h("p.empty", {}, "There is no run for this room yet."));
    return async () => {};
  }
  const { start, ours, record } = found;
  const first = Math.max(0, start - LEAD);

  const canvas = h("canvas.card", { role: "img", "aria-label": `Replay of ${nameOf(level)}, ${cat.label}` });
  const stage = new Stage(canvas, papers, (level - 1) / (LEVELS.length - 1), tick, tap, () => setTimeout(plain));
  const clock = h("output.clock", { "aria-hidden": true });
  const playing = h("button.mark", { click: () => setPlaying(!runs) });
  const ring = postmark(`Celeste Classic  ·  ${nameOf(level)}  ·  ${cat.label}  ·  `.toUpperCase());
  const slow = h("button.tag", { "aria-pressed": false, click: () => setSlow(!isSlow) }, "Slow motion");
  const meter = h("div.meter", {}, h("div.row", {}, clock, slow));
  const save = h("a.action", { download: `TAS${level}.tas` }, icon("save"), "Download TAS");

  // What plays.
  let [at, runs, isSlow, hold, shown] = [first, false, false, 0, -1];
  let [run, other]: [Run, Run | null] = [ours, null];
  let picture: Picture;
  let lines: Timeline | null = null;
  function put(next: Run, ghost: Run | null) {
    [run, other] = [next, ghost?.draws.length ? ghost : null];
    picture = new Picture(site, level, papers, run, other);
    stage.sheet("far", picture.far);
    stage.sheet("ground", picture.ground);
    const t = timeline(run, other, start, first, picture.end, (f) => (setPlaying(false), seek(f)));
    lines ? lines.root.replaceWith(t.root) : meter.append(t.root);
    lines = t;
    save.href = URL.createObjectURL(new Blob([run.tas], { type: "text/plain" }));
    seek(first);
  }
  function seek(f: number) {
    [at, shown] = [f, -1];
    stage.wake();
  }
  function show() {
    const f = Math.floor(at);
    stage.frame = Math.min(at + 1, ours.draws.length);
    if (f === shown) return;
    shown = f;
    for (const [name, px] of Object.entries(picture.at(f))) stage.sheet(name, px);
    stage.card?.thread(picture.path.slice(start, Math.min(f, picture.path.length - 1) + 1));
    lines!.at(f);
    const n = Math.min(Math.max(0, f - start), run.frames);
    clock.replaceChildren(h("b", {}, String(n)), `of ${run.frames}`);
    clock.classList.toggle("done", n === run.frames);
    tell();
  }
  function setPlaying(on: boolean) {
    [runs, hold] = [on, 0];
    if (on && at >= picture.end) at = first;
    playing.replaceChildren(ring, icon(on ? "pause" : "play"));
    playing.setAttribute("aria-label", on ? "Pause" : "Play");
    stage.wake();
  }
  function setSlow(on: boolean) {
    isSlow = on;
    slow.setAttribute("aria-pressed", String(on));
  }
  function tick(dt: number): boolean {
    if (runs && at >= picture.end) {
      hold += dt;
      if (hold > HOLD) [at, hold] = [first, 0];
    } else if (runs) at = Math.min(picture.end, at + (dt * FPS) / (isSlow ? SLOW : 1));
    show();
    return runs;
  }

  // What the search tried: the tissues, and under the last the other runs.
  let heat: Heat | null = null;
  let routes: Routes | null = null;
  let note = "";
  const STEPS: { name: string; next?: string; tell: (x: Heat, f: number) => string }[] = [
    { name: "Anywhere", next: "Peel it off", tell: (x, f) => `Everywhere you could be by now. The warmer, the more ways to be there: ${count.format(x.met[Math.min(f, x.met.length - 1)])} situations so far.` },
    { name: "Maybe", next: "Peel it off", tell: (x, f) => `Where you could still tie the record, going by the pixels you see: ${count.format(x.maybe[f] ?? 0)} situations.` },
    { name: "Really", next: "Peel it off", tell: (x, f) => `But the game knows your place finer than a pixel, and that rules most of them out. Really still in time: ${count.format(x.left[f] ?? 0)}.` },
    { name: "Runs", tell: () => note || (routes ? `${ways(routes)} Roll one, or tap the card to see one that passes there.` : "One way through that works.") },
  ];
  const said = h("p");
  const next = h("button.small", { click: () => lift(stage.top + 1) });
  const roll = h("button.small", { click: () => pickFrom(routes?.runs ?? [], "") }, icon("dice"), "Roll a run");
  const home = h("button.small", { hidden: true, click: goHome }, "Back to our run");
  const tabs = STEPS.map((s, i) => h(`button.tab.t${i}`, { "aria-pressed": false, click: () => lift(i) }, s.name));
  const strip = h("div.strip", { hidden: true }, h("div.tabs", {}, ...tabs), h("div.said", {}, said, h("div.actions", {}, next, roll, home)));
  const tell = () => heat && stage.top >= 0 && (said.textContent = STEPS[stage.top].tell(heat, Math.floor(at) + 1));
  const every = h("button.pull", { click: () => void open() }, "Show every possibility");
  let loading: Promise<unknown> | null = null;
  async function load() {
    const [x, ink, found] = await Promise.all([loadHeat(c, level), loadInk(c, level, ours.draws.length + 2), entry!.routes ? routesOf(c, level, ours.frames) : null]);
    [heat, routes] = [x, found];
    stage.card?.ink(ink);
    stage.card?.hairs(routes?.runs.map((r) => r.path.slice(start).flatMap((p) => (p ? [p] : []))) ?? []);
  }
  async function open() {
    const on = strip.hidden;
    if (on) {
      every.textContent = "One moment";
      try {
        await (loading ??= load());
      } catch {
        loading = null;
        every.textContent = "That did not load. Again!";
        return;
      }
    } else if (run !== ours) goHome();
    every.textContent = on ? "Show just the run" : "Show every possibility";
    every.classList.toggle("on", on);
    strip.hidden = !on;
    lift(on ? 0 : -1);
    if (on) {
      at = first;
      scrollTo({ top: 0, behavior: "smooth" });
    }
    setSlow(on);
    setPlaying(true);
  }
  /** Flat, there is nowhere to lay a tissue. */
  function plain() {
    if (!strip.hidden) void open();
    every.hidden = true;
  }
  function goHome() {
    put(ours, record);
    home.hidden = true;
    lift(3);
    setPlaying(true);
  }
  function lift(i: number, words = "") {
    [stage.top, note] = [i, words];
    tabs.forEach((t, k) => t.setAttribute("aria-pressed", String(k === i)));
    next.textContent = STEPS[i]?.next ?? "";
    next.hidden = !next.textContent;
    roll.hidden = i !== 3 || !routes;
    tell();
    stage.wake();
  }
  /** One of `from`, another than plays now, `how` it was found. */
  function pickFrom(from: Route[], how: string) {
    const pool = from.length > 1 ? from.filter((r) => r !== run) : from;
    const r = pool[Math.floor(Math.random() * pool.length)];
    if (!r || !routes) return;
    home.hidden = false;
    put(r, ours);
    lift(3, `Run ${routes.runs.indexOf(r) + 1} of ${routes.runs.length}${how}. Our own is its ghost.`);
    setPlaying(true);
  }
  function tap(x: number, y: number) {
    if (stage.top < 0 || !routes || x < 0 || y < 0 || x > SIDE || y > SIDE) return;
    const far = routes.runs.map((r) => Math.min(...r.path.map((p, f) => (f < start || !p ? Infinity : Math.hypot(p[0] + 0.5 - x, p[1] + 0.5 - y)))));
    const least = Math.max(NEAR / 4, Math.min(...far));
    if (least > NEAR) lift(3, "No run this fast was found that passes there.");
    else pickFrom(routes.runs.filter((_, i) => far[i] <= least), ", through where you tapped");
  }

  // The page as it is - the run, the speed, the tissue - as a video.
  const video = h("div.video", { hidden: true });
  const share = h("button.action", { click: () => void film() }, icon("share"), h("span", {}, "Share as video"));
  async function film() {
    const label = share.lastElementChild!;
    setPlaying(false);
    share.disabled = true;
    try {
      const { makeVideo } = await import("./video.ts");
      const look = (name: string) => getComputedStyle(document.documentElement).getPropertyValue(name);
      const rows: [string, string][] = [["#ff3347", `This run: ${frames(run.frames)}`], ...(other && other.frames > run.frames ? [["#83769c", `The best before: ${frames(other.frames)}`] as [string, string]] : [])];
      const still = (i: number) => {
        at = first + i;
        show();
        stage.draw();
        return { game: stage.canvas, title: nameOf(level), category: cat.label, clock: String(Math.min(run.frames, Math.max(0, first + i - start))), lines: rows, colour: look("--table"), ink: look("--ink") };
      };
      const blob = await makeVideo(picture.end - first + 1, still, isSlow ? SLOW : 1, (p) => (label.textContent = `Making the video: ${Math.round(100 * p)}%`));
      const file = new File([blob], `celeste-${nameOf(level).replace(" ", "")}-${c}.mp4`, { type: blob.type });
      const url = URL.createObjectURL(blob);
      const can = navigator.canShare?.({ files: [file] });
      video.replaceChildren(
        h("video", { src: url, controls: true, playsinline: true, loop: true }),
        h("div.actions", {}, can && h("button.action", { click: () => void navigator.share({ files: [file] }).catch(() => {}) }, icon("share"), "Share"), h("a.action", { href: url, download: file.name }, icon("save"), "Save")),
      );
      video.hidden = false;
      video.scrollIntoView({ behavior: "smooth", block: "nearest" });
      label.textContent = "Share as video";
    } catch (e) {
      label.textContent = `No video: ${(e as Error).message}`;
    }
    share.disabled = false;
  }

  const art = h("canvas", { width: SIDE, height: SIDE, "aria-hidden": true });
  art.getContext("2d")!.putImageData(flat(site, level, entry.poster, papers), 0, 0);
  const stamp = h("div.stamp", {}, art, h("b", {}, String(ours.frames)), h("span", {}, cat.label));
  root.replaceChildren(
    header,
    h("main.room", {},
      h("section.stage", {}, title, stage.canvas),
      h("section.desk", {},
        strip,
        h("div.post", {}, playing, meter),
        entry.tried && every,
        h("article.back", {}, h("div.words", {}, ...story(c, level, found, entry, c === "100" ? chestLuck(site.rooms[level - 1], ours.tas) : null).map((s) => h("p", {}, s))), h("div.side", {}, stamp, share, save, h("a.more", { href: "#how" }, "How it works, and what it can't show"))),
        video,
      ),
    ),
  );
  put(ours, record);
  // (At once: there is a card before anything moves.)
  stage.fit();
  show();
  stage.draw();
  // The name as wide as the card.
  const fit = () => {
    title.style.fontSize = "100px";
    title.style.fontSize = `${Math.min(220, (90 * stage.canvas.clientWidth) / (title.firstElementChild as HTMLElement).offsetWidth)}px`;
  };
  fit();
  addEventListener("resize", fit);
  const keys = (e: KeyboardEvent) => {
    if (e.target instanceof HTMLButtonElement || e.target instanceof HTMLAnchorElement) return;
    if (e.key === " ") setPlaying(!runs);
    else if (e.key === "ArrowLeft" || e.key === "ArrowRight") {
      setPlaying(false);
      seek(Math.max(first, Math.min(picture.end, Math.floor(at) + (e.key === "ArrowLeft" ? -1 : 1))));
    } else return;
    e.preventDefault();
  };
  addEventListener("keydown", keys);
  setPlaying(!matchMedia("(prefers-reduced-motion: reduce)").matches);
  return () => {
    removeEventListener("keydown", keys);
    removeEventListener("resize", fit);
    return stage.stop();
  };
}

/** How many runs there are. */
function ways({ ways, runs }: Routes): string {
  const n = count.format(runs.length);
  if (!ways) return `${n} different runs, all exactly this fast.`;
  if (BigInt(ways) <= runs.length) return `There ${runs.length === 1 ? "is just one way" : `are exactly ${n} ways`} to move this fast.`;
  // One too long to read, in words.
  const names = ["", "", "", "billion", "trillion", "quadrillion", "quintillion", "sextillion", "septillion", "octillion", "nonillion", "decillion"];
  const groups = Math.floor((ways.length - 1) / 3);
  return `There are ${names[groups] ? `about ${ways.slice(0, ways.length - 3 * groups)} ${names[groups]}` : count.format(BigInt(ways))} ways to move this fast. Here are ${n}.`;
}
