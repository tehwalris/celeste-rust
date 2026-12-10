// A room's page: a postcard that pops up. The run plays at once, the
// database's as its ghost; and in depth (depth.ts) what the search tried.

import { FPS, LEVELS, chestLuck, type Category, type Entry, type Replay, type Run, type Site } from "./data.ts";
import { Depth } from "./depth.ts";
import { h, icon, postmark } from "./dom.ts";
import { GRAY, lay, papersOf } from "./paper.ts";
import { Picture, flat } from "./picture.ts";
import { SIDE } from "./screen.ts";
import { Stage } from "./stage.ts";
import { categories, depth as deepWords, room as text, rooms, site as words } from "./text.ts";
import { timeline, type Timeline } from "./timeline.ts";

/** The jump into the room is shown from this many frames before it ends. */
const LEAD = 10;
/** The last frame stays this long, seconds. */
const HOLD = 1.2;
const SLOW = 4;
/** A wide screen, and how much of its height is not the in-depth view's plan,
 *  CSS pixels. */
const [WIDE, UNDER] = [900, 84];

/** The page's sentences. */
function story(c: Category, level: number, { ours, record }: Replay, entry: Entry, luck: number | null): string[] {
  return [
    text.run(rooms.name(level), c === "100", ours.frames, record && record.frames - ours.frames, !record?.draws.length),
    text.searched(entry.tried),
    text.real,
    ...(luck === null ? [] : [text.chest(luck)]),
  ];
}

export interface RoomPage {
  /** In depth, or not. */
  depth(on: boolean): void;
  end(): Promise<void>;
}

/** The page into `root` (`found`: null where the room has no run yet); 
 *  `straight`: in depth at once. */
export function roomPage(root: HTMLElement, site: Site, c: Category, level: number, found: Replay | null, straight: boolean): RoomPage {
  const entry = site.runs[c]?.[level];
  const cat = categories.find((x) => x.id === c)!;
  const papers = papersOf(level);
  const name = rooms.name(level);
  lay(papers);
  const beside = (d: number) => {
    const there = LEVELS.filter((l) => site.runs[c]?.[l] && (l - level) * d > 0);
    const to = there.at(d < 0 ? -1 : 0);
    return to ? h("a.icon", { href: `#${c}/${to}`, "data-tried": site.runs[c]![to]!.tried, "aria-label": text.next(d > 0, rooms.name(to)) }, icon(d < 0 ? "back" : "next")) : h("span.icon");
  };
  const header = h("header.bar", {}, h("a.home", { href: `#${c}` }, icon("back"), words.back), h("button.home.run", { click: () => turn() }, icon("back"), deepWords.back), h("span.where", { "aria-hidden": true }, `${name} ${cat.label}`), h("nav", { "aria-label": text.others }, beside(-1), beside(1)));
  const title = h("h1.peak", {}, h("span", {}, name));
  if (!entry || !found) {
    root.replaceChildren(header, title, h("p.empty", {}, text.none));
    return { depth() {}, end: async () => {} };
  }
  const { start, ours, record } = found;
  const first = Math.max(0, start - LEAD);

  const canvas = h("canvas.card", { role: "img", "aria-label": text.replay(name, cat.label) });
  const stage = new Stage(canvas, papers, (level - 1) / (LEVELS.length - 1), tick, straight && entry.tried);
  const clock = h("output.clock", { "aria-hidden": true });
  const playing = h("button.mark", { click: () => setPlaying(!runs) });
  const ring = postmark(text.postmark(name, cat.label).toUpperCase());
  const slow = h("button.tag", { "aria-pressed": false, click: () => setSlow(!isSlow) }, text.slow);
  const stepper = (d: number, label: string) => h("button.icon.step", { "aria-label": label, click: () => step(d) }, icon(d < 0 ? "back" : "next"));
  const meter = h("div.meter", {}, h("div.row", {}, stepper(-1, deepWords.previous), stepper(1, deepWords.following), clock, slow));
  const save = h("a.action", { download: `TAS${level}.tas` }, icon("save"), text.save);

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
    const t = timeline(run, other, start, first, picture.end, (f) => (setPlaying(false), seek(f)), depth ? (...a) => depth.chart(...a) : undefined);
    lines ? lines.root.replaceWith(t.root) : meter.append(t.root);
    lines = t;
    save.href = URL.createObjectURL(new Blob([run.tas], { type: "text/plain" }));
    seek(first);
  }
  function seek(f: number) {
    [at, shown] = [f, -1];
    stage.wake();
  }
  function step(d: number) {
    setPlaying(false);
    seek(Math.max(first, Math.min(picture.end, Math.floor(at) + d)));
  }
  function show() {
    const f = Math.floor(at);
    if (f === shown) return;
    shown = f;
    if (deep) depth!.draw(picture, f);
    else {
      for (const [name, px] of Object.entries(picture.at(f))) stage.sheet(name, px);
      stage.card?.thread(picture.path.slice(start, Math.min(f, picture.path.length - 1) + 1));
    }
    lines!.at(f);
    const n = Math.min(Math.max(0, f - start), run.frames);
    clock.replaceChildren(h("b", {}, String(n)), text.of(run.frames));
    clock.classList.toggle("done", n === run.frames);
  }
  function setPlaying(on: boolean) {
    [runs, hold] = [on, 0];
    if (on && at >= picture.end) at = first;
    playing.replaceChildren(ring, icon(on ? "pause" : "play"));
    playing.setAttribute("aria-label", on ? text.pause : text.play);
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

  // In depth: what the search tried.
  let deep = false;
  const depth = entry.tried
    ? new Depth({
        c, level, ours, start, routes: entry.routes > 0,
        run: () => run,
        play: (r) => (put(r, r === ours ? record : ours), setPlaying(true)),
        redraw: () => seek(at),
      })
    : null;
  const board = h("div.board", {}, stage.canvas, depth?.plan.canvas);
  const every = h("button.pull", { click: () => turn() }, text.open);
  /** Into the in-depth view or out of it: as an address, which Back leaves. */
  let came = false;
  function turn() {
    if (deep && came) history.back();
    else location.hash = `${c}/${level}${deep ? "" : "/depth"}`;
    came = !deep;
  }
  function look(deep: boolean) {
    root.classList.toggle("deep", deep);
    stage.laid = deep;
    lay(deep ? GRAY : papers);
  }
  async function setDeep(on: boolean) {
    if (!depth || deep === on) return;
    if (on) {
      every.textContent = text.opening;
      try {
        await depth.load();
      } catch {
        every.textContent = text.again;
        look(false);
        return history.replaceState(null, "", `#${c}/${level}`);
      }
    }
    deep = on;
    // The rooms beside it, as it is seen.
    header.querySelectorAll<HTMLAnchorElement>("a.icon").forEach((a) => (a.hash = a.hash.replace("/depth", "") + (deep && a.dataset.tried !== undefined ? "/depth" : "")));
    const from = board.getBoundingClientRect().top;
    every.textContent = deep ? text.close : text.open;
    look(deep);
    if (deep) depth.show([0]);
    if (deep) lines!.chart();
    else if (run !== ours) put(ours, record);
    scrollTo(0, 0);
    fit();
    // (What goes from above the card lets it up.)
    if (!matchMedia("(prefers-reduced-motion: reduce)").matches) board.animate([{ transform: `translateY(${from - board.getBoundingClientRect().top}px)` }, { transform: "none" }], { duration: 350, easing: "ease-out" });
    setSlow(deep);
    seek(deep ? first : at);
    setPlaying(true);
  }

  // The page as it is - the run, the speed, the view - as a video.
  const video = h("div.video", { hidden: true });
  const share = h("button.action", { click: () => void film() }, icon("share"), h("span", {}, text.share));
  async function film() {
    const label = share.lastElementChild!;
    setPlaying(false);
    share.disabled = true;
    try {
      const { makeVideo } = await import("./video.ts");
      const css = (name: string) => getComputedStyle(document.documentElement).getPropertyValue(name);
      const rows: [string, string][] = [["#ff3347", text.videoRun(run.frames)], ...(other && other.frames > run.frames ? [["#83769c", text.videoRecord(other.frames)] as [string, string]] : [])];
      const still = (i: number) => {
        at = first + i;
        show();
        stage.draw();
        return { game: deep ? depth!.plan.canvas : stage.canvas, crisp: deep, title: name, category: cat.label, clock: String(Math.min(run.frames, Math.max(0, first + i - start))), lines: rows, colour: css("--table"), ink: css("--ink") };
      };
      const blob = await makeVideo(picture.end - first + 1, still, isSlow ? SLOW : 1, (p) => (label.textContent = text.making(p)));
      const file = new File([blob], `celeste-${name.replace(" ", "")}-${c}.mp4`, { type: blob.type });
      const url = URL.createObjectURL(blob);
      const can = navigator.canShare?.({ files: [file] });
      video.replaceChildren(
        h("video", { src: url, controls: true, playsinline: true, loop: true }),
        h("div.actions", {}, can && h("button.action", { click: () => void navigator.share({ files: [file] }).catch(() => {}) }, icon("share"), text.shareIt), h("a.action", { href: url, download: file.name }, icon("save"), text.saveIt)),
      );
      video.hidden = false;
      video.scrollIntoView({ behavior: "smooth", block: "nearest" });
      label.textContent = text.share;
    } catch (e) {
      label.textContent = text.noVideo((e as Error).message);
    }
    share.disabled = false;
  }

  const art = h("canvas", { width: SIDE, height: SIDE, "aria-hidden": true });
  art.getContext("2d")!.putImageData(flat(site, level, entry.poster, papers), 0, 0);
  const stamp = h("div.stamp", {}, art, h("b", {}, String(ours.frames)), h("span", {}, cat.label));
  root.replaceChildren(
    header,
    h("main.room", {},
      h("section.stage", {}, title, board),
      h("section.desk", {},
        depth?.head,
        h("div.post", {}, playing, meter),
        depth?.foot,
        depth && every,
        h("article.back", {}, h("div.words", {}, ...story(c, level, found, entry, c === "100" ? chestLuck(site.rooms[level - 1], ours.tas) : null).map((s) => h("p", {}, s))), h("div.side", {}, stamp, share, save, h("a.more", { href: "#how" }, text.more))),
        video,
      ),
    ),
  );
  put(ours, record);
  // (At once: there is a card before anything moves.)
  stage.fit();
  show();
  stage.draw();
  // The name as wide as the card; the plan as large as there is room for.
  function fit() {
    if (deep) {
      stage.wide = depth!.plan.fit(board.clientWidth, innerWidth < WIDE ? Infinity : Math.max(SIDE, innerHeight - UNDER));
      board.style.setProperty("--plan", depth!.plan.canvas.style.width);
      seek(at);
      return;
    }
    title.style.fontSize = "100px";
    title.style.fontSize = `${Math.min(220, (90 * stage.canvas.clientWidth) / (title.firstElementChild as HTMLElement).offsetWidth)}px`;
  }
  fit();
  addEventListener("resize", fit);
  const keys = (e: KeyboardEvent) => {
    const pressed = e.target instanceof HTMLButtonElement || e.target instanceof HTMLAnchorElement;
    if (e.ctrlKey || e.metaKey || e.altKey || (pressed && e.key === " ")) return;
    if (e.key === " ") setPlaying(!runs);
    else if (e.key === "ArrowLeft" || e.key === "ArrowRight") step((e.key === "ArrowLeft" ? -1 : 1) * (e.shiftKey ? 10 : 1));
    else if (deep && (e.key === "Home" || e.key === "End")) step(e.key === "Home" ? -Infinity : Infinity);
    else if (deep && e.key === "Escape") turn();
    else if (!deep || !depth!.key(e.key.toLowerCase())) return;
    e.preventDefault();
  };
  addEventListener("keydown", keys);
  setPlaying(!matchMedia("(prefers-reduced-motion: reduce)").matches);
  if (straight && depth) {
    look(true);
    void setDeep(true);
  }
  return {
    depth: (on) => void setDeep(on),
    end() {
      removeEventListener("keydown", keys);
      removeEventListener("resize", fit);
      return stage.stop();
    },
  };
}
