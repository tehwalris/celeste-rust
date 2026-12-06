// A room's page: the run plays at once, the database's as its ghost.

import { CATEGORIES, FPS, LEVELS, loadHeat, nameOf, seconds, type Category, type Entry, type Heat, type Replay, type Site } from "./data.ts";
import { h, icon } from "./dom.ts";
import { Picture } from "./picture.ts";
import { SIDE } from "./screen.ts";
import { timeline } from "./timeline.ts";

/** The jump into the room is shown from this many frames before it ends. */
const LEAD = 10;
/** The last frame stays this long, seconds. */
const HOLD = 1.2;
const SLOW = 4;

const count = new Intl.NumberFormat("en");

/** The page's sentences. */
function story(c: Category, level: number, replay: Replay, entry: Entry): string[] {
  const { ours, record } = replay;
  const berry = c === "100" ? " with the strawberry" : "";
  const gain = record && record.frames - ours.frames;
  const frames = (n: number) => `${n} frame${n === 1 ? "" : "s"}`;
  const against = !record ? "." : gain ? `: ${frames(gain)} faster than the best run in the community's database, the gray ghost.` : record.draws.length ? ", as fast as the best run in the community's database (the gray ghost, where they part)." : ", and is the best run in the community's database.";
  return [
    `This run leaves ${nameOf(level)}${berry} after ${frames(ours.frames)} (${seconds(ours.frames)})${against}`,
    `A program searched every way to play the room, in a model of the game, and found nothing faster.${entry[2] ? " You can watch it do so." : ""}`,
    "The replay is a recording of the real game, running on a real PICO-8.",
  ];
}

/** The page into `root` (`found`: null where the room has no run yet); what it returns
 *  stops it. */
export function roomPage(root: HTMLElement, site: Site, c: Category, level: number, found: Replay | null): () => void {
  const entry = site.runs[c]?.[level];
  const cat = CATEGORIES.find((x) => x.id === c)!;
  const step = (d: number) => {
    const there = LEVELS.filter((l) => site.runs[c]?.[l] && (l - level) * d > 0);
    const to = there.at(d < 0 ? -1 : 0);
    const what = d < 0 ? "Previous" : "Next";
    return to ? h("a.icon", { href: `#${c}/${to}`, "aria-label": `${what} room: ${nameOf(to)}` }, icon(d < 0 ? "back" : "next")) : h("span.icon");
  };
  const header = h("header.bar", {}, h("a.home", { href: `#${c}` }, icon("back"), "All rooms"), h("h1", {}, nameOf(level), h("small", {}, cat.label)), h("nav", { "aria-label": "Rooms" }, step(-1), step(1)));
  if (!entry || !found) {
    root.replaceChildren(header, h("p.empty", {}, "There is no run for this room yet."));
    return () => {};
  }
  const replay: Replay = found;
  const picture = new Picture(site, level, replay);
  const first = Math.max(0, replay.start - LEAD);
  const image = new ImageData(SIDE, SIDE);

  const canvas = h("canvas", { width: SIDE, height: SIDE, role: "img", "aria-label": `Replay of ${nameOf(level)}, ${cat.label}` });
  const clock = h("output.clock", { "aria-hidden": true });
  const lines = timeline(replay, first, picture.end, (f) => (setPlaying(false), seek(f)));
  const playing = h("button.play", { click: () => setPlaying(!runs) });
  const slow = h("button.pill", { "aria-pressed": false, click: () => setSlow(!isSlow) }, "Slow motion");

  let [at, runs, isSlow, heat] = [first, false, false, null as Heat | null];
  let [frame, last, hold] = [0, 0, 0];

  const seek = (f: number) => {
    at = f;
    show();
  };
  function show() {
    const f = Math.floor(at);
    picture.paint(f, image);
    canvas.getContext("2d")!.putImageData(image, 0, 0);
    lines.at(f);
    const n = Math.max(0, f - replay.start);
    clock.replaceChildren(h("b", {}, String(Math.min(n, replay.ours.frames))), ` / ${replay.ours.frames}`);
    clock.classList.toggle("done", n >= replay.ours.frames);
    if (heat) tell(heat, f + 1);
  }
  function setPlaying(on: boolean) {
    runs = on;
    if (on && at >= picture.end) at = first;
    last = performance.now();
    hold = 0;
    playing.replaceChildren(icon(on ? "pause" : "play"));
    playing.setAttribute("aria-label", on ? "Pause" : "Play");
    if (on) frame = requestAnimationFrame(tick);
    else cancelAnimationFrame(frame);
  }
  function setSlow(on: boolean) {
    isSlow = on;
    slow.setAttribute("aria-pressed", String(on));
  }
  function tick(now: number) {
    const dt = Math.min(0.1, (now - last) / 1000);
    last = now;
    if (at >= picture.end) {
      hold += dt;
      if (hold > HOLD) [at, hold] = [first, 0];
    } else at = Math.min(picture.end, at + (dt * FPS) / (isSlow ? SLOW : 1));
    show();
    frame = requestAnimationFrame(tick);
  }

  // What the search tried.
  const [met, left] = [h("span"), h("span")];
  const legend = h("dl.legend", { hidden: true }, h("div.met", {}, h("dt", {}, "Reached so far"), h("dd", {}, met)), h("div.left", {}, h("dt", {}, "Still on record pace"), h("dd", {}, left)));
  const tell = (x: Heat, f: number) =>
    [x.met[Math.min(f, x.met.length - 1)], x.left[f] ?? 0].forEach((n, i) => [met, left][i].replaceChildren(h("b", {}, count.format(n)), n === 1 ? "situation" : "situations"));
  const every = h("button.every", { click: () => void toggle() }, "Show every possibility");
  let loaded: Promise<Heat> | null = null;
  async function toggle() {
    const on = !heat;
    every.textContent = on ? "Show just the run" : "Show every possibility";
    every.classList.toggle("on", on);
    heat = on ? await (loaded ??= loadHeat(c, level)) : null;
    picture.tried = heat;
    legend.hidden = !on;
    setSlow(on);
    if (on) [at] = [first];
    if (!runs) setPlaying(true);
  }

  // The page as it is - the speed, what the search tried - as a video.
  const video = h("div.video", { hidden: true });
  const share = h("button.action", { click: () => void film() }, icon("share"), h("span", {}, "Share as video"));
  async function film() {
    const label = share.lastElementChild!;
    setPlaying(false);
    share.disabled = true;
    try {
      const { makeVideo } = await import("./video.ts");
      const { ours, record, start } = replay;
      const ghost = record?.draws.length ? record : null;
      const lines: [string, string][] = heat ? [["#29adff", "Reached so far"], ["#ffa300", "Still on record pace"]] : [["#ff004d", `This run: ${ours.frames} frames`], ...(ghost ? [["#83769c", `The best before: ${ghost.frames} frames`] as [string, string]] : [])];
      const still = (i: number) => {
        seek(first + i);
        return { game: canvas, title: nameOf(level), category: cat.label, clock: String(Math.min(ours.frames, Math.max(0, first + i - start))), lines };
      };
      const blob = await makeVideo(picture.end - first + 1, still, isSlow ? SLOW : 1, (p) => (label.textContent = `Making the video: ${Math.round(100 * p)}%`));
      const file = new File([blob], `celeste-${nameOf(level).replace(" ", "")}-${c}.mp4`, { type: blob.type });
      const url = URL.createObjectURL(blob);
      const can = navigator.canShare?.({ files: [file] });
      video.replaceChildren(
        h("video", { src: url, controls: true, playsinline: true, loop: true }),
        h("div.actions", {}, can && h("button.action.main", { click: () => void navigator.share({ files: [file] }).catch(() => {}) }, icon("share"), "Share"), h("a.action", { href: url, download: file.name }, icon("save"), "Save")),
      );
      video.hidden = false;
      video.scrollIntoView({ behavior: "smooth", block: "nearest" });
      label.textContent = "Share as video";
    } catch (e) {
      label.textContent = `No video: ${(e as Error).message}`;
    }
    share.disabled = false;
  }

  const file = `TAS${level}.tas`;
  const save = h("a.action", { download: file, href: URL.createObjectURL(new Blob([replay.ours.tas], { type: "text/plain" })) }, icon("save"), "Download TAS");

  root.replaceChildren(
    header,
    h("main.room", {},
      h("section.stage", {}, canvas, h("div.controls", {}, playing, clock, slow), lines.root),
      h("section.about", {}, entry[2] && every, legend, ...story(c, level, replay, entry).map((s) => h("p", {}, s)), h("div.actions", {}, share, save), video, h("p.more", {}, h("a", { href: "#how" }, "How it works, and what it can't show"))),
    ),
  );
  // Every pixel of the game a whole number of the screen's.
  const stage = canvas.parentElement!;
  const fit = () => {
    stage.style.removeProperty("--game");
    const d = devicePixelRatio;
    stage.style.setProperty("--game", `${Math.max(1, Math.floor((stage.clientWidth * d) / SIDE)) * (SIDE / d)}px`);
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
  show();
  setPlaying(!matchMedia("(prefers-reduced-motion: reduce)").matches);
  return () => {
    setPlaying(false);
    removeEventListener("keydown", keys);
    removeEventListener("resize", fit);
  };
}
