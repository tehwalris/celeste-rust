// THE IN-DEPTH VIEW of a room: what the search tried, frame by frame and pixel
// by pixel, on the room's plan (plan.ts); beside it what its numbers mean.

import { loadHeat, type Category, type Heat, type Run } from "./data.ts";
import { h, icon } from "./dom.ts";
import { loadField, type Field } from "./field.ts";
import type { Picture } from "./picture.ts";
import { Plan, RULED, ramp, ticks } from "./plan.ts";
import { routesOf, type Route, type Routes } from "./routes.ts";
import { list, merged, n, percent, depth as text } from "./text.ts";

/** The layers, by their place. */
const [REACHED, ABSTRACT, EXACT, RUNS] = [0, 1, 2, 3];
const ALL = [REACHED, ABSTRACT, EXACT, RUNS];
/** The fields told of those that tell states apart. */
const FIELDS = 6;

/** What it wants of the room's page. */
export interface Page {
  c: Category;
  level: number;
  ours: Run;
  /** The clock is 0 at this frame of the replay. */
  start: number;
  routes: boolean;
  /** The run that plays; another to play (ours: our own). */
  run(): Run;
  play(r: Run): void;
  /** What is shown is to be drawn again. */
  redraw(): void;
}

export class Depth {
  readonly plan = new Plan();
  /** The layers' tabs; their colours and the words. */
  readonly head: HTMLElement;
  readonly foot: HTMLElement;
  private readonly page: Page;
  private heat!: Heat;
  /** Per frame the states reached so far. */
  private total!: number[];
  private field!: Field;
  private found: Routes | null = null;
  private loaded: Promise<void> | null = null;
  /** The frame shown, from the room's load. */
  private f = 0;
  private readonly tabs = ALL.map((i) => h(`button.tab.t${i}`, { click: () => this.show([i]) }, h("span", {}, text.layers[i]), h("b")));
  private readonly all = h("button.tag", { click: () => this.show(this.plan.layers.length > 1 ? [REACHED] : ALL) }, text.all);
  private readonly only = h("button.tag", { click: () => this.setOnly(!this.plan.only) }, text.only);
  private readonly scale = h("div.scale");
  private readonly words = h("div.lines");
  private readonly roll = h("button.small", { click: () => this.another() }, icon("dice"), text.roll);
  private readonly home = h("button.small", { click: () => this.page.play(this.page.ours) }, text.home);
  private readonly actions = h("div.actions", {}, this.roll, this.home);

  constructor(page: Page) {
    this.page = page;
    const { canvas } = this.plan;
    canvas.role = "img";
    canvas.ariaLabel = text.picture;
    this.head = h("div.head", {}, h("div.tabs", {}, ...this.tabs));
    this.foot = h("div.foot", {}, h("div.row.colours", {}, this.scale, h("div.choices", {}, this.only, this.all)), this.words, this.actions, h("a.more", { href: "#search" }, text.more), h("p.keyboard", {}, text.keys));
  }

  /** All it shows first; a failed load may be tried again. */
  load(): Promise<void> {
    const { c, level, ours, routes } = this.page;
    return (this.loaded ??= Promise.all([loadHeat(c, level), routes ? routesOf(c, level, ours.frames) : null])
      .then(async ([heat, found]) => {
        [this.heat, this.found] = [heat, found];
        let sum = 0;
        this.total = heat.reached.map((v) => (sum += v));
        this.field = await loadField(c, level, heat.frames, found?.runs ?? []);
      })
      .catch((e) => {
        this.loaded = null;
        throw e;
      }));
  }

  show(layers: number[]) {
    this.plan.layers = layers;
    this.tabs.forEach((t, i) => t.setAttribute("aria-pressed", String(layers.includes(i))));
    this.all.setAttribute("aria-pressed", String(layers.length > 1));
    this.setOnly(this.plan.only);
    dispatchEvent(new Event("resize"));
  }

  private setOnly(on: boolean) {
    this.plan.only = on;
    this.only.setAttribute("aria-pressed", String(on));
    const layer = this.plan.layers[0];
    const { most } = this.field.layers[layer];
    this.scale.replaceChildren(
      h("div.ramp", { style: `background:${ramp(layer)}` }, ...ticks(most).map(({ at, name }) => h("span", { style: `left:${100 * at}%` }, name))),
      h("span", {}, on && layer === REACHED ? text.scaleOnly : text.scale[layer]),
      ...(layer === EXACT ? [h("span.almost", { style: `--c:${RULED[0]}` }, text.byRemainder)] : []),
      ...(layer === EXACT && this.field.first ? [h("span.almost", { style: `--c:${RULED[1]}` }, text.byLevel(this.heat.levels.slice(1).map((l) => l.spec)))] : []),
    );
    this.page.redraw();
  }

  /** A key it knows. */
  key(key: string): boolean {
    if (ALL[Number(key) - 1] !== undefined) this.show([Number(key) - 1]);
    else if (key === "g") this.all.click();
    else if (key === "f") this.only.click();
    else return false;
    return true;
  }

  /** Frame `f` of `picture`, from the room's load. */
  draw(picture: Picture, f: number) {
    this.f = Math.min(f, picture.path.length - 1);
    this.plan.draw(picture, f, this.field, text.layers);
    this.tell();
  }

  /** The search's frame that is shown. */
  private get at() {
    return Math.min(this.f + 1, this.field.frames - 1);
  }

  private tell() {
    const { heat, at, found, page } = this;
    const last = heat.levels.at(-1)!;
    const numbers = [this.total[at], heat.abstractly[at], last.exact[at], found?.runs.length ?? 0];
    this.tabs.forEach((t, i) => (t.lastElementChild!.textContent = new Intl.NumberFormat("en", { notation: "compact", maximumSignificantDigits: 3 }).format(numbers[i])));
    // The words, of the first layer shown.
    const layer = this.plan.layers[0];
    this.words.replaceChildren(...this.lines(layer, numbers).map((l) => h("p", {}, l)));
    this.actions.hidden = layer !== RUNS || !found;
    this.home.hidden = page.run() === page.ours;
  }

  private lines(layer: number, [total, here]: number[]): string[] {
    const { heat, at, found, page } = this;
    const [first, ...finer] = heat.levels;
    /** The search's frames as the clock counts them. */
    const clock = (f: number | null) => Math.max(0, Math.min(page.ours.frames, (f ?? 0) - 1 - page.start));
    const [f, optimum] = [clock(at), page.ours.frames];
    if (layer === REACHED) {
      const [fresh, before] = [heat.reached[at], heat.reached[at - 1]];
      const told = heat.fields.slice(0, FIELDS).map(([name, v], i) => (i ? text.field : text.fieldFirst)(name, n(v)));
      const more = heat.fields.length - told.length;
      return [
        before > 1 ? text.reached(f, text.states(total), n(fresh), (fresh / before).toFixed(2)) : text.reachedFirst(f, text.states(total)),
        text.reachedAll(text.states(this.total.at(-1)!), first.spec, n(heat.edges), heat.seconds < 10 ? heat.seconds.toFixed(1) : heat.seconds.toFixed(0)),
        text.apart(list(more > 0 ? [...told, text.fieldsMore(more)] : told)),
        text.merged(list(Object.keys(merged).filter((m) => heat.merged.includes(m)).map((m) => merged[m]))),
        ...(heat.level_minus_one ? [text.notFollowed(optimum)] : []),
      ];
    }
    if (layer === ABSTRACT) {
      const most = Math.max(...heat.abstractly);
      return [text.abstract(f, text.states(here), optimum), text.abstractMost(n(most), clock(heat.abstractly.indexOf(most))), text.bounds(clock(first.first), list(heat.levels.map((l) => text.bound(clock(l.bound), l.spec, text.states(l.states)))), optimum)];
    }
    if (layer === EXACT) {
      const [some, left, share] = [heat.some[at], first.exact[at], heat.share[at]?.map(percent)];
      return [
        text.exact(f, n(left), n(here)),
        ...(finer.length ? [text.exactFiner(list(finer.map((l) => text.exactLevel(n(l.exact[at]), l.spec))))] : []),
        ...(here > some ? [text.exactNever(n(here - some))] : []),
        ...(some > left ? [text.exactElsewhere(n(some - left))] : []),
        ...(share ? [text.exactShare(share[0] === share[1] ? share[0] : text.to(share[0], share[1]))] : []),
      ];
    }
    if (!found) return [text.noRuns];
    const { runs, ways } = found;
    const pixels = (i: number) => this.field.layers[i].ever.reduce((a, _, p) => a + Number(this.field.layers[i].counts[p * this.field.frames + at] > 0), 0);
    const i = runs.indexOf(page.run() as Route);
    return [
      ways === null ? text.runsMany(optimum, n(runs.length)) : ways === "1" ? text.runsOne(optimum) : Number(ways) <= runs.length ? text.runsAll(optimum, n(runs.length)) : text.runsSome(optimum, n(BigInt(ways)), n(runs.length)),
      text.runsPixels(f, pixels(RUNS), pixels(EXACT)),
      ...(i < 0 ? [] : [text.playing(i + 1, runs.length)]),
    ];
  }

  /** One of the runs plays, another than now. */
  private another() {
    const all = this.found!.runs;
    const pool = all.length > 1 ? all.filter((r) => r !== this.page.run()) : all;
    this.page.play(pool[Math.floor(Math.random() * pool.length)]);
  }

  /** The states per frame, on a log scale; `x`: where a frame is. */
  chart(ctx: CanvasRenderingContext2D, w: number, tall: number, x: (f: number) => number) {
    if (!this.heat) return;
    const { heat } = this;
    const top = Math.max(1, Math.ceil(Math.log10(this.total.at(-1)!)));
    const y = (v: number) => tall - 5 - (Math.log10(v) / top) * (tall - 18);
    const look = getComputedStyle(ctx.canvas);
    [ctx.font, ctx.fillStyle, ctx.lineJoin] = ["500 11px Jost, sans-serif", look.color, "round"];
    for (let i = 0; i <= top; i += top > 4 ? 2 : 1) {
      ctx.globalAlpha = 0.18;
      ctx.fillRect(0, y(10 ** i), w, 1);
      ctx.globalAlpha = 0.75;
      ctx.fillText(ticks(10 ** top).find((t) => Math.abs(t.at * top - i) < 0.01)?.name ?? String(10 ** i), 2, y(10 ** i) - 2);
    }
    ctx.globalAlpha = 1;
    const lines = [heat.reached, this.total, heat.abstractly, heat.levels.at(-1)!.exact];
    lines.forEach((counts, i) => {
      // (The new ones alone, thin.)
      [ctx.lineWidth, ctx.strokeStyle] = [i ? 2 : 1, look.getPropertyValue(`--layer${Math.max(0, i - 1)}`)];
      ctx.beginPath();
      // (The search's frame 1 is the replay's first.)
      counts.forEach((v, f) => v && x(f - 1) >= 0 && ctx.lineTo(x(f - 1), y(v)));
      ctx.stroke();
    });
  }
}
