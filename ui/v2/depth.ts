// THE IN-DEPTH VIEW of a room: what the search tried, frame by frame and pixel
// by pixel, on the room's plan (plan.ts); beside it what its numbers mean.

import { loadHeat, loadStates, type Category, type Heat, type Run, type States } from "./data.ts";
import { h, icon } from "./dom.ts";
import { about, loadField, loadProbe, place, type Counts, type Field } from "./field.ts";
import type { Picture } from "./picture.ts";
import { Plan, RULED, ramp, ticks, type Point } from "./plan.ts";
import { routesOf, type Route, type Routes } from "./routes.ts";
import { SIDE } from "./screen.ts";
import { list, merged, n, percent, depth as text } from "./text.ts";

/** The layers, by their place. */
const [REACHED, ABSTRACT, EXACT, RUNS] = [0, 1, 2, 3];
const ALL = [REACHED, ABSTRACT, EXACT, RUNS];
/** The fields told of those that tell states apart; a pixel's states told one by
 *  one, at most. */
const FIELDS = 6;
const TOLD = 2;

/** A tap finds a pixel this near, the nearest first. */
const NEAR = Array.from({ length: 81 }, (_, i): Point => [(i % 9) - 4, Math.floor(i / 9) - 4]).sort((a, b) => Math.hypot(...a) - Math.hypot(...b));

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
  /** The layers' tabs and a pixel's numbers; their colours and the words. */
  readonly head: HTMLElement;
  readonly foot: HTMLElement;
  private readonly page: Page;
  private heat!: Heat;
  /** Per frame the states reached so far. */
  private total!: number[];
  private field!: Field;
  private found: Routes | null = null;
  private states!: States;
  /** What the states reached are (`loadProbe`), once a pixel is asked about. */
  private probe: Uint8Array[] | null = null;
  private asked = false;
  private loaded: Promise<void> | null = null;
  /** The pixel tapped (a pointer over another marks that). */
  private pinned: Point | null = null;
  /** The frame shown, from the room's load, and where its player is. */
  private f = 0;
  private player: Point = [0, 0];
  private readonly tabs = ALL.map((i) => h(`button.tab.t${i}`, { click: () => this.show([i]) }, h("span", {}, text.layers[i]), h("b")));
  private readonly all = h("button.tag", { click: () => this.show(this.plan.layers.length > 1 ? [REACHED] : ALL) }, text.all);
  private readonly only = h("button.tag", { click: () => this.setOnly(!this.plan.only) }, text.only);
  private readonly scale = h("div.scale");
  private readonly reading = h("div.reading");
  private readonly words = h("div.lines");
  private readonly roll = h("button.small", { click: () => this.another() });
  private readonly home = h("button.small", { click: () => this.page.play(this.page.ours) }, text.home);
  private readonly actions = h("div.actions", {}, this.roll, this.home);

  constructor(page: Page) {
    this.page = page;
    const { canvas } = this.plan;
    canvas.role = "img";
    canvas.ariaLabel = text.picture;
    this.head = h("div.head", {}, h("div.tabs", {}, ...this.tabs), this.reading);
    this.foot = h("div.foot", {}, h("div.row.colours", {}, this.scale, h("div.choices", {}, this.only, this.all)), this.words, this.actions, h("a.more", { href: "#search" }, text.more), h("p.keyboard", {}, text.keys));
    const point = (at: Point | null) => {
      this.plan.mark = at;
      if (at) void this.ask();
      this.page.redraw();
    };
    canvas.addEventListener("pointermove", (e) => e.pointerType === "mouse" && point(this.plan.pick(e) ?? this.pinned));
    canvas.addEventListener("pointerleave", () => point(this.pinned));
    canvas.addEventListener("click", (e) => {
      const at = this.near(this.plan.pick(e as PointerEvent));
      this.pinned = at && this.pinned && at.every((v, i) => v === this.pinned![i]) ? null : at;
      point(this.pinned);
    });
  }

  /** The pixel nearest to one that was tapped that has anything on it, if any
   *  near has. */
  private near(tapped: Point | null): Point | null {
    const { counts } = this.field.layers[this.plan.layers[0]];
    const some = ([x, y]: Point) => x >= 0 && y >= 0 && x < SIDE && y < SIDE && counts[(y * SIDE + x) * this.field.frames + this.at] > 0;
    return tapped && (NEAR.map(([x, y]): Point => [tapped[0] + x, tapped[1] + y]).find(some) ?? tapped);
  }

  /** All it shows first; a failed load may be tried again. */
  load(): Promise<void> {
    const { c, level, ours, routes } = this.page;
    return (this.loaded ??= Promise.all([loadHeat(c, level), loadStates(c, level), routes ? routesOf(c, level, ours.frames) : null])
      .then(async ([heat, states, found]) => {
        [this.heat, this.states, this.found] = [heat, states, found];
        let sum = 0;
        this.total = heat.reached.map((v) => (sum += v));
        this.field = await loadField(c, level, heat.frames, found?.runs ?? []);
      })
      .catch((e) => {
        this.loaded = null;
        throw e;
      }));
  }

  /** What the states of a pixel are. */
  private async ask() {
    if (this.asked) return;
    this.asked = true;
    const { c, level } = this.page;
    try {
      this.probe = await loadProbe(c, level, this.field.frames);
      this.page.redraw();
    } catch {
      this.asked = false;
    }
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
    this.player = place(this.field, picture.path, this.f)!;
    this.plan.draw(picture, f, this.field, text.layers);
    this.tell();
  }

  /** The search's frame that is shown. */
  private get at() {
    return Math.min(this.f + 1, this.field.frames - 1);
  }

  /** A layer's count at the pixel marked, or the player's. */
  private here(counts: Counts | Uint8Array): number {
    const [x, y] = this.plan.mark ?? this.player;
    return counts[(y * SIDE + x) * this.field.frames + this.at];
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
    const here = this.plan.mark ? this.through().length : 0;
    this.roll.replaceChildren(icon("dice"), here ? text.rollHere(here) : text.roll);
    this.read();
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

  /** The pixel's numbers. */
  private read() {
    const [x, y] = this.plan.mark ?? this.player;
    const [reached, abstract, exact, runs] = this.field.layers.map((l) => this.here(l.counts));
    const states = this.states.frames[this.at].filter((s) => s[0] === y * SIDE + x);
    const told = states.slice(0, states.length > TOLD ? TOLD - 1 : TOLD);
    const cell = (i: number, what: string) => h(`div.t${i}`, {}, text.layers[i], h("span", {}, what));
    this.reading.replaceChildren(
      // (The player's x and y are its sprite's corner.)
      h("p", {}, h("b", {}, text.pixel(x - 4, y - 4)), this.plan.mark ? "" : text.hint),
      cell(REACHED, text.pixelReached(reached, this.here(this.field.fresh), this.probe && about(this.here(this.probe[1])), this.probe && this.here(this.probe[0]) / 16)),
      cell(ABSTRACT, n(abstract)),
      cell(EXACT, text.pixelExact(exact, this.field.first && this.here(this.field.first), this.heat.levels[0].spec)),
      ...(this.found ? [cell(RUNS, text.pixelRuns(runs, this.through([x, y]).length))] : []),
      ...told.map(([, many, [x, y, djump, dash, grace], share]) => h("p.state", {}, text.state(many, x, y, djump, dash, grace, share))),
      ...(states.length > told.length ? [h("p.state", {}, text.moreStates(states.length - told.length))] : []),
    );
  }

  /** The runs through a pixel, on any frame (none: all). */
  private through(mark: Point | null = this.plan.mark): Route[] {
    const runs = this.found?.runs ?? [];
    return mark ? runs.filter((r) => r.path.some((p) => p && p[0] === mark[0] && p[1] === mark[1])) : runs;
  }

  /** One of the runs through the pixel marked plays, another than now. */
  private another() {
    const some = this.through();
    const all = some.length ? some : this.found!.runs;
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
