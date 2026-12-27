// THE IN-DEPTH VIEW of a room: what the search tried, frame by frame and pixel
// by pixel, on the room's plan (plan.ts); beside it what its numbers mean.

import { loadHeat, type Category, type Heat, type Run } from "./data.ts";
import { h, icon } from "./dom.ts";
import { loadField, type Field } from "./field.ts";
import type { Picture } from "./picture.ts";
import { Plan, ramp, ticks } from "./plan.ts";
import { routesOf, type Routes } from "./routes.ts";
import { depth as text } from "./text.ts";

/** The layers, by their place. */
const [REACHED, ABSTRACT, EXACT, RUNS] = [0, 1, 2, 3];
const ALL = [REACHED, ABSTRACT, EXACT, RUNS];
/** The chart's lines, in the order they are drawn: the states new on each frame,
 *  reached so far, abstract, exact; in their layers' colours, the first thin. */
const LINES = [REACHED, REACHED, ABSTRACT, EXACT];
const WIDE = [1, 2, 2, 2];
/** Its legend: the lines in the order they are told. */
const TOLD = [1, 0, 2, 3];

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
  /** The layers' tabs and, under them, what the one shown is; the chart's
   *  legend and the colours. */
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
  // (A name wraps after its commas only: "Can win, / no rem".)
  private readonly tabs = ALL.map((i) => h(`button.tab.t${i}`, { click: () => this.show([i]) }, h("span", {}, ...text.layers[i].split(/(?<=,) /).flatMap((w, k) => [k ? " " : "", h("span.nb", {}, w)])), h("b")));
  /** What each layer is, and all four; on top of each other, so that the panel
   *  is as tall as the longest at any width, whichever is shown. */
  private readonly about = [...ALL, ALL.length].map(() => h("div", {}, h("p")));
  private readonly panel = h("div.panel", {}, ...this.about);
  private readonly all = h("button.tag", { click: () => this.show(this.plan.layers.length > 1 ? [REACHED] : ALL) }, text.all);
  private readonly only = h("button.tag", { click: () => this.setOnly(!this.plan.only) }, text.only);
  private readonly scale = h("div.scale");
  private readonly roll = h("button.small", { click: () => this.another() }, icon("dice"), text.roll);
  private readonly home = h("button.small", { click: () => this.page.play(this.page.ours) }, text.home);
  private readonly actions = h("div.actions", {}, this.roll, this.home);

  constructor(page: Page) {
    this.page = page;
    const { canvas } = this.plan;
    canvas.role = "img";
    canvas.ariaLabel = text.picture;
    this.head = h("div.head", {}, h("div.tabs", {}, ...this.tabs), this.panel);
    this.about[RUNS].append(this.actions);
    const told = text.legend(text.layers);
    const legend = h("ul.legend", {}, ...TOLD.map((i, k) => h("li", { style: `--c:var(--layer${LINES[i]});--w:${WIDE[i]}px` }, told[k])));
    this.foot = h("div.foot", {}, legend, h("div.row.colours", {}, this.scale, h("div.choices", {}, this.only, this.all)));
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
        const about = [...text.about(text.layers, heat.levels.length > 1), text.aboutAll];
        if (!found) about[RUNS] = text.noRuns;
        this.about.forEach((a, i) => (a.firstElementChild!.textContent = about[i]));
        this.actions.hidden = !found;
      })
      .catch((e) => {
        this.loaded = null;
        throw e;
      }));
  }

  show(layers: number[]) {
    this.plan.layers = layers;
    const all = layers.length > 1;
    this.tabs.forEach((t, i) => t.setAttribute("aria-pressed", String(layers.includes(i))));
    this.about.forEach((a, i) => a.classList.toggle("on", i === (all ? ALL.length : layers[0])));
    this.head.classList.toggle("all", all);
    this.panel.style.setProperty("--c", all ? null : `var(--layer${layers[0]})`);
    this.all.setAttribute("aria-pressed", String(all));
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
    const numbers = [this.total[at], heat.abstractly[at], heat.levels.at(-1)!.exact[at], found?.runs.length ?? 0];
    this.tabs.forEach((t, i) => (t.lastElementChild!.textContent = new Intl.NumberFormat("en", { notation: "compact", maximumSignificantDigits: 3 }).format(numbers[i])));
    this.home.hidden = page.run() === page.ours;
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
    [heat.reached, this.total, heat.abstractly, heat.levels.at(-1)!.exact].forEach((counts, i) => {
      [ctx.lineWidth, ctx.strokeStyle] = [WIDE[i], look.getPropertyValue(`--layer${LINES[i]}`)];
      ctx.beginPath();
      // (The search's frame 1 is the replay's first.)
      counts.forEach((v, f) => v && x(f - 1) >= 0 && ctx.lineTo(x(f - 1), y(v)));
      ctx.stroke();
    });
  }
}
