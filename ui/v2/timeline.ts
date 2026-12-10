// The one time axis: what a run presses on every frame, as the lines of a
// postmark, under a slider that moves through them; under each line, what the
// other run presses.

import { inputsOf, type Run } from "./data.ts";
import { h, sharp } from "./dom.ts";
import { room as text } from "./text.ts";

/** The lanes, from the top: a button by its bit in an input byte. */
const ORDER = [2, 3, 0, 1, 4, 5];
const LANE = 13;
/** The exits' frames, under the lanes. */
const AXIS = 14;

export interface Timeline {
  root: HTMLElement;
  /** Frame `f` is shown. */
  at(f: number): void;
  /** The chart has something to show. */
  chart(): void;
}

/** Frames `first` to `end`, from the room's load, of `run` and `other`, whose
 *  clocks are 0 at `start`; `seek` a frame; `chart` draws what is over them in
 *  the in-depth view, `x` where a frame is. */
export function timeline(run: Run, other: Run | null, start: number, first: number, end: number, seek: (f: number) => void, chart?: (ctx: CanvasRenderingContext2D, w: number, h: number, x: (f: number) => number) => void): Timeline {
  const place = (w: number) => (f: number) => ((f - first) / (end - first)) * w;
  const runs = [run, other].map((r) => (r ? { inputs: inputsOf(r.tas).slice(0, r.frames + 1), exit: start + r.frames } : null));
  const keys = ORDER.map((b) => h("span", {}, text.buttons[b]));
  const canvas = h("canvas", { style: `height:${LANE * ORDER.length + AXIS}px`, "aria-hidden": true });
  sharp(canvas, (ctx, w, height) => {
    const x = place(w);
    const ink = getComputedStyle(canvas).color;
    ctx.strokeStyle = ctx.fillStyle = ink;
    ctx.lineCap = "round";
    // A postmark's lines: thin, thick while the button is held.
    const wave = (lane: number, from: number, to: number, y: number, thick: number) => {
      ctx.lineWidth = thick;
      ctx.beginPath();
      for (let u = from; u <= to; u += 2) ctx.lineTo(u, lane * LANE + y + 1.6 * Math.sin(u / 17));
      ctx.lineTo(to, lane * LANE + y + 1.6 * Math.sin(to / 17));
      ctx.stroke();
    };
    ORDER.forEach((_, lane) => {
      ctx.globalAlpha = 0.45;
      wave(lane, 1, w - 1, LANE / 2, 1.2);
    });
    runs.forEach((run, ghost) =>
      ORDER.forEach((bit, lane) => {
        ctx.globalAlpha = ghost ? 0.55 : 1;
        // A press is one bar, however long it is held.
        for (let i = 0, from = -1; run && i <= run.inputs.length; i++) {
          const on = ((run.inputs[i] ?? 0) >> bit) & 1;
          if (on && from < 0) from = i;
          if (!on && from >= 0) {
            wave(lane, x(start + from) + 2, Math.max(x(start + i) - 2, x(start + from) + 2.5), ghost ? LANE - 3 : LANE / 2, ghost ? 2 : 7);
            from = -1;
          }
        }
      }),
    );
    // Where each run is out of the room.
    [1, 0].forEach((ghost) => {
      const run = runs[ghost];
      if (!run) return;
      ctx.globalAlpha = ghost ? 0.6 : 1;
      ctx.fillRect(Math.min(x(run.exit), w - 2), 0, 2, height - AXIS);
      ctx.font = "600 12px Jost, sans-serif";
      ctx.textAlign = "right";
      // Two exits close together: the database's is told by the page's text.
      const near = ghost && x(run.exit) - x(runs[0]!.exit) < 20;
      if (!near) ctx.fillText(String(run.exit - start), Math.min(x(run.exit) + 2, w), height - 2);
    });
  });
  const over = chart && h("canvas.chart", { "aria-hidden": true });
  const draw = over && sharp(over, (ctx, w, tall) => chart(ctx, w, tall, place(w)));
  const slider = h("input", { type: "range", min: first, max: end, step: 1, "aria-label": text.frame, input: () => seek(slider.valueAsNumber) });
  return {
    chart: () => draw?.(),
    root: h("div.timeline", {}, h("div.keys", { "aria-hidden": true }, ...keys), h("div.lanes", {}, over, canvas, slider)),
    at(f) {
      slider.valueAsNumber = f;
      slider.setAttribute("aria-valuetext", text.frameIs(Math.max(0, f - start)));
      const byte = runs[0]!.inputs[f - start] ?? 0;
      keys.forEach((k, lane) => k.classList.toggle("on", !!((byte >> ORDER[lane]) & 1)));
    },
  };
}
