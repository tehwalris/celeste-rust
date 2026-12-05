// The one time axis: what each run presses on every frame, under a slider that
// moves through them. The bars are our run's, the thin gray ones the
// database's.

import { inputsOf, type Replay } from "./data.ts";
import { h, sharp } from "./dom.ts";

/** The buttons, by their bit in an input byte. */
export const BUTTONS = ["left", "right", "up", "down", "jump", "dash"];
/** The lanes, from the top. */
const ORDER = [2, 3, 0, 1, 4, 5];
const LANE = 12;
/** The exits' frames, under the lanes. */
const AXIS = 14;

export interface Timeline {
  root: HTMLElement;
  /** Frame `f` is shown. */
  at(f: number): void;
}

/** Frames `first` to `end`, from the room's load; `seek` a frame. */
export function timeline(replay: Replay, first: number, end: number, seek: (f: number) => void): Timeline {
  const { start, ours, record } = replay;
  const runs = [ours, record?.draws.length ? record : null].map((r) => (r ? { inputs: inputsOf(r.tas).slice(0, r.frames + 1), exit: start + r.frames } : null));
  const keys = ORDER.map((b) => h("span", {}, BUTTONS[b]));
  const canvas = h("canvas", { style: `height:${LANE * ORDER.length + AXIS}px`, "aria-hidden": true });
  sharp(canvas, (ctx, w, height) => {
    const x = (f: number) => ((f - first) / (end - first)) * w;
    ORDER.forEach((_, lane) => {
      ctx.fillStyle = "#1a1c2e";
      ctx.fillRect(0, lane * LANE + 1, w, LANE - 2);
    });
    runs.forEach((run, ghost) =>
      ORDER.forEach((bit, lane) => {
        ctx.fillStyle = ghost ? "#7d8099" : "#fff1e8";
        const [y, tall] = ghost ? [LANE - 4, 2] : [2, LANE - 6];
        // A press is one bar, however long it is held.
        for (let i = 0, from = -1; run && i <= run.inputs.length; i++) {
          const on = ((run.inputs[i] ?? 0) >> bit) & 1;
          if (on && from < 0) from = i;
          if (!on && from >= 0) {
            ctx.fillRect(x(start + from) + 0.5, lane * LANE + y, x(start + i) - x(start + from) - 1, tall);
            from = -1;
          }
        }
      }),
    );
    // Where each run is out of the room.
    [1, 0].forEach((ghost) => {
      const run = runs[ghost];
      if (!run) return;
      ctx.fillStyle = ghost ? "#a3a6bf" : "#ffa300";
      ctx.fillRect(Math.min(x(run.exit), w - 2), 0, 2, height - AXIS);
      ctx.font = "600 11px system-ui, sans-serif";
      ctx.textAlign = "right";
      // Two exits close together: the database's is told by the page's text.
      const near = ghost && x(run.exit) - x(runs[0]!.exit) < 20;
      if (!near) ctx.fillText(String(run.exit - start), Math.min(x(run.exit) + 2, w), height - 2);
    });
  });
  const slider = h("input", { type: "range", min: first, max: end, step: 1, "aria-label": "Frame", input: () => seek(slider.valueAsNumber) });
  return {
    root: h("div.timeline", {}, h("div.keys", { "aria-hidden": true }, ...keys), h("div.lanes", {}, canvas, slider)),
    at(f) {
      slider.valueAsNumber = f;
      slider.setAttribute("aria-valuetext", `frame ${Math.max(0, f - start)}`);
      const byte = runs[0]!.inputs[f - start] ?? 0;
      keys.forEach((k, lane) => k.classList.toggle("on", !!((byte >> ORDER[lane]) & 1)));
    },
  };
}
