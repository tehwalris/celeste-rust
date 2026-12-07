// THE CARD ON THE TABLE: it unfolds, leans towards the pointer or as the phone
// is held, and its tissues go in and out. Flat where it cannot be 3D (or no
// longer can), and still for whoever asked for less motion.

import { Diorama, type Pose, type Sheet } from "./diorama.ts";
import type { Papers } from "./paper.ts";
import { SIDE } from "./screen.ts";

const calm = matchMedia("(prefers-reduced-motion: reduce)").matches;
const near = (v: number, most: number) => Math.max(-most, Math.min(most, v));
/** How it is looked at when nothing moves it. */
const REST = { yaw: -0.05, pitch: 0.13 };

export class Stage {
  /** None: the card is flat. */
  card: Diorama | null = null;
  canvas: HTMLCanvasElement;
  /** The tissue on top; -1: none is in; 3: all are out, every run is shown. */
  top = -1;
  /** The tissues' frame. */
  frame = 0;
  private readonly tick: (dt: number) => boolean;
  private readonly sheets = new Map<string, Sheet>();
  private readonly pose: Pose = { open: calm ? 1 : 0, ...REST, pulled: [1, 1, 1], thread: 1, many: 0, frame: 0, time: 0 };
  private readonly lean = { ...REST };
  private readonly off = new AbortController();
  private readonly sizes = new ResizeObserver(() => this.fit());
  private readonly flattened: () => void;
  /** Whether it is to be open: 1, or 0. */
  private opened = 1;
  /** Its pixels a CSS pixel; how many frames of late came late. */
  private sharp = Math.min(2.5, devicePixelRatio);
  private late = 0;
  private asked = 0;
  private last = 0;

  /** `tick(seconds)` before each picture, true to be called again; `tap` a
   *  pixel of the room; `flattened`: there is no 3D. */
  constructor(canvas: HTMLCanvasElement, papers: Papers, night: number, tick: (dt: number) => boolean, tap: (x: number, y: number) => void, flattened: () => void) {
    [this.canvas, this.tick, this.flattened] = [canvas, tick, flattened];
    this.sizes.observe(canvas);
    const { signal } = this.off;
    signal.addEventListener("abort", () => this.sizes.disconnect());
    try {
      this.card = new Diorama(canvas, papers, night);
      canvas.addEventListener("webglcontextlost", () => !signal.aborted && this.flatten());
    } catch (e) {
      console.warn(e);
      this.flatten();
    }
    let down: { x: number; y: number } | null = null;
    canvas.addEventListener("pointerdown", (e) => (down = { x: e.clientX, y: e.clientY }));
    canvas.addEventListener("pointerup", (e) => {
      const r = canvas.getBoundingClientRect();
      const [x, y] = [(e.clientX - r.left) / r.width, (e.clientY - r.top) / r.height];
      if (down && this.card && Math.hypot(e.clientX - down.x, e.clientY - down.y) < 10) tap(...this.card.pick(x, y));
    });
    if (calm) return;
    const lean = (yaw: number, pitch: number) => {
      Object.assign(this.lean, { yaw, pitch });
      this.wake();
    };
    addEventListener("pointermove", (e) => {
      const r = canvas.getBoundingClientRect();
      if (e.pointerType === "mouse") lean(-0.28 * near((2 * (e.clientX - r.left)) / r.width - 1, 1), 0.12 + 0.12 * near((2 * (e.clientY - r.top)) / r.height - 1, 1));
      else if (e.target === canvas && down) lean(near(REST.yaw + (e.clientX - down.x) * 0.006, 0.6), this.lean.pitch);
    }, { signal });
    for (const e of ["pointerup", "pointercancel"]) addEventListener(e, () => ((down = null), lean(REST.yaw, REST.pitch)), { signal });
    // As the phone is held; how it is held for long is how it is at rest.
    let held: [number, number] | null = null;
    addEventListener("deviceorientation", ({ gamma, beta }) => {
      if (gamma == null || beta == null || down) return;
      held = held ? [held[0] + (gamma - held[0]) * 0.01, held[1] + (beta - held[1]) * 0.01] : [gamma, beta];
      lean(REST.yaw - near((gamma - held[0]) * 0.012, 0.25), REST.pitch - near((beta - held[1]) * 0.008, 0.12));
    }, { signal });
  }

  /** Flat from now on, on a canvas of its own: the old one is WebGL's. */
  private flatten() {
    const flat = this.canvas.cloneNode() as HTMLCanvasElement;
    flat.classList.add("flat");
    this.canvas.replaceWith(flat);
    this.sizes.observe(flat);
    [this.canvas, this.card, this.top] = [flat, null, -1];
    this.flattened();
    this.wake();
  }

  /** As large as it is shown. */
  fit() {
    const d = this.card ? this.sharp : SIDE / this.canvas.clientWidth;
    [this.canvas.width, this.canvas.height] = [this.canvas.clientWidth, this.canvas.clientHeight].map((v) => Math.round(v * d));
    this.wake();
  }

  sheet(name: string, px: Sheet) {
    this.sheets.set(name, px);
    this.card?.sheet(name, px);
  }

  /** Something changed, or goes on changing. */
  wake() {
    if (this.asked || this.off.signal.aborted) return;
    this.last = performance.now();
    this.asked = requestAnimationFrame((t) => this.go(t));
  }

  /** Folds the card up, and is over. */
  async stop() {
    this.opened = 0;
    if (this.card && !calm) {
      this.wake();
      await new Promise((r) => setTimeout(r, 420));
    }
    this.off.abort();
    cancelAnimationFrame(this.asked);
    this.card?.end();
  }

  private go(now: number) {
    // (A frame's time can be before `wake`'s.)
    const dt = Math.max(0, Math.min(0.1, (now - this.last) / 1000));
    [this.last, this.asked] = [now, 0];
    // Too much for this phone: less sharp.
    this.late = Math.max(0, this.late + (dt > 0.03 ? 1 : -1));
    if (this.late > 20 && this.sharp > 1) {
      [this.sharp, this.late] = [Math.max(1, this.sharp * 0.75), 0];
      this.fit();
    }
    const { pose, lean, top } = this;
    let moving = pose.open < 0.6 || this.tick(dt);
    const ease = (v: number, to: number, rate: number) => {
      if (calm || Math.abs(to - v) < 0.002) return to;
      moving = true;
      return v + (to - v) * (1 - Math.exp(-dt * rate));
    };
    pose.time += calm ? 0 : dt;
    pose.open = ease(pose.open, this.opened, this.opened ? 3.2 : 8);
    // Faced while there is a tissue to read.
    const face = top >= 0 && top < 3 ? 0.35 : 1;
    pose.yaw = ease(pose.yaw, lean.yaw * face, 5);
    pose.pitch = ease(pose.pitch, lean.pitch * face, 5);
    pose.pulled = pose.pulled.map((p, i) => ease(p, top >= 0 && i >= top ? 0 : 1, 2.8));
    // (On the last tissue the thread would hide what is left.)
    pose.thread = ease(pose.thread, top === 2 ? 0.15 : 1, 4);
    pose.many = ease(pose.many, top === 3 ? 1 : 0, 4);
    this.draw();
    if (moving) this.asked = requestAnimationFrame((t) => this.go(t));
  }

  /** The card as it is now. */
  draw() {
    if (this.card) return this.card.draw({ ...this.pose, frame: this.frame });
    const image = new ImageData(SIDE, SIDE);
    for (const name of ["far", "ground", "objects", "ghost", "player"]) this.sheets.get(name)?.forEach((v, i, px) => px[i | 3] && (image.data[i] = v));
    this.canvas.getContext("2d")!.putImageData(image, 0, 0);
  }
}
