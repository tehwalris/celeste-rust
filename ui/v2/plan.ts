// THE PLAN: the room flat and gray, and on it, pixel by pixel as it is, what the
// search tried: the only colour there.

import { h } from "./dom.ts";
import { CELLS, type Field } from "./field.ts";
import type { Picture } from "./picture.ts";
import { SIDE } from "./screen.ts";

type Rgb = readonly number[];
export type Point = [number, number];

const rgb = (hex: string): Rgb => [0, 2, 4].map((i) => parseInt(hex.slice(i, i + 2), 16));
const mix = (a: Rgb, b: Rgb, k: number): Rgb => a.map((v, i) => v + (b[i] - v) * k);
const css = (c: Rgb) => `rgb(${c.map(Math.round).join(" ")})`;

/** The room's air; its rock and things are grays from `DIM`'s first, black, to
 *  its second, white. */
export const AIR: Rgb = rgb("26262a");
const DIM: [Rgb, Rgb] = [rgb("313136"), rgb("4e4e55")];
const FAR: [Rgb, Rgb] = [rgb("2a2a2f"), rgb("36363b")];
const PLAYER: [Rgb, Rgb] = [rgb("3c3c42"), rgb("66666e")];
const OUTLINE = "#d8d8dd";

/** The layers' colours, from one a pixel to the most. */
const RAMPS: Rgb[][] = [["73dbfa", "218cf5", "4033bf", "c72e9e", "ff6b59", "ffd459"], ["ffcc33", "ff610d"], ["ff3347", "ffb3a6"], ["17a56f", "8affcf"]].map((r) => r.map(rgb));

/** How far up its colours a count is, 0 to 1. */
const up = (count: number, most: number) => (most > 1 ? Math.log(count) / Math.log(most) : 1);

/** 256 colours from the first of `stops` to the last, `k` of each over air. */
const shades = (stops: Rgb[], k = 1) =>
  Array.from({ length: 256 }, (_, i): Rgb => {
    const at = (i / 255) * (stops.length - 1);
    const j = Math.min(stops.length - 2, Math.floor(at));
    return mix(AIR, mix(stops[j], stops[j + 1], at - j), k);
  });
const INKS = RAMPS.map((r) => shades(r));
/** What is not exact but abstract; what is but at the first level. */
const ALMOST = shades(RAMPS[1], 0.5);
const FIRST = mix(AIR, rgb("b06bff"), 0.55);
/** The frames around the one that is shown. */
const FAINT = [0, 0.15, 0.3, 0.3].map((k, i) => shades(RAMPS[i], k)[0]);
/** What is ruled out only by the remainder, what only by the last level. */
export const RULED = [css(ALMOST[0]), css(FIRST)];

/** A layer's colours from left to right. */
export const ramp = (layer: number) => `linear-gradient(90deg in srgb, ${RAMPS[layer].map(css).join(",")})`;

/** 1,000 as "1K": the round counts up to `most`, and how far up each is. */
export function ticks(most: number): { at: number; name: string }[] {
  const all = Array.from({ length: Math.floor(Math.log10(most)) + 1 }, (_, i) => 10 ** i);
  return all.filter((_, i) => all.length < 6 || i % 2 === 0).map((v) => ({ at: up(v, most), name: v >= 1e6 ? `${v / 1e6}M` : v >= 1e3 ? `${v / 1e3}K` : String(v) }));
}

/** `over`, where it is drawn, onto `px`, in grays between two. */
function gray(px: Uint8ClampedArray, over: Uint8Array, [low, high]: [Rgb, Rgb]) {
  for (let i = 0; i < px.length; i += 4) {
    if (!over[i + 3]) continue;
    const k = (0.3 * over[i] + 0.59 * over[i + 1] + 0.11 * over[i + 2]) / 255;
    for (let j = 0; j < 3; j++) px[i + j] = low[j] + (high[j] - low[j]) * k;
  }
}

/** The edges between what `sheet` draws and what it does not, at `k` a pixel. */
function outline(sheet: Uint8Array, k: number): Path2D {
  const path = new Path2D();
  const on = (x: number, y: number) => x >= 0 && y >= 0 && x < SIDE && y < SIDE && sheet[4 * (y * SIDE + x) + 3] > 0;
  for (let y = 0; y <= SIDE; y++)
    for (let x = 0; x <= SIDE; x++) {
      if (on(x, y) !== on(x - 1, y)) path.rect(x * k, y * k, 0, k);
      if (on(x, y) !== on(x, y - 1)) path.rect(x * k, y * k, k, 0);
    }
  return path;
}

export class Plan {
  readonly canvas = h("canvas.plan");
  /** The layers shown, the first its upper left. */
  layers = [0];
  /** The pixel marked. */
  mark: Point | null = null;
  /** Nothing but the frame's own. */
  only = false;
  private readonly small = h("canvas", { width: SIDE, height: SIDE });
  /** The screen's pixels a room's; between two rooms. */
  private k = 1;
  private gap = 0;

  /** As large as fits `wide` x `tall` CSS pixels, each of the room's pixels as
   *  large as any other; how much of `wide` it takes. */
  fit(wide: number, tall: number): number {
    const [d, n] = [devicePixelRatio, this.layers.length > 1 ? 2 : 1];
    this.gap = n > 1 ? Math.round(6 * d) : 0;
    this.k = Math.max(1, Math.floor((Math.min(wide, tall) * d - this.gap) / (n * SIDE)));
    const size = n * SIDE * this.k + this.gap;
    this.canvas.width = this.canvas.height = size;
    Object.assign(this.canvas.style, { width: `${size / d}px`, left: `${Math.round((wide * d - size) / 2) / d}px` });
    return size / d / wide;
  }

  /** The room's pixel under the pointer. */
  pick(e: PointerEvent): Point | null {
    const r = this.canvas.getBoundingClientRect();
    const at = [e.clientX - r.left, e.clientY - r.top].map((v) => Math.floor((((v / r.width) * this.canvas.width) % (SIDE * this.k + this.gap)) / this.k)) as Point;
    return at.every((v) => v >= 0 && v < SIDE) ? at : null;
  }

  /** Frame `f` of `picture`, from the room's load, and what of `field`. */
  draw(picture: Picture, f: number, field: Field, names: readonly string[]) {
    const room = new ImageData(SIDE, SIDE);
    for (let i = 0; i < room.data.length; i++) room.data[i] = i % 4 < 3 ? AIR[i % 4] : 255;
    const { objects, player } = picture.at(f, false);
    gray(room.data, picture.far, FAR);
    gray(room.data, picture.ground, DIM);
    gray(room.data, objects, DIM);
    gray(room.data, player, PLAYER);
    const around = outline(player, this.k);
    const ctx = this.canvas.getContext("2d")!;
    ctx.imageSmoothingEnabled = false;
    ctx.clearRect(0, 0, this.canvas.width, this.canvas.height);
    const [size, d] = [SIDE * this.k, devicePixelRatio];
    this.layers.forEach((layer, i) => {
      const image = new ImageData(room.data.slice(), SIDE);
      this.ink(image.data, layer, Math.min(f + 1, field.frames - 1), field);
      this.small.getContext("2d")!.putImageData(image, 0, 0);
      const [x, y] = [(i % 2) * (size + this.gap), (i >> 1) * (size + this.gap)];
      ctx.drawImage(this.small, x, y, size, size);
      ctx.setTransform(1, 0, 0, 1, x, y);
      [ctx.lineWidth, ctx.strokeStyle] = [Math.max(1, Math.round(d)), OUTLINE];
      ctx.stroke(around);
      ctx.setTransform(1, 0, 0, 1, 0, 0);
      if (this.mark) {
        // Around the pixel, a ring that shows on any colour.
        const [u, v] = [x + this.mark[0] * this.k, y + this.mark[1] * this.k];
        for (const [wide, c] of [[3 * d, "#000"], [1.5 * d, "#fff"]] as const) {
          [ctx.lineWidth, ctx.strokeStyle] = [wide, c];
          ctx.strokeRect(u - 1.5 * d, v - 1.5 * d, this.k + 3 * d, this.k + 3 * d);
        }
      }
      if (this.layers.length > 1) {
        [ctx.font, ctx.fillStyle, ctx.textBaseline] = [`600 ${13 * d}px Jost, sans-serif`, "#fff", "top"];
        [ctx.shadowColor, ctx.shadowBlur] = ["#000", 4 * d];
        ctx.fillText(names[layer], x + 6 * d, y + 5 * d);
        ctx.shadowBlur = 0;
      }
    });
  }

  /** A layer onto `px`, at the search's frame `f`. */
  private ink(px: Uint8ClampedArray, layer: number, f: number, field: Field) {
    const { counts, most, ever } = field.layers[layer];
    const [here, rough] = [layer === 0 && this.only ? field.fresh : counts, field.layers[1]];
    for (let p = 0, at = f; p < CELLS; p++, at += field.frames) {
      const [n, m] = [here[at], layer === 2 ? rough.counts[at] : 0];
      const c = n ? INKS[layer][Math.round(255 * up(n, most))] : m ? (field.first?.[at] ? FIRST : ALMOST[Math.round(255 * up(m, rough.most))]) : layer && !this.only && ever[p] ? FAINT[layer] : null;
      if (c) for (let j = 0; j < 3; j++) px[4 * p + j] = c[j];
    }
  }
}
