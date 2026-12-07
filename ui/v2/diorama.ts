// THE POP-UP CARD: a room as cut paper standing in layers, lit and shaded, on
// a canvas (WebGL2). The layers are parallel planes, drawn from the back one
// forward, each some slices of card thick; what stands before one shades it.

import type { Papers } from "./paper.ts";
import { SIDE } from "./screen.ts";

/** A layer's picture: RGBA, premultiplied, row by row. */
export type Sheet = Uint8Array;
type Point = [number, number];

/** How far each layer stands from the card's back, in the room's pixels. The
 *  tissues are by the figures: what is inked on them is where those can be. */
const DEPTH = { far: 18, tissue: 39, ground: 41, figure: 42, thread: 44 };
/** The card's back and floor around the room; what of it the canvas shows. */
const [MARGIN, TOP, FLOOR, ACROSS] = [17, 13, 92, 152];

/** What a plane is, for the shaders. */
const enum Kind { Sky, Card, Tissue, Floor, Thread, Snow }

const VERTEX = `#version 300 es
uniform mat4 view;
uniform vec4 box;             // x0, y0, x1, y1: the room's pixels, y down
uniform vec3 stand;           // the first slice's depth, between slices, how many
uniform highp float open;     // the fold: 0 flat, pi/2 open
uniform highp float time;
uniform highp float pulled;   // a tissue: 0 in its place, 1 gone
uniform highp int kind;
in vec3 point;
out vec2 at;
out float along;              // a thread's length so far; a slice's place, 1 the front
void main() {
  int rows = kind == ${Kind.Tissue} ? 24 : 1;
  at = kind == ${Kind.Thread} ? point.xy : mix(box.xy, box.zw, vec2(gl_VertexID & 1, float(gl_VertexID >> 1) / float(rows)));
  along = kind == ${Kind.Thread} ? point.z : stand.z > 1. ? float(gl_InstanceID) / (stand.z - 1.) : 1.;
  float d = stand.x + stand.y * float(gl_InstanceID);
  if (kind == ${Kind.Snow}) {
    vec3 h = fract(sin((float(gl_VertexID) + d) * vec3(12.99, 78.23, 37.72)) * 43758.5);
    at = vec2(fract(h.y + time * mix(.02, .1, h.x)) * 180. - 26., fract(h.z + time * .02 + .02 * sin(time * h.x + h.y * 9.)) * 160. - 16.);
    d += 12. * h.x;
    gl_PointSize = box.x * (h.y > .7 ? 1.7 : 1.);
  }
  vec2 p = vec2(at.x - 64., 64. - at.y);
  if (kind == ${Kind.Floor}) { d = at.y; p.y = -64.; }
  if (kind == ${Kind.Tissue}) {
    p.y += pulled * 170.;
    d += pulled * (18. * sin(at.y * .035 + time * 3.) + 30. * pulled) * smoothstep(0., 128., at.y);
  }
  gl_Position = view * vec4(p.x, p.y + d * cos(open), d * sin(open), 1.);
}`;

const FRAGMENT = `#version 300 es
precision highp float;
precision highp sampler2DArray;
in vec2 at;
in float along;
uniform highp int kind;
uniform sampler2D tex, before, front, grain;  // before, front: what stands nearest before this, and at the front
uniform sampler2DArray ink;
uniform vec3 high, low, snow, core;
uniform vec3 disc;            // the sun or the moon: where, how big
uniform vec4 tint;            // a thread's colour
uniform float border, alpha, shaded, open, time, frame, pulled;
uniform int tissue;
out vec4 o;

const vec3 WHITE = vec3(1., .985, .95);

float hash(vec2 p) { return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); }
float noise(vec2 p) {
  vec2 i = floor(p), f = fract(p); f = f * f * (3. - 2. * f);
  return mix(mix(hash(i), hash(i + vec2(1, 0)), f.x), mix(hash(i + vec2(0, 1)), hash(i + vec2(1, 1)), f.x), f.y);
}
// A picture's pixels, their edges one screen pixel soft.
vec4 pixels(vec2 p) {
  vec2 q = floor(p + .5);
  return texture(tex, (q + clamp((p - q) / max(fwidth(p), 1e-4), -.5, .5)) / 128.);
}
// How much of \`s\` is around \`p\`: the shadow it casts there.
float around(sampler2D s, vec2 p, float lod) {
  float a = 0.;
  for (int i = 0; i < 8; i++) {
    float k = float(i) * 2.4;
    vec2 q = (p + exp2(lod) * .6 * sqrt(float(i) / 8.) * vec2(cos(k), sin(k))) / 128.;
    vec2 e = smoothstep(-.02, .06, q) * smoothstep(1.02, .94, q);
    a += e.x * e.y * textureLod(s, q, lod).a;
  }
  return a / 8.;
}
// Printed dots: how much ink, 0 to 1.
float dots(vec2 p, float inked) {
  vec2 q = fract(mat2(.878, .479, -.479, .878) * p / 2.6) - .5;
  float w = fwidth(p.x) / 2.6;
  return smoothstep(w, -w, length(q) - .72 * sqrt(clamp(inked, 0., 1.)));
}
// 1 outside the print, on the card's white edge.
float edge(vec2 p, vec2 a, vec2 b) { vec2 q = max(a - p, p - b); float w = fwidth(p.x); return smoothstep(-w, w, max(q.x, q.y)); }

// The tissues' ink, its pixels blended (a cubic B-spline).
vec3 inked(vec2 p, float f) {
  #define T(x, y) texture(ink, vec3(vec2(x, y) / 128., f)).rgb
  p -= .5; vec2 i = floor(p), t = p - i, u = 1. - t;
  vec2 a = u * u * u / 6., d = t * t * t / 6., b = 2. / 3. - .5 * t * t * (2. - t), c = 1. - a - b - d;
  vec2 l = a + b, r = c + d, x = i - .5 + b / l, y = i + 1.5 + d / r;
  return mix(mix(T(x.x, x.y), T(y.x, x.y), r.x), mix(T(x.x, y.y), T(y.x, y.y), r.x), r.y);
}
vec3 marble(float x) {
  const vec3 c[6] = vec3[6](vec3(.45, .86, .98), vec3(.13, .55, .96), vec3(.25, .2, .75), vec3(.78, .18, .62), vec3(1., .42, .35), vec3(1., .83, .35));
  float k = clamp(x, 0., .999) * 5.; int i = int(k);
  return mix(c[i], c[i + 1], smoothstep(.1, .9, fract(k)));
}
// White veins where \`x\` passes \`n\`ths.
float vein(float x, float n) { float k = fract(x * n), w = fwidth(x * n); return smoothstep(w + .06, w * .3, min(k, 1. - k)) * smoothstep(.8, .25, w); }

vec4 sky() {
  float up = 1. - at.y / 128., w = fwidth(at.x);
  vec3 c = mix(low, high, dots(at, smoothstep(-.05, .95, up)));
  float star = step(.9965, hash(floor(at / 2.) + 3.)) * smoothstep(.35, .9, up) * smoothstep(.55, .3, length(fract(at / 2.) - .5));
  c = mix(c, snow, star);
  float d = length(at - disc.xy) - disc.z;
  c *= 1. - .45 * smoothstep(3., -1., length(at - disc.xy - vec2(1.6, 2.2)) - disc.z);
  c = mix(c, mix(snow, vec3(1., .82, .45), step(13., disc.z)), smoothstep(w, -w, d));
  c = mix(c, WHITE, edge(at, vec2(-13., -9.), vec2(141., 129.)));
  float s = max(around(before, at - vec2(6., 8.) * sin(open), 2.) * .42, around(front, at - vec2(13., 17.) * sin(open), 3.) * .34);
  return vec4(c * (1. - s * vec3(.95, .85, .7)), 1.);
}
vec4 ground() {
  vec3 c = mix(mix(low, snow, dots(at, smoothstep(20., 100., at.y))), WHITE, edge(at, vec2(-13., -9.), vec2(141., ${FLOOR - 4}.)));
  float s = 0.;
  for (int i = 0; i < 6; i++) {
    float d = float(i) * 9. + 2.;
    s = max(s, around(front, vec2(at.x - (at.y - 42.) * .3 - 3., 126. - d), 2.5) * smoothstep(60., 0., abs(at.y - 46. - d * .5)));
  }
  return vec4(c * (1. - .45 * s) * mix(.62, 1., smoothstep(0., 40., at.y)), 1.);
}
vec4 card() {
  vec4 c = pixels(at);
  if (border > 0.) {
    float a = c.a;
    for (int i = 0; i < 10; i++) { float k = float(i) * .6283; a = max(a, smoothstep(.35, .65, texture(tex, (at + border * vec2(cos(k), sin(k))) / 128.).a)); }
    c += vec4(WHITE, 1.) * (a - c.a);
  }
  // Behind its front, the card's cut edge.
  if (along < .999) return vec4(core * mix(.45, .95, along), 1.) * c.a;
  return vec4(c.rgb * (1. - .5 * shaded * around(before, at - vec2(7., 9.) * sin(open), 2.6) * vec3(1., .9, .75)), c.a);
}
vec4 sheet() {
  float f = floor(frame);
  vec2 p = at + .5 * vec2(noise(at * .11 + time * .25), noise(at * .11 + 40. - time * .22)) - .25;
  vec3 v = clamp(mix(inked(p, f), inked(p, f + 1.), frame - f), 0., 1.);
  vec4 c;
  if (tissue == 0) {
    c = vec4(mix(marble(v.x), WHITE, .7 * vein(v.x, 12.)), smoothstep(0., .04, v.x));
    // Lit, as if it were wet.
    c.rgb *= 1. + clamp(dot(vec2(dFdx(v.x), dFdy(v.x)), vec2(-1., 1.)) / fwidth(at.x) * 2., -.2, .25);
  } else if (tissue == 1) {
    c = vec4(mix(mix(vec3(1., .8, .2), vec3(1., .38, .05), smoothstep(.2, 1., v.y)), WHITE, .6 * vein(v.y, 7.)), mix(smoothstep(.02, .1, v.y) * .75, 1., smoothstep(.2, .4, v.y)));
  } else {
    // Pale where it was only maybe; the rest a dot a pixel, old ones small.
    c = vec4(1., .85, .4, smoothstep(.02, .14, v.y) * .5);
    float x = texelFetch(ink, ivec3(clamp(at, 0., 127.), f), 0).b, w = fwidth(at.x);
    c = mix(c, vec4(.93, .07, .2, 1.), step(.1, x) * smoothstep(w, -w, length(fract(at) - .5) - mix(.42, .8, step(.9, x))));
  }
  vec3 rgb = mix(WHITE, c.rgb, c.a) * (1. - .42 * around(front, at - vec2(3., 4.) * sin(open), 1.6));
  return vec4(rgb, 1.) * mix(.8, .97, c.a) * (1. - edge(at, vec2(.1), vec2(127.9))) * (1. - smoothstep(.3, .8, pulled));
}

void main() {
  if (kind == ${Kind.Snow}) { o = vec4(1., .99, .97, 1.) * .9; return; }
  if (kind == ${Kind.Thread}) { o = vec4(tint.rgb * (border > 0. ? .72 + .28 * sin(along * 4.2) : 1.), 1.) * tint.a; return; }
  o = kind == ${Kind.Sky} ? sky() : kind == ${Kind.Floor} ? ground() : kind == ${Kind.Card} ? card() : sheet();
  if (o.a < .004) discard;
  o.rgb *= 1. + .2 * (texture(grain, at / 90.).r - .5);
  o *= alpha;
}`;

type Matrix = number[];
const times = (a: Matrix, b: Matrix): Matrix => Array.from({ length: 16 }, (_, i) => [0, 1, 2, 3].reduce((s, k) => s + a[k * 4 + (i % 4)] * b[(i >> 2) * 4 + k], 0));
const move = (x: number, y: number, z: number): Matrix => [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, x, y, z, 1];
const turnX = (a: number): Matrix => [1, 0, 0, 0, 0, Math.cos(a), Math.sin(a), 0, 0, -Math.sin(a), Math.cos(a), 0, 0, 0, 0, 1];
const turnY = (a: number): Matrix => [Math.cos(a), 0, -Math.sin(a), 0, 0, 1, 0, 0, Math.sin(a), 0, Math.cos(a), 0, 0, 0, 0, 1];
/** A lens `far` from what it looks at, `wide` x `tall` of it in view. */
const lens = (far: number, wide: number, tall: number): Matrix => [(2 * far) / wide, 0, 0, 0, 0, (2 * far) / tall, 0, 0, 0, 0, -1, -1, 0, 0, -1, 0];

export interface Pose {
  /** The fold: 0 flat, 1 open. */
  open: number;
  /** Where it is seen from, radians. */
  yaw: number;
  pitch: number;
  /** How far each tissue is pulled out: 0 in its place, 1 gone. */
  pulled: number[];
  /** How much of the run's thread is seen, of the many runs' hairs: 0 to 1. */
  thread: number;
  many: number;
  /** The tissues' frame. */
  frame: number;
  /** Seconds. */
  time: number;
}

/** A curve through `points` (its corners rounded) as a band. */
function band(points: Point[], wide: number): Float32Array {
  const p = points.filter(([x, y], i) => !i || x !== points[i - 1][0] || y !== points[i - 1][1]);
  const curve = p.slice(1).flatMap((c, i) =>
    [0, 1, 2, 3].map((k): Point => {
      const [a, b, d, t] = [p[Math.max(0, i - 1)], p[i], p[Math.min(p.length - 1, i + 2)], k / 4];
      return [0, 1].map((j) => 0.5 * (2 * b[j] + (c[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * c[j] - d[j]) * t * t + (3 * b[j] - a[j] - 3 * c[j] + d[j]) * t ** 3)) as Point;
    }),
  );
  let along = 0;
  return new Float32Array(
    curve.flatMap(([x, y], i) => {
      const [a, b] = [curve[Math.max(0, i - 1)], curve[Math.min(curve.length - 1, i + 1)]];
      const l = Math.hypot(b[0] - a[0], b[1] - a[1]) || 1;
      along += Math.hypot(x - a[0], y - a[1]);
      return [-wide / 2, wide / 2].flatMap((s) => [x + (s * (b[1] - a[1])) / l, y - (s * (b[0] - a[0])) / l, along]);
    }),
  );
}

export class Diorama {
  private readonly canvas: HTMLCanvasElement;
  private readonly gl: WebGL2RenderingContext;
  private readonly program: WebGLProgram;
  private readonly places = new Map<string, WebGLUniformLocation | null>();
  private readonly textures = new Map<string, WebGLTexture>();
  /** Per picture, the part with anything on it. */
  private readonly boxes = new Map<string, number[]>();
  private readonly lines = { run: { buffer: null as WebGLBuffer | null, count: 0 }, all: { buffer: null as WebGLBuffer | null, count: 0 } };
  private readonly papers: Papers;
  private readonly disc: number[];
  private view: Matrix = [];

  /** `night`: how far into it the room is, 0 to 1. */
  constructor(canvas: HTMLCanvasElement, papers: Papers, night: number) {
    const gl = canvas.getContext("webgl2", { antialias: true });
    if (!gl) throw new Error("no WebGL2");
    [this.canvas, this.gl, this.papers] = [canvas, gl, papers];
    // The sun goes down, the moon crosses, the sun comes up.
    const sun = night < 0.1 || night > 0.88;
    this.disc = [12 + 104 * night, sun ? 84 : 92 - 74 * Math.sin(night * Math.PI), sun ? 17 : 9];
    this.program = gl.createProgram()!;
    for (const [kind, text] of [[gl.VERTEX_SHADER, VERTEX], [gl.FRAGMENT_SHADER, FRAGMENT]] as const) {
      const s = gl.createShader(kind)!;
      gl.shaderSource(s, text);
      gl.compileShader(s);
      gl.attachShader(this.program, s);
    }
    gl.bindAttribLocation(this.program, 0, "point");
    gl.linkProgram(this.program);
    if (!gl.getProgramParameter(this.program, gl.LINK_STATUS)) throw new Error(gl.getAttachedShaders(this.program)!.map((s) => gl.getShaderInfoLog(s)).join() || gl.getProgramInfoLog(this.program)!);
    gl.useProgram(this.program);
    gl.enable(gl.BLEND);
    gl.blendFunc(gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
    ["tex", "before", "front", "grain", "ink"].forEach((n, i) => gl.uniform1i(this.place(n), i));
    for (const n of ["high", "low", "snow"] as const) this.set(n, ...papers[n]);
    this.set("disc", ...this.disc);
    this.grain();
    for (const s of ["far", "ground", "objects", "player", "ghost", "front"]) this.sheet(s, new Uint8Array(4 * SIDE * SIDE));
  }

  private place(name: string) {
    if (!this.places.has(name)) this.places.set(name, this.gl.getUniformLocation(this.program, name));
    return this.places.get(name)!;
  }

  private set(name: string, ...v: number[]) {
    this.gl[`uniform${v.length as 1 | 2 | 3 | 4}fv`](this.place(name), v);
  }

  private bind(name: string, unit: number, target: number = this.gl.TEXTURE_2D) {
    const gl = this.gl;
    if (!this.textures.has(name)) this.textures.set(name, gl.createTexture()!);
    gl.activeTexture(gl.TEXTURE0 + unit);
    gl.bindTexture(target, this.textures.get(name)!);
  }

  /** Paper: short fibres. */
  private grain() {
    const [gl, n] = [this.gl, 512];
    const c = document.createElement("canvas");
    c.width = c.height = n;
    const x = c.getContext("2d")!;
    x.fillStyle = "#808080";
    x.fillRect(0, 0, n, n);
    for (let i = 0; i < 9000; i++) {
      const [a, b, t, l] = [Math.random() * n, Math.random() * n, Math.random() * 6.3, 2 + Math.random() * 9];
      x.strokeStyle = i % 2 ? "rgb(255 255 255 / .1)" : "rgb(0 0 0 / .1)";
      x.beginPath();
      x.moveTo(a, b);
      x.quadraticCurveTo(a + l * Math.cos(t), b + l * Math.sin(t), a + l * Math.cos(t + 0.5), b + l * Math.sin(t + 0.5));
      x.stroke();
    }
    this.bind("grain", 3);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, c);
    gl.generateMipmap(gl.TEXTURE_2D);
  }

  /** A layer's picture: `far`, `ground` (still), `objects`, `player`,
   *  `ghost`; `front`: all that stands at the front, for its shadow. */
  sheet(name: string, px: Sheet) {
    const gl = this.gl;
    let [x0, y0, x1, y1] = [SIDE, SIDE, 0, 0];
    for (let y = 0, i = 3; y < SIDE; y++)
      for (let x = 0; x < SIDE; x++, i += 4)
        if (px[i]) {
          if (x <= x0) x0 = x - 1;
          if (x >= x1 - 1) x1 = x + 2;
          if (y <= y0) y0 = y - 1;
          y1 = y + 2;
        }
    this.boxes.set(name, [x0, y0, x1, y1]);
    this.bind(name, 0);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, SIDE, SIDE, 0, gl.RGBA, gl.UNSIGNED_BYTE, px);
    gl.generateMipmap(gl.TEXTURE_2D);
    for (const p of [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T]) gl.texParameteri(gl.TEXTURE_2D, p, gl.CLAMP_TO_EDGE);
  }

  /** The tissues' ink: per frame and pixel RGBA, a byte a tissue. */
  ink(px: Uint8Array) {
    const [gl, a] = [this.gl, this.gl.TEXTURE_2D_ARRAY];
    this.bind("ink", 4, a);
    gl.texImage3D(a, 0, gl.RGBA8, SIDE, SIDE, px.length / 4 / SIDE / SIDE, 0, gl.RGBA, gl.UNSIGNED_BYTE, px);
    gl.texParameteri(a, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
    for (const p of [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T]) gl.texParameteri(a, p, gl.CLAMP_TO_EDGE);
  }

  private line(which: "run" | "all", points: Float32Array) {
    const [gl, l] = [this.gl, this.lines[which]];
    l.buffer ??= gl.createBuffer();
    l.count = points.length / 3;
    gl.bindBuffer(gl.ARRAY_BUFFER, l.buffer);
    gl.bufferData(gl.ARRAY_BUFFER, points, gl.DYNAMIC_DRAW);
  }

  /** The run so far, as a thread. */
  thread(points: Point[]) {
    this.line("run", band(points, 1.24));
  }

  /** Many runs, a hair each: one strip, folded flat from a run to the next. */
  hairs(paths: Point[][]) {
    const bands = paths.map((p) => band(p, 0.3)).filter((b) => b.length);
    const out: number[] = [];
    for (const b of bands) out.push(...(out.length ? out.slice(-3).concat(...b.subarray(0, 3)) : []), ...b);
    this.line("all", new Float32Array(out));
  }

  /** The room's pixel at (x, y) of the canvas (0 to 1, y down), where the
   *  figures stand. */
  pick(x: number, y: number): Point {
    const [m, d] = [this.view, DEPTH.figure];
    const row = (i: number, n: number) => [m[i] - n * m[3], m[4 + i] - n * m[7], n * (m[11] * d + m[15]) - m[8 + i] * d - m[12 + i]];
    const [a, b] = [row(0, 2 * x - 1), row(1, 1 - 2 * y)];
    const det = a[0] * b[1] - a[1] * b[0];
    return [64 + (a[2] * b[1] - a[1] * b[2]) / det, 64 - (a[0] * b[2] - a[2] * b[0]) / det];
  }

  /** Its canvas is no longer shown. */
  end() {
    this.gl.getExtension("WEBGL_lose_context")?.loseContext();
  }

  draw(pose: Pose) {
    const { gl, canvas, papers } = this;
    gl.viewport(0, 0, canvas.width, canvas.height);
    gl.clearColor(0, 0, 0, 0);
    gl.clear(gl.COLOR_BUFFER_BIT);
    const [fold, d] = [(pose.open * Math.PI) / 2, DEPTH.figure];
    // Turned about the figures' plane, so they stay where they are.
    this.view = [move(0, 3, -420), turnX(pose.pitch), turnY(pose.yaw), move(0, -d * Math.cos(fold), -d * Math.sin(fold))].reduce(times, lens(420, ACROSS, (ACROSS * canvas.height) / canvas.width));
    gl.uniformMatrix4fv(this.place("view"), false, this.view);
    this.set("open", fold);
    this.set("time", pose.time);
    this.set("frame", pose.frame);
    this.bind("front", 2);
    const put = (kind: Kind, depth: number, o: { tex?: string; before?: string; box?: number[]; slices?: number; gap?: number; core?: readonly number[]; border?: number; alpha?: number } = {}) => {
      gl.uniform1i(this.place("kind"), kind);
      if (o.tex) this.bind(o.tex, 0);
      if (o.before) this.bind(o.before, 1);
      this.set("shaded", o.before ? 1 : 0);
      const [n, gap] = [o.slices ?? 1, o.gap ?? 1];
      const box = o.box ?? this.boxes.get(o.tex ?? "") ?? [0, 0, SIDE, SIDE];
      if (box[2] <= box[0]) return;
      this.set("box", ...box);
      this.set("stand", depth - (n - 1) * gap, gap, n);
      this.set("core", ...(o.core ?? WHITE));
      this.set("border", o.border ?? 0);
      this.set("alpha", o.alpha ?? 1);
      gl.drawArraysInstanced(gl.TRIANGLE_STRIP, 0, kind === Kind.Tissue ? 50 : 4, n);
    };
    const pale = (c: readonly number[], k: number) => c.map((v) => v + (1 - v) * k);
    put(Kind.Floor, 0, { box: [-MARGIN, 0, SIDE + MARGIN, FLOOR] });
    put(Kind.Sky, 0, { box: [-MARGIN, -TOP, SIDE + MARGIN, SIDE], before: "far" });
    put(Kind.Card, DEPTH.far, { tex: "far", before: "front", slices: 4, core: pale(papers.rock, 0.25) });
    // Snow: at the back, and before everything.
    const snow = (depth: number) => {
      gl.uniform1i(this.place("kind"), Kind.Snow);
      this.set("stand", depth, 0, 1);
      this.set("box", canvas.width / ACROSS, 0, 0, 0);
      gl.drawArrays(gl.POINTS, 0, 22);
    };
    snow(22);
    // The tissues that are being pulled, and the first that is in its place.
    const still = pose.pulled.findIndex((p) => p < 0.01);
    if (this.textures.has("ink"))
      [2, 1, 0].forEach((i) => {
        if (pose.pulled[i] > 0.99 || (still >= 0 && i > still)) return;
        this.set("pulled", pose.pulled[i]);
        gl.uniform1i(this.place("tissue"), i);
        put(Kind.Tissue, DEPTH.tissue - 0.3 * i);
      });
    put(Kind.Card, DEPTH.ground, { tex: "ground", slices: 11, core: pale(papers.ground, 0.35) });
    put(Kind.Card, DEPTH.figure, { tex: "objects", slices: 3, gap: 0.6, border: 0.7 });
    put(Kind.Card, DEPTH.figure + 0.5, { tex: "ghost", border: 0.7, alpha: 0.55 });
    const thread = (which: "run" | "all", mode: number, depth: number, twist: number, x: number, y: number, ...tint: number[]) => {
      const l = this.lines[which];
      if (!l.count) return;
      gl.uniform1i(this.place("kind"), Kind.Thread);
      gl.uniformMatrix4fv(this.place("view"), false, times(this.view, move(x, -y, 0)));
      this.set("stand", depth, 0, 1);
      this.set("border", twist);
      this.set("tint", ...tint);
      gl.bindBuffer(gl.ARRAY_BUFFER, l.buffer);
      gl.enableVertexAttribArray(0);
      gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 0, 0);
      gl.drawArrays(mode, 0, l.count);
      gl.disableVertexAttribArray(0);
      gl.uniformMatrix4fv(this.place("view"), false, this.view);
    };
    const { many } = pose;
    if (many > 0.01) {
      thread("all", gl.TRIANGLE_STRIP, DEPTH.thread - 2, 0, 1, 1.3, 0.1, 0.03, 0.2, 0.2 * many);
      thread("all", gl.TRIANGLE_STRIP, DEPTH.thread - 1, 0, 0, 0, 1, 0.93, 0.7, 0.8 * many);
    }
    thread("run", gl.TRIANGLE_STRIP, DEPTH.thread - 3, 0, 1.4, 1.8, 0.1, 0.03, 0.2, 0.3 * pose.thread);
    thread("run", gl.TRIANGLE_STRIP, DEPTH.thread, 1, 0, 0, 1, 0.2, 0.28, pose.thread);
    put(Kind.Card, DEPTH.figure + 2.5, { tex: "player", slices: 4, gap: 0.6, border: 0.85 });
    snow(52);
  }
}

/** A figure's cut edge. */
const WHITE = [0.88, 0.85, 0.82];
