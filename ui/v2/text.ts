// EVERY WORD THE SITE SAYS. Edit the words between the quotes; a `${...}` is a
// number or a name the page fills in. `npm run build:v2` says if one is broken.

/** 1234567 as "1,234,567". */
export const n = (v: number | bigint) => v.toLocaleString("en");
/** 1 as "1 frame", 2 as "2 frames". */
const s = (v: number, one: string) => `${n(v)} ${one}${v === 1 ? "" : "s"}`;
/** A list in words: "a, b and c". */
export const list = (v: string[]) => (v.length > 1 ? `${v.slice(0, -1).join(", ")} and ${v.at(-1)}` : (v[0] ?? ""));
/** 0.0391 as "3.9%". */
export const percent = (v: number) => `${v >= 0.0995 ? Math.round(100 * v) : Number((100 * v).toPrecision(2))}%`;

// ---------------------------------------------------------------------------
// Every page

export const site = {
  title: "Celeste Classic's fastest known runs",
  /** What a search engine shows. */
  description: "The fastest known run of every room of Celeste Classic, checked by a program that searched every way to play it in a model of the game.",
  /** A browser tab's, before the title: "700 m, Celeste Classic's..." */
  tab: (page: string) => `${page}, `,
  back: "All rooms",
  failed: (why: string) => `This page did not load (${why}).`,
  seconds: (v: number) => `${v.toFixed(2)} s`,
};

export const rooms = {
  name: (level: number) => (level === 31 ? "Summit" : `${level * 100} m`),
};

export const categories = [
  { id: "any", label: "any%", what: "Reach the exit." },
  { id: "100", label: "100%", what: "Reach the exit with the room's strawberry." },
] as const;

// ---------------------------------------------------------------------------
// The map

export const map = {
  lead: "A program searched every way to play each room, in a model of the game, and found nothing faster. ",
  how: "How it works",
  category: "Category",
  none: "no run yet",
  time: (frames: number) => `${frames} frames`,
  gain: (frames: number) => `−${frames}`,
  gainTitle: (frames: number) => `${frames} faster than the best run in the community's database`,
  noBerry: "no strawberry here",
};

// ---------------------------------------------------------------------------
// A room

export const room = {
  none: "There is no run for this room yet.",
  others: "Rooms",
  next: (forward: boolean, name: string) => `${forward ? "Next" : "Previous"} room: ${name}`,
  replay: (name: string, category: string) => `Replay of ${name}, ${category}`,
  postmark: (name: string, category: string) => `Celeste Classic  ·  ${name}  ·  ${category}  ·  `,
  play: "Play",
  pause: "Pause",
  slow: "Slow motion",
  of: (frames: number) => `of ${frames}`,
  frame: "Frame",
  frameIs: (f: number) => `frame ${f}`,
  buttons: ["left", "right", "up", "down", "jump", "dash"],
  save: "Download TAS",
  more: "How it works, and what it can't show",

  // The card's back.
  /** How long the run is, against the database's: `gain` frames faster (null:
   *  it has none); `same`: it is the database's own. */
  run: (name: string, berry: boolean, frames: number, gain: number | null, same: boolean) => `This run leaves ${name}${berry ? " with the strawberry" : ""} after ${s(frames, "frame")} (${site.seconds(frames / 30)})` + (gain === null ? "." : gain ? `: ${s(gain, "frame")} faster than the best run in the community's database, the gray ghost.` : same ? ", and is the best run in the community's database." : ", as fast as the best run in the community's database (the gray ghost, where they part)."),
  searched: (watch: boolean) => `A program searched every way to play the room, in a model of the game, and found nothing faster.${watch ? " You can watch it do so." : ""}`,
  real: "The replay is a recording of the real game, running on a real PICO-8.",
  /** Where the chest's strawberry comes out, pixels to the right. */
  chest: (luck: number) => `Where the strawberry comes out of its chest is luck, within three pixels. In every run here it is ${!luck ? "right above the chest" : `${Math.abs(luck) === 1 ? "a pixel" : Math.abs(luck) === 0.5 ? "half a pixel" : `${Math.abs(luck)} pixels`} to the ${luck < 0 ? "left" : "right"}`}, as the TAS file says.`,

  // The video.
  share: "Share as video",
  making: (done: number) => `Making the video: ${Math.round(100 * done)}%`,
  noVideo: (why: string) => `No video: ${why}`,
  cannot: "this browser cannot encode video",
  shareIt: "Share",
  saveIt: "Save",
  videoCategory: (category: string) => `Celeste Classic ${category}`,
  videoRun: (frames: number) => `This run: ${s(frames, "frame")}`,
  videoRecord: (frames: number) => `The best before: ${s(frames, "frame")}`,

  // Into the in-depth view and out of it.
  open: "Show every possibility",
  opening: "One moment",
  again: "That did not load. Again!",
  close: "Show just the run",
};

// ---------------------------------------------------------------------------
// The in-depth view ("Show every possibility")

/** What a level of the search merges, by the search's own name for it, in the
 *  order it is told. */
export const merged: Record<string, string> = {
  "player remainder": "the sub-pixel remainder",
  "held buttons": "the buttons' memory (what was held, the jump buffer)",
  "strawberry bob": "the strawberry's bob",
  "fly fruit": "the winged strawberry's flight",
  "spring phase": "the springs' state",
  "balloon phase": "the balloons' bob",
  "balloon countdown": "the balloons' timers",
  "near fall floor": "the crumbling blocks' state",
  "fall floor countdown": "the crumbling blocks' timers",
};

export const depth = {
  /** The picture, to who cannot see it. */
  picture: "The room, and on each of its pixels how many states the search has there",
  /** The four layers, as the tabs name them. */
  layers: ["Reached", "Abstract", "Exact", "Runs"],
  all: "All four",
  /** Out of the in-depth view. */
  back: "The run",
  only: "This frame only",
  previous: "The frame before",
  following: "The next frame",
  /** On a keyboard. */
  keys: "← → a frame, with shift ten · space plays · 1 to 4 a layer · G all four · F this frame only · Esc leaves",
  more: "The search in detail",
  /** Under the picture, the colours: how many. */
  scale: ["states a pixel, by this frame", "states a pixel", "states a pixel", "sampled runs a pixel"],
  scaleOnly: "states a pixel, new this frame",
  /** On the exact layer, what is not: the level rules it out, or the remainder. */
  byRemainder: "ruled out by the remainder",
  byLevel: (levels: string[]) => `ruled out at level ${list(levels)}`,

  // The lines under each layer. The numbers come written out ("1,234"); frames
  // are the run's, as its clock counts them.

  // Reached.
  /** "1 state", "1,234 states": the `states` below. */
  states: (v: number) => s(v, "state"),
  /** `fresh` of them new; `times` as many as were new on the frame before. */
  reached: (f: number, states: string, fresh: string, times: string) => `${states} by frame ${f}; ${fresh} new, ×${times} the frame before's.`,
  reachedFirst: (f: number, states: string) => `${states} by frame ${f}.`,
  reachedAll: (states: string, level: string, transitions: string, seconds: string) => `${states} in all at level ${level}, and ${transitions} transitions. The whole search took ${seconds} s.`,
  /** The fields that tell states apart, and how many values each takes. */
  apart: (fields: string) => `Told apart by pixel, ${fields}.`,
  field: (name: string, values: string) => `${name} (${values})`,
  fieldFirst: (name: string, values: string) => `${name} (${values} values)`,
  fieldsMore: (more: number) => s(more, "more field"),
  merged: (what: string) => `Merged: ${what}.`,
  notFollowed: (optimum: number) => `Not followed: what level −1 proves too far from the exit for frame ${optimum}.`,

  // Abstract.
  abstract: (f: number, states: string, optimum: number) => `${states} at frame ${f} on some chain of transitions from the start to the exit by frame ${optimum}, each taken with whatever remainder it needs.`,
  abstractMost: (number: string, f: number) => `At most ${number}, at frame ${f}.`,
  /** The frame the forward first gets out on; the bounds, one after the other. */
  bounds: (first: number, bounds: string, optimum: number) => `The forward first gets out at frame ${first}. Lower bound with the remainder exact: ${bounds}. Optimum: ${optimum}.`,
  bound: (frame: number, level: string, states: string) => `${frame} at level ${level} (${states})`,

  // Exact.
  exact: (f: number, left: string, number: string) => `${left} of the ${number} left at frame ${f}.`,
  /** Where the search has several levels: how many states the later ones have. */
  exactFiner: (left: string) => `With less merged: ${left}.`,
  exactLevel: (left: string, level: string) => `${left} at level ${level}`,
  /** Why the others are not. */
  exactNever: (number: string) => `From ${number} no remainder wins: a transition is taken only by the remainders in some rectangle of the pixel, and along every chain to the exit those rectangles miss each other.`,
  exactElsewhere: (number: string) => `From ${number} some remainder wins, but none that the start's (0, 0) can have become by then.`,
  /** `share`: "3.9%", or "1.2% to 40%". */
  exactShare: (share: string) => `What is left wins from ${share} of its pixel's remainders.`,
  to: (least: string, most: string) => `${least} to ${most}`,

  // Runs.
  runsOne: (optimum: number) => `Exactly one run takes ${optimum} frames.`,
  runsAll: (optimum: number, runs: string) => `Exactly ${runs} runs take ${optimum} frames, told apart by the player's pixel on each. All were replayed on a real PICO-8.`,
  runsSome: (optimum: number, runs: string, sampled: string) => `Exactly ${runs} runs take ${optimum} frames, told apart by the player's pixel on each. These ${sampled} were picked to cover as many places as they can, and replayed on a real PICO-8.`,
  runsMany: (optimum: number, sampled: string) => `${sampled} runs of ${optimum} frames, picked to cover as many places as they can, each replayed on a real PICO-8. How many there are in all was not counted.`,
  /** On how many pixels they are now, of the exact layer's. */
  runsPixels: (f: number, pixels: number, of: number) => `On ${s(pixels, "pixel")} at frame ${f}, of the exact layer's ${n(of)}.`,
  noRuns: "No runs are sampled for this room.",
  roll: "Play one",
  rollHere: (runs: number) => `Play one through here (${n(runs)})`,
  home: "Back to our run",
  playing: (i: number, of: number) => `Run ${n(i)} of ${n(of)} plays.`,

  // A pixel's numbers.
  /** After the run's own pixel, where no other is picked. */
  hint: ", the run (pick a pixel for another)",
  /** The player's x and y. */
  pixel: (x: number, y: number) => `x ${x}, y ${y}`,
  /** `speeds`: about how many they have; `dash`: how many of them have a dash
   *  left, 0 to 1 (null: not loaded). */
  pixelReached: (total: number, fresh: number, speeds: number | null, dash: number | null) => `${n(total)} (${n(fresh)} new)${speeds === null || dash === null || !total ? "" : `, ${speeds < 16 ? "" : "~"}${s(speeds, "speed")}, ${dash <= 0 ? "no dash left" : dash >= 1 ? "a dash left" : `${Math.round(100 * dash)}% with dash`}`}`,
  /** `first`: how many at the first level, `spec`, where there are several. */
  pixelExact: (exact: number, first: number | null, spec: string) => `${n(exact)}${first ? `; ${n(first)} at ${spec}` : ""}`,
  /** One of them (`many`: alike): its speed, dashes left, timers, and the share
   *  of the pixel's remainders that wins. */
  state: (many: number, x: number, y: number, djump: number, dashTime: number, grace: number, share: number) => `${many > 1 ? `${many} × ` : ""}spd ${Number(x.toFixed(2))}, ${Number(y.toFixed(2))}; djump ${djump}${dashTime ? `; dash_time ${dashTime}` : ""}${grace ? `; grace ${grace}` : ""}; wins from ${percent(share)}`,
  moreStates: (more: number) => `and ${n(more)} more`,
  pixelRuns: (now: number, ever: number) => `${n(now)} now, ${n(ever)} ever`,
};

// ---------------------------------------------------------------------------
// How it works, in short (#how)

export const how = {
  title: "How it works",
  html: `
<p>On each frame of Celeste Classic, 30 a second, you hold some of six buttons. A run is a list of those buttons. How short can a room's list be?</p>
<p>A program tries every combination from the room's start, frame after frame, in its own model of the game. Situations that are nearly the same are grouped, always generously: a group can do whatever any of its members can. If no group gets out by some frame, no way of playing does. What is left is played exactly, until one run gets out.</p>
<p>Every run here was then played on a real PICO-8, and left its room on the frame the program said. That is good evidence, not a mathematical proof: the model or the program can be wrong.</p>
<p><a href="#search">The search in detail, and its limits</a></p>

<h2>Thanks</h2>
<p>Celeste Classic is by Maddy Thorson and Noel Berry, and PICO-8 is by Lexaloffle Games. The runs to beat are in the <a href="https://github.com/CelesteClassic/tasdatabase">Celeste Classic TAS database</a>, made by the people who have been hunting these frames for years.</p>
`,
};

// ---------------------------------------------------------------------------
// The search in detail (#search)

export const search = {
  title: "The search",
  html: `
<p>For every room: a run of H frames, and an exhaustive search of a model of the game that finds none shorter. The model is the cart's own Lua, traced one frame at a time and compiled to AVX-512 kernels, in PICO-8's 16.16 arithmetic.</p>

<h2>1. Forward</h2>
<p>Breadth first from the room's start, all 64 button combinations on every frame. A state is the player's pixel and every other value the next frame can depend on: speed, dashes, timers, objects. Each is expanded once, on the frame it is first reached.</p>
<p>Some values are merged, so that fewer states stand for all of them:</p>
<ul>
  <li><b>The remainder.</b> The game moves the player by whole pixels and carries the rest, to 1/65,536, in <code>rem</code>. A state stands for all 65,536² remainders. It keeps a bounding box of the ones it was reached with (its hull), and only what that box can do is followed.</li>
  <li><b>The buttons' memory.</b> Last frame's jump and dash buttons and the jump buffer: a jump may fire whenever the ground or a wall allows one.</li>
  <li><b>Objects,</b> by level. <code>r0sx</code> merges no more than the above and a strawberry's bob; <code>n</code> adds the state of springs, balloons and crumbling blocks; <code>f</code> the winged strawberry; <code>o</code> takes the bob back out.</li>
</ul>
<p>A merged state can do whatever any of its members can, so no run is lost. Runs that do not exist may appear.</p>
<p>Every transition is recorded with what it does to the remainder. On each axis the frame adds the speed and rounds: a rotation of the circle of remainders, cut where the pixel changes. So a transition takes the remainders in one rectangle of the pixel and shifts them all alike; hitting something sets them to 0. Nothing about this is approximate.</p>

<h2>2. Backward</h2>
<p>From the exit back: for each state and frame, the exact set of remainders from which the recorded transitions still get out by frame H. The sets are unions of rectangles, pulled back through the transitions. If the start's remainder is not in the start's set, H is refuted. The smallest H that is not refuted is a lower bound: exact in the remainder, still loose in what else was merged.</p>
<p>Where that is too loose, a second level runs that merges less and follows only what the first could still win from: the pair <code>r0sxn,r0sx</code>, say.</p>

<h2>3. Concrete</h2>
<p>The game with nothing merged: every input, every random draw, breadth first. A state is dropped only if its remainder is outside its winning set. The first exit is the optimum. Where the bound is already the optimum, a depth-first try finds it in a few hundred steps.</p>
<p>Before all this, level −1 computes a lower bound on the frames from each pixel to the exit, from the same traced code, and the forward drops what is too late for H.</p>

<h2>The layers</h2>
<ul>
  <li><b class="ink0">Reached.</b> The states of the first level's forward, by the frame shown. The colour is their number at the pixel, on a log scale. A pixel is the middle of the player's sprite.</li>
  <li><b class="ink1">Abstract.</b> The states that are, at exactly this frame, on a chain of transitions from the start to the exit by frame H, if any remainder could take any transition.</li>
  <li><b class="ink2">Exact.</b> The same with the remainder carried through, from the start's (0, 0), at the last level. Yellow is what the remainder rules out: fast enough, if only the player stood a fraction of a pixel elsewhere. Purple is what the finer levels rule out, in rooms that have them.</li>
  <li><b class="ink3">Runs.</b> Runs of H frames from the concrete search, each replayed on a PICO-8. Two are the same if the player is on the same pixel on every frame. Where there are too many, 300 are sampled to pass through as many places as they can.</li>
</ul>
<p>“Exact” is exact in the remainder only. The buttons' memory is still merged there, so a state in it may be one no real run visits.</p>

<h2>What this shows, and what it doesn't</h2>
<ul>
  <li><b>That a run works</b> is checked on a real PICO-8, in the full game, after the community's runs of the rooms before it.</li>
  <li><b>That none is faster</b> rests on the model and the program. A bug that loses states makes the optimum too high and nothing looks wrong: an early version put 100 m a frame too late. The kernels are checked against a plain interpreter of the same Lua, and known runs are checked to survive every step that drops states.</li>
  <li><b>Random draws are the best case.</b> A balloon's phase and where a chest's berry comes out are whatever suits the run. Its file says which.</li>
  <li><b>One start per room.</b> How the room before was left decides which objects get an extra update while the next one loads. The start searched here is the one after the community's run.</li>
  <li><b>Rooms, not the game.</b> The fastest rooms need not add up to the fastest game.</li>
  <li><b>PICO-8, not the TAS tools.</b> They compute in doubles, so a few of the files fail in them.</li>
</ul>

<h2>The replays</h2>
<p>Each is what a real PICO-8 drew, call by call, drawn again here. Only the clouds and the snow are the page's own, because the game scatters them at random. The gray ghost is the run in the community's database.</p>
`,
};
