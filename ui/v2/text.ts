// EVERY WORD THE SITE SAYS. Edit the words between the quotes; a `${...}` is a
// number or a name the page fills in. `npm run build:v2` says if one is broken.

/** 1234567 as "1,234,567". */
const n = (v: number) => v.toLocaleString("en");
/** 1 as "1 frame", 2 as "2 frames". */
const s = (v: number, one: string) => `${n(v)} ${one}${v === 1 ? "" : "s"}`;

// ---------------------------------------------------------------------------
// Every page

export const site = {
  title: "Optimal TAS for Celeste Classic",
  /** What a search engine shows. */
  description: "The fastest possible TAS runs for Celeste Classic, found by doing shortest path search over the graph of game states.",
  /** A browser tab's, before the title: "700 m, Optimal TAS..." */
  tab: (page: string) => `${page}, `,
  back: "All rooms",
  failed: (why: string) => `This page did not load (${why}).`,
};

export const rooms = {
  name: (level: number) => (level === 31 ? "Summit" : `${level * 100} m`),
  /** In the in-depth view's header, with its category: "700m any%". */
  where: (level: number, category: string) => `${level === 31 ? "Summit" : `${level * 100}m`} ${category}`,
};

export const categories = [
  { id: "any", label: "any%" },
  { id: "100", label: "100%" },
] as const;

// ---------------------------------------------------------------------------
// The map

export const map = {
  lead: "These are the fastest possible TAS runs for Celeste Classic, found by doing shortest path search over the graph of game states. ",
  more: "More details",
  category: "Category",
  none: "no run yet",
  time: (frames: number) => `${frames} frames`,
  gain: (frames: number) => `−${frames}`,
  gainTitle: (frames: number) => `${frames} faster than the best run in the community's database`,
  noBerry: "no berry",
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

  // Into the in-depth view and out of it (the strip under the run, and in
  // depth the header's way back too).
  open: "Advanced view",
  opening: "One moment",
  again: "That did not load. Again!",
  close: "Basic view",
};

// ---------------------------------------------------------------------------
// The in-depth view ("Advanced view")

export const depth = {
  /** The picture, to who cannot see it. */
  picture: "The room, and on each of its pixels how many states the search has there",
  /** The four layers, as the tabs name them. */
  layers: ["Reachable, no rem", "Can win, no rem", "Can win, with rem", "Fully concrete"],
  /** Under the tabs, what the layer shown is; `layers`: their names; `finer`:
   *  the search had finer levels after its first (the third layer is its last
   *  level's, the second its first's). */
  about: (layers: readonly string[], finer: boolean) => [
    "All states reachable by this frame, ignoring rem. The colour scale below says how many each pixel holds.",
    "Must be in one of these states at this frame to win in time, ignoring rem.",
    `Must be in one of these states at this frame to win in time, considering rem. What's lit in ${layers[1]} but dark here is ruled out by rem${finer ? ", or by a finer level that merges less" : " alone"}.`,
    // (PICO-8: a word joiner after the hyphen, so it is not broken there.)
    "Real optimal runs, each one replayed on a real PICO-\u20608.",
  ],
  aboutAll: "The four layers side by side, at this frame.",
  noRuns: "No runs are sampled for this room.",
  all: "All four",
  only: "This frame only",
  previous: "The frame before",
  following: "The next frame",
  /** Under the picture, the colours: how many. */
  scale: ["states a pixel, by this frame", "states a pixel", "states a pixel", "sampled runs a pixel"],
  scaleOnly: "states a pixel, new this frame",
  /** Under the chart, what its lines are: the thick blue, the thin blue, the
   *  yellow, the red; `layers`: the layers' names. */
  legend: (layers: readonly string[]) => [layers[0], "Thin: new this frame", layers[1], layers[2]],

  // Fully concrete.
  roll: "Play one",
  home: "Back to our run",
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
  <li><b class="ink0">Reachable, no rem.</b> The states of the first level's forward, by the frame shown. The colour is their number at the pixel, on a log scale. A pixel is the middle of the player's sprite.</li>
  <li><b class="ink1">Can win, no rem.</b> The states that are, at exactly this frame, on a chain of transitions from the start to the exit by frame H, if any remainder could take any transition.</li>
  <li><b class="ink2">Can win, with rem.</b> The same with the remainder carried through, from the start's (0, 0), at the last level.</li>
  <li><b class="ink3">Fully concrete.</b> Runs of H frames from the concrete search, each replayed on a PICO-8. Two are the same if the player is on the same pixel on every frame. Where there are too many, 300 are sampled to pass through as many places as they can.</li>
</ul>
<p>“Can win, with rem” is exact in the remainder only. The buttons' memory is still merged there, so a state in it may be one no real run visits.</p>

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

<h2>Thanks</h2>
<p>Celeste Classic is by Maddy Thorson and Noel Berry, and PICO-8 is by Lexaloffle Games. The runs to beat are in the <a href="https://github.com/CelesteClassic/tasdatabase">Celeste Classic TAS database</a>, made by the people who have been hunting these frames for years.</p>
`,
};
