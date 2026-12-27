# The site (`ui/v2/`)

The new UI, for the public later: every room of Celeste Classic as a postcard
that pops up into a paper diorama, its fastest run replaying at once; and in
depth ("Advanced view"), the room flat and gray with what its search
tried as the only colour. It replaces the search
UI below once the owner has seen it; until then both are served, the new one
at <https://taxw-ux.porgy-vimba.ts.net/celeste/v2/> (tailnet only).

The look is all paper: saturated stock, print dots, card cut by hand. The
climb takes one night (`paper.ts`), dusk at 100 m, sunrise at the summit.

**Every word is in `text.ts`**, the page's title and description included
(`vite.config.ts` puts those in `index.html`).

**Fonts.** The display face, `Cut`, is made for the site, letter by letter, as
cuts in a sheet of card (`font.ts`): this repository's own, from no other font.
The repository states no licence, so neither does it. The text face is Jost
3.710 (`jost.woff2`, the Latin subset [Google Fonts
serves](https://fonts.gstatic.com/s/jost/v20/92zatBhPNqw73oTd4g.woff2)):
"Copyright 2020 The Jost Project Authors
(https://github.com/indestructible-type/Jost)", SIL Open Font License 1.1. Its
licence is `jost-OFL.txt`, as [Google Fonts has
it](https://github.com/google/fonts/blob/main/ofl/jost/OFL.txt); the build puts
it beside the font, and it goes wherever the font does.

| file | |
|---|---|
| `text.ts` | every word the site says |
| `main.ts` | the pages' addresses: `#any`, `#100` the map, `#any/7` a room, `#any/7/depth` it in depth, `#search` the search in detail |
| `map.ts` | the map: every room's card in the game's order |
| `room.ts` | a room: the replay, its controls, the way into the in-depth view, the downloads |
| `depth.ts` | the in-depth view: its four layers as tabs, what each is in the panel under them, the chart of states per frame and its legend |
| `plan.ts` | its picture: the room in grays, a layer's counts pixel by pixel in colour |
| `stage.ts` | the card on the table: it unfolds, leans, is laid flat under the in-depth view; always flat without WebGL2, still where less motion is asked for |
| `diorama.ts` | the card in 3D (WebGL2): parallel layers of cut card, their shadows, the run's thread |
| `picture.ts` | a frame as the card's layers: the rock, the ground, the things, the player, the ghost |
| `field.ts` | what the search tried, as the colour of each pixel and frame |
| `layers.ts` | its file (`LEVEL.layers`) read: src/site/layers.rs's format, step for step |
| `routes.ts` | the other runs, as the replay plays them |
| `code.ts` | the runs' draw calls and the other runs, decoded: src/site/code.rs's format, step for step |
| `coder.ts` | the range decoder `layers.ts` and `code.ts` share (src/site/coder.rs) |
| `timeline.ts` | the one time axis: the buttons pressed per frame, under a slider |
| `screen.ts` | a PICO-8 screen drawn from the game's own draw calls |
| `paper.ts`, `font.ts` | the colours of each room; the display face |
| `video.ts` | the replay as an MP4 (loaded when asked for) |
| `data.ts`, `dom.ts` | the data's types and fetches; element helpers |

**The data** (`src/site/`, its format in `mod.rs`; the draw calls and the other
runs coded small, `code.rs`) holds private runs and the
game's graphics: it stays in `/var/tmp/celeste-ui/staging/data`, never in the
repository. All its frames are game frames from the room's load. A run ends
where it leaves the room; the summit's, which has no exit, on the frame its
player touches the flag (`goal`), and that is its time, the database's run
included (the database lists none: `listed`). The category runner adds every
job's to it (where it ties the database, the run is the database's own file: as
fast, and proven optimal); by hand:

```bash
# Runs (CAT/TASn.tas, as the tasdatabase takes them) in real play on a real
# PICO-8, each against the database's published one.
./safe-run.sh -- ./target/quick/rewrite site replay --out DATA any/TAS2.tas 100/TAS7.tas
# What a finished search tried. Its horizon must be its optimum
# (`search --frames OPTIMUM --ceiling`), or "in time" would not be.
./safe-run.sh -- ./target/quick/rewrite site heat --search-dir DIR --out DATA
# Other runs as fast: all of them, or 300 through as many places as they can,
# each played on a real PICO-8 (the replay above must be there). Their luck (the
# balloons, where a chest's berry comes out) is that replay's, its file's seeds.
./safe-run.sh -- ./target/quick/rewrite site routes --search-dir DIR --out DATA
cd ui && npm run check:v2 DATA     # every frame against the real PICO-8's screen (LEVEL.screens.json), every run inside the search's exact layer
npm run build:v2                   # -> v2/dist/, static; DATA goes beside it as data/
```

**A public folder** is built, never uploaded, by `rewrite site publish --data
DATA --out PUBLIC`: the built page, and of the data only the runs that are the
community database's own files as fetched that moment. Every other run is
withheld whole (with what its search tried and the other runs as fast), nothing
overrides it, and data of another map is refused. The screens the check compares
with (`LEVEL.screens.json`) are not copied: the page draws without them.

**One file** from a public folder: `npm run build:one` (the page with its script,
the video's, its style and font inside: `v2/dist-one`), then `node v2/one.mjs
PUBLIC OUT [--layers beside]` puts the data in, a gzipped archive that `data.ts`
reads before it fetches anything. All of it: 9.6 MB (7.2 MB gzipped); with
`--layers beside`, 0.56 MB (0.3 MB gzipped) and the layers as files beside it,
fetched when a room's in-depth view opens.

A room costs 0.8-3.2 kB for its replay (1.3 kB the median room; it decodes in about
a millisecond in node). The in-depth view
fetches what it shows when it is opened: the colour of each layer per pixel and
frame (`LEVEL.layers`, 14-440 kB, 133 kB the median room; it decodes in 30-250 ms
in node), the counts per frame (1-3 kB gzipped) and the other runs (0.2-8 kB, 2 kB
the median room; 1-9 ms to decode). The page is 28 kB of script, gzipped, and a
27 kB font.

# Search UI (the old one)

A phone-first web UI that shows how a `rewrite search` run played out:
the state space as the room's pixel grid, the set sizes, and where the
time went. Static: a Vite build plus the data exported from each finished
checkpoint tree, served by a small node server under `/celeste/` on port
3011 (see `UI-HOSTING.md` at the repo root). Live at
<https://taxw-ux.porgy-vimba.ts.net/celeste/>.

The header carries the title with the run's headline numbers (optimum,
horizons tested, wall time), the **room switch** and the three **tabs**;
on a wide screen they share one row, on a phone the switch and the tabs
share the first and the numbers take a second. The switch is a native
select listing the runs `runs.json` names in GAME order (level index
`room.x%8 + room.y*8`), each with the altitude the game shows on entering
the room - `Room (0,0) · 100 m`, `Room (1,0) · 200 m`, `Room (4,0) · 500 m`.
The labels follow the original cart's `room_title.draw` (celeste.lua;
celeste-minimal.lua strips the drawing): room (3,1) is "old site", level
index 30 "summit", every other room `(1 + level_index) * 100 m`
(`data.ts`, `roomTitle`). The default run is still `runs.json`'s first
entry. Everything below is that run.

## The route

The hash is the whole state of what is on screen, so a link reproduces
it after a reload or on another phone:

```
#space                          the default run's Space tab
#room00/sizes                   another run, another tab
#space?h=98&t=120&g=grid&l=full the Space tab's own state
```

The Space tab writes `h` (the horizon's win frame), `t` (the step, when
stepping by frame) or `p` (the pass, when stepping by pass), `g` (grain),
`m` (3D mode), `l` (look), `s` (speed), `pc` (pacing); the Sizes tab
`h`, `y` (`lin`) and `bm` (the backward metric). Only values that differ
from the default are written, on every settled change (a scrub's end, a
button, a chip - not per frame while playing). An unknown run or tab
falls back to the default.

## What it shows

**Space** (`#space`) - the room, one cell per player pixel, brightness =
states in the cell (log scale against the level's largest cell over the
run, so one frame's brightness is comparable to the next), hue = the
ladder level (blue = level 0, through violet and magenta to orange =
exact), marks in warm white. Nothing is drawn over the room (but a
run's concrete witness, when it has one: below): the titles,
the readout and the colour scale sit around it, so the exits at the top
edge and the spawn at the bottom stay visible.

The layout. On a phone: the **stage** card (the horizon picker, the pass
title, the room / grid / 3D view, the readout under it), then the
options, the **ladder** panel and the legend, with the **transport**
fixed to the bottom, one-thumb reachable. On a wide screen (>= 1024 x
620) the Space tab is an app frame that does not scroll: the stage fills
the height the header and the transport leave (the room is as big as
fits, never bigger than the viewport), the transport runs under it with
the scrubber as wide as the stage, and the options, ladder and legend
sit in a side column that scrolls on its own. In the Grid view the panel
count per row is chosen so every panel fits the stage.

Status lives in one place each: the stage's pass title names the *pass*
(level, phase, the level's verdict); the transport's status names the
*position* (the frame or iteration, the counts, the pass number); the
scrubber's bubble names the step while it is held; the readout under the
room names the probed cell (press and drag on a phone, hover with a
mouse) and the colour scale. The ladder panel lists
every level of the horizon - its result (`win f76`, `no win by f75`,
`not run`) and marked-set size - with the current pass's level tagged
FWD / BWD; tap a level to jump to the start of its forward.

The control model has four axes; every control is bound to exactly one:

| axis | what it is | control |
|---|---|---|
| **horizon** | the win frame H the ladder tested; everything on screen is at H - every level's forward run out to H, its marks from H's backward, levels the ladder never reached at H shown "not run" | the horizon picker at the top of the stage: the OPTIMAL horizon first and the default, then the others highest first, grouped and labelled with their verdict (`h76 · optimal, every level wins`, `h75 · refuted at L9, no win by f75`, `confirmed` for a horizon above the optimum); the picker's dot and border wear the verdict colour. A refuted horizon shows no win by design. (`run.json` lists horizons in the order they RAN - a count-down from a ceiling runs 76 then 75 - so "the last one" is not the answer; `data.ts`, `defaultHorizon` / `horizonOrder`.) Switching horizon opens it at its last step |
| **time** | the position in H's ladder: which pass (level × forward / backward, in the order they ran) and where inside it - a forward sweeps frames 0..H, a backward sweeps iterations H-1 down to 1 | the scrubber (its backdrop is the passes, one band per level with its label, a backward's band dimmer with a warm hairline on top); under it the **pass scrubber**, as wide, over the CURRENT pass only (`h95 · level 0 · forward`, `f79 / f95`; ticks per frame, numbered every 10), so a level-0 forward that is a few pixels of the ladder can be picked frame by frame with a finger - the two are one playhead and follow each other, and the pass scrubber hides when a step is a whole pass (Passes, 3D stack); the step buttons (one frame / iteration), the pass buttons (to the start of the previous / next pass), the ladder panel's rows (to a level's forward), Play (sweeps to the end of the horizon and stops there - the horizon only changes by the picker; from the end it starts over) |
| **grain** | how much of that position is shown at once: *Room* = the current pass, big; *Grid* = every level's panel while the same timeline is walked - only the current pass's level animates, levels already past their passes sit at their final state, levels not yet reached are blank (tap a panel to open it in Room); *Passes* = a step is a whole pass (a forward is its whole reached set, a backward its whole marked set) so the band is seen narrowing pass by pass; *3D* = the room as a WebGL scene you orbit (one finger), tilt from top-down to edge-on (drag up / down), pan and pinch (two fingers), double-tap to reset - *Columns* walks the step timeline with each cell a column as tall as its count (log; the accumulated set dim, the moving set as a bright cap on top; a backward's reached set is a flat slab under its marks), *Stack* walks the pass timeline with one layer of cubes per pass (a forward's reached set in the level's colour, a backward's marked set in warm white, the passes below the current one dimmed), so sweeping the passes stacks the ladder up into its pyramid. `src/view3d.ts` is the renderer (raw WebGL2, instanced boxes, no dependency; ~38k cubes for the full h99 stack) | the Room / Grid / Passes / 3D chips, and Columns / Stack in 3D |
| **look** (2D grains) | *Full*: the accumulated set dim under the moving set bright, the closed levels' marks as dark bands underneath; *Sweep*: just what moves (the frontier, or the states this iteration marks); *Height map* (the default): the levels collapsed into seven bands (L0 / L1 / L2–5 / L6–7 / L8–12 / L13–14 / L15+exact), each cell in the flat colour of the finest band whose set still contains it, forward and backward alike; the broad coarse bands dark and desaturated, lightness and chroma rising with the band so the exact route is the brightest thing on screen (the two thinnest bands get a one-cell halo); the moving set magenta. The last pass is the still that shows the bands narrowing; scrubbing paints them over in order | the Full / Sweep / Height map chips |

The view opens on the answer: the optimal horizon's ladder at its last
step in the Height map look - the exact route, brightest, over every
band the search narrowed through. Play from there sweeps from the top.

Wins are not marked on the room. The heat layers never paint a cell
with x >= 128: no in-room state can be there (the cart moves the player
back inside at `x > 121`), and an export made before the exit-placement
fix (`ui_export.rs`, `read_level_frames`, 2026-09-16) recorded won states
at the next room's spawn, one room over - room (0,0)'s data still does,
at (136, 128) and (136, 124).

Playback speed is three presets (slow / normal / fast: 15, 60, 250
steps per second; Passes runs one, two, four passes per second), and
pacing is *uniform* (every step the same) or *real time* (each step's
share of the playback is its share of the run's logged time - the
level-0 passes crawl, the high-bit passes flick by - normalised so a
playthrough lasts as long as the uniform one at the same speed). The
legend's "How to read this" holds the longer explanation and the keys:

| key | |
|---|---|
| `space` | play / pause |
| `←` `→` | one step (with shift: ten) |
| `[` `]` | previous / next pass |
| `home` `end` | start / end of the horizon |
| `1` `2` `3` | speed |

**Exports** (the options card's `export` row; `src/export.ts`): the
room's grid alone - tiles and coloured cells in the *Full* look, no
paths, labels or controls - at an even integer scale (the longer side at
most 768 px: room (4,3)'s 141x133-cell box is 4x, 564x532). *Save image*
is the step on screen as a PNG (`room43nodiag_h111_f053_L0-forward_full.png`;
in Passes / 3D stack the whole pass, `..._L2-backward-whole_full.png`).
*Export video…* opens a dialog: range (every pass of the horizon, or the
pass the playhead is in), pacing and speed exactly as the playback's
(uniform or real time; 15 / 60 / 250 steps per second; real time keeps
the same total), the last frame held 1 s, 30 fps at slow and 60 above.
Each frame is drawn and encoded with WebCodecs (H.264, else VP9 / AV1)
and muxed by `mediabunny` into a plain fast-start MP4, faster than real
time and independent of the tab's animation timing (the first version
recorded `captureStream` with a `MediaRecorder` in 1 s slices: a
fragmented file whose header gave players a 1-2 s duration);
a live preview, a progress bar and Cancel while it runs, then the
video, Download, and Share (the phone's share sheet, to save it to the
photos) where `navigator.canShare` allows files. The file is named
`room43nodiag_h111_all_full_uniform-med.mp4` (`L2-backward` for one pass,
`realtime`, `slow` / `med` / `fast`).

A note on the backward: the checkpoint tree written by this run stores
each mark without its distance to the win, so a backward is shown as the
marked set split by the frame each state was first reached at, swept
from the horizon back to frame 1 (marked-so-far dim, this iteration's
layer bright) - the marks against the forward that produced them, not
the exact iteration order. A tree written by the current `Marks::save`
(which stores `dist`) exports `marks_have_dist: true`;
`hHHH_lLL.marks.bin` then carries the per-cell counts by distance.

**Sizes** (`#sizes`) - stat tiles (optimum, wall time, horizons, states
visited, frames, iterations, re-runs), then per horizon: the ladder
curve (marked set and frontier peak per level), frontier size per frame
per level, the backward's marked / re-run / loaded / targets per
iteration, the marked set by layer; level 0's frontier vs visited over
the whole run; and the ladder as a table grouped by horizon. Press or
hover a chart for the crosshair readout. Log / linear y.

**Time** (`#time`) - the waterfall: x is time (the log's per-frame and
per-iteration totals laid end to end after the kernel prebuild; the log
has no wall clock), rows are horizon → level → phase → every frame /
iteration as a column split into emit / own / checkpoint (a forward
frame) or parallel / serial (a backward iteration). Drag across
the overview strip or the waterfall to zoom to a span, pinch or scroll
to zoom, tap a block for its numbers (a horizon / level / phase block
also zooms to itself), "back" pops the previous span, double-tap resets.

## Regenerating the data

The data directory (`/var/tmp/celeste-ui/data`) holds one subdirectory
per run and `runs.json`, the hand-written list of the runs to offer, in
order, the first one the default:

```json
{
  "runs": [
    { "id": "room10", "label": "Room (1,0)" },
    { "id": "room00", "label": "Room (0,0)" },
    { "id": "room43nodiag", "label": "Room (4,3) · ...",
      "category": "No Diagonal Dashes", "pick": "ours 106 vs TAS 111" }
  ]
}
```

`category` (absent = `any%`) groups the room switch: any% first, then the
other categories in runs.json order, each in game order. The switch shows
`Room (4,3) · 2900 m · ` plus `pick`, or without one the frame the label
names (`exit at frame 85` -> `85 f`).

Each run's subdirectory (`id`) is produced by `rewrite export-ui`
(`src/ui_export.rs`) from a `rewrite search` checkpoint dir: the
search's record (`result.json`: the levels, their first wins and arc bounds,
the optimum, the witness and its path, the wall time), each level's tree and
the search's marks record (`support.marks.bin`, `arc.marks.bin`: what its
final level's arc phase wrote). It reads only the
frame files' region blocks (keys, cell masks, win masks), the tree's
forward record (`forward.tsv`: the per-frame sizes and timings) and the
marks files, streamed - region by region, the marks files mapped and
merged with each region's keys - so its memory does not grow with the tree
(an 82 GB tree: 1.6 GB of heap). A run is one horizon: one level per `--level` of
the search, and with the marks record the last level gets the
remainder-free backward's marks and one more level is the remainder-exact
ARC backward over the same tree (`forward_of` in `run.json`: no forward pass
of its own; a node is marked when its winning set W_t is non-empty at some
frame t, drawn at its first-reach layer). With a concrete witness, its
inputs and the player's position per frame (`result.json`) are drawn over
the room as a path (below). `--witness FILE` replaces
it and `--reference FILE` adds a second one to compare with, in the same
format plus an optional `label` line and `dashes F:DIR ...`:
`rewrite pico8 align --room X,Y --category CAT --name 2900m --prologue P
--inputs OUR_TAS --out OUTDIR` writes both
(`ours.txt`, `reference.txt`) from a community TAS and ours replayed in the
ORIGINAL cart, so the two are directly comparable.

`--download FILE` embeds a file byte for byte (`download` in `run.json`):
the header gets a **Download TAS29.tas** button saving it, next to its frame
count in the database's convention (its inputs - 1). The category runner
passes the tasdatabase upload it verified in real play, so the download IS
the upload (until 2026-10-11 the export re-derived the file from the path
file's `db` / `prologue` / `seeds` lines, and two recorded runs offered a
file other than the one submitted).

A path (Room and Passes grains; the `witness` / `paths` chip, `w=0` in
the hash hides them) is the player's 8x8 box at the frame shown - ours
cyan and filled, the reference yellow and outlined, so on the same spot
both still read - the three frames before it as fading outlines, the
route as a thick dark-cased ribbon through the box centres (brighter up
to the frame; the reference's wider, so where the two run together it is
a yellow edge around ours) with a dark dot per frame (wide spacing =
fast), and an arrow
where each dash starts, faint until it has happened. Under the room, a
line says where each is at the frame (`f53 · ours 29,66 dash → · TAS29
27,56`). Under that line, the **inputs** (the options card's `inputs` row; `k=0`
in the hash hides them; `src/inputs.ts`): per path - ours, then the
database TAS - a UCT-style pad (the arrows, J jump, X dash) lit with the
buttons held at the frame shown, and a strip of the frames around it, one
lane per button, the frame shown outlined, a frame number every 10. The
byte at frame f is `inputs[f-1]`, the one the game read to reach the box
drawn at f (the PICO-8 replay's convention), so a dash marked at f has X held at
f. A fresh press of jump or dash (held, and not on the last frame the
player read input) is bright with a white edge, a held one dim. The two
frames after each dash start are hatched and labelled `frozen`: the cart's
`freeze=2` skips `_update`, so their input does nothing. They come from
the `dashes` list; the orb's `freeze=10` (room (5,2)) is not marked.

Room (3,3) at h172:

```bash
./safe-run.sh -- ./target/quick/rewrite search --level-minus-one 172 \
    --search-dir /var/tmp/arc33-172 --frames 172 --room 3,3 --level r0sxn
./safe-run.sh -- ./target/quick/rewrite export-ui --search-dir /var/tmp/arc33-172 \
    --out /var/tmp/celeste-ui/data/room33arc172
# then list it in /var/tmp/celeste-ui/data/runs.json (above)
```

Runs exported by the deleted precision ladder (several horizons, `[ladder]`
logs) still render; the exporter no longer reads their layout.

A run's layout (`run.json`, `timings.json` + one binary per horizon/level) is documented
at the top of `src/search/ui_export.rs`; `ui/src/data.ts` is its reader,
with every file fetched as `data/<run>/<file>`. A run that fails to load
shows an error card with the export command to rerun; a run whose
`run.json` lists no horizons says so.

## Building and serving

```bash
cd ui
npm install
ln -sfn /var/tmp/celeste-ui/data public/data   # for `npm run dev` only
npm run typecheck && npm run build              # -> dist/
systemd-run --user --scope -p MemoryMax=2G --quiet node serve.mjs &
curl -s localhost:3011/celeste/ | head
```

`serve.mjs` serves `dist/` under `/celeste/` and the data directory
(`DATA_DIR`, default `/var/tmp/celeste-ui/data`) under `/celeste/data/`,
gzipped. The hashed assets are immutable; `index.html` is never cached
(so a new build is never hidden by an old one); the data is
`no-cache` with `Last-Modified`, answering 304 to the browser's
`If-Modified-Since`, so a re-export shows on reload and an unchanged
multi-MB binary is not re-sent. Restart the server after editing
`serve.mjs`. `npm run dev` runs Vite's dev server on the same port and
prefix (stop `serve.mjs` first).

`node_modules/`, `dist/` and `public/data` are git-ignored; nothing
generated is committed.

## Source layout

```
src/main.ts      the shell: header, run switch, tabs, the hash route
src/ui.ts        DOM helpers, chips (segmented controls), the scrubber,
                 buttons, icons, key/value strips
src/style.css    the visual system (tokens at the top)
src/data.ts      the exported run's reader and the number formatters
src/space.ts     the Space tab (the four axes above)
src/room.ts      the room renderer: count grids composited over the tiles
src/color.ts     the level hues, ramps, height-map bands, phase colours
src/view3d.ts    the 3D grain's WebGL2 renderer
src/sizes.ts     the Sizes tab
src/chart.ts     the line chart
src/timeline.ts  the Time tab (the waterfall)
src/export.ts    the PNG and video exports of the room
```
