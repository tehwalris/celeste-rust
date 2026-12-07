# The check ladder

One entry point: `./check.sh TIER...` (several tiers run in order: `./check.sh t0 t1 t2 big`). Each step runs under `safe-run.sh` with
a 10G cap (the nextest runs 20G) and prints `ok`/`FAIL` with its wall time.
The run exits non-zero on any failure, and a build that fails ends it (the
steps after it would test the last build's binary). `--pin` writes the outputs as the new
pins (see Re-pinning). The times below are from the quick profile at 16
threads, on the shared 32-thread machine at load 15-40, prebuilt. Walls move
up to 2x with the load; instruction counts do not.

## The refactor's contract: the black-box pins

These checks do not care how the code is written. A change keeps them
byte-identical, or re-pins them on evidence.

- **The fixture frames' fingerprints**: the `f`, `h` and `e` lines (new
  states, frontier hulls, edges, by content) of single frames, 16.16 and
  float (t1, big), and their `b` lines (the bytes of every file the frame
  wrote: frame and edge files). The fixtures themselves are rebuilt from scratch against
  their pins by `./check.sh fixtures`.
- **The room (1,0) gates** (t2): the f0-f44 `ckhash` (states, edges and
  hulls), and the arc gate. The arc gate pins the marks, W at every frame
  f0-f35, the optimum, the concrete witness (its `[gate]` lines: `rewrite
  gate --search-dir`, the arc phase rerun over the finished search) and the
  known route (`--prefer`, `search::known`; `--ceiling`: it must exit).
- **The objects-ladder search** (t2): room (4,2) `r0sxn,r0sx`, every
  `[gate]` line, and its UI export.
- **The float and dual gates** (t2), and the float twins' frames (t1).
- **The differential checks against the reference engine**:
  - t1: `check ref`, `check arcs` (and `check arcs --fault` must fail),
    `check keys` and `check widen`; `keycheck-r60s`, the fixture whose keys
    hold a JOINT field (room (6,0)'s ten platforms, `shape::JOINT`), every
    row's key recomputed at the boundary;
  - t2: `reference10[f]`, the reference engine's forward tree equal to the
    kernels', f0-f27 with edges and hulls, fixed and float; `reference60f`,
    the same at the fruit level (the r60s fixture to step 48);
  - the hull replay over the recorded edges under the forward's prunes
    (`check replay`): t1's `replay-r42n` (level -1) and `-f42n`, t2's
    `hull10[f]` (room (1,0)).
- **A platform room** (t2): its forward to step 71. Big has its frame.
- **Real searches** (real): nine rooms to their real exits at their known
  optimum.
- **The instruction budget** (perf).
- **The generated code** (kernels, in `all`): the kernels' IR of every
  room's every level, by digest (`gates/estimate/kernels.txt`). A tracer or
  emitter refactor that changed nothing leaves it as it is; the pins above only
  say the results did not move.

## The ladder

| tier | runs | wall |
|---|---|---|
| inner loop | `./safe-run.sh -- ./one-cargo.sh cargo check --all-targets`; `... cargo nextest run <filter>` (debug); `./check.sh --content t1:frame-r62h` (storage) | 1 s; 2-3 s + the tests after an edit; 3-12 s after an edit ("The build") |
| `t0` | the unit tests (nextest, quick; the `#[ignore]`d aside): the pre-commit run | 2-3 s (+ the incremental test build after an edit) |
| `t1` | single frames from the fixtures, fixed and float, in 5 lanes: THE REFACTOR GATE | 35-50 s |
| `t2` | end to end and the slow tests, in 4 lanes | 55-130 s (load) |
| `big` | the reference frame (6,2) f56 -> f57, the platform frame | 38 s |
| `real` | nine rooms searched to their real exits (any% and 100%; level -1, the objects ladder, a platform room): bounds, optimum, witness | 3 min (+ their kernels) |
| `perf` | the instruction budget: the RELEASE build, measured; milestones and `all`, not every change | ~4 min after an edit (the release build ~3.5 min, the frames 33 s) |
| `local` | the local goldens, the PICO-8 probe goldens | ~2 min (the probe build) |
| `fixtures` | every fixture rebuilt from scratch against its pin | 3-4 min |
| `all` | the pre-merge run: every tier above and the pre-merge tests (53 s), the kernel cache keyed on every source (`full-kernel-key`) | ~18 min after an edit (the release build and every kernel set in it) |
| `kernels` | every room's generated code by digest (its settings the truth's, below): in `all` (the kernels are the strongest check on a tracer refactor) | ~2 min (16 before 2026-12-07) |
| `estimate`, `estimate-check` | THE ESTIMATE (`rewrite estimate run`, release) and its correctness pass: "The estimate" below; `all` runs `estimate-check`, not `estimate` (a timing: it reads the machine-local truth and FAILS where there is none) | ~30 s warm (+ the release build; a commit's first run builds its samples' kernels, ~3.5 min), ~4 min |

Develop's ladder before this one (2026-10-16, measured against this one
back to back, twice): t0 123 s, t1 61 s, t2 81 s, big 7 s.

Run the inner loop while editing, t0 before every commit, and t1 after any
change to the forward, the kernels, the tracer or the storage. Run t2
before handing a change over, perf at milestones (a change meant to be
faster, or one that may cost), and `all` before a merge. Background anything
over ~30 s and wait for it with a Monitor until-loop; do not poll.

### t0: the unit tests

Unit tests are kept only for the basics:

- PICO-8 and doubles arithmetic (`pico8_num`, `lua_f64`, and the
  kernels against both, `transpile::asm::tests`), with overflow raising;
- the data structures: key packing (`exact`), the visited set and its
  packed tables, region sets, bundles, edge and frame files;
- the arcs' set operations and the backward and reach DP against their
  definitions (`arcs`, `backward`, `reach`, `hull`), the decode against
  the cart (`rem`);
- what no pin reaches. These cover the tracer's and the emitter's edge
  cases (overflow declines, error ownership, folding exactness), the
  console's corpora (`probe`), the CLI and the tools (`src/tools/`).

A test that builds a room's kernels or runs a forward does not belong in
t0. 2026-10-16: tests the pins cover were deleted. Each deletion's evidence
is a bug injected by hand that the pins caught; see the commit. The slow
ones moved out. Every `#[ignore]` reason starts with the tier that runs it
(`conventions` checks this):

- `slow, `: t2 runs it (nextest `--run-ignored only`, 8 at a time);
- `pre-merge, `: `all` runs it, one at a time (a level -1 table build,
  ~250 CPU-s);
- `local, `: `./check.sh local` runs it.

So t0's "N skipped" is these, not a pass.

### t1: single frames (the refactor gate)

The steps run in five lanes, one per fixture family: r10, r62h, r42 (r42n,
r42x), f10 and f42 (f42n, f42x). A step names the fixture's tree (`--tree`)
and the frame, never its settings: the commands that read a tree take
them from its records (and refuse them as flags).

| steps | what |
|---|---|
| frame-r10, -r62h, -r42n | `bench frame --edges --checkpoint --expect` of r10 f55, r62h f50, r42n f60: the f/h/e/b lines against their pins |
| frame-f10, -f42n | the same in float |
| keycheck-r10, -r42n, -f42n | `check keys`: every emitted row's key recomputed from its fields, and decoded back; every stored row's key the boundary's; the f/h/e lines against the frame pins |
| refcheck-r10, -r42x, -f10, -f42x | `check ref`: 32 rows through the kernels and the reference engine; the converters agree |
| arccheck-, arcfault- (r10, f10; arccheck also r42x, f42x) | `check arcs`: 32 recorded transfers against the reference; with `--fault` it must fail |
| widen-r10, -r62h, -r42n, -f10, -f42n | `check widen`: the widening table's two sides agree on every stored row and 64 rows' emissions |
| backward-r10arc, -f10arc | one arc backward step, W f45 of h56 |
| replay-r42n, -f42n | `check replay`: the tree replayed from its recorded graph under its prunes (level -1: r42n) reaches exactly its states, and its frontiers by content (states, layers, hulls), at every frame |

### The storage loop: single frames, content only

For work on how states are stored (the visited set, the frontier, the frame
files):

```bash
./check.sh --content t1:frame-r62h        # one frame
./check.sh --content t1:frame-r10,frame-r62h,frame-r42n big:frame-r62h57,frame-r60s
```

- `t1:STEP,...` and `big:STEP,...` run only the steps named (as the tiers
  print them), with the build and their fixtures; a name that ran nothing
  FAILS.
- `--content` compares a frame's states, hulls and edges (the `f`, `h`, `e`
  lines) but not the bytes of its files (the `b` line); the files are still
  written, read back and checked. Skip `b` only WHILE A FORMAT IS CHANGING,
  NEVER AT A MERGE: merge on `t1` and `big` without it, the `b` lines re-pinned
  in the commit that changed the format. It is refused with any other tier and
  with `--pin`, and the last line of the run says what was not compared.
- Time (2026-12-05, idle machine): 0.8 s a frame, 2.8 s the five above, with
  their kernels cached. After an edit to `src/` the kernels stay cached (their
  key is the tracer's crate: "The build" below): 3 s for one frame after an
  edit that moves no line, 10-12 s after one that moves lines in a storage
  module. After an edit to the tracer, ~35 s: its crate's build (~30 s), then
  the frame's kernels, traced again (0.5 s r10, 0.9 r42n, 1.5 r62h, 2.6
  r60s) and compiled where their IR moved.
- A frame loads the visited set from the fixture's frames, through the code
  that absorbs each frame, then steps once: what the last step stores is
  checked by the next step alone (`t2`'s forwards).

| step | frame | covers |
|---|---|---|
| `t1:frame-r62h` | (6,2) f50 | the usual one: 305k states in, 2.1M visited, 8.3M edges re-pushed, 669k hulls grown |
| `big:frame-r62h57` | (6,2) f56 | LARGE and RE-PUSH HEAVY: 705k in, 5.7M visited, 27M edges re-pushed, 1.3M hulls grown |
| `t1:frame-r42n` | (4,2) f60 | an OBJECT ROOM, its objects widened, under level -1: 48k in, 370k visited |
| `big:frame-r60s` | (6,0) step 70 | a PLATFORM ROOM, split frame, keys with a joint field, a key space that grows: 73k in, 430k visited, almost no re-push |
| `t1:frame-r10` | (1,0) f55 | no objects: 85k in, 795k visited |
| `t1:frame-f10`, `t1:frame-f42n` | the same in doubles | the float hulls (another point type) |

### The build: what an edit costs

THE KERNELS' KEY. The workspace is cut where the kernels end:
`crates/celeste-tracer` holds the tracer, the graph IR and its emitter, the
run's settings and a kernel's recipe (`recipe::Traced`, built there for both
arithmetics). A kernel is a function of that crate, the crates below it, the
Lua and the cart, so the kernel cache keys on those alone (build.rs), and an
edit to `src/` loads every kernel set as it was. (And on the walk's start,
`trace::start`: plans/architecture.md "The three interfaces".) An edit to the
tracer traces a set again; a kernel whose IR it left as it was is not compiled
again (its code is kept by its IR). Two things hold the key:

- the compiler: `src/` is above the tracer's crate, so nothing in it can
  reach a recipe;
- `conventions::the_kernel_key_covers_what_the_compiler_read`: every file
  the compiler read for the crates below (their dep-info: modules,
  `include_str!`'s Lua, `#[path]`) must be in a tree the key hashes, and no
  environment variable may be read but cargo's. A file the key misses
  fails it.

`./check.sh all` builds with the feature `full-kernel-key` (every source
file in the key, as before this cut), so the pre-merge run traces every
kernel set fresh. Proven on 2026-12-05 (room (1,0)'s fresh IR, fixed and
float, by digest): edits to seven files outside the key (storage, search,
frame, compiled, engines, tools) left the key and the IR as they were; an
edit to each of core, names, engine, the tracer (trace, transpile,
settings), the Lua, the cart, Cargo.toml and Cargo.lock moved the key.

THE QUICK PROFILE is incremental, a codegen unit a module, no LTO between
units, and the tracer's crate in one unit. `./check.sh --content
t1:frame-r62h` after one edit, each from a warm build (2026-12-05, load
~15-20; before: the one quick build, 16 units with thin LTO, the key over all
of `src/`):

| edit | before | after |
|---|---|---|
| storage, moving lines (a line into `storage/set.rs`) | 40.8 s | 11.8 s |
| storage, in place (no line moves) | 42.6 s | 2.6 s |
| a tool (`tools/uploads.rs`) | 40.7 s | 3.1 s |
| a comment in `src/` (moves lines: `storage/visited.rs`) | ~41 s | 9.6 s |
| a doc (`plans/`) | 0.8 s | 0.9 s |
| the tracer (`trace/interp.rs`): its crate, the frame's kernels | 43.0 s | 39.6 s |

- The limit now: an edit that MOVES LINES recompiles every function below
  it in its file (their panic locations name lines), with their generic
  instances in both arithmetics, in the library and again in the binary: a
  storage module's ~7 s of LLVM, then ~3 s. An edit in place compiles one
  function. A tracer edit is the tracer's crate in one unit (~30 s), then the
  kernels.
- What it costs: the quick binary's forward step takes ~28% more
  instructions (r62h f50 19.1 G against 15.0 G) and the reference engine
  runs ~1.2x slower; warm, t1 41 -> 51 s and t2 104 -> 126 s (load ~20). The
  release build is the perf tier's and is not this profile: the crate cut
  moved its three frames by 0.01-0.02%.
- DEBUG ASSERTIONS AND OVERFLOW CHECKS are on in it (2026-12-07; std's own
  checks of unsafe code come with them), so every tier but `perf` runs with
  them, the real searches too; a release build has neither. Before, no tier had:
  from `55bc78f0` (2026-10-25) any forward died at its first decode where they
  were on (the decoder made a block before its columns, against `Rt2::new`'s
  own assertion; the block it returned was whole), so the storage's, the
  hulls' and the arcs' assertions had checked nothing for six weeks. They all
  hold. Cost: `--content t1:frame-r62h` after a storage edit 11.3 -> 12.8 s,
  after a tracer edit 32.7 -> 36.3; t1 36 -> 45 s, t2 62 -> 71, real 92 ->
  100, `kernels` 102 -> 165, `all` 10.0 -> 12.0 min. In the RELEASE build they
  would cost 27-34% of a step's instructions (11-18% of its wall).
- Unit tests: `cargo nextest run <filter>` (debug, incremental) after a
  storage edit builds its test binary in ~2.5 s (`-p celeste-rust --lib`:
  2 s; `-p celeste-tracer` for the tracer's own tests: 4.6 s after a tracer
  edit). A test slow unoptimized belongs under `--cargo-profile quick`.
- Tried and dropped (2026-12-05): the command line moved into the library
  (the binary a thin `main`; a storage edit 8.3 s against 11.0) moved the
  RELEASE step by +0.55% (r62h, r62h57) and +1.9% (f42n), over the perf
  budget; opt-level 1 or 2 (6.4 and 8.5 s against 8.3 s, a slower step); the
  tracer in 16 units (traces as slowly as in 256: without LTO only one unit
  recovers the inlining, 0.70 T against 1.0 T instructions for room (6,2)'s
  set; 256 units would build a tracer edit in ~14 s, and trace every kernel
  set 1.6x slower); thin LTO across 256 units (18 s a storage edit);
  line tables or no debug info for the debug tests (~0.5 s of ~2.5). The
  linker is rust-lld already (rustc 1.92's default).
### t2: end to end

The steps run in four lanes:

- **gates**: `gate10-forward` and `gate10-arc` (CLAUDE.md's three room (1,0)
  oracles and the known route), their float twins `gate10f-*`,
  `gate10d-dual` (the dual search, its bound and witness), `search42-objects`
  (the objects ladder at a synthetic win, every `[gate]` line), and
  `export-ui` (the UI export of four of these searches, by digest);
- **properties**: `reference10` and `reference10f` (`check reference`: the
  reference engine's forward against the kernels', `ckhash --edges --hulls`
  f0-f27), and
  `hull10[f]` (`check replay` over the kernels' tree to f36: its recorded
  edges reproduce its states and frontiers at every frame);
- **platforms**: `forward60-platforms` (room (6,0) `r0sxf` split frame to
  step 71, its ten platforms exact, one joint field; its
  `ckhash --edges --hulls` the r60s pin), `widen-r60s`, `reference60f`
  (`check reference` of the r60s fixture to step 48: the fruit level), and
  `keys60-real-play` (the room in real play, `--loading-jank 2`: the first
  platform an update behind the other nine, a fresh forward to step 52 and
  `check keys` of its last step; plans/correctness.md C15);
- **slow**: the `slow, ` tests. These are the hull forward between the exact
  reach and the widened forward (f34), the exact reach of the known route,
  the split frame at a near level, a run killed before its done marker, a
  cached kernel set and one built at 1 and 8 workers, the lanes the kernels
  decline against each body's `live` and `error` compiled, the float goldens (UCT,
  Celia), the fly fruit's and the floors' pins, the reference at the fruit
  level, level -1's tables on known routes, a wrong cut `check known` names,
  the maps' tile scans, and the concrete and dual searches' breadth-first
  layers (room (1,0)'s arc gate with the depth-first try skipped: the
  witnesses pinned, the same at 3 and 32 threads).

### big, real, perf, local, fixtures

- **big**: frame-r62h57 (the reference frame (6,2) 100% f56 -> f57: 800,821
  new states, 27M edges re-pushed) and frame-r60s (the platform frame step
  70 -> 71), with their b lines.
- **real** (`gates/real/`): `rewrite search --ceiling` of nine rooms as
  their profiles ran, the public community TAS the known route: any% (6,3),
  (4,2), (5,0), (7,2), (1,0), (7,0), (1,2) (a platform room: level -1's
  tuples), (6,2) (a shape holds rows in the room and out of it) and 100%
  (4,3). Every other search of the
  ladder has a synthetic win (`--win-at`), which level -1 refuses. Its pins
  are the arc bounds, the optimum and a digest of the witness's inputs, never
  our inputs: the repo is public, and only rooms that tie the public database
  belong here.
- **perf, the instruction budget** (`gates/perf.txt`): one STEP's
  user-space instructions on three bench frames, of the RELEASE binary (fat
  LTO, one codegen unit; the tier builds it): r62h f50 (13.85 G), r62h57
  f56 (37.37 G) and float f42n f60 (4.38 G), pinned 2026-11-29 (`fwd-one-pass`).
  - The count is `bench frame`'s own (`storage::bench::Counters`, every
    thread, around the step alone: no kernel build, no tree load, no
    fingerprint), each rep's on its `[bench] rep` line; the least of
    `--reps 3`. Always 16 threads. Until 2026-11-29 it was `perf stat` of
    a 3-rep run less a 1-rep run, over 2, which counted each rep's
    fingerprint and copy too: 11-17% of the count (r62h57 43.70 G against
    the step's 37.37 G).
  - Not the quick binary: its codegen units re-partition on unrelated
    edits (the wave's generics are instantiated in the binary crate): a
    diagnostic's edit in `rewrite.rs` moved all three frames by +2.2-3.1%
    (2026-10-16). Release, and quick at one codegen unit, are stable
    across such edits.
  - A frame more than 0.5% over its pin FAILS, and so does one more than 1%
    over its FROZEN BASELINE (`gates/perf-baseline.txt`, the pins when the
    refactor started, which only `--pin-baseline` writes): many small steps
    cannot creep past it. One more than 0.5% under says to re-pin. One more
    than 20% off either way FAILS as implausible (another frame, or a broken
    count), never a re-pin.
  - Run to run the step's count stays within 0.02-0.04%; the old count's
    within 0.2% at load 30-190. A loop injected
    into the wave, adding 0.73 G a rep, failed r62h (+3.7%) and f42n
    (+11.9%); r62h57 passed at +1.5%.
  - Re-pin (`./check.sh perf --pin`) only for an intended speedup, or a
    change that has to cost, and say which in the commit.
- **local**: what needs the machine, not the checkout, so t0 does not run
  it. `engines::oracle::tests::the_local_goldens` replays the local store
  `/var/tmp/float-goldens`: our unsubmitted witnesses' goldens, and each
  witness replayed in the fixed engine from the start it was found at (its
  listing line's `jank=J|-`), its first input on the frame the player is
  created (plans/correctness.md C16).
  `engines::probe::the_golden_files_are_current` runs every probe
  corpus on a real PICO-8 (`rewrite pico8 probe-goldens`) and fails where
  its golden moved (rewritten in `lua/probe/`: read the diff). Where the
  store or PICO-8 is absent, its test passes and prints SKIPPED, the run's
  last line says so, and the run FAILS: a check that compared nothing is
  no pass (plans/correctness.md C14).
- **fixtures**: `tools/fixtures.sh verify all big` rebuilds every fixture
  beside the installed one and checks its fingerprint. This is the only
  check of a fixture's early frames under the current code. The other tiers
  run one frame from it.

### The forward frame benchmark (`rewrite bench frame`)

perf is the regression check. This is the profiling workflow, for speed
work on the forward outside the kernels: emission, unit ends, re-pushes, the
region phase, the frame end, the checkpoint.

`rewrite bench frame --tree DIR --step F --edges --checkpoint --reps N`
runs step F -> F+1 of a tree (`ForwardState::at`). It prints the pins: the
`f`, `h` and `e` lines and `b` (the bytes of every file the frame wrote).
Every rep must agree. Its stderr renders the frame's statistics
(`storage::stats`, one registry: the `[fwd]` line's and `forward.tsv`'s
too): per rep a `[bench] rep` line, and the `[cost]` report: per time
(walls, worker times, and the wave's worker-seconds by phase: `bench frame`
times them always) its min and max over the reps, its share of the wave's
budget, its hardware counts and its cost per element, in time and in
instructions; the counts, the bytes written and the resident sets. A
frame end step's instructions are every thread's (the step counters); with
`--phase-counts` a phase's are its workers' own (each thread's counters
read with `rdpmc` at the phase timers: ~0.2-0.5% more instructions, so the
perf tier counts without), and `outside the kernels` is the step's
instructions less the kernels' phase, per emission: the number the
forward's overhead work tracks. `--perf-control CTL,ACK` profiles the
steps alone (`perf record -D -1 --control fifo:CTL,ACK ...`).

`--phases`' `[mem]` lines sample the anonymous resident set and the live
heap at the phases' boundaries.

The tree is a fixture (`tools/fixtures.sh ensure NAME`; a new one is a
`spec` case there) or any forward's (`rewrite forward --steps F --tree
DIR ...`): a tree serves any step up to its last. The run checks itself
against a pin of its own: `--expect FILE` (the lines), written by a first
run with `--pin`; a later run that differs FAILS and shows every
difference.

```bash
./safe-run.sh -- target/release/rewrite forward --room X,Y --level LEVEL [--level-minus-one H] --steps F --tree DIR
./safe-run.sh -- target/release/rewrite bench frame --tree DIR --step F --edges --checkpoint --reps 3 --threads 16 \
    --expect DIR.lines [--pin]
```

Wall times need a quiet machine:

- give the load, repeat, and take the minimum;
- prefer worker-seconds and per-element costs, or perf's instruction counts;
- never quote a speedup from one noisy pair.

For a profile, `perf record -g -m 8 -- rewrite bench frame ...`:

- `-m 8`: the mlock budget is per user.
- The kernels are `.so`s in `$TMPDIR/asm-scratch/PID/`, gone when the next
  process starts: run `perf report` first.

### The kernel build benchmark (`rewrite bench kernels`)

A start room's kernel set at one `--level` under the run's flags, no tree:
the walk and the lowering as a search builds them (no kernel cache), then
per FUNCTION (a TSV line; `transpile::share`) the kernels it is, its first
one's name and region, their fused nodes, bodies and roots, its IR bytes
and the parts it is cut into (`asm::llvm::parts`; `REFUSED` past the
budget). `--llc` builds each ONE AT A TIME, so `llc`'s wall time is its
own. `--ir DIR` keeps the IR, a cut function's also whole
(`<sym>.whole.ll`), so `llc` can be studied on the files alone
(`-time-passes`, `perf stat -e instructions:u`: on a loaded machine count
instructions; peak memory with `/usr/bin/time -f %M llc ...`, not from
inside `rewrite`, whose own high-water mark a spawned child inherits).
`--threads 1` keeps the whole run on one core.

```bash
./safe-run.sh -- target/quick/rewrite bench kernels --room 3,0 --level r0sxfn --category any --loading-jank 4 --region 8,6 \
    --threads 1 --ir DIR [--llc]
```

### The estimate (`rewrite estimate run`)

The benchmark the performance work hill-climbs: TOTAL RUNTIME and PEAK
MEMORY across every any% and 100% room, in about 30 s (a warm kernel cache; a
commit's first run builds the samples' kernels, ~3.5 min, and says so).
`./check.sh estimate` builds the release binary and runs it;
`./check.sh estimate-check` is its correctness pass.

**The model** (`estimate::scale`): what every room's search cost last night,
its FORWARD's wall and peak times what the SAMPLES cost now over what they
cost last night - its own room's sample where it has one, else the MEDIAN of
the five. All else (kernel builds, level -1, the arc phase, the concrete
search) as it was. With no change the estimate is last night's
measurement; what it can get wrong is only a change, and only until the next
night.

- **The truth** (`/var/tmp/celeste-truth`, machine-local, never committed):
  `<category>/<room>/` with the `result.json` and `stats.jsonl` any `rewrite
  search` writes, one per room of `gates/estimate/kernels.txt` (a lost room
  fails: it would read as a speedup), and `samples.json`, the samples as THAT
  NIGHT'S binary measured them. `rewrite estimate renew --from DIR` makes
  it from a night's searches (DIR: one directory per room) and refuses an
  incomplete night; run it with the night's own release binary, after its
  searches. Both halves are then one commit's on one machine, so what a
  sample leaves out of a real frame (a fresh process against one many frames
  in: 2-11% faster) cancels.
- **The samples** (`estimate::samples`): five rooms' level 0, at a tiny
  frame, a small one and two big ones each, from FIXTURES
  (`/var/tmp/celeste-fixtures/estimate/<formats>/`, `rewrite estimate
  fixtures`: read-only trees, a snapshot of the forward's own visited set
  before each place). Their flags, levels and places are frozen in the
  table: they need not be what the nightly runs, only the same then and now.
- **The median**, not the mean: the largest speedup since the first truth
  was one room's alone ((6,0)'s keys: its forward x0.26), and the samples'
  mean would have given every other room x0.84.
- **`--startup`** (~3 min more): three rooms' kernel sets built cold, against
  the same rooms' builds last night, scale every room's kernel builds.
- **The kernels' share and the forward by stage**: the frame's end and
  checkpoint are the truth's own walls, scaled; a room's wave is split by
  its sample's (else all the samples') worker time per element and the
  room's own elements (a search does not time its phases: `--phases`), so
  it is the roughest number here.

**Validated** (2026-12-06):

- *No change*: four rooms searched again at the night's code took x0.994 to
  x1.008 of the night's forward and x0.995 to x1.013 of its peak: last
  night IS the truth, to 1%. The samples repeat to 1-2% (to 6% beside other
  work; their instructions to 0.1%).
- *Eight days of changes* (the first truth at 62bc83e3 to the night's
  f3be99b7, (6,0)'s forward x0.26 among them), over the frames with the same
  counts in both, the samples' ratios read off the same two searches: the
  forward estimated 915.6 s, measured 904.6 (+1.2%; 1320.6 before); the 40
  rooms without a sample of their own off by -7% to +8% (3.5% rms).
- *A change that slows every stage unevenly* (8 threads for 16): the samples
  x1.30 to x1.62, the median x1.46; (1,2), without a sample, x1.58 (-7%), its
  peak x0.82 against x0.78 (-5%).
- The cost model this replaced (18 stages as curves of their counts, 2,525
  lines): 4370.9 s for a night that took 3314, its profiles a week old (+32%);
  fed the night's own, +1.6%, rooms' forwards off by -29% to +79% (13% on
  average); the peak 28.3 GB against 40.3 either way.
- The wave's split: in four rooms timed with `--phases` the emission's,
  re-push's and regions' shares came within a factor 0.8 to 1.5, the kernels'
  within 0.5 to 2.4 (a third low over the four). Searches run with
  `--phases` would give it exactly.

**What it cannot predict**: a change to what a search DOES (a level, a filter,
a key: the counts are last night's), but for a sampled room's own; a change
to the kernel builds without `--startup`, or to level -1, the arc phase or
the concrete search (47% of the total is as it was); a change that small
frames or ladder levels feel differently from the samples' big frames. The
next night corrects all of them. The night's kernel cache starts empty and
its searches share it, so `kernel builds` is what the kernels of every room
cost, each built once: a set any% built 100% loads (the TOTAL line counts the
sets loaded). A night over a cache of an earlier run's has a smaller one:
compare totals of nights alike.

The correctness pass (`rewrite estimate check [--pin]`, outside every
timer; it reads the fixtures alone): each sample's
frames again, fingerprinted by CONTENT (`ckhash`'s
`f`/`h`/`e`: new states, hulls, edges) and compared with the fixture's own
recorded frames (the snapshot, the load and the step against the forward
that made them) and with its pin; two samples' backwards, W per step
(`[gate]`'s fingerprint); two routes' states (public community TASes)
stepped under every input as the concrete search steps them, the successors'
exact identities - against their pins (`gates/estimate/NAME.lines`). A
difference fails. The pins are by content: file formats are free to change.

`rewrite estimate probe --sample 100-4_3 [--threads N --reps R --stages]`
steps one route's states alone: a step's worker time, instructions, classes
and leaves, bytes a state, and (`--stages`, `celeste_engine::stages`) its
split - the interpreter, the block's conversions in and out, the identity.
perf cannot unwind the interpreter's recursion from `--call-graph dwarf` (64
KB of stack is a few frames): build with `RUSTFLAGS="-C target-cpu=native -C
force-frame-pointers=yes"` into another `CARGO_TARGET_DIR` and `perf record
-e cycles:u --call-graph fp --user-callchains` (`perf_event_paranoid` 2).

## The fixtures

`tools/fixtures.sh ensure|build|pin|verify|list NAME...` (`all`, `big`).
The trees live under `/var/tmp/celeste-fixtures/FORMATS` (FORMATS as the
binary states them, `rewrite --version`; one directory per
file-format set, `tools/fixtures.sh root`; `CELESTE_FIXTURES` overrides), so
checkouts on different formats never rebuild each other's fixtures; they are
never committed.

- Each is built by a pinned command and checked against its pinned
  fingerprint (`gates/fixtures/NAME.ckhash`: `ckhash --edges --hulls`
  through its last frame).
- `ensure` rebuilds a fixture whose spec or file formats changed, and says
  so: `STALE ... REBUILDING`.
- One built from other sources is only reported. A fixture is an INPUT,
  pinned by its fingerprint.
- Transfer ids are final at each slice's gather (`XferTable::merge`: a
  function of the frame), so a frame check's edge bytes are a function of
  the search.
- Level -1 fixtures hold their table, as every filtered tree does
  (`NAME/l1-table.bin`, its fingerprint in the record): a frame check uses
  it, whatever binary.
- Fixtures are shared by every checkout and READ-ONLY (`ensure` makes them
  so): a step that writes into one fails. Scratch is the run's own:
  `bench frame`'s `/var/tmp/celeste-bench-frame-PID` (removed after), and
  check.sh's `CHECK_DIR`, by default per checkout
  (`/var/tmp/celeste-check-NAME-HASH`), so concurrent runs never share it.
- A fixture's frames are the tree's: SEARCH STEPS (two a game frame under
  `--split-frame`, as r60s's "to step 71"; `settings::Clock`, plans/
  architecture.md "The split frame"), as the flags named so count them
  (`forward --steps`, the tree commands' `--steps`/`--step`); `search
  --frames` and `--level-minus-one`'s H count frames.

| fixture | what | build |
|---|---|---|
| r10, f10 | room (1,0) 200m `r0sx` to f56, 16.16 and float; frame 55 -> 56 | 4 s each |
| r62h | room (6,2) 100% `r0sxf`, level -1 at h94, to f51; frame 50 -> 51 | 20-40 s |
| r42n, f42n | room (4,2) 2100m `r0sxn` to f61 (r42n under level -1 at h71; level -1 is 16.16's alone); frame 60 -> 61 | 15-25 s |
| r42x, f42x | room (4,2) `r0sx` (objects exact) to f56: the reference checks' object room | 14-18 s |
| r10arc, f10arc | `search --level r0sx --frames 56 --win-at 40,64`: the backward's tree | 4-5 s |
| r60s | room (6,0) 700m `r0sxf` (ten exact platforms keyed by the first), split frame, to step 71 | 18-40 s |
| r62h57 (big) | room (6,2) 100% to f57, the reference frame | 57 s |

## Re-pinning

Re-pin only on evidence that the sets did not move: every per-frame count,
marked count, first win and optimum identical. Or give the reason they did.
Say which in the commit.

- `tools/fixtures.sh pin NAME...`: a fixture's own frames;
- `./check.sh t1 --pin`, `t2 --pin`, `big --pin`, `real --pin`: frame lines, gate
  lines (the room (1,0) oracles and their float and dual twins too), the UI
  digests: every comparison of a tier goes through check.sh's `same`, so
  `--pin` re-pins exactly what the tier compares. The one exception is t2's
  `forward60`, which compares with the r60s fixture's pin (`fixtures.sh
  pin r60s` writes it);
- `./check.sh perf --pin`: the instruction budget; `perf --pin-baseline`:
  its frozen baseline, only to start a new period.
- `./check.sh kernels --pin`: the kernels' digests.

`git diff gates/` shows what moved. A file-format change rebuilds every
fixture (`ensure` does it) and moves every hash pin: `pin all`, `pin big`,
then the tiers' `--pin`.

## Gaps

- **The n level against the reference.** `check ref` and `check arcs` at
  `r0sxn` fork the widened objects into thousands of paths a row. t1
  checks the object room at `r0sx`, and the n kernels end to end
  (search42) and by `check keys`.
- **Every edit to the tracer or below builds its kernels once** (the kernel
  cache, `compiled::cache`: a set is keyed on the tracer's crate and those
  below it, so such an edit's first check traces every set (0.5-3 s; room (3,0)
  ~10) and compiles the kernels whose IR it moved; a hit loads in 0.1-2 s).
- **A frame check meets no new transfer** (`ForwardState::at` loads the
  whole table). The numbering of a frame's new transfers is checked by
  the full forwards (t2, `fixtures`).
