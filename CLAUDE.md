# Claude Code Guidelines

## What this project is

An abstract interpreter for PICO-8 Celeste, used to search for provably
optimal per-room TASes. It traces the cart's Lua into a graph IR, emits
that as LLVM IR and builds it into branch-free AVX-512 kernels at startup, and searches in three
steps (`rewrite search`; plans/architecture.md "The search"):

1. a FORWARD over abstract states (the room's objects optionally widened),
   each with a HULL of the sub-pixel remainders it is reached with,
   recording every edge WITH what the frame did to the remainder (its
   transfer);
2. a BACKWARD over those edges: per node the exact set of remainders that
   still win by the horizon. Its optimum is exact in the remainder and a
   lower bound on the game's (no win refutes the horizon);
3. the CONCRETE SEARCH: exhaustive over concrete states (reference engine,
   every input, every `rnd` leaf), pruned only by those sets. Its first win
   is the optimum and the witness.

Where a level's bound is loose, `--level r0sxn,r0sx` runs the OBJECTS
LADDER: the finer level's forward filtered by the coarser one's reached
nodes. The arithmetic is a setting: PICO-8's 16.16 (`--arith fixed`, the
real game) or the TAS tools' doubles (`--arith float`; `rewrite dual` for
runs valid in both). No type parameter defaults to an arithmetic: code that
holds numbers names `Fixed` or `Float` (a conventions test).

Every any% room has a confirmed optimum, and the categories nodiag, 100%
and gemskip are mostly done (plans/results.md).

State of the code (2026-10-16, after the refactor that shortened and
simplified it): 60.6k lines of Rust (38.1k code, 9.8k tests, 9.1k
comments, 3.5k blank), down from 64.8k (42.1k code) at `fa251711`; what it
left open is in plans/architecture.md "Open issues".

## Read these before doing anything substantial

- `plans/architecture.md` - the system as it is: interfaces, the tracer and
  kernel model, keys, the hull forward and its storage, the recorded edges,
  the search, the checks, open issues.
- `plans/abstractions.md` - every level flag (`f n o`; the remainder and the
  buttons' memory - held buttons, the jump buffer - are widened at every
  level; moving platforms are always exact): what it widens, why it is sound, what refutes
  it (the widening table).
- `plans/float.md` - the float arithmetic and the dual search.
- `plans/level-minus-one.md` - the cost-to-go filter.
- `plans/devloop.md` - the check ladder (`./check.sh`), the fixtures, the
  pins, the benchmarks, and "The estimate": the total runtime and peak
  memory of searching every any% and 100% room, from sampled frames.
- `plans/results.md` - every room's optimum, how it was proven, its
  witness; how to run a room.
- `plans/lessons.md` - abandoned approaches and the measurement that killed
  each. Check it before proposing something that sounds familiar.
- `BENCHMARK_DATA.md` - the reference numbers for today's code (the pinned
  frames, whole searches), each dated with its commit.

The original OCaml implementation (`~/src/github.com/tehwalris/celeste_ocaml`)
is the reference for interpreter semantics. Its `celeste.lua` is the
ORIGINAL cart; the traced program is `lua/builtin_level_3.lua` +
`lua/builtin_level_4.lua` + `lua/celeste-minimal.lua` - count things in the
latter.

## Ground rules

- This is a complex project. Take your time; no shortcuts under time
  pressure. Aim for the best end state, not the nearest one.
- Don't create parallel or simpler implementations that bypass existing
  infrastructure.
- **Correctness beats cleverness.** A transformation we cannot check is
  worse than none. If you cannot verify something, add a runtime guard.
- **Never widen a field without something EXACT that refutes it.** Every
  widening is an over-approximation: sound for REFUTING a horizon, never
  for confirming one. The remainder's widening is undone by the arcs
  (exact transfers); every other one by the concrete search, which is a
  proof only because it is EXHAUSTIVE and prunes by nothing but the arcs'
  exact winning sets. A widening the concrete search also sees (a memo
  keyed on a widened key, `522de36`) is refuted by nothing. The cost of an
  abstraction is the abstraction PLUS what refutes it. (Exceptions:
  plans/abstractions.md - exact canonicalizations, and `rnd`, a stated
  best-case caveat.)
- **Match PICO-8 exactly, or raise.** For overflow, division by zero and
  the like, the interpreter, the kernels and the reference engine compute
  exactly what PICO-8 computes or raise (a kernel declines the lane).
  Computing something else is never acceptable.
- **Believe a result after a witness, not before.** Replay the witness on a
  real PICO-8, in real play (below). The project's own earlier "proven" 94
  for room (0,0) was a frame too long.
- **Never deopt to the interpreter silently.** A lane the kernels cannot
  take is FATAL (`KERNEL COVERAGE GAP`); fix the gap. Likewise a ceiling
  REFUTED (or without a witness) and a known route PRUNED are bugs, never
  results.
- **Measure before and after.** A performance claim needs numbers from a
  run: instruction counts first, wall times only on a quiet machine. The
  yardstick for the whole is the estimate (`./check.sh estimate`): quote
  its TOTAL, THE SEARCH'S PEAK, KERNEL EXECUTION SHARE and THE SAMPLES'
  FRAMES lines, before and after.
- **No dead code.** The build is warning-free; keep it that way.
- **Diagnostics are not tests.** A `#[test]` that only prints asserts
  nothing. Write a `rewrite` subcommand, or assert the finding.
- **Make misuse loud, keep knobs few.** Settings are command-line flags,
  never environment variables: a binary refuses any `CELESTE_*` variable.
  They are parsed once into `settings::Settings` and PASSED (no globals);
  a tree's settings and its level are one value, `settings::Run`, that the
  tree, its engines and its arc phase are checked against. A tree records the settings that change it (`<level>/tree.txt`) and
  refuses a run under others; a run's flags never default to the record. A command that
  only READS a finished tree takes its settings from the record and refuses
  them as flags. A new tree setting is a field of `Settings` (its flag) and
  a row of `Settings::rows` (its record line), and bumps
  `settings::VERSION`. Add a knob only when necessary.
- **No Python.** Every tool is a `rewrite` subcommand, the external ones
  included (PICO-8, UCT, Celia, the tasdatabase: `src/tools/`). The only
  other code is the Lua that runs inside PICO-8 or LOVE, and the thin
  shell wrappers (safe-run.sh, one-cargo.sh, check.sh, tools/fixtures.sh).
- **Never commit generated JSON** (a 28 MB `cfg_analysis.json` once
  dominated the history), nor `ui/dist`, `ui/node_modules` or exported UI
  data. **Never commit an unsubmitted or teased route** (witness, golden
  or upload): those live outside the repo.
- `crates/celeste-names/src/gen.rs` is FROZEN, not generated, and
  APPEND-ONLY. A shape's identity is the names it holds
  (`shape::sig::write`: fields, functions and builtins by name, the
  globals present; interned process-wide, a second structure under one hash
  is FATAL), so appending a name moves no hash; but `GLOBAL_NAMES`' order is
  the canonical cell order (the walk from the globals), so a reordering or
  an insertion is a different search. Its `GLOBAL_NAMES` include
  `cart::NATIVE`'s unimplemented builtins (`__widen_rem`, `__new_vector`,
  `__split_at`): every block carries them, so removing one changes every
  shape hash.
- `plans/abstractions.md`'s widening table is generated and test-checked
  (`CELESTE_REGENERATE=1` on `the_abstractions_doc_lists_the_table`).

## Branches

`develop` is the main line. Work happens on short-lived feature branches
off it, merged back after the check ladder. `interpreter-abandoned-2026-01-11`
is reading material only.

## Running safely

Use `./safe-run.sh` for EVERYTHING that builds or runs - cargo, nextest,
the binaries, benches, the search - including commands issued by
subagents and by scripts (the `rewrite` binary and one-cargo.sh refuse to
run without a memory cap: `settings::refuse_uncapped`). It runs the
command in a systemd scope with a
memory cap (default 60G, `--memory 85G` to raise it for one run), so a
blowup kills the process, not the machine (2026-08-24: 120 GB outside the
wrapper took the whole session down).

- Exit code 137 means OOM. `safe-run.sh` refuses a `--memory` above
  MemAvailable less 10 GB (MemAvailable counts /tmp, a tmpfs) and lowers
  its default to fit. Caps that together exceed the machine took it down on
  2026-10-11: serialize big runs.
- **One cargo at a time: `./one-cargo.sh cargo ...`** (an flock on the
  build directory: a second build waits and says so).
- **Timed runs own the machine: `flock /var/tmp/celeste-heavy.lock ...`**
  around anything multi-core (builds, check tiers, searches, the
  estimate, benchmarks) whenever another session or agent may be timing
  something. A wall time measured beside another multi-core job is not a
  measurement.
- The estimate's truth (`/var/tmp/celeste-truth`: every room's search, as the
  nightly last ran it) and its fixtures
  (`/var/tmp/celeste-fixtures/estimate`) are machine-local and never
  committed. Our witnesses live in `~/celeste-private`, never in the repo.
- Background anything over ~30 s and wait with a Monitor until-loop; do
  not poll.
- Trees go on DISK (`/var/tmp/celeste-checkpoints`, the default
  `--search-dir` and `--tree`), never under /tmp. A big room's trees are tens of
  GB: check `df` first.
- Reading memory: the `[fwd]` line's `rss` is the ANONYMOUS resident set;
  `file` is mapped files (reclaimable); `peak` is `VmHWM`, both together.
- `rewrite` sets mimalloc's purge delay to 100 ms at its start, whatever
  `MIMALLOC_PURGE_DELAY` says (why: `compiled::set_purge_delay`).
- A search RESUMES from its checkpoint directory: rerun the same command;
  delete the directory for a fresh run.

## Checking a change

`./check.sh TIER...` (e.g. `./check.sh t0 t1 t2 big`). What each tier runs and pins, the fixtures, the
instruction budget and re-pinning: plans/devloop.md. The contract is the
black-box pins (the fixture frames, the room (1,0) gates, the objects
ladder, float and dual, the reference-engine checks, the instruction
budget): a change keeps them byte-identical, or re-pins them on evidence.

| tier | when | wall |
|---|---|---|
| inner loop | while editing: `cargo nextest run <filter>` (debug; `-p celeste-tracer` for the tracer's own tests), and one frame by content: `./check.sh --content t1:frame-r62h` (plans/devloop.md "The build") | ~2.5 s; 2.6-12 s after a storage edit, ~40 s after a tracer edit |
| `t0` | before every commit: the unit tests | ~3 s (+ the test build) |
| `t1` | after any change to the forward, kernels, tracer or storage: single frames, fixed and float | ~35 s |
| `t2` | before handing a change over: end to end, and the slow tests | ~55 s |
| `big` | the reference and platform frames | ~40 s |
| `real` | what a change does to whole searches: nine rooms to their real exits | ~3 min |
| `perf` | milestones and pre-merge: the instruction budget of the RELEASE build (0.5% over a pin, or 1% over the frozen baseline, fails) | ~4 min after an edit (the release build ~3.5 min, the frames 33 s) |
| `estimate` | what a change does to total runtime and peak memory over every any%/100% room (release `rewrite estimate run`) | ~30 s warm; a commit's first run builds its samples' kernels, ~3.5 min |
| `estimate-check` | the estimate's samples by content against `gates/estimate/` (outside every timer) | ~4 min |
| `all` | before a merge: every tier, the local goldens, every fixture rebuilt, the pre-merge tests, `estimate-check`, `kernels` (not `estimate`: a timing) | ~18 min after an edit |

- **Run tests with NEXTEST, never bare `cargo test`** (tests mutate
  process-global state; under cargo test the suite once took 70-85 minutes
  on one core).
- **Never use `--release` for tests or tools** (`lto = "fat"`: ~100 s
  relink after any edit). Tests and diagnostics use the `quick` profile,
  which has the debug assertions and overflow checks a release build leaves
  out; `--release` is for the gate and benchmarks. Never make
  `[profile.release]` cheaper: it silently reprices every recorded result.
- **Every `#[ignore]` names the tier that runs it** (`slow, ` t2;
  `pre-merge, ` `all`; `local, ` `./check.sh local`): t0's "N skipped" are
  those, not a pass.
- **Re-pin only on evidence that the SETS did not move**, and say so in the
  commit.
- `kernel lanes: missed 0` in every log.
- **Concurrent checks are safe**: the fixtures are shared and READ-ONLY (a
  write into one fails), each run's scratch its own (`CHECK_DIR` per checkout).

## Verifying a result: REAL PLAY, not the IL load

A per-room TAS is valid only if it works in a full-game chain. Real play
enters a room through a transition: its objects from the leaving player's
index J get one extra update on the loading frame (plans/architecture.md
"The room's start"). UniversalClassicTas loads a room alone and misses
this; Celia models it. Searches run with `--loading-jank J` (the category
runner sets it and searches the other feasible J's too).

```bash
# Under ./safe-run.sh --memory 8G -- (PICO-8 and LOVE run inside the cap):
rewrite validate uploads [--cat CAT] FILE.tas...    # IL, UCT, Celia, chain, BOOT chain -> VALID/INVALID
rewrite validate celia [--dashes 1] [--fixp] LEVEL FILE.tas   # Celia headless (gemskip: one dash; 16.16); `uct` likewise
rewrite pico8 chain FILE --room X,Y --category C --boot     # real PICO-8 from 100m with the database's files
rewrite pico8 chain FILE --room X,Y --category C --modes    # IL / jank / chain entry states diffed field by field
rewrite pico8 check-start --room X,Y --category C           # the search's start vs the boot chain
rewrite room --room X,Y [--category C] --balloon-seeds 0    # every J and its start class
rewrite category JOBS.json OUTDIR                           # the category runner (`tools::category`)
rewrite golden uct|celia CAT all                            # the float oracle's goldens
```

The boot chain is the verdict; a passing UCT run is not. Our result is the
PICO-8 optimum: never lengthen a run to satisfy UCT; look for a
same-length variant valid in both.

## Code layout

A cargo workspace; the dependency order is load-bearing: `celeste-core`
(numbers, the arithmetic trait, cart, the room's tiles `room::Room`) and
`celeste-names` (frozen tables) <- `celeste-engine` (`Rt2` blocks and
`Template`s, exact keys, the shape `shape`: interned structure, signature,
`Anchors`, key `Layout`; the widening table) <- `celeste-tracer` (everything
a kernel is a function of: `trace/` the tracer, `transpile/` graph IR, its
one abstract evaluation (`eval`) and the kernels' LLVM IR emitter, the run's
`settings`, a kernel's `recipe`) <- `celeste-rust` (`src/frame.rs` the
forward, `src/prune.rs` its pruning (filters and cuts, one `Prune`
interface), `src/storage/`, `src/search/` the backward, the concrete search
and level -1, `src/engines/` the reference engine, `src/compiled/` the
kernel registry, the `rewrite` binary in `src/bin/rewrite/`).
The checks and diagnostics are TOOLS, not core: `src/check/` (the
differential harness, check arcs, check replay, check reference, check keys through the one
observer seam `frame::RowCheck`, the gate's fingerprints,
explain), `src/estimate/` (the estimate: the truth, the samples, the
report), `src/site/` (the new UI's data) and `src/ui_export.rs` (the old
UI's); the core names none of them (a conventions test).
Details: plans/architecture.md.

There is NO checked-in kernel artifact: the registry retraces the start
room's shapes at startup, specializes them for the level, emits them as
LLVM IR and builds them with `llc -O2` (exactly `transpile::asm::jit::LLC_FLAGS`;
no opt passes), `as` and `ld -shared`, loaded with dlopen. What runs is what the tracer makes of this
checkout's Lua. The kernel cache (`compiled::cache`, `/var/tmp/celeste-kernels`; files hash-checked) builds
nothing twice: a function's CODE (the kernels of regions nearly alike are one: `transpile::share`) is kept by its IR and the
toolchain (llc's version and flags, as, ld), whatever traced it, and a SET (at the exact
level also its walk, which level -1 reads) by what its
trace is a function of: the kernel sources (`crates/`, `lua/`, `cart/` and the
manifests; `./check.sh all` keys on every source file), the profile, and the walk's start
(`trace::start`: the program, the start state, the level, the region grid - no other
setting, so 100% loads any%'s set). The `[asm build]` line says HIT or MISS,
and how many functions it compiled.

## The commands

One binary documents itself: `rewrite --help` (the search, every
diagnostic, `run`: one concrete run), `rewrite <command> --help` (`rewrite
check --help`: the checks of a tree; `rewrite bench --help`; `rewrite l1
--help`: the level -1 table and its check). The settings flags
(`--room`, the category, `--level-minus-one`, `--threads` (which also sizes
the startup walk and the kernel build; default one per physical core), ...)
are shared
by every command; a command that
reads a finished tree (`--tree DIR`, or a search's `--search-dir`)
takes them from the tree's records instead and refuses them. UNITS are in
the flag names: `--frames` counts game frames (the search's horizon,
`--level-minus-one`'s H), `--steps`/`--step` a tree's search steps (two a
frame under `--split-frame`: `settings::Clock`). The most common:

```bash
# THE SEARCH to --frames H; --ceiling: H is a known solution's (a
# refutation or no witness is an error). Witness: DIR/witness_frame_F.txt;
# outcome: DIR/result.json.
./safe-run.sh -- ./target/release/rewrite search --room 1,0 --frames 99 --ceiling --search-dir DIR
# An object room with the objects ladder, level -1 and the known route checked.
./safe-run.sh -- ./target/release/rewrite search --room 7,0 --level r0sxn,r0sx \
    --level-minus-one 84 --frames 84 --ceiling --search-dir DIR --prefer tas/FILE.txt
# In the float tools' doubles (Celia's start and seeds by default).
./safe-run.sh -- ./target/release/rewrite search --arith float --room 7,0 ...
# THE DUAL SEARCH: the shortest file valid in both arithmetics (plans/float.md).
./safe-run.sh --memory 40G -- ./target/release/rewrite dual --room 0,3 --category gemskip100 \
    --loading-jank 1 --level r0sxn,r0sx --frames 150 --search-dir DIR
# A known solution against every pruning step of a finished search (every
# prune of the forward, `Prunes::each`, and the arc phase's checks; a failure
# names the prune and the step; settings, levels and horizon from its records).
./safe-run.sh -- ./target/quick/rewrite check known --search-dir DIR --inputs tas/FILE.txt
# One forward at one level; then its fingerprint (a command that reads a
# tree takes its settings from the tree's records: no --room, --level, ...).
./safe-run.sh -- ./target/release/rewrite forward --steps 44 --room 1,0 --tree DIR
./safe-run.sh -- ./target/quick/rewrite ckhash --tree DIR --steps 44
# The arc gate's `[gate]` fingerprints of a finished search (the search
# prints none); the kernels' keys against the boundary, row by row, for one
# step; a declined lane's kernel rebuilt and explained.
./safe-run.sh -- ./target/quick/rewrite gate --search-dir DIR
./safe-run.sh -- ./target/quick/rewrite check keys --tree DIR --step F
./safe-run.sh -- ./target/quick/rewrite explain --tree DIR --step F --state S
# THE ESTIMATE: total runtime and peak memory over every room, last night's
# searches scaled by sampled frames (--startup: the kernel builds too, ~3
# min more); its correctness pass.
flock /var/tmp/celeste-heavy.lock ./safe-run.sh --memory 40G -- ./target/release/rewrite estimate run
./safe-run.sh --memory 40G -- ./target/quick/rewrite estimate check [--pin]
# On a real PICO-8, headless (--original: the game as released, celeste_ocaml's celeste.lua).
./safe-run.sh -- ./target/quick/rewrite pico8 replay --room 1,0 --inputs tas/room_1_0_exit_frame_99.txt
```

### The UI (`ui/`)

`ui/v2/` is the new one, for the public later: every room's run replayed from
a real PICO-8's draw calls, what its search tried (the possibility sheets),
and sampled optimal runs (`rewrite site routes`: each verified on PICO-8). Its
data (`rewrite site replay|heat|routes`, the category runner after every job)
holds private runs and the
game's sprites: `/var/tmp/celeste-ui/staging`, never the repo. What of it is
public is what `rewrite site publish` lets through, nothing else (ui/README.md).

`ui/src/` is the old one, kept until Philippe has seen the new: a phone-first web view of one finished `search` or `dual` (its `result.json`
and the marks record every search writes, the float half's for a dual:
`rewrite export-ui --search-dir DIR --out OUT`, each tree in its recorded
arithmetic); building and serving: `ui/README.md` and
UI-HOSTING.md. Served under `/celeste/` on port 3011 only, never uncapped
(`systemd-run --user --scope -p MemoryMax=2G`); nothing generated is
committed.

## Installing packages

Feel free to install pacman packages when needed (e.g. `perf`). The kernels
need LLVM's `llc` at runtime (`pacman -S llvm`; measured with 23.1.4) and
binutils' `as` and `ld`; gcc builds no kernel.
