# Architecture (2026-10-16)

The system as it is: what the search does, the invariants every change must
keep, and where it is open. Elsewhere: the level flags in
plans/abstractions.md, the cost-to-go filter in plans/level-minus-one.md,
the float arithmetic in plans/float.md, results in plans/results.md,
abandoned approaches in plans/lessons.md, the checks in plans/devloop.md.
What the 2026-10-16 refactor left open: "Open issues" below.

## The search in one paragraph

`rewrite search` runs, per level of `--level` (coarsest first):

1. **The forward**: abstract states in columnar blocks, stepped by
   AVX-512 kernels assembled at startup from the traced Lua. Each state
   carries a HULL of the sub-pixel remainders it has been reached with.
   Every edge is recorded with what the frame did to the remainder (its
   TRANSFER). Optionally filtered by level -1 (frames to the exit) and by
   the previous level's reached nodes (the objects ladder).
2. **The backward**: per node and frame the exact set of remainders that
   still win by the horizon (W), one push over the recorded in-edges. Its
   optimum is exact in the remainder and a LOWER BOUND on the game's: no
   win refutes the horizon.
3. **The concrete search** (last level only): the reference engine, every
   input, every `rnd` leaf, pruned only by W. Its first win is the
   optimum and the witness.

Every widening a level makes is refuted by something exact: the remainder
by the arcs, everything else by the concrete search (CLAUDE.md, "Never
widen a field without something EXACT that refutes it").

## Code layout

A cargo workspace. The dependency order is load-bearing.

```
crates/celeste-core     numbers (Pico8Num 16.16, LuaF64: `Arithmetic`),       deps: -
                        cart data, the room's tiles (`room::Room`), builtins
crates/celeste-names    FROZEN name tables (GLOBAL_NAMES order = canonical      deps: -
                        cell order; append only)
crates/celeste-engine   Rt2 blocks, exact keys, the widening table          deps: core, names
crates/celeste-tracer   the tracer, from the Lua to a kernel set's recipes   deps: core, names,
                        (all a kernel is a function of: the cache's key)       engine
  trace/                ast (the Lua parsed once, every name resolved), interp
                        (which runs it), state, heap, domain (Symbolic) and
                        refdomain (RefDomain), frame (one frame traced), split (the
                        split pass), widen, error, walk (the lattice walk),
                        shapes, lower, block (blocks <-> the heap), cart
  transpile/            graph IR, eval (the one abstract evaluation), garith,
                        lowering, gates (a kernel's error, outside its code),
                        share (which kernels are one function), asm (the LLVM
                        IR emitter and its doubles, call-outs, jit)
  recipe, settings      what a kernel's build leaves; the run's settings (flags);
                        par, game_runner
celeste-rust (src/)
  frame.rs              the forward (ForwardState: start, resume, extend),
                        trees (grow_tree), wins
  prune.rs              the forward's pruning, one interface (`Prune`):
                        the filters (level -1's TreeL1, the ladder's
                        MarkFilter), the cuts (exit, out of the room, a
                        lost berry, the orb's deadline), `Prunes`
  storage/              the player-position cells (cells), the visited set,
                        the wave, the region phase, the frame/hull/edge
                        files (one container: file; their varints and
                        keys: codec), decode, bench
  search/               driver (the search's levels, each level's arc
                        phase), backward (W, the optimum), reach (inside W;
                        exact), concrete (the concrete search; dual: over
                        pairs), known, arcs (the sets; both circles),
                        hull, rem (the decode, the transfer records),
                        tree (a finished tree opened), result, ui_export,
                        inspect, level_minus_one
                        (the cost-to-go table, its one builder)
  engines/              the reference engine (`reference`: the interpreter
                        over RefDomain as a frame step); the tracer's tests
                        that run an engine (oracle, probe)
  compiled/             FrameEngine, the kernel registry, emission, the
                        kernel cache
  check/                the tools outside the core, which names none of
                        them (`conventions`): differential (the checks'
                        one harness and verdict), arcs (the transfers
                        against the reference), replay (the tree from its
                        recorded graph), keys (the keys against the
                        boundary, through `frame::RowCheck`), gate (the arc
                        gate's fingerprints, the arc phase rerun), explain
                        (a kernel's decline, rebuilt)
  settings.rs           the tree's record of its run, a binary's startup
  starts.rs             the feasible loading-jank J's and their classes
  metrics.rs, concrete.rs
  bin/rewrite/          the search and its commands (main), the checks of a
                        tree (check), benches (bench), diagnostics (diag),
                        one concrete run (run), level -1 (l1: table,
                        check)
```

The traced program is `lua/builtin_level_3.lua` + `lua/builtin_level_4.lua`
+ `lua/celeste-minimal.lua` (`--split-frame`: its `_update` replaced by
`lua/split-frame.lua`'s, `trace::cart::split_frame`).
Count things there, not in the OCaml project's `celeste.lua`, which is the
reference for semantics only.

## The three interfaces

1. **The frame step** (`frame::FrameStep`): a range of input lanes of one
   block in; every output row out through the storage's `UnitSink`, keyed,
   with its cell (player position), widened for the level. Two impls: the
   compiled `compiled::FrameEngine` and the reference `engines::reference`
   (`ReferenceEngine`: the tracer's interpreter over `RefDomain`, one lane and
   one fork path at a time).
2. **The block** (`Rt2`): THE STATE, everywhere but inside the interpreter:
   columnar; key and cell exposed, fields opaque.
   A transient: the forward holds states as keys, a block exists only
   inside a wave's unit (decoded right before the kernels) and in readers.
   A slot of a state is named by its cell. The interpreter's heap
   (`trace::heap`: scopes, a call stack, half-built tables, the two sides of
   a fork) is the working memory of one frame: a trace and a reference step
   start from a block (`block::Base::load`) and end in one (`block::to_rt2`,
   which numbers the cells in the canonical order), through the one
   converter, so their rows key alike.
3. **The kernel set** (`compiled::asm_kernel::Registry`): one assembled
   kernel per (shape, region), built at startup (LLVM IR, `llc`, `as`,
   `ld`) and loaded with dlopen; the kernels of nearby regions are often one
   function ("Shared code", below). Nothing is checked in; what runs is what
   the tracer makes of this checkout's Lua. Nothing is built twice: the
   KERNEL CACHE (`compiled::cache`, `/var/tmp/celeste-kernels`) keeps
   - a function's CODE by its IR's text and the toolchain (`llc`'s version and
     flags, `as`, `ld`), so one IR is compiled once, whatever traced it;
   - a SET (its kernels' recipes and code) by what its trace is a function
     of: the tracer's crate and those below it (build.rs), the build profile,
     the toolchain and glibc, the arithmetic, and the walk's START
     (`trace::start::Start`: the program's code, the start state as a block,
     the room, the level, the region grid). The walk takes a `Start` and no
     settings, so the compiler holds that no other setting can change a
     kernel: any% and 100% share a set, and so do two loading frames that
     leave the room alike;
   - the exact level's WALK (`trace::lower::Walked`, plain data: its frames,
     bound) by its set's key: level -1 reads that walk, so of a room's `r0sx`
     kernels and its level -1 tables (one a category) the first traces it and
     the others load it.

   An edit to `src/` loads the set again; one to the tracer traces it and
   compiles the functions whose IR changed (the `[asm build]` line says HIT or
   MISS, and how many it compiled).

To the outer loop a state is opaque: `(shape, key, cell)`.

## The arithmetic: fixed or float

`--arith fixed` (PICO-8's 16.16, the default and the real game) or `--arith
float` (the TAS tools' Lua doubles: Celia's; `float-uct` for UCT's). It is a
compile-time trait (`celeste_core::arith::Arithmetic`; `Rem` for the remainder
model): the binary dispatches once, and a tree, kernel set and W of
different arithmetics cannot mix. Fixed monomorphizes to the same code and
bytes it had before. `rewrite dual` searches for a run valid in both.
Details: plans/float.md.

**The rule: match PICO-8 exactly, or raise** (Philippe, 2026-10-11). The
interpreter, the kernels and the reference engine compute what the console
computes or raise (in a kernel: decline the lane, a fatal coverage gap).
The game never leaves 16.16, so every overflow, wrap, saturation and `x/0`
is an error, for points and intervals alike. An interval is one type for
both arithmetics, `arith::Interval<N>`, its operations the number's checked
ones on its ends; `Pico8Num` has no `+ - * /` operators. The console's own
values stay pinned by the `lua/probe` overflow corpora.

## The tracer and the kernel model

**Two stages, collapsed into one interpreter.** Tracing turns one frame of
the Lua into OUTCOME graphs with guards (a branch that kills an object
changes the heap shape). The tracer is an interpreter that splits at an
undecidable branch (`state::split`) and merges with a `Sel` per differing
slot (`state::merge`). So the graph depends on the level, and the lattice
walk re-traces per (shape, region, level).

**Lane-undecidability, not abstractness, forces a fork.** A lane is a set
of states computed on intervals; it forks where a condition differs across
the states one lane stands for. A numeric select straddles only if its
arms do; a boolean select exactly when its condition does. Prefer splitting
the UNKNOWN a predicate reads over the predicate (two predicates of one
unknown split apart admit combinations no value gives).

**One fork concept**: choose a node, partition its set, duplicate the
downstream cone per part, fold. Buttons, held trails and escaped atoms are
2-way forks every lane takes both ways. `split::split_undecided_selects`
runs after tracing: split a select driven by something lane-undecidable at
its most upstream place, refold, dedupe outcomes. `lower::specialize_frame` enumerates per outcome only
the forks in its own cone.

**Error is derived, never carried** (`trace::error`): `error(n) =
own_error(n) or OR(error(args))`, where it was evaluated:

| operator | own error |
|---|---|
| `Flr(x)` | the span covers more than one integer |
| `Sel(c, t, f)` | `c` lane-undecidable and not known |
| a fork (`Fork`, of the floors, the whole numbers or a double's rounds) | the lane spans more parts than enumerated (`ForkOk`) |
| an unrolled loop | its condition still holds after the bound |
| an operation that can leave the arithmetic's range (`GraphArith::range_error`: 16.16's `+ - * /`, neg, `abs`; the doubles' `+ - * / %`) | `NoWrap`: the exact result left the range (16.16's would wrap or saturate, a double's would not be finite); skipped where static ranges bound it, at most two compares when one operand is a literal |
| a widening | the slot's containment (`widen::SlotErrors`) |
| `Restrict(lo, hi)(x)` | the raw input outside `[lo, hi]`, charged to every outcome |
| `Pin(c)(x)` | the raw input not `c`, an error of the whole frame |

A Lua raise (arithmetic or an ordered comparison on a non-number) is its
own outcome (`Frame::raise`): every lane ends in exactly one outcome. It
fires only where a merge loses a correlation (a spring on a fall floor) and
is not reachable concretely.

**The kernel**: the compute graph with every fork resolved; per body its
row and a mask, `live`, the lanes it emits. Unknown `live` reads as live
(over-approximate). A lane live and in `error` on a body (unknown `error`
reads as error) is DECLINED: a FATAL `KERNEL COVERAGE GAP`. There is no
fallback to the interpreter.

**The error is logic outside the code** (`transpile::gates`). A decline ends
the run, so a kernel owes one mask: where ANY body is live and in error. The
and-or logic that says so (half of room (3,0)'s nodes, three quarters of
(6,1)'s) is a list of GATES; the kernel computes and stores their leaves (the
comparisons), and `AsmKernel::declined` runs the gates over a batch's masks,
32 slices at once, after the batch is emitted: a lane in error is emitted
before it is found, and the run ends either way.

**The lattice walk** (`trace::walk::room_constant_lattice`) walks (shape,
region) nodes from the start in parallel rounds, traced against the
round's lattice snapshot. A shape is its block's shape hash, the kernels'
key; its representative is a one-lane block (its own scalars blanked, every
other one a constant), which a trace starts from. A trace under a constant that drops later is
made again, so the ORDER of the rounds is most of the walk's cost, and none of
its result (`WalkState::frontier`). A region (`--region px,S`, default 16 px, S <= 7
because `move`'s loop is unrolled for `|amount| <= 8`) bounds the player's
whole-pixel x/y, remainder and speed, all checked per lane. A row outside
every region has no kernel and stops the run.

**Input assumptions are nodes on the raw input**, checked per lane
(`Symbolic::assumptions`): `Restrict(lo, hi)` passes the value through with
its range attached (the region's bounds, the no-player phase's hulls);
`Pin(c)` disconnects the input, every use reads the
constant (lattice constants; inputs read as a literal range so lanes merge:
the fly fruit's `spd.y`/`rem.y`). No input cell
carries a range; only a node does. The one assumption outside the family is
open (below).

**One abstract evaluation** (`transpile::eval`, 2026-10-27): per node what
is known of its value - an interval or nothing, three values for a boolean,
the tiles an `mget` may read - one rule per operator, read by every
decision and fold: the tracer's static ranges (a comparison they decide, an
overflow they rule out, a fork's arity), `Graph::fold` on literals, the
lowering's fold (`eval::fold`, on the rebuilt graph as it is built) and one
lane's evaluation (level -1, `explain`). A value covers what the CONSOLE
computes on every lane (16.16 wraps and saturates), so a decision holds
whatever the lane's errors; over the lanes a lane's own check (`FragOk`,
`NoWrap`, `Known` of a set) is unknown unless the hull decides it for every
lane. It replaced a piecewise range analysis, an interval evaluator with
four modes, the interval fold and a local BDD (plans/lessons.md: each
measured).

**The map folds by range**: the lowering's fold reads `mget` over interval
coordinates as the set of tiles in the rectangle, so a region with no
reachable spike tile folds the death test away. Exact: the map is
constant, the hull covers every lane's coordinate, and a lane outside a
restriction is in error by the restriction's own check.

**The kernels' code** (`transpile::asm`): the fused graph as LLVM IR
(`asm::llvm`: `<16 x i32>` lanes, the doubles' `<8 x double>` over two
halves; a three-valued boolean two `<N x i1>` planes, where it MUST hold and
where it MAY, so `and` and `or` are one operation a plane and a decided one is
one plane), built by `llc -O2` with a fixed
flag list (`jit::LLC_FLAGS`, each flag's reason there; no IR passes), its
text scanned for a fused multiply-add or an MXCSR write, then GNU `as` and
`ld -shared`. `/2^s` and `%2^m` are inline; the other divisions, `sin` and the
map's look-ups are CALL-OUTS, which clobber every vector register, so a kernel
makes them first, in rounds, their results in a buffer (`llvm::schedule`).
Value numbering, instruction scheduling, register allocation and the peephole
are `llc`'s. The hand-written backend it replaced: plans/lessons.md.

**Shared code** (`transpile::share`): the regions of one shape compute mostly
the same things (of the instructions of room (1,0)'s 102 kernels, 9% are
distinct), so a shape's kernels are grouped into FUNCTIONS: from the largest,
each joins the function it adds the least to, while that stays within 25% of
every kernel in it. A function computes the roots of all of them; a kernel's
lanes read its own.

**`llc` sees small functions** (`asm::llvm::parts`): its cost grows faster
than a function's size (the register allocator and the machine scheduler over
one block with hundreds of shared values live), so a body past 768 live
instructions is CUT into parts of ~512 called in order, a value one part
defines and a later one reads stored past the roots in the output buffer (in
whole functions it was a spill: half of `llc`'s time on room (3,0), for 5% more
instructions executed at the same speed),
and a body past 500k is REFUSED before `llc` runs (`OverBudget`: a finer
`--region` grid makes smaller kernels). The cut is bit-exact by
construction (the parts' instructions are the body's, read back from the
emitter's text) and checked: every `asm::tests` kernel also runs cut into
parts of one instruction. `[asm build]` names the slowest `llc`; `rewrite
bench kernels` measures a set's, function by function.

## Keys

A state's key is EXACT (`celeste_engine::exact`): per (shape, value cell)
an append-only dictionary of codes (a number and its point interval are one
code), each field's index in append-only bit runs of a 127-bit key that
never moves as dictionaries grow. A shape needing more bits is fatal. The
append step looks keys up read-only during a wave; a code they lack makes
the key PROVISIONAL until the frame's end appends the new codes sorted.
`check keys` compares every row's key with its boundary widening's
(`Rt2::widen_to`; `check::keys`, through the forward's one observer seam `frame::RowCheck`).

The key holds NO POSITION: the position object's x/y contribute only their
part past the cell's whole pixel (`Code::pos`). States sharing all but the
position share a key, which is what a storage entry is. A shape's hash is
its name, and its signature (`shape::sig`, interned process-wide: a
second one under a hash is FATAL) is stored and compared: every cell by kind, a field, function or builtin by its NAME, then the
globals PRESENT, so appending a name to a table moves nothing.
GLOBAL_NAMES' order is the cell numbering (the walk from the globals): a
reordering is a different search. The signature names a value cell, never
what it points at, nor a closure capture's target, yet a kernel is bound
to the cells of one representative of its shape: THE POINTER TOPOLOGY IS
THE SHAPE'S, a premise guarded twice, FATAL - a key field holding a
pointer holds exactly one code (`exact::check_pointer`), and every block
`block::to_rt2` makes under one hash has one signature and one topology,
process-wide. `shape::sig::kinds` is the signature's one reader. A shape's
key LAYOUT (`shape::Layout`, recorded as an `exact::ShapeRecord`) gives
every cell its `KeyRole` - structure, a keyed value, a position coordinate
(keyed by its fraction), a member of the joint field - and
`KeyRole::code` is the code rule's one site; the position object's, the
`room`'s and the first player's remainder's cells are `shape::Anchors`' one rule. A block of no rows is a TEMPLATE (`runtime2::Template`: its shape
and room, per cell its `ColRepr` - one value in every row, or per
row numbers, intervals, booleans, any values): a kernel outcome's rows and
their union, a reference row's, a stored shape's skeleton
(`layer::SkelRecord`, which decodes numbers by `ColRepr::decoded`).
The concrete search compares whole states, never keys.

**The joint field** (`shape::JOINT`): a key FIELD is one value cell, or
the JOINT field's several, whose codes are the whole TUPLES of its
members' codes - one dictionary, named (its bits, records and missing
codes) by its first member (`Layout::keyed`, `Layout::fields`). Its members
are the moving platforms' `x`, `last`, `spd.x` and `rem.x`: a platform is a
function of the updates it has had since the room loaded, so a room's
platforms take one tuple an update count (per class of update counts where
real play's loading frame updated some of them once more, plans/
correctness.md C15; anew after a restart), and their tuple's dictionary
grows by about one code a frame where field by field room (6,0)'s ten would
pass 127 key bits by step 17. The platforms' other cells hold one value
each: ordinary fields without bits. EXACT BY CONSTRUCTION: two tuples that
differ anywhere are two codes, so nothing about the platforms is a premise
(what if they were not a function of time: more codes, more bits, never a
wrong key). A NEW TUPLE is added as any new code is: the rows that hold it
get provisional keys in the wave (in room (6,0) the states whose
platforms have had the most updates, a dash's freeze never among them:
7.5% of step 116's edge bundles), and the frame's end appends the wave's
new tuples sorted. A
missing tuple is listed in a `MissKey` as its members' codes in slot order
under the field's cell, so a provisional key's content is as exact as any
other; `KeyAdditions` records a joint field's tuples flat under that cell
(`(shape, cell, n-th code, code)`). The content hash is the
layout's free (a tuple hashes as its members keyed alone would). At
emission the joint field is ONE READ (`emit::KeyRead::Joint`): each member
a slot or the outcome's constant; over a slice's lanes, those equal in
every per-row member are looked up once, by content (`FieldDict::find_row`),
a tuple the field lacks kept for the slice and copied into its lanes'
contents (`emit::Tuples`); an outcome whose members are all constant keys
it in its uniform part (`emit::PartKey`). Decode reads a member's code from its tuple
(`ShapeKeys::field_of`). It replaced key dependencies (leader and follower
cells, checked on every row: plans/lessons.md).

## The room's start

The search starts from `_init()` and `load_room(x, y)`. Real play enters a
room differently: the leaving player calls `next_room()` inside `_update`'s
`foreach`, and PICO-8's `all` resumes at the same index in the new list, so
the new room's objects from index J on get one update on the loading frame
(the "loading jank"). `--loading-jank J` runs that after `_init()`
(`trace::cart::loading_frame`; J counts the original cart's objects).
J depends on how the previous room was played: `rewrite room` computes
the feasible J's grouped by the exact start state they give, and the
category runner searches each class. The boot chain on a real PICO-8 is the
ground truth (`rewrite pico8 chain --boot`, `rewrite pico8 check-start`).

**Frame 0 is the start as the engine made it**, keyed by its own codes
(not its boundary view), and nothing looks it up by projection.

**The no-player phase is explored** (`trace::walk`: `explore_no_player`).
Before the player exists no input matters, so the walk traces the spawn
phase under the hulls its concrete states take. A death reloads the room,
so the walk explores every respawn entry it reaches, and the start, at the
level's own widenings, into the same hulls. No merge selects on the state's
own unknown inputs (`merge_refused_on`). Fatal: a spawn field held unknown,
a phase without a player after 240 frames, an explored state or a frame of
the start's concrete chain that does not trace. The chain alone may end
early, bounding nothing (a `[walk]` line says so): on a start holding an
`rnd` draw (an unseeded balloon's `offset`) or a frame forking into several
outcomes (the level's unpinned widened fields).

## The forward: hulls and storage

**The hull forward.** Each state keeps a REMAINDER HULL (`search::hull`,
per axis one arc of the circle, 8 B): the remainders it has been reached
with, over-approximated. The start's hull is its exact point. A push along
an edge maps the hull's points inside the transfer's guard by its action;
pushes into one target accumulate order-free (`HullAcc`: two charts per
axis, cut at 0 and 1/2, merged by min/max). The frontier of frame t is
every state whose hull GREW at t: NEW states run the kernels (the only
expansion a state ever gets; its edges are recorded at its layer + 1);
GROWN ones re-push their grown hull along their recorded edges
(`wave::run_repush`, only where the image grows), read by TARGET: a re-push
unit is whole segments of the edge file of the state's layer + 1, their
records looked up by source (the file's source index names the target
regions to read).
Level -1 acts at every push. A full hull is not stored and grows no more:
no edge into one is re-pushed (four fifths of room (3,0)'s are).

Sound by induction: a concrete path at state p with remainder r at frame t
finds p in the tree with layer <= t and r in its hull, and its successor
along the recorded edge holds r's image. The hull only decides which states
the tree holds, how early, and which are expanded; the arcs (exact over the
recorded edges) and the concrete search refute what it over-admits. With
every hull widened to the whole circle (`hull::WIDEN`, test-only) it is the
old remainder-free forward. A tree is NEVER raised: a push level -1 dropped
leaves a hull smaller and a state later or unreached, so a tree's frames
depend on its horizon throughout.

**A state is `(shape, key, cell)`** (`storage::Sk`: region, key, cell in
region). No state has a number, in memory or on disk.

**One state set** (`storage::set`): per storage region (8 x 8 cells,
`storage::cells::SIDE`, nested in a kernel region; `NO_CELL` one more region
per shape) a table of ENTRIES, an exact key and a u64 cell mask, sorted by
key. Two forms: PLAIN (arrays: the frontier, a frame read back, the next
layer) and PACKED (zstd blocks of ~1024 entries with each state's layer and
hull: the visited set, ~3 B a state). The visited set is read-only during a
wave.

**The wave** (`storage::wave::run_wave`), one pipeline a frame:
- the frontier is cut into UNITS of whole entries of one shape (~1024
  lanes) and SLICES (256k lanes). A unit is DECODED right before the
  kernels (`decode::decode_rows`); the CUTS (`Prunes::not_expanded`: an
  exit, a row out of the room under a win rectangle, a lost berry, the
  orb's deadline) are decided there;
- a kernel slice's emissions: level -1's rows (and the ladder's, per
  batch) dropped, the others keyed, MERGED over the slice's bodies (a lane
  reaches a state by several) into BUNDLES (source key, transfer, offset,
  target key -> target cells), kept by the target's ROUTE (shape, region
  slot);
- a unit ends as per-route CHUNKS, each route's bundles ORed together, with
  their pushes. Re-push units make
  pushes only;
- a finished slice is GATHERED: the transfers first met in it get their
  final ids (by content, after every earlier slice's: a function of the
  frame); its chunks become REGION JOBS (`route::run_route`): the pushes
  merged into the route's touched states, the bundles encoded into a zstd
  segment of the frame's edge file (one with a provisional target key
  waits for the frame's end). The region phase overlaps the kernels.

**The frame's end**: provisional keys made final, new shapes numbered,
each route SEALED against the visited set (new, grown, or nothing), the
ladder's filter applied, everything merged into the visited set
(`absorb`). Then the FRAME FILE (`frames/f{F}.bin`, one a frame: per
region the new entries' keys, masks and win masks; the frame's FRONTIER -
the new states' hulls, the grown states with their layers and hulls; the
shapes' skeletons), the edge file, and last the record's trust marker
(`done`). The frame
file is read back and compared with the forward's state (fatal on a
difference). The DECODE GUARD checks a shape's first emitted row per
worker and wave against its decode.

**The pruning** (`prune`): every row the forward drops or leaves
unexpanded is one `Prune`'s: a name, a horizon, and its verdict per row of
the level's. FILTERS drop a row
where it is made, at every step but the start: level -1 (at emission and
re-push), the objects ladder (at emission and the frame's end). CUTS keep
a row and never expand it. `Prunes` holds a forward's, the wave reading
each in its concrete form (level -1 per lane, the ladder per batch, the
cuts once a unit); the known-route check iterates `Prunes::each`, the list
the cuts are applied from, so it sees every prune the forward applies and
names the one that drops a route. Prunes are the forward's alone: the
backward, the reach and the concrete search are exact or exhaustive
inside W.

**Resume** rebuilds the visited set from the frame files, replays their
frontiers, and takes the last one as the frontier. A search resumes by
rerunning the same command. The result is a function of the frame, not of
scheduling: every file is byte-identical at any thread count and over a
resume.

**The tree's record** (`storage::record`, `<level>/tree.txt`, one
`key value` line each, rewritten whole and atomically): the settings that
change the tree, the level included (a run under others is refused; the
kernels' region grid is none of them: a tree is the same under every
grid); `level_minus_one` (the
filter: `off` or H, S and the table's fingerprint; a tree serves horizons
up to H and is never raised past it; the TABLE itself is `l1-table.bin`
beside it, which every reader and extension of the tree uses, whatever
binary); `orb_cut` (`off`, or in the orb room the horizon H the tree was
started for: a row whose big chest is still closed too late for H is not
expanded, so the tree is never raised past H either); `filtered_for` (a
ladder level's marks, horizon and filter);
`done` (the one trust marker: the frame and the transfer table's trusted
length). Beside it, `forward.tsv` (per-frame stats).

## The recorded graph

An edge recorded at frame f leaves a state of layer f - 1. It may enter a
state first reached later, or never (its push was empty or dropped).

- **Edge files** (`storage::edges`, `edges/f{F}.bin`): segments by TARGET
  region; a block holds bundles `(source shape and key, transfer, offset,
  target key) -> mask` over the target region's 64 cells: sorted
  dictionaries of target and source keys, then the records by source, each
  a group (mask, offset, transfer) and a target (`storage::bundle`). Made
  for the forward, which writes it once and reads it every frame a source
  grows; 0.28 B an edge (room (6,2) 100%, f57).
- **Transfers**: one table per tree, `edges/xfer.bin`.
- **The source index**: per target region the source regions its edges
  leave (the edge file's header), inverted for the out-edge lookups: the
  re-pushes (by target, "The forward" above) and `reach`.
- **`EdgeStore`**: segments by (frame, region), the target regions a
  source region reaches, states' out-edges.

## Arcs: the rotation graph

Per axis one frame does `rem += ox + 1/2; amount = flr(rem); rem -= 1/2 +
amount`, then steps `|amount| + 1` pixels (a blocked step sets `rem = 0`).
Mod 1 that is a ROTATION by `ox`, cut at one point. So for a remainder-free
node and an input, the circle splits into two pieces; in each the frame
does one discrete thing and TRANSLATES the remainder (the piece is one
floor's: its image never wraps), or maps it to a constant on a collision.
The transfer is captured where the tracer forks `__split_by_flr` on the
player's own `rem` and decoded by ONE rule for both arithmetics
(`rem::decode`, in their own operations, every comparison by value):
guard = the piece, action = the translation or `Const(fin)`; identity on
an axis without a split. One model for both arithmetics
(`arcs::Transfer`): a guard and a MONOTONE action (16.16's translation,
the doubles' `Mono(ox, k)`) or a constant; the tree's table stores 16.16's
as the rotation it is mod 1 (`Rem::encode`; read back, it is checked not to
wrap). A second player split on an axis in one path is refused (and cannot
happen: `move` is the only splitter). A platform carry blocked by a wall
sets `rem.x = 0` before the move: a split of one point, decoded as a
constant. A body without transfer roots is refused at the kernel build.

`search::arcs::Region` is a set of the torus in canonical form (y slabs
of x segments); `pull` is the preimage under an edge. "Intersect, then
act" distributes over unions, so the union over all paths is exact.

## The search

`rewrite search --frames H [--ceiling] [--level SPEC[,SPEC...]]`; per level:

1. **The forward** to H into `<dir>/level{i:02}` (resumed, or reused when
   it reaches H). Won rows are stored and not expanded.
   - **Level -1** (`--level-minus-one H`, plans/level-minus-one.md): a
     push into a cell that cannot win by H is dropped.
   - **A finer level is filtered** (`prune::MarkFilter`): a state at frame
     t is kept only if its projection onto the previous level is REACHED
     there with a deadline >= t. REACHED (`reach::inside_w`): the start's
     remainder pushed forward inside W, `R_{t+1}(m) = U push_e(R_t(p)) ∩
     W_{t+1}(m)`. A concrete winner is in R at every frame by induction. A
     set past 32 segments is replaced by W_t (a superset). This is the
     OBJECTS LADDER, the only ladder.
2. **The backward** (`backward::backward`): `W_t(n)` only grows as t falls
   (more time never hurts), so `W_t(p) = W_{t+1}(p) ∪ U pull_e(W_{t+1}(m))`
   over the edges whose target CHANGED at t + 1. Frame by frame, the
   changed nodes' in-edges are read from their target regions' blocks, from
   the region's first frame with edges (a hull tree's edge may enter a
   state first reached later), in bounded rounds, and pulled into their
   sources in parallel. No graph is loaded and no node is marked first: a
   node no winning set reaches is never touched. W is kept as varints in a
   scratch file beside the tree over an arena of distinct sets mapped from
   disk. `backward::optimum` reads the optimum off the start's sets: a lower
   bound, and no win refutes H.
3. **The concrete search** (`concrete::concrete_search`, last level only):
   from the room's start, every input (one per class of the buttons the
   frame reads), every `rnd` leaf; a successor is admitted only if its
   projection is a node whose W holds its exact remainder; each exact
   state held once. First a depth-first try for a win AT the bound (200k
   steps at most), then breadth-first inside W: the first layer with a win
   is the optimum, its path the witness (`<dir>/witness_frame_F.txt`).
   With `--ceiling` a refutation or no witness is an error. Its cost is
   the number of concrete states inside W.

The outcome goes to `<dir>/result.json` (levels, bounds, verdict, witness
and its path), and the final level's MARKS RECORD to `<dir>/support.marks.bin`
(W's support) and `arc.marks.bin` (the nodes reached inside W from the
start): what `export-ui` draws, always written (a rerun of the backward over a
big tree costs what the search's arc phase did).

**When to use the ladder.** One level where the bound is tight; the
objects ladder (`--level r0sxn,r0sx`) where the level-0 bound is well
below the reference. Room (7,0) at `r0sxn` alone: bound 80 against 84,
the concrete region 6.5x larger per frame of slack (~300M steps to 84);
with the ladder, the filtered `r0sx` forward 6.9 s, bound 84, the
witness in 292 steps. Count up from the level-0 bound on a kept tree
rather than setting the horizon at the reference: reach marks and level -1
both shrink with H.

**Win conditions**: the room exit (including the wrap from a row's last
room); the summit's flag rect; the orb room's exit WITH the orb (or bare
in the gemskip categories); in 100% and gemskip 100%, the exit with the
berry; `--win-at`, a synthetic win for experiments. Rooms past (5,2) start
with two dashes (one in the gemskip categories). The category is
`--category` in the tasdatabase's names (`settings::Category`): nodiag,
gemskipnodiag and onlydiag make the forbidden dash arm raise, so it is no
move, exactly.

**The split frame** (`--split-frame`, rooms (6,0), (6,1)): `_update` as two
steps around the player's move; kernels shrink ~10-20x with the same
EXACT reach at frame boundaries (the hull trees can differ: the mid-frame
merges choose other arcs, plans/correctness.md C3). UNITS (`settings::Clock`, where every
conversion is): STEPS are the internal unit, since a mid-frame state is a
node of its own (the backward pulls W through it). The tree and its
files, the edges, W, the marks, level -1's recorded H (`2C` for a horizon
of C frames) and the flags named so (`forward --steps`, the tree
commands' `--steps`/`--step`) count steps. The search's `--frames`,
`--level-minus-one`'s H, its bounds, witnesses and `result.json` count FRAMES;
the concrete search steps whole frames and looks states up at frame
boundaries. The ladder filters
at frame boundaries only (mid-frame rows do not key as the coarser tree's:
room (6,1) wrongly refuted 93 until `5ccf712`).

**The dual search** (`rewrite dual`): each arithmetic's levels to one
horizon, then a concrete search over pairs of states, each half inside its
own W, for the shortest run valid in both (plans/float.md).

## Checks

The check ladder is `./check.sh t0 t1 t2 big` (plans/devloop.md). The
verification surface behind it. Every check is a TOOL (`src/check/`,
`rewrite check ...`, `gate`, `explain`): it
reads trees and records or rebuilds through the core's entry points, and the
core names none (`conventions`); the core keeps only its guards (fatal,
always on) and the seams a tool asks for: `--phases`' timers and the
forward's row observer (`frame::RowCheck`, `check keys`).

- **The pinned room (1,0) gates** (`gates/`): each frame's states, edges
  (with their transfers) and hulls f0-f44 (`ckhash --edges --hulls`), the
  arc search at a synthetic win (W's support and fingerprint per frame,
  optimum 33, the witness: `rewrite gate --search-dir`, the arc phase rerun
  over the finished search), their float twins and the dual gate.
- **The known-route check** (`search::known`): `search --prefer FILE` and
  `rewrite check known` step a known solution through the reference engine
  and FAIL at the first pruning step that drops it, naming it: every prune
  of the forward (`Prunes::each`: level -1, the ladder's filter, the cuts),
  the hull forward's claim (`check known`), the node's W at the exact
  remainder, the reach marks. Pruning errors produce a wrong optimum or a
  false tie, never a fake improvement, so nothing else notices them.
  Under `--ceiling` (H is a known solution's) a `--prefer` route that does
  not exit by H is an error: without it the check would have nothing to
  check and pass.
- **Kernels against the reference**: `check ref` (row by row),
  `check keys` (keys against the boundary), `check widen` (the widening
  table's two sides agree), `check arcs` (every edge has a transfer;
  sampled transfers probed with the reference inside and outside their
  guards). `kernel lanes: missed 0` in every log.
- **The float oracle** (`engines::oracle`): the float reference engine
  against UniversalClassicTas's and Celia's state after every update, bit
  for bit (`gates/uct`, `gates/celia`: database files and our submitted
  routes only).

## Open issues

- **Absent-as-zero** fields (a fall floor's or spring's missing `delay`):
  exact modulo raises, guarded syntactically (`ast::refuse_absent`);
  the clean form, a nil-or-number column, would re-pin everything.
- **`check reference` at `n` under the split frame** is refused: the
  block side's near floors are not the kernels' mid-frame ones
  (`Hook::NearFloor`), and the reference cannot read a mid-frame floor's
  unknown `collideable` (a block's unknown boolean reads as a placeholder:
  `RefDomain::read_known_else_both` refuses it). At `f` it agrees since C5
  (the reference reads its rows through the kernels' input side,
  `widen::read_inputs`, and stores them widened at the level), but costly
  past room (6,0)'s spawn (20 GB by step 50).
- **`check arcs` at object levels** forks every straddling comparison on a
  widened phase (balloons, springs): room (7,0) `r0sxn` exceeds its path
  cap. A different probe (concrete members of the row) is needed.
- **The transfer capture costs the forward** (five roots per axis per body
  where the transfer depends only on the fork configuration and `ox`).
- **W's fragmentation** decides the backward's cost (small so far: median
  1-6 segments a node).
- **The UI** (`ui/`) still models the deleted precision ladder (horizons,
  kernel re-run iterations); parked by Philippe.
- **Level -1**: a table in doubles is refused; see plans/level-minus-one.md.

**Left by the 2026-10-16 refactor** (its working doc was
plans/refactor.md: `git show c4dd3241:plans/refactor.md`).

- Open candidates:
  - The cart patches are written twice, for the tracer (`trace::cart`) and
    for PICO-8 (`tools::pico8`); their two semantic differences are named
    (`tools::pico8::FENCED`: C4, C11) until plans/correctness.md decides them.
  - The engine crate knows the game (`Rt2::player_objects`, `shape::JOINT`,
    the widening table).
  - The tracer beyond its audit: one trace for every level (today each
    level re-traces), the split pass replaced. These change behaviour.
  - `--category onlydiag` has no run yet (kept by Philippe).
- Dropped, with the reason:
  - `widen::within`'s branch facts in every static range (the audit's
    T12): a select's `x op k` condition would change `range_of` wherever
    it is read (comparison folding, `bounded`, fork arity), so the kernels
    and owed checks would move by construction, not byte-identically
    (`eval::within` applies them to its own question alone).
  - `RefDomain` sharing `transpile::eval`'s rules (T10): they agree
    case by case, and that agreement is a check - with one shared rule a
    wrong `Graph::compare` decision would pass both the lowering and the
    oracle `check ref` runs the kernels against; ~30 lines.
  - T8's classifier helper (deeper stack frames for ~15 lines); T21's
    typed lowering errors (`name_cells` reparses `Cell(n)` out of an error
    string; messages only).
  - Thread pools left hand-rolled (not `par::Pool`): the wave's pipeline (a
    scheduler: per-worker sinks, region jobs), the out and edge file
    writers, the backward's budgeted read round, the big-stack builder
    threads (a panic becomes a recorded refusal), the memory sampler,
    level -1's `observe` pool and condvar queue.
