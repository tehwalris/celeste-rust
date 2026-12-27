# Lessons: what was tried, and the measurement that killed it

One entry per abandoned approach. Read before proposing something that
sounds like one of these. The full write-ups are in git history.

## Program transformation and kernels

- **The January CFG optimizer** (branch `interpreter-abandoned-2026-01-11`,
  ~11k lines: mem2reg, inlining, heap elimination, DCE). Mostly never wired
  in; some passes produced CFGs the interpreter cannot run; validation did
  not check dominance. A crate-wide `allow(dead_code)` of that era hid a
  whole dead dataflow framework: hence the warning-free rule.
- **Rewrite rules and generated kernel crates** (38k lines of rules, then
  ~923k generated lines, deleted 2026-08-29, `d027f7e`): rustc + LLVM took
  minutes; the AVX-512 assembler builds kernels at startup in milliseconds.
- **The old sweep search** (torn out 2026-08-31): its "proven" room (0,0)
  94 was a frame too long. Believe a result after a witness on PICO-8.
- **Local rewrites of room (6,0)'s kernels** (2026-09-26, five failures in a
  day): `ok` carried as state outlived its values (one body's cone 1,974 ->
  96,540 nodes). Deriving error from the operators took room (3,0) 6.24M
  -> 3.25M fused nodes. Abstractness as the fork trigger minted 50-90 extra
  forks a frame.
- **The eager point split** (2026-09-20): every outcome's `live` read every
  comparison, 2^70 bodies an outcome in room (6,0). Forks after the frame.
- **Platform worlds as a compile-time fork**: 2.3M bodies, 35 GB of
  kernels, a coverage gap at f36. POINTS in the split pass instead.
- **One case enumerator for the split pass and the lowering's forks**
  (audit K1, measured 2026-10-20, not built): stored selects as both-ways
  forks enumerated per outcome by `specialize_frame`. Per walk (templates,
  splits, outcomes out, sum of 2^atoms split a template): r10 767/0/767,
  r62h 3,374/0/3,238, r42n 480/204/574 (826), f42n 656/306/797 (1,175),
  platforms r60s 8,495/50,127/18,162 (2.7e11, up to 34 atoms a template).
  Idle without near floors or platforms; with them the split pass's
  ADAPTIVE order (refold after each split, `Points` per world) is what keeps
  34 atoms at 18k outcomes, which no per-outcome product of forks can.
- **Guarded regions in the fused kernels** (2026-09-14, reverted): 1.5x,
  not the promised 5-8x (a lane takes ~4-5 of 16 configurations). Kernels
  stay branch-free; the static split frame bought 10-20x in size instead.
- **Keys hashed inside the kernels**: every body hashed every lane though a
  lane takes ~22 of 13,812 bodies (0.12 IPC). Keys per emitted row: the
  bench frame ~80 s -> ~33 s. Later (2026-10-12) in-kernel key packing was
  re-measured as not worth it: the key reads are ~1.4 worker-s of a frame.
- **Diagnostics as `#[test] #[ignore]`**: five zero-assertion tests that
  only printed; nothing failed when their answer changed. Diagnostics are
  `rewrite` subcommands.
- **The hand-written AVX-512 backend** (`transpile/asm/codegen.rs` and
  `codegen/float.rs`, 3,020 lines: SSA over vregs with a GVN memo, a
  pressure-aware list scheduler, a linear scan, call saves, a text
  peephole; deleted 2026-10-27, branch `llvm-backend`), replaced by LLVM
  IR built by `llc -O2` + `as` + `ld` (`asm::llvm`, 1,520 lines). The A/B
  (release, the perf tier's frames, 16 threads, back to back; every tree
  byte-identical): kernel instructions -24 / -16 / -9% and kernel time -17
  / -18 / -32% on r62h f50 / r62h57 f56 / f42n f60, the frames -0.05 /
  -0.05 / -1.51%; static instructions -46% (r10's set
  873k -> 470k, r60s's 3.21M -> 1.71M). The price is the build: `llc` is linear at ~45-50 us a fused node (to ~40k nodes: below)
  against codegen's 1-2 us and gcc's ~13 ms a kernel, so a cold set took
  3.6-5x the CPU (r10 2.1 -> 10.3, r62h 5.7 -> 28.5, r60s 14.8 -> 53.5
  CPU-s), +0.6-1.5 s of wall at 16 workers, where the trace dominates.
  Measured on the way: SelectionDAG's own CSE and combiner make `opt
  -passes=early-cse` redundant (output within 1%, +13% cost);
  `instcombine` saves 9% of the instructions for 5x `opt`'s cost; `-O1` and
  `-O3` emit what `-O2` does; `-O0`, `-regalloc=fast` and `-regalloc=basic`
  cost 15-26% more instructions and twice the spills; `-combiner-disabled
  -enable-misched=false -pre-RA-sched=list-burr` cut `llc`'s time 35-42% at
  the same kernel speed with the ladder green, but `-combiner-disabled` is
  a debugging flag: kept off, for robustness. The gcc driver was 13.6 of
  the old r60s build's 15.6 CPU-s; `as` + `ld -shared` do its work in 4.8.
  (The generated kernel crates' minutes were rustc's whole pipeline over
  ~923k lines; `llc` alone takes 0.03-0.25 s a kernel.) The two entries
  below are the hand-written backend's.
- **A register allocator for spills**: spills are 21.6% of the kernels'
  instructions but the kernels are ~2% of a frame (~0.4% of the wave).
- **Kernel regions of 8 px** (2026-10-10): -20% instructions a slice, no
  measurable wave difference, 3.2x the kernels and +1.4-5.6 s at startup.
  Kernels stay at 16 px.
- **Bounding `llc` by flags or IR shape** (2026-11-28, room (3,0) any%
  `r0sxfn`, whose 16 px set holds kernels of 126k-931k fused nodes; one
  `llc` ran past 50 minutes). What did NOT bound it, measured on its
  kernels: `-O0` (a 55k-node kernel 10.3 -> 6.5 s, still 120 us a node:
  instruction selection's combiner walks the mask logic's known bits);
  `-regalloc=basic` (23x slower); `-enable-misched=false`,
  `-pre-RA-sched=source|list-burr|list-ilp`, `-combiner-store-merging=false`
  (the same or up to 40% slower); basic blocks of 2k-20k instructions
  (21 -> 18 s on a 200k prefix: the cost is the function's live set, not one DAG's size);
  emitting depth-first instead of depth-major (the live set is the shared
  conditions thousands of bodies read: mean 772 against 806 live values);
  boolean planes as `i16` integers (2.9x `llc`'s instructions, the k-ops
  mostly kept); dropping the 15-59% dead lines alone (2%; the text
  identical). What did: cutting the body into FUNCTIONS (`llvm::parts`),
  the values crossing a cut through memory, each import loaded at its
  first use (loaded at a part's top, they were spilled again: +15-25%
  `llc`, +12% code): the 126k-node kernel 283 -> 111 G instructions of
  `llc` (45 -> ~10 s), the 189k one 559 -> 31 s; and a budget, since no
  cut makes a 931k-node kernel cheap (~3 min of `llc`).
- **Cheaper `llc`, what did not work** (2026-12-07, branch `llc-time`; what
  did: BENCHMARK_DATA.md "The kernels' build").
  - *IR that needs no legalizing*: two of SelectionDAG's four combiner passes
    (15% of `llc`) run only where legalizing types or vector operations changed
    something. Compares with `<` turned around, boolean selects as and-or,
    shifts and the 16.16 product as x86 intrinsics, compare literals loaded from
    memory: the combiner makes new such forms itself (`x > 0 ? 0 : y` becomes
    an inverted compare), and one is enough. Not a game to play with LLVM.
  - *Minimizing the error's and-or logic*: factoring it took 7-13% off its
    nodes, absorption (`x and (x or y)`, proved through four levels) 20%. It is
    not compiled at all now (`transpile::gates`).
  - *Many kernels an `llc` process*: its start-up is 6 ms, 4% of the build,
    and code is cached a function at a time.
  - *A shape's constants read after the split pass* (the walk reads them
    before): the IR of six sets byte for byte the same.
  - *One constant for another*: 25-55% of the kernels of a set differ in
    literals alone, so literals as inputs would make them one; sharing
    (`transpile::share`) finds most of it without.
- **The local BDD** (`bdd::simplify_local`, 888 lines, deleted
  2026-10-27): a ROBDD per boolean node over its bounded cone, between the
  lowering's two interval folds. Off, with the folds kept (audit N4,
  2026-10-22, and again on 2a639ea7): trees, frame lines, bodies and
  coverage unchanged; the kernels' dynamic instructions of r10 / r42n /
  r62h / r60s -0.0 / +0.1 / +2.4 / +1.1% (2026-10-22: +0.2 / +0.0 / +3.0 /
  +3.9%) - the kernels are ~2-3% of a frame. Its one catch the tracer makes
  (a branch re-merged with no other guard, `c or not c`) is `Graph::fold`'s
  complement rule now.
- **Seven ways of reasoning about the graph** (merged 2026-10-27 into one
  abstract evaluation, `transpile::eval`): the tracer's piecewise static
  ranges (`GraphArith::pieces_of`, unions of up to 64 intervals), a second
  interval evaluator with four modes (`Graph::eval`), the interval fold,
  the lowering's per-configuration fold, the literal folds. Measured on
  2a639ea7 (`bench frame --metrics`, r10 / r42n / r62h / r60s, f10 / f42n
  for the trees): pieces as one hull, `abs` "defined" only in the fold, a
  cell's static range the whole range, the per-configuration fold off
  (`decided_roots`), the absorption of the split pass off: trees and
  kernels identical, every metric 0.0%.
- **Deleting the list scheduler or the text peephole** (audit N4,
  2026-10-22, each the identity in a local build; trees, frame lines and
  kernel coverage unchanged in every case; dynamic kernel instructions of
  the pinned frames r10 / r42n / r62h / r60s):
  - the list scheduler (`reschedule`; `schedule`'s batched order kept):
    +5.1 / +5.2 / +11.4 / -15.1%, spill slots x2-2.7 but at `p`. It stays,
    and r60s says a pressure-aware order could still gain 15% there.
  - the text peephole (`drop_redundant_reloads`): +7.9 / +5.9 / +7.1 /
    +4.9%, constants +31-52%, reloads +11-32%. It stays as a pass over the
    text: in the emitter every emission site would have to invalidate what
    a register holds, and one that forgot would drop a needed reload.
- **The walk led to the objects** (2026-12-07, not kept): what makes a walk
  trace a node again is the player meeting an object (a floor's `state`, a
  spring's `delay` no constant any more), so new nodes were traced nearest
  the objects not met yet first. Beside following a dropped constant up at
  once (`WalkState::frontier`): (3,0) `r0sx` 2,090 -> 1,706 traces, (2,0)
  385 -> 381, (3,0) `r0sxfn` 1,035 -> 1,069, (5,3) `r0sx` 740 -> 791, for 25
  lines.
- **The interpreter on the block's cells** (2026-12-07, branch `one-state`:
  one representation of a state, an audit's -1,000 to -1,500 lines; not
  done). What the interpreter's heap is made of - scopes, the call stack,
  forks sharing what they have not written, the two sides' objects paired at
  a merge - a frame's boundary has none of, and on cells it would all still
  be needed, with every slot boxed; the converters would keep about half (the
  boundary's form is another: a closure's scope is its owner, names are
  dropped, arrays are dense). Done instead: a block is the state everywhere
  outside one frame's interpretation.
- **A fresh probe arena per configuration in `decided_roots`** (audit,
  2026-10-22): the kernel build's user instructions moved +0.00% (r10),
  +0.01% (r62h) and +0.19% (r60s). The build is the TRACER's (r62h profile:
  `Heap::shape_and_order` 11%, allocation ~12%, `state::merge_inner`,
  `String`/`BTreeMap` clones); specialization is ~5%. The kernel cache
  (`compiled::cache`) takes the build out of repeated processes instead:
  a hit is 3-11 G instructions against 151 G (r10), 676 G (r62h) and
  4,338 G (r60s).

## The frame and storage

- **The two-phase frame** (emit by source, own by destination, batches):
  superseded the same evening by the waves frame (room (1,0) f0-f70 peak
  9.45 -> 4.08 GB). glibc held ~23 GB more than mimalloc at f90: mimalloc
  is the allocator since.
- **The door, queues and inverted runs** (2026-09-13 .. 10-10): room (6,2)
  100% h94 search 312 s, peak 27.2 GB; storage v2 212 s, 8.9 GB.
- **Source-side edge blocks with lids, claims and the translation**
  (2026-10-10/11): 3.15 B an edge, room (1,0) h99's tree 28 GB. Bundles in
  their target regions: 0.113 B an edge, 2.4 GB. Dropped on the way: a
  route-level bundle table (DRAM-bound, region phase 31-39 worker-s
  against 5), FxHash 1.x on packed keys (long probe chains), a barrier
  between slices, re-hashing every worker's transfer table each slice
  (quadratic), relative masks (6% larger on room (1,0)).
- **The edge blocks as a trie** (until 2026-12-07, format 6): sorted by mask,
  offset, transfer, source, target, the smallest of 48 orders, but the
  forward sorted every bundle to write it and a re-push met another source at
  every record. By source (format 8): 8-23% bigger, the re-push 217 -> 177
  instructions an emission of room (3,0). Dropped on the way: the records in
  the order emitted (+57-65% in three trees of four: a source's records must
  be in their groups' order), masks in the records (+51-86%), zstd at a
  negative level for the segments (1 instruction an emission, the frame's
  files +7-23%).
- **What the forward's overhead did NOT come from** (2026-12-06/07, room (3,0)
  unless said): the emission's keys ORed down a trie of their fields (the
  emission +14%: 256-byte copies); every dup-ref pair compared up front (the
  emission +8%; most are never asked); no dup refs, the slice's merge instead
  (3.8x the emissions, the frame's instructions +21%), nor with a slice's
  bodies of equal key slots, transfers and targets made one row first (+24%,
  the forward +5%, room (2,1) +8%: finding equal slots costs what it saves);
  more dup refs (a remaining duplicate costs ~51 instructions: under 4.5%);
  software prefetch of the touched tables (0); the visited set's blocks at a
  faster zstd (room (6,0): absorbing -19 to -45% of its instructions, at most
  -8% of its wall: memory-bound) or
  with their infos in a dictionary (-6%, 20% bigger); smaller slices in small
  frames (0); the kernels' pushes into full states skipped as the re-push's
  are (2.5% fewer instructions, no less wall: a lookup a target).
- **The visited set folded every few frames** (2026-12-07): a region's changes
  kept beside it and merged in once that pays. The same states; room (6,0)
  1-3% slower, (2,1) 3%, (3,0) 0.6%. A frame's changes are a tenth of the set
  but a quarter of the regions it rewrites: waiting saves a fifth of the
  packing at best, less than the second table costs.
- **A decoded copy of the edges a frame re-pushes** (2026-12-07, not built):
  2.8 GB on room (3,0) at f68, 16.2 GB at f88.
- **Coarser hulls** (2026-12-07: arcs rounded out to 2^10 .. 2^2 sectors, and
  none), to grow and re-push less: in five rooms the states multiply faster
  than the re-pushes fall, at every size (room (3,0) f0-f69: 19.1 s as they
  are; 19.4, 19.9, 20.9, 27.0 s at 2^10, 2^6, 2^4, 2^2; 48.5 s without).
  Tighter is bounded too: 5% of room (3,0)'s states at f50, 11% of (1,0)'s at
  f56 are ones no exact remainder reaches.
- **Unified per-region state sets** (storage-unify study, 2026-10-10):
  region-scoped blocks 4-9% bigger than per-unit ones (wider transfer
  ranks), no record saved by persistence, 37% of persistent translations
  used once. Not built.
- **State ids** (`StateId`, frame files with id columns, drop notes by id;
  gone 2026-10-12): a row is a function of its shape's skeleton, exact key
  and cell, so ids and stored rows were 36-69% of a tree. Keys only: room
  (1,0) tree 2.50 -> 0.57 GB, peak 3.7 -> 2.1 GB, the same speed.
- **Hashed keys** (a 128-bit hash of the fields, until 2026-10-10): two
  states with equal hashes would silently be one. Exact packed keys cost
  +6% of the reference frame's instructions at first; batched emission
  later cut the key work 2.4x.
- **The raise** (re-expanding level -1's dropped sources to extend a tree's
  horizon, 2026-10-08 .. 10-13): exact for the remainder-free forward, not
  for the hull forward (a dropped push changes every later hull). Trees are
  rebuilt for a larger horizon.
- **The whole-circle forward** (every state at every remainder, until
  2026-10-13): the hull forward expanded 0.6M states against 6.6M (room
  (4,2)) and 30.6M against 315M (room (6,2) 100%), 3.4x fewer
  instructions there; room (1,0), where hulls fill, is a wash.
- **Checkpoint layouts**: a file per cell-uniform block (~17k files a
  frame, inodes); zstd bincode layers (35 s a backward iteration decoding
  rows to keep a few hundred).
- **Every level's kernels prebuilt**: ~30 GB in room (3,0). One set is
  resident; fused graphs are dropped after assembly.
- **Grown states expanded again instead of re-pushed** (option B of the
  forward-overhead memo, 2026-11-29; kept unmerged on `fwd-one-pass` as
  "wave: grown states expanded again"): byte-identical (every pin, the
  estimate's count contract), and it deletes `run_repush`, `mark_filter`
  and the forward's own edge-file reads (+164 -462 lines). But every grown
  state runs the kernels and the whole emission again, and where hulls end
  wide the grown states are 1.4-1.7x the new ones ((1,0), (3,0), (6,2)):
  the estimate's forward 1709 -> 1935 s ((3,0) 216 -> 310 s, (1,2) 92 ->
  146, (1,0) 11.6 -> 11.8, (6,2) 17.0 -> 17.7; re-push -260 s and idle -64
  against emit +326, unit end +162, kernel +39, decode +32), instructions
  outside the kernel per EDGE +34% ((3,0) s68), +23% (r62h57 f56), +7%
  ((6,0) s115), and the kernels' share of the total 0.61 -> 1.13% with no
  progress. Re-pushing a recorded edge is cheaper than re-deriving it.
- **`MIMALLOC_PURGE_DELAY` 0 or 10 ms**: a unit takes ~12 ms, so freed pages
  went before the next unit reused them (3.0M faults on the reference
  frame at 0, 0.93M at 100 ms, for ~0.25 GB of peak). `rewrite` sets
  100 (`compiled::set_purge_delay`).

## The backward

- **The kernel re-run backward** (gone 2026-10-05): the recorded graph took
  room (0,0) from 2:32 h to 23:50; an incremental version saved 15 s of 524.
- **The remainder-free BFS and the loaded rotation graph** (2026-10-04 ..
  10-11): marks were a loose superset of W's support (29% of a big tree's
  states), its CSR 12 B an edge, OOM-killed at ~104 GB. One push over the
  in-edges read from the edge files: ~15 GB on the same tree.
- **The backward as a region worklist** (`26d976d`, removed `2e75fd9`):
  regions opened 2.9 times instead of 10.2, but it read MORE (41.2M
  in-edges against 39.3M): a region opened before its successors' values
  are final is read again.
- **Marking by W non-empty instead of reach** for the ladder's filter: room
  (3,2) nodiag h145 marked 38.0M nodes against 486k reached; the filtered
  forward 681 s against 16.7 s, the same answer.

## Abstractions

- **`p_jump`/`p_dash` widened with nothing exact behind it** (2026-08-06,
  08-16): a held trail admits a ground jump then a wall jump; the ladder
  could report a spurious optimum. The rule "never widen without something
  exact that refutes it" came from it. The buttons' widening (`h`, every
  level's since 2026-10-25) is refuted by the concrete search.
- **The cart without the jump buffer** (2022 - 2026-10-25, C7): "a
  buffered jump executes identically to an exactly-timed press" missed a
  buffered jump then a fresh one on consecutive updates (PICO-8, room
  (1,0) f42): every optimum held for a game a little smaller than the real
  one. A cart difference is a difference of the GAME unless proven
  otherwise. Its first cost fix, reading jump as released at the abstract
  levels, lost real states ((1,0) f24 24 -> 12: on the player's creation
  frame the buffer is concretely 0); the kept fix proves the duplicates
  identical when the kernel is built. A variant that compared slots per
  lane emitted no less and cost +15% instructions.
- **The count-up's memo keyed on the level's row key** (fixed `522de36`):
  two concrete states shared an entry, so "no concrete win within f" was no
  proof. A cache in front of an exact check must be keyed exactly.
- **Speed buckets** (2026-09-14..16): the census promised 4.5-19x; a lane
  holding a speed hull enumerates every speed's successors: room (1,0) f50
  1.11x fewer states, frames 30-36x slower.
- **The position rung** (`x2`/`y2`): halves its own forward, filters
  nothing (room (1,0) ladder 9:32 against 2:56). A coarse level only cuts
  near its own first win.
- **The time band** (8 px a frame up): a measurement, not a bound (a spring
  snap plus `spd.y = -3` is 11 px). Level -1 replaced it.
- **The fly fruit unknown above level 0**: room (3,0) f36 the exact fruit
  was SMALLER (71k against 80k states).
- **Floors fully unknown (`b`)**: room (7,0) step 80, 2.0M states against
  143k exact; `n` 5-6x smaller than `b`. `n`'s own blowup was a tracer bug
  (`7f6b96e`): look at the states before reasoning about the abstraction.
- **The timers level `t`**: 472k bodies (~16x `n`) and UNSOUND under the
  interval wrap (shaking floors never fell). Out of memory since the fix.
- **Exact speed at level 0 in spring rooms** (room (2,0)): OOM at 90 GB in
  f79, +18% a frame. Fixed by `h` + level -1.
- **Level -1 for every room** (reverted `4b31c1b`; on in every room since
  2026-12-06, the platforms' tuples enumerated): did not rescue room (6,0),
  whose every frame is new with exact platforms (d 31 against 46).
- **Coarser level 0 for platforms by buckets**: OOM building kernels past
  60 GB. Platforms needed `p` (until `p` itself went: below).
- **Platforms widened by `p`, decided per "platform world"** (2026-09-29 ..
  10-25): `x`/`last` the whole path, `rem.x` the whole remainder, and the
  split pass decided player-vs-platform per world from a table a NO-INPUT
  reference run made (`concrete::platform_worlds`). The table missed real
  positions (plans/correctness.md C13): it counted steps, not frames, under
  the split frame (room (6,0): 65 of 128 frames), and where the idle player
  dies ((2,1): f49, restart f64) it never saw the later positions; an empty
  (world, pixel) set dropped real successors, so (6,0)'s refutations were
  unproven. A table that must cover what the search meets but is made
  without the search is a second model nothing checks. Settled by
  measurement: exact platforms are affordable in every platform room (room
  (6,0)'s ten keyed by the first one's, `exact::Deps`; without that 127 key
  bits by step 17): (2,1) any% 6 min / 9.6 GB, (6,0) any% split 11 min /
  18.2 GB, (1,2) any% 8 min / 6.7 GB, every result kept (plans/results.md).
  So `p`, the worlds, `split::Points` and the reference engine's refusal
  went (2026-10-25).
- **Platforms keyed by a leader** (key dependencies, `exact::Deps`,
  `widening::CLOCKS` and `ClockLag`, 2026-10-25 .. 12-05): the first
  platform's `spd.x` and `rem.x` LED every other platform cell (in room
  (6,0) 562 cells a shape), each follower's code recorded per leader code
  and CHECKED on every row wherever a key was formed, a difference fatal.
  It rested on a premise - the followers a function of the leaders - that
  real play broke (C15: the loading frame splits the platforms into two
  update classes, a declaration per class from the settings), and it made
  room (6,0) slow: a new leader code's provisional content carried all 562
  follower codes (interned, compared, cloned at the frame's end, serially),
  decode rebuilt every follower of every key, the emission checked them.
  Replaced by the JOINT field (`shape::JOINT`: the platforms' `x`, `last`,
  `spd.x`, `rem.x` one field whose codes are whole tuples, exact by
  construction, no premise, no settings): any% (6,0) in real play,
  release, 16 threads, load 10-15, step 114 -> 115: 547 -> 330 G
  instructions (5,101 -> 3,081 an emission; the emission's own symbols
  ~1,520 -> ~570 an emission), 3.60 -> 2.15 s (decode 4.5 -> 1.6
  worker-s, emit 14.2 -> 5.8, the key finalization 467 -> 10 ms, the
  wins 274 -> 82 ms); the forward's frames 2-116 51.9 -> 24.9 s (its key
  finalization 11.1 -> 0.2 s); key bits 48 -> 42; every frame's states,
  edges and hulls identical (`ckhash --edges --hulls` f0-f116), the
  kernels' text identical. What a new tuple still costs: its rows'
  provisional keys (7.5% of step 116's edge bundles), their contents
  copied from the slice's read (`emit::Tuples`; reading them lane by lane
  was 7% of the step).
- **The rem rungs and the precision ladder** (deleted 2026-10-05): a move
  straddling a bucket edge emits a sliver row the boundary widens to the
  whole bucket, so marks grew 2-2.6x a rung; six ladders of room (3,3) ran
  out of memory. The arcs refuted 171 in 74 s. The objects axis came back
  the same day as the objects ladder: room (7,0)'s concrete region grew
  6.5x a frame of slack. An abstraction's cost is its refutation's too:
  measure on the room where the bound is loosest.
- **A seeded balloon phase kept exact at `n`**: it split on every undecided
  `spr == 22` (room (4,2): 531,441 states at f9 before the player).
- **Pins as `Restrict(c, c)`**: +0.15-1.25% dynamic instructions; pins
  stay their own kind.

## Level -1

- **The forks' table** (until 2026-12-05: 2,363 lines and a mode of the tracer:
  uncapped move forks, selects kept, configurations counted, a declared bound on
  the player's speed), from the lowered frames' bodies. The traced frames as they
  are, evaluated once a (shape, cell) (plans/level-minus-one.md), lose 0.01-0.99
  frames of it on average over 15 any% rooms (100%: -4.6 to +2.3, more where the
  berry's ranges are tighter) and keep 0.3-1.8% more states; every room's tables
  1,061 -> 186 s (`git show 12d621bc` has the study).

## The estimate

- **A cost model of the forward** (18 stages as curves of their counts, 2,525
  lines, until 2026-12-06): 4370.9 s for a night that took 3314, its profiles a
  week old (+32%); fed the night's own, +1.6%, rooms' forwards off by -29% to
  +79% (13% on average); the peak 28.3 GB against 40.3 either way. Last night's
  searches scaled by a few samples replaced it (plans/devloop.md "The
  estimate").

## The site

- **The in-depth view's layers, coded** (`src/site/layers.rs`, measured
  2026-12-27 on the staging data's 49 rooms, display-exact, KB of 1024; the
  gzipped counts were 16,837 KB, a LOCO-I median + temporal predictor with
  order-0 coding of the colour index 12,784). Shipped, 7,166 KB: the index as
  its rank among those a count can have (predicting the index and converting:
  F's values +2.3%), predicted by per-room least squares over 39 neighbours (a
  fixed LOCO-I + temporal predictor: +23%; 23 neighbours: +2.2%), the error in
  adaptive binary contexts, C from F by the interval its count is in (1,635 ->
  209 KB). Tried and not
  worth their code or decode time: blending four predictors by their recent
  errors (JPEG XL's weighted predictor) -1.3% of F; logistic mixing of five
  context models with an SSE stage -1.5%; the lit neighbours as features
  (-0.3%, twice the weights); C's count interval as A's bound (-2% of A); a
  "same as the frame before" flag (+1.9% on F, +0.8% on A); online NLMS
  on top of the fit (+3% and worse with a larger step: it chases noise);
  per-region fits (-3% of F before shipping 64 weight sets). The residual is
  near white (autocorrelations under 0.07 but t-2 and x-4's 0.12): a lit
  fresh pixel costs 4.0 bits of value and 0.2 of mask, close to what any model
  of the layers alone can get. Not shipped, for the owner: a bounded colour
  error on blue (both its layers, masks exact): +-1 6,418 -> 4,859 KB, +-2
  4,140, +-4 3,359; and the any% and 100% runs of a room share their first
  frames' fresh counts (38% of 100%'s lit pixels, ~1.3 MB), at the price of
  one room's view fetching the other's.
- **The runs, coded** (`src/site/code.rs`, measured 2026-12-27 on the staging
  data's 49 rooms, bytes of the coder's output). Our runs' draw calls: 1,020 KB
  of text, 97 KB brotli'd, 62 KB as varint edits brotli'd; shipped 32.7 KB,
  each frame as edits of the one before in adaptive binary contexts. The other
  runs (9,910, 1.04M frames; 11.7 MB of JSON, 230 KB brotli'd): only 33,026
  distinct (frame, player, scene, input) places and 49,154 ways between them;
  shipped 90.1 KB (scenes 9.6), the runs sorted, each the one before to where
  it parts, then by the ways earlier runs took from the two frames before and
  the one before. Each paid (what leaving it out costs): the parting point
  (+14%), the two-frame context (+4.6%), ranking the other places by where
  the player would be (+3.4%), the likeliest scene (+2%); in the draws, a new
  call's place from the player's (+3.5%). Tried and not worth their code:
  velocity prediction of moved calls (-1% in entropy, +14% brotli'd: the moves
  are noisy), "moved as the call before" (+0.5%), finer contexts for the
  hair's tufts (-0.3%), the input before the move as its context (-1.1%;
  coded first, the input of the move's own frame: +1.2%), a match model on
  the longest common history (+3%), three and four frames of context (-1%,
  -2.7%), two-rate probabilities (+0.5%). The coder's settling (`LIMIT`):
  its count-based rate beats fixed shifts by 2%, 30 its best within 0.2%. All
  rooms in one stream would save ~25% of the draws more (the probabilities
  learned once; measured with fixed shifts), at the price of loading every
  room's replay with the map.

## Measurements behind design rules

- **Where a decision is made is free; what is decided is not** (2a639ea7,
  each off alone, trees identical wherever the frame finished): the
  lowering's interval fold +21-340% kernel instructions; the tracer's range
  decisions: r42n out of memory at 16 GB, r60s's walk 36 s -> killed at 9
  min (traced nodes +8-44% where it finished); the overflow its ranges rule
  out +11-35% traced nodes (kernels identical); `Graph::fold`'s re-merge
  +105-230% traced nodes; the fruit level's literal folding: coverage gaps.
  `MayErr`'s case-split errors: traced nodes -3..-12% and error terms
  -43..-80% without it, kernels -1.3..+3.3% (kept: three-valued errors
  could decline lanes in rooms the fixtures do not hold).

- **Lane type as a register** (`ZN`): as `[Pico8Num; 16]` the kernel was
  61% scalar; changing only the lane type was 20x.
- **The global BDD analysis** (the local one deleted 2026-10-27, above) filled its 2^22-node cap at once; a small BDD
  per node over its bounded cone finds more at ~1/150 the time.
- **`State::ended` per path** (frame-global took a kernel 78k -> 3.3M
  configurations); own errors scoped to the path's decisions, not the guard
  (456k -> 1.41M nodes); a merge selects on the separating decision (one
  `freeze` was 37 nodes on the guard); error derivation in one bottom-up
  pass (per-outcome walks: 25 s -> 448 s a trace); `flr_ways` capped (13-way
  move forks); split pass largest-cone-first (otherwise 20k splits churn).
- **Near floors store the cart's invariant where overlapped**: storing the
  computed value made room (6,1) 3,638 outcomes and 344k bodies against 108
  and 5,454.
- **Widening only at the boundary** (the state-models study, 2026-10-27,
  branch `state-models-study` 1a2be422, `STUDY_NO_OUT_WIDEN`): the kernels
  storing every widened slot's UNWIDENED value, the boundary to widen the
  row, the walk still on the widened states. The unknown number cannot be
  a kernel value at all (the bind refuses "an unknown number reaches the
  kernel"), so it stayed the tracer's; `ranges` also left the unknown
  booleans and the near floors' hook to it. Per room (outcomes / bodies /
  per-row output fields / trace / peak):

  | room, level | today | unwidened but the unknown number | only ranges, bands, phases, dead constants |
  |---|---|---|---|
  | (1,0) `r0sx` | 325 / 14,941 / 5,489 / 1.1 s / 0.45 GB | 325 / 58,141 (3.9x) / 6,572 / 1.4 s | 325 / 14,941 / 6,170 / 1.2 s |
  | (5,3) `r0sxn` | 2,081 / 105,832 / 31,163 / 7.9 s / 1.8 GB | out of memory at 40 GB in the walk | 52,117 / 2,742,988 / 1,341,182 / 66 s; out of memory at 20 GB |
  | (7,0) `r0sxn` | 712 / 33,472 / 31,941 / 9.1 s / 1.1 GB | fatal: over 4096 outcomes splitting undecided selects | the same |
  | (2,1) `r0sxn` | 504 / 23,318 / 12,256 / 4.4 s / 0.85 GB | out of memory at 40 GB | 1,451 / 68,378 / 43,078 / 9.4 s / 1.3 GB |

  The split pass splits a select in an outcome's ROW, never in its error:
  the graph side's widening is what takes a spring's or balloon's phase,
  a held button and a floor's `state` out of the rows (the buttons alone
  are (1,0)'s 3.9x). It also charges no error to a widened slot's own
  arithmetic, which moved to a root becomes declines. The block side is
  load-bearing too: the ladder's filter projects every emitted batch
  column-wise, and through the heap a row costs ~110 us (from_block 52,
  to_block 40, canonicalize 20 us in (5,3)). So the widening table keeps
  its two evaluators, one in the graph, one over columns, with one
  declaration and one interpreter (`widening::widen_level`).
- **The overflow checks** (2026-10-11): +1.9-3.0% kernel instructions,
  outputs identical.
- **What multiplies in an object room** (`coarse-census --erase`, now `census --erase`): room
  (3,0) f47 the fly fruit 2.30x, the speed 2.29x; room (7,0) step 108
  floors 4.6x, speed 3.2x; room (2,0) f68 `p_jump` 1.98x, speed 26.6x.
- **`mget` outside the map** is 0 in PICO-8; the branch-free kernel reads
  every lane's second column (a player at x >= 119 read column 16).
- **Re-pins** happened only on evidence that the sets did not move
  (`4e2d2e9`, `18208c6`); edge-count "re-pins" (`ffe939e`, `9921c0d`) were
  scheduling noise.
