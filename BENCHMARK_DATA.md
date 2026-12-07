# Benchmark data: the reference numbers for today's code

Each entry is dated with the commit it was measured on. Re-measure before
relying on a number: the code moves. Older dated measurements described
code that is gone (the door, the precision ladder, the remainder-free
forward, ...); they are in git (`git show cde97096:BENCHMARK_DATA.md`), and
the design decisions they drove are in plans/lessons.md.

The machine: a 7950X3D (16 cores, 32 threads), 125 GB, DDR5 at 3600 MT/s.
It is usually shared with other agents' runs, so wall times move by up to
2x between runs; instruction counts, sizes and state counts do not. Quote
those, and a wall time only with the load it ran at. The check ladder's
own costs (each tier's steps, incremental builds, the kernel registry and
level -1 table at startup) are in plans/devloop.md.

## The pinned frames (exact)

The fixtures' frames (`check.sh` t1 and big pin their f/h/e/b lines,
`gates/fixtures/NAME.frame`). The counts were read from the kernel census
(`bench frame --metrics`), deleted 2026-10-27 with the hand-written
backend: the kernel instructions are that backend's (the next section has
the LLVM kernels'). "in" is the frame's expanded states.

| fixture | room, level | frame | in | emissions | new states | edges | edge bytes | kernel instructions | slices | pinned |
|---|---|---|---|---|---|---|---|---|---|---|
| r10 | (1,0) `r0sxh` | f55 -> f56 | 85,482 | 2,200,600 | 92,821 | 2,200,600 | 860 kB | 52.6M | 5,404 | `7ae5e5bf` 2026-10-13 |
| r62h | (6,2) 100% `r0sxhf`, level -1 (94,5) | f50 -> f51 | 305,439 | 6,625,220 | 349,275 | 6,625,220 | 2.11 MB | 115.8M | 19,277 | `b42ce58c` 2026-10-15 |
| r42n | (4,2) `r0sxhn`, level -1 (71,5) | f60 -> f61 | 47,523 | 891,489 | 49,300 | 891,475 | 342 kB | 45.8M | 3,010 | `cb2d72f9` 2026-10-16 |
| r60s | (6,0) `r0sxhfp`, split frame | step 70 -> 71 | 51,762 | 875,126 | 63,942 | 214,457 | 319 kB | 148.9M | 3,278 | `b42ce58c` 2026-10-15 |
| r62h57 (big) | (6,2) 100% `r0sxhf`, level -1 (94,5) | f56 -> f57 | 704,524 | 18,601,288 | 800,821 | 18,601,288 | 4.54 MB | 258.1M | 44,239 | `140b7028` 2026-10-16 |

The kernels are ~2-3% of a hot frame's work; the rest is emission, unit
ends, re-pushes and the region phase (`bench frame`'s `[cost]` lines).
The float twins (`f10`, `f42n`) are pinned by their f/h/e lines;
plans/float.md has their costs.

## The kernel build's `llc` (2026-11-28, the cut against `62bc83e3`, llc 23.1.5)

Every kernel of the category runner's jobs' START SETS (plans/results.md's
any% and 100% rooms, the first level of each job's ladder: what a search
builds before its first frame; (3,0) also at the default 16 px grid, the
jobs giving it `--region 8,6`), from `rewrite bench kernels
--threads 1 --ir`, then ONE `llc -O2` at a time on each file (`perf stat -e
instructions:u`; wall seconds at a load of 10-25). BEFORE is every kernel
whole (the base emitter's text: a cut kernel's `<sym>.whole.ll`), AFTER as
built now: a kernel past 32k live instructions cut into parts of 8k, one
past 500k refused (`asm::llvm::parts`); a kernel left whole is the same
text before and after. A job whose start class and
level give the same IR files as another's (most any%/100% pairs) is timed
once. (3,0)'s later levels at 8 px built in 39.5 s (`r0sxn`) and 9.4 s
(`r0sx`) of assembly at 16 workers on the base (the truth run).

| room, category level J (twins: the same IR) | kernels | IR MB (largest kernel) | largest kernel, fused nodes | cut / refused | `llc` G instructions, before -> after | `llc` s, one at a time | slowest kernel s |
|---|---|---|---|---|---|---|---|
| (0,0) 100 r0sxn IL; any r0sx | 305 | 71 (0.4) | 4198 | 0 / 0 | 333 -> 333 | 27 -> 27 | 0.1 -> 0.1 |
| (0,1) 100 r0sxn J9; any r0sxn | 306 | 79 (1.5) | 12801 | 0 / 0 | 345 -> 345 | 29 -> 29 | 0.6 -> 0.6 |
| (0,2) 100 r0sxn J8; any r0sxn | 306 | 79 (0.7) | 6726 | 0 / 0 | 332 -> 332 | 27 -> 27 | 0.2 -> 0.2 |
| (0,3) 100 r0sxn J1; any r0sxn | 407 | 274 (9.8) | 73944 | 16 / 0 | 1343 -> 1144 | 192 -> 127 | 14.9 -> 4.7 |
| (1,0) any r0sx J2 | 102 | 22 (0.3) | 2779 | 0 / 0 | 105 -> 105 | 9 -> 9 | 0.1 -> 0.1 |
| (1,1) any r0sxn J6 | 103 | 45 (2.8) | 23756 | 0 / 0 | 188 -> 188 | 17 -> 17 | 1.2 -> 1.2 |
| (1,2) any r0sxn J3 | 102 | 36 (0.6) | 5514 | 0 / 0 | 151 -> 151 | 12 -> 12 | 0.2 -> 0.2 |
| (1,3) 100 r0sx J6; any r0sx | 406 | 109 (0.5) | 4065 | 0 / 0 | 491 -> 491 | 42 -> 42 | 0.3 -> 0.3 |
| (2,0) 100 r0sx J1; any r0sx | 205 | 49 (0.5) | 3834 | 0 / 0 | 225 -> 225 | 27 -> 27 | 0.3 -> 0.3 |
| (2,1) any r0sxn J5 | 103 | 52 (3.5) | 28837 | 1 / 0 | 222 -> 222 | 19 -> 19 | 1.7 -> 1.4 |
| (2,2) 100 r0sx J7; any r0sx | 406 | 123 (0.5) | 4257 | 0 / 0 | 531 -> 531 | 61 -> 61 | 0.7 -> 0.7 |
| (2,3) any r0sxn J3 | 102 | 25 (0.5) | 4704 | 0 / 0 | 111 -> 111 | 9 -> 9 | 0.2 -> 0.2 |
| (3,0) 100 r0sxfn J3 8px; any r0sxfn | 979 | 760 (12.2) | 85771 | 57 / 0 | 5165 -> 4128 | 529 -> 366 | 32.7 -> 11.0 |
| (3,0) any r0sxfn J4 | 307 | 779 (166.7) | 930930 | 40 / 4 | 6252 -> 2346 | 1718 -> 232 | >300 (4 at the 300 s cap) -> 10.0 |
| (3,1) 100 r0sxf J7; any r0sxf | 306 | 63 (0.5) | 4023 | 0 / 0 | 310 -> 310 | 30 -> 30 | 0.4 -> 0.4 |
| (3,2) any r0sxn J3 | 103 | 27 (0.7) | 7399 | 0 / 0 | 121 -> 121 | 16 -> 16 | 0.5 -> 0.5 |
| (3,3) 100 r0sxn J3; any r0sxn | 407 | 192 (2.6) | 23709 | 2 / 0 | 833 -> 830 | 162 -> 159 | 4.2 -> 4.2 |
| (4,0) 100 r0sxn J13 | 406 | 95 (0.4) | 3414 | 0 / 0 | 445 -> 445 | 50 -> 50 | 0.3 -> 0.3 |
| (4,0) any r0sx J13 | 406 | 95 (0.4) | 3414 | 0 / 0 | 445 -> 445 | 57 -> 57 | 0.2 -> 0.2 |
| (4,1) 100 r0sxn J2; any r0sxn | 406 | 137 (0.7) | 5372 | 0 / 0 | 617 -> 617 | 49 -> 49 | 0.3 -> 0.3 |
| (4,2) any r0sxn J6 | 103 | 31 (1.0) | 8508 | 0 / 0 | 134 -> 134 | 18 -> 18 | 0.6 -> 0.6 |
| (4,3) 100 r0sxn J5 | 205 | 70 (0.9) | 6217 | 0 / 0 | 313 -> 313 | 25 -> 25 | 0.5 -> 0.5 |
| (4,3) any r0sxn J7 | 205 | 70 (0.9) | 6217 | 0 / 0 | 313 -> 313 | 41 -> 41 | 0.8 -> 0.8 |
| (5,0) any r0sxn J3 | 102 | 22 (0.3) | 3063 | 0 / 0 | 102 -> 102 | 14 -> 14 | 0.2 -> 0.2 |
| (5,1) 100 r0sxn J4; any r0sxn | 205 | 65 (1.6) | 16434 | 0 / 0 | 294 -> 294 | 24 -> 24 | 0.6 -> 0.6 |
| (5,2) any r0sxn J8 | 426 | 86 (0.4) | 3779 | 0 / 0 | 393 -> 393 | 54 -> 54 | 0.2 -> 0.2 |
| (5,3) 100 r0sxn J5 | 407 | 169 (1.8) | 14686 | 0 / 0 | 713 -> 713 | 58 -> 58 | 0.7 -> 0.7 |
| (5,3) any r0sxn J6 | 407 | 169 (1.8) | 14686 | 0 / 0 | 713 -> 713 | 97 -> 97 | 1.2 -> 1.2 |
| (6,0) 100 r0sxf J2 split; any r0sxf | 918 | 121 (0.5) | 3802 | 0 / 0 | 463 -> 463 | 41 -> 41 | 0.2 -> 0.2 |
| (6,1) 100 r0sxn J4 split; any r0sxn | 1219 | 266 (12.2) | 83237 | 16 / 0 | 1363 -> 1025 | 138 -> 94 | 10.8 -> 4.3 |
| (6,2) 100 r0sxf J2; any r0sxf | 306 | 58 (0.5) | 4247 | 0 / 0 | 288 -> 288 | 23 -> 23 | 0.2 -> 0.2 |
| (6,3) any r0sx J7 | 102 | 14 (0.2) | 2606 | 0 / 0 | 69 -> 69 | 8 -> 8 | 0.2 -> 0.2 |
| (7,0) any r0sxn J11 | 103 | 57 (4.7) | 53160 | 4 / 0 | 279 -> 259 | 29 -> 25 | 3.4 -> 1.8 |
| (7,1) any r0sxn J11 | 103 | 67 (7.6) | 61416 | 4 / 0 | 298 -> 268 | 35 -> 28 | 6.8 -> 3.2 |
| (7,2) any r0sx J2 | 102 | 25 (0.4) | 3106 | 0 / 0 | 115 -> 115 | 12 -> 12 | 0.3 -> 0.3 |

Room (3,0) at 16 px: its four largest kernels (931k, 649k, 600k and 189k
fused nodes; 3.16M, 678k, 630k and 642k live instructions) are refused;
whole, they took past 50 min (4.7 GB), 20-35 min, the like, and 559 s; cut
they would take ~3 min, ~30 s, ~30 s and 31 s. At 8 px no kernel nears the
budget (the largest 230k live, 11 s cut).

The kernels' speed: unchanged where they are whole (the perf tier: r62h
+0.07%, r62h57 +0.02%, f42n -0.02%). Cut, a kernel emits 2-10% more
instructions statically (the crossing values' loads and stores) with fewer
spills; dynamically, room (3,0) 8 px `r0sxfn` f0 -> f70 (57 kernels cut,
those of regions (11-14, 7-12) run): the cut kernels' instructions 4.1 G
both ways, all kernels' 78.8 -> 79.2 G (sampled by DSO), the frames'
fingerprints identical. Its kernel set's build at 16 workers: `llc` 5.02
-> 3.98 T instructions, assemble 68 -> 40 s.

## A state is a block (2026-12-07, branch `one-state` against develop `b44d2552`)

Release, 16 workers, under the heavy lock, two runs each (the instructions
alike to 0.1%); the same kernels, tables and steps. The concrete step
(`estimate probe --reps 3`), millions of user instructions and us of a worker:

| route | before | now |
|---|---|---|
| 100% (4,3) | 4.32 M, 411-432 us | 3.47 M, 342-348 us |
| 100% (6,1) | 9.10 M, 829-835 us | 6.35 M, 607-628 us |

A set traced, lowered and emitted (`bench kernels`), and a level -1 table
with every cache empty (`l1 table`), G instructions and seconds (a set's: its
walk's):

| room | the set, before -> now | the table, before -> now |
|---|---|---|
| (2,0) `r0sx` | 42.1 -> 37.5, 0.4-0.5 -> 0.4 s | 42.5 -> 37.9, 0.7 -> 0.5-0.6 s |
| (5,3) `r0sxn` | 101.3 -> 91.1, 0.7 -> 0.6 s | 112.6 -> 99.8, 1.2-1.3 -> 1.1 s |
| (6,0) `r0sxf`, split | 154.4 -> 120.1, 1.7-1.8 -> 1.1 s | |
| (6,1), split | | 243.0 -> 185.4, 3.6 -> 2.6 s |
| (3,0) `r0sxfn` 8 px | 714.4 -> 641.7, 6.4-6.5 -> 5.5 s | 459.4 -> 388.4, 4.6 -> 3.5 s |

## The trace (2026-12-07, branch `trace-speed` against develop `f73af42a`)

Every room's START-UP as the truth's searches ran it (level -1's table and
every level's kernels: `forward --steps 1` a level), release, 16 workers,
under the heavy lock, the kernel and table caches empty at the start and
shared across the sweep, as a night's are (100% first). Seconds, over 77 sets
(58 traced) and 45 tables:

| | before | now |
|---|---|---|
| tracing | 411.8 | 43.3 |
| level -1's tables | 202.2 | 36.0 |
| assembly | 201.5 | 213.1 |
| sets loaded | 4.5 | 4.4 |
| all | 820.1 | 296.7 |

| room, its searches' levels | before: level -1, tracing, assembly | now |
|---|---|---|
| (3,0) 100% `r0sxfn,r0sxn,r0sx` | 30.4, 179.3, 62.7 = 272.3 | 5.5, 15.7, 70.2 = 91.5 |
| (3,0) any%, after it | 30.7, then loads = 33.4 | 0.8, then loads = 3.5 |
| (6,1) 100% `r0sxn,r0sxo`, split | 9.6, 20.0, 12.1 = 41.7 | 3.7, 4.7, 12.0 = 20.4 |
| (6,0) any% `r0sxf`, split | -, 11.8, 2.7 = 14.5 | -, 2.2, 2.7 = 4.9 |
| (5,3) 100% `r0sxn,r0sx` | 5.3, 13.7, 10.4 = 29.5 | 1.3, 1.0, 10.4 = 12.7 |
| (2,0) 100% `r0sx` | 2.1, 2.4, 1.7 = 6.2 | 0.7, 0.1, 2.0 = 2.7 |

By phase (the walk; the rest of the trace is the lowering, and `Walked`):

| set | the walk: traces, s | trace, s |
|---|---|---|
| (3,0) `r0sxfn`, 979 nodes | 2,939, 55.9 -> 1,035, 7.2 | 80.5 -> 8.7 |
| (3,0) `r0sxn`, 978 | 2,933, 47.7 -> 1,021, 5.6 | 69.1 -> 6.7 |
| (3,0) `r0sx`, 978 (level -1's too) | 2,933, 24.7 -> 2,090, 4.3 | 29.7 -> 0.3 (the walk loaded) |
| (6,0) `r0sxf`, 918 | 2,763, 10.9 -> 1,146, 1.9 | 11.8 -> 2.2 |
| (5,3) `r0sxn`, 407 | 1,130, 4.9 -> 535, 0.7 | 7.1 -> 0.9 |
| (2,0) `r0sx`, 205 (level -1's too) | 614, 1.8 -> 385, 0.5 | 2.4 -> 0.05 (the walk loaded) |

Where (3,0) `r0sxfn`'s 1,300-1,500 CPU-s of trace went, before: 44% the interpreter
(the heap copied at every fork, the two sides' whole shapes at every merge),
15% the split pass, 32% the lowering; now ~60 CPU-s: a quarter the split pass,
a fifth the interpreter, an eighth the lowering. A walk at 16 workers is bound
by its rounds' slowest traces ((3,0): up to 1 s, of 600,000 nodes the split
pass makes). The assembly is now two thirds of a start-up, `llc` nearly all of it.

The concrete search steps the same interpreter: 6.15 -> 5.31 M instructions a
step (`estimate probe`, 100% (4,3)). `./check.sh kernels`: ~16 min -> 109 s.

## Kernels built once (2026-12-07, branch `kernel-cas` against develop `135c9fad`)

Release, 16 workers, an empty kernel cache (bound over
`/var/tmp/celeste-kernels`, as the nightly does), under the heavy lock:
room (3,0)'s three sets as any% searches it (`--region 8,6 --loading-jank
4`), then as 100% does (`--category 100 --loading-jank 3`), seconds of
kernel start-up (`[asm build]`):

| set | any%, before | any%, now | 100%, before | 100%, now | again, before | again, now |
|---|---|---|---|---|---|---|
| `r0sxfn` (979 kernels) | 109.1 | 111.3 | built again: 117.4 | 1.04 | 1.64 | 1.03 |
| `r0sxn` (978) | 101.5 | 93.5 | built again: 103.9 | 1.05 | | 1.04 |
| `r0sx` (978) | 44.8 | 37.6 | built again: 50.5 | 0.44 | | 0.44 |

(100% before: the night of 2026-12-06's.) A cold build's split: `r0sxfn`
trace 79.3 s (the walk 53.5, the lowering the rest), then 32.1 s on 16
workers, whose seconds are IR 15.6, `llc` 464.5, `as` and `ld` 12.4; `r0sx`
29.3 s (24.2), then 8.3 s (3.9, 114.8, 5.4). Over every room, the night's
1,141 s of kernel builds were 790 s of tracing and 317 s of assembly.

After an edit to the tracer (quick), a set's start-up; the assembly compiles
what changed:

| set | cold | a comment in the tracer | the spring's bounce |
|---|---|---|---|
| (2,0) `r0sx`, 205 kernels | trace 2.50, assemble 1.76 s | 2.50, 0.09 s (0 compiled) | 2.49, 0.20 s (8 compiled) |
| (6,2) `r0sxf`, 306 kernels | 4.11, 2.22 s | 4.14, 0.12 s (0) | 4.10, 0.11 s (0: no spring) |
| (3,0) `r0sx`, 978 kernels (release) | 29.3, 8.3 s | 31.1, 0.71 s (0) | |

The night's 77 sets have 58 keys (56 IR digests): 19 sets load, whose builds
were 432 s of its 1,141. Not shared: (0,0)'s `r0sxn` and `r0sx` (two levels
of one IR) and (5,1)'s `r0sxn` (any%'s and 100%'s loading frames leave one
state and other graphs): their code alone.

Per kernel, not per set: a set's load got no slower (a file a kernel was the
layout already; its recipe is now one too, read on the workers), and a set
whose one kernel changed would miss whole. Two kernels of one set are rarely
one code (0 of (3,0)'s 979, 6 of (6,1)'s 1,219). The recipes were 59.9 of the
cache's 68.7 GB, a copy a source edit.

## The forward's re-push (2026-12-07, branch `fwd-overhead`, `6ff47438` -> `33592dea`)

Measured as the sections below (a quiet machine); every frame's bytes the
same. The re-push finds its sources by a merge (`38c64dee`) and pushes into no
full state (`33592dea`).

| frame | outside the kernels, instructions an emission | re-push, the same | frame ms (min) |
|---|---|---|---|
| (3,0) any% f68 | 616 -> 551 | 177 -> 114 | 2759 -> 2385 |
| (3,0) any% f88, its last | 647 -> 552 | 270 -> 177 | 7407 -> 5703 |
| r62h57 f56 | 1476 -> 1334 | 460 -> 326 | 196 -> 172 |
| r42n f60 | 1944 -> 1906 | 591 -> 558 | 23 -> 22 |
| (2,1) any% f60 | 375 -> 370 | 16 -> 12 | 2848 -> 2724 |
| (6,0) any% s114 | 2144 -> 2163 | 196 -> 214 | 1657 -> 1629 |

(3,0) any% f0 -> f89, whole: 140.3 -> 119.3 s. What a frame of it re-pushes
[f68 / f88]: 682 M / 3.97 G records read, 351 M / 1.20 G of grown sources; 318
M / 707 M edges out of grown states, 81% / 85% of them into full ones (79% on
(2,1), 72% on r62h57, 50% on r42n, 6% on (6,0)).

`rewrite estimate run` (its truth the searches of the night of 2026-12-06;
load 24): the forward 1750.9 -> 1124.0 s, the total 3285.7 -> 2658.8 s.

MEMORY, the biggest room's whole forward (100% (6,0) `r0sx`, split frame, to
step 196: 5,145,593,542 states both times): its peak 39.5 GB at `c3fb5cb1`,
19.0 GB at `f0753fbf`; resident before the last step 31.9 and 10.3 GB (last
night's search: 40.3 and 32.2). Not isolated, but nothing between the two
stores less; the likely cause is the pool's threads, kept since `0c9b953a`
(a step started and ended ~20 x 16), no longer leaving their heaps behind.

## The forward outside the kernels, again (2026-12-07, branch `fwd-overhead`, `17cbbdcb` -> `0c9b953a`)

Measured as the section below; each frame's f/h/e lines identical, its b
lines moved (edges format 8, 1024-lane units: re-pinned). BEFORE ran on
trees in the old edge format.

| frame | outside the kernels, instructions an emission | frame ms (min) |
|---|---|---|
| (3,0) any% `r0sxfn` 8 px, f68 | 768 -> 616 (-20%) | 3484 -> 2719-2759 (-21%) |
| (2,1) any% `r0sxn`, f60 (1.22 G emissions) | 549 -> 375 (-32%) | 4019 -> 2848 (-29%) |
| (6,0) any% `r0sxf` split frame, s114 (107 M) | 2551 -> 2144 (-16%) | 1888 -> 1657 (-12%) |
| r62h57 f56 | 1721 -> 1476 (-14%) | 272 -> 196 (-28%) |
| r42n f60 | 2239 -> 1944 (-13%) | 52 -> 21-23 (-56%) |
| r60s s70 | 5225 -> 4424 (-15%) | 35 -> 13-14 (-60%) |

The small frames fell by what a frame paid whatever its size: ~20 pool
calls starting 16 threads each and six `mi_collect`s.

(3,0) f68 by stage, instructions an emission: emit 312 -> 230, re-push 217
-> 177, unit end 89 -> 78, regions 75 -> 65, kernel input 8 -> 1, the frame
end and checkpoint 57 -> 56, the kernels 23.

The edge files in format 8 against 6 (the same edges): (3,0)'s f69 +8%, the
100% (6,2) tree to f57 +11%, (6,0) to s71 +10%, (4,2) `r0sxn` to f61 +21%.

`rewrite estimate run` (the 49 profiles, this machine, load 10): the forward
1786.5 -> 1284.1 s (develop `f3be99b7`: 2029.6), the total 4154.0 -> 3646.2
s, the forward's instructions 233.7 -> 194.7 T, the searches' peak 26.7 ->
25.7 GB.

## The forward outside the kernels (2026-12-06, branch `fwd-overhead`, develop `f3be99b7` -> `e82d0f2b`)

`rewrite bench frame --edges --checkpoint --reps 3 --phase-counts`,
release, 16 threads: the step's user instructions less the kernels' phase,
per emission, and the frame's wall (min-max of the reps; the machine shared,
timed under its lock). Every frame's f/h/e/b lines identical. r62h57,
r42n and r60s at `c3750fea` (the last commit, the dup refs, moved no wall
there and their instructions by under 0.3%).

| frame | emissions | outside the kernels, before -> after | frame ms, before -> after |
|---|---|---|---|
| (3,0) any% `r0sxfn` 8 px, f68 (the estimate's fixture) | 625.7 M | 852 -> 768 (-10%) | 4319-4404 -> 3484-3492 (-20%) |
| r62h57 f56 | 18.6 M | 1816 -> 1717 (-5%) | 293-309 -> 275-280 |
| r42n f60 | 0.9 M | 2347 -> 2237 (-5%) | 56-58 -> 54-58 |
| r60s step 70 (platforms, split frame) | 192 k | 5957 -> 5204 (-13%) | 37-40 -> 36-38 |

(3,0) f68 by stage, instructions an emission: emit 340 -> 312 (the dup
refs' lanes filtered, keys and bundles made), unit end 115 -> 89, re-push
239 -> 217, regions 71 -> 75, decode and kernel input 22 -> 17, the frame
end and checkpoint 64 -> 57, the kernels 23. Its walls fall twice as fast
as its instructions: what moved is memory (the in-place unit bundles, the
touched tables' copies, the dup refs' layout).

## Room (6,0)'s platforms as one joint key field (2026-12-06, branch `platform-key` against develop `0acc0f5e`)

Any% (6,0) as the profile runs it (`--room 6,0 --split-frame
--loading-jank 2 --level r0sxf`, release, 16 threads, load 10-15): a
fresh forward to step 116 with each binary, then `bench frame --step 114
--reps 3 --phases` on its own tree. BEFORE the platforms keyed by the first
one's (key dependencies, 562 follower cells a shape), AFTER the joint field
(`shape::JOINT`, a slice's missed tuples copied into the miss contents).
Every frame's states, edges and hulls identical (`ckhash --edges --hulls`
f0-f116), the kernel text identical (`901e9764`).

| | before | after |
|---|---|---|
| step 114 -> 115: user instructions | 547.0 G (5,101 an emission) | 330.3 G (3,081) |
| the emission's own symbols (`emit_with`, the follower checks or the joint read, `miss_key`, `intern`, `targets`, the key reads), an emission | ~1,520 | ~570 |
| step wall (min of 3) | 3.60 s | 2.15 s |
| decode / emit / unit worker-s | 4.46 / 14.15 / 19.2 | 1.56 / 5.81 / 10.0 |
| the key finalization (serial) / the wins' decode | 467 / 274 ms | 10 / 82 ms |
| the forward's frames 2-116 (wall, sum of `total_ms`) | 51.9 s | 24.9 s |
| of which the key finalization | 11.1 s | 0.2 s |
| key bits at step 116 | 48 | 42 |
| the kernel set's build (cold: trace, assemble) / a cache hit's load | 15.0-15.6 s, 3.7-3.8 s / 0.21 s | 14.2 s, 3.5 s / 0.16 s |

The perf tier's frames (no platform) against their pins: r62h +0.03%,
r62h57 -0.00%, f42n +0.25%.

## The kernels' backend (2026-10-27, LLVM IR + `llc`)

The hand-written backend (2a639ea7) against the LLVM one (the branch
`llvm-backend`'s head), release binaries, the perf tier's method (`--reps
3` less `--reps 1`, over 2), 16 threads, back to back at load 10-20; every
frame's f/h/e lines the pinned ones. The kernels' share is a sampled `perf
record -e instructions:u` of the 3-rep run by DSO (the `k_*.so`, +-2%),
the kernel time `[cost] kernel_s`'s minimum (ns per input lane).

| frame | instructions a rep | kernels' instructions a rep | kernel ns / lane in |
|---|---|---|---|
| r62h f50 | 16.884 -> 16.876 G (-0.05%) | 0.178 -> 0.136 G (-24%) | 105.0 -> 87.0 |
| r62h57 f56 | 44.122 -> 44.101 G (-0.05%) | 0.394 -> 0.332 G (-16%) | 99.8 -> 81.6 |
| f42n f60 | 5.040 -> 4.964 G (-1.51%) | 0.260 -> 0.236 G (-9%) | 650.4 -> 441.0 |

The kernels are 0.6-3% of a frame's instructions; the rest of the binary
measured +0.2% (r62h, r62h57) against the base, the tier's run-to-run band.
`gates/perf.txt` re-pinned at the replacement: r62h 16.878 G, r62h57
44.091 G, f42n 4.964 G. Static instructions of a kernel set: r10 873k ->
470k, r60s 3.21M -> 1.71M.

A COLD kernel set (its cache entry removed), 16 workers, CPU seconds per
tool (the children's `wait4` usage, the emitting thread's clock):

| set | kernels, fused nodes | trace | hand-written: codegen + gcc | LLVM: emit + llc + as + ld | assemble wall |
|---|---|---|---|---|---|
| r10 | 102, 210k | 1.1 s | 0.35 + 1.71 = 2.1 CPU-s | 0.11 + 9.65 + 0.37 + 0.18 = 10.3 CPU-s | 0.21 -> 0.76 s |
| r62h | 306, 522k | 4.6 s | 0.88 + 4.84 = 5.7 CPU-s | 0.30 + 26.65 + 1.01 + 0.55 = 28.5 CPU-s | 0.56 -> 2.07 s |
| r60s | 918, 1.17M | ~14 s | 1.76 + 13.08 = 14.8 CPU-s | 0.65 + 49.0 + 2.20 + 1.63 = 53.5 CPU-s | 1.27 -> 3.78 s |

The largest kernels (2.7-3.8k fused nodes): 23-31 ms -> 126-238 ms.
`llc` is linear, ~45-50 us a fused node, on these kernels (to ~40k fused
nodes; past that, the section above). plans/lessons.md has the flags
measured on the way.

## Whole searches (2026-10-13, the hull forward)

Release, 16 threads, `rewrite search` with `--prefer` the known route,
warm level -1 caches; the hull forward's build (`edd643c`), at load 20-45.
`perf stat -e instructions`. The same searches on the remainder-free
forward (develop `26de6cd`) in parentheses.

| search | wall | CPU | instructions | peak RSS | tree | forward | backward | states expanded (re-pushed) | optimum |
|---|---|---|---|---|---|---|---|---|---|
| (4,2) 2100m `--level r0sxhn --level-minus-one 71,5 --ceiling 71` | 3.5 s | 28 s | 0.23 T (0.40) | 0.87 GB | 20 MB | 2.9 s | 0.07 s | 0.6M (0.9M) (6.6M) | 71 |
| (6,2) 100% `--level r0sxhf,r0sxh --level-minus-one 94,5 --ceiling 94` | 62.9 s | 422 s | 2.91 T (9.75) | 3.36 GB | 0.84 GB | 48.8 + 10.9 s | 0.57 + 0.46 s | 30.6M (44.9M) (315.1M) | 93 |
| (1,0) 200m `--ceiling 99` | 80.3 s | 782 s | 5.86 T (6.25) | 4.30 GB | 1.39 GB | 79.7 s | 0.16 s | 65.8M (94.5M) (205.8M) | 99 |

Room (1,0) is the hull forward's worst case: its hulls end wide (72% of
the states full in x, 60% in y), so its frontier holds as many states as
the old forward's and the re-pushes add their edges. Its walls over four
pairs: 53.5, 48.5, 54.2, 80.3 s against 58.5, 44.4, 82.7, 45.3 s. The
visited set's hulls at f99: 0.58 GB (31M of 68M states stored, 10 B each).
Later commits (develop to `0765e7c5`) packed the visited set (~3 B a
state with its layer and hull), spooled the frame's out blocks and
segments to disk, and moved W's sets to scratch files: the peaks above
likely overstate today's.

## Category searches

The walls and peaks in plans/results.md's tables were measured on the code
of their dates, all before the hull forward (which expands far fewer
states). Typical then: an object room's search 2 min to ~1.5 h (room (3,0)
nodiag's level 0 alone 2.6 h), peaks 5-75 GB (rooms (3,2) nodiag and
(5,3) 100% the largest). On today's code: the dual search of nodiag 1800m (room (1,2),
`r0sxhnp,r0sxhn,r0sxh,r0sx`, h118, both halves and the pair search) took
133 s (2026-10-16, `53d6fab3`, `--memory 40G`).
