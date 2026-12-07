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
own costs (each tier's steps, incremental builds) are in plans/devloop.md.

## The pinned frames (exact)

The fixtures' frames as `check.sh` t1 and big pin them (`gates/fixtures/
NAME.frame`); "in" is the new states a frame expands, "old" the ones it
re-pushes. The float twins (`f10`, `f42n`) are pinned too; plans/float.md has
their costs.

| fixture | room, level | frame | in | old | emissions | new states | grown | visited |
|---|---|---|---|---|---|---|---|---|
| r10 | (1,0) `r0sx` | f55 -> f56 | 85,482 | 124,962 | 2,200,600 | 92,821 | 143,703 | 795,475 |
| r62h | (6,2) 100% `r0sxf`, level -1 at 94 | f50 -> f51 | 305,439 | 578,965 | 6,625,220 | 349,275 | 668,633 | 2,159,930 |
| r42n | (4,2) `r0sxn`, level -1 at 71 | f60 -> f61 | 47,860 | 80,372 | 899,709 | 50,539 | 84,473 | 371,468 |
| r60s | (6,0) `r0sxf`, split frame | step 70 -> 71 | 72,708 | 440 | 191,787 | 76,270 | 468 | 430,263 |
| r62h57 (big) | (6,2) 100% `r0sxf`, level -1 at 94 | f56 -> f57 | 704,524 | 1,206,211 | 18,601,288 | 800,821 | 1,330,528 | 5,718,756 |

## The kernels' build (2026-12-07, branch `llc-time` against develop `a99cdc5b`)

Every room's kernel sets as the truth's searches name them (77 sets, 19
loaded), built cold in turn with one empty kernel cache, 100% first; release,
16 workers, a quiet machine:

| | develop | now |
|---|---|---|
| assembly, s | 174.5 | 61.8 |
| `llc`, worker-s | 2,422 | 731 |
| `as` and `ld` / IR, worker-s | 112 / 71 | 41 / 55 |
| kernels, functions compiled | 20,476, 18,154 | 20,476, 5,935 |
| tracing, s | 44.3 | 46.9 |

| room | assembly, s | `llc`, worker-s | kernels -> functions |
|---|---|---|---|
| (3,0) 100% `r0sxfn,r0sxn,r0sx` | 57.3 -> 19.7 | 824 -> 235 | 2935 -> 1060 |
| (6,1) 100% `r0sxn,r0sxo` | 10.1 -> 2.5 | 140 -> 32 | 2438 -> 459 |
| (5,3) 100% `r0sxn,r0sx` | 8.6 -> 3.8 | 122 -> 50 | 814 -> 388 |
| (5,3) any% `r0sxn`, after it | 4.6 -> 0.3 | 66 -> 0 | 407 -> 197 |
| (0,3) 100% `r0sxn` | 7.6 -> 4.0 | 110 -> 53 | 407 -> 202 |
| (6,0) 100% `r0sx`, split | 3.0 -> 0.9 | 42 -> 11 | 915 -> 226 |
| (6,2) 100% `r0sxf,r0sx` | 2.6 -> 0.8 | 35 -> 8 | 611 -> 160 |

`llc`'s G instructions (user), each change on the last, one set a column:

| | (1,0) `r0sx` | (6,2) `r0sxf` | (6,0) `r0sxf` split | (5,3) `r0sxn` | (6,1) `r0sxn` split | (3,0) `r0sxfn` |
|---|---|---|---|---|---|---|
| develop | 105 | 288 | 465 | 714 | 1027 | 4130 |
| a boolean's planes must and may, no dead lines | 105 | 269 | 411 | 684 | 1008 | 3339 |
| call-outs in rounds | 121 | 312 | 412 | 810 | 1025 | 3498 |
| kernels nearly alike one function | 31 | 117 | 159 | 544 | 675 | 2647 |
| the error's logic outside the code | 26 | 100 | 139 | 468 | 401 | 1999 |
| parts of 512 instructions, depth first | 17 | 67 | 108 | 316 | 288 | 1157 |

Where `llc`'s time went on develop (`-time-passes`): instruction selection
45-60% (nearly all of it the DAG combiner, four times over every node), the
register allocator 20-35% (seven mask registers, a third of the instructions
spills), the machine scheduler 3-12%; start-up 6 ms a process, 4%. All are
per node, so the gains are fewer nodes, then smaller blocks.

The kernels' speed (`bench frame --phase-counts`, release, 16 threads, the
kernel phase a lane in; the step's instructions):

| frame | ns a lane | instructions a lane | the step, G |
|---|---|---|---|
| r62h57 f56 | 78 -> 59 | 1089 -> 488 | 23.8 -> 22.9 |
| r42n f60 | 192 -> 143 | 2837 -> 1278 | 1.71 -> 1.62 |
| (3,0) any% f68 | 296 -> 285 | 2854 -> 2298 | 344.0 -> 333.5 |
| (2,1) any% f59 | 339 -> 293 | 3934 -> 2778 | 440.6 -> 412.0 |
| (6,0) any% s114 | 80 -> 72 | 1029 -> 725 | 240.7 -> 232.1 |
| (6,1) 100% s136 | 471 -> 340 | 6607 -> 3500 | 97.7 -> 91.1 |
| (1,0) any% f81 | 154 -> 105 | 2422 -> 890 | 24.6 -> 23.6 |

A shared function costs a slice 5-22% more instructions than its kernel's own;
the map look-ups as gathers (they were more instructions than the kernels) and
the error's logic pay for it. The emission reads no `error` a body.

`rewrite estimate run --startup` (its truth the searches of the night of
2026-12-06; load 9-11), develop -> now: the total 1778.2 -> 1577.8 s, the
forward 1057.4 -> 1029.5, the kernel builds 327.4 -> 154.8 (tracing too; three
rooms' scaled), the searches' peak 34.2 -> 33.1 GB, the kernels' execution 44.9
-> 41.8 s. Every any% and 100% room's level-0 forward to frame 50 is the same
(states, edges, hulls).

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

## Kernels built once (2026-12-07, branch `kernel-cas`)

Of a night's 77 kernel sets 19 load, another search's (any%'s for 100%, or one
whose loading frame leaves the same room): a hit takes 0.4-1.1 s in room (3,0)
(978 kernels a set, the largest), 0.1-0.2 s in most. After an edit to the tracer
a set is traced again and only what changed is compiled: a comment 0 functions,
the spring's bounce 8 of room (2,0)'s. Two kernels of one set are rarely one
code (0 of (3,0)'s 979, 6 of (6,1)'s 1,219) before `transpile::share`.

## The forward outside the kernels (2026-12-05 to 12-07, branch `fwd-overhead`)

`rewrite bench frame --edges --checkpoint --reps 3 --phase-counts`, release, 16
threads, a quiet machine: the step's user instructions less the kernels' phase,
an emission, and the frame's wall (the least of the reps), over the campaign's
three milestones (develop `f3be99b7`, then `e82d0f2b`, `0c9b953a`, `33592dea`).
Every state, hull and edge identical throughout.

| frame | instructions an emission | frame, ms |
|---|---|---|
| (3,0) any% `r0sxfn` 8 px, f68 (626 M emissions) | 852 -> 768 -> 616 -> 551 | 4319 -> 3484 -> 2719 -> 2385 |
| (3,0) any%, f88, its last | 647 -> 552 (the last milestone) | 7407 -> 5703 |
| (2,1) any% `r0sxn`, f60 (1.22 G) | 549 -> 375 -> 370 (from the first) | 4019 -> 2848 -> 2724 |
| (6,0) any% `r0sxf` split, s114 (107 M) | 2551 -> 2144 -> 2163 (from the first) | 1888 -> 1657 -> 1629 |
| r62h57 f56 | 1816 -> 1721 -> 1476 -> 1334 | 293 -> 272 -> 196 -> 172 |
| r42n f60 | 2347 -> 2239 -> 1944 -> 1906 | 56 -> 52 -> 21 -> 22 |
| r60s s70 | 5957 -> 5225 -> 4424 (to the second) | 37 -> 35 -> 13 |

(3,0) f68 by stage, instructions an emission, before -> after: emit 340 -> 230,
re-push 239 -> 114, unit end 115 -> 78, regions 71 -> 65, the frame end and
checkpoint 64 -> 56; the kernels 23. Its walls fell faster than its
instructions: much of what moved is memory. The small frames fell by what a
frame paid whatever its size: ~20 pool calls starting 16 threads each and six
`mi_collect`s.

(3,0) any% f0 -> f89, whole: 140.3 -> 119.3 s over the last milestone (no
re-push into full states). What a frame of it re-pushes [f68 / f88]: 682 M /
3.97 G records read, 351 M / 1.20 G of grown sources; 318 M / 707 M edges out of
grown states, 81% / 85% of them into full ones (79% on (2,1), 72% on r62h57, 50%
on r42n, 6% on (6,0)).

The edge files in format 8 against 6 (the same edges): (3,0)'s f69 +8%, the
100% (6,2) tree to f57 +11%, (6,0) to s71 +10%, (4,2) `r0sxn` to f61 +21%.

MEMORY, the biggest room's whole forward (100% (6,0) `r0sx`, split frame, to
step 196: 5,145,593,542 states both times): its peak 39.5 GB at `c3fb5cb1`,
19.0 GB at `f0753fbf`; resident before the last step 31.9 and 10.3 GB. Not
isolated, but nothing between the two stores less; the likely cause is the
pool's threads, kept since `0c9b953a` (a step started and ended ~20 x 16), no
longer leaving their heaps behind.

## Whole searches

`rewrite estimate run` (plans/devloop.md "The estimate") prints every any% and
100% room's wall and peak, last night's and estimated now.
