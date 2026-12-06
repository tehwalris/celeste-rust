# Level -1: a cost-to-go table from the traced frames as they are

A sound LOWER BOUND `d` on the frames to a win from every (heap shape,
player cell) of the start room, used as a FILTER on the forward under a
horizon H: a push into a cell at step t is dropped when `t + d > H`. Code:
`src/search/level_minus_one.rs` (its one builder, `table`), `prune::TreeL1`,
`UnitSink`'s level -1 drop.

```bash
# as a filter inside a search (H the horizon, frames)
./safe-run.sh -- ./target/release/rewrite search --room 2,0 --frames 95 --ceiling --level-minus-one 95
# the table alone, with its fingerprint (cached in /var/tmp/celeste-l1-cache;
# a room with moving platforms has a table per horizon: --level-minus-one H)
./safe-run.sh -- ./target/quick/rewrite l1 table --room 2,0
# a known solution against the table (fails if a state of it is too late)
./safe-run.sh -- ./target/quick/rewrite l1 check --room X,Y --inputs tas/FILE --frames EXIT
```

The category runner (`tools::category`) runs every search with it, and
again without it where its table refuses (doubles).

## What it computes

The lattice walk traces every (shape, region) frame the kernels are built
from (`LatticeWalk::frames`, at the exact level). Each frame's graph, before
the lowering duplicates it into bodies, is evaluated by the one abstract
evaluator (`transpile::eval`, over the lanes, nothing forked):

1. **The ranges**: per shape, per input cell, the hull of what it can hold,
   from the start state (its constants, its `rnd` draws' literals) up
   through every frame to a fixpoint; a cell that grows 64 times is any
   value. This is where the player's speed (at most 5), the dash's target
   and the strawberry's bob come from: nothing is assumed of them.
2. **The tuples**, in a room with moving platforms: per shape, the values
   its CLOCK can hold by the filter's horizon H, as WHOLE TUPLES - the
   platforms' JOINT cells (`shape::JOINT`: `x`, `last`, `spd.x`, `rem.x`) and
   `freeze`, which stops them (`GATE`) - each with where its states' player
   can be. From the start's, to a fixpoint: each (shape, tuple) through
   every frame of its shape, the tuple exact, the player in its hull and
   every other input at its range. Every live outcome's clock must come out
   a number in each member; where a select the ranges leave open joins two
   (a dash that starts this frame freezes the clock; one that does not
   leaves it running), the outcome is split on that select's condition, each
   way (`split`), and a member that stays no number is a REFUSAL. Nothing
   says the platforms are a clock: the tuples find it, one an update count
   (and a class per loading-frame update, per freeze, per restart). A
   platform room's table is therefore ONE HORIZON'S (its step in its cache
   name; `too_late` panics past it), where every other table serves them
   all.
3. **The reach**: per (shape, player cell), that cell exact, the shape's
   tuples whose player can be there at their hull and every other input at
   its range (where that leaves an outcome's model open: by `freeze`'s
   value, then tuple by tuple, the moves joined): per successor shape the
   hull of the cells one frame can put the player in; whether it can leave
   the room (a win, but in 100% only where the berry is taken:
   `got_fruit`'s slot in the outcome's shape) or meet the win rectangle (the
   summit, `--win-at`); whether it can die. A carry's `x - last` is a
   number at a tuple, and its overlap test is decided at the player's cell.
4. **The distance**: breadth first from the wins over those hulls, per
   (shape, cell). A cell that wins is 0 (a row may be judged before its win
   is seen).

A frame moves the player at most 6 px per axis (a dash of 5 and `move`'s
extra pixel), more near a spring (up to 14 up in (7,0), 9 down); a cell in
a wall stays (its every placement solid), so walls bound the distance as
they bound the game, without a rule saying so.

## Why it is sound

Every step over-approximates what the forward's kernels compute on a
CONCRETE lane (a number, not a set; `cone`):

- every fork covers the lane, every condition is known (`Known`,
  `ForkOk`); an overflow is the console's, which the evaluation covers
  (`NoWrap`);
- a select's arm compared with constants in the select's own condition
  is held to what the condition leaves it on the lanes that take it
  (`select`, tested): the draw's `if this.x<-1 or this.x>121 then
  this.x=clamp(...)` keeps `x` at most 121, where the join of the arms
  kept the hull it came in with;
- **two facts the evaluation cannot see**, each a rule with its tests:
  THE REMAINDER, `(x - 1/2) - flr(x)` lies in `[-1/2, 1/2)` in 16.16 where
  `x - 1/2` cannot wrap (tested over the raw values); THE PHASE'S WIDTH, a
  full-period phase owes its width (`Stored::FullPeriod`): a fact of the
  forward's rows, which hold it as a set; a lane's phase is a number the
  canonical period covers.

The tuples by step H cover every state by step H (by induction over the
steps: the start's is enumerated, and a frame from a covered state is
evaluated at its tuple exact, its player inside its tuple's hull and every
other input inside its range), and a path that wins by H passes through
states by step H alone: a table whose tuples stop at H is sound for H, and
for no larger horizon.

An outcome whose MODEL may end on a lane (a loop past its unrolling, a
raise: its error, the rules above applied) is a REFUSAL of the table unless
a case split rules it out (`never`): the condition is evaluated on every
unit interval of one or two of the values it reads (a tile loop's
`flr(x/8) + 3 <= (x+5)/8` on the moved `x`). Nothing is assumed of how
Celeste moves. The one premise, as the forks' table had it: a death costs
the respawn, the frames and cell of the start's own (`respawn`, the
reference engine).

As a filter: only table nodes are refused (a row without a player cell, of
a shape or cell the table never reached, is kept); a real player stays in
the window x in [-16, 143], y in [-16, 143] (`too_late` panics on an in-room
row outside it); a tree records its filter and holds its table
(`<level>/l1-table.bin`, record line `h H table FP`), is extended and
checked only under them, and a larger horizon builds it again.

## Refused

- **Doubles** (`--arith float`, `dual`): the remainder's rule is 16.16's;
  in doubles `flr(r + 1/2)` rounds, and nothing proves the range there
  (room (1,0) leaves 34,752 outcomes open). Refused before anything is
  traced.

## Measurements (2026-12-05)

Against the forks' table it replaced (`git show 12d621bc` has the study):

- precision: mean loss 0.01-0.99 frames over 15 any% rooms, never larger;
  100% within -4.6 to +2.3 frames (larger where the berry's ranges are
  tighter: (1,3), (3,3), (0,3), (4,1), (4,0), (3,0), (2,2), each search
  still optimal at its reference);
- the forward: any% (2,0) 20.41M states kept against 20.34M; 100% (5,1)
  106.9M against 105.0M, (4,3) 52.8M against 52.5M;
- the build, 16 workers: the walk 2-11 s, the ranges 0.07-1.0 s, the
  reach 0.03-0.13 s - (2,0) 2.5 s, 100% (4,1) 5.6 s, 100% (5,3) 7.1 s,
  (6,1) split 13.7 s, against the forks' table's 11, 120, 120 and 28 s;
  read from its cache (keyed as the kernels are: a kernel set's hit is the
  table's) 0.1 s;
- the searches its fixtures come from, the forks' table against this one:
  100% (6,2) h94 (arc bounds 89, 93; first wins 89, 93; optimum 93), any%
  (4,2) h71 (bound 71, first win 70, optimum 71) and its float twin
  unfiltered against the forks' table (bound 71, first win 69, optimum 71),
  and the estimate's 100% (6,1) split h114 (arc bounds 112, 114; first wins
  f222, f228; optimum 114): the same bounds, first wins, optima and
  witnesses;
- the rooms the profiles ran without it (the category jobs' old `l1` key),
  now filtered: any% without it against with it (the table cold), the
  same optima - (6,3) 3.6 s against 3.8, (2,3) 17.1 against 15.1, (0,0)
  21.1 against 17.5, (0,1) 27.6 against 27.4, (1,1) 40.0 against 30.6,
  (7,1) 32.4 against 20.7, (4,1) 45.9 against 38.6, (3,1) 31.8 against
  21.6, (5,2) 43.6 against 40.1, (6,2) 45.9 against 24.7, (5,0) 7.6
  against 5.8, (1,0) 11.6 against 10.0, (4,0) 13.4 against 15.3 (a 4.3 s
  table), (3,0) its forward but the kernel builds 224 s against 62 (173M
  states kept against 61M) for a 39 s table (the platform rooms, then
  refused, below);
- the kernel cache does not key on level -1: a filtered search's kernels
  are the unfiltered one's ((3,0)'s three sets, the same kernel text either
  way), and keyed on it they were built again (118 s in (3,0));
- the estimate: the profiles' level -1 phase, as measured, is 1,061.5 s over
  31 rooms (the forks' table); this table, cold, 185.5 s. A forward
  sample's frames are checked against its profile's counts, so the store's
  100/6_1 is this table's search (its places f137, f138 keep 13% more
  states);
- the forks' table's code: 2,363 lines and the tracer's level -1 mode
  (uncapped move forks, selects kept, configurations counted).

## The platform rooms (2026-12-06)

Refused before the tuples: rooms (1,2), (2,1) and (6,0) left 3,339, 3,823
and 29,376 outcomes open, each of them reading a platform cell in every
disjunct left open. The tuples alone close (1,2) and (2,1). (6,0)'s split
frames keep 2,136 at frame-start cells past the screen's edge, x -16..-2
and 122..143: a carry of 144 px, a platform wrapping under a player who is
there only while `freeze` runs (its `_draw` returns before the clamp). They
close with `freeze` in the clock, each tuple's player where its states
hold it, and the clamp's select held (272 without that).

Measured (release, 16 workers; real play, each at its known optimum; the
same bounds and optima without the filter and with it, its table cold):

| search | without: wall, peak | with: wall, peak | the table (its walk; tuples) |
|---|---|---|---|
| any% (1,2) f103, `r0sxn,r0sx` | 62.9 s, 6.1 GB | 35.2 s, 3.4 GB | 3.1 s (1.7 s; 720) |
| any% (2,1) f81, `r0sxn` | 196.9 s, 8.9 GB | 56.9 s, 4.4 GB | 3.2 s (2.0 s; 567) |
| any% (6,0) f69, split, `r0sxf` | 135.7 s, 16.7 GB | 53.2 s, 3.4 GB | 15.8 s (11.4 s; 6,888) |
| 100% (6,0) f98 (optimum 87), split, `r0sx` | 727 s, 41.5 GB (12-05's) | 242.3 s, 21.0 GB | 26.0 s (11.4 s; 40,575) |
| 100% (6,0) f87, its optimum, split, `r0sx` | - | 129.0 s, 12.5 GB | 16.3 s (7.6 s; 22,995) |

## Limits

- `move`'s loops are unrolled 8 times (`--@unroll 8` in the cart): a speed
  past 7 is a refusal, not an assumption.
- A position hull joins a frame's outcomes per successor shape: a cell's
  successors are a box, not a set.
- Deaths cost the start's respawn (the premise above).
