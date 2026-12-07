//! Runtime AVX-512 kernels: the start room's shapes traced at startup, each
//! (shape, region)'s fused fork-free graph assembled, and chunks dispatched to
//! it; each body's `live` lanes are emitted at the boundary (`emit`), and a lane
//! in error is FATAL (`AsmKernel::declined`).

use std::collections::HashMap;
use std::os::raw::c_void;
use std::sync::Arc;

use anyhow::{Context, Result};

use celeste_core::arith::Arithmetic;
use celeste_engine::exact::Code;
use celeste_engine::shape::{KeyRole, Layout};
use celeste_engine::runtime2::{Col, ColRepr, Rt2, Template, AV};
use celeste_tracer::recipe::Recipe;
use celeste_tracer::trace::lower::LoweredFrame;

use crate::storage::stats::S;
use crate::transpile::asm::{AsmCtx, CollisionEnv, Compiled, Loaded, OverBudget, PartSize, SYM};
use celeste_core::room::Room;
use crate::transpile::gates::{Gate, Gates};
use crate::transpile::graph::Ty;

mod emit;
mod lanes;
use emit::{ArcSlots, KeyField, KeyRead, Member, PartKey, PosSrc};
pub(crate) use emit::{RawWords, RAW_WORDS};
pub use lanes::KernelLanes;

/// One output field of a body: its output cell, slot and kind.
struct AsmField {
    cell: usize,
    /// The root's byte offset in the output buffer.
    off: usize,
    kind: Ty,
    /// A boolean an output widening may write UNKNOWN; any other undecided
    /// boolean is a branch on an unknown no premise declined: fatal.
    may_unknown: bool,
}

/// One fused body (outcome, fork configuration): its fields and `live` root.
struct AsmBody {
    outcome: usize,
    /// The fork configuration (a fragment a fork, `graph::ANY_VALID` for a
    /// dead one): `dup_refs`' "one fork away".
    splits: Vec<u8>,
    fields: Vec<AsmField>,
    live_off: usize,
}

/// The slices a kernel's gates run over at once: a vector register's masks.
const SLICES: usize = 32;

/// A lane mask of each of `SLICES` slices.
#[derive(Clone, Copy)]
#[repr(align(64))]
struct Masks([u16; SLICES]);

/// A kernel's DUP REFS (`dup_refs`), flat: per body its refs (`bodies`),
/// each an earlier body it may repeat and its slot pairs (`pairs`, by their
/// ids in `slots`): where both take a lane and every pair is equal, the
/// earlier one emits it.
#[derive(Default)]
struct DupRefs {
    bodies: Vec<std::ops::Range<u32>>,
    refs: Vec<(u32, std::ops::Range<u32>)>,
    pairs: Vec<u32>,
    /// The distinct pairs of root slots `(a, b, kind)`.
    slots: Vec<(usize, usize, Ty)>,
}

/// A slice's pair equality masks (per thread, any kernel's): pair `p`'s in
/// `memo[p]`'s low 16 bits when its high 16 are the slice's number.
#[derive(Default)]
struct DupMemo {
    slice: u32,
    memo: Vec<u32>,
}

impl DupMemo {
    /// The next slice (`pairs` many pairs).
    fn next(&mut self, pairs: usize) {
        if self.memo.len() < pairs {
            self.memo.resize(pairs, 0);
        }
        self.slice += 1;
        if self.slice > 0xffff {
            self.memo.fill(0);
            self.slice = 1;
        }
    }
}

impl DupRefs {
    /// The lanes of `cand` on which every pair of `r` is equal (`half`: the
    /// output buffer's halves' distance).
    #[inline]
    fn eq_mask<N: KernelLanes>(&self, r: &std::ops::Range<u32>, memo: &mut DupMemo, buf: &[u8], half: usize, cand: u16) -> u16 {
        let mut m = cand;
        for &p in &self.pairs[r.start as usize..r.end as usize] {
            // SAFETY: a pair's id indexes `slots`, which `next` sized `memo` to.
            let x = unsafe { memo.memo.get_unchecked_mut(p as usize) };
            if *x >> 16 != memo.slice {
                let (a, b, kind) = self.slots[p as usize];
                let eq = match kind {
                    Ty::Num => N::eq_slots(buf, half, a, b),
                    Ty::Ival => N::eq_slots(buf, half, a, b) & N::eq_slots(buf, half, a + 64, b + 64),
                    Ty::Bool | Ty::UBool => {
                        let ((va, ka), (vb, kb)) = (N::masks(buf, half, a), N::masks(buf, half, b));
                        !((va ^ vb) | (ka ^ kb))
                    }
                };
                *x = memo.slice << 16 | eq as u32;
            }
            m &= *x as u16;
            if m == 0 {
                break;
            }
        }
        m
    }
}

/// A per-outcome accumulator recipe: its rows' skeleton and the boundary's
/// constants, so the append emits rows already at the boundary.
struct AccTemplate<N: Arithmetic> {
    shape_hash: u64,
    /// Every value cell uniform at the boundary, at its WIDENED value, as
    /// `(cell, code)` by cell: the key's uniform fields (`emit::PartKey`)
    /// and a joint field's constant members.
    uniform: Vec<(u32, Code<N>)>,
    /// The shape's key layout (checked against the key space's).
    layout: std::sync::Arc<Layout>,
    /// This outcome's own template: a field's column typed, or uniform where
    /// every row holds one value (`OutField::konst_av`, a widened field's
    /// `widen_uniform`, the buttons' unknown).
    own: Template<N>,
    /// The SHAPE's template, typed wherever any outcome varies a cell: every
    /// queue and piece of the shape has these columns. Set by `unify`.
    union: std::sync::Arc<Template<N>>,
}

/// Rust's default spawned-thread stack, assumed without `set_thread_stack`.
const DEFAULT_THREAD_STACK: usize = 2 << 20;
/// Room a kernel call leaves for its callers' frames and its call-outs.
const KERNEL_STACK_MARGIN: usize = 1 << 20;

thread_local! {
    static THREAD_STACK: std::cell::Cell<usize> = const { std::cell::Cell::new(DEFAULT_THREAD_STACK) };
}

/// Record this thread's stack size so kernel calls check their frame fits;
/// call it first in a kernel thread spawned with `stack_size(bytes)`.
pub fn set_thread_stack(bytes: usize) {
    THREAD_STACK.with(|s| s.set(bytes));
}

fn thread_stack() -> usize {
    THREAD_STACK.with(|s| s.get())
}

/// One shape's assembled kernel and the metadata the append needs, in the
/// lanes of `N` (`KernelLanes`).
struct AsmKernel<N: KernelLanes> {
    /// Its function: maybe other kernels' too (`transpile::share`).
    loaded: Arc<Loaded>,
    compiled: Compiled,
    bodies: Vec<AsmBody>,
    /// Where a lane is live and in error on one of them, its leaves' bytes in
    /// the output buffer.
    error: Gates<u32>,
    dups: DupRefs,
    /// What the bodies read at emission (`emit`).
    plan: emit::Plan<N>,
    acc_templates: Vec<AccTemplate<N>>,
    /// Per body: where its roots go in the shape's union columns (`unify`).
    body_cols: Vec<BodyCols<N>>,
    /// The start room (the emission's cells are relative to it).
    room: &'static Room,
    fused_nodes: usize,
}

impl<N: KernelLanes> AsmKernel<N> {
    /// The input and output buffers' halves' distances (`Compiled::halves`;
    /// 0 for one half), and the buffers' sizes.
    fn halves(&self) -> ((usize, usize), (usize, usize)) {
        let (i, o) = (self.compiled.input_bytes as usize, self.compiled.out_bytes as usize);
        if self.compiled.halves {
            ((i, o), (2 * i, 2 * o))
        } else {
            ((0, 0), (i, o))
        }
    }

    /// Run `lanes` of one block in 16-lane slices, emitting each body's
    /// `live` lanes into the sink with their edges. A lane in error on one
    /// (declined) fails the call: a coverage gap.
    fn run(&self, chunk: &Rt2<N>, lanes: &[usize], sink: &mut crate::storage::unit::UnitSink<N>) -> bool {
        if lanes.is_empty() {
            return true;
        }
        let t = sink.stats.tick_start();
        // Per-thread reused buffers: a fresh allocation faults every page.
        let mut sc = Scratch::take(self);
        // The inputs every lane holds alike once, the others slice by slice.
        let (uniform, inputs): (Vec<_>, Vec<_>) = self.inputs(chunk).into_iter().partition(|i| matches!(i.2, Col::U(_)));
        pack_input(&uniform, lanes, &mut sc.inbuf, self.halves().0 .0);
        sink.stats.tick(S::PhSetup, t);
        // (A lane in error is emitted before it is found: the run ends there.)
        let ok = lanes.chunks(16 * SLICES).all(|batch| {
            for (s, part) in batch.chunks(16).enumerate() {
                self.run_slice(chunk, &inputs, part, s, &mut sc, sink);
            }
            let t = sink.stats.tick_start();
            let declined = self.declined(&mut sc.masks);
            sink.stats.tick(S::PhKernel, t);
            // Only expanded lanes reach a slice: an unexpanded row's (an exit,
            // a lost berry) error would be no decline.
            let first = batch.chunks(16).zip(declined.0).find(|(part, m)| m & valid(part) != 0);
            first.inspect(|(part, m)| self.report_decline(chunk, part, m & valid(part), sink)).is_none()
        });
        sc.put_back();
        ok
    }

    /// The error's leaves in the output buffer of a batch's `s`-th slice.
    fn keep_leaves(&self, buf: &[u8], half: usize, s: usize, masks: &mut [Masks]) {
        for (m, off) in masks.iter_mut().zip(&self.error.leaves) {
            m.0[s] = N::plane(buf, half, *off as usize);
        }
    }

    /// WHERE A BATCH'S LANES ARE IN ERROR, on a body they are live on: the
    /// gates run over its slices' leaves (`keep_leaves`).
    fn declined(&self, masks: &mut [Masks]) -> Masks {
        let n = self.error.leaves.len();
        for (k, gate) in self.error.gates.iter().enumerate() {
            let (values, rest) = masks.split_at_mut(n + k);
            let (out, value) = (&mut rest[0].0, |i: u32| &values[i as usize].0);
            match *gate {
                Gate::And(x, y) => out.iter_mut().zip(value(x)).zip(value(y)).for_each(|((o, x), y)| *o = x & y),
                Gate::Or(x, y) => out.iter_mut().zip(value(x)).zip(value(y)).for_each(|((o, x), y)| *o = x | y),
                Gate::Not(x) => out.iter_mut().zip(value(x)).for_each(|(o, x)| *o = !x),
                Gate::Every => *out = [u16::MAX; SLICES],
            }
        }
        self.error.declines.map_or(Masks([0; SLICES]), |d| masks[d as usize])
    }

    /// Run ONE slice of up to 16 lanes (of any id groups), its batch's `s`-th:
    /// the kernel, its error's leaves kept (`declined`), each body's lanes
    /// (`live`, less those an earlier body emits identically), then their
    /// EMISSION (`emit`).
    fn run_slice(&self, chunk: &Rt2<N>, inputs: &[Input<N>], lanes: &[usize], s: usize, sc: &mut Scratch<N>, sink: &mut crate::storage::unit::UnitSink<N>) {
        let t_setup = sink.stats.tick_start();
        let n = lanes.len();
        debug_assert!((1..=16).contains(&n));
        let env = CollisionEnv { room: chunk.room };
        let ctx = AsmCtx::<N>::new(&env as *const CollisionEnv as *const c_void);
        let Scratch { inbuf, outbuf, masks, took, takes, parts, dups, tuples, .. } = sc;
        // Utilization tallies, into the sink's stats at the end.
        let mut n_lanes = 0u64;
        let t_ph = sink.stats.tick(S::PhSetup, t_setup);
        let ((ihalf, ohalf), _) = self.halves();
        pack_input(inputs, lanes, inbuf, ihalf);
        let t_ph = sink.stats.tick(S::PhPack, t_ph);
        // The spill frame is on THIS thread's stack: refuse rather than overrun.
        let (frame, stack) = (self.compiled.frame_bytes as usize, thread_stack());
        assert!(
            frame + KERNEL_STACK_MARGIN <= stack,
            "kernel {}: its {:.1} MB stack frame does not fit this thread's {:.1} MB stack (a kernel thread needs `set_thread_stack` and a larger `stack_size`)",
            self.compiled.name,
            frame as f64 / 1048576.0,
            stack as f64 / 1048576.0
        );
        N::before_call();
        unsafe {
            (self.loaded.func)(
                inbuf.as_ptr(),
                outbuf.as_mut_ptr(),
                &ctx as *const AsmCtx<N> as *const c_void,
            );
        }
        self.keep_leaves(outbuf, ohalf, s, masks);
        let t_emit = sink.stats.tick(S::PhKernel, t_ph);
        let valid = valid(lanes);
        dups.next(self.dups.slots.len());
        takes.clear();
        for (bi, body) in self.bodies.iter().enumerate() {
            // A tri-state mask, read where it MAY hold: an unknown `live` is
            // live. Emitting over-approximates (sound, the concrete search
            // refutes) where dropping loses successors. (An unknown `error` is
            // a decline: strict.)
            let mut take = N::may(outbuf, ohalf, body.live_off) & valid;
            // A lane whose emission equals an earlier body's is that
            // body's emission again: skip it (`DupRefs`).
            took[bi] = take;
            if take != 0 {
                let refs = &self.dups.bodies[bi];
                for (earlier, pairs) in &self.dups.refs[refs.start as usize..refs.end as usize] {
                    let cand = take & took[*earlier as usize];
                    if cand != 0 {
                        take &= !self.dups.eq_mask::<N>(pairs, dups, outbuf, ohalf, cand);
                        if take == 0 {
                            break;
                        }
                    }
                }
            }
            if take != 0 {
                takes.push((bi as u32, take));
                n_lanes += take.count_ones() as u64;
            }
        }
        let n_taken = takes.len() as u64;
        self.emit(emit::Slice { chunk, lanes, buf: outbuf, half: ohalf, takes, parts, tuples }, sink);
        if t_emit.on() {
            sink.stats.tick(S::PhEmit, t_emit);
        }
        for (k, v) in [(S::KernelRows, n as u64), (S::KernelSlices, 1), (S::KernelBodies, self.bodies.len() as u64), (S::KernelBodiesTaken, n_taken), (S::KernelTakes, n_lanes)] {
            sink.stats.add(k, v);
        }
    }

    /// A decline (the lanes `declined` of a slice): the lanes, their
    /// states and their player's `rem` and `spd`, and how to have the
    /// first one's `error` explained (`rewrite explain`, `check::explain`).
    #[cold]
    fn report_decline(&self, chunk: &Rt2<N>, lanes: &[usize], declined: u16, sink: &crate::storage::unit::UnitSink<N>) {
        let ids = crate::compiled::ids();
        let mut rows = String::new();
        for i in crate::storage::unit::lanes_of(declined) {
            let lane = lanes[i];
            rows.push_str(&format!("lane {lane} (state {}):", sink.state_of(lane).show()));
            for obj in chunk.player_objects() {
                for (name, f) in [("rem", ids.f_rem), ("spd", ids.f_spd)] {
                    let Some((cx, cy)) = chunk.xy_cells(obj, f) else { continue };
                    for (axis, c) in [("x", cx), ("y", cy)] {
                        rows.push_str(&format!(" {name}.{axis}={:?}", chunk.cols[c as usize].at(lane)));
                    }
                }
            }
            rows.push('\n');
        }
        eprintln!("[kernel] {} declined lanes {declined:#06x}:\n{rows}", self.compiled.name);
        let first = sink.state_of(lanes[declined.trailing_zeros() as usize]);
        eprintln!("[kernel] why its error holds: rewrite explain --tree TREE --step {} --state {} (TREE: this run's tree)", sink.frame() - 1, first.show());
    }

    fn inputs<'c>(&self, chunk: &'c Rt2<N>) -> Vec<Input<'c, N>> {
        let c = &self.compiled;
        c.input_cells.iter().zip(&c.input_types).zip(&c.input_offsets).map(|((&cell, &ty), &off)| (off as usize, ty, &chunk.cols[cell as usize])).collect()
    }
}

/// The mask of a slice's lanes (its tail's the caller's to ignore).
fn valid(lanes: &[usize]) -> u16 {
    ((1u32 << lanes.len()) - 1) as u16
}

/// One input of a kernel: its byte offset, its type, the block's column.
pub(super) type Input<'c, N> = (usize, Ty, &'c Col<N>);

/// Pack `lanes` of `inputs` into `buf` (`half`: its halves' distance); tail
/// lanes repeat the last valid one so call-outs never see garbage (the `take`
/// mask discards them).
pub(super) fn pack_input<N: KernelLanes>(inputs: &[Input<N>], lanes: &[usize], buf: &mut [u8], half: usize) {
    let idx: [usize; 16] = std::array::from_fn(|l| lanes[l.min(lanes.len() - 1)]);
    for &(off, ty, col) in inputs {
        let mut put = |at: usize, c: [N::Raw; 16]| N::put_col(buf, half, at, c);
        match (ty, col) {
            (Ty::Num, Col::N(v)) => put(off, idx.map(|i| v[i].raw())),
            (Ty::Ival, Col::I(v)) => {
                put(off, idx.map(|i| v[i].0.raw()));
                put(off + 64, idx.map(|i| v[i].1.raw()));
            }
            (Ty::Num, col) => put(off, idx.map(|i| num_raw(col.at(i)))),
            (Ty::Ival, col) => {
                put(off, idx.map(|i| ival_raw(col.at(i)).0));
                put(off + 64, idx.map(|i| ival_raw(col.at(i)).1));
            }
            (Ty::Bool | Ty::UBool, col) => {
                let (must, may) = idx.iter().enumerate().fold((0u16, 0u16), |(must, may), (l, &i)| match col.at(i) {
                    AV::Bool(b) => (must | (b as u16) << l, may | (b as u16) << l),
                    AV::UBool if ty == Ty::UBool => (must, may | 1 << l),
                    // Never an unknown packed as false: it drops the true arm.
                    other => panic!("ASM bool input lane holds {other:?}: a kernel reads a boolean the block does not decide"),
                });
                N::put_plane(buf, half, off, must);
                if ty == Ty::UBool {
                    N::put_plane(buf, half, off + 2, may);
                }
            }
        }
    }
}

/// Per (thread, kernel) reusable input and output buffers.
pub struct Scratch<N: KernelLanes> {
    kernel: usize,
    inbuf: Vec<u8>,
    outbuf: Vec<u8>,
    /// The error's values (`AsmKernel::declined`).
    masks: Vec<Masks>,
    /// Per body, the lanes it took this slice before `dup_refs` masking;
    /// the bodies taking any after it.
    took: Vec<u16>,
    takes: Vec<(u32, u16)>,
    dups: DupMemo,
    /// Per outcome, its uniform fields keyed in the key space of generation
    /// `.0` (`PartKey`).
    parts: Vec<(u64, PartKey<N>)>,
    /// The joint tuples a slice's key reads missed (`emit::Tuples`).
    tuples: emit::Tuples<N>,
}

impl<N: KernelLanes> Scratch<N> {
    /// This thread's scratch for `k`, taken out until `put_back`.
    fn take(k: &AsmKernel<N>) -> Scratch<N> {
        let id = k as *const AsmKernel<N> as usize;
        let (_, (ib, ob)) = k.halves();
        N::scratch().with(|c| {
            let mut c = c.borrow_mut();
            match c.iter().position(|s| s.kernel == id) {
                Some(i) => c.swap_remove(i),
                None => Scratch {
                    kernel: id,
                    inbuf: vec![0u8; ib],
                    outbuf: vec![0u8; ob],
                    masks: vec![Masks([0; SLICES]); k.error.leaves.len() + k.error.gates.len()],
                    took: vec![0u16; k.bodies.len()],
                    takes: Vec::new(),
                    dups: DupMemo::default(),
                    parts: (0..k.acc_templates.len()).map(|_| (0, PartKey::default())).collect(),
                    tuples: emit::Tuples::default(),
                },
            }
        })
    }

    fn put_back(self) {
        N::scratch().with(|c| c.borrow_mut().push(self));
    }
}

/// Where a body's rows get a varying cell of their outcome's union: a root
/// at an output offset (a boolean's with `AsmField::may_unknown`), or the
/// value the outcome holds in every row.
enum BodyCol<N: Arithmetic> {
    Num(usize),
    Ival(usize),
    Bool(usize, bool),
    Uniform(AV<N>),
}

/// A body's rows: per varying cell of the union (`unit::varying`).
struct BodyCols<N: Arithmetic>(Vec<BodyCol<N>>);

impl<N: KernelLanes> BodyCols<N> {
    /// Body `body`'s in its outcome's union `union` (varying at `varying`;
    /// the outcome's own template `own`).
    fn of(body: &AsmBody, union: &Template<N>, varying: &[usize], own: &Template<N>) -> Result<Self> {
        let mut roots: Vec<Option<&AsmField>> = vec![None; union.cols.len()];
        for f in &body.fields {
            roots[f.cell] = Some(f);
        }
        let col = |&cell: &usize| {
            Ok(match (roots[cell], &own.cols[cell]) {
                (Some(f), _) => match (f.kind, &union.cols[cell]) {
                    (Ty::Num, ColRepr::Num | ColRepr::Ival) => BodyCol::Num(f.off),
                    (Ty::Ival, ColRepr::Ival) => BodyCol::Ival(f.off),
                    (Ty::Bool, ColRepr::Bool) => BodyCol::Bool(f.off, f.may_unknown),
                    (k, _) => anyhow::bail!("body field cell {cell} kind {k:?} disagrees with the shape's column"),
                },
                (None, ColRepr::Uniform(v)) => BodyCol::Uniform(*v),
                (None, _) => anyhow::bail!("union column at cell {cell} is neither a body root nor uniform in its outcome"),
            })
        };
        Ok(BodyCols(varying.iter().map(col).collect::<Result<_>>()?))
    }

    /// Append lane `i` of the output buffer (halves `half` apart) to `rows`.
    fn push_row(&self, rows: &mut crate::storage::unit::RowBuf<N>, buf: &[u8], half: usize, i: usize, key: (u64, u64), cell: u32) {
        let num = |off: usize| N::from_raw(N::lane(buf, half, off, i)).expect("a root is a number");
        let value = |c: &BodyCol<N>| match *c {
            BodyCol::Num(off) => AV::Num(num(off)),
            BodyCol::Ival(off) => AV::Ival(num(off), num(off + 64)),
            BodyCol::Bool(off, may_unknown) => {
                let (val, known) = N::masks(buf, half, off);
                if known >> i & 1 == 0 {
                    // FATAL unless an output widening wrote it (`may_unknown`).
                    assert!(may_unknown, "emitted row holds an undecided boolean (root {off}): no premise declined it");
                    AV::UBool
                } else {
                    AV::Bool(val >> i & 1 == 1)
                }
            }
            BodyCol::Uniform(v) => v,
        };
        rows.push(self.0.iter().map(value), key, cell);
    }
}

fn num_raw<N: Arithmetic>(av: AV<N>) -> N::Raw {
    match av {
        AV::Num(p) => p.raw(),
        other => panic!("ASM num input got {other:?}"),
    }
}

fn ival_raw<N: Arithmetic>(av: AV<N>) -> (N::Raw, N::Raw) {
    match av {
        AV::Ival(a, b) => (a.raw(), b.raw()),
        AV::Num(p) => (p.raw(), p.raw()),
        other => panic!("ASM ival input got {other:?}"),
    }
}

/// The start room's assembled kernels for one level.
pub struct Registry<N: KernelLanes> {
    /// One kernel per reached (shape, region); a missing key is a coverage gap.
    kernels: Set<N>,
    /// The region grid the set was built on.
    grid: Option<crate::trace::walk::RegionGrid>,
    /// Its start-up's walls: a build's, or a cache hit's load.
    set: KernelSet,
}

use crate::trace::walk::Region;

impl<N: KernelLanes> Registry<N> {
    pub fn len(&self) -> usize {
        self.kernels.len()
    }

    pub(crate) fn set(&self) -> &KernelSet {
        &self.set
    }

    /// Kernel `k`'s text digest (`Compiled::text_digest`): what a tool that
    /// rebuilds it checks its own against.
    pub(crate) fn digest_of(&self, k: (u64, Option<Region>)) -> Option<u64> {
        self.kernels.get(&k).map(|v| v.compiled.text_digest)
    }

    #[cfg(test)]
    pub(crate) fn text_digest(&self) -> u64 {
        text_digest(&self.kernels)
    }

    /// Run `chunk` (rows in cell order) on the matching kernels; `false` on a
    /// miss or a decline.
    pub fn run_chunk(
        &self,
        chunk: &Rt2<N>,
        cell_in: &[u32],
        lanes: &[usize],
        sink: &mut crate::storage::unit::UnitSink<N>,
    ) -> bool {
        sink.stats.add(S::KernelCalls, 1);
        // Regions only for shapes with a PLAYER (not `player_spawn`).
        let Some(grid) = self.grid.filter(|_| !chunk.player_objects().is_empty()) else {
            return self.run_key(chunk, None, lanes, sink);
        };
        // The unit's live lanes bucketed by region, each bucket cut into
        // slices of 16 (a slice may span id groups): a unit's cell order
        // changes region every ~12 rows, so slices in lane order would run
        // once per region they hold.
        let mut by_region: Vec<(Option<Region>, usize)> =
            lanes.iter().map(|&l| (crate::storage::cells::region_of(grid, cell_in[l]), l)).collect();
        by_region.sort_unstable();
        by_region.chunk_by(|a, b| a.0 == b.0).all(|run| self.run_key(chunk, run[0].0, &run.iter().map(|&(_, l)| l).collect::<Vec<_>>(), sink))
    }

    fn run_key(&self, chunk: &Rt2<N>, key: Option<Region>, lanes: &[usize], sink: &mut crate::storage::unit::UnitSink<N>) -> bool {
        match self.kernels.get(&(chunk.shape_hash(), key)) {
            Some(k) => k.run(chunk, lanes, sink),
            None => {
                eprintln!(
                    "[asm] MISS: no kernel for shape {:#018x} key {key:?} ({} lanes); registry has {} kernels over shapes {:?}",
                    chunk.shape_hash(),
                    lanes.len(),
                    self.kernels.len(),
                    self.kernels.keys().map(|k| format!("{:#018x}", k.0)).collect::<std::collections::BTreeSet<_>>(),
                );
                false
            }
        }
    }

    /// `run`'s kernel set as `store` holds it, else traced, built and stored.
    pub(crate) fn build_with(run: &crate::settings::Run, store: &super::cache::Store) -> Result<Registry<N>> {
        let t0 = std::time::Instant::now();
        let (room, threads) = (run.room(), run.settings.threads());
        let start = N::start(run).context("the start of the ASM kernels' walk")?;
        let key = super::cache::key(&start)?;
        let registry = |kernels: Set<N>, set: KernelSet| {
            let set = KernelSet { kernels: kernels.len() as u64, ..set };
            crate::search::events::record(crate::search::events::Event::Kernels(set.clone()));
            Registry { kernels, grid: run.settings.region_grid(), set }
        };
        if let Some(mut kernels) = loaded_set::<N>(store, &key, room, threads)? {
            let t_made = t0.elapsed().as_secs_f64();
            unify(&mut kernels, threads)?;
            let load_s = t0.elapsed().as_secs_f64();
            eprintln!(
                "[asm build] {} kernels: kernel cache HIT {}, {load_s:.2}s (loaded {t_made:.2} s, unified {:.2} s); kernel text {:016x}",
                kernels.len(),
                key.name,
                load_s - t_made,
                text_digest(&kernels)
            );
            return Ok(registry(kernels, KernelSet { hit: true, load_s, ..Default::default() }));
        }
        let walked = super::cache::walk(&start, threads, store).context("tracing the start room for ASM kernels")?;
        let refs = N::lower(walked, threads)?;
        let mut functions = crate::transpile::share::functions(&refs, threads)?;
        let trace_s = t0.elapsed().as_secs_f64();
        let t_asm = std::time::Instant::now();
        // The largest first (the set's critical path); a build recurses deeply.
        let pool = crate::par::Pool::new(threads).stack(128 * 1024 * 1024);
        let n_workers = pool.workers(functions.len());
        let size = |f: &Vec<usize>| f.iter().map(|si| refs[*si].fused.len()).max().unwrap_or(0);
        let built = pool.map_mut(&mut functions, |f| size(f) as u64, |_, f| {
            let t = std::time::Instant::now();
            let (recipes, ll) = N::emit(&members(&refs, f), PartSize::KERNELS).map_err(|e| over_budget_advice(e, run.settings.region_grid()))?;
            let emit_s = t.elapsed().as_secs_f64();
            let name = recipes[0].compiled.name.clone();
            let (file, code, secs) = store.code(&ll, &name).with_context(|| format!("building shape {} ({name}, region {:?})", f[0], recipes[0].region))?;
            let loaded = Arc::new(Loaded::of(&code, &name, SYM)?);
            let kernels = recipes.into_iter().map(|mut recipe| {
                recipe.compiled.built(&code);
                let stored = store.recipe(&recipe, file.clone())?;
                Ok(((recipe.shape, recipe.region), AsmKernel::of(recipe, loaded.clone(), room)?, stored))
            });
            Ok((kernels.collect::<Result<Vec<_>>>()?, emit_s, secs))
        })?;
        let mut kernels = HashMap::new();
        let mut entry: Vec<super::cache::Stored> = Vec::new();
        // The workers' seconds emitting IR, in `llc`, in `as` and `ld`; the
        // functions compiled; the slowest `llc` (its seconds and function).
        let (mut emit_s, mut spent, mut compiled, mut slowest) = (0f64, crate::transpile::asm::BuildSecs::default(), 0u64, (0f64, 0usize));
        for (fi, (made, emit, secs)) in built.into_iter().enumerate() {
            emit_s += emit;
            if let Some(s) = secs {
                compiled += 1;
                spent.llc += s.llc;
                spent.link += s.link;
                if s.llc > slowest.0 {
                    slowest = (s.llc, fi);
                }
            }
            for ((shape, key), kernel, stored) in made {
                entry.push(stored);
                anyhow::ensure!(kernels.insert((shape, key), kernel).is_none(), "two start-room frames of shape {shape:#x}, region {key:?}");
            }
        }
        unify(&mut kernels, threads)?;
        store.store(&key, &entry)?;
        let assemble_s = t_asm.elapsed().as_secs_f64();
        let slowest = match compiled {
            0 => String::new(),
            _ => format!(" (slowest llc {:.2}s, shape {} of {} fused nodes)", slowest.0, functions[slowest.1][0], size(&functions[slowest.1])),
        };
        eprintln!(
            "[asm build] {} kernels in {} functions: trace {trace_s:.2}s, assemble {assemble_s:.2}s ({n_workers} workers' seconds: IR {emit_s:.1}, llc {:.1}, as and ld {:.1}), {compiled} compiled{slowest}, the others' code cached; kernel cache MISS {}, stored; kernel text {:016x}",
            kernels.len(),
            functions.len(),
            spent.llc,
            spent.link,
            key.name,
            text_digest(&kernels),
        );
        Ok(registry(kernels, KernelSet { trace_s, assemble_s, compiled, ..Default::default() }))
    }
}

/// The frames `f` of `refs`, with their places.
pub(crate) fn members<'r, N: KernelLanes>(refs: &'r [LoweredFrame<N>], f: &[usize]) -> Vec<(usize, &'r LoweredFrame<N>)> {
    f.iter().map(|si| (*si, &refs[*si])).collect()
}

/// A start room's kernels, by shape and region.
type Set<N> = HashMap<(u64, Option<Region>), AsmKernel<N>>;

/// `key`'s set as `store` holds it, if it holds all of it: each function's code
/// loaded, then each kernel's recipe read and its kernel made, as a build
/// makes them, on `threads` workers, the largest first.
fn loaded_set<N: KernelLanes>(store: &super::cache::Store, key: &super::cache::Key, room: &'static Room, threads: usize) -> Result<Option<Set<N>>> {
    let Some(mut set) = store.load(key)? else { return Ok(None) };
    let pool = crate::par::Pool::new(threads);
    let mut names: Vec<String> = set.iter().map(|k| k.code.clone()).collect();
    names.sort_unstable();
    names.dedup();
    let codes = pool.map(names.len(), |i| {
        let code = store.stored_code(&names[i])?;
        code.map(|c| Ok((c.text_digest, Arc::new(Loaded::of(&c, &names[i], SYM)?)))).transpose()
    })?;
    let Some(codes) = codes.into_iter().collect::<Option<Vec<_>>>() else { return Ok(None) };
    let codes: HashMap<String, (u64, Arc<Loaded>)> = names.into_iter().zip(codes).collect();
    let made = pool.map_mut(&mut set, |k| k.bytes, |_, k| {
        let (text, loaded) = &codes[&k.code];
        let Some(recipe) = store.stored_recipe::<N>(k, *text)? else { return Ok(None) };
        Ok(Some(((recipe.shape, recipe.region), AsmKernel::of(recipe, loaded.clone(), room)?)))
    })?;
    let n = made.len();
    let Some(kernels) = made.into_iter().collect::<Option<Set<N>>>() else { return Ok(None) };
    anyhow::ensure!(kernels.len() == n, "the kernel cache's set {} holds a kernel twice", key.name);
    Ok(Some(kernels))
}

/// A kernel refused for its size (`transpile::asm::OverBudget`), told how a
/// run avoids it: a finer region grid (a multiple of 8 px) quarters a
/// kernel's area. Any other error as it is.
fn over_budget_advice(e: anyhow::Error, grid: Option<crate::trace::walk::RegionGrid>) -> anyhow::Error {
    if e.downcast_ref::<OverBudget>().is_none() {
        return e;
    }
    match grid {
        Some(g) if g.px > 8 => e.context(format!("the kernels are keyed on a {} px region grid: `--region {},{}` makes smaller ones", g.px, (g.px / 2 / 8).max(1) * 8, g.speed)),
        Some(g) => e.context(format!("the kernels are keyed on the finest region grid ({} px): no finer one makes smaller kernels", g.px)),
        None => e.context("the kernels have no region key (`--region off`): a region grid makes smaller ones"),
    }
}

/// `run`'s start-room set traced and lowered, whatever is cached.
pub(crate) fn lowered<N: KernelLanes>(run: &crate::settings::Run) -> Result<Vec<LoweredFrame<N>>> {
    let threads = run.settings.threads();
    N::lower(N::walk(&N::start(run)?, threads).context("tracing the start room")?, threads)
}

/// One function of a start room's set and what building it costs (`bench`).
pub struct KernelCost {
    /// Its first kernel's name and region; the kernels it is.
    pub sym: String,
    pub region: Option<Region>,
    pub kernels: usize,
    /// Its kernels' fused graphs' nodes, the bodies and the roots they read.
    pub fused_nodes: usize,
    pub bodies: usize,
    pub roots: usize,
    pub ir_bytes: usize,
    /// The parts it is cut into (`transpile::asm::PartSize`; 0: whole).
    pub parts: usize,
    /// Over the budget (`transpile::asm::OverBudget`): its live instructions;
    /// its IR the whole one, not built.
    pub refused: Option<usize>,
    /// `llc`'s seconds (`None`: not built).
    pub llc: Option<f64>,
}

/// THE KERNEL BUILD, measured (`rewrite bench kernels`): `run`'s start-room set
/// as a build without the cache makes it, each function's IR written to `ir`
/// (`<sym>.ll`; one cut into parts also whole, `<sym>.whole.ll`; one over the
/// budget only whole) and, with `build`, built ONE AT A TIME (`llc`'s wall time
/// its own); `each` sees every function.
pub fn bench_build<N: KernelLanes>(run: &crate::settings::Run, ir: Option<&std::path::Path>, build: bool, mut each: impl FnMut(&KernelCost) -> Result<()>) -> Result<()> {
    let refs = lowered::<N>(run)?;
    if let Some(dir) = ir {
        std::fs::create_dir_all(dir)?;
    }
    for f in crate::transpile::share::functions(&refs, run.settings.threads())? {
        let frames = members(&refs, &f);
        let whole = || N::emit(&frames, PartSize::WHOLE);
        // As built; a function over the budget whole (it is refused).
        let ((recipes, ll), refused) = match N::emit(&frames, PartSize::KERNELS) {
            Ok(built) => (built, None),
            Err(e) => match e.downcast_ref::<OverBudget>() {
                Some(o) => (whole()?, Some(o.live)),
                None => return Err(e.context(format!("emitting shape {}", f[0]))),
            },
        };
        let sym = recipes[0].compiled.name.clone();
        let parts = ll.matches(&format!("define internal void @{SYM}.p")).count();
        if let Some(dir) = ir {
            std::fs::write(dir.join(format!("{sym}{}.ll", if refused.is_some() { ".whole" } else { "" })), &ll)?;
            if parts > 0 {
                std::fs::write(dir.join(format!("{sym}.whole.ll")), whole()?.1)?;
            }
        }
        let llc = (build && refused.is_none()).then(|| crate::transpile::asm::build(&ll, &sym).map(|(_, secs)| secs.llc).with_context(|| format!("building {sym}"))).transpose()?;
        let sum = |of: fn(&Recipe<N>) -> usize| recipes.iter().map(of).sum();
        let (fused_nodes, bodies, roots) = (sum(|r| r.fused_nodes), sum(|r| r.bodies.len()), sum(|r| r.compiled.n_roots));
        each(&KernelCost { sym, region: recipes[0].region, kernels: f.len(), fused_nodes, bodies, roots, ir_bytes: ll.len(), parts, refused, llc })?;
    }
    Ok(())
}

/// THE KERNELS' CODE, fingerprinted (`rewrite estimate kernels`): `run`'s
/// start-room set traced, lowered and emitted as a build does, not built (so
/// no toolchain in it): its kernels, and a digest of its functions, each its
/// kernels' places in the set and its IR.
pub(crate) fn ir_digest<N: KernelLanes>(run: &crate::settings::Run) -> Result<(usize, u64)> {
    use crate::storage::bench::bytes_hash;
    let refs = lowered::<N>(run)?;
    let mut functions = crate::transpile::share::functions(&refs, run.settings.threads())?;
    let pool = crate::par::Pool::new(run.settings.threads()).stack(128 * 1024 * 1024);
    let irs = pool.map_mut(&mut functions, |f| refs[f[0]].fused.len() as u64, |_, f| {
        let (recipes, ll) = N::emit(&members(&refs, f), PartSize::KERNELS)?;
        let names: String = recipes.iter().map(|r| format!("{} {:?}\n", r.compiled.name, r.region)).collect();
        Ok(bytes_hash(bytes_hash(ll.len() as u64, ll.as_bytes()), names.as_bytes()))
    })?;
    Ok((refs.len(), irs.iter().fold(0, |h, ir| bytes_hash(h, &ir.to_le_bytes()))))
}

/// A kernel set's text, fingerprinted: each kernel's (shape, region) and
/// text digest (`Compiled::text_digest`), in key order.
fn text_digest<N: KernelLanes>(kernels: &Set<N>) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut all: Vec<((u64, Option<Region>), u64)> = kernels.iter().map(|(k, v)| (*k, v.compiled.text_digest)).collect();
    all.sort_unstable();
    let mut h = std::collections::hash_map::DefaultHasher::new();
    all.hash(&mut h);
    h.finish()
}

/// Give every outcome template of a SHAPE the union template (a cell is
/// typed if any outcome varies it or two disagree: `ColRepr::join`) and
/// map every body onto its columns (`BodyCols`).
fn unify<N: KernelLanes>(by_shape: &mut Set<N>, threads: usize) -> Result<()> {
    let mut unions: HashMap<u64, Template<N>> = HashMap::new();
    for kernel in by_shape.values() {
        for t in &kernel.acc_templates {
            let own = &t.own;
            match unions.get_mut(&t.shape_hash) {
                None => {
                    unions.insert(t.shape_hash, own.clone());
                }
                Some(u) => {
                    anyhow::ensure!(u.cols.len() == own.cols.len(), "shape {:#x}: outcomes with different widths", t.shape_hash);
                    for (c, (a, b)) in u.cols.iter_mut().zip(own.cols.iter()).enumerate() {
                        *a = a.join(*b).ok_or_else(|| anyhow::anyhow!("shape {:#x} cell {c}: outcomes disagree on a cell that cannot be a typed column ({a:?} vs {b:?})", t.shape_hash))?;
                    }
                }
            }
        }
    }
    let unions: HashMap<u64, std::sync::Arc<Template<N>>> = unions.into_iter().map(|(k, v)| (k, std::sync::Arc::new(v))).collect();
    let mut kernels: Vec<&mut AsmKernel<N>> = by_shape.values_mut().collect();
    let widened: usize = crate::par::Pool::new(threads).map_mut(&mut kernels, |k| k.bodies.len() as u64, |_, k| apply_union(k, &unions))?.into_iter().sum();
    let total = |n: fn(&AsmKernel<N>) -> usize| by_shape.values().map(n).sum::<usize>();
    eprintln!(
        "[asm build] {} output shapes over {} outcome templates ({widened} template cells widened uniform -> typed by the union); {} bodies, {} fused nodes over {} input shapes",
        unions.len(),
        total(|k| k.acc_templates.len()),
        total(|k| k.bodies.len()),
        total(|k| k.fused_nodes),
        by_shape.len(),
    );
    Ok(())
}

/// `kernel`'s outcomes given their shapes' `unions`, its bodies their
/// columns there; the cells the unions widened uniform -> typed.
fn apply_union<N: KernelLanes>(kernel: &mut AsmKernel<N>, unions: &HashMap<u64, std::sync::Arc<Template<N>>>) -> Result<usize> {
    for t in &mut kernel.acc_templates {
        t.union = unions
            .get(&t.shape_hash)
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("no union template for output shape {:#x}", t.shape_hash))?;
    }
    let varying: Vec<Vec<usize>> = kernel.acc_templates.iter().map(|t| crate::storage::unit::varying(&t.union)).collect();
    let cols = |b: &AsmBody| {
        let t = &kernel.acc_templates[b.outcome];
        BodyCols::of(b, &t.union, &varying[b.outcome], &t.own)
    };
    let body_cols = kernel.bodies.iter().map(cols).collect::<Result<_>>()?;
    kernel.body_cols = body_cols;
    Ok(kernel.acc_templates.iter().map(|t| t.union.cols.iter().zip(t.own.cols.iter()).filter(|(u, o)| !matches!(u, ColRepr::Uniform(_)) && matches!(o, ColRepr::Uniform(_))).count()).sum())
}

impl<N: Arithmetic> AccTemplate<N> {
    fn of(own: Template<N>) -> AccTemplate<N> {
        let shape_hash = own.shape_hash();
        let layout = std::sync::Arc::new(Layout::of(&own.empty()));
        let uniform = layout
            .value_cells()
            .filter_map(|c| match own.cols[c as usize] {
                ColRepr::Uniform(v) => Some((c, layout.code(c, v))),
                _ => None,
            })
            .collect();
        AccTemplate { shape_hash, uniform, layout, union: std::sync::Arc::new(own.clone()), own }
    }
}

impl<N: KernelLanes> AsmKernel<N> {
    /// The kernel of `recipe`, its code `loaded`, in `room`: its
    /// accumulator templates, its bodies on their slots with what each reads
    /// at emission (`emit::Plan`), the earlier bodies each repeats.
    fn of(recipe: Recipe<N>, loaded: Arc<Loaded>, room: &'static Room) -> Result<AsmKernel<N>> {
        let Recipe { shape: recipe_shape, compiled, fused_nodes, may_unknown, bodies, error, outcomes, .. } = recipe;
        let acc_templates: Vec<AccTemplate<N>> = outcomes.iter().map(|o| AccTemplate::of(o.template(room))).collect();
        let off = |s: u32| compiled.root_offsets[s as usize] as usize;
        let kind = |s: u32| compiled.root_kinds[s as usize];
        let mut asm_bodies = Vec::with_capacity(bodies.len());
        // What each body reads at emission (`emit::Plan`).
        let mut reads = Vec::with_capacity(bodies.len());
        for b in bodies {
            let t = &acc_templates[b.outcome];
            let fields = b.fields.iter().map(|&(cell, s)| AsmField { cell: cell as usize, off: off(s), kind: kind(s), may_unknown: may_unknown[s as usize] }).collect();
            // A uniform field is the key's constant prefix, not a per-lane
            // field. A number stored `[v, v]` keys as the number. The JOINT
            // field is one read of its members, each per row or the
            // outcome's constant (its every member uniform, it is uniform).
            let joint = t.layout.joint();
            let mut members: Vec<Option<Member<N>>> = vec![None; joint.len()];
            let mut key_fields: Vec<KeyRead<N>> = Vec::new();
            for &(cell, s) in b.fields.iter().filter(|(cell, _)| !matches!(t.own.cols[*cell as usize], ColRepr::Uniform(_))) {
                let role = t.layout.role(cell);
                let f = KeyField::new(cell, off(s), kind(s), role)?;
                match role {
                    KeyRole::Joint(slot) => members[slot as usize] = Some(Member::Slot(f)),
                    _ => key_fields.push(KeyRead::One(f)),
                }
            }
            let per_row = members.iter().any(Option::is_some);
            let members: Vec<Member<N>> = joint
                .iter()
                .zip(members)
                .map(|(&m, slot)| match (slot, t.uniform.binary_search_by_key(&m, |u| u.0)) {
                    (Some(slot), _) => Ok(slot),
                    (None, Ok(i)) => Ok(Member::Konst(t.uniform[i].1)),
                    (None, Err(_)) => Err(anyhow::anyhow!("shape {recipe_shape:#x} outcome {}: the joint field's cell {m} is neither per-row nor uniform: it would go unkeyed", b.outcome)),
                })
                .collect::<Result<_>>()?;
            if per_row {
                key_fields.push(KeyRead::Joint { cell: joint[0], members: members.into() });
            }
            // By cell: a row's missing codes are merged from them
            // (`emit::miss_key`).
            key_fields.sort_unstable_by_key(|f| f.cell());
            let arc = ArcSlots { roots: b.arc.0.map(|s| (off(s), kind(s))), fin: b.arc.1 };
            asm_bodies.push(AsmBody { outcome: b.outcome, splits: b.splits, fields, live_off: off(b.live) });
            reads.push(emit::BodyReads { outcome: b.outcome, shape: t.shape_hash, key_fields, arc, pos: None });
        }
        for (b, rd) in asm_bodies.iter().zip(reads.iter_mut()) {
            rd.pos = pos_sources(&acc_templates[b.outcome].own, &b.fields)?;
        }
        // ALIKE outcomes: one shape and one key prefix (the uniform value
        // cells), so their rows agree where their fields do. An outcome's
        // class is its first alike.
        let class: Vec<usize> = acc_templates.iter().map(|a| acc_templates.iter().position(|b| a.shape_hash == b.shape_hash && a.uniform == b.uniform).expect("itself")).collect();
        let dups = dup_refs(&asm_bodies, &reads, &class);
        let plan = emit::Plan::of(&reads);
        Ok(AsmKernel { loaded, compiled, bodies: asm_bodies, error, dups, plan, acc_templates, body_cols: Vec::new(), fused_nodes, room })
    }
}

/// Every body's `DupRefs`: the earlier bodies of its outcome one fork away,
/// with the root slots to compare on a lane; and every earlier body of an
/// ALIKE outcome (the same `class`) that emits from the very SAME slots, so on
/// every lane both take it emits the same row, edge and transfer: nothing to
/// compare. The jump buffer makes those: widened, a released button may jump
/// too, so a press and no press reach the same successors as different
/// outcomes (plans/correctness.md C7; one ref with a slot to compare costs
/// more than the emission it saves).
///
/// The pairs are checked only among CANDIDATES (all pairs was quadratic: three
/// quarters of room (3,0)'s cache hit): per place, the bodies of one outcome
/// whose splits agree everywhere else, and the bodies of alike outcomes with
/// the same fields and transfer slots.
fn dup_refs<N: Arithmetic>(bodies: &[AsmBody], reads: &[emit::BodyReads<N>], class: &[usize]) -> DupRefs {
    let mut d = DupRefs::default();
    let mut ids: HashMap<(usize, usize, Ty), u32> = HashMap::new();
    let mut one_off: HashMap<(usize, usize, Vec<u8>), Vec<usize>> = HashMap::new();
    let mut same_slots: HashMap<(usize, usize, bool, Vec<(usize, usize, Ty, bool)>, Vec<(usize, Ty)>), Vec<usize>> = HashMap::new();
    for j in 0..bodies.len() {
        let b = &bodies[j];
        let mut cands: Vec<usize> = Vec::new();
        for k in 0..b.splits.len() {
            let mut rest = b.splits.clone();
            rest.remove(k);
            let at = one_off.entry((b.outcome, k, rest)).or_default();
            cands.extend_from_slice(at);
            at.push(j);
        }
        let fields = b.fields.iter().map(|f| (f.cell, f.off, f.kind, f.may_unknown)).collect();
        let arc = reads[j].arc.read_roots().map(|(_, r)| r).collect();
        let at = same_slots.entry((class[b.outcome], b.splits.len(), reads[j].arc.fin, fields, arc)).or_default();
        cands.extend_from_slice(at);
        at.push(j);
        cands.sort_unstable();
        cands.dedup();
        let first = d.refs.len() as u32;
        for i in cands {
            let Some(pairs) = dup_ref(&bodies[i], b, &reads[i].arc, &reads[j].arc, class) else { continue };
            let at = d.pairs.len() as u32;
            for p in pairs {
                let n = d.slots.len() as u32;
                let id = *ids.entry(p).or_insert(n);
                if id == n {
                    d.slots.push(p);
                }
                d.pairs.push(id);
            }
            d.refs.push((i as u32, at..d.pairs.len() as u32));
        }
        d.bodies.push(first..d.refs.len() as u32);
    }
    d
}

/// Earlier body `a` as body `b`'s dup ref (`dup_refs`), if it is one: the
/// pairs of root slots that differ.
fn dup_ref(a: &AsmBody, b: &AsmBody, aa: &ArcSlots, ab: &ArcSlots, class: &[usize]) -> Option<Vec<(usize, usize, Ty)>> {
    if class[a.outcome] != class[b.outcome] || a.splits.len() != b.splits.len() || aa.fin != ab.fin {
        return None;
    }
    if a.outcome == b.outcome {
        if a.splits.iter().zip(&b.splits).filter(|(x, y)| x != y).count() != 1 {
            return None;
        }
        assert!(a.fields.len() == b.fields.len() && a.fields.iter().zip(&b.fields).all(|(fa, fb)| fa.cell == fb.cell), "two bodies of one outcome");
    } else if a.fields.len() != b.fields.len() || a.fields.iter().zip(&b.fields).any(|(fa, fb)| fa.cell != fb.cell) {
        return None;
    }
    let mut pairs: Vec<(usize, usize, Ty)> = Vec::new();
    for (fa, fb) in a.fields.iter().zip(&b.fields) {
        // The kinds, and the undecided-boolean guard (`may_unknown`),
        // must agree: a masked lane skips its own body's push.
        if fa.kind != fb.kind || fa.may_unknown != fb.may_unknown {
            return None;
        }
        if fa.off != fb.off {
            pairs.push((fa.off, fb.off, fa.kind));
        }
    }
    for ((_, (oa, ka)), (_, (ob, kb))) in aa.read_roots().zip(ab.read_roots()) {
        if ka != kb {
            return None;
        }
        if oa != ob {
            pairs.push((oa, ob, ka));
        }
    }
    if a.outcome != b.outcome && !pairs.is_empty() {
        return None;
    }
    pairs.sort_unstable_by_key(|p| (p.0, p.1));
    pairs.dedup_by_key(|p| (p.0, p.1));
    Some(pairs)
}

/// Where a body's rows get player and room `x`/`y`; `None` (`NO_CELL`)
/// without a numeric player position, as `cells::block_cells`.
fn pos_sources<N: Arithmetic>(template: &Template<N>, fields: &[AsmField]) -> Result<Option<[PosSrc; 4]>> {
    let anchors = celeste_engine::shape::Anchors::of(&template.empty());
    let [room_x, room_y] = anchors.room.ok_or_else(|| anyhow::anyhow!("outcome template has no `room` global with `x` and `y`"))?;
    // `None` = not a plain number in every row.
    let src_of = |cell: u32| -> Result<Option<PosSrc>> {
        if let Some(f) = fields.iter().find(|f| f.cell == cell as usize) {
            // An interval's cell is its low corner (at a number's offset).
            return Ok(match f.kind {
                Ty::Num | Ty::Ival => Some(PosSrc::Root(f.off)),
                _ => None,
            });
        }
        match template.cols[cell as usize] {
            ColRepr::Uniform(AV::Num(n)) => Ok(Some(PosSrc::Konst(n.whole_i16().ok_or_else(|| anyhow::anyhow!("a constant position {n:?} past the i16 pixels"))?))),
            ColRepr::Uniform(_) => Ok(None),
            _ => anyhow::bail!("position cell {cell} is neither an output field nor a constant"),
        }
    };
    let (Some(rx), Some(ry)) = (src_of(room_x)?, src_of(room_y)?) else {
        anyhow::bail!("outcome template: room.x/room.y are not numbers");
    };
    let Some(p) = anchors.position else {
        return Ok(None);
    };
    let (Some(px), Some(py)) = (src_of(p.x)?, src_of(p.y)?) else {
        return Ok(None);
    };
    Ok(Some([px, py, rx, ry]))
}

/// A KERNEL SET'S START-UP: a cache hit's load, or a build's tracing and
/// assembly; its kernels, and those of them compiled (the others' code was
/// cached).
#[derive(Clone, Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct KernelSet {
    pub hit: bool,
    pub load_s: f64,
    pub trace_s: f64,
    pub assemble_s: f64,
    pub kernels: u64,
    #[serde(default)]
    pub compiled: u64,
}

/// `run`'s kernel set BUILT COLD, as a search that misses the kernel cache
/// builds and stores it, into a scratch cache (`estimate run --startup`):
/// its seconds, the build thread's end (the purge after it) included.
pub(crate) fn cold_build_s<N: KernelLanes>(run: &crate::settings::Run) -> Result<f64> {
    let root = crate::storage::bench::Scratch::new("estimate-kernels")?;
    let t = std::time::Instant::now();
    build_on_thread::<N>(run, super::cache::Store::at(root.path()))?;
    Ok(t.elapsed().as_secs_f64())
}

/// A registry built on its own big-stack thread, freed pages kept a second meanwhile: purged at once
/// they cost the build a third of its walk in TLB shootdowns.
fn build_on_thread<N: KernelLanes>(run: &crate::settings::Run, store: super::cache::Store) -> Result<Registry<N>> {
    super::set_purge_delay(1000);
    let run = run.clone();
    let built = std::thread::Builder::new().stack_size(256 * 1024 * 1024).spawn(move || Registry::<N>::build_with(&run, &store)).expect("spawn asm-kernel builder").join();
    super::set_purge_delay(super::PURGE_DELAY_MS);
    // Purge what the (exited) builder threads freed under the delay.
    crate::par::collect_freed();
    built.map_err(|_| anyhow::anyhow!("the kernel builder panicked"))?
}

/// `run`'s kernel set (GBs), loaded or built.
pub(crate) fn registry<N: KernelLanes>(run: &crate::settings::Run) -> Registry<N> {
    let level = run.level;
    match run.settings.region_grid() {
        Some(g) => eprintln!("[region] kernels keyed on a {} px grid, player speed asserted within [-{}, {}] px", g.px, g.speed, g.speed),
        None => eprintln!("[region] no region key (--region off)"),
    }
    match build_on_thread::<N>(run, super::cache::Store::default()) {
        Ok(reg) => {
            eprintln!("ASM kernels ENABLED ({level}, {}): {} start-room shapes assembled", N::NAME, reg.len());
            reg
        }
        Err(e) => panic!("building ASM kernels for {level}: {e:#}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::abstraction::Level;
    use crate::settings::{Run, Settings};
    use crate::trace::walk::RegionGrid;
    use crate::transpile::asm::{compile_and_load, Read, Root};
    use celeste_core::pico8_num::Pico8Num as P8;

    /// A kernel refused for its size names the grid that makes it smaller,
    /// or says there is none; any other error passes unchanged.
    #[test]
    fn a_refused_kernel_names_the_finer_grid() {
        let refused = |grid| format!("{:#}", super::over_budget_advice(anyhow::Error::from(OverBudget { live: 600_000 }).context("assembling shape 79"), grid));
        let at16 = refused(Some(RegionGrid { px: 16, speed: 6 }));
        assert!(at16.contains("`--region 8,6`") && at16.contains("600000 live LLVM instructions"), "{at16}");
        assert!(refused(Some(RegionGrid { px: 8, speed: 6 })).contains("no finer one"));
        let other = super::over_budget_advice(anyhow::anyhow!("llc failed"), Some(RegionGrid { px: 16, speed: 6 }));
        assert_eq!(format!("{other:#}"), "llc failed");
    }

    /// A LANE IS DECLINED EXACTLY WHERE A BODY IS LIVE AND IN ERROR: every
    /// kernel of rooms (1,0) and (4,2) that random play reaches, on the rows it
    /// reaches and on those rows with a cell or two changed (a pin broken, the
    /// player past its region or its speed), against its graph's `live` and
    /// `error`, compiled body by body.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: two rooms' kernels traced and compiled, ~5 s"]
    fn a_lane_is_declined_where_a_body_is_live_and_in_error() {
        let mut seed = 7u64;
        let mut below = move |n: usize| {
            seed = seed.wrapping_mul(0x5851_f42d_4c95_7f2d).wrapping_add(0x1405_7b7e_f767_814f);
            (seed >> 33) as usize % n
        };
        for room in [(1, 0), (4, 2)] {
            let run = Run::new(&Settings { room, ..Default::default() }, Level::EXACT);
            let grid = run.settings.region_grid().expect("a grid");
            let mut reached: std::collections::BTreeMap<(u64, Option<Region>), Vec<Vec<AV<P8>>>> = Default::default();
            let mut eng = crate::engines::reference::ReferenceEngine::<P8>::new(&run.settings).expect("the reference engine");
            for _ in 0..6 {
                let mut row = eng.initial().expect("the start");
                for _ in 0..90 {
                    // A right or left, a jump, a dash now and then.
                    let byte = [1u8, 2, 2, 2][below(4)] | [0, 16, 16, 32][below(4)] | [0, 4, 8][below(3)];
                    let Ok(mut next) = eng.step(&row, byte) else { break };
                    row = next.swap_remove(below(next.len()));
                    let cell = crate::storage::cells::block_cells(&row).expect("cells")[0];
                    let region = Some(cell).filter(|_| !row.player_objects().is_empty()).and_then(|c| crate::storage::cells::region_of(grid, c));
                    let mut view = row.clone_block();
                    view.widen_to(run.level);
                    reached.entry((row.shape_hash(), region)).or_default().push(view.cols.iter().map(|c| c.at(0)).collect());
                }
            }
            let refs = lowered::<P8>(&run).expect("lowered");
            let kernels = build_on_thread::<P8>(&run, crate::compiled::cache::Store::default()).expect("the kernels").kernels;
            let (mut ran, mut declined, mut taken) = (0, 0, 0);
            for (key, rows) in reached {
                let (Some(k), Some(f)) = (kernels.get(&key), refs.iter().find(|f| f.node == key)) else { continue };
                ran += 1;
                let may = |node| Root { node, read: Read::May };
                let roots: Vec<Root> = f.bodies.iter().flat_map(|b| [may(b.roots.live), may(b.roots.error)]).collect();
                let (c, l) = compile_and_load(&f.fused, &roots, "bodies").expect("compiled");
                let mut lanes: Vec<Vec<AV<P8>>> = Vec::new();
                for row in rows {
                    lanes.push(row.clone());
                    for _ in 0..7 {
                        let mut row = row.clone();
                        for _ in 0..1 + below(2) {
                            let cell = k.compiled.input_cells[below(k.compiled.input_cells.len())] as usize;
                            let by = P8::from_i16([1, -1, 3, -8, 40, -300][below(6)]);
                            let add = |x: P8| celeste_core::arith::Arithmetic::add(x, by).unwrap_or(x);
                            row[cell] = match row[cell] {
                                AV::Num(x) => AV::Num(add(x)),
                                AV::Ival(a, b) => AV::Ival(add(a), add(b)),
                                AV::Bool(b) => AV::Bool(!b),
                                other => other,
                            };
                        }
                        lanes.push(row);
                    }
                }
                let env = CollisionEnv { room: run.room() };
                for (at, rows) in lanes.chunks(16).enumerate() {
                    let s = at % SLICES;
                    let out = crate::compiled::asm_tests::call::<P8>(&c, &l, rows, Some(&env));
                    let want = (0..f.bodies.len()).fold(0, |m, b| {
                        let at = |r: usize| P8::may(&out, 0, c.root_offsets[r] as usize);
                        m | at(2 * b) & at(2 * b + 1)
                    });
                    let out = crate::compiled::asm_tests::call::<P8>(&k.compiled, &k.loaded, rows, Some(&env));
                    let mut masks = vec![Masks([0x5555; SLICES]); k.error.leaves.len() + k.error.gates.len()];
                    k.keep_leaves(&out, 0, s, &mut masks);
                    let got = k.declined(&mut masks).0[s];
                    assert_eq!(got, want, "room {room:?} {key:x?}: the lanes declined");
                    let valid = (1u32 << rows.len()) - 1;
                    declined += (got as u32 & valid).count_ones();
                    taken += (!got as u32 & valid).count_ones();
                }
            }
            assert!(ran >= 10 && declined > 500 && taken > 500, "room {room:?}: {ran} kernels, {declined} lanes declined, {taken} not");
        }
    }
}
