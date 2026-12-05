//! Runtime AVX-512 kernels: retrace the start room's shapes at startup,
//! assemble each (shape, region)'s fused fork-free graph, and dispatch
//! chunks to it. The APPEND step emits each `live & !error` lane at the
//! boundary: canonical structure, its row key exactly as
//! `Rt2::boundary_finish` (`check keys`), its cell and transfer.

use std::collections::HashMap;
use std::os::raw::c_void;

use anyhow::{Context, Result};

use celeste_core::arith::Arithmetic;
use celeste_engine::exact::Code;
use celeste_engine::shape::{KeyRole, Layout};
use celeste_engine::runtime2::{Col, ColRepr, Rt2, Template, AV};

use crate::storage::stats::S;
use crate::transpile::asm::{AsmCtx, CollisionEnv, Compiled, Loaded};
use celeste_core::room::Room;
use crate::transpile::graph::Ty;

mod emit;
mod lanes;
use emit::{ArcSlots, KeyField, PartKey, PosSrc};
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

/// One fused body (outcome, fork configuration): its fields and `error` /
/// `live` roots; a lane is emitted iff `live & !error`.
struct AsmBody {
    outcome: usize,
    /// The fork configuration (a fragment a fork, `graph::ANY_VALID` for a
    /// dead one): the build report's, and `dup_refs`' "one fork away".
    splits: Vec<u8>,
    fields: Vec<AsmField>,
    error_off: usize,
    live_off: usize,
    /// Earlier bodies of the same outcome one fork away, with the root slots
    /// whose equality makes a lane's emission theirs, or of an ALIKE outcome
    /// emitting from the same slots (`dup_refs`, `DupRef`).
    dup_refs: Vec<DupRef>,
}

/// An earlier body `body` and the `(its slot, my slot, kind)` pairs, as
/// `DupPairs` ids, that differ among the roots the emission reads: equal on
/// a lane in all of them, the two bodies emit the same row, edge and transfer.
struct DupRef {
    body: usize,
    pairs: Vec<u32>,
}

/// A kernel's distinct dup-ref slot pairs `(a, b, kind)`, each one's
/// equality mask computed at most once a slice (`DupMemo`).
#[derive(Default)]
struct DupPairs {
    pairs: Vec<(usize, usize, Ty)>,
    index: HashMap<(usize, usize, Ty), u32>,
}

impl DupPairs {
    fn id(&mut self, p: (usize, usize, Ty)) -> u32 {
        let n = self.pairs.len() as u32;
        *self.index.entry(p).or_insert_with(|| {
            self.pairs.push(p);
            n
        })
    }
}

/// A slice's dup-pair equality masks (per thread and kernel): `mask[p]`
/// holds when `stamp[p]` is the slice's.
#[derive(Default)]
struct DupMemo {
    slice: u32,
    stamp: Vec<u32>,
    mask: Vec<u16>,
}

impl DupMemo {
    /// The next slice (`pairs` many pairs).
    fn next(&mut self, pairs: usize) {
        if self.stamp.len() < pairs {
            self.stamp.resize(pairs, 0);
            self.mask.resize(pairs, 0);
        }
        self.slice = self.slice.wrapping_add(1);
        if self.slice == 0 {
            self.stamp.fill(0);
            self.slice = 1;
        }
    }

    /// The lanes where pair `p` of `pairs` is equal (`half`: the output
    /// buffer's halves' distance).
    #[inline]
    fn eq<N: KernelLanes>(&mut self, pairs: &DupPairs, p: u32, buf: &[u8], half: usize) -> u16 {
        let p = p as usize;
        if self.stamp[p] == self.slice {
            return self.mask[p];
        }
        let (a, b, kind) = pairs.pairs[p];
        let m = match kind {
            Ty::Num => N::eq_slots(buf, half, a, b),
            Ty::Ival => N::eq_slots(buf, half, a, b) & N::eq_slots(buf, half, a + 64, b + 64),
            Ty::Bool | Ty::UBool => {
                let ((va, ka), (vb, kb)) = (N::masks(buf, half, a), N::masks(buf, half, b));
                !((va ^ vb) | (ka ^ kb))
            }
        };
        self.stamp[p] = self.slice;
        self.mask[p] = m;
        m
    }
}

impl DupRef {
    /// The lanes of `cand` on which every pair is equal.
    #[inline]
    fn eq_mask<N: KernelLanes>(&self, pairs: &DupPairs, memo: &mut DupMemo, buf: &[u8], half: usize, cand: u16) -> u16 {
        let mut m = cand;
        for &p in &self.pairs {
            m &= memo.eq::<N>(pairs, p, buf, half);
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
    /// The key's uniform fields: every KEYED value cell uniform at the
    /// boundary, at its WIDENED value, as `(cell, code)` by cell.
    uniform: Vec<(u32, Code<N>)>,
    /// The uniform FOLLOWERS (`exact::Deps`, the layout's): `(dependency,
    /// slot, cell, code)` by cell.
    uniform_follow: Vec<(u32, u32, u32, Code<N>)>,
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
    loaded: Loaded,
    compiled: Compiled,
    bodies: Vec<AsmBody>,
    dup_pairs: DupPairs,
    /// What the bodies read at emission (`emit`).
    plan: emit::Plan,
    acc_templates: Vec<AccTemplate<N>>,
    forks: u8,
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
    /// `live & !error` lanes into the sink with their edges. Any `live &
    /// error` (declined) fails the call: a coverage gap.
    fn run(&self, chunk: &Rt2<N>, lanes: &[usize], sink: &mut crate::storage::unit::UnitSink<N>) -> bool {
        sink.stats.add(S::KernelCalls, 1);
        for part in lanes.chunks(16) {
            if !self.run_slice(chunk, part, sink) {
                return false;
            }
        }
        true
    }

    /// Run ONE slice of up to 16 lanes (of any id groups): the kernel, each
    /// body's lanes (`live & !error`, less those an earlier body emits
    /// identically), then their EMISSION (`emit`).
    fn run_slice(&self, chunk: &Rt2<N>, lanes: &[usize], sink: &mut crate::storage::unit::UnitSink<N>) -> bool {
        let t_setup = sink.stats.tick_start();
        let n = lanes.len();
        debug_assert!((1..=16).contains(&n));
        let views = self.input_views(chunk);
        let env = CollisionEnv { room: chunk.room };
        let ctx = AsmCtx::<N>::new(&env as *const CollisionEnv as *const c_void);
        // Per-thread reused buffers: a fresh allocation faults every page.
        let mut sc = Scratch::take(self);
        let Scratch { inbuf, outbuf, took, takes, parts, dups, .. } = &mut sc;
        dups.next(self.dup_pairs.pairs.len());

        // Utilization tallies, into the sink's stats at the end.
        let (mut n_bodies, mut n_bodies_taken, mut n_lanes) = (0u64, 0u64, 0u64);
        let t_ph = sink.stats.tick(S::PhSetup, t_setup);
        let ((ihalf, ohalf), _) = self.halves();
        self.pack_input(&views, lanes, inbuf, ihalf);
        let t_ph = sink.stats.tick(S::PhPack, t_ph);
        // The spill frame is on THIS thread's stack: refuse rather than overrun.
        let (frame, stack) = (self.compiled.frame_bytes as usize, thread_stack());
        assert!(
            frame + KERNEL_STACK_MARGIN <= stack,
            "kernel {}: its {:.1} MB stack frame does not fit this thread's {:.1} MB stack (a kernel thread needs `set_thread_stack` and a larger `stack_size`)",
            self.compiled.sym,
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
        let t_emit = sink.stats.tick(S::PhKernel, t_ph);
        let valid = ((1u32 << n) - 1) as u16;
        for (bi, body) in self.bodies.iter().enumerate() {
            // Tri-state masks, each read where it MAY hold.
            let error = read_zb_may::<N>(outbuf, ohalf, body.error_off);
            let live = read_zb_may::<N>(outbuf, ohalf, body.live_off);
            // Only expanded lanes reach a slice: an unexpanded row's (an
            // exit, a lost berry) error would be no decline.
            if live & error & valid != 0 {
                // Declined: fatal in the caller.
                self.report_decline(chunk, lanes, body, live, error, live & error & valid, sink);
                sc.put_back();
                return false;
            }
            let mut take = live & !error & valid;
            // A lane whose emission equals an earlier body's is that
            // body's emission again: skip it (`DupRef`).
            took[bi] = take;
            if take != 0 {
                for r in &body.dup_refs {
                    let cand = take & took[r.body];
                    if cand != 0 {
                        take &= !(cand & r.eq_mask::<N>(&self.dup_pairs, dups, outbuf, ohalf, cand));
                        if take == 0 {
                            break;
                        }
                    }
                }
            }
            takes[bi] = take;
            n_bodies += 1;
            if take != 0 {
                n_bodies_taken += 1;
                n_lanes += take.count_ones() as u64;
            }
        }
        self.emit(emit::Slice { chunk, lanes, buf: outbuf, half: ohalf, takes, parts }, sink);
        if t_emit != 0 {
            sink.stats.tick(S::PhEmit, t_emit);
        }
        sc.put_back();
        for (k, v) in [(S::KernelRows, n as u64), (S::KernelSlices, 1), (S::KernelBodies, n_bodies), (S::KernelBodiesTaken, n_bodies_taken), (S::KernelTakes, n_lanes)] {
            sink.stats.add(k, v);
        }
        true
    }

    /// A decline (`declined`: the lanes `live & error`): the lanes, their
    /// states and their player's `rem` and `spd`, and how to have the
    /// first one's `error` explained (`rewrite explain`, `check::explain`).
    #[cold]
    fn report_decline(&self, chunk: &Rt2<N>, lanes: &[usize], body: &AsmBody, live: u16, error: u16, declined: u16, sink: &crate::storage::unit::UnitSink<N>) {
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
        eprintln!(
            "[kernel] shape {:#x} body of outcome {} declined lanes {:#06x} (live {:#06x} error {:#06x}):\n{rows}",
            chunk.shape_hash(), body.outcome, declined, live, error
        );
        let first = sink.state_of(lanes[declined.trailing_zeros() as usize]);
        eprintln!("[kernel] why its error holds: rewrite explain --tree TREE --step {} --state {} (TREE: this run's tree)", sink.frame() - 1, first.show());
    }

    /// The input columns of `chunk` as slices, resolved once per call.
    fn input_views<'c>(&self, chunk: &'c Rt2<N>) -> Vec<InputView<'c, N>> {
        self.compiled
            .input_cells
            .iter()
            .zip(&self.compiled.input_types)
            .map(|(&cell, ty)| {
                InputView::of(&chunk.cols[cell as usize], *ty).unwrap_or_else(|e| {
                    let name = crate::search::inspect::cell_names(chunk, crate::compiled::ids()).remove(&(cell as usize)).unwrap_or_else(|| "unnamed".to_string());
                    panic!("{e}: input cell {cell} ({name}) of shape {:#x}", chunk.shape_hash())
                })
            })
            .collect()
    }

    /// Pack `lanes` into `buf` (`half`: its halves' distance); tail lanes
    /// repeat the last valid one so call-outs never see garbage (the
    /// `take` mask discards them).
    fn pack_input(&self, views: &[InputView<N>], lanes: &[usize], buf: &mut [u8], half: usize) {
        let n = lanes.len();
        for (view, &off) in views.iter().zip(&self.compiled.input_offsets) {
            let off = off as usize;
            let lane = |l: usize| lanes[l.min(n - 1)];
            match view {
                InputView::Num(col) => {
                    for l in 0..16 {
                        N::put(buf, half, off, l, col[lane(l)].raw());
                    }
                }
                InputView::NumU(raw) => {
                    for l in 0..16 {
                        N::put(buf, half, off, l, *raw);
                    }
                }
                InputView::Ival(col) => {
                    for l in 0..16 {
                        let (a, b) = col[lane(l)];
                        N::put(buf, half, off, l, a.raw());
                        N::put(buf, half, off + 64, l, b.raw());
                    }
                }
                InputView::IvalOfNum(col) => {
                    for l in 0..16 {
                        let raw = col[lane(l)].raw();
                        N::put(buf, half, off, l, raw);
                        N::put(buf, half, off + 64, l, raw);
                    }
                }
                InputView::IvalU(a, b) => {
                    for l in 0..16 {
                        N::put(buf, half, off, l, *a);
                        N::put(buf, half, off + 64, l, *b);
                    }
                }
                InputView::BoolU(mask) => N::put_masks(buf, half, off, *mask, None),
                InputView::Bool(col) => {
                    let mut mask = 0u16;
                    for l in 0..16 {
                        match col[lane(l)] {
                            AV::Bool(true) => mask |= 1 << l,
                            AV::Bool(false) => {}
                            // See `InputView::of`: never pack an unknown as false.
                            other => panic!("ASM bool input lane holds {other:?}: a kernel reads a boolean the block does not decide"),
                        }
                    }
                    N::put_masks(buf, half, off, mask, None);
                }
                InputView::UBool(col) => {
                    let (mut val, mut known) = (0u16, 0u16);
                    for l in 0..16 {
                        match col[lane(l)] {
                            AV::Bool(b) => {
                                known |= 1 << l;
                                val |= (b as u16) << l;
                            }
                            AV::UBool => {}
                            other => panic!("ASM maybe-unknown bool input lane holds {other:?}"),
                        }
                    }
                    N::put_masks(buf, half, off, val, Some(known));
                }
                InputView::UBoolU(val, known) => N::put_masks(buf, half, off, *val, Some(*known)),
                InputView::Any(col, ty) => {
                    // The general case: a materialized `AV` column, per value.
                    for l in 0..16 {
                        let v = col.at(lane(l));
                        match ty {
                            Ty::Num => N::put(buf, half, off, l, num_raw(v)),
                            Ty::Ival => {
                                let (a, b) = ival_raw(v);
                                N::put(buf, half, off, l, a);
                                N::put(buf, half, off + 64, l, b);
                            }
                            Ty::Bool | Ty::UBool => unreachable!("bool inputs are Bool/BoolU/UBool/UBoolU views"),
                        }
                    }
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
    /// Per body, the lanes it took this slice before `dup_refs` masking,
    /// and after.
    took: Vec<u16>,
    takes: Vec<u16>,
    dups: DupMemo,
    /// Per outcome, its uniform fields keyed in the key space of generation
    /// `.0` (`PartKey`).
    parts: Vec<(u64, PartKey<N>)>,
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
                    took: vec![0u16; k.bodies.len()],
                    takes: vec![0u16; k.bodies.len()],
                    dups: DupMemo::default(),
                    parts: (0..k.acc_templates.len()).map(|_| (0, PartKey::default())).collect(),
                },
            }
        })
    }

    fn put_back(self) {
        N::scratch().with(|c| c.borrow_mut().push(self));
    }
}

/// A body's roots by kind with their union columns, plus its uniform cells.
struct BodyCols<N: Arithmetic> {
    num: Vec<(usize, usize)>,
    ival: Vec<(usize, usize)>,
    /// A NUMBER root into a union `Ival` column, stored `[v, v]`.
    num_as_ival: Vec<(usize, usize)>,
    /// `(column, root, may the root be unknown)` (`AsmField::may_unknown`).
    bool_: Vec<(usize, usize, bool)>,
    uniform_num: Vec<(usize, N::Raw)>,
    uniform_ival: Vec<(usize, (N::Raw, N::Raw))>,
    uniform_bool: Vec<(usize, u8)>,
}

impl<N: KernelLanes> BodyCols<N> {
    /// Body `body`'s columns in its outcome's union rows `proto` (`col_of`:
    /// each cell's column there), its outcome's own template `own`.
    fn of(body: &AsmBody, proto: &crate::storage::unit::RowBuf<N>, col_of: &[Option<usize>], own: &Template<N>) -> Result<Self> {
        use crate::storage::unit::TCol;
        let (mut num, mut ival, mut num_as_ival, mut bool_) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        let mut written = vec![false; proto.cols.len()];
        for f in &body.fields {
            // A field the union holds uniform (e.g. `rem`) is not stored.
            let Some(ci) = col_of.get(f.cell).copied().flatten() else {
                continue;
            };
            written[ci] = true;
            match (f.kind, &proto.cols[ci].1) {
                (Ty::Num, TCol::Num(_)) => num.push((ci, f.off)),
                (Ty::Ival, TCol::Ival(_)) => ival.push((ci, f.off)),
                (Ty::Num, TCol::Ival(_)) => num_as_ival.push((ci, f.off)),
                (Ty::Bool, TCol::Bool(_)) => bool_.push((ci, f.off, f.may_unknown)),
                (k, _) => anyhow::bail!("body field cell {} kind {:?} disagrees with the shape's column", f.cell, k),
            }
        }
        let (mut uniform_num, mut uniform_ival, mut uniform_bool) = (Vec::new(), Vec::new(), Vec::new());
        for (ci, (cell, col)) in proto.cols.iter().enumerate() {
            if written[ci] {
                continue;
            }
            let ColRepr::Uniform(av) = &own.cols[*cell] else {
                anyhow::bail!("union column at cell {cell} is neither a body root nor uniform in its outcome");
            };
            match (col, av) {
                (TCol::Num(_), AV::Num(n)) => uniform_num.push((ci, n.raw())),
                (TCol::Ival(_), AV::Ival(a, b)) => uniform_ival.push((ci, (a.raw(), b.raw()))),
                (TCol::Ival(_), AV::Num(n)) => uniform_ival.push((ci, (n.raw(), n.raw()))),
                (TCol::Bool(_), AV::Bool(x)) => uniform_bool.push((ci, *x as u8)),
                // An output widening's canonical unknown (`TCol::Bool`'s 2).
                (TCol::Bool(_), AV::UBool) => uniform_bool.push((ci, 2)),
                (_, v) => anyhow::bail!("union column at cell {cell}: the outcome's uniform {v:?} does not fit its kind"),
            }
        }
        Ok(BodyCols { num, ival, num_as_ival, bool_, uniform_num, uniform_ival, uniform_bool })
    }

    /// Append lane `i` of the output buffer (halves `half` apart) to `slot`
    /// as one row.
    #[inline]
    fn push_row(&self, slot: &mut crate::storage::unit::RowBuf<N>, buf: &[u8], half: usize, i: usize, key: (u64, u64), cell: u32) {
        use crate::storage::unit::TCol;
        let word = |base: usize| N::lane(buf, half, base, i);
        for &(ci, root) in &self.num {
            if let TCol::Num(v) = &mut slot.cols[ci].1 {
                v.push(word(root));
            }
        }
        for &(ci, root) in &self.ival {
            if let TCol::Ival(v) = &mut slot.cols[ci].1 {
                v.push((word(root), word(root + 64)));
            }
        }
        for &(ci, root) in &self.num_as_ival {
            if let TCol::Ival(v) = &mut slot.cols[ci].1 {
                let n = word(root);
                v.push((n, n));
            }
        }
        for &(ci, root, may_unknown) in &self.bool_ {
            if let TCol::Bool(v) = &mut slot.cols[ci].1 {
                let (val, known) = N::masks(buf, half, root);
                if known >> i & 1 == 0 {
                    // FATAL unless an output widening wrote it (`may_unknown`).
                    assert!(may_unknown, "emitted row holds an undecided boolean (column {ci}, cell {}, root {root}): no premise declined it", slot.cols[ci].0);
                    v.push(2);
                } else {
                    v.push((val >> i & 1) as u8);
                }
            }
        }
        for &(ci, n) in &self.uniform_num {
            if let TCol::Num(v) = &mut slot.cols[ci].1 {
                v.push(n);
            }
        }
        for &(ci, ab) in &self.uniform_ival {
            if let TCol::Ival(v) = &mut slot.cols[ci].1 {
                v.push(ab);
            }
        }
        for &(ci, b) in &self.uniform_bool {
            if let TCol::Bool(v) = &mut slot.cols[ci].1 {
                v.push(b);
            }
        }
        slot.keys.push(key);
        slot.cells.push(cell);
    }
}

/// One input column of a call, resolved to what the packer copies from.
enum InputView<'c, N: Arithmetic> {
    Num(&'c [N]),
    NumU(N::Raw),
    Ival(&'c [(N, N)]),
    IvalOfNum(&'c [N]),
    IvalU(N::Raw, N::Raw),
    Bool(&'c [AV<N>]),
    BoolU(u16),
    /// A maybe-unknown bool (`Ty::UBool`), per lane or uniform.
    UBool(&'c [AV<N>]),
    UBoolU(u16, u16),
    Any(&'c Col<N>, Ty),
}

impl<'c, N: Arithmetic> InputView<'c, N> {
    fn of(col: &'c Col<N>, ty: Ty) -> Result<Self, String> {
        Ok(match (ty, col) {
            (Ty::Num, Col::N(v)) => InputView::Num(v),
            (Ty::Num, Col::U(AV::Num(n))) => InputView::NumU(n.raw()),
            (Ty::Ival, Col::I(v)) => InputView::Ival(v),
            (Ty::Ival, Col::N(v)) => InputView::IvalOfNum(v),
            (Ty::Ival, Col::U(AV::Ival(a, b))) => InputView::IvalU(a.raw(), b.raw()),
            (Ty::Ival, Col::U(AV::Num(n))) => InputView::IvalU(n.raw(), n.raw()),
            (Ty::Bool, Col::V(v)) => InputView::Bool(v),
            (Ty::Bool, Col::U(v)) => match v {
                AV::Bool(b) => InputView::BoolU(if *b { 0xffff } else { 0 }),
                // DECIDED only: an unknown packed as false drops the true arm.
                other => return Err(format!("ASM bool input column holds {other:?}: a kernel reads a boolean the block does not decide")),
            },
            (Ty::Bool, other) => return Err(format!("ASM bool input column is {other:?}")),
            (Ty::UBool, Col::V(v)) => InputView::UBool(v),
            (Ty::UBool, Col::U(AV::Bool(b))) => InputView::UBoolU(if *b { 0xffff } else { 0 }, 0xffff),
            (Ty::UBool, Col::U(AV::UBool)) => InputView::UBoolU(0, 0),
            (Ty::UBool, other) => return Err(format!("ASM maybe-unknown bool input column is {other:?}")),
            (ty, other) => InputView::Any(other, ty),
        })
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

/// A tri-state mask read where it MAY hold (`val | !known`; `val` at +0,
/// `known` at +2). An unknown `live` reads live: emitting over-approximates
/// (sound, the concrete search refutes) where dropping loses successors. An
/// unknown `error` is a decline: strict.
fn read_zb_may<N: KernelLanes>(buf: &[u8], half: usize, off: usize) -> u16 {
    let (val, known) = N::masks(buf, half, off);
    val | !known
}

/// The start room's assembled kernels for one level.
pub struct Registry<N: KernelLanes> {
    /// One kernel per reached (shape, region); a missing key is a coverage gap.
    kernels: HashMap<(u64, Option<Region>), AsmKernel<N>>,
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

    /// Its start-up's walls: this process's build, or its load from the
    /// kernel cache (`KernelSet::hit`).
    pub(crate) fn set(&self) -> &KernelSet {
        &self.set
    }

    /// Kernel `k`'s text digest (`Compiled::text_digest`): what a tool that
    /// rebuilds it checks its own against.
    pub(crate) fn digest_of(&self, k: (u64, Option<Region>)) -> Option<u64> {
        self.kernels.get(&k).map(|v| v.compiled.text_digest)
    }

    /// Its kernels' text, fingerprinted (`text_digest`).
    #[cfg(test)]
    pub(crate) fn text_digest(&self) -> u64 {
        text_digest(&self.kernels)
    }

    /// Its kernels' KEY LAYOUTS (`exact::Deps`), in key order: per outcome
    /// its record and uniform followers, per body its leaders' and per-row
    /// followers' cells (a cached set's must be the fresh one's).
    #[cfg(test)]
    pub(crate) fn key_layouts(&self) -> Vec<KeyLayout<N>> {
        let mut out: Vec<KeyLayout<N>> = self
            .kernels
            .iter()
            .map(|(k, v)| {
                let outcomes = v.acc_templates.iter().map(|t| (t.layout.record(), t.uniform_follow.clone())).collect();
                let bodies = (0..v.plan.bodies.len()).map(|bi| v.plan.follow_layout(bi)).collect();
                (*k, outcomes, bodies)
            })
            .collect();
        out.sort_unstable_by_key(|l| l.0);
        out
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
        if self.grid.is_none() {
            return self.run_key(chunk, None, lanes, sink);
        }
        // Regions only for shapes with a PLAYER (not `player_spawn`).
        let Some(grid) = self.grid.filter(|_| !chunk.player_objects().is_empty()) else {
            return self.run_key(chunk, None, lanes, sink);
        };
        // The unit's live lanes bucketed by region, each bucket cut into
        // slices of 16 (a slice may span id groups): a unit's cell order
        // changes region every ~12 rows, so slices in lane order would run
        // once per region they hold.
        sink.stats.add(S::KernelCalls, 1);
        let mut by_region: Vec<(Option<Region>, usize)> =
            lanes.iter().map(|&l| (grid.of_cell(cell_in[l]), l)).collect();
        by_region.sort_unstable();
        let mut idx: Vec<usize> = Vec::with_capacity(16);
        for run in by_region.chunk_by(|a, b| a.0 == b.0) {
            let key = run[0].0;
            let Some(k) = self.kernels.get(&(chunk.shape_hash(), key)) else {
                return self.run_key(chunk, key, &[run[0].1], sink);
            };
            for part in run.chunks(16) {
                idx.clear();
                idx.extend(part.iter().map(|&(_, l)| l));
                if !k.run_slice(chunk, &idx, sink) {
                    return false;
                }
            }
        }
        true
    }

    fn run_key(&self, chunk: &Rt2<N>, key: Option<Region>, lanes: &[usize], sink: &mut crate::storage::unit::UnitSink<N>) -> bool {
        match self.kernels.get(&(chunk.shape_hash(), key)) {
            Some(k) => k.run(chunk, lanes, sink),
            None => {
                // A coverage gap, printed once per (shape, key).
                static SEEN: std::sync::OnceLock<std::sync::Mutex<std::collections::HashSet<(u64, Option<Region>)>>> =
                    std::sync::OnceLock::new();
                let seen = SEEN.get_or_init(|| std::sync::Mutex::new(std::collections::HashSet::new()));
                if seen.lock().unwrap().insert((chunk.shape_hash(), key)) {
                    eprintln!(
                        "[asm] MISS: no kernel for shape {:#018x} key {key:?} ({} lanes); registry has {} kernels over shapes {:?}",
                        chunk.shape_hash(),
                        lanes.len(),
                        self.kernels.len(),
                        self.kernels.keys().map(|k| format!("{:#018x}", k.0)).collect::<std::collections::BTreeSet<_>>(),
                    );
                }
                false
            }
        }
    }

    /// Retrace the start room and build every shape's kernel for `run`,
    /// through the kernel cache `store` (none: build).
    pub(crate) fn build_with(run: &crate::settings::Run, store: Option<&super::cache::Store>) -> Result<Registry<N>> {
        let t0 = std::time::Instant::now();
        let key = store.map(|_| super::cache::key::<N>(run)).transpose()?;
        let (room, lag) = (run.room(), crate::trace::cart::clock_lag(&run.settings));
        if let (Some(store), Some(key)) = (store, &key) {
            let t_key = t0.elapsed().as_secs_f64();
            if let Some(entry) = store.load::<N>(key)? {
                let t_read = t0.elapsed().as_secs_f64();
                // Each kernel's code loaded and its kernel made on the run's
                // workers, as a build makes them, the largest first; then put
                // together in order. (3,0)'s 979: 79 s one after another, 6.9 s
                // so, 0.8 s since `dup_refs` checks candidates only.
                let mut items: Vec<Option<(Recipe<N>, Vec<u8>)>> = entry.into_iter().map(Some).collect();
                let made = crate::par::Pool::new(run.settings.threads()).map_mut(&mut items, |x| x.as_ref().map_or(0, |e| e.1.len() as u64), |i, item| {
                    let (recipe, so) = item.take().ok_or_else(|| anyhow::anyhow!("cached kernel {i} taken twice"))?;
                    let loaded = Loaded::from_bytes(&so, &format!("cached_{i}"), &recipe.compiled.sym)?;
                    let k = (recipe.shape, recipe.region);
                    Ok((k, AsmKernel::of(recipe, loaded, room, &lag)?))
                })?;
                let mut kernels = HashMap::new();
                for (k, kernel) in made {
                    anyhow::ensure!(kernels.insert(k, kernel).is_none(), "the kernel cache's entry {} holds kernel {k:?} twice", key.name);
                }
                let t_made = t0.elapsed().as_secs_f64();
                unify(&mut kernels, run.settings.threads())?;
                let fused = kernels.values().map(|k| k.fused_nodes as u64).sum();
                eprintln!(
                    "[asm build] {} kernels: kernel cache HIT {}, {:.2}s (read and checked {:.2} s, loaded {:.2} s, unified {:.2} s); kernel text {:016x}",
                    kernels.len(),
                    key.name,
                    t0.elapsed().as_secs_f64(),
                    t_read - t_key,
                    t_made - t_read,
                    t0.elapsed().as_secs_f64() - t_made,
                    text_digest(&kernels)
                );
                let set = KernelSet { hit: true, load_s: t0.elapsed().as_secs_f64(), kernels: kernels.len() as u64, fused, ..Default::default() };
                return Ok(Registry { kernels, grid: run.settings.region_grid(), set });
            }
        }
        let mut refs = crate::trace::lower::lattice_kernel_refs::<N>(run)
            .context("retracing the start room for ASM kernels")?;
        let trace_s = t0.elapsed().as_secs_f64();
        let t_asm = std::time::Instant::now();
        // The shapes in parallel on the run's `--threads` workers, the
        // largest first (the set's critical path); a shape's build recurses
        // deeply.
        let pool = crate::par::Pool::new(run.settings.threads()).stack(128 * 1024 * 1024);
        let n_workers = pool.workers(refs.len());
        let built = pool.map_mut(&mut refs, |(_, r)| r.lowered.fused.len() as u64, |si, (region, r)| {
            let t = std::time::Instant::now();
            let (recipe, loaded, llc) = build_one_shape::<N>(r, (r.frame.in_rt2.shape_hash(), *region), si).map_err(|e| over_budget_advice(e, run.settings.region_grid()))?;
            let stored = store.is_some().then(|| Ok::<_, anyhow::Error>((recipe.clone(), loaded.bytes()?))).transpose()?;
            let (key, fused) = ((recipe.shape, recipe.region), recipe.fused_nodes);
            let kernel = AsmKernel::of(recipe, loaded, room, &lag)?;
            // The kernel's whole job, its `AsmKernel` made.
            Ok((key, kernel, stored, llc, (fused, t.elapsed().as_secs_f64())))
        })?;
        let pool_s = t_asm.elapsed().as_secs_f64();
        let mut kernels = HashMap::new();
        let mut first: HashMap<(u64, Option<Region>), usize> = HashMap::new();
        let mut entry: Vec<(Recipe<N>, Vec<u8>)> = Vec::new();
        // The slowest `llc` (its seconds and kernel).
        let mut slowest = (0f64, 0usize);
        let mut walls = Vec::with_capacity(built.len());
        for (si, ((shape, key), kernel, stored, llc, wall)) in built.into_iter().enumerate() {
            if llc > slowest.0 {
                slowest = (llc, si);
            }
            entry.extend(stored);
            walls.push(wall);
            if kernels.insert((shape, key), kernel).is_some() {
                let slots = |i: usize| refs[i].1.frame.iface.slots.iter().map(crate::trace::iface::show).filter(|p| p.starts_with("__")).collect::<Vec<_>>();
                anyhow::bail!(
                    "two start-room frames hash to {shape:#x} with key {key:?} (frames {} and {si}: underscore slots {:?} / {:?})",
                    first[&(shape, key)],
                    slots(first[&(shape, key)]),
                    slots(si)
                );
            }
            first.insert((shape, key), si);
        }
        unify(&mut kernels, run.settings.threads())?;
        let cached = match (store, &key) {
            (Some(store), Some(key)) => {
                store.store::<N>(key, &entry.iter().map(|(r, so)| (r, so.as_slice())).collect::<Vec<_>>())?;
                format!("kernel cache MISS {}, stored", key.name)
            }
            _ => "kernel cache off".to_string(),
        };
        eprintln!(
            "[asm build] {} kernels: trace {:.2}s, assemble {:.2}s ({} workers; slowest llc {:.2}s, shape {} of {} fused nodes); {cached}; kernel text {:016x}",
            kernels.len(),
            trace_s,
            t_asm.elapsed().as_secs_f64(),
            n_workers,
            slowest.0,
            slowest.1,
            refs.get(slowest.1).map_or(0, |(_, r)| r.lowered.fused.len()),
            text_digest(&kernels),
        );
        let mut largest: Vec<u64> = walls.iter().map(|w| w.0 as u64).collect();
        largest.sort_unstable_by(|a, b| b.cmp(a));
        let set = KernelSet {
            trace_s,
            assemble_s: t_asm.elapsed().as_secs_f64(),
            pool_s,
            wall_s: t0.elapsed().as_secs_f64(),
            workers: n_workers,
            kernels: kernels.len() as u64,
            fused: largest.iter().sum(),
            largest,
            walls,
            ..Default::default()
        };
        Ok(Registry { kernels, grid: run.settings.region_grid(), set })
    }
}

/// A kernel refused for its size (`transpile::asm::OverBudget`), told how a
/// run avoids it: a finer region grid (a multiple of 8 px) quarters a
/// kernel's area. Any other error as it is.
fn over_budget_advice(e: anyhow::Error, grid: Option<crate::trace::walk::RegionGrid>) -> anyhow::Error {
    if e.downcast_ref::<crate::transpile::asm::OverBudget>().is_none() {
        return e;
    }
    match grid {
        Some(g) if g.px > 8 => e.context(format!("the kernels are keyed on a {} px region grid: `--region {},{}` makes smaller ones", g.px, (g.px / 2 / 8).max(1) * 8, g.speed)),
        Some(g) => e.context(format!("the kernels are keyed on the finest region grid ({} px): no finer one makes smaller kernels", g.px)),
        None => e.context("the kernels have no region key (`--region off`): a region grid makes smaller ones"),
    }
}

/// One kernel of a start room's set and what building it costs (`bench`).
pub struct KernelCost {
    pub sym: String,
    pub region: Option<Region>,
    /// The fused graph's nodes, and those the kernel's roots reach.
    pub fused_nodes: usize,
    pub live_nodes: usize,
    pub bodies: usize,
    /// The distinct roots (the output slots).
    pub roots: usize,
    pub ir_bytes: usize,
    /// The functions it is cut into (`transpile::asm::PartSize`; 0: whole).
    pub parts: usize,
    /// Over the budget (`transpile::asm::OverBudget`): its live instructions;
    /// its IR the whole one, not built.
    pub refused: Option<usize>,
    /// `llc`'s seconds (`None`: not built).
    pub llc: Option<f64>,
}

/// THE KERNEL BUILD, measured (`rewrite bench kernels`): `run`'s start-room
/// set traced and lowered as `Registry::build_with` does (no cache), each
/// kernel's IR emitted as `build_one_shape` emits it, written to `ir`
/// (`<sym>.ll`; a kernel cut into parts also whole, `<sym>.whole.ll`, the
/// cut's comparison; one over the budget only whole, unbuilt) and, with
/// `build`, built ONE AT A TIME (`llc`'s wall time its own), in the set's
/// order; `each` sees every kernel.
pub fn bench_build<N: KernelLanes>(run: &crate::settings::Run, ir: Option<&std::path::Path>, build: bool, mut each: impl FnMut(&KernelCost) -> Result<()>) -> Result<()> {
    let refs = crate::trace::lower::lattice_kernel_refs::<N>(run).context("retracing the start room for ASM kernels")?;
    if let Some(dir) = ir {
        std::fs::create_dir_all(dir)?;
    }
    for (si, (region, r)) in refs.iter().enumerate() {
        let (fused, bodies) = (&r.lowered.fused, &r.lowered.bodies);
        let (flat_roots, _) = root_slots(bodies);
        let sym = kernel_sym(r.frame.in_rt2.shape_hash(), si);
        let whole = || crate::transpile::asm::compile_cut(fused, &flat_roots, &sym, crate::transpile::asm::PartSize::WHOLE).map(|(_, ll)| ll);
        // As built; a kernel over the budget whole (it is refused).
        let (ll, refused) = match crate::transpile::asm::compile(fused, &flat_roots, &sym) {
            Ok((_, ll)) => (ll, None),
            Err(e) => match e.downcast_ref::<crate::transpile::asm::OverBudget>() {
                Some(o) => (whole()?, Some(o.live)),
                None => return Err(e.context(format!("emitting shape {si} (region {region:?})"))),
            },
        };
        let parts = ll.matches(&format!("define internal void @{sym}.p")).count();
        if let Some(dir) = ir {
            std::fs::write(dir.join(format!("{sym}{}.ll", if refused.is_some() { ".whole" } else { "" })), &ll)?;
            if parts > 0 {
                std::fs::write(dir.join(format!("{sym}.whole.ll")), whole()?)?;
            }
        }
        let llc = (build && refused.is_none()).then(|| crate::transpile::asm::llc_secs(&ll, &sym).with_context(|| format!("building shape {si}"))).transpose()?;
        let live_nodes = fused.reachable(&flat_roots).iter().filter(|x| **x).count();
        each(&KernelCost { sym, region: *region, fused_nodes: fused.len(), live_nodes, bodies: bodies.len(), roots: flat_roots.len(), ir_bytes: ll.len(), parts, refused, llc })?;
    }
    Ok(())
}

/// THE KERNELS' CODE, fingerprinted (`rewrite estimate kernels`): `run`'s
/// start-room set traced, lowered and emitted as a build does, not built (so
/// no toolchain in it): its kernels, and their IR's digest in key order.
pub(crate) fn ir_digest<N: KernelLanes>(run: &crate::settings::Run) -> Result<(usize, u64)> {
    use crate::storage::bench::bytes_hash;
    let mut refs = crate::trace::lower::lattice_kernel_refs::<N>(run).context("retracing the start room for ASM kernels")?;
    let pool = crate::par::Pool::new(run.settings.threads()).stack(128 * 1024 * 1024);
    let mut irs = pool.map_mut(&mut refs, |(_, r)| r.lowered.fused.len() as u64, |si, (region, r)| {
        let shape = r.frame.in_rt2.shape_hash();
        let (_, ll) = crate::transpile::asm::compile(&r.lowered.fused, &root_slots(&r.lowered.bodies).0, &kernel_sym(shape, si))?;
        Ok(((shape, *region), bytes_hash(ll.len() as u64, ll.as_bytes())))
    })?;
    irs.sort_unstable();
    Ok((irs.len(), irs.iter().fold(0, |h, (_, ir)| bytes_hash(h, &ir.to_le_bytes()))))
}

/// A kernel's key layout (`Registry::key_layouts`).
#[cfg(test)]
pub(crate) type KeyLayout<N> = ((u64, Option<Region>), Vec<(celeste_engine::exact::ShapeRecord, Vec<(u32, u32, u32, Code<N>)>)>, Vec<emit::FollowLayout>);

/// A kernel set's text, fingerprinted: each kernel's (shape, region) and
/// text digest (`Compiled::text_digest`), in key order.
fn text_digest<N: KernelLanes>(kernels: &HashMap<(u64, Option<Region>), AsmKernel<N>>) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut all: Vec<((u64, Option<Region>), u64)> = kernels.iter().map(|(k, v)| (*k, v.compiled.text_digest)).collect();
    all.sort_unstable();
    let mut h = std::collections::hash_map::DefaultHasher::new();
    all.hash(&mut h);
    h.finish()
}

/// The column a field of type `ty` makes (`ColRepr::{Num, Ival, Bool}`).
fn typed<N: Arithmetic>(ty: Ty) -> ColRepr<N> {
    match ty {
        Ty::Num => ColRepr::Num,
        Ty::Ival => ColRepr::Ival,
        Ty::Bool | Ty::UBool => ColRepr::Bool,
    }
}

/// Give every outcome template of a SHAPE the union template (a cell is
/// typed if any outcome varies it or two disagree: `ColRepr::join`) and
/// map every body onto its columns (`BodyCols`).
fn unify<N: KernelLanes>(by_shape: &mut HashMap<(u64, Option<Region>), AsmKernel<N>>, threads: usize) -> Result<()> {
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
    let templates: usize = by_shape.values().map(|k| k.acc_templates.len()).sum();
    let bodies: usize = by_shape.values().map(|k| k.bodies.len()).sum();
    let fused: usize = by_shape.values().map(|k| k.fused_nodes).sum();
    // Per kernel, largest first, for the build report.
    let mut per_shape: Vec<(usize, u8, usize, usize, String, String, String)> = by_shape
        .iter()
        .map(|((_, key), k)| {
            let first = k.bodies.first().map(|b| b.splits.clone()).unwrap_or_default();
            let enumerated = (0..k.forks as usize).filter(|&d| k.bodies.iter().any(|b| b.splits.get(d) != first.get(d))).count();
            let region = key.map_or("-".to_string(), |r| format!("({},{})", r.ix, r.iy));
            (k.bodies.len(), k.forks, enumerated, k.fused_nodes, format!("{:.1} MB", k.compiled.frame_bytes as f64 / 1048576.0), region, k.compiled.sym.clone())
        })
        .collect();
    per_shape.sort_unstable_by(|a, b| b.0.cmp(&a.0).then_with(|| a.5.cmp(&b.5)));
    per_shape.truncate(12);
    eprintln!(
        "[asm build] {} output shapes over {templates} outcome templates; {widened} template cells widened uniform -> typed by the union ({:.2} per template); {bodies} bodies, {fused} fused nodes over {} input shapes; largest kernels (bodies, forks, forks enumerated, fused nodes, frame, region): {:?}",
        unions.len(),
        widened as f64 / templates.max(1) as f64,
        by_shape.len(),
        per_shape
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
    // Per outcome with a body: its union's row buffer and each cell's column there.
    let mut protos: Vec<Option<(crate::storage::unit::RowBuf<N>, Vec<Option<usize>>)>> = (0..kernel.acc_templates.len()).map(|_| None).collect();
    let mut body_cols = Vec::with_capacity(kernel.bodies.len());
    for b in &kernel.bodies {
        let t = &kernel.acc_templates[b.outcome];
        let (proto, col_of) = protos[b.outcome].get_or_insert_with(|| {
            let proto = crate::storage::unit::RowBuf::new(&t.union);
            let mut col_of = vec![None; t.union.cols.len()];
            for (ci, (cell, _)) in proto.cols.iter().enumerate() {
                col_of[*cell] = Some(ci);
            }
            (proto, col_of)
        });
        body_cols.push(BodyCols::of(b, proto, col_of, &t.own)?);
    }
    kernel.body_cols = body_cols;
    Ok(kernel.acc_templates.iter().map(|t| t.union.cols.iter().zip(t.own.cols.iter()).filter(|(u, o)| !matches!(u, ColRepr::Uniform(_)) && matches!(o, ColRepr::Uniform(_))).count()).sum())
}

/// A KERNEL AS ITS BUILD LEFT IT: what tracing, lowering and assembling
/// one (shape, region) made, as plain data; `AsmKernel::of` makes the
/// rest, alike for a fresh build and a cached one (`compiled::cache`).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub(crate) struct Recipe<N: Arithmetic> {
    pub(crate) shape: u64,
    pub(crate) region: Option<Region>,
    pub(crate) compiled: Compiled,
    pub(crate) forks: u8,
    pub(crate) fused_nodes: usize,
    /// Per root slot: does it read the canonical output unknown
    /// (`AsmField::may_unknown`)?
    pub(crate) may_unknown: Vec<bool>,
    pub(crate) bodies: Vec<BodySlots>,
    /// Per outcome, its rows' template (`AccTemplate::own`).
    pub(crate) outcomes: Vec<Outcome<N>>,
}

/// A fused body's roots as output slots (`Compiled::root_offsets`'
/// indices).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct BodySlots {
    outcome: usize,
    splits: Vec<u8>,
    /// Per stored field, its cell and slot.
    fields: Vec<(u32, u32)>,
    error: u32,
    live: u32,
    /// The transfer roots' slots (`ArcRoots::nodes`' order), and `fin`.
    arc: ([u32; 2 * crate::transpile::kernel::AxisRoots::N], bool),
}

/// An outcome's rows' template as a recipe keeps it (`Template` but its
/// shape as cells and globals, interned when loaded, and its room the
/// kernel's): per cell a column, a field's typed, or uniform where every row
/// holds one value (`OutField::uniform`, the buttons' unknown), a non-value
/// cell's the traced outcome's.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
#[serde(bound = "")]
pub(crate) struct Outcome<N: Arithmetic> {
    cells: Vec<celeste_engine::shape::Cell>,
    globals: Vec<u32>,
    cols: Vec<ColRepr<N>>,
}

impl<N: Arithmetic> Outcome<N> {
    /// Outcome `oi` of a lowered frame's.
    fn of<A: KernelLanes>(r: &crate::trace::lower::LoweredFrame<A>, oi: usize) -> Outcome<A> {
        // Canonical: `block::skeleton` ends in `Rt2::canonicalize_ids`. A
        // pointer is the shape's, every other value the fields'.
        let out = &r.frame.outs[oi].rt2;
        let mut cols: Vec<ColRepr<A>> = out.cols.iter().map(|c| ColRepr::Uniform(if let Col::U(AV::Ptr(t)) = c { AV::Ptr(*t) } else { AV::Nil })).collect();
        for f in &r.bound.outcomes[oi].fields {
            cols[f.cell as usize] = match f.uniform {
                Some(av) => ColRepr::Uniform(av),
                None => typed(f.ty),
            };
        }
        for &cell in &r.frame.outs[oi].ubool_cells {
            cols[cell as usize] = ColRepr::Uniform(AV::UBool);
        }
        Outcome { cells: out.cells().to_vec(), globals: out.shape.globals().to_vec(), cols }
    }

    /// The template, in `room`.
    fn template(&self, room: &'static Room) -> Template<N> {
        let shape = celeste_engine::shape::Shape::intern(self.cells.clone(), self.globals.clone());
        Template { shape, strings: celeste_engine::runtime2::static_strings(), room, cols: self.cols.clone().into_boxed_slice() }
    }
}

impl<N: Arithmetic> AccTemplate<N> {
    /// The accumulator of template `own`: its shape's layout, its key laid
    /// out as the shape declares under the update classes `lag`
    /// (`widening::key_deps`), and the key's uniform fields (every value
    /// cell uniform here, at its widened value, by its role: a follower's
    /// among `uniform_follow`).
    fn of(own: Template<N>, lag: &celeste_engine::widening::ClockLag) -> Result<AccTemplate<N>> {
        let shape_hash = own.shape_hash();
        let layout = std::sync::Arc::new(Layout::of(&own.empty(), lag));
        anyhow::ensure!(layout.deps().len() <= emit::MAX_DEPS, "shape {shape_hash:#x}: {} key dependencies, past the emission's {}", layout.deps().len(), emit::MAX_DEPS);
        let (mut uniform, mut uniform_follow) = (Vec::new(), Vec::new());
        for c in layout.value_cells() {
            let ColRepr::Uniform(v) = own.cols[c as usize] else { continue };
            match layout.role(c) {
                // The followers are no dictionary's: theirs is the record by leader.
                KeyRole::Follower { dep, slot } => uniform_follow.push((dep as u32, slot as u32, c, layout.code(c, v))),
                _ => uniform.push((c, layout.code(c, v))),
            }
        }
        Ok(AccTemplate { shape_hash, uniform, uniform_follow, layout, union: std::sync::Arc::new(own.clone()), own })
    }
}

/// A lowered frame's OUTPUT SLOTS: one per DISTINCT root node of its
/// bodies, numbered by first appearance in their roots in the kernel's
/// order (`Roots::flat`); and each root's slot.
pub(crate) fn root_slots(bodies: &[crate::transpile::kernel::Body]) -> (Vec<crate::transpile::graph::NodeId>, HashMap<crate::transpile::graph::NodeId, u32>) {
    let mut flat_roots = Vec::new();
    let mut slot_of = HashMap::new();
    for n in bodies.iter().flat_map(|b| b.roots.flat()) {
        slot_of.entry(n).or_insert_with(|| {
            flat_roots.push(n);
            flat_roots.len() as u32 - 1
        });
    }
    (flat_roots, slot_of)
}

/// The symbol of the kernel of shape `shape` built from the set's `si`-th
/// lowered frame (a shape's region kernels are several frames).
pub(crate) fn kernel_sym(shape: u64, si: usize) -> String {
    format!("kernel_k{shape:016x}_{si}")
}

/// Build ONE lowered frame (the set's `si`-th; `llc` + dlopen) as kernel
/// `key`'s recipe, its loaded code and `llc`'s seconds.
fn build_one_shape<N: KernelLanes>(
    r: &crate::trace::lower::LoweredFrame<N>,
    key: (u64, Option<Region>),
    si: usize,
) -> Result<(Recipe<N>, Loaded, f64)> {
    use crate::transpile::graph::NodeId;
    let shape = key.0;
    let (fused, bodies) = (&r.lowered.fused, &r.lowered.bodies);
    let (flat_roots, slot_of) = root_slots(bodies);
    let slot = |n: NodeId| slot_of[&n];
    let (compiled, loaded, llc) = crate::transpile::asm::compile_and_load(fused, &flat_roots, &kernel_sym(shape, si)).with_context(|| format!("assembling shape {si} (hash {shape:#x}, region {:?}: {} fused nodes, {} bodies)", key.1, fused.len(), bodies.len()))?;
    // Which fused nodes read the canonical output unknown (`may_unknown`).
    let reads_unknown_output: Vec<bool> = {
        let mut out = vec![false; fused.len()];
        for n in 0..fused.len() {
            let node = fused.get(n as NodeId);
            out[n] = node.op == crate::transpile::graph::Op::UnknownBool(crate::transpile::graph::Unknown::Output) || node.args.iter().any(|a| out[*a as usize]);
        }
        out
    };
    let mut slots = Vec::with_capacity(bodies.len());
    for b in bodies {
        let outcome = &r.bound.outcomes[b.outcome];
        anyhow::ensure!(
            outcome.fields.len() == b.roots.fields.len(),
            "shape {si} outcome {}: {} outputs vs {} field roots",
            b.outcome,
            outcome.fields.len(),
            b.roots.fields.len()
        );
        // Every body computes its transfer (the rotation graph needs it).
        let a = b.roots.arc.ok_or_else(|| anyhow::anyhow!("shape {si} outcome {}: no transfer roots", b.outcome))?;
        slots.push(BodySlots {
            outcome: b.outcome,
            splits: b.splits.clone(),
            fields: outcome.fields.iter().zip(&b.roots.fields).map(|(f, &n)| (f.cell, slot(n))).collect(),
            error: slot(b.roots.error),
            live: slot(b.roots.live),
            arc: (a.nodes().map(slot), a.fin),
        });
    }
    let recipe = Recipe {
        shape,
        region: key.1,
        compiled,
        forks: r.bound.forks,
        fused_nodes: fused.len(),
        may_unknown: flat_roots.iter().map(|n| reads_unknown_output[*n as usize]).collect(),
        bodies: slots,
        outcomes: (0..r.bound.outcomes.len()).map(|oi| Outcome::<N>::of(r, oi)).collect(),
    };
    Ok((recipe, loaded, llc))
}

impl<N: KernelLanes> AsmKernel<N> {
    /// The kernel of `recipe`, its code `loaded`, in `room` under the
    /// clocks' update classes `lag`: its accumulator templates, its
    /// bodies on their slots with what each reads at emission
    /// (`emit::Plan`), the earlier bodies each repeats.
    fn of(recipe: Recipe<N>, loaded: Loaded, room: &'static Room, lag: &celeste_engine::widening::ClockLag) -> Result<AsmKernel<N>> {
        let Recipe { shape: recipe_shape, compiled, forks, fused_nodes, may_unknown, bodies, outcomes, .. } = recipe;
        let acc_templates: Vec<AccTemplate<N>> = outcomes.iter().map(|o| AccTemplate::of(o.template(room), lag)).collect::<Result<_>>()?;
        let off = |s: u32| compiled.root_offsets[s as usize] as usize;
        let kind = |s: u32| compiled.root_kinds[s as usize];
        let mut asm_bodies = Vec::with_capacity(bodies.len());
        // What each body reads at emission (`emit::Plan`).
        let mut reads = Vec::with_capacity(bodies.len());
        for b in bodies {
            let t = &acc_templates[b.outcome];
            let fields = b.fields.iter().map(|&(cell, s)| AsmField { cell: cell as usize, off: off(s), kind: kind(s), may_unknown: may_unknown[s as usize] }).collect();
            // A uniform field is the key's constant prefix, not a per-lane
            // field; the FOLLOWERS (`exact::Deps`) are checked, not keyed.
            // A number stored `[v, v]` keys as the number.
            let (mut key_fields, mut follow_fields) = (Vec::new(), Vec::new());
            for &(cell, s) in b.fields.iter().filter(|(cell, _)| !matches!(t.own.cols[*cell as usize], ColRepr::Uniform(_))) {
                let role = t.layout.role(cell);
                let f = KeyField::new(cell, off(s), kind(s), role)?;
                match role {
                    KeyRole::Follower { dep, slot } => follow_fields.push((f, dep as u32, slot as u32)),
                    _ => key_fields.push(f),
                }
            }
            // By cell: a row's missing codes are merged from them
            // (`emit::miss_key`).
            key_fields.sort_unstable_by_key(|f| f.cell);
            follow_fields.sort_unstable_by_key(|f| f.0.cell);
            // Every follower, and its leader, is per-row or uniform in each
            // outcome (else a row's follower would go unchecked).
            for &c in t.layout.deps().iter().flat_map(|d| std::iter::once(&d.leader).chain(&d.followers)) {
                let seen = key_fields.iter().any(|f: &KeyField| f.cell == c) || follow_fields.iter().any(|f| f.0.cell == c) || t.uniform.iter().any(|u| u.0 == c) || t.uniform_follow.iter().any(|u| u.2 == c);
                anyhow::ensure!(seen, "shape {:#x} outcome {}: the key dependency's cell {c} is neither per-row nor uniform: it would go unchecked", recipe_shape, b.outcome);
            }
            let leaders: Vec<u32> = t.layout.deps().iter().map(|d| d.leader).collect();
            let arc = ArcSlots { roots: b.arc.0.map(|s| (off(s), kind(s))), fin: b.arc.1 };
            asm_bodies.push(AsmBody { outcome: b.outcome, splits: b.splits, fields, error_off: off(b.error), live_off: off(b.live), dup_refs: Vec::new() });
            reads.push(emit::BodyReads { outcome: b.outcome, shape: t.shape_hash, key_fields, follow_fields, leaders, arc, pos: None });
        }
        for (b, rd) in asm_bodies.iter().zip(reads.iter_mut()) {
            rd.pos = pos_sources(&acc_templates[b.outcome].own, &b.fields)?;
        }
        // ALIKE outcomes: one shape and one key prefix (the uniform fields and
        // followers), so their rows agree where their fields do.
        let alike: Vec<Vec<bool>> = acc_templates.iter().map(|a| acc_templates.iter().map(|b| a.shape_hash == b.shape_hash && a.uniform == b.uniform && a.uniform_follow == b.uniform_follow).collect()).collect();
        let dup_pairs = dup_refs(&mut asm_bodies, &reads, &alike);
        let plan = emit::Plan::of(&reads);
        Ok(AsmKernel {
            loaded,
            compiled,
            bodies: asm_bodies,
            dup_pairs,
            plan,
            acc_templates,
            forks,
            body_cols: Vec::new(),
            fused_nodes,
            room,
        })
    }
}

/// Every body's `dup_refs`: the earlier bodies of its outcome one fork away,
/// with the root slots to compare on a lane; and every earlier body of an
/// ALIKE outcome (`alike[a][b]`: one shape and one key prefix, the uniform
/// fields and followers) that emits from the very SAME slots - fields and transfer - so
/// on every lane both take it emits the same row, edge and transfer: proven
/// here, nothing to compare. The jump buffer makes those: widened, a
/// released button may jump too, so a press and no press reach the same
/// successors as different outcomes (plans/correctness.md C7; one ref with
/// a slot to compare costs more than the emission it saves). Every root
/// slot is compared (key fields and position sources are fields); differing
/// kinds are no ref.
///
/// The pairs are checked only among CANDIDATES, a superset of the refs
/// (all pairs was quadratic: three quarters of room (3,0)'s cache hit):
/// per place, the bodies of one outcome whose splits agree everywhere else,
/// and the bodies of alike outcomes with the same fields and transfer slots.
fn dup_refs(bodies: &mut [AsmBody], reads: &[emit::BodyReads], alike: &[Vec<bool>]) -> DupPairs {
    let mut ids = DupPairs::default();
    // `alike` is equality of (shape, key prefix): an outcome's class is its
    // first alike outcome.
    let class: Vec<usize> = alike.iter().map(|row| row.iter().position(|&x| x).unwrap_or(usize::MAX)).collect();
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
        let refs = cands.into_iter().filter_map(|i| dup_ref(i, &bodies[i], b, &reads[i].arc, &reads[j].arc, alike, &mut ids)).collect();
        bodies[j].dup_refs = refs;
    }
    ids
}

/// Earlier body `i` (`a`) as body `b`'s dup ref (`dup_refs`), if it is one.
fn dup_ref(i: usize, a: &AsmBody, b: &AsmBody, aa: &ArcSlots, ab: &ArcSlots, alike: &[Vec<bool>], ids: &mut DupPairs) -> Option<DupRef> {
    if !alike[a.outcome][b.outcome] || a.splits.len() != b.splits.len() || aa.fin != ab.fin {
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
    Some(DupRef { body: i, pairs: pairs.into_iter().map(|p| ids.id(p)).collect() })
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

/// An arithmetic's resident kernel set and the run it was built under.
pub type Resident<N> = Option<(crate::settings::Run, std::sync::Arc<Registry<N>>)>;

/// `run`'s kernel set, built on first use. ONE set an arithmetic is
/// resident (GBs), keyed on the run it was built under: another run
/// replaces it; callers hold theirs by `Arc`.
pub(crate) fn registry<N: KernelLanes>(run: &crate::settings::Run) -> std::sync::Arc<Registry<N>> {
    let mut set = N::resident().lock().unwrap();
    match &*set {
        Some((k, r)) if k == run => r.clone(),
        _ => {
            *set = None;
            let built = std::sync::Arc::new(build_registry_for_level::<N>(run));
            *set = Some((run.clone(), built.clone()));
            built
        }
    }
}

/// THE KERNEL BUILD'S PURGE DELAY: immediate purges cost the build a third
/// of its walk in TLB shootdowns, so purges wait a second while any build runs.
struct BuildPurgeDelay;

/// Builds in progress, and the purge delay they found.
static BUILDS: std::sync::Mutex<(usize, std::os::raw::c_long)> = std::sync::Mutex::new((0, 0));

impl BuildPurgeDelay {
    fn start() -> BuildPurgeDelay {
        let mut b = BUILDS.lock().unwrap();
        if b.0 == 0 {
            // SAFETY: a plain option read, mimalloc's documented API.
            let before = unsafe { libmimalloc_sys::mi_option_get(super::MI_OPTION_PURGE_DELAY) };
            b.1 = before;
            if (0..1000).contains(&before) {
                super::set_purge_delay(1000);
            }
        }
        b.0 += 1;
        BuildPurgeDelay
    }
}

impl Drop for BuildPurgeDelay {
    fn drop(&mut self) {
        let mut b = BUILDS.lock().unwrap();
        b.0 -= 1;
        if b.0 == 0 {
            super::set_purge_delay(b.1);
            // Purge what the (exited) builder threads freed under the delay.
            crate::par::collect_freed();
        }
    }
}

/// A KERNEL SET'S START-UP (the `[asm build]` lines'): a cache hit's load,
/// or a build's tracing (the lattice walk, tracing and lowering every
/// start-room shape) and assembly (`pool_s` its kernels' pool on
/// `workers`, each kernel's LLVM IR through `llc`, `as` and `ld` and its
/// `AsmKernel` made; then `unify` and the cache's store); its kernels,
/// their fused nodes summed, the largest kernels' (a log lists the largest
/// by bodies, a build every one), and a build's per kernel fused nodes and
/// wall. `wall_s`: the whole, a sample's to its build thread's end.
#[derive(Clone, Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct KernelSet {
    pub hit: bool,
    pub load_s: f64,
    pub trace_s: f64,
    pub assemble_s: f64,
    pub pool_s: f64,
    pub wall_s: f64,
    pub workers: usize,
    pub kernels: u64,
    pub fused: u64,
    pub largest: Vec<u64>,
    pub walls: Vec<(usize, f64)>,
}

/// THE START-UP OF `run`'S KERNEL SET as a search pays it (`estimate run
/// --startup`'s sample): built cold into a scratch kernel cache, as a miss
/// builds and stores it, then loaded back from it, as a hit; each timed
/// whole, its build thread's end (the purge after it) included.
pub(crate) fn startup_sample<N: KernelLanes>(run: &crate::settings::Run) -> Result<(KernelSet, KernelSet)> {
    let root = std::path::PathBuf::from(format!("/var/tmp/celeste-estimate-kernels-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    let timed = || -> Result<KernelSet> {
        let t = std::time::Instant::now();
        let mut set = build_on_thread::<N>(run, Some(super::cache::Store::at(&root)))?.set;
        set.wall_s = t.elapsed().as_secs_f64();
        if set.hit {
            set.load_s = set.wall_s;
        }
        Ok(set)
    };
    let (cold, hit) = (timed(), timed());
    let _ = std::fs::remove_dir_all(&root);
    let (cold, hit) = (cold?, hit?);
    anyhow::ensure!(!cold.hit && hit.hit, "the start-up sample: a build then a load from {}, not {} then {}", root.display(), cold.hit, hit.hit);
    Ok((cold, hit))
}

/// A registry built on its own big-stack thread under the build's purge
/// delay, through the kernel cache `store` (none: built).
fn build_on_thread<N: KernelLanes>(run: &crate::settings::Run, store: Option<super::cache::Store>) -> Result<Registry<N>> {
    let _purge = BuildPurgeDelay::start();
    let run = run.clone();
    std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(move || Registry::<N>::build_with(&run, store.as_ref()))
        .expect("spawn asm-kernel builder")
        .join()
        .map_err(|_| anyhow::anyhow!("the kernel builder panicked"))?
}

fn build_registry_for_level<N: KernelLanes>(run: &crate::settings::Run) -> Registry<N> {
    let level = run.level;
    match run.settings.region_grid() {
        Some(g) => eprintln!("[region] kernels keyed on a {} px grid, player speed asserted within [-{}, {}] px", g.px, g.speed, g.speed),
        None => eprintln!("[region] no region key (--region off)"),
    }
    match build_on_thread::<N>(run, Some(super::cache::Store::default())) {
        Ok(reg) => {
            eprintln!("ASM kernels ENABLED ({level}, {}): {} start-room shapes assembled", N::NAME, reg.len());
            reg
        }
        Err(e) => panic!("building ASM kernels for {level}: {e:#}"),
    }
}

#[cfg(test)]
mod tests {
    use crate::trace::walk::RegionGrid;
    use crate::transpile::asm::OverBudget;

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
}
