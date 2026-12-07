//! A KERNEL of a start room (`registry`: the set of them), an AVX-512 function
//! of one (shape, region) and the metadata its rows need: a block's lanes run in
//! 16-lane slices, each body's `live` ones emitted at the boundary (`emit`) but
//! where an earlier body emits alike (`dups`), and a lane in error FATAL
//! (`AsmKernel::declined`).

use std::os::raw::c_void;
use std::sync::Arc;

use anyhow::Result;

use celeste_core::arith::Arithmetic;
use celeste_core::room::Room;
use celeste_engine::exact::Code;
use celeste_engine::runtime2::{Col, ColRepr, Rt2, Template, AV};
use celeste_engine::shape::{KeyRole, Layout};
use celeste_tracer::recipe::Recipe;

use crate::storage::stats::S;
use crate::storage::unit::{RowBuf, UnitSink};
use crate::transpile::asm::{AsmCtx, CollisionEnv, Compiled, Loaded};
use crate::transpile::gates::{Gate, Gates};
use crate::transpile::graph::Ty;

mod dups;
mod emit;
mod lanes;
mod registry;
use dups::{DupMemo, DupRefs};
use emit::{ArcSlots, KeyField, KeyRead, Member, PartKey, PosSrc};
pub(crate) use emit::{RawWords, RAW_WORDS};
pub use lanes::KernelLanes;
pub(crate) use registry::{cold_build_s, ir_digest, lowered, members};
pub use registry::{bench_build, KernelCost, KernelSet, Registry};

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
    /// dead one): `DupRefs`' "one fork away".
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

thread_local! {
    /// The thread's slots for the error's logic, whatever the kernel.
    static MASKS: std::cell::Cell<Vec<Masks>> = const { std::cell::Cell::new(Vec::new()) };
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
    /// every row holds one value (`OutField::uniform`, the buttons' unknown).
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
    /// Its id, never another kernel's in this process (an address is: a
    /// level's kernels are freed, the next level's may be made there, and the
    /// pool's threads, with their `Scratch`, live on).
    id: u64,
    /// Alive while the kernel is (`Scratch::alive`).
    alive: Arc<()>,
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
    fn run(&self, chunk: &Rt2<N>, lanes: &[usize], sink: &mut UnitSink<N>) -> bool {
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
        let mut masks = MASKS.take();
        masks.resize(masks.len().max(self.error.slots as usize), Masks([0; SLICES]));
        // (A lane in error is emitted before it is found: the run ends there.)
        let ok = lanes.chunks(16 * SLICES).all(|batch| {
            for (s, part) in batch.chunks(16).enumerate() {
                self.run_slice(chunk, &inputs, part, (s, &mut masks), &mut sc, sink);
            }
            let t = sink.stats.tick_start();
            let declined = self.declined(&mut masks);
            sink.stats.tick(S::PhKernel, t);
            // Only expanded lanes reach a slice: an unexpanded row's (an exit,
            // a lost berry) error would be no decline.
            let first = batch.chunks(16).zip(declined.0).find(|(part, m)| m & valid(part) != 0);
            first.inspect(|(part, m)| self.report_decline(chunk, part, m & valid(part), sink)).is_none()
        });
        sc.put_back();
        MASKS.set(masks);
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
        for &(gate, to) in &self.error.gates {
            let at = |i: u32| &masks[i as usize].0;
            let m = match gate {
                Gate::And(x, y) => std::array::from_fn(|s| at(x)[s] & at(y)[s]),
                Gate::Or(x, y) => std::array::from_fn(|s| at(x)[s] | at(y)[s]),
                Gate::Not(x) => at(x).map(|m| !m),
                Gate::Every => [u16::MAX; SLICES],
            };
            masks[to as usize] = Masks(m);
        }
        self.error.declines.map_or(Masks([0; SLICES]), |d| masks[d as usize])
    }

    /// Run ONE slice of up to 16 lanes (of any id groups), its batch's `s`-th:
    /// the kernel, its error's leaves kept (`declined`), each body's lanes
    /// (`live`, less those an earlier body emits identically), then their
    /// EMISSION (`emit`).
    fn run_slice(&self, chunk: &Rt2<N>, inputs: &[Input<N>], lanes: &[usize], (s, masks): (usize, &mut [Masks]), sc: &mut Scratch<N>, sink: &mut UnitSink<N>) {
        let t_setup = sink.stats.tick_start();
        let n = lanes.len();
        debug_assert!((1..=16).contains(&n));
        let env = CollisionEnv { room: chunk.room };
        let ctx = AsmCtx::<N>::new(&env as *const CollisionEnv as *const c_void);
        let Scratch { inbuf, outbuf, takes, parts, dups, tuples, .. } = sc;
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
        self.dups.begin(dups);
        takes.clear();
        for (bi, body) in self.bodies.iter().enumerate() {
            // A tri-state mask, read where it MAY hold: an unknown `live` is
            // live. Emitting over-approximates (sound, the concrete search
            // refutes) where dropping loses successors. (An unknown `error` is
            // a decline: strict.)
            let live = N::may(outbuf, ohalf, body.live_off) & valid;
            let take = self.dups.left::<N>(bi, live, dups, outbuf, ohalf);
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
    fn report_decline(&self, chunk: &Rt2<N>, lanes: &[usize], declined: u16, sink: &UnitSink<N>) {
        let mut rows = String::new();
        for i in crate::storage::unit::lanes_of(declined) {
            let lane = lanes[i];
            rows.push_str(&format!("lane {lane} (state {}):", sink.state_of(lane).show()));
            for obj in chunk.player_objects() {
                for f in [["rem", "x"], ["rem", "y"], ["spd", "x"], ["spd", "y"]] {
                    if let Some(c) = chunk.slot(Some(obj), &f) {
                        rows.push_str(&format!(" {}={:?}", f.join("."), chunk.cols[c as usize].at(lane)));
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
    /// The kernel's id.
    kernel: u64,
    /// Dead once the kernel is dropped: the thread drops its scratch when it
    /// next makes one.
    alive: std::sync::Weak<()>,
    inbuf: Vec<u8>,
    outbuf: Vec<u8>,
    /// The bodies taking lanes of this slice, and the lanes.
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
        let (_, (ib, ob)) = k.halves();
        N::scratch().with(|c| {
            let mut c = c.borrow_mut();
            match c.iter().position(|s| s.kernel == k.id) {
                Some(i) => c.swap_remove(i),
                None => {
                    c.retain(|s| s.alive.strong_count() > 0);
                    Scratch {
                        kernel: k.id,
                        alive: Arc::downgrade(&k.alive),
                        inbuf: vec![0u8; ib],
                        outbuf: vec![0u8; ob],
                        takes: Vec::new(),
                        dups: DupMemo::default(),
                        parts: (0..k.acc_templates.len()).map(|_| (0, PartKey::default())).collect(),
                        tuples: emit::Tuples::default(),
                    }
                }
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
    fn push_row(&self, rows: &mut RowBuf<N>, buf: &[u8], half: usize, i: usize, key: (u64, u64), cell: u32) {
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
        let dups = DupRefs::of(&asm_bodies, &reads, &class);
        let plan = emit::Plan::of(&reads);
        static IDS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let id = IDS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        Ok(AsmKernel { id, alive: Arc::new(()), loaded, compiled, bodies: asm_bodies, error, dups, plan, acc_templates, body_cols: Vec::new(), fused_nodes, room })
    }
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

#[cfg(test)]
mod tests {
    use super::registry::over_budget_advice;
    use super::*;
    use crate::abstraction::Level;
    use crate::settings::{Run, Settings};
    use crate::trace::walk::{Region, RegionGrid};
    use crate::transpile::asm::{compile, OverBudget, Read, Root};
    use celeste_core::pico8_num::Pico8Num as P8;

    /// A kernel refused for its size names the grid that makes it smaller,
    /// or says there is none; any other error passes unchanged.
    #[test]
    fn a_refused_kernel_names_the_finer_grid() {
        let refused = |grid| format!("{:#}", over_budget_advice(anyhow::Error::from(OverBudget { live: 600_000 }).context("assembling shape 79"), grid));
        let at16 = refused(Some(RegionGrid { px: 16, speed: 6 }));
        assert!(at16.contains("`--region 8,6`") && at16.contains("600000 live LLVM instructions"), "{at16}");
        assert!(refused(Some(RegionGrid { px: 8, speed: 6 })).contains("no finer one"));
        let other = over_budget_advice(anyhow::anyhow!("llc failed"), Some(RegionGrid { px: 16, speed: 6 }));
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
                    let mut view = row.clone();
                    view.widen_to(run.level);
                    reached.entry((row.shape_hash(), region)).or_default().push(view.cols.iter().map(|c| c.at(0)).collect());
                }
            }
            let refs = lowered::<P8>(&run).expect("lowered");
            let kernels = Registry::<P8>::build_on_thread(&run, crate::compiled::cache::Store::default()).expect("the kernels").kernels;
            let (mut ran, mut declined, mut taken) = (0, 0, 0);
            for (key, rows) in reached {
                let (Some(k), Some(f)) = (kernels.get(&key), refs.iter().find(|f| f.node == key)) else { continue };
                ran += 1;
                let may = |node| Root { node, read: Read::May };
                let roots: Vec<Root> = f.bodies.iter().flat_map(|b| [may(b.roots.live), may(b.roots.error)]).collect();
                let (c, l) = crate::compiled::asm_tests::load(compile(&f.fused, &roots, "bodies").expect("compiled"), "bodies");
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
                    let mut masks = vec![Masks([0x5555; SLICES]); k.error.slots as usize];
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
