//! THE CONCRETE STEP'S STAGES (`rewrite estimate probe --stages`): wall
//! time and calls per stage of a reference step, per thread, summed on
//! `flush`. Off unless `enable`d: a disabled timer is one relaxed load.

use std::cell::RefCell;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::Instant;

macro_rules! stages {
    ($($name:ident),* $(,)?) => {
        /// A stage (timed) or a count (`n_`, counted only).
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        #[allow(non_camel_case_types)]
        pub enum St { $($name),* }
        pub const NAMES: &[&str] = &[$(stringify!($name)),*];
    };
}

stages! {
    // `ReferenceEngine::step_reads`: the block into the interpreter's
    // heap, each fork path's copy of it, the interpreter, the leaves into
    // blocks (`trace::block::to_rt2`'s walk, canonical renumbering and its
    // shape's interning, strings, topology check), the heaps freed.
    from_block,
    path_clone,
    exec,
    materialize,
    to_block_convert,
    to_block_canonical_ids,
    to_block_intern,
    to_block_strings,
    to_block_topology,
    drop_leaves,
    drop_state,
    // `concrete::expand`: per successor its cell, the win test, its identity.
    cells,
    wins_of,
    exact_rows,
    frame_reads,
    expand,
    // Counts: input classes run, interpreter paths (and those that raised),
    // successors.
    n_classes,
    n_paths,
    n_raised_paths,
    n_leaves,
}

pub const N: usize = NAMES.len();

static ON: AtomicBool = AtomicBool::new(false);
static NS: [AtomicU64; N] = [const { AtomicU64::new(0) }; N];
static CALLS: [AtomicU64; N] = [const { AtomicU64::new(0) }; N];

thread_local! {
    static ACC: RefCell<([u64; N], [u64; N])> = const { RefCell::new(([0; N], [0; N])) };
    /// The stages running, innermost last (a shape interned inside
    /// `to_block_canonical_ids` is told apart: `Shape::intern`).
    static CTX: RefCell<Vec<St>> = const { RefCell::new(Vec::new()) };
}

pub fn enable() {
    ON.store(true, Ordering::Relaxed);
}

#[inline]
pub fn on() -> bool {
    ON.load(Ordering::Relaxed)
}

fn add(s: St, ns: u64, calls: u64) {
    ACC.with(|a| {
        let mut a = a.borrow_mut();
        a.0[s as usize] += ns;
        a.1[s as usize] += calls;
    });
}

/// Count `n` of `s`.
#[inline]
pub fn count(s: St, n: u64) {
    if on() {
        add(s, 0, n);
    }
}

/// A stage's clock, started (`None`: off); `stop` adds it.
#[inline]
pub fn start() -> Option<Instant> {
    on().then(Instant::now)
}

#[inline]
pub fn stop(s: St, t: Option<Instant>) {
    if let Some(t) = t {
        add(s, t.elapsed().as_nanos() as u64, 1);
    }
}

/// `f` timed as stage `s`.
#[inline]
pub fn time<T>(s: St, f: impl FnOnce() -> T) -> T {
    if !on() {
        return f();
    }
    CTX.with(|c| c.borrow_mut().push(s));
    let t = start();
    let r = f();
    stop(s, t);
    CTX.with(|c| c.borrow_mut().pop());
    r
}

/// The innermost stage running (`None`: none, or off).
pub fn current() -> Option<St> {
    if !on() {
        return None;
    }
    CTX.with(|c| c.borrow().last().copied())
}

/// This thread's sums into the process's (at the end of a worker's task).
pub fn flush() {
    if !on() {
        return;
    }
    ACC.with(|a| {
        let mut a = a.borrow_mut();
        for k in 0..N {
            NS[k].fetch_add(a.0[k], Ordering::Relaxed);
            CALLS[k].fetch_add(a.1[k], Ordering::Relaxed);
        }
        *a = ([0; N], [0; N]);
    });
}

/// The process's sums (ns, calls) since the last `take`; every worker
/// flushed first.
pub fn take() -> ([u64; N], [u64; N]) {
    (std::array::from_fn(|k| NS[k].swap(0, Ordering::Relaxed)), std::array::from_fn(|k| CALLS[k].swap(0, Ordering::Relaxed)))
}

/// Every stage with time or calls: `name ms/calls` (a count: `name n`).
pub fn line(t: &([u64; N], [u64; N])) -> String {
    (0..N).filter(|&k| t.0[k] != 0 || t.1[k] != 0).map(|k| if t.0[k] == 0 { format!("{} {}", NAMES[k], t.1[k]) } else { format!("{} {:.1}ms/{}", NAMES[k], t.0[k] as f64 / 1e6, t.1[k]) }).collect::<Vec<_>>().join(" ")
}
