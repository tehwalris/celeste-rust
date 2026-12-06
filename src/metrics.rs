//! The process's memory: its resident set, its peak, the live heap
//! (`Counting`) and the `[mem]` line at a phase boundary.

use std::time::Duration;

fn status_gb(field: &str) -> f64 {
    std::fs::read_to_string("/proc/self/status")
        .ok()
        .and_then(|s| {
            s.lines()
                .find(|l| l.starts_with(field))
                .and_then(|l| l.split_whitespace().nth(1)?.parse::<f64>().ok())
        })
        .map_or(0.0, |kb| kb / 1e6)
}

/// The process's current ANONYMOUS resident set (`RssAnon`), in GB: the
/// heap, what a memory cap is about. Not `VmRSS`, which counts mmapped files
/// the kernel reclaims first.
pub fn current_rss_gb() -> f64 {
    status_gb("RssAnon:")
}

/// The process's file-backed resident pages (`RssFile`), in GB.
pub fn current_file_rss_gb() -> f64 {
    status_gb("RssFile:")
}

/// This process's peak resident set (`VmHWM`, anonymous + file), in GB.
pub fn peak_rss_gb() -> f64 {
    status_gb("VmHWM:")
}

/// PEAKS sampled since a reset: the highest `RssAnon` and LIVE heap
/// (`live_heap_gb`), in KB.
struct Peaks {
    anon: std::sync::atomic::AtomicU64,
    live: std::sync::atomic::AtomicU64,
}

impl Peaks {
    const fn new() -> Peaks {
        Peaks { anon: std::sync::atomic::AtomicU64::new(0), live: std::sync::atomic::AtomicU64::new(0) }
    }
    fn raise(&self, anon: f64, live: f64) {
        self.anon.fetch_max((anon * 1e6) as u64, std::sync::atomic::Ordering::Relaxed);
        self.live.fetch_max((live.max(0.0) * 1e6) as u64, std::sync::atomic::Ordering::Relaxed);
    }
    /// The peaks so far (GB, at least `anon` and `live`, the values now),
    /// reset to those.
    fn reset(&self, anon: f64, live: f64) -> (f64, f64) {
        let take = |a: &std::sync::atomic::AtomicU64, v: f64| (a.swap((v.max(0.0) * 1e6) as u64, std::sync::atomic::Ordering::Relaxed) as f64 / 1e6).max(v);
        (take(&self.anon, anon), take(&self.live, live))
    }
}

/// The peaks since the last `mem_phase`, and since the last `span_start`.
static PHASE: Peaks = Peaks::new();
static SPAN: Peaks = Peaks::new();

/// A global allocator that COUNTS the bytes its allocations hold (the
/// binaries wrap mimalloc in it): the LIVE heap, against which the resident
/// set shows what the allocator keeps besides (freed pages not returned,
/// fragmentation). Per thread a shard of the count (a cache line each, no
/// sharing on the hot path); `live_heap_gb` sums them.
pub struct Counting<A>(pub A);

#[repr(align(64))]
struct Shard(std::sync::atomic::AtomicI64);

const SHARDS: usize = 64;
static LIVE: [Shard; SHARDS] = [const { Shard(std::sync::atomic::AtomicI64::new(0)) }; SHARDS];
static NEXT_SHARD: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

thread_local! {
    /// This thread's shard (`usize::MAX`: not yet given one). Const and
    /// without a destructor: safe to touch inside the allocator.
    static SHARD: std::cell::Cell<usize> = const { std::cell::Cell::new(usize::MAX) };
}

#[inline]
fn count(delta: i64) {
    use std::sync::atomic::Ordering::Relaxed;
    // A thread whose locals are gone (exiting) counts in shard 0.
    let k = SHARD
        .try_with(|c| {
            if c.get() == usize::MAX {
                c.set(NEXT_SHARD.fetch_add(1, Relaxed) % SHARDS);
            }
            c.get()
        })
        .unwrap_or(0);
    LIVE[k].0.fetch_add(delta, Relaxed);
}

// SAFETY: every call is forwarded to the wrapped allocator unchanged; the
// counting touches no allocation.
unsafe impl<A: std::alloc::GlobalAlloc> std::alloc::GlobalAlloc for Counting<A> {
    #[inline]
    unsafe fn alloc(&self, l: std::alloc::Layout) -> *mut u8 {
        let p = unsafe { self.0.alloc(l) };
        if !p.is_null() {
            count(l.size() as i64);
        }
        p
    }
    #[inline]
    unsafe fn alloc_zeroed(&self, l: std::alloc::Layout) -> *mut u8 {
        let p = unsafe { self.0.alloc_zeroed(l) };
        if !p.is_null() {
            count(l.size() as i64);
        }
        p
    }
    #[inline]
    unsafe fn dealloc(&self, p: *mut u8, l: std::alloc::Layout) {
        unsafe { self.0.dealloc(p, l) };
        count(-(l.size() as i64));
    }
    #[inline]
    unsafe fn realloc(&self, p: *mut u8, l: std::alloc::Layout, new: usize) -> *mut u8 {
        let q = unsafe { self.0.realloc(p, l, new) };
        if !q.is_null() {
            count(new as i64 - l.size() as i64);
        }
        q
    }
}

/// The LIVE heap (`Counting`), in GB: the bytes the process's allocations
/// hold now (0 in a binary without the counting allocator).
pub fn live_heap_gb() -> f64 {
    LIVE.iter().map(|s| s.0.load(std::sync::atomic::Ordering::Relaxed)).sum::<i64>() as f64 / 1e9
}

/// The sampler's period: a span shorter than it is sampled at its ends only.
pub const SAMPLE_PERIOD: Duration = Duration::from_millis(50);

/// The sampler thread: every `SAMPLE_PERIOD` the anonymous resident set and
/// the live heap into the phase's and the span's peaks (started once).
fn start_sampler() {
    static SAMPLER: std::sync::Once = std::sync::Once::new();
    SAMPLER.call_once(|| {
        std::thread::spawn(|| loop {
            let (anon, live) = (current_rss_gb(), live_heap_gb());
            PHASE.raise(anon, live);
            SPAN.raise(anon, live);
            std::thread::sleep(SAMPLE_PERIOD);
        });
    });
}

/// A SPAN's memory from here (`span_peak_gb`): the sampler started, its
/// peaks reset to now.
pub fn span_start() {
    start_sampler();
    SPAN.reset(current_rss_gb(), live_heap_gb());
}

/// The span's highest anonymous resident set and live heap so far (GB;
/// sampled every `SAMPLE_PERIOD`, and now); the span starts again here.
pub fn span_peak_gb() -> (f64, f64) {
    SPAN.reset(current_rss_gb(), live_heap_gb())
}

/// One line of memory at a phase boundary: the anonymous resident set now,
/// its highest value since the previous call (a sampler thread reads it every
/// 50 ms, started by the first call), the file-backed pages now, and
/// `VmHWM`; and the live heap now and its highest sampled value
/// (`Counting`). `[mem] TAG: anon A GB (phase peak P) live heap L GB (phase
/// peak Q) file F GB, peak H GB`.
pub fn mem_phase(tag: &str) {
    start_sampler();
    let (now, live) = (current_rss_gb(), live_heap_gb());
    let (peak, peak_live) = PHASE.reset(now, live);
    let file = current_file_rss_gb();
    eprintln!("[mem] {tag}: anon {now:.2} GB (phase peak {peak:.2}) live heap {live:.2} GB (phase peak {peak_live:.2}) file {file:.2} GB, peak {:.2} GB", peak_rss_gb());
    crate::search::events::record(crate::search::events::Event::Mem { tag: tag.to_string(), anon_gb: now, phase_peak_gb: peak, file_gb: file });
}
