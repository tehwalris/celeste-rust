//! One worker pool: `n` items pulled by index from an atomic cursor,
//! each worker with its own state (a reference engine, a scratch buffer),
//! the results in index order (`map`, `map_with`, `map_on`; `map_mut`
//! pulls its items heaviest first), or an unordered fold into per-worker
//! accumulators (`drain`). The first error stops the pulling and is
//! returned; a worker's panic is resumed in the caller with its own
//! message. And `collect_freed`: what the workers freed, back to the OS.
#![warn(unreachable_pub)]

use anyhow::Result;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::mpsc::{channel, Sender};
use std::sync::Mutex;

/// THE IDLE WORKERS: a call takes as many as it has work for (more are
/// started as needed, so a call inside a worker never waits for one), and
/// puts them back. A frame's end makes ~20 calls; starting and ending 16
/// threads for each was a third of a small frame.
static IDLE: Mutex<Vec<Worker>> = Mutex::new(Vec::new());

fn idle() -> std::sync::MutexGuard<'static, Vec<Worker>> {
    IDLE.lock().unwrap_or_else(std::sync::PoisonError::into_inner)
}

struct Worker(Sender<Job>);

type Job = Box<dyn FnOnce() + Send>;

impl Worker {
    fn take() -> Worker {
        let w = idle().pop();
        w.unwrap_or_else(|| {
            let (jobs, queue) = channel::<Job>();
            let start = std::thread::Builder::new().name("pool".into()).spawn(move || queue.into_iter().for_each(|job| job()));
            // No unwinding past the jobs already sent (`Pool::spawn`).
            start.unwrap_or_else(|e| {
                eprintln!("a pool worker could not start: {e}");
                std::process::abort()
            });
            Worker(jobs)
        })
    }
}

/// The idle workers ended: the next calls start new ones (a thread started
/// now is counted by the hardware counters opened on this one).
pub fn end_idle() {
    idle().clear();
}

/// A pool of `threads` workers (at most one per item, at least one).
pub struct Pool {
    threads: usize,
    stack: Option<usize>,
}

impl Pool {
    pub fn new(threads: usize) -> Self {
        Pool { threads: threads.max(1), stack: None }
    }

    /// Workers with a `bytes` stack (the tracer recurses deeply).
    pub fn stack(mut self, bytes: usize) -> Self {
        self.stack = Some(bytes);
        self
    }

    /// The workers a map over `n` items runs.
    pub fn workers(&self, n: usize) -> usize {
        self.threads.min(n.max(1))
    }

    /// `f(i)` for every `i < n`, results by index.
    pub fn map<T: Send>(&self, n: usize, f: impl Fn(usize) -> Result<T> + Sync) -> Result<Vec<T>> {
        self.map_with(n, || Ok(()), |_, i| f(i))
    }

    /// `f(lo, hi)` over `0..n` in chunks of `chunk`, results in chunk order.
    pub fn chunks<T: Send>(&self, n: usize, chunk: usize, f: impl Fn(usize, usize) -> T + Sync) -> Vec<T> {
        let chunk = chunk.max(1);
        self.map(n.div_ceil(chunk), |c| Ok(f(c * chunk, ((c + 1) * chunk).min(n)))).expect("an infallible map")
    }

    /// `f(&mut state, i)` for every `i < n`, each worker's `state` from
    /// `init` (built in the worker), results by index.
    pub fn map_with<S, T: Send>(&self, n: usize, init: impl Fn() -> Result<S> + Sync, f: impl Fn(&mut S, usize) -> Result<T> + Sync) -> Result<Vec<T>> {
        let next = AtomicUsize::new(0);
        let slots = slots(n);
        self.spawn(vec![(); self.workers(n)], |()| pull(&next, n, &slots, &mut init()?, |k| k, &f))?;
        Ok(results(slots))
    }

    /// `f(&mut states[w], i)` for every `i < n` on `min(states.len(), n)`
    /// workers (at most this pool's), worker `w` holding `states[w]`
    /// throughout (an engine each, built by the caller); results by index.
    pub fn map_on<S: Send, T: Send>(&self, states: &mut [S], n: usize, f: impl Fn(&mut S, usize) -> Result<T> + Sync) -> Result<Vec<T>> {
        assert!(n == 0 || !states.is_empty(), "a map over {n} items on no state");
        let next = AtomicUsize::new(0);
        let slots = slots(n);
        let k = self.workers(n).min(states.len());
        self.spawn(states.iter_mut().take(k).collect(), |s| pull(&next, n, &slots, s, |k| k, &f))?;
        Ok(results(slots))
    }

    /// `f(i, &mut items[i])` for every item, PULLED heaviest first by
    /// `weight` (ties by index: the longest-first schedule a caller would
    /// sort its items into); results by index, whatever the schedule.
    pub fn map_mut<I: Send, T: Send>(&self, items: &mut [I], weight: impl Fn(&I) -> u64, f: impl Fn(usize, &mut I) -> Result<T> + Sync) -> Result<Vec<T>> {
        let n = items.len();
        let mut order: Vec<usize> = (0..n).collect();
        order.sort_by_cached_key(|&i| (std::cmp::Reverse(weight(&items[i])), i));
        // Each item is locked once, by the one worker that pulled it.
        let items: Vec<Mutex<&mut I>> = items.iter_mut().map(Mutex::new).collect();
        let next = AtomicUsize::new(0);
        let slots = slots(n);
        self.spawn(vec![(); self.workers(n)], |()| pull(&next, n, &slots, &mut (), |k| order[k], &|_: &mut (), i| f(i, &mut items[i].lock().expect("an item"))))?;
        Ok(results(slots))
    }

    /// AN UNORDERED FOLD: each worker builds its accumulator (`init`),
    /// pulls items `from..n` IN ORDER into it (`f`) while `more()`, and
    /// finishes it (`done`, in the worker: a sort runs in parallel). The
    /// finished accumulators (one a worker) and the first item not taken
    /// (every one before it was). WHICH accumulator holds an item depends on
    /// the scheduling, and so does where `more()` stops: callers join the
    /// accumulators commutatively and associatively only.
    pub fn drain<S, T: Send>(
        &self,
        from: usize,
        n: usize,
        init: impl Fn() -> S + Sync,
        f: impl Fn(&mut S, usize) -> Result<()> + Sync,
        more: impl Fn() -> bool + Sync,
        done: impl Fn(S) -> T + Sync,
    ) -> Result<(Vec<T>, usize)> {
        let next = AtomicUsize::new(from);
        let out = self.spawn(vec![(); self.workers(n.saturating_sub(from))], |()| {
            let mut acc = init();
            while more() {
                let i = next.fetch_add(1, Ordering::Relaxed);
                if i >= n {
                    break;
                }
                if let Err(e) = f(&mut acc, i) {
                    next.store(n, Ordering::Relaxed);
                    return Err(e);
                }
            }
            Ok(done(acc))
        })?;
        Ok((out, next.into_inner().min(n)))
    }

    /// `work(w)` for each of `per` on its own worker (with this pool's
    /// stack: a thread of its own), results in `per`'s order. Every one is
    /// waited for; a panic is resumed here with its own message, else the
    /// first error (in worker order) returned.
    fn spawn<W: Send, R: Send>(&self, per: Vec<W>, work: impl Fn(W) -> Result<R> + Sync) -> Result<Vec<R>> {
        let work = &work;
        let joined: Vec<std::thread::Result<Result<R>>> = match self.stack {
            Some(bytes) => std::thread::scope(|s| {
                let handles: Vec<_> = per.into_iter().map(|w| std::thread::Builder::new().stack_size(bytes).spawn_scoped(s, move || work(w)).expect("spawn a pool worker")).collect();
                handles.into_iter().map(|h| h.join()).collect()
            }),
            None => {
                let (done, results) = channel();
                let workers: Vec<Worker> = per
                    .into_iter()
                    .enumerate()
                    .map(|(k, w)| {
                        let done = done.clone();
                        let job: Box<dyn FnOnce() + Send + '_> = Box::new(move || {
                            let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| work(w)));
                            let _ = done.send((k, r));
                        });
                        // SAFETY: what the job borrows outlives it: it ends by
                        // sending its result (a panic's too), and this call
                        // returns or unwinds only once it has every job's.
                        let job: Job = unsafe { std::mem::transmute::<Box<dyn FnOnce() + Send + '_>, Job>(job) };
                        let worker = Worker::take();
                        if worker.0.send(job).is_err() {
                            std::process::abort();
                        }
                        worker
                    })
                    .collect();
                let mut joined: Vec<_> = results.iter().take(workers.len()).collect();
                idle().extend(workers);
                joined.sort_unstable_by_key(|r| r.0);
                joined.into_iter().map(|r| r.1).collect()
            }
        };
        let mut out = Vec::with_capacity(joined.len());
        let mut first_err = None;
        for r in joined {
            match r {
                Err(p) => std::panic::resume_unwind(p),
                Ok(Ok(v)) => out.push(v),
                Ok(Err(e)) => first_err = first_err.or(Some(e)),
            }
        }
        first_err.map_or(Ok(out), Err)
    }
}

/// `f` over `items` on `threads` workers, results in `items`' order.
pub fn map<T: Sync, R: Send>(items: &[T], threads: usize, f: impl Fn(&T) -> R + Sync) -> Vec<R> {
    Pool::new(threads).map(items.len(), |i| Ok(f(&items[i]))).expect("an infallible map")
}

/// The pages exited and idle workers freed (or had freed for them), back to
/// the OS now: mimalloc reclaims an exited thread's segments lazily
/// otherwise, and an idle one's when it next allocates.
pub fn collect_freed() {
    // SAFETY: mimalloc's documented API, callable from any thread.
    let collect = || unsafe { libmimalloc_sys::mi_collect(true) };
    let workers = std::mem::take(&mut *idle());
    let (done, all) = channel();
    for w in &workers {
        let done = done.clone();
        let _ = w.0.send(Box::new(move || {
            collect();
            let _ = done.send(());
        }));
    }
    drop(done);
    all.iter().for_each(drop);
    idle().extend(workers);
    collect();
}

/// One result slot per item, allocated by the CALLER before any worker
/// runs: a worker keeps nothing live between items (a result vector
/// growing in its glibc arena pins the memory earlier items freed: +6 GB,
/// 16 workers).
fn slots<T>(n: usize) -> Vec<Mutex<Option<T>>> {
    (0..n).map(|_| Mutex::new(None)).collect()
}

fn results<T>(slots: Vec<Mutex<Option<T>>>) -> Vec<T> {
    slots.into_iter().map(|m| m.into_inner().expect("a result slot").expect("every item ran")).collect()
}

/// A worker's loop: the `k`-th item pulled from `next` below `n` is item
/// `at(k)`, into its slot with `f(state, at(k))`; an error stops every
/// worker's pulling.
fn pull<S, T>(next: &AtomicUsize, n: usize, slots: &[Mutex<Option<T>>], state: &mut S, at: impl Fn(usize) -> usize, f: &impl Fn(&mut S, usize) -> Result<T>) -> Result<()> {
    loop {
        let k = next.fetch_add(1, Ordering::Relaxed);
        if k >= n {
            return Ok(());
        }
        let i = at(k);
        match f(state, i) {
            Ok(v) => *slots[i].lock().expect("a result slot") = Some(v),
            Err(e) => {
                next.store(n, Ordering::Relaxed);
                return Err(e);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// At 1, 3 and 32 workers: each item runs once, its result at its index; a
    /// drain stops where `more` says, every item before that taken; an error
    /// stops the pulling and is returned; a panic is resumed with its message.
    #[test]
    fn a_pool_runs_each_item_once_and_passes_on_errors_and_panics() {
        for k in [1, 3, 32] {
            let pool = Pool::new(k);
            let doubled: Vec<usize> = (0..1000).map(|i| i * 2).collect();
            let sorted = |parts: Vec<Vec<usize>>| {
                let mut all = parts.concat();
                all.sort_unstable();
                all
            };
            assert_eq!(pool.map(1000, |i| Ok(i * 2)).unwrap(), doubled);
            let mut states = vec![Vec::new(); k];
            let on = pool.map_on(&mut states, 1000, |taken, i| {
                taken.push(i);
                Ok(i * 2)
            });
            assert_eq!(on.unwrap(), doubled);
            assert_eq!(sorted(states), (0..1000).collect::<Vec<_>>());
            let mut items = vec![0; 1000];
            let mutated = pool.map_mut(&mut items, |x| *x, |i, x| {
                *x += 1;
                Ok(i * 2)
            });
            assert_eq!((mutated.unwrap(), items), (doubled, vec![1; 1000]));
            let taken = AtomicUsize::new(0);
            let take = |a: &mut Vec<usize>, i| {
                taken.fetch_add(1, Ordering::Relaxed);
                Ok(a.push(i))
            };
            let (accs, end) = pool.drain(5, 1000, Vec::new, take, || taken.load(Ordering::Relaxed) < 10, |a| a).unwrap();
            assert_eq!(sorted(accs), (5..end).collect::<Vec<_>>());
            assert!((15..15 + k).contains(&end), "{k} workers: stopped at {end}");
            let ran = AtomicUsize::new(0);
            let err = pool.map(10_000, |i| {
                ran.fetch_add(1, Ordering::Relaxed);
                anyhow::ensure!(i != 0, "item {i}");
                Ok(std::thread::sleep(std::time::Duration::from_millis(1)))
            });
            assert_eq!(err.unwrap_err().to_string(), "item 0");
            assert!(ran.into_inner() < 10_000, "{k} workers: the error stopped the others");
            let p = std::panic::catch_unwind(|| pool.map(100, |i| if i == 5 { panic!("boom {i}") } else { Ok(i) })).expect_err("a panic");
            assert_eq!(p.downcast_ref::<String>().map(|m| &m[..]), Some("boom 5"));
        }
        // One worker shows `map_mut`'s schedule: heaviest first, ties by index.
        let seen = Mutex::new(Vec::new());
        Pool::new(1).map_mut(&mut [3u64, 9, 3, 1, 9], |x| *x, |i, _| Ok(seen.lock().unwrap().push(i))).unwrap();
        assert_eq!(seen.into_inner().unwrap(), vec![1, 4, 0, 2, 3]);
    }
}
