//! HARDWARE COUNTERS (`perf_event_open`), a bench's: a step's, every thread's
//! (`Counters`), and each thread's own at the phase timers (`count_phases`).

/// `perf_event_attr` (PERF_ATTR_SIZE_VER0, 64 bytes): type, size, config,
/// sample_period, sample_type, read_format, the flag bits (disabled 0,
/// inherit 1, exclude_user 4, exclude_kernel 5, exclude_hv 6),
/// wakeup_events, bp_type, config1.
#[repr(C)]
struct Attr {
    kind: u32,
    size: u32,
    config: u64,
    sample_period: u64,
    sample_type: u64,
    read_format: u64,
    flags: u64,
    wakeup_events: u32,
    bp_type: u32,
    config1: u64,
}

const HW: u32 = 0;
const SW: u32 = 1;
const CYCLES: u64 = 0;
const INSTRUCTIONS: u64 = 1;
const PAGE_FAULTS: u64 = 2;
const DISABLED: u64 = 1;
const INHERIT: u64 = 1 << 1;
const EXCL_USER: u64 = 1 << 4;
const EXCL_KERNEL: u64 = 1 << 5;
const EXCL_HV: u64 = 1 << 6;

/// A counter of the calling thread (and with `INHERIT` the threads it
/// starts): its fd, or `None` where the kernel refuses it.
fn open_event(kind: u32, config: u64, flags: u64) -> Option<i32> {
    let attr = Attr { kind, size: std::mem::size_of::<Attr>() as u32, config, sample_period: 0, sample_type: 0, read_format: 0, flags, wakeup_events: 0, bp_type: 0, config1: 0 };
    // SAFETY: a valid attr for the calling thread (pid 0, any cpu, no
    // group, no flags); the caller closes the fd.
    let r = unsafe { libc::syscall(libc::SYS_perf_event_open, &attr as *const Attr, 0, -1, -1, 0) };
    (r >= 0).then_some(r as i32)
}

/// HARDWARE COUNTERS over a rep, every thread it starts included
/// (`perf_event_open`, `inherit`: an exited thread's counts join its
/// parent's, and a frame joins its threads): user instructions, user
/// cycles, kernel cycles, page faults.
/// Instructions do not move with the machine's load as walls do.
pub struct Counters {
    fds: [i32; 4],
}

impl Counters {
    /// The counters, disabled (open them before the threads they count
    /// start); `None` where the kernel refuses user-space counting
    /// (`perf_event_paranoid` 3). The kernel-mode counts (cycles, page faults)
    /// need `perf_event_paranoid` <= 1: refused, they count 0.
    pub fn open() -> Option<Counters> {
        crate::par::end_idle();
        let mut fds = [-1i32; 4];
        for (k, (fd, (kind, config, excl))) in fds.iter_mut().zip([(HW, INSTRUCTIONS, EXCL_KERNEL | EXCL_HV), (HW, CYCLES, EXCL_KERNEL | EXCL_HV), (HW, CYCLES, EXCL_USER | EXCL_HV), (SW, PAGE_FAULTS, 0)]).enumerate() {
            match open_event(kind, config, DISABLED | INHERIT | excl) {
                Some(f) => *fd = f,
                // The kernel-mode counts (cycles, page faults) may be refused.
                None if k >= 2 => continue,
                None => return None,
            }
        }
        Some(Counters { fds })
    }

    /// Counting; the counts so far (`stop` subtracts: a reset would miss the
    /// exited threads' counts, which `inherit` keeps apart).
    pub fn start(&self) -> [u64; 4] {
        for &fd in self.fds.iter().filter(|&&fd| fd >= 0) {
            // SAFETY: an open perf event fd; ENABLE 0x2400.
            unsafe { libc::ioctl(fd, 0x2400, 0) };
        }
        self.read()
    }

    /// The counts since `start` (`at`: what it returned).
    pub fn stop(&self, at: [u64; 4]) -> [u64; 4] {
        let now = self.read();
        std::array::from_fn(|k| now[k].wrapping_sub(at[k]))
    }

    /// The counts so far (every thread joined so far).
    pub(crate) fn read(&self) -> [u64; 4] {
        let mut out = [0u64; 4];
        for (o, &fd) in out.iter_mut().zip(&self.fds).filter(|x| *x.1 >= 0) {
            // SAFETY: an open perf event fd: a plain read of its u64 count.
            unsafe { libc::read(fd, o as *mut u64 as *mut libc::c_void, 8) };
        }
        out
    }
}

impl Drop for Counters {
    fn drop(&mut self) {
        for &fd in self.fds.iter().filter(|&&fd| fd >= 0) {
            // SAFETY: our fd, closed once.
            unsafe { libc::close(fd) };
        }
    }
}

/// The counters a bench installed for the frame end's and checkpoint's STEPS.
static STEPS: std::sync::OnceLock<Counters> = std::sync::OnceLock::new();

/// Install `c` as the step counters (once a process); the installed ones.
pub fn count_steps(c: Counters) -> &'static Counters {
    STEPS.get_or_init(|| c)
}

/// The step counters' counts now (`None`: none installed). Read on the
/// opening thread between steps, each step's threads joined.
pub(crate) fn step_counts() -> Option<[u64; 4]> {
    STEPS.get().map(Counters::read)
}

/// PHASE COUNTERS (`count_phases`, under `--phases`): each thread's own user
/// instructions and cycles, read in user space (`rdpmc` through the event's
/// mapped page) at the phase timers' ticks (`stats::Tick`), so a phase's
/// worker-seconds come with their instructions. A thread's are opened at its
/// first tick and closed when it exits.
static PHASE_COUNTING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Count the phases' instructions and cycles (a bench's, once a process).
pub fn count_phases() {
    PHASE_COUNTING.store(true, std::sync::atomic::Ordering::Relaxed);
}

/// A thread's phase counters: per event its fd and its mapped page.
struct PhaseEvents {
    fds: [i32; 2],
    pages: [*const u8; 2],
}

thread_local! {
    /// This thread's phase counters (`None` inside: refused).
    static PHASE_EVENTS: std::cell::RefCell<Option<Option<PhaseEvents>>> = const { std::cell::RefCell::new(None) };
}

impl PhaseEvents {
    fn open() -> Option<PhaseEvents> {
        let mut ev = PhaseEvents { fds: [-1; 2], pages: [std::ptr::null(); 2] };
        for (k, config) in [INSTRUCTIONS, CYCLES].into_iter().enumerate() {
            ev.fds[k] = open_event(HW, config, EXCL_KERNEL | EXCL_HV)?;
            // SAFETY: the event's first page (its `perf_event_mmap_page`),
            // read only; unmapped in `Drop`.
            let p = unsafe { libc::mmap(std::ptr::null_mut(), 4096, libc::PROT_READ, libc::MAP_SHARED, ev.fds[k], 0) };
            if p == libc::MAP_FAILED {
                return None;
            }
            ev.pages[k] = p as *const u8;
        }
        Some(ev)
    }

    /// Event `k`'s count: its page's `offset` plus the live counter
    /// (`rdpmc` at `index - 1`, sign-extended from `pmc_width`), under the
    /// page's sequence lock; `read(2)` where the page offers no `rdpmc`.
    fn read(&self, k: usize) -> u64 {
        use std::ptr::read_volatile;
        use std::sync::atomic::{compiler_fence, Ordering::SeqCst};
        let p = self.pages[k];
        loop {
            // SAFETY: fields of the mapped `perf_event_mmap_page`: lock (8),
            // index (12), offset (16), capabilities (40), pmc_width (48).
            let (seq, idx, mut count, caps, width) = unsafe {
                let seq = read_volatile(p.add(8) as *const u32);
                compiler_fence(SeqCst);
                (seq, read_volatile(p.add(12) as *const u32), read_volatile(p.add(16) as *const i64), read_volatile(p.add(40) as *const u64), read_volatile(p.add(48) as *const u16) as u32)
            };
            if idx == 0 || caps >> 2 & 1 == 0 || width == 0 {
                let mut v = 0u64;
                // SAFETY: an open perf event fd: a plain read of its u64 count.
                unsafe { libc::read(self.fds[k], &mut v as *mut u64 as *mut libc::c_void, 8) };
                return v;
            }
            let (lo, hi): (u32, u32);
            // SAFETY: rdpmc of the counter the page names (user rdpmc allowed: `caps`).
            unsafe { core::arch::asm!("rdpmc", in("ecx") idx - 1, out("eax") lo, out("edx") hi, options(nomem, nostack)) };
            let v = ((hi as u64) << 32 | lo as u64) as i64;
            count += (v << (64 - width)) >> (64 - width);
            compiler_fence(SeqCst);
            // SAFETY: as above.
            if unsafe { read_volatile(p.add(8) as *const u32) } == seq {
                return count as u64;
            }
        }
    }
}

impl Drop for PhaseEvents {
    fn drop(&mut self) {
        for (p, fd) in self.pages.iter().zip(self.fds) {
            // SAFETY: our mapping and fd, released once.
            unsafe {
                if !p.is_null() {
                    libc::munmap(*p as *mut libc::c_void, 4096);
                }
                if fd >= 0 {
                    libc::close(fd);
                }
            }
        }
    }
}

/// Are the phases counted (`count_phases`)?
#[inline]
pub(crate) fn counting_phases() -> bool {
    PHASE_COUNTING.load(std::sync::atomic::Ordering::Relaxed)
}

/// This thread's user instructions and cycles so far (zeros where refused).
#[inline(never)]
pub(crate) fn phase_counts() -> [u64; 2] {
    PHASE_EVENTS.with(|e| match e.borrow_mut().get_or_insert_with(PhaseEvents::open) {
        Some(ev) => [ev.read(0), ev.read(1)],
        None => [0; 2],
    })
}
