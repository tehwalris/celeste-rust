//! Build a kernel's LLVM IR into a shared object (`llc`, GNU `as`, `ld`) and
//! load it with `dlopen`.

use std::ffi::CString;
use std::os::raw::{c_char, c_int, c_void};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::OnceLock;

use anyhow::{bail, Result};

#[link(name = "dl")]
extern "C" {
    fn dlopen(filename: *const c_char, flag: c_int) -> *mut c_void;
    fn dlsym(handle: *mut c_void, symbol: *const c_char) -> *mut c_void;
    fn dlclose(handle: *mut c_void) -> c_int;
}

const RTLD_NOW: c_int = 2;

/// The ABI every emitted kernel has: read packed input columns, write
/// packed output columns. See `llvm::Compiled` for the layouts.
pub type KernelFn = unsafe extern "C" fn(*const u8, *mut u8, *const std::os::raw::c_void);

static COUNTER: AtomicU64 = AtomicU64::new(0);

/// This process's scratch directory for a build's files,
/// `target/asm-scratch/<pid>/`. A loaded `.so` stays on disk while the
/// process runs (profiles attribute samples to its path), and nothing
/// unlinks it on a kill or an OOM, so the first call removes the directory
/// of every pid no longer running and empties this pid's own.
fn scratch_dir() -> &'static Path {
    static DIR: OnceLock<PathBuf> = OnceLock::new();
    DIR.get_or_init(|| {
        let root = PathBuf::from(concat!(env!("CARGO_MANIFEST_DIR"), "/../../target/asm-scratch"));
        if let Ok(entries) = std::fs::read_dir(&root) {
            for e in entries.flatten() {
                let pid = e.file_name().to_str().and_then(|n| n.parse::<u32>().ok());
                if let Some(pid) = pid {
                    if !Path::new("/proc").join(pid.to_string()).exists() {
                        let _ = std::fs::remove_dir_all(e.path());
                    }
                }
            }
        }
        let dir = root.join(std::process::id().to_string());
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::create_dir_all(&dir);
        dir
    })
}

fn unique_stem(tag: &str) -> String {
    let n = COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("k_{}_{}", tag, n)
}

/// THE CODE GENERATOR, `llc` on the emitted IR (no IR passes: the kernel is
/// one straight-line block, and SelectionDAG builds it hash-consed and folds
/// it; `opt -passes=early-cse` before it changed the output by under 1% for
/// 13% more cost). Each flag's reason:
/// - `-O2`: SelectionDAG instruction selection with its combiner (the
///   peephole), the machine scheduler and the greedy register allocator
///   (rematerialization, live ranges split around the call-outs);
/// - `-mattr`: AVX-512 F/BW/DQ/VL, what the kernels need, on any CPU's
///   scheduling model alike (`-mcpu=znver4` or `x86-64-v4` emitted the same);
/// - `-relocation-model=pic`: a shared object;
/// - `-x86-use-vzeroupper=false`: no `vzeroupper` before each call-out
///   (the epilogue's stays);
/// - `-no-integrated-as`: text for GNU as, without LLVM-only directives
///   (`.prefalign`).
/// No `-fp-contract`: the X86 backend fuses only what IR flags allow
/// (`contract`), which the emitter never sets; `refuse_forbidden` checks
/// the text. Measured 2026-10-27: `-O1` and `-O3` emit what `-O2` does;
/// `-O0`, `-regalloc=fast` and `-regalloc=basic` cost 15-26% more
/// instructions; `-combiner-disabled` (a debugging flag) saved 35-42% of
/// `llc`'s time at the same speed (plans/lessons.md).
///
/// THE COST IS BOUNDED BY SIZE, not by flags (`llvm::parts`, measured
/// 2026-11-28 on room (3,0)'s kernels): whole, `llc` is linear only to
/// ~40k fused nodes (26-55 us a node), then the register allocator, the
/// machine scheduler and stack-slot colouring grow superlinearly in the one
/// block (126k nodes 54 s, 189k 559 s, 931k past 50 minutes at 4.7 GB).
/// No flag bounds that: at `-O0` a 55k-node kernel still costs 120 us a
/// node (the combiner's known-bits walks over the mask logic), and
/// `-regalloc=basic` 23x more. So a kernel past 32k live instructions is
/// cut into functions of 8k (`parts::PartSize::KERNELS`), at ~0.43 G
/// instructions of `llc` per thousand; one past 500k (`parts::BUDGET`) is
/// refused before `llc` runs.
pub const LLC_FLAGS: &[&str] = &["-O2", "-mattr=+avx512f,+avx512bw,+avx512dq,+avx512vl", "-relocation-model=pic", "-x86-use-vzeroupper=false", "-no-integrated-as"];

/// The toolchain the kernels' code is built by, for the kernel cache: `llc`'s
/// version and flags, `as`'s and `ld`'s versions, and this file (how they are
/// run, and what is read off `llc`'s text); read once. With a kernel's IR
/// (which names the target) it is all that its `Code` is a function of.
pub fn toolchain() -> &'static str {
    static T: OnceLock<String> = OnceLock::new();
    T.get_or_init(|| {
        let version = |tool: &str, arg: &str, pick: fn(&str) -> bool| {
            std::process::Command::new(tool)
                .arg(arg)
                .output()
                .map(|o| String::from_utf8_lossy(&o.stdout).lines().find(|l| pick(l)).unwrap_or("").trim().to_string())
                .unwrap_or_else(|e| format!("{tool} unavailable: {e}"))
        };
        let llc = version("llc", "--version", |l| l.contains("LLVM version"));
        let gas = version("as", "--version", |_| true);
        let ld = version("ld", "--version", |_| true);
        format!("{llc}, llc {}; {gas}; {ld}; jit.rs {:016x}", LLC_FLAGS.join(" "), text_digest(include_str!("jit.rs")))
    })
}

/// What no kernel may hold: a FUSED multiply-add (one rounding where the
/// cart rounds twice; `vfmadd*`, `vfmsub*`, `vfnmadd*`, `vfnmsub*`, the FMA4
/// forms) or an MXCSR write (`ldmxcsr`: the rounding mode and subnormal
/// handling are the process's, checked, never set). The emitter sets no
/// flag that lets `llc` fuse; this scan of `llc`'s text is the check.
pub fn refuse_forbidden(asm: &str) -> Result<()> {
    for (n, line) in asm.lines().enumerate() {
        let mn = line.split_whitespace().next().unwrap_or("");
        if mn.starts_with("vfm") || mn.starts_with("vfnm") || mn.starts_with("ldmxcsr") || mn.starts_with("vldmxcsr") {
            bail!("kernel text line {}: `{}` is forbidden (a fused multiply-add or an MXCSR write)", n + 1, line.trim());
        }
    }
    Ok(())
}

/// A KERNEL'S CODE, as its IR built: the shared object's bytes, the digest of
/// `llc`'s text and the stack frame's bytes read off it.
pub struct Code {
    pub so: Vec<u8>,
    pub text_digest: u64,
    pub frame_bytes: u32,
}

/// A build's wall time in seconds: `llc`'s, and `as`'s and `ld`'s. (Not
/// `llc`'s peak memory: a child spawned from a large process inherits that
/// process's high-water mark at exec, so `wait4`'s `ru_maxrss` reported the
/// spawner's.)
#[derive(Clone, Copy, Default)]
pub struct BuildSecs {
    pub llc: f64,
    pub link: f64,
}

/// Run `cmd`; its stderr in the error.
fn run(tool: &str, cmd: &mut std::process::Command) -> Result<()> {
    let out = cmd.output().map_err(|e| anyhow::anyhow!("{tool}: {e}"))?;
    if !out.status.success() {
        bail!("{tool} failed ({}):\n{}", out.status, String::from_utf8_lossy(&out.stderr));
    }
    Ok(())
}

/// Build the IR `ll` into a shared object: `llc` with `LLC_FLAGS`, its text
/// scanned (`refuse_forbidden`), GNU `as`, `ld -shared` (no C runtime: a
/// kernel calls only through `AsmCtx`). The scratch files (named by `tag`)
/// are removed once built, kept on a failure for its error.
pub fn build(ll: &str, tag: &str) -> Result<(Code, BuildSecs)> {
    use std::process::Command;
    let dir = scratch_dir();
    let stem = unique_stem(tag);
    let [src, asm, obj, so] = ["ll", "s", "o", "so"].map(|e| dir.join(format!("{stem}.{e}")));
    std::fs::write(&src, ll)?;
    let t = std::time::Instant::now();
    run("llc", Command::new("llc").args(LLC_FLAGS).arg("-o").arg(&asm).arg(&src))?;
    let llc = t.elapsed().as_secs_f64();
    let text = std::fs::read_to_string(&asm)?;
    refuse_forbidden(&text)?;
    let t = std::time::Instant::now();
    run("as", Command::new("as").arg("-o").arg(&obj).arg(&asm))?;
    run("ld", Command::new("ld").args(["-shared", "-o"]).arg(&so).arg(&obj))?;
    let link = t.elapsed().as_secs_f64();
    let code = Code { so: std::fs::read(&so)?, text_digest: text_digest(&text), frame_bytes: frame_of(&text) };
    for f in [&src, &asm, &obj, &so] {
        let _ = std::fs::remove_file(f);
    }
    Ok((code, BuildSecs { llc, link }))
}

/// A text's digest (`Code::text_digest`).
fn text_digest(text: &str) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut h = std::collections::hash_map::DefaultHasher::new();
    text.hash(&mut h);
    h.finish()
}

/// `llc`'s stack frame, for the caller's stack check: per function its
/// prologue's `subq $N, %rsp`, a realignment's 64 bytes and the pushes'; the
/// kernel's own (the text's first function) and, when it is cut into parts
/// (`llvm::parts`), the largest part's on top with the call's return address.
pub(super) fn frame_of(text: &str) -> u32 {
    let mut frames: Vec<Option<u32>> = Vec::new();
    for l in text.lines().map(str::trim) {
        if l.starts_with(".type\t") && l.ends_with(",@function") {
            frames.push(None);
        } else if let Some(f @ None) = frames.last_mut() {
            // `llc` annotates a large immediate (`# imm = 0x...`).
            *f = l.split('#').next().and_then(|c| c.trim_end().strip_prefix("subq\t$")).and_then(|r| r.strip_suffix(", %rsp")).and_then(|v| v.parse::<u32>().ok());
        }
    }
    let one = |sub: Option<u32>| sub.unwrap_or(0) + 64 + 8 * 8;
    let kernel = one(frames.first().copied().flatten());
    match frames.get(1..).and_then(|p| p.iter().max().copied()) {
        Some(part) => kernel + 8 + one(part),
        None => kernel,
    }
}

/// THE DOUBLES' FLOATING-POINT ENVIRONMENT: round to nearest, FTZ and DAZ
/// off, every exception masked (MXCSR `0x1f80`, the sticky flags aside), as
/// LuaJIT runs. A library built with fast-math can set FTZ/DAZ for the whole
/// process; the float kernels and the reference engine would then flush
/// subnormals alike and agree on a wrong answer. Checked at every float
/// kernel call.
pub fn check_mxcsr() -> Result<()> {
    let mut v: u32 = 0;
    // SAFETY: `stmxcsr` stores the 32-bit MXCSR to the given address.
    unsafe { std::arch::asm!("stmxcsr [{}]", in(reg) &mut v, options(nostack, preserves_flags)) };
    if v & !0x3f != 0x1f80 {
        bail!("MXCSR is {v:#06x}: the float kernels need round-to-nearest, FTZ and DAZ off and every exception masked (0x1f80)");
    }
    Ok(())
}

/// A loaded shared object plus the resolved symbol. `dlclose` on drop.
pub struct Loaded {
    handle: *mut c_void,
    path: PathBuf,
    pub func: KernelFn,
}

// SAFETY: `handle` is a dlopen token used only by `dlclose` on drop (single
// owner), and `func` is a pure, reentrant, stateless kernel: it reads its
// input buffer, writes its output buffer, calls out through the caller's
// `AsmCtx`, and holds no shared mutable state.
unsafe impl Send for Loaded {}
unsafe impl Sync for Loaded {}

impl Loaded {
    /// `code`, written to this process's scratch (named by `tag`: what a
    /// profile shows) and loaded, its function `sym`.
    pub fn of(code: &Code, tag: &str, sym: &str) -> Result<Loaded> {
        let path = scratch_dir().join(format!("{}.so", unique_stem(tag)));
        std::fs::write(&path, &code.so)?;
        Loaded::open(&path, sym)
    }

    /// `dlopen` `path` and resolve `sym` to a `KernelFn`.
    fn open(path: &Path, sym: &str) -> Result<Loaded> {
        let cpath = CString::new(path.to_str().unwrap())?;
        let handle = unsafe { dlopen(cpath.as_ptr(), RTLD_NOW) };
        if handle.is_null() {
            bail!("dlopen({}) failed", path.display());
        }
        let csym = CString::new(sym)?;
        let addr = unsafe { dlsym(handle, csym.as_ptr()) };
        if addr.is_null() {
            unsafe { dlclose(handle) };
            bail!("dlsym({}) not found", sym);
        }
        let func: KernelFn = unsafe { std::mem::transmute(addr) };
        Ok(Loaded {
            handle,
            path: path.to_path_buf(),
            func,
        })
    }
}

impl Drop for Loaded {
    fn drop(&mut self) {
        unsafe {
            dlclose(self.handle);
        }
        let _ = std::fs::remove_file(&self.path);
    }
}

#[cfg(test)]
mod tests {
    /// A kernel text holding a fused multiply-add or an MXCSR write is refused
    /// before it is assembled (`llc`'s tab-separated text included).
    #[test]
    fn a_fused_multiply_add_is_refused() {
        for text in ["\tvfmadd231pd\t%zmm1, %zmm2, %zmm3\n", "    vfnmsub213sd %xmm1, %xmm2, %xmm3\n", "\tldmxcsr\t(%rsp)\n"] {
            let asm = format!("\t.text\n\t.globl\tk\nk:\n{text}\tretq\n");
            let e = super::refuse_forbidden(&asm).expect_err("refused");
            assert!(format!("{e}").contains("forbidden"), "{e}");
        }
        super::refuse_forbidden("\tvmulpd\t%zmm1, %zmm2, %zmm3\n\tvaddpd\t%zmm3, %zmm4, %zmm5\n").expect("a multiply and an add are no fused multiply-add");
    }

    /// `llc`'s stack frame, read off its text for the call's stack check: the
    /// prologue's `subq` (a large immediate annotated, `# imm = 0x...`), the
    /// kernel's own and, cut into parts, its largest part's on top.
    #[test]
    fn the_stack_frame_is_read_off_llcs_text() {
        let whole = "\t.type\tk,@function\nk:\n\tpushq\t%rbp\n\tsubq\t$44104, %rsp                    # imm = 0xAC48\n";
        assert_eq!(super::frame_of(whole), 44104 + 128);
        let cut = format!("{whole}\t.type\tk.p0,@function\nk.p0:\n\tsubq\t$72, %rsp\n\t.type\tk.p1,@function\nk.p1:\n\tsubq\t$4096, %rsp                    # imm = 0x1000\n");
        assert_eq!(super::frame_of(&cut), 44104 + 128 + 8 + 4096 + 128);
    }
}
