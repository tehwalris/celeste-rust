//! THE KERNEL CACHE: what a kernel build made, kept, so that nothing is
//! traced or compiled twice. Four kinds of file, each named by a 128-bit hash
//! of all it is a function of:
//!
//! - A kernel's CODE (`.code`), by its CONTENT: the kernel's IR and the
//!   toolchain (`transpile::asm::toolchain`: `llc`'s version and flags, `as`'s
//!   and `ld`'s versions, how they are run). Whatever traced it - another
//!   category, level or room, an edited tracer - the same IR is compiled
//!   once.
//! - A kernel's RECIPE (`.recipe`), by its own bytes.
//! - A SET (`.set`), by everything its trace is a function of: its kernels'
//!   recipes and code, by name, so a start room traced before is loaded
//!   instead of walked. That is (`key`)
//!   - the sources a kernel is a function of, and the profile (`build.rs`: the
//!     tracer's crate and those below it, lua/, cart/, the manifests; every
//!     source file under the feature `full-kernel-key`);
//!   - the walk's START (`trace::start`): the traced program's code, the
//!     start state, the room, the level and the region grid. The walk takes
//!     it and no settings, so no other setting is in the key: 100% loads what
//!     any% built;
//!   - the arithmetic, the toolchain (a recipe records what its code's text
//!     was) and the C library's version (the tracer folds its `sin`).
//! - The exact level's WALK (`.walk`, `walk`), by its set's key: level -1 reads
//!   it, so of a room's kernels at that level and its level -1 tables (one a
//!   category) the first walks, and the others load what it traced.
//!
//! An edit outside those sources hits; one inside misses the set, traces it,
//! and compiles the kernels whose IR it changed. A file ends in the hash of
//! its bytes, checked whenever it is read: a mismatch is a loud miss and a
//! rebuild, never a use. It is written under a process's own name and renamed
//! into place: of two processes storing one name, either's is the file. Past
//! `CAP_BYTES` the least recently used go; a set one of whose files went is a
//! miss.

use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};

use super::KernelLanes;
use celeste_tracer::recipe::Recipe;
use celeste_tracer::trace::lower::Walked;
use celeste_tracer::trace::start::Start;
use celeste_tracer::transpile::asm::{self, BuildSecs, Code};

/// The files' format: a change of `Recipe` or of a file's layout bumps it.
pub(crate) const KERNEL_CACHE_FORMAT: u32 = 7;

/// The files' total size past which the least recently used go: room for
/// many big sets (an object room's is 1.3 GB; at 4 GB, processes evicted each
/// other into 3-minute rebuilds).
const CAP_BYTES: u64 = 64 << 30;

/// The sources' and the profile's fingerprint (`build.rs`).
pub(crate) const SOURCES: &str = env!("KERNEL_SOURCES");

/// Where the files live.
pub(crate) struct Store {
    dir: PathBuf,
}

impl Default for Store {
    fn default() -> Self {
        Store::at(Path::new("/var/tmp/celeste-kernels"))
    }
}

/// A set's key: its name and what it hashes, as text.
pub(crate) struct Key {
    pub(crate) name: String,
    text: String,
}

/// A kernel of a set: its recipe's and its code's names, and the recipe's
/// bytes (the work of loading it).
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct Stored {
    recipe: String,
    code: String,
    pub(crate) bytes: u64,
}

/// The 64-bit hash of `x` (the std's SipHash: a std that hashed otherwise
/// would only miss).
fn hash64(x: impl Hash) -> u64 {
    let mut h = std::collections::hash_map::DefaultHasher::new();
    x.hash(&mut h);
    h.finish()
}

/// The name of what `x` determines: 128 bits of its hash.
fn name_of(x: impl Hash) -> String {
    format!("{:016x}{:016x}", hash64((1u8, &x)), hash64((2u8, &x)))
}

/// The C library's version.
fn glibc() -> String {
    // SAFETY: glibc returns a static NUL-terminated string.
    unsafe { std::ffi::CStr::from_ptr(libc::gnu_get_libc_version()) }.to_string_lossy().into_owned()
}

/// The key of the set traced from `start`, in `N`'s arithmetic.
pub(crate) fn key<N: KernelLanes>(start: &Start<N>) -> Result<Key> {
    let content = bincode::serialize(&start.content())?;
    let text = format!(
        "kernel cache format {KERNEL_CACHE_FORMAT}\nsources {SOURCES}, debug assertions {}\n{}, glibc {}\narithmetic {}\n{start}, {:016x} ({} bytes)\n",
        cfg!(debug_assertions),
        asm::toolchain(),
        glibc(),
        N::NAME,
        hash64(&content),
        content.len()
    );
    Ok(Key { name: name_of((&text, &content)), text })
}

/// THE WALK from `start` on `threads` workers, through `store` (none: traced)
/// where it is the exact level's.
pub(crate) fn walk<N: KernelLanes>(start: &Start<N>, threads: usize, store: Option<&Store>) -> Result<Walked<N>> {
    let Some(store) = store.filter(|_| start.level() == crate::abstraction::Level::EXACT) else { return N::walk(start, threads) };
    let (t, file) = (std::time::Instant::now(), format!("{}.walk", key(start)?.name));
    if let Some(bytes) = store.read(&file)? {
        match bincode::deserialize::<Walked<N>>(&bytes) {
            Ok(w) => {
                eprintln!("[walk] {} frames, traced before: the kernel cache's {file}, {:.2} s", w.frames.len(), t.elapsed().as_secs_f64());
                return Ok(w);
            }
            Err(_) => drop(store.damaged::<()>(&file)),
        }
    }
    let w = N::walk(start, threads)?;
    store.write(&file, &bincode::serialize(&w)?)?;
    Ok(w)
}

impl Store {
    pub(crate) fn at(root: &Path) -> Store {
        Store { dir: root.join(format!("k{KERNEL_CACHE_FORMAT}")) }
    }

    /// The CODE of the IR `ll`, and its name: the stored one, or built (its
    /// scratch files named by `tag`) and stored, and then what that took.
    pub(crate) fn code(&self, ll: &str, tag: &str) -> Result<(String, Code, Option<BuildSecs>)> {
        let name = name_of((asm::toolchain(), ll));
        if let Some(code) = self.stored_code(&name)? {
            return Ok((name, code, None));
        }
        let (code, secs) = asm::build(ll, tag)?;
        let Code { so, text_digest, frame_bytes } = &code;
        self.write(&format!("{name}.code"), &[&so[..], &text_digest.to_le_bytes(), &frame_bytes.to_le_bytes()].concat())?;
        Ok((name, code, Some(secs)))
    }

    fn stored_code(&self, name: &str) -> Result<Option<Code>> {
        let Some(mut so) = self.read(&format!("{name}.code"))? else { return Ok(None) };
        let frame = so.split_off(so.len() - 4);
        let digest = so.split_off(so.len() - 8);
        Ok(Some(Code { so, text_digest: u64::from_le_bytes(digest.try_into().expect("8 bytes")), frame_bytes: u32::from_le_bytes(frame.try_into().expect("4 bytes")) }))
    }

    /// Store `recipe`, its code the stored `code`: the set's record of them.
    pub(crate) fn recipe<N: KernelLanes>(&self, recipe: &Recipe<N>, code: String) -> Result<Stored> {
        let bytes = bincode::serialize(recipe)?;
        let name = name_of(&bytes);
        let file = format!("{name}.recipe");
        if !self.used(&file) {
            self.write(&file, &bytes)?;
        }
        Ok(Stored { recipe: name, code, bytes: bytes.len() as u64 })
    }

    /// Store `key`'s set, its kernels stored before it; then evict past the cap.
    pub(crate) fn store(&self, key: &Key, kernels: &[Stored]) -> Result<()> {
        self.write(&format!("{}.set", key.name), &bincode::serialize(&(&key.text, kernels))?)?;
        self.evict(CAP_BYTES)
    }

    /// `key`'s set, if one is stored.
    pub(crate) fn load(&self, key: &Key) -> Result<Option<Vec<Stored>>> {
        let file = format!("{}.set", key.name);
        let Some(bytes) = self.read(&file)? else { return Ok(None) };
        match bincode::deserialize::<(String, Vec<Stored>)>(&bytes) {
            Ok((text, kernels)) if text == key.text => Ok(Some(kernels)),
            _ => Ok(self.damaged(&file)),
        }
    }

    /// A kernel of a stored set (`None`: a file of it is gone).
    pub(crate) fn kernel<N: KernelLanes>(&self, k: &Stored) -> Result<Option<(Recipe<N>, Code)>> {
        let file = format!("{}.recipe", k.recipe);
        let (Some(recipe), Some(code)) = (self.read(&file)?, self.stored_code(&k.code)?) else { return Ok(None) };
        match bincode::deserialize::<Recipe<N>>(&recipe) {
            Ok(recipe) if recipe.compiled.text_digest == code.text_digest => Ok(Some((recipe, code))),
            _ => Ok(self.damaged(&file)),
        }
    }

    /// The bytes stored as `file`, used now; `None` where none are, or
    /// damaged ones (said and removed).
    fn read(&self, file: &str) -> Result<Option<Vec<u8>>> {
        let path = self.dir.join(file);
        let mut bytes = match std::fs::read(&path) {
            Ok(b) => b,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(None),
            Err(e) => return Err(e).with_context(|| path.display().to_string()),
        };
        let hash = bytes.split_off(bytes.len().saturating_sub(8));
        if hash != hash64(&bytes).to_le_bytes() {
            return Ok(self.damaged(file));
        }
        self.used(file);
        Ok(Some(bytes))
    }

    /// `file` marked used now (the eviction's order): is there one?
    fn used(&self, file: &str) -> bool {
        std::fs::File::options().write(true).open(self.dir.join(file)).and_then(|f| f.set_modified(std::time::SystemTime::now())).is_ok()
    }

    /// Store `bytes` as `file`.
    fn write(&self, file: &str, bytes: &[u8]) -> Result<()> {
        use std::io::Write;
        static WRITES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let n = WRITES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        std::fs::create_dir_all(&self.dir).with_context(|| format!("creating {}", self.dir.display()))?;
        let tmp = self.dir.join(format!(".{file}.{}.{n}", std::process::id()));
        let mut f = std::fs::File::create(&tmp).with_context(|| tmp.display().to_string())?;
        f.write_all(bytes)?;
        f.write_all(&hash64(bytes).to_le_bytes())?;
        Ok(std::fs::rename(&tmp, self.dir.join(file))?)
    }

    /// A damaged file, said and removed: none is stored.
    fn damaged<T>(&self, file: &str) -> Option<T> {
        let path = self.dir.join(file);
        eprintln!("[asm build] the kernel cache's {} is DAMAGED: removed, rebuilt", path.display());
        let _ = std::fs::remove_file(&path);
        None
    }

    /// The least recently used files removed until the rest fit `cap` bytes.
    fn evict(&self, cap: u64) -> Result<()> {
        let mut files: Vec<(std::time::SystemTime, u64, PathBuf)> = Vec::new();
        for e in std::fs::read_dir(&self.dir)?.flatten() {
            // (Another process may remove it meanwhile.)
            let Ok(m) = e.metadata() else { continue };
            files.push((m.modified()?, m.len(), e.path()));
        }
        files.sort();
        let mut total: u64 = files.iter().map(|f| f.1).sum();
        for (_, size, path) in files {
            if total <= cap {
                break;
            }
            let _ = std::fs::remove_file(&path);
            total -= size;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use celeste_core::lua_f64::LuaF64;
    use celeste_core::pico8_num::Pico8Num;
    use celeste_tracer::trace::start::Start;

    use super::{KernelLanes, Store};
    use crate::abstraction::Level;
    use crate::settings::{Category, Run, Settings};

    /// A store of a test's own, removed when dropped.
    struct Scratch {
        store: Store,
        _dir: crate::storage::bench::Scratch,
    }

    impl Scratch {
        fn new(what: &str) -> Scratch {
            let dir = crate::storage::bench::Scratch::new(&format!("kernels-{what}")).expect("a scratch dir");
            Scratch { store: Store::at(dir.path()), _dir: dir }
        }

        /// Its files' names and bytes, in order.
        fn files(&self) -> Vec<(String, Vec<u8>)> {
            let mut files: Vec<(String, Vec<u8>)> = std::fs::read_dir(&self.store.dir).expect("the store").flatten().map(|f| (f.file_name().to_string_lossy().into_owned(), std::fs::read(f.path()).expect("read"))).collect();
            files.sort();
            files
        }

        /// One byte of `file` flipped.
        fn damage(&self, file: &str) {
            let path = self.store.dir.join(file);
            let mut bytes = std::fs::read(&path).expect("read");
            bytes[100] ^= 1;
            std::fs::write(&path, bytes).expect("write");
        }
    }

    fn key<N: KernelLanes>(s: &Settings, level: &str) -> super::Key {
        super::key::<N>(&Start::of(&Run::new(s, Level::parse(level).expect("level"))).expect("the start")).expect("key")
    }

    /// A SET'S KEY MOVES WITH WHAT ITS TRACE READS, and with no other setting:
    /// room (3,0) as any% searches it, against every setting changed. (That
    /// the trace reads nothing else, the compiler checks: it takes a `Start`.)
    #[test]
    fn a_sets_key_moves_with_what_its_trace_reads() {
        let base = Settings { room: (3, 0), loading_jank: Some(4), ..Default::default() };
        let at = key::<Pico8Num>(&base, "r0sx");
        let same: Vec<(&str, Settings)> = vec![
            ("the threads", Settings { threads: Some(3), ..base.clone() }),
            ("a diagnostic", Settings { phases: true, ..base.clone() }),
            ("level -1", Settings { level_minus_one: Some(94), ..base.clone() }),
            ("the concrete seeds", Settings { concrete_balloon_seeds: Some("0".to_string()), ..base.clone() }),
            ("what wins the room", Settings { category: Category::Hundred, ..base.clone() }),
            ("a synthetic win", Settings { win_at: Some((9, 9, 101, 101)), ..base.clone() }),
            ("100%'s loading frame, which updates a fall floor more", Settings { category: Category::Hundred, loading_jank: Some(3), ..base.clone() }),
        ];
        for (what, s) in &same {
            assert_eq!(at.name, key::<Pico8Num>(s, "r0sx").name, "{what} changes no kernel");
        }
        let moved: Vec<(&str, Settings)> = vec![
            ("the room", Settings { room: (4, 2), ..base.clone() }),
            ("the region grid", Settings { region: Some((8, 6)), ..base.clone() }),
            ("the split frame", Settings { split_frame: true, ..base.clone() }),
            ("no diagonal dashes", Settings { category: Category::Nodiag, ..base.clone() }),
            ("a loading frame that updates the spawn", Settings { loading_jank: Some(1), ..base.clone() }),
            ("the balloons' seeds", Settings { balloon_seeds: Some("0".to_string()), ..base.clone() }),
        ];
        for (what, s) in &moved {
            assert_ne!(at.name, key::<Pico8Num>(s, "r0sx").name, "{what}: the key did not move");
        }
        assert_ne!(at.name, key::<Pico8Num>(&base, "r0sxn").name, "the level");
        assert_ne!(at.name, key::<LuaF64>(&base, "r0sx").name, "the arithmetic");
        let text = at.text;
        assert!(text.contains(super::SOURCES) && text.contains("LLVM version") && text.contains("-mattr=") && text.contains("glibc "), "{text}");
    }

    /// ONE IR IS COMPILED ONCE, whoever asks; another IR is other code. A
    /// damaged file is not used: it is compiled again.
    #[test]
    fn one_ir_is_compiled_once() {
        let scratch = Scratch::new("code");
        let store = &scratch.store;
        let ir = |ret: &str| format!("source_filename = \"kernel\"\ntarget triple = \"x86_64-unknown-linux-gnu\"\ndefine i32 @kernel() {{\n  ret i32 {ret}\n}}\n");
        let (name, code, secs) = store.code(&ir("1"), "a").expect("built");
        assert!(secs.is_some() && code.so.starts_with(b"\x7fELF"));
        let (again, cached, secs) = store.code(&ir("1"), "b").expect("cached");
        assert!(secs.is_none(), "the same IR was compiled twice");
        assert!((&again, &cached.so, cached.text_digest, cached.frame_bytes) == (&name, &code.so, code.text_digest, code.frame_bytes));
        let (other, _, secs) = store.code(&ir("2"), "a").expect("built");
        assert!(secs.is_some() && other != name, "another IR");
        scratch.damage(&format!("{name}.code"));
        let (_, rebuilt, secs) = store.code(&ir("1"), "a").expect("rebuilt");
        assert!(secs.is_some() && rebuilt.so == code.so, "a damaged file was used");
        assert!(store.code(&ir("1"), "a").expect("cached").2.is_none());
    }

    /// PAST THE CAP THE LEAST RECENTLY USED FILES GO, whatever they are.
    #[test]
    fn past_the_cap_the_least_recently_used_files_go() {
        let scratch = Scratch::new("evict");
        let store = &scratch.store;
        let names = || scratch.files().into_iter().map(|f| f.0).collect::<Vec<_>>();
        for f in ["a.set", "b.code", "c.recipe", ".d.code.1.0"] {
            store.write(f, &[0; 92]).expect("write");
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        store.evict(400).expect("evict");
        assert_eq!(names().len(), 4, "they fit");
        assert!(store.read("a.set").expect("read").is_some_and(|b| b == [0; 92]));
        store.evict(399).expect("evict");
        assert_eq!(names(), [".d.code.1.0", "a.set", "c.recipe"], "the least recently used one went");
        store.evict(100).expect("evict");
        assert_eq!(names(), ["a.set"], "the last one used stays");
    }

    /// CACHED = FRESH: per case, two fresh builds store the same files
    /// (recipes and code, byte for byte; `r0sx`: its walk); a build after them
    /// loads the set; one whose set is gone traces it again (`r0sx`: lowers the
    /// stored walk) and compiles nothing; one that finds
    /// a kernel's code damaged compiles that kernel. Each has the same kernel
    /// text and the same KEY LAYOUTS. Room (1,0) r0sx, and room (6,0) r0sxf
    /// split, whose ten platforms are one joint field (`shape::JOINT`).
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s kernels traced four times, room (6,0)'s three times, ~60 s"]
    fn a_cached_kernel_set_is_the_fresh_one() {
        use super::super::asm_kernel::Registry;
        let cases = [("r0sx", Settings::default()), ("r0sxf", Settings { room: (6, 0), split_frame: true, ..Settings::default() })];
        for (case, (level, s)) in cases.iter().enumerate() {
            let run = Run::new(s, Level::parse(level).expect("level"));
            let set = format!("{}.set", key::<Pico8Num>(s, level).name);
            let stores = [0, 1].map(|i| Scratch::new(&format!("set-{case}-{i}")));
            let build = |i: usize| Registry::<Pico8Num>::build_with(&run, Some(&stores[i].store)).expect("a build");
            let fresh = [0, 1].map(build);
            let files = stores[0].files();
            assert!(files == stores[1].files(), "room {:?}: two fresh builds store the same files", s.room);
            let n = fresh[0].len() as u64;
            assert_eq!(files.iter().filter(|f| f.0.ends_with(".walk")).count(), (*level == "r0sx") as usize, "the exact level's walk is kept");
            assert!(files.iter().any(|f| f.0 == set) && fresh[0].set().compiled > 0 && !fresh[0].set().hit, "a fresh build traces and compiles its set");
            let is_the_fresh_one = |what: &str, r: &Registry<Pico8Num>| {
                assert_eq!(r.text_digest(), fresh[0].text_digest(), "room {:?}, {what}: the kernels are the fresh ones", s.room);
                assert!(r.key_layouts() == fresh[0].key_layouts(), "room {:?}, {what}: the key layouts are the fresh ones'", s.room);
                assert!(stores[0].files() == files, "room {:?}, {what}: the store is the fresh build's", s.room);
            };
            let cached = build(0);
            assert!(cached.set().hit && cached.set().kernels == n);
            is_the_fresh_one("cached", &cached);
            let layouts = cached.key_layouts();
            let joint = layouts.iter().filter(|l| l.1.iter().any(|(r, _)| !r.joint.is_empty())).count();
            assert_eq!(joint > 0, s.room == (6, 0), "room {:?}: {joint} of {} kernels key a joint field", s.room, layouts.len());
            std::fs::remove_file(stores[0].store.dir.join(&set)).expect("the set");
            let traced = build(0);
            assert!(!traced.set().hit && traced.set().compiled == 0, "the code of every kernel is cached by its IR");
            is_the_fresh_one("traced again", &traced);
            if case == 0 {
                let code = &files.iter().find(|f| f.0.ends_with(".code")).expect("a kernel's code").0;
                stores[0].damage(code);
                let rebuilt = build(0);
                assert!(!rebuilt.set().hit && rebuilt.set().compiled == 1, "a damaged file is compiled again");
                is_the_fresh_one("rebuilt", &rebuilt);
            }
        }
    }
}
