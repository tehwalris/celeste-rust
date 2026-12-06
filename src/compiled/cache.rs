//! THE KERNEL CACHE: a start room's kernel set kept as its recipes
//! (`asm_kernel::Recipe`) and built code, so a process that needs a set
//! another process already built loads it instead of tracing, lowering and
//! building it again (most of a check tier's time is kernel builds).
//!
//! An entry is keyed on everything the set is a function of, so a hit is
//! the set this binary would build:
//! - the sources a kernel is a function of, and the profile (`build.rs`: the
//!   tracer's crate and those below it, lua/, cart/, the manifests; every
//!   source file under the feature `full-kernel-key`);
//! - the traced program's text (`trace::cart::sources`);
//! - the run's settings (all of them but the thread count, the
//!   diagnostics and level -1's horizon, which change no kernel) and the
//!   level;
//! - the toolchain: `llc`'s version and flags, `as`'s and `ld`'s versions
//!   (`transpile::asm::toolchain`), and the C library's version.
//!
//! An edit outside those sources hits; one inside misses (a search's levels and
//! restarts and a check run's steps share the entries either way). An entry is
//! `ROOT/k<FORMAT>/<key>/`: the key's text, the recipes, one shared object
//! per kernel and a manifest of every file's hash, checked on load (a
//! mismatch is a loud miss and a rebuild, never a use). Written to a
//! process's own directory and renamed into place: of two processes storing
//! one key, whichever rename wins is the entry. Past `CAP_BYTES` the least
//! recently used entries go.

use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};

use anyhow::{anyhow, ensure, Context, Result};

use celeste_tracer::recipe::Recipe;
use super::KernelLanes;

/// The entries' format: a change of `Recipe` or of this layout bumps it.
pub(crate) const KERNEL_CACHE_FORMAT: u32 = 6;

/// The entries' total size past which the least recently used go: room
/// for many big sets (an object room's is 1.3 GB; at 4 GB, processes evicted
/// each other into 3-minute rebuilds).
const CAP_BYTES: u64 = 64 << 30;

/// The sources' and the profile's fingerprint (`build.rs`).
pub(crate) const SOURCES: &str = env!("KERNEL_SOURCES");

/// Where the entries live.
pub(crate) struct Store {
    dir: PathBuf,
}

impl Default for Store {
    fn default() -> Self {
        Store::at(Path::new("/var/tmp/celeste-kernels"))
    }
}

/// An entry's key: its name (a hash) and what it hashes, as text.
pub(crate) struct Key {
    pub(crate) name: String,
    text: String,
}

/// A kernel set as an entry holds it: per kernel its recipe and code.
pub(crate) type Entry<N> = Vec<(Recipe<N>, Vec<u8>)>;

/// The 64-bit hash of `x` (the std's SipHash: the fingerprints of one build
/// only need agree with themselves).
fn hash64(x: impl Hash) -> u64 {
    let mut h = std::collections::hash_map::DefaultHasher::new();
    x.hash(&mut h);
    h.finish()
}

/// The kernels' toolchain and the C library's version, read once.
fn toolchain() -> &'static str {
    static T: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    T.get_or_init(|| {
        // SAFETY: glibc returns a static NUL-terminated string.
        let glibc = unsafe { std::ffi::CStr::from_ptr(libc::gnu_get_libc_version()) }.to_string_lossy().into_owned();
        format!("{}, glibc {glibc}", crate::transpile::asm::toolchain())
    })
}

/// `run`'s kernel set, in `N`'s arithmetic: its key.
pub(crate) fn key<N: KernelLanes>(run: &crate::settings::Run) -> Result<Key> {
    let (level, s) = (run.level, &*run.settings);
    // The settings but those that change no kernel: the threads, the
    // diagnostics and level -1 (a filter on the forward's rows: a search
    // with it loads the set one without it stored).
    let settings = crate::settings::Settings { threads: None, phases: false, level_minus_one: None, ..s.clone() };
    let program = crate::trace::cart::sources(s)?;
    let text = format!(
        "kernel cache format {KERNEL_CACHE_FORMAT}\nsources {SOURCES}, debug assertions {}\n{}\narithmetic {}, level {level}\nsettings {settings:?}\nprogram {:016x} ({} bytes)\n",
        cfg!(debug_assertions),
        toolchain(),
        N::NAME,
        hash64(&program),
        program.len()
    );
    Ok(Key { name: format!("{:016x}{:016x}", hash64((1u8, &text, &program)), hash64((2u8, &text, &program))), text })
}

/// A file's manifest line: its name, size and hash.
fn manifest_line(name: &str, bytes: &[u8]) -> String {
    format!("{name} {} {:016x}\n", bytes.len(), hash64(bytes))
}

impl Store {
    pub(crate) fn at(root: &Path) -> Store {
        Store { dir: root.join(format!("k{KERNEL_CACHE_FORMAT}")) }
    }

    /// The kernel set of `key`, if one is stored and whole (`get`).
    pub(crate) fn load<N: KernelLanes>(&self, key: &Key) -> Result<Option<Entry<N>>> {
        let Some(mut files) = self.get(&key.name, key)? else { return Ok(None) };
        let parsed = (|| -> Result<Entry<N>> {
            let recipes: Vec<Recipe<N>> = bincode::deserialize(&files.remove("recipes.bin").context("no recipes.bin")?).context("the recipes")?;
            let entry = recipes.into_iter().enumerate().map(|(i, r)| Ok((r, files.remove(&format!("k{i}.so")).with_context(|| format!("no k{i}.so"))?))).collect::<Result<Entry<N>>>()?;
            ensure!(files.is_empty(), "files past the kernels: {:?}", files.keys().collect::<Vec<_>>());
            Ok(entry)
        })();
        match parsed {
            Ok(entry) => Ok(Some(entry)),
            Err(e) => {
                self.damaged(&key.name, &e);
                Ok(None)
            }
        }
    }

    /// Store `entry` as `key`'s (`put`).
    pub(crate) fn store<N: KernelLanes>(&self, key: &Key, entry: &[(&Recipe<N>, &[u8])]) -> Result<()> {
        let recipes: Vec<&Recipe<N>> = entry.iter().map(|(r, _)| *r).collect();
        let mut files = vec![("recipes.bin".to_string(), bincode::serialize(&recipes)?)];
        files.extend(entry.iter().enumerate().map(|(i, (_, so))| (format!("k{i}.so"), so.to_vec())));
        self.put(&key.name, key, &files)
    }

    /// The files of the entry named `name`, stored under `key`, by name:
    /// `None` unless it is stored and whole. A damaged entry (a file missing or not its
    /// manifest's, another key) is said, removed, and a miss.
    fn get(&self, name: &str, key: &Key) -> Result<Option<std::collections::BTreeMap<String, Vec<u8>>>> {
        let dir = self.dir.join(name);
        if !dir.exists() {
            return Ok(None);
        }
        match read_entry(&dir, key) {
            Ok(files) => {
                // Recently used (the eviction's order).
                let _ = std::fs::File::options().write(true).open(dir.join("used")).and_then(|f| f.set_modified(std::time::SystemTime::now()));
                Ok(Some(files))
            }
            Err(e) => {
                self.damaged(name, &e);
                Ok(None)
            }
        }
    }

    /// Store `files` as the entry `name` under `key` (unless another
    /// process just did), then evict past the cap.
    fn put(&self, name: &str, key: &Key, files: &[(String, Vec<u8>)]) -> Result<()> {
        std::fs::create_dir_all(&self.dir).with_context(|| format!("creating {}", self.dir.display()))?;
        let tmp = self.dir.join(format!(".{name}.{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&tmp);
        std::fs::create_dir(&tmp)?;
        let mut manifest = String::new();
        for (f, bytes) in std::iter::once(("key.txt", key.text.as_bytes())).chain(files.iter().map(|(f, b)| (f.as_str(), b.as_slice()))) {
            ensure!(!["manifest.txt", "used"].contains(&f), "a cache entry's file named {f}");
            std::fs::write(tmp.join(f), bytes)?;
            manifest.push_str(&manifest_line(f, bytes));
        }
        std::fs::write(tmp.join("manifest.txt"), manifest)?;
        std::fs::write(tmp.join("used"), b"")?;
        // Whichever process's rename wins is the entry.
        if std::fs::rename(&tmp, self.dir.join(name)).is_err() {
            std::fs::remove_dir_all(&tmp)?;
        }
        self.evict(name)
    }

    /// A damaged entry, said and removed.
    fn damaged(&self, name: &str, e: &anyhow::Error) {
        let dir = self.dir.join(name);
        eprintln!("[asm build] kernel cache entry {} is DAMAGED, rebuilt: {e:#}", dir.display());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// The least recently used entries removed until the rest fit the cap
    /// (never `keep`).
    fn evict(&self, keep: &str) -> Result<()> {
        let mut entries: Vec<(std::time::SystemTime, u64, PathBuf)> = Vec::new();
        for e in std::fs::read_dir(&self.dir)?.flatten() {
            let p = e.path();
            let name = e.file_name().to_string_lossy().into_owned();
            if name.starts_with('.') || name == keep || !p.is_dir() {
                continue;
            }
            let used = std::fs::metadata(p.join("used")).and_then(|m| m.modified()).unwrap_or(std::time::UNIX_EPOCH);
            let size = std::fs::read_dir(&p)?.flatten().filter_map(|f| f.metadata().ok()).map(|m| m.len()).sum();
            entries.push((used, size, p));
        }
        let kept = std::fs::read_dir(self.dir.join(keep)).map(|d| d.flatten().filter_map(|f| f.metadata().ok()).map(|m| m.len()).sum()).unwrap_or(0);
        let mut total: u64 = kept + entries.iter().map(|e| e.1).sum::<u64>();
        entries.sort();
        for (_, size, p) in entries {
            if total <= CAP_BYTES {
                break;
            }
            let _ = std::fs::remove_dir_all(&p);
            total -= size;
        }
        Ok(())
    }
}

/// An entry's files but its key, by name: every file its manifest lists,
/// each checked against its line, the key against `key`'s. The files read
/// and hashed on the machine's threads (a big set's entry holds ~1000
/// kernels, 1.3 GB).
fn read_entry(dir: &Path, key: &Key) -> Result<std::collections::BTreeMap<String, Vec<u8>>> {
    let manifest = std::fs::read_to_string(dir.join("manifest.txt")).context("the manifest")?;
    let lines: Vec<&str> = manifest.lines().collect();
    let threads = std::thread::available_parallelism().map_or(1, |n| n.get());
    let read = crate::par::Pool::new(threads).map(lines.len(), |k| {
        let l = lines[k];
        let name = l.split(' ').next().unwrap_or_default();
        let bytes = std::fs::read(dir.join(name)).with_context(|| name.to_string())?;
        ensure!(manifest_line(name, &bytes) == format!("{l}\n"), "{name} is not the manifest's ({l})");
        Ok((name.to_string(), bytes))
    })?;
    let mut files = std::collections::BTreeMap::new();
    for (name, bytes) in read {
        ensure!(!files.contains_key(&name), "the manifest lists {name} twice");
        files.insert(name, bytes);
    }
    ensure!(files.remove("key.txt").ok_or_else(|| anyhow!("no key.txt"))? == key.text.as_bytes(), "the stored key is not this one");
    Ok(files)
}

#[cfg(test)]
mod tests {
    use celeste_core::lua_f64::LuaF64;
    use celeste_core::pico8_num::Pico8Num;

    use crate::abstraction::Level;
    use crate::settings::{Category, Run, Settings};

    /// A MISS FOR EVERY INPUT CHANGED: the key moves with each setting that
    /// shapes a kernel set (and with the arithmetic and the level), not
    /// with the thread count, a diagnostic or level -1; it names the sources'
    /// fingerprint and the toolchain.
    #[test]
    fn a_kernel_cache_key_moves_with_every_input() {
        let level = Level::parse("r0sx").expect("level");
        let base = Settings::default();
        let k = |s: &Settings, l: Level| super::key::<Pico8Num>(&Run::new(s, l)).expect("key").name;
        let at = k(&base, level);
        assert_eq!(at, k(&Settings { threads: Some(3), ..base.clone() }, level), "the threads change no kernel");
        assert_eq!(at, k(&Settings { phases: true, ..base.clone() }, level), "--phases changes no kernel");
        assert_eq!(at, k(&Settings { level_minus_one: Some(94), ..base.clone() }, level), "level -1 changes no kernel");
        let changed: Vec<(&str, Settings)> = vec![
            ("room", Settings { room: (4, 2), ..base.clone() }),
            ("region", Settings { region: Some((8, 6)), ..base.clone() }),
            ("split frame", Settings { split_frame: true, ..base.clone() }),
            ("category", Settings { category: Category::Hundred, ..base.clone() }),
            ("loading jank", Settings { loading_jank: Some(1), ..base.clone() }),
            ("balloon seeds", Settings { balloon_seeds: Some("0".to_string()), ..base.clone() }),
            ("win", Settings { win_at: Some((9, 9, 101, 101)), ..base.clone() }),
        ];
        for (what, s) in &changed {
            assert_ne!(at, k(s, level), "{what}: the key did not move");
        }
        assert_ne!(at, k(&base, Level::parse("r0sxn").expect("level")), "the level");
        assert_ne!(at, super::key::<LuaF64>(&Run::new(&base, level)).expect("key").name, "the arithmetic");
        let text = super::key::<Pico8Num>(&Run::new(&base, level)).expect("key").text;
        assert!(text.contains(super::SOURCES) && text.contains("LLVM version") && text.contains("-mattr=") && text.contains("glibc "), "{text}");
    }

    /// CACHED = FRESH: per case, two fresh builds store the same entry
    /// (recipes and code, byte for byte) and a third build loads it: the
    /// same kernel text and the same KEY LAYOUTS. Room (1,0) r0sx, and room
    /// (6,0) r0sxf split, whose ten exact platforms are keyed by
    /// dependencies (`exact::Deps`; the followers' templates are no
    /// recipe's: `AsmKernel::of` makes them from the level, alike for both).
    /// A damaged entry is a miss, rebuilt.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: three builds each of room (1,0)'s and room (6,0)'s kernels, ~60 s"]
    fn a_cached_kernel_set_is_the_fresh_one() {
        use super::super::asm_kernel::Registry;
        let cases = [("r0sx", Settings::default()), ("r0sxf", Settings { room: (6, 0), split_frame: true, ..Settings::default() })];
        for (case, (level, s)) in cases.iter().enumerate() {
            let run = Run::new(s, Level::parse(level).expect("level"));
            let roots: Vec<std::path::PathBuf> = (0..2).map(|i| std::env::temp_dir().join(format!("celeste-kernel-cache-{}-{case}-{i}", std::process::id()))).collect();
            for r in &roots {
                let _ = std::fs::remove_dir_all(r);
            }
            let stores: Vec<super::Store> = roots.iter().map(|r| super::Store::at(r)).collect();
            let key = super::key::<Pico8Num>(&run).expect("key");
            let entry = |i: usize| -> Vec<(String, Vec<u8>)> {
                let dir = stores[i].dir.join(&key.name);
                let mut files: Vec<(String, Vec<u8>)> = std::fs::read_dir(&dir).expect("the entry").flatten().map(|f| (f.file_name().to_string_lossy().into_owned(), std::fs::read(f.path()).expect("read"))).collect();
                files.sort();
                files
            };
            let fresh: Vec<Registry<Pico8Num>> = stores.iter().map(|st| Registry::build_with(&run, Some(st)).expect("a fresh build")).collect();
            assert_eq!(entry(0), entry(1), "room {:?}: two fresh builds store the same entry", s.room);
            assert!(entry(0).iter().filter(|(n, _)| n.ends_with(".so")).count() == fresh[0].len(), "an entry holds every kernel's code");
            let cached = Registry::<Pico8Num>::build_with(&run, Some(&stores[0])).expect("a cached build");
            assert_eq!(cached.text_digest(), fresh[0].text_digest(), "room {:?}: the cached kernels are the fresh ones", s.room);
            let layouts = cached.key_layouts();
            assert!(layouts == fresh[0].key_layouts(), "room {:?}: the cached kernels' key layouts are the fresh ones'", s.room);
            let with_deps = layouts.iter().filter(|l| l.1.iter().any(|(r, _)| !r.deps.is_empty())).count();
            assert_eq!(with_deps > 0, s.room == (6, 0), "room {:?}: {with_deps} of {} kernels key by dependencies", s.room, layouts.len());
            if case == 0 {
                // A damaged entry is a miss: rebuilt and stored again.
                let so = stores[0].dir.join(&key.name).join("k0.so");
                let mut bytes = std::fs::read(&so).expect("k0.so");
                bytes[100] ^= 1;
                std::fs::write(&so, bytes).expect("write");
                assert!(stores[0].load::<Pico8Num>(&key).expect("load").is_none(), "a damaged entry is not used");
                assert!(!stores[0].dir.join(&key.name).exists(), "a damaged entry is removed");
            }
            for r in &roots {
                let _ = std::fs::remove_dir_all(r);
            }
        }
    }
}
