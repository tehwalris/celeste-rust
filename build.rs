//! THE KERNEL CACHE'S KEY (`compiled::cache`): a hash of every file a kernel
//! is a function of, and the build's profile. That is the tracer's crate and
//! those below it (`crates/`), the Lua and the cart it embeds, and the
//! manifests: `src/` is above them, so no file of it can change a kernel
//! (`conventions` checks what the compiler read of them against `TREES`).
//! Under the feature `full-kernel-key` (`./check.sh all`) it is every source
//! file: a kernel set cached by a build is then only ever loaded by a build
//! of the same sources.

use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};

const TREES: [&str; 3] = ["crates", "lua", "cart"];
const FILES: [&str; 3] = ["Cargo.toml", "Cargo.lock", "build.rs"];

fn files(dir: &Path, out: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(dir) else { return };
    for e in entries.flatten() {
        let p = e.path();
        if p.is_dir() {
            if p.file_name().is_some_and(|n| n != "target") {
                files(&p, out);
            }
        } else {
            out.push(p);
        }
    }
}

fn main() {
    let full = std::env::var_os("CARGO_FEATURE_FULL_KERNEL_KEY").is_some();
    let trees: Vec<&str> = TREES.into_iter().chain(full.then_some("src")).collect();
    let mut all: Vec<PathBuf> = FILES.iter().map(PathBuf::from).collect();
    for t in &trees {
        files(Path::new(t), &mut all);
        println!("cargo:rerun-if-changed={t}");
    }
    for f in FILES {
        println!("cargo:rerun-if-changed={f}");
    }
    all.sort();
    let mut h = std::collections::hash_map::DefaultHasher::new();
    for p in &all {
        p.hash(&mut h);
        std::fs::read(p).unwrap_or_else(|e| panic!("{}: {e}", p.display())).hash(&mut h);
    }
    // The profile: one checkout's quick and release builds are other code.
    for var in ["PROFILE", "OPT_LEVEL", "DEBUG"] {
        std::env::var(var).unwrap_or_default().hash(&mut h);
    }
    println!("cargo:rustc-env=KERNEL_SOURCES={:016x} ({} files)", h.finish(), all.len());
    // EVERY SOURCE FILE: the key of what `src/` computes (the level -1 table,
    // whose builder calls the frame, the replay and the concrete search).
    let mut src = Vec::new();
    files(Path::new("src"), &mut src);
    src.sort();
    println!("cargo:rerun-if-changed=src");
    for p in &src {
        p.hash(&mut h);
        std::fs::read(p).unwrap_or_else(|e| panic!("{}: {e}", p.display())).hash(&mut h);
    }
    println!("cargo:rustc-env=ALL_SOURCES={:016x}", h.finish());
    println!("cargo:rustc-env=KERNEL_TREES={}", TREES.join(" "));
    // The profile's NAME (`quick`, `release`; cargo gives an inherited
    // profile's base as PROFILE): the directory under the target dir.
    let out = std::env::var("OUT_DIR").unwrap_or_default();
    let parts: Vec<&str> = out.split('/').collect();
    let name = parts.windows(2).rev().find(|w| w[1] == "build").map_or("unknown", |w| w[0]);
    println!("cargo:rustc-env=BUILD_PROFILE={name}");
}
