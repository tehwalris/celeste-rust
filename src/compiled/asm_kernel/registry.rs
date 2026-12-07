//! THE KERNEL SET of a start room (`Registry`): its kernels loaded from the
//! cache or built (the room's shapes traced, each (shape, region)'s fused
//! fork-free graph emitted and compiled, near-alike ones as one function), and
//! blocks dispatched to them; what a build costs and makes, for the tools.

use std::collections::HashMap;
use std::sync::Arc;

use anyhow::{Context, Result};
use celeste_engine::runtime2::{ColRepr, Rt2, Template};
use celeste_tracer::trace::lower::LoweredFrame;
use celeste_tracer::trace::start::Start;

use super::{AsmBody, AsmKernel, BodyCols, KernelLanes};
use crate::compiled::cache::{self, Store};
use crate::par::Pool;
use crate::settings::Run;
use crate::storage::stats::S;
use crate::storage::unit::UnitSink;
use crate::trace::walk::{Region, RegionGrid};
use crate::transpile::asm::{Loaded, OverBudget, SYM};

/// A KERNEL SET'S START-UP: a cache hit's load, or a build's tracing and
/// assembly; its kernels, and those of them compiled (the others' code was
/// cached).
#[derive(Clone, Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct KernelSet {
    pub hit: bool,
    pub load_s: f64,
    pub trace_s: f64,
    pub assemble_s: f64,
    pub kernels: u64,
    #[serde(default)]
    pub compiled: u64,
}

/// The start room's assembled kernels for one level.
pub struct Registry<N: KernelLanes> {
    /// One kernel per reached (shape, region); a missing key is a coverage gap.
    pub(super) kernels: Set<N>,
    /// The region grid the set was built on.
    grid: Option<RegionGrid>,
    /// Its start-up's walls: a build's, or a cache hit's load.
    set: KernelSet,
}

impl<N: KernelLanes> Registry<N> {
    pub fn len(&self) -> usize {
        self.kernels.len()
    }

    pub(crate) fn set(&self) -> &KernelSet {
        &self.set
    }

    /// Kernel `k`'s text digest (`Compiled::text_digest`): what a tool that
    /// rebuilds it checks its own against.
    pub(crate) fn digest_of(&self, k: (u64, Option<Region>)) -> Option<u64> {
        self.kernels.get(&k).map(|v| v.compiled.text_digest)
    }

    #[cfg(test)]
    pub(crate) fn text_digest(&self) -> u64 {
        text_digest(&self.kernels)
    }

    /// Run `chunk` (rows in cell order) on the matching kernels; `false` on a
    /// miss or a decline.
    pub fn run_chunk(&self, chunk: &Rt2<N>, cell_in: &[u32], lanes: &[usize], sink: &mut UnitSink<N>) -> bool {
        sink.stats.add(S::KernelCalls, 1);
        // Regions only for shapes with a PLAYER (not `player_spawn`).
        let Some(grid) = self.grid.filter(|_| !chunk.player_objects().is_empty()) else {
            return self.run_key(chunk, None, lanes, sink);
        };
        // The unit's live lanes bucketed by region, each bucket cut into
        // slices of 16 (a slice may span id groups): a unit's cell order
        // changes region every ~12 rows, so slices in lane order would run
        // once per region they hold.
        let mut by_region: Vec<(Option<Region>, usize)> =
            lanes.iter().map(|&l| (crate::storage::cells::region_of(grid, cell_in[l]), l)).collect();
        by_region.sort_unstable();
        by_region.chunk_by(|a, b| a.0 == b.0).all(|run| self.run_key(chunk, run[0].0, &run.iter().map(|&(_, l)| l).collect::<Vec<_>>(), sink))
    }

    fn run_key(&self, chunk: &Rt2<N>, key: Option<Region>, lanes: &[usize], sink: &mut UnitSink<N>) -> bool {
        match self.kernels.get(&(chunk.shape_hash(), key)) {
            Some(k) => k.run(chunk, lanes, sink),
            None => {
                eprintln!(
                    "[asm] MISS: no kernel for shape {:#018x} key {key:?} ({} lanes); registry has {} kernels over shapes {:?}",
                    chunk.shape_hash(),
                    lanes.len(),
                    self.kernels.len(),
                    self.kernels.keys().map(|k| format!("{:#018x}", k.0)).collect::<std::collections::BTreeSet<_>>(),
                );
                false
            }
        }
    }

    /// `run`'s kernel set (GBs), loaded or built.
    pub(crate) fn of(run: &Run) -> Registry<N> {
        match run.settings.region_grid() {
            Some(g) => eprintln!("[region] kernels keyed on a {} px grid, player speed asserted within [-{}, {}] px", g.px, g.speed, g.speed),
            None => eprintln!("[region] no region key (--region off)"),
        }
        let reg = Self::build_on_thread(run, Store::default()).unwrap_or_else(|e| panic!("building ASM kernels for {}: {e:#}", run.level));
        eprintln!("ASM kernels ENABLED ({}, {}): {} start-room shapes assembled", run.level, N::NAME, reg.len());
        reg
    }

    /// `build_with` on a big-stack thread of its own, freed pages kept a second
    /// meanwhile: purged at once they cost the build a third of its walk in TLB
    /// shootdowns.
    pub(super) fn build_on_thread(run: &Run, store: Store) -> Result<Registry<N>> {
        crate::compiled::set_purge_delay(1000);
        let run = run.clone();
        let built = std::thread::Builder::new().stack_size(256 << 20).spawn(move || Self::build_with(&run, &store)).expect("spawn asm-kernel builder").join();
        crate::compiled::set_purge_delay(crate::compiled::PURGE_DELAY_MS);
        // Purge what the (exited) builder threads freed under the delay.
        crate::par::collect_freed();
        built.map_err(|_| anyhow::anyhow!("the kernel builder panicked"))?
    }

    /// `run`'s kernel set as `store` holds it, else traced, built and stored.
    pub(crate) fn build_with(run: &Run, store: &Store) -> Result<Registry<N>> {
        let t = std::time::Instant::now();
        let start = N::start(run).context("the start of the ASM kernels' walk")?;
        let key = cache::key(&start)?;
        let (kernels, set) = match loaded_set(run, store, &key, t)? {
            Some(loaded) => loaded,
            None => built_set(run, &start, store, &key, t)?,
        };
        crate::search::events::record(crate::search::events::Event::Kernels(set.clone()));
        Ok(Registry { kernels, grid: run.settings.region_grid(), set })
    }
}

/// A start room's kernels, by shape and region.
type Set<N> = HashMap<(u64, Option<Region>), AsmKernel<N>>;

/// `key`'s set as `store` holds it, if it holds all of it (its start-up began
/// at `t0`): each function's code loaded, then each kernel's recipe read and its
/// kernel made, as a build makes them, on every worker, the largest first.
fn loaded_set<N: KernelLanes>(run: &Run, store: &Store, key: &cache::Key, t0: std::time::Instant) -> Result<Option<(Set<N>, KernelSet)>> {
    let Some(mut set) = store.load(key)? else { return Ok(None) };
    let (room, threads) = (run.room(), run.settings.threads());
    let pool = Pool::new(threads);
    let mut names: Vec<String> = set.iter().map(|k| k.code.clone()).collect();
    names.sort_unstable();
    names.dedup();
    let codes = pool.map(names.len(), |i| {
        let code = store.stored_code(&names[i])?;
        code.map(|c| Ok((c.text_digest, Arc::new(Loaded::of(&c, &names[i], SYM)?)))).transpose()
    })?;
    let Some(codes) = codes.into_iter().collect::<Option<Vec<_>>>() else { return Ok(None) };
    let codes: HashMap<String, (u64, Arc<Loaded>)> = names.into_iter().zip(codes).collect();
    let made = pool.map_mut(&mut set, |k| k.bytes, |_, k| {
        let (text, loaded) = &codes[&k.code];
        let Some(recipe) = store.stored_recipe::<N>(k, *text)? else { return Ok(None) };
        Ok(Some(((recipe.shape, recipe.region), AsmKernel::of(recipe, loaded.clone(), room)?)))
    })?;
    let n = made.len();
    let Some(mut kernels) = made.into_iter().collect::<Option<Set<N>>>() else { return Ok(None) };
    anyhow::ensure!(kernels.len() == n, "the kernel cache's set {} holds a kernel twice", key.name);
    let t_made = t0.elapsed().as_secs_f64();
    unify(&mut kernels, threads)?;
    let load_s = t0.elapsed().as_secs_f64();
    eprintln!("[asm build] {n} kernels: kernel cache HIT {}, {load_s:.2}s (loaded {t_made:.2} s, unified {:.2} s); kernel text {:016x}", key.name, load_s - t_made, text_digest(&kernels));
    Ok(Some((kernels, KernelSet { hit: true, load_s, kernels: n as u64, ..Default::default() })))
}

/// `key`'s set traced from `start`, built and stored (its start-up began at
/// `t0`).
fn built_set<N: KernelLanes>(run: &Run, start: &Start<N>, store: &Store, key: &cache::Key, t0: std::time::Instant) -> Result<(Set<N>, KernelSet)> {
    let (room, threads) = (run.room(), run.settings.threads());
    let walked = cache::walk(start, threads, store).context("tracing the start room for ASM kernels")?;
    let refs = N::lower(walked, threads)?;
    let mut functions = crate::transpile::share::functions(&refs, threads)?;
    let trace_s = t0.elapsed().as_secs_f64();
    let t_asm = std::time::Instant::now();
    // The largest first (the set's critical path); a build recurses deeply.
    let pool = Pool::new(threads).stack(128 << 20);
    let size = |f: &Vec<usize>| f.iter().map(|si| refs[*si].fused.len()).max().unwrap_or(0);
    let built = pool.map_mut(&mut functions, |f| size(f) as u64, |_, f| {
        let t = std::time::Instant::now();
        let (recipes, ll) = N::emit(&members(&refs, f)).map_err(|e| over_budget_advice(e, run.settings.region_grid()))?;
        let emit_s = t.elapsed().as_secs_f64();
        let name = recipes[0].compiled.name.clone();
        let (file, code, secs) = store.code(&ll, &name).with_context(|| format!("building shape {} ({name}, region {:?})", f[0], recipes[0].region))?;
        let loaded = Arc::new(Loaded::of(&code, &name, SYM)?);
        let kernels = recipes.into_iter().map(|mut recipe| {
            recipe.compiled.built(&code);
            let stored = store.recipe(&recipe, file.clone())?;
            Ok(((recipe.shape, recipe.region), AsmKernel::of(recipe, loaded.clone(), room)?, stored))
        });
        Ok((kernels.collect::<Result<Vec<_>>>()?, emit_s, secs))
    })?;
    let mut kernels = HashMap::new();
    let mut entry: Vec<cache::Stored> = Vec::new();
    // The workers' seconds emitting IR, in `llc`, in `as` and `ld`; the
    // functions compiled; the slowest `llc` (its seconds and function).
    let (mut emit_s, mut spent, mut compiled, mut slowest) = (0f64, crate::transpile::asm::BuildSecs::default(), 0u64, (0f64, 0usize));
    for (fi, (made, emit, secs)) in built.into_iter().enumerate() {
        emit_s += emit;
        if let Some(s) = secs {
            compiled += 1;
            spent.llc += s.llc;
            spent.link += s.link;
            if s.llc > slowest.0 {
                slowest = (s.llc, fi);
            }
        }
        for ((shape, key), kernel, stored) in made {
            entry.push(stored);
            anyhow::ensure!(kernels.insert((shape, key), kernel).is_none(), "two start-room frames of shape {shape:#x}, region {key:?}");
        }
    }
    unify(&mut kernels, threads)?;
    store.store(key, &entry)?;
    let assemble_s = t_asm.elapsed().as_secs_f64();
    let slowest = match compiled {
        0 => String::new(),
        _ => format!(" (slowest llc {:.2}s, shape {} of {} fused nodes)", slowest.0, functions[slowest.1][0], size(&functions[slowest.1])),
    };
    eprintln!(
        "[asm build] {} kernels in {} functions: trace {trace_s:.2}s, assemble {assemble_s:.2}s ({} workers' seconds: IR {emit_s:.1}, llc {:.1}, as and ld {:.1}), {compiled} compiled{slowest}, the others' code cached; kernel cache MISS {}, stored; kernel text {:016x}",
        kernels.len(),
        functions.len(),
        pool.workers(functions.len()),
        spent.llc,
        spent.link,
        key.name,
        text_digest(&kernels),
    );
    let n = kernels.len() as u64;
    Ok((kernels, KernelSet { trace_s, assemble_s, kernels: n, compiled, ..Default::default() }))
}

/// The frames `f` of `refs`, with their places.
pub(crate) fn members<'r, N: KernelLanes>(refs: &'r [LoweredFrame<N>], f: &[usize]) -> Vec<(usize, &'r LoweredFrame<N>)> {
    f.iter().map(|si| (*si, &refs[*si])).collect()
}

/// A kernel refused for its size (`transpile::asm::OverBudget`), told how a
/// run avoids it: a finer region grid (a multiple of 8 px) quarters a
/// kernel's area. Any other error as it is.
pub(super) fn over_budget_advice(e: anyhow::Error, grid: Option<RegionGrid>) -> anyhow::Error {
    if e.downcast_ref::<OverBudget>().is_none() {
        return e;
    }
    match grid {
        Some(g) if g.px > 8 => e.context(format!("the kernels are keyed on a {} px region grid: `--region {},{}` makes smaller ones", g.px, (g.px / 2 / 8).max(1) * 8, g.speed)),
        Some(g) => e.context(format!("the kernels are keyed on the finest region grid ({} px): no finer one makes smaller kernels", g.px)),
        None => e.context("the kernels have no region key (`--region off`): a region grid makes smaller ones"),
    }
}

/// `run`'s start-room set traced and lowered, whatever is cached.
pub(crate) fn lowered<N: KernelLanes>(run: &Run) -> Result<Vec<LoweredFrame<N>>> {
    let threads = run.settings.threads();
    N::lower(N::walk(&N::start(run)?, threads).context("tracing the start room")?, threads)
}

/// One function of a start room's set and what building it costs (`bench`).
pub struct KernelCost {
    /// Its first kernel's name and region; the kernels it is.
    pub sym: String,
    pub region: Option<Region>,
    pub kernels: usize,
    /// Its kernels' fused graphs' nodes, and their bodies.
    pub fused_nodes: usize,
    pub bodies: usize,
    /// Its IR's bytes and the parts it is cut into (0: whole); or its live
    /// instructions, refused over the budget (`transpile::asm::OverBudget`).
    pub emitted: std::result::Result<(usize, usize), usize>,
    /// `llc`'s seconds (`None`: not built).
    pub llc: Option<f64>,
}

/// THE KERNEL BUILD, measured (`rewrite bench kernels`): `run`'s start-room set
/// as a build without the cache makes it, each function's IR written to `ir`
/// (`<sym>.ll`) and, with `build`, built ONE AT A TIME (`llc`'s wall time its
/// own); `each` sees every function.
pub fn bench_build<N: KernelLanes>(run: &Run, ir: Option<&std::path::Path>, build: bool, mut each: impl FnMut(&KernelCost) -> Result<()>) -> Result<()> {
    let refs = lowered::<N>(run)?;
    if let Some(dir) = ir {
        std::fs::create_dir_all(dir)?;
    }
    for f in crate::transpile::share::functions(&refs, run.settings.threads())? {
        let frames = members(&refs, &f);
        let (si, first) = frames[0];
        let sym = celeste_tracer::recipe::kernel_name(first.node.0, si);
        let sum = |of: fn(&LoweredFrame<N>) -> usize| frames.iter().map(|f| of(f.1)).sum();
        let mut cost = KernelCost { sym, region: first.node.1, kernels: f.len(), fused_nodes: sum(|f| f.fused.len()), bodies: sum(|f| f.bodies.len()), emitted: Err(0), llc: None };
        match N::emit(&frames) {
            Ok((_, ll)) => {
                cost.emitted = Ok((ll.len(), ll.matches(&format!("define internal void @{SYM}.p")).count()));
                if let Some(dir) = ir {
                    std::fs::write(dir.join(format!("{}.ll", cost.sym)), &ll)?;
                }
                if build {
                    let (_, secs) = crate::transpile::asm::build(&ll, &cost.sym).with_context(|| format!("building {}", cost.sym))?;
                    cost.llc = Some(secs.llc);
                }
            }
            Err(e) => match e.downcast_ref::<OverBudget>() {
                Some(o) => cost.emitted = Err(o.live),
                None => return Err(e.context(format!("emitting shape {si}"))),
            },
        }
        each(&cost)?;
    }
    Ok(())
}

/// THE KERNELS' CODE, fingerprinted (`rewrite estimate kernels`): `run`'s
/// start-room set traced, lowered and emitted as a build does, not built (so
/// no toolchain in it): its kernels, and a digest of its functions, each its
/// IR, its kernels' places in the set and their error's logic.
pub(crate) fn ir_digest<N: KernelLanes>(run: &Run) -> Result<(usize, u64)> {
    use crate::storage::bench::bytes_hash;
    let refs = lowered::<N>(run)?;
    let mut functions = crate::transpile::share::functions(&refs, run.settings.threads())?;
    let pool = Pool::new(run.settings.threads()).stack(128 << 20);
    let irs = pool.map_mut(&mut functions, |f| refs[f[0]].fused.len() as u64, |_, f| {
        let (recipes, ll) = N::emit(&members(&refs, f))?;
        let kernels: Vec<_> = recipes.iter().map(|r| (&r.compiled.name, r.region.map(|r| (r.ix, r.iy)), &r.error)).collect();
        Ok(bytes_hash(bytes_hash(ll.len() as u64, ll.as_bytes()), &bincode::serialize(&kernels)?))
    })?;
    Ok((refs.len(), irs.iter().fold(0, |h, ir| bytes_hash(h, &ir.to_le_bytes()))))
}

/// A kernel set's text, fingerprinted: each kernel's (shape, region) and
/// text digest (`Compiled::text_digest`), in key order.
fn text_digest<N: KernelLanes>(kernels: &Set<N>) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut all: Vec<((u64, Option<Region>), u64)> = kernels.iter().map(|(k, v)| (*k, v.compiled.text_digest)).collect();
    all.sort_unstable();
    let mut h = std::collections::hash_map::DefaultHasher::new();
    all.hash(&mut h);
    h.finish()
}

/// Give every outcome template of a SHAPE the union template (a cell is
/// typed if any outcome varies it or two disagree: `ColRepr::join`) and
/// map every body onto its columns (`BodyCols`).
fn unify<N: KernelLanes>(by_shape: &mut Set<N>, threads: usize) -> Result<()> {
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
    let unions: HashMap<u64, Arc<Template<N>>> = unions.into_iter().map(|(k, v)| (k, Arc::new(v))).collect();
    let mut kernels: Vec<&mut AsmKernel<N>> = by_shape.values_mut().collect();
    let widened: usize = Pool::new(threads).map_mut(&mut kernels, |k| k.bodies.len() as u64, |_, k| apply_union(k, &unions))?.into_iter().sum();
    let total = |n: fn(&AsmKernel<N>) -> usize| by_shape.values().map(n).sum::<usize>();
    eprintln!(
        "[asm build] {} output shapes over {} outcome templates ({widened} template cells widened uniform -> typed by the union); {} bodies, {} fused nodes over {} input shapes",
        unions.len(),
        total(|k| k.acc_templates.len()),
        total(|k| k.bodies.len()),
        total(|k| k.fused_nodes),
        by_shape.len(),
    );
    Ok(())
}

/// `kernel`'s outcomes given their shapes' `unions`, its bodies their
/// columns there; the cells the unions widened uniform -> typed.
fn apply_union<N: KernelLanes>(kernel: &mut AsmKernel<N>, unions: &HashMap<u64, Arc<Template<N>>>) -> Result<usize> {
    for t in &mut kernel.acc_templates {
        t.union = unions
            .get(&t.shape_hash)
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("no union template for output shape {:#x}", t.shape_hash))?;
    }
    let varying: Vec<Vec<usize>> = kernel.acc_templates.iter().map(|t| crate::storage::unit::varying(&t.union)).collect();
    let cols = |b: &AsmBody| {
        let t = &kernel.acc_templates[b.outcome];
        BodyCols::of(b, &t.union, &varying[b.outcome], &t.own)
    };
    let body_cols = kernel.bodies.iter().map(cols).collect::<Result<_>>()?;
    kernel.body_cols = body_cols;
    Ok(kernel.acc_templates.iter().map(|t| t.union.cols.iter().zip(t.own.cols.iter()).filter(|(u, o)| !matches!(u, ColRepr::Uniform(_)) && matches!(o, ColRepr::Uniform(_))).count()).sum())
}

/// `run`'s kernel set BUILT COLD, as a search that misses the kernel cache
/// builds and stores it, into a scratch cache (`estimate run --startup`):
/// its seconds, the build thread's end (the purge after it) included.
pub(crate) fn cold_build_s<N: KernelLanes>(run: &Run) -> Result<f64> {
    let root = crate::storage::bench::ScratchDir::new("estimate-kernels")?;
    let t = std::time::Instant::now();
    Registry::<N>::build_on_thread(run, Store::at(root.path()))?;
    Ok(t.elapsed().as_secs_f64())
}
