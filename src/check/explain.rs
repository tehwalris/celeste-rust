//! WHY A KERNEL DECLINES A ROW (`rewrite explain`, the decline report's
//! command): the row's kernel REBUILT as the registry builds it (the walk's
//! frame, its slots and symbol; the digest of `llc`'s text checked against
//! the running kernel's, `Kernels::digest_of`), its fused graph evaluated on
//! the row (`eval::eval`, one lane), and per body that declines it (`live` and
//! `error` both may hold, as the kernel reads them) the error's disjuncts
//! that are not false and their FAILING premises.

use std::collections::HashMap;
use std::fmt::Write as _;

use anyhow::Result;
use celeste_core::arith::Interval;
use celeste_engine::runtime2::{Rt2, AV};

use crate::compiled::{KernelLanes, Kernels};
use crate::search::tree::TreeDir;
use crate::settings::Run;
use crate::storage::layer::Tree;
use crate::storage::Sk;
use crate::transpile::eval::{Lanes, Val};
use crate::transpile::graph::{Graph, NodeId, Op};

/// State `state` of the tree `t` (a state of its layers through step
/// `step`, where the forward ran it) explained: `explain_row` of its row.
pub fn explain<N: KernelLanes>(t: &TreeDir, step: u32, state: Sk) -> Result<String> {
    let tree = Tree::<N>::open(&t.dir, step)?;
    let f = tree.layer_of(state, step)?.ok_or_else(|| anyhow::anyhow!("state {}: in no layer of {} through step {step}", state.show(), t.dir.display()))?;
    let row = tree.row(f, state, t.run.settings.room)?;
    explain_row::<N>(&t.run, &row)
}

/// Why `run`'s kernels decline the one-row block `row` (as the forward
/// decodes it), as text: per declining body its error's disjuncts and
/// failing premises; that none declines, if none does.
pub fn explain_row<N: KernelLanes>(run: &Run, row: &Rt2<N>) -> Result<String> {
    anyhow::ensure!(row.width == 1, "explain one row, not {}", row.width);
    let cell = crate::storage::cells::block_cells(row)?[0];
    let region = run.settings.region_grid().filter(|_| !row.player_objects().is_empty()).and_then(|g| crate::storage::cells::region_of(g, cell));
    let key = (row.shape_hash(), region);
    let kernels = Kernels::<N>::new(run)?;
    let digest = kernels.digest_of(key).ok_or_else(|| anyhow::anyhow!("shape {:#x} region {region:?}: no kernel of the set ({}) takes the row: a miss, not a decline", row.shape_hash(), run.level))?;
    // The walk recurses deeply (as the kernel build does).
    Ok(crate::par::Pool::new(1).stack(256 << 20).map(1, |_| rebuilt_explains::<N>(run, row, key, digest))?.remove(0))
}

/// `explain_row`'s rebuild and evaluation (a big-stack thread).
fn rebuilt_explains<N: KernelLanes>(run: &Run, row: &Rt2<N>, key: (u64, Option<crate::trace::walk::Region>), digest: u64) -> Result<String> {
    let refs = crate::compiled::asm_kernel::lowered::<N>(run)?;
    let si = refs.iter().position(|r| r.node == key).ok_or_else(|| anyhow::anyhow!("the walk traced no frame of shape {:#x} region {:?}", key.0, key.1))?;
    let (fused, bodies) = (&refs[si].fused, &refs[si].bodies);
    // The function it is, with its other kernels.
    let functions = crate::transpile::share::functions(&refs, 1)?;
    let f = functions.iter().find(|f| f.contains(&si)).expect("every kernel is one of the functions'");
    let (recipes, ll) = N::emit(&crate::compiled::asm_kernel::members(&refs, f), crate::transpile::asm::PartSize::KERNELS)?;
    let compiled = recipes.into_iter().find(|r| (r.shape, r.region) == key).expect("its recipe").compiled;
    let sym = &compiled.name;
    let (code, _) = crate::transpile::asm::build(&ll, sym)?;
    anyhow::ensure!(code.text_digest == digest, "{sym}: the rebuilt kernel's text ({:016x}) is not the running one's ({digest:016x})", code.text_digest);
    let mut cells: HashMap<u32, Val<N>> = HashMap::new();
    for &c in &compiled.input_cells {
        let v = match row.cols[c as usize].at(0) {
            AV::Num(p) => Val::Num(Interval::point(p)),
            AV::Ival(a, b) => Val::Num(Interval::new(a, b)),
            AV::Bool(b) => Val::Bool(Some(b)),
            AV::UBool => Val::Bool(None),
            _ => continue,
        };
        cells.insert(c, v);
    }
    let vals = crate::transpile::eval::eval(fused, &cells, Lanes::One, Some(row.room));
    // As the kernel reads the masks: where they MAY hold.
    let may = |n: NodeId| vals[n as usize] != Val::Bool(Some(false));
    let mut out = String::new();
    let mut declined = 0;
    for (bi, b) in bodies.iter().enumerate().filter(|(_, b)| may(b.roots.live) && may(b.roots.error)) {
        declined += 1;
        writeln!(out, "[explain] {sym} body {bi} (outcome {}, forks {:?}) declines the row: live {:?}, error {:?}", b.outcome, b.splits, vals[b.roots.live as usize], vals[b.roots.error as usize])?;
        explain_error(fused, &vals, b.roots.error, &mut out)?;
    }
    if declined == 0 {
        writeln!(out, "[explain] {sym}: no body declines the row ({} bodies)", bodies.len())?;
    }
    Ok(out)
}

/// Why `error_node` holds under `vals`: its disjuncts not false, and each
/// one's failing premises - a bound's check named by the `Restrict` it checks
/// (its assumption on the same operand: `trace::error`'s own error of a
/// `Restrict`).
fn explain_error<N: KernelLanes>(g: &Graph<N>, vals: &[Val<N>], error_node: NodeId, out: &mut String) -> std::fmt::Result {
    let why = crate::transpile::why::Explain { g, vals: Some(vals) };
    let val = |n: NodeId| vals[n as usize];
    // Per operand, the assumptions on it.
    let mut restricts: HashMap<NodeId, Vec<NodeId>> = HashMap::new();
    for n in 0..g.len() as NodeId {
        if matches!(g.get(n).op, Op::Restrict(..)) {
            restricts.entry(g.get(n).args[0]).or_default().push(n);
        }
    }
    let operand = |a: NodeId| match g.get(a).op {
        Op::Lo | Op::Hi => g.get(a).args[0],
        _ => a,
    };
    for n in why.disjuncts(error_node).into_iter().filter(|&n| val(n) != Val::Bool(Some(false))).take(6) {
        writeln!(out, "[explain]   error disjunct {}", why.tree(n, 6))?;
        // False conjuncts through the strict merges down to the leaves.
        let mut stack = vec![n];
        let mut walked = std::collections::HashSet::new();
        let mut leaves = 0;
        while let Some(x) = stack.pop() {
            if !walked.insert(x) || leaves >= 8 {
                continue;
            }
            let nd = g.get(x);
            match (&nd.op, nd.args.first().map(|&c| val(c))) {
                (Op::And | Op::Or, _) => stack.extend(nd.args.iter().copied().filter(|&a| val(a) == Val::Bool(Some(false)))),
                (Op::Sel, Some(Val::Bool(Some(b)))) => stack.push(nd.args[if b { 1 } else { 2 }]),
                _ => {
                    leaves += 1;
                    writeln!(out, "[explain]     failing premise {}", why.tree(x, 6))?;
                    if matches!(nd.op, Op::Lt | Op::Le | Op::Gt | Op::Ge) {
                        for r in nd.args.iter().filter_map(|&a| restricts.get(&operand(a))).flatten() {
                            writeln!(out, "[explain]       the bound it checks: {}", why.with_args(*r))?;
                        }
                    }
                }
            }
        }
    }
    Ok(())
}
