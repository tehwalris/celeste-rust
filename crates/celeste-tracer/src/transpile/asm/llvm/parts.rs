//! A LARGE KERNEL IN PARTS. `llc`'s cost grows faster than linearly with one
//! function's size where thousands of values are live at once, each with
//! thousands of uses, in ONE basic block: the greedy register allocator's
//! interference and local splitting, the machine scheduler's per-register use
//! lists and pressure tracking, stack-slot colouring (measured 2026-11-28 on
//! room (3,0)'s kernels, `jit::LLC_FLAGS`' doc). So a body past `CUT_ABOVE`
//! live instructions is emitted as functions of about `PART` each, called in
//! order by the kernel; a value one part defines and a later one reads goes
//! through the output buffer past the roots (`Compiled::out_bytes` holds
//! them). Each part is straight-line with its values its own: to `llc`, a
//! kernel of `PART` instructions. A body past `BUDGET` is refused.
//!
//! The body is read back from the emitter's own text (`Line::parse`, every
//! form it writes; anything else is an error), so what crosses a cut is
//! exactly what the instructions reference. Lines no store or call-out
//! reaches are dropped first, from a whole kernel too (the emitter writes
//! both planes of every boolean, and a `live` is read by one).

use std::collections::HashMap;
use std::fmt::Write;

use anyhow::{bail, Result};

/// Live instructions a part holds (a cut falls at the first allowed point
/// past it). Measured on room (3,0)'s kernel of 126k fused nodes (260k live
/// instructions; whole, 283 G instructions of `llc`, 45 s): parts of 4k /
/// 8k / 16k cost 107 / 111 / 117 G and emit 403k / 394k / 390k
/// instructions against the whole kernel's 365k (with fewer spills: the
/// crossing values' loads and stores are the difference).
const PART: usize = 8192;

/// A body of more live instructions than this is cut into parts; one of at
/// most this many is emitted whole, as written. Cut at 47k and 154k live
/// instructions, `llc` costs 22% less for 2-8% more code; the perf tier's
/// kernels are all far below.
const CUT_ABOVE: usize = 4 * PART;

/// THE BUDGET: a body of more live instructions is refused. Cut into parts,
/// `llc` takes about 0.5 G instructions per thousand (0.05 s), so this many
/// cost it ~25 s; and a kernel is branch-free, so EVERY lane its rows send
/// it computes all of it.
const BUDGET: usize = 500_000;

/// A kernel REFUSED for its size (`BUDGET`): its live instructions.
#[derive(Debug)]
pub struct OverBudget {
    pub live: usize,
}

impl std::fmt::Display for OverBudget {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{} live LLVM instructions, past the kernels' budget of {BUDGET}: `llc` would take about {:.0} s on it, and every lane sent to this (shape, region) would compute all of it (a finer `--region` grid makes smaller kernels)",
            self.live,
            self.live as f64 * 5e-5
        )
    }
}

impl std::error::Error for OverBudget {}

/// One instruction of the emitted body.
struct Line<'a> {
    text: &'a str,
    /// The value it defines, and that value's type.
    def: Option<(&'a str, &'a str)>,
    /// The values it reads (the body's, the parameters', the call-out buffers').
    uses: Vec<&'a str>,
    /// A store or a call-out: what the kernel exists for.
    effect: bool,
    /// A store to a call-out's argument buffer, a load of its result: a cut
    /// never separates them from their call.
    arg_store: bool,
    res_load: bool,
}

/// The names a line references: `%` and `[A-Za-z0-9_.]`.
fn names(s: &str) -> impl Iterator<Item = &str> {
    s.match_indices('%').map(move |(i, _)| {
        let n = s[i + 1..].find(|c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '.')).map_or(s.len(), |e| i + 1 + e);
        &s[i..n]
    })
}

/// The type at the start of `s`: `<N x T>` or a word.
fn first_type(s: &str) -> Option<&str> {
    let s = s.trim_start();
    let end = if s.starts_with('<') { s.find('>')? + 1 } else { s.find([' ', ','])? };
    Some(&s[..end])
}

/// The parameters and the call-out buffers: names the body reads but never defines.
fn outside(n: &str) -> bool {
    matches!(n, "%inp" | "%outp" | "%ctx" | "%res") || n.strip_prefix("%arg").is_some_and(|d| d.len() == 1 && d.as_bytes()[0].is_ascii_digit())
}

impl<'a> Line<'a> {
    fn parse(text: &'a str) -> Result<Line<'a>> {
        let t = text.trim_start();
        let bad = || anyhow::anyhow!("a kernel instruction of no known form: `{t}`");
        if t.starts_with("store ") || t.starts_with("call void ") {
            let arg_store = t.starts_with("store ") && t.contains(", ptr %arg");
            return Ok(Line { text, def: None, uses: names(t).collect(), effect: true, arg_store, res_load: false });
        }
        let (d, rhs) = t.split_once(" = ").filter(|(d, _)| d.starts_with('%')).ok_or_else(bad)?;
        let op = rhs.split(' ').next().ok_or_else(bad)?;
        let rest = rhs[op.len()..].trim_start();
        let ty = match op {
            "getelementptr" => "ptr",
            "load" | "call" => first_type(rest).ok_or_else(bad)?,
            "bitcast" | "sext" | "trunc" => rest.rsplit_once(" to ").map(|(_, t)| t.trim()).ok_or_else(bad)?,
            "icmp" | "fcmp" => {
                // `icmp PRED <N x T> a, b`: `<N x i1>`.
                let n = rest.split_once(" <").and_then(|(_, r)| r.split_once(" x ")).map(|(n, _)| n).ok_or_else(bad)?;
                match n {
                    "16" => "<16 x i1>",
                    "8" => "<8 x i1>",
                    _ => return Err(bad()),
                }
            }
            "select" => first_type(rest.split_once(", ").ok_or_else(bad)?.1).ok_or_else(bad)?,
            "add" | "sub" | "mul" | "and" | "or" | "xor" | "shl" | "ashr" | "lshr" | "fadd" | "fsub" | "fmul" | "fdiv" | "fneg" => first_type(rest).ok_or_else(bad)?,
            _ => return Err(bad()),
        };
        let res_load = op == "load" && rest.contains(", ptr %res,");
        Ok(Line { text, def: Some((d, ty)), uses: names(rhs).collect(), effect: false, arg_store: false, res_load })
    }
}

/// How a value of type `ty` crosses a cut: its bytes, and for a lane mask
/// `<N x i1>` the integer it is stored as.
fn crossing(ty: &str) -> Result<(u32, Option<&'static str>)> {
    // An element's bits: `iB` or `double`.
    fn bits(e: &str) -> Option<u32> {
        match e {
            "double" => Some(64),
            e => e.strip_prefix('i')?.parse().ok(),
        }
    }
    let (lanes, elem) = match ty.strip_prefix('<').and_then(|t| t.strip_suffix('>')) {
        Some(v) => v.split_once(" x ").and_then(|(n, e)| Some((n.parse::<u32>().ok()?, e))).ok_or_else(|| anyhow::anyhow!("a vector type `{ty}`"))?,
        None => (1, ty),
    };
    match (lanes, elem, bits(elem)) {
        (16, "i1", _) => Ok((2, Some("i16"))),
        (8, "i1", _) => Ok((1, Some("i8"))),
        (n, _, Some(b)) if b % 8 == 0 => Ok((n * b / 8, None)),
        _ => bail!("a value of type `{ty}` cannot cross a kernel part"),
    }
}

/// A kernel body, its dead lines dropped: whole, or in parts.
pub(super) enum Body {
    Whole(String),
    Parts(Parts),
}

/// A kernel body in parts: the parts' function definitions (text), the
/// kernel's own body calling them, and the output buffer's size with the
/// crossing values.
pub(super) struct Parts {
    pub parts: String,
    pub calls: String,
    pub out_bytes: u32,
}

/// Where a body is cut: into parts of `part` live instructions, when it
/// holds more than `above`.
#[derive(Clone, Copy)]
pub struct PartSize {
    pub part: usize,
    pub above: usize,
}

impl PartSize {
    /// The kernels'.
    pub const KERNELS: PartSize = PartSize { part: PART, above: CUT_ABOVE };
    /// Never cut, and so never refused (`bench kernels`' comparison).
    pub const WHOLE: PartSize = PartSize { part: usize::MAX, above: usize::MAX };
}

/// `body` (the emitted lines, the roots' stores among them) cut into parts
/// when it is large (`size`), each a function
/// `{sym}.p{i}(inp, outp, ctx)`, its crossing values from `out_bytes` (the
/// roots' end, 64-aligned) on. `num` is the arithmetic's number type, for
/// the call-out buffers. Refused past `BUDGET`.
pub(super) fn cut(sym: &str, body: &str, out_bytes: u32, num: &str, size: PartSize) -> Result<Body> {
    let lines: Vec<Line> = body.lines().map(Line::parse).collect::<Result<_>>()?;
    // Live: what a store or a call-out reaches.
    let mut need: std::collections::HashSet<&str> = Default::default();
    let mut live = vec![false; lines.len()];
    for (i, l) in lines.iter().enumerate().rev() {
        if l.effect || l.def.is_some_and(|(d, _)| need.contains(d)) {
            live[i] = true;
            need.extend(l.uses.iter().copied());
        }
    }
    let live: Vec<&Line> = lines.iter().zip(&live).filter(|(_, l)| **l).map(|(x, _)| x).collect();
    if live.len() <= size.above {
        let mut whole = String::with_capacity(body.len());
        for l in live {
            whole.push_str(l.text);
            whole.push('\n');
        }
        return Ok(Body::Whole(whole));
    }
    if live.len() > BUDGET {
        return Err(OverBudget { live: live.len() }.into());
    }
    // The parts: a cut after PART live lines, where allowed.
    let mut part = vec![0usize; live.len()];
    let (mut p, mut n) = (0usize, 0usize);
    for i in 0..live.len() {
        if n >= size.part && i > 0 {
            let prev = live[i - 1];
            if !prev.arg_store && prev.def.is_none_or(|(_, t)| t != "ptr") && !live[i].res_load {
                p += 1;
                n = 0;
            }
        }
        part[i] = p;
        n += 1;
    }
    let n_parts = p + 1;
    // Each value's part and type; each value a later part reads gets a slot
    // from `out_bytes` on: the wide ones 64-aligned, then the masks packed.
    let mut def_of: HashMap<&str, (usize, &str)> = HashMap::new();
    let mut crosses: Vec<&str> = Vec::new();
    let mut crossing_set: std::collections::HashSet<&str> = Default::default();
    for (i, l) in live.iter().enumerate() {
        for u in &l.uses {
            match def_of.get(u) {
                Some(&(q, _)) if q != part[i] => {
                    if crossing_set.insert(u) {
                        crosses.push(u);
                    }
                }
                Some(_) => {}
                None if outside(u) => {}
                None => bail!("kernel line `{}` reads {u} before any line defines it", l.text.trim()),
            }
        }
        if let Some((d, t)) = l.def {
            def_of.insert(d, (part[i], t));
        }
    }
    let mut slot: HashMap<&str, (u32, &str, Option<&str>)> = HashMap::new();
    let mut off = out_bytes.div_ceil(64) * 64;
    for wide in [true, false] {
        for &u in &crosses {
            let ty = def_of[u].1;
            let (bytes, as_int) = crossing(ty)?;
            if (bytes >= 64) == wide {
                off = if wide { off.div_ceil(64) * 64 } else { off };
                slot.insert(u, (off, ty, as_int));
                off += bytes;
            }
        }
    }
    // The parts: each value another part defined loaded just before its
    // first use here (loaded at the top, hundreds a part were spilled again),
    // each value a later part reads stored right after its definition.
    let mut calls_in = vec![false; n_parts];
    for (l, &p) in live.iter().zip(&part) {
        calls_in[p] |= l.uses.iter().any(|u| *u == "%res" || u.starts_with("%arg"));
    }
    let mut fns: Vec<String> = Vec::with_capacity(n_parts);
    let mut loaded: std::collections::HashSet<&str> = Default::default();
    for (i, l) in live.iter().enumerate() {
        let p = part[i];
        if fns.len() == p {
            let mut f = format!("define internal void @{sym}.p{p}(ptr noalias readonly %inp, ptr noalias %outp, ptr readonly %ctx) #1 {{\nentry:\n");
            if calls_in[p] {
                for i in 0..4 {
                    let _ = writeln!(f, "  %arg{i} = alloca {num}, align 64");
                }
                let _ = writeln!(f, "  %res = alloca {num}, align 64");
            }
            fns.push(f);
            loaded.clear();
        }
        let f = &mut fns[p];
        for &u in &l.uses {
            if def_of.get(u).is_some_and(|&(q, _)| q != p) && loaded.insert(u) {
                let (o, ty, as_int) = slot[u];
                let _ = writeln!(f, "  {u}.i = getelementptr inbounds i8, ptr %outp, i64 {o}");
                match as_int {
                    Some(it) => {
                        let _ = writeln!(f, "  {u}.ib = load {it}, ptr {u}.i, align 1\n  {u} = bitcast {it} {u}.ib to {ty}");
                    }
                    None => {
                        let _ = writeln!(f, "  {u} = load {ty}, ptr {u}.i, align 1");
                    }
                }
            }
        }
        f.push_str(l.text);
        f.push('\n');
        if let Some((d, &(o, ty, as_int))) = l.def.and_then(|(d, _)| slot.get(d).map(|s| (d, s))) {
            let _ = writeln!(f, "  {d}.o = getelementptr inbounds i8, ptr %outp, i64 {o}");
            match as_int {
                Some(it) => {
                    let _ = writeln!(f, "  {d}.ob = bitcast {ty} {d} to {it}\n  store {it} {d}.ob, ptr {d}.o, align 1");
                }
                None => {
                    let _ = writeln!(f, "  store {ty} {d}, ptr {d}.o, align 1");
                }
            }
        }
    }
    let mut parts = String::new();
    for f in fns {
        parts.push_str(&f);
        parts.push_str("  ret void\n}\n\n");
    }
    let calls = (0..n_parts).map(|p| format!("  call void @{sym}.p{p}(ptr %inp, ptr %outp, ptr %ctx)\n")).collect();
    Ok(Body::Parts(Parts { parts, calls, out_bytes: off.div_ceil(64) * 64 }))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A straight-line body of `n` live additions and one store.
    fn chain(n: usize) -> String {
        let mut b = String::from("  %v0 = load <16 x i32>, ptr %inp, align 1, !invariant.load !0\n");
        for i in 1..n {
            let _ = writeln!(b, "  %v{i} = add <16 x i32> %v{}, %v0", i - 1);
        }
        let _ = writeln!(b, "  store <16 x i32> %v{}, ptr %outp, align 1", n - 1);
        b
    }

    /// Past the budget a kernel is refused, before `llc` sees it, saying why.
    #[test]
    fn a_body_past_the_budget_is_refused() {
        let e = cut("k", &chain(BUDGET + 1), 64, "<16 x i32>", PartSize::KERNELS).err().expect("refused");
        assert!(e.to_string().contains("past the kernels' budget"), "{e}");
        assert!(matches!(cut("k", &chain(BUDGET - 1), 64, "<16 x i32>", PartSize::KERNELS), Ok(Body::Parts(_))));
    }

    /// Below `CUT_ABOVE` a body is emitted whole; past it, in parts of about
    /// `PART` live instructions, dead lines dropped, each crossing value one
    /// slot past the roots.
    #[test]
    fn a_large_body_is_cut_into_parts() {
        // `chain(n)` is n + 1 live lines.
        let dead = "  %dead = add <16 x i32> %v0, %v0\n";
        let Ok(Body::Whole(w)) = cut("k", &(chain(CUT_ABOVE - 1) + dead), 64, "<16 x i32>", PartSize::KERNELS) else { panic!("whole") };
        assert_eq!(w, chain(CUT_ABOVE - 1), "whole, but for its dead line");
        let Ok(Body::Parts(p)) = cut("k", &(chain(CUT_ABOVE) + dead), 64, "<16 x i32>", PartSize::KERNELS) else { panic!("in parts") };
        assert_eq!(p.calls.lines().count(), (CUT_ABOVE + 1).div_ceil(PART), "parts");
        assert!(!p.parts.contains("%dead"), "a dead line is dropped");
        // A chain crosses each cut with its last value (and %v0, read by all).
        assert_eq!(p.out_bytes, 64 + 64 * p.calls.lines().count() as u32, "the slots");
    }

    /// An instruction of a form the cut does not know is an error, not a guess.
    #[test]
    fn an_unknown_instruction_form_is_refused() {
        let e = cut("k", "  %v0 = frobnicate <16 x i32> %inp\n", 64, "<16 x i32>", PartSize::KERNELS).err().expect("refused");
        assert!(e.to_string().contains("no known form"), "{e}");
    }
}
