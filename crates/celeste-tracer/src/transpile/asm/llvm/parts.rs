//! A KERNEL IN PARTS. `llc`'s cost grows faster than linearly with one
//! function's size where hundreds of values are live at once, each with
//! hundreds of uses, in ONE basic block: the greedy register allocator's
//! interference and local splitting, the machine scheduler's use lists and
//! pressure tracking, stack-slot colouring. So a body past `CUT_ABOVE`
//! live instructions is emitted as functions of about `PART` each, called in
//! order by the kernel. A value one part defines and a later one reads goes
//! through the output buffer past the roots (`Compiled::out_bytes` holds
//! them), for the spill it would have been; one that is loaded (an input, a
//! call-out's result) is loaded again. A body past `BUDGET` is refused.
//!
//! The body is read back from the emitter's own text (`Line::parse`, every
//! form it writes; anything else is an error), so what crosses a cut is
//! exactly what the instructions reference. Lines no store or call-out
//! reaches are dropped first, from a whole kernel too (the emitter writes
//! both planes of every boolean, and a `live` is read by one).

use std::collections::{BTreeMap, HashMap};
use std::fmt::Write;

use anyhow::{bail, Result};

/// Live instructions a part holds (a cut falls at the first allowed point
/// past it). Measured 2026-12-07, `llc`'s CPU-s on room (3,0) `r0sxfn`'s 354
/// functions, and their instructions: parts of 8192 (past 32768) 189 s and
/// 5.64 M, 2048 136 and 5.81, 1024 118 and 5.86, 512 96 and 5.91, 256 93 and
/// 6.10. The kernels' speed did not move (a crossing value's store and load
/// were a spill and a reload).
const PART: usize = 512;

/// A body of more live instructions than this is cut into parts; one of at
/// most this many is emitted whole, as written.
const CUT_ABOVE: usize = PART * 3 / 2;

/// THE BUDGET: a body of more live instructions is refused. `llc` takes about
/// 20 ms per thousand, so this many cost it ~10 s; and a kernel is
/// branch-free, so EVERY lane its rows send it computes all of it.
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
            self.live as f64 * 2e-5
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
    loads: bool,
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

/// The parameters and the call-outs' buffer: names the body reads but never defines.
fn outside(n: &str) -> bool {
    matches!(n, "%inp" | "%outp" | "%ctx" | "%buf")
}

impl<'a> Line<'a> {
    fn parse(text: &'a str) -> Result<Line<'a>> {
        let t = text.trim_start();
        let bad = || anyhow::anyhow!("a kernel instruction of no known form: `{t}`");
        if t.starts_with("store ") || t.starts_with("call void ") {
            return Ok(Line { text, def: None, uses: names(t).collect(), effect: true, loads: false });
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
        Ok(Line { text, def: Some((d, ty)), uses: names(rhs).collect(), effect: false, loads: op == "load" })
    }
}

/// The bytes a value of type `ty` crosses a cut in (a lane mask's a bit a lane).
fn crossing(ty: &str) -> Result<u32> {
    let vector = ty.strip_prefix('<').and_then(|t| t.strip_suffix('>'));
    let (lanes, elem) = vector.map_or(Some((1, ty)), |v| v.split_once(" x ").and_then(|(n, e)| Some((n.parse::<u32>().ok()?, e)))).unwrap_or((0, ty));
    let bits = if elem == "double" { Some(64) } else { elem.strip_prefix('i').and_then(|b| b.parse::<u32>().ok()) };
    match bits.map(|b| b * lanes) {
        Some(b) if b > 0 && b % 8 == 0 => Ok(b / 8),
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
/// `{sym}.p{i}(inp, outp, ctx, buf)`, its crossing values from `out_bytes` (the
/// roots' end, 64-aligned) on. Refused past `BUDGET`.
pub(super) fn cut(sym: &str, body: &str, out_bytes: u32, size: PartSize) -> Result<Body> {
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
            // (A pointer is read by the lines right after it.)
            if live[i - 1].def.is_none_or(|(_, t)| t != "ptr") {
                p += 1;
                n = 0;
            }
        }
        part[i] = p;
        n += 1;
    }
    let n_parts = p + 1;
    // Each value's part and type; the loads, their pointer the line before:
    // a later part makes them again; of the other values, the last part that
    // reads each one a later part does.
    let mut def_of: HashMap<&str, (usize, &str)> = HashMap::new();
    let mut loads: HashMap<&str, usize> = HashMap::new();
    let mut last_read: HashMap<&str, usize> = HashMap::new();
    for (i, l) in live.iter().enumerate() {
        for u in &l.uses {
            match def_of.get(u) {
                Some(&(q, _)) if q != part[i] && !loads.contains_key(u) => drop(last_read.insert(u, part[i])),
                Some(_) => {}
                None if outside(u) => {}
                None => bail!("kernel line `{}` reads {u} before any line defines it", l.text.trim()),
            }
        }
        if let Some((d, t)) = l.def {
            def_of.insert(d, (part[i], t));
            // (Not from the output buffer: what it loads may be stored after.)
            let from = |g: &Line| g.def.is_some_and(|(p, _)| l.uses == [p]) && g.uses.iter().any(|b| matches!(*b, "%inp" | "%buf"));
            if l.loads && i > 0 && from(live[i - 1]) {
                loads.insert(d, i);
            }
        }
    }
    // Each value that crosses gets a slot of its size, free again in the part
    // after the last that reads it; the slots from `out_bytes` on, the widest
    // (64-aligned) first.
    let mut slots: BTreeMap<std::cmp::Reverse<u32>, Vec<usize>> = BTreeMap::new();
    let mut slot: HashMap<&str, (u32, usize)> = HashMap::new();
    for (i, l) in live.iter().enumerate() {
        let Some((d, ty)) = l.def else { continue };
        let Some(&last) = last_read.get(d) else { continue };
        let bytes = crossing(ty)?;
        let of_size = slots.entry(std::cmp::Reverse(bytes)).or_default();
        let at = of_size.iter().position(|busy| *busy < part[i]).unwrap_or(of_size.len());
        of_size.resize(of_size.len().max(at + 1), 0);
        of_size[at] = last;
        slot.insert(d, (bytes, at));
    }
    let mut off = out_bytes.div_ceil(64) * 64;
    let mut first: HashMap<u32, u32> = HashMap::new();
    for (std::cmp::Reverse(bytes), of_size) in slots {
        first.insert(bytes, off);
        off += bytes * of_size.len() as u32;
    }
    let slot = |v: &str| slot.get(v).map(|(bytes, at)| first[bytes] + bytes * *at as u32);
    // The parts: each value another part defined loaded just before its
    // first use here (loaded at the top, hundreds a part were spilled again),
    // each value a later part reads stored right after its definition.
    let mut fns: Vec<String> = Vec::with_capacity(n_parts);
    let mut loaded: std::collections::HashSet<&str> = Default::default();
    for (i, l) in live.iter().enumerate() {
        let p = part[i];
        if fns.len() == p {
            fns.push(format!("define internal void @{sym}.p{p}(ptr noalias readonly %inp, ptr noalias %outp, ptr readonly %ctx, ptr noalias %buf) #1 {{\nentry:\n"));
            loaded.clear();
        }
        let f = &mut fns[p];
        for &u in &l.uses {
            let Some(&(q, ty)) = def_of.get(u) else { continue };
            if q == p || !loaded.insert(u) {
                continue;
            }
            match (loads.get(u), slot(u)) {
                (Some(&i), _) => {
                    let _ = writeln!(f, "{}\n{}", live[i - 1].text, live[i].text);
                }
                (None, Some(o)) => {
                    let _ = writeln!(f, "  {u}.i = getelementptr inbounds i8, ptr %outp, i64 {o}\n  {u} = load {ty}, ptr {u}.i, align 1");
                }
                (None, None) => bail!("{u} crosses a kernel part without a slot"),
            }
        }
        f.push_str(l.text);
        f.push('\n');
        if let Some(((d, ty), o)) = l.def.and_then(|d| Some((d, slot(d.0)?))) {
            let _ = writeln!(f, "  {d}.o = getelementptr inbounds i8, ptr %outp, i64 {o}\n  store {ty} {d}, ptr {d}.o, align 1");
        }
    }
    let mut parts = String::new();
    for f in fns {
        parts.push_str(&f);
        parts.push_str("  ret void\n}\n\n");
    }
    let calls = (0..n_parts).map(|p| format!("  call void @{sym}.p{p}(ptr %inp, ptr %outp, ptr %ctx, ptr %buf)\n")).collect();
    Ok(Body::Parts(Parts { parts, calls, out_bytes: off.div_ceil(64) * 64 }))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A straight-line body of `n + 1` live lines: an input, additions, a store.
    fn chain(n: usize) -> String {
        let mut b = String::from("  %p = getelementptr inbounds i8, ptr %inp, i64 64\n  %v0 = load <16 x i32>, ptr %p, align 1, !invariant.load !0\n");
        for i in 1..n - 1 {
            let _ = writeln!(b, "  %v{i} = add <16 x i32> %v{}, %v0", i - 1);
        }
        let _ = writeln!(b, "  store <16 x i32> %v{}, ptr %outp, align 1", n - 2);
        b
    }

    /// Past the budget a kernel is refused, before `llc` sees it, saying why.
    #[test]
    fn a_body_past_the_budget_is_refused() {
        let e = cut("k", &chain(BUDGET + 1), 64, PartSize::KERNELS).err().expect("refused");
        assert!(e.to_string().contains("past the kernels' budget"), "{e}");
        assert!(matches!(cut("k", &chain(BUDGET - 1), 64, PartSize::KERNELS), Ok(Body::Parts(_))));
    }

    /// Up to `CUT_ABOVE` a body is emitted whole; past it, in parts of about
    /// `PART` live instructions, dead lines dropped: an input loaded by every
    /// part that reads it, a crossing value stored past the roots, in a slot
    /// another has once it is read.
    #[test]
    fn a_large_body_is_cut_into_parts() {
        let dead = "  %dead = add <16 x i32> %v0, %v0\n";
        let Ok(Body::Whole(w)) = cut("k", &(chain(CUT_ABOVE - 1) + dead), 64, PartSize::KERNELS) else { panic!("whole") };
        assert_eq!(w, chain(CUT_ABOVE - 1), "whole, but for its dead line");
        let Ok(Body::Parts(p)) = cut("k", &(chain(5 * PART - 1) + dead), 64, PartSize::KERNELS) else { panic!("in parts") };
        assert_eq!(p.calls.lines().count(), 5, "parts");
        assert!(!p.parts.contains("%dead"), "a dead line is dropped");
        assert_eq!(p.parts.matches("%v0 = load").count(), 5, "the input");
        // Each part's last value is read by the next: two slots, in turn.
        assert_eq!((p.parts.matches(".o = getelementptr").count(), p.parts.matches(".i = getelementptr").count(), p.out_bytes), (4, 4, 64 + 2 * 64), "the slots");
    }

    /// An instruction of a form the cut does not know is an error, not a guess.
    #[test]
    fn an_unknown_instruction_form_is_refused() {
        let e = cut("k", "  %v0 = frobnicate <16 x i32> %inp\n", 64, PartSize::KERNELS).err().expect("refused");
        assert!(e.to_string().contains("no known form"), "{e}");
    }
}
