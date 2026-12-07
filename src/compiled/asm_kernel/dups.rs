//! DUP REFS: a lane's emission by one body that an earlier one emits alike is
//! not emitted again, found before anything is keyed by comparing the few
//! output slots the two differ in.

use std::collections::HashMap;
use std::ops::Range;

use celeste_core::arith::Arithmetic;

use super::emit::{ArcSlots, BodyReads};
use super::{AsmBody, KernelLanes};
use crate::transpile::graph::Ty;

/// A kernel's, flat: per body its refs (`bodies`), each an earlier body it may
/// repeat and its slot pairs (`pairs`, by their ids in `slots`): where both take
/// a lane and every pair is equal, the earlier one emits it.
#[derive(Default)]
pub(super) struct DupRefs {
    bodies: Vec<Range<u32>>,
    refs: Vec<(u32, Range<u32>)>,
    pairs: Vec<u32>,
    /// The distinct pairs.
    slots: Vec<Pair>,
}

/// Two root slots and their kind.
type Pair = (usize, usize, Ty);

/// A thread's scratch, slice by slice: each body's lanes before its dups went;
/// pair `p`'s equality mask in `equal[p]`'s low 16 bits where its high 16 are
/// the slice's number.
#[derive(Default)]
pub(super) struct DupMemo {
    took: Vec<u16>,
    equal: Vec<u32>,
    slice: u32,
}

impl DupRefs {
    /// The refs of `bodies` (`reads`: what each reads at emission): the earlier
    /// bodies of its outcome one fork away, with the root slots to compare on a
    /// lane; and every earlier body of an ALIKE outcome (the same `class`) that
    /// emits from the very SAME slots, so on every lane both take it emits the
    /// same row, edge and transfer: nothing to compare. The jump buffer makes
    /// those: widened, a released button may jump too, so a press and no press
    /// reach the same successors as different outcomes (plans/correctness.md C7;
    /// one ref with a slot to compare costs more than the emission it saves).
    pub(super) fn of<N: Arithmetic>(bodies: &[AsmBody], reads: &[BodyReads<N>], class: &[usize]) -> DupRefs {
        let mut d = DupRefs::default();
        let mut ids: HashMap<Pair, u32> = HashMap::new();
        // The bodies so far: per outcome and fork, by their other forks; per
        // class, by what they emit from.
        let mut by_forks: HashMap<(usize, usize, Vec<u8>), Vec<usize>> = HashMap::new();
        #[allow(clippy::type_complexity)]
        let mut by_slots: HashMap<(usize, bool, Vec<(usize, usize, Ty, bool)>, Vec<(usize, Ty)>), Vec<usize>> = HashMap::new();
        for (j, b) in bodies.iter().enumerate() {
            let arc = &reads[j].arc;
            let mut refs: Vec<(usize, Vec<Pair>)> = Vec::new();
            for k in 0..b.splits.len() {
                let mut others = b.splits.clone();
                others.remove(k);
                let at = by_forks.entry((b.outcome, k, others)).or_default();
                refs.extend(at.iter().filter_map(|&i| Some((i, differing((&bodies[i], &reads[i].arc), (b, arc))?))));
                at.push(j);
            }
            let fields = b.fields.iter().map(|f| (f.cell, f.off, f.kind, f.may_unknown)).collect();
            let at = by_slots.entry((class[b.outcome], arc.fin, fields, arc.read_roots().map(|(_, r)| r).collect())).or_default();
            refs.extend(at.iter().filter(|i| bodies[**i].outcome != b.outcome).map(|&i| (i, Vec::new())));
            at.push(j);
            refs.sort_unstable_by_key(|r| r.0);
            let first = d.refs.len() as u32;
            for (i, pairs) in refs {
                let at = d.pairs.len() as u32;
                for p in pairs {
                    d.pairs.push(*ids.entry(p).or_insert_with(|| {
                        d.slots.push(p);
                        d.slots.len() as u32 - 1
                    }));
                }
                d.refs.push((i as u32, at..d.pairs.len() as u32));
            }
            d.bodies.push(first..d.refs.len() as u32);
        }
        d
    }

    /// The next slice.
    pub(super) fn begin(&self, m: &mut DupMemo) {
        m.took.resize(m.took.len().max(self.bodies.len()), 0);
        m.equal.resize(m.equal.len().max(self.slots.len()), 0);
        m.slice += 1;
        if m.slice > 0xffff {
            m.equal.fill(0);
            m.slice = 1;
        }
    }

    /// Of the lanes `take` that body `bi` takes of the slice (the bodies asked in
    /// order), those no earlier one emits alike; `buf`: the output buffer, its
    /// halves `half` apart.
    #[inline]
    pub(super) fn left<N: KernelLanes>(&self, bi: usize, mut take: u16, m: &mut DupMemo, buf: &[u8], half: usize) -> u16 {
        m.took[bi] = take;
        if take == 0 {
            return 0;
        }
        let refs = &self.bodies[bi];
        for (earlier, pairs) in &self.refs[refs.start as usize..refs.end as usize] {
            let both = take & m.took[*earlier as usize];
            if both != 0 {
                take &= !self.equal::<N>(pairs, m, buf, half, both);
                if take == 0 {
                    break;
                }
            }
        }
        take
    }

    /// The lanes `of` on which every pair of `pairs` is equal.
    #[inline]
    fn equal<N: KernelLanes>(&self, pairs: &Range<u32>, m: &mut DupMemo, buf: &[u8], half: usize, mut of: u16) -> u16 {
        for &p in &self.pairs[pairs.start as usize..pairs.end as usize] {
            // SAFETY: a pair's id indexes `slots`, which `begin` sized `equal` to.
            let x = unsafe { m.equal.get_unchecked_mut(p as usize) };
            if *x >> 16 != m.slice {
                let (a, b, kind) = self.slots[p as usize];
                let eq = match kind {
                    Ty::Num => N::eq_slots(buf, half, a, b),
                    Ty::Ival => N::eq_slots(buf, half, a, b) & N::eq_slots(buf, half, a + 64, b + 64),
                    Ty::Bool | Ty::UBool => {
                        let ((va, ka), (vb, kb)) = (N::masks(buf, half, a), N::masks(buf, half, b));
                        !((va ^ vb) | (ka ^ kb))
                    }
                };
                *x = m.slice << 16 | eq as u32;
            }
            of &= *x as u16;
            if of == 0 {
                break;
            }
        }
        of
    }
}

/// The pairs of root slots two bodies of one outcome (with their transfers'
/// slots) differ in; `None` where they cannot be compared by them.
fn differing((a, aa): (&AsmBody, &ArcSlots), (b, ab): (&AsmBody, &ArcSlots)) -> Option<Vec<Pair>> {
    assert!(a.fields.iter().map(|f| f.cell).eq(b.fields.iter().map(|f| f.cell)), "two bodies of one outcome");
    let mut pairs: Vec<Pair> = Vec::new();
    for (fa, fb) in a.fields.iter().zip(&b.fields) {
        // The kinds, and the undecided-boolean guard (`may_unknown`), must
        // agree: a lane left out skips its own body's push.
        if fa.kind != fb.kind || fa.may_unknown != fb.may_unknown {
            return None;
        }
        pairs.push((fa.off, fb.off, fa.kind));
    }
    for ((_, (oa, ka)), (_, (ob, kb))) in aa.read_roots().zip(ab.read_roots()) {
        if ka != kb {
            return None;
        }
        pairs.push((oa, ob, ka));
    }
    pairs.retain(|p| p.0 != p.1);
    pairs.sort_unstable_by_key(|p| (p.0, p.1));
    pairs.dedup_by_key(|p| (p.0, p.1));
    Some(pairs)
}
