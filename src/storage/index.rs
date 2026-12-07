//! OPEN ADDRESSING over a list's items, by content: 4-6 B an item, where a
//! map of the items would hold them twice.

/// Per slot a place in the list + 1 (0: empty); linear probing from the
/// hash's high bits, at most 3/4 full.
#[derive(Clone, Default)]
pub(crate) struct Index {
    slots: Vec<u32>,
    n: usize,
}

impl Index {
    /// Empty, with room for `n` items.
    pub(crate) fn reset(&mut self, n: usize) {
        self.slots.clear();
        self.slots.resize((2 * n).next_power_of_two().max(8), 0);
        self.n = 0;
    }

    #[inline]
    fn start(&self, hash: u64) -> usize {
        (hash >> (64 - self.slots.len().trailing_zeros())) as usize
    }

    /// The place of the item of hash `hash` that `is` so; or the slot it
    /// would take (there is one).
    #[inline]
    fn probe(&self, hash: u64, is: impl Fn(u32) -> bool) -> Result<u32, usize> {
        let mask = self.slots.len() - 1;
        let mut i = self.start(hash);
        loop {
            match self.slots[i] {
                0 => return Err(i),
                s if is(s - 1) => return Ok(s - 1),
                _ => i = (i + 1) & mask,
            }
        }
    }

    #[inline]
    pub(crate) fn find(&self, hash: u64, is: impl Fn(u32) -> bool) -> Option<u32> {
        if self.slots.is_empty() {
            return None;
        }
        self.probe(hash, is).ok()
    }

    /// Room for one more item (`hash_of`: a held item's hash).
    #[inline]
    pub(crate) fn reserve(&mut self, hash_of: impl Fn(u32) -> u64) {
        if (self.n + 1) * 4 > self.slots.len() * 3 {
            let n = self.n as u32;
            self.reset(self.n + 1);
            for e in 0..n {
                self.place(hash_of(e), |_| false);
            }
        }
    }

    /// The place of the item of hash `hash` that `is` so; if none does, the
    /// list's next place, taken (the caller appends it; there is room).
    #[inline]
    pub(crate) fn place(&mut self, hash: u64, is: impl Fn(u32) -> bool) -> u32 {
        match self.probe(hash, is) {
            Ok(e) => e,
            Err(at) => {
                self.n += 1;
                self.slots[at] = self.n as u32;
                self.n as u32 - 1
            }
        }
    }
}
