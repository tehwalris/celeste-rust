//! THE SITE'S RANGE CODER (`ui/v2/coder.ts` decodes the same): LZMA's, each
//! decision a bit coded with an adaptive probability (`Prob`), a model's code
//! written once for both directions (`Bits`). What the search tried
//! (`layers`) and the runs (`code`) are coded with it.

use anyhow::{ensure, Result};

/// An adaptive probability: of a 1, in 1/65536ths; its rate falls as it
/// learns, to `1/(limit + 1.5)`.
#[derive(Clone, Copy)]
pub(super) struct Prob {
    p: u16,
    n: u16,
}

impl Prob {
    pub(super) const NEW: Prob = Prob { p: 32768, n: 0 };

    fn update(&mut self, bit: bool, limit: u16) {
        // 32768 / (n + 1.5), in integers.
        let rate = 65536 / (2 * u32::from(self.n) + 3);
        let p = u32::from(self.p);
        let p = if bit { p + (((65536 - p) * rate) >> 15) } else { p - ((p * rate) >> 15) };
        self.p = p.clamp(32, 65504) as u16;
        self.n += u16::from(self.n < limit);
    }
}

/// The range coder's side: codes `bit` (encoding) or answers it (decoding).
pub(super) trait Bits {
    fn bit(&mut self, p: &mut Prob, limit: u16, bit: bool) -> bool;
}

/// LZMA's range encoder, the probability that of a 1.
pub(super) struct Encoder {
    out: Vec<u8>,
    low: u64,
    range: u32,
    cache: u8,
    pending: u64,
}

impl Encoder {
    pub(super) fn new(out: Vec<u8>) -> Self {
        Encoder { out, low: 0, range: u32::MAX, cache: 0, pending: 1 }
    }

    fn shift(&mut self) {
        if self.low < 0xff00_0000 || self.low > 0xffff_ffff {
            let carry = (self.low >> 32) as u8;
            for _ in 0..self.pending {
                self.out.push(self.cache.wrapping_add(carry));
                self.cache = 0xff;
            }
            self.pending = 0;
            self.cache = (self.low >> 24) as u8;
        }
        self.pending += 1;
        self.low = (self.low & 0x00ff_ffff) << 8;
    }

    pub(super) fn finish(mut self) -> Vec<u8> {
        for _ in 0..5 {
            self.shift();
        }
        self.out
    }
}

impl Bits for Encoder {
    fn bit(&mut self, p: &mut Prob, limit: u16, bit: bool) -> bool {
        let bound = (self.range >> 16) * u32::from(p.p);
        if bit {
            self.range = bound;
        } else {
            self.low += u64::from(bound);
            self.range -= bound;
        }
        while self.range < 1 << 24 {
            self.range <<= 8;
            self.shift();
        }
        p.update(bit, limit);
        bit
    }
}

pub(super) struct Decoder<'a> {
    b: &'a [u8],
    pos: usize,
    code: u32,
    range: u32,
}

impl<'a> Decoder<'a> {
    pub(super) fn new(b: &'a [u8]) -> Self {
        let mut d = Decoder { b, pos: 0, code: 0, range: u32::MAX };
        // (The encoder's first byte is its cache's 0.)
        for _ in 0..5 {
            d.code = (d.code << 8) | u32::from(d.next());
        }
        d
    }

    /// Whether the code was read to its end: a model other than its encoder's
    /// reads less of it, mostly.
    pub(super) fn done(&self) -> Result<()> {
        ensure!(self.pos >= self.b.len(), "{} of {} bytes read: not this model's code", self.pos, self.b.len());
        Ok(())
    }

    /// Past the end: zeros, as the encoder's flush implies.
    fn next(&mut self) -> u8 {
        self.pos += 1;
        self.b.get(self.pos - 1).copied().unwrap_or(0)
    }
}

impl Bits for Decoder<'_> {
    fn bit(&mut self, p: &mut Prob, limit: u16, _: bool) -> bool {
        let bound = (self.range >> 16) * u32::from(p.p);
        let bit = self.code < bound;
        if bit {
            self.range = bound;
        } else {
            self.code -= bound;
            self.range -= bound;
        }
        while self.range < 1 << 24 {
            self.range <<= 8;
            self.code = (self.code << 8) | u32::from(self.next());
        }
        p.update(bit, limit);
        bit
    }
}
