use anyhow::Result;

/// The cart's map and tile flags: one table per process, part of the
/// binary (`CART`).
pub struct CartData {
    map_data: [u8; 8192],
    flag_data: [u8; 256],
}

/// THE CART'S DATA, decoded from `cart/` when the binary is built (as the
/// `sin` table is): what the binary runs is what it was built from, from
/// any directory.
pub static CART: CartData = CartData {
    map_data: hex_bytes(include_str!("../../../cart/map-data.txt")),
    flag_data: hex_bytes(include_str!("../../../cart/flag-data.txt")),
};

/// `text`'s hex digits (whitespace skipped) as exactly `N` bytes; anything
/// else fails the build.
const fn hex_bytes<const N: usize>(text: &str) -> [u8; N] {
    const fn digit(c: u8) -> u8 {
        match c {
            b'0'..=b'9' => c - b'0',
            b'a'..=b'f' => c - b'a' + 10,
            b'A'..=b'F' => c - b'A' + 10,
            _ => panic!("cart data: not a hex digit"),
        }
    }
    let b = text.as_bytes();
    let mut out = [0u8; N];
    let (mut i, mut n) = (0, 0);
    while i < b.len() {
        if !b[i].is_ascii_whitespace() {
            assert!(n < 2 * N, "cart data: too many bytes");
            out[n / 2] = out[n / 2] << 4 | digit(b[i]);
            n += 1;
        }
        i += 1;
    }
    assert!(n == 2 * N, "cart data: too few bytes");
    out
}

impl CartData {
    /// The raw 128x64 map grid (row-major), for hot paths that index it
    /// directly with their own bounds handling.
    pub fn map_grid(&self) -> &[u8] {
        &self.map_data
    }

    /// The 256 tiles' flag bytes (a PICO-8 cart's `__gff__`).
    pub fn flag_bytes(&self) -> &[u8] {
        &self.flag_data
    }

    /// PICO-8's `mget`: the tile at a whole-number map coordinate, 0 outside
    /// the 128x64 map (a branch-free kernel reads outside on loop iterations
    /// a lane does not take).
    pub fn mget(&self, x: i16, y: i16) -> u8 {
        if (0..128).contains(&x) && (0..64).contains(&y) {
            self.map_data[x as usize + y as usize * 128]
        } else {
            0
        }
    }

    /// `mget` of sixteen coordinates.
    #[inline]
    pub fn mget16(&self, x: &[i32; 16], y: &[i32; 16]) -> [i32; 16] {
        use core::arch::x86_64::*;
        let mut out = [0; 16];
        // SAFETY: AVX-512F is in every build (celeste-engine and celeste-rust
        // refuse one without); every column is 64 bytes; a lane gathered is on
        // the map (its mask), its four-byte word one of the map's.
        unsafe {
            let (x, y) = (_mm512_loadu_si512(x.as_ptr().cast()), _mm512_loadu_si512(y.as_ptr().cast()));
            let on = _mm512_cmplt_epu32_mask(x, _mm512_set1_epi32(128)) & _mm512_cmplt_epu32_mask(y, _mm512_set1_epi32(64));
            let i = _mm512_add_epi32(x, _mm512_slli_epi32::<7>(y));
            let words = _mm512_mask_i32gather_epi32::<4>(_mm512_setzero_si512(), on, _mm512_srli_epi32::<2>(i), self.map_data.as_ptr().cast());
            let byte = _mm512_slli_epi32::<3>(_mm512_and_si512(i, _mm512_set1_epi32(3)));
            let tile = _mm512_and_si512(_mm512_srlv_epi32(words, byte), _mm512_set1_epi32(0xff));
            _mm512_storeu_si512(out.as_mut_ptr().cast(), tile);
        }
        out
    }

    /// PICO-8's `fget`: tile `i`'s flag `b` (0..8).
    pub fn fget(&self, i: u8, b: i16) -> Result<bool> {
        let b = usize::try_from(b).ok().filter(|&b| b < 8).ok_or_else(|| anyhow!("fget: flag {b} is out of range"))?;
        Ok(self.flag_data[i as usize] & (1 << b) != 0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every level room (all but the summit (7,3)) has exactly one player
    /// spawn tile. Guards the map's lower half: rows 32-63 share memory with
    /// the sprite sheet and are stored nibble-swapped in `__gfx__`.
    #[test]
    fn every_level_room_has_one_player_spawn() {
        let cart = &CART;
        for ry in 0..4i16 {
            for rx in 0..8i16 {
                if (rx, ry) == (7, 3) {
                    continue;
                }
                let n = (0..16i16)
                    .flat_map(|ty| (0..16i16).map(move |tx| (tx, ty)))
                    .filter(|&(tx, ty)| cart.mget(rx * 16 + tx, ry * 16 + ty) == 1)
                    .count();
                assert_eq!(n, 1, "room ({rx},{ry}) has {n} player spawn tiles");
            }
        }
    }

    /// Sixteen coordinates' tiles are each one's, on the map and off it.
    #[test]
    fn sixteen_coordinates_tiles_are_each_ones() {
        for y in -4..70 {
            for x in -4..130 {
                let (xs, ys): ([i32; 16], [i32; 16]) = (std::array::from_fn(|l| x + l as i32), std::array::from_fn(|l| y + l as i32 % 3));
                let each: [i32; 16] = std::array::from_fn(|l| CART.mget(xs[l] as i16, ys[l] as i16) as i32);
                assert_eq!(CART.mget16(&xs, &ys), each, "({x}, {y})");
            }
        }
    }
}
