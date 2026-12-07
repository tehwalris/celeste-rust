//! A room's collision: the cart's `tile_flag_at` over the room's tiles,
//! precomputed for the boxes the cart asks with constants (`MAPPED`), the
//! tile scan as the fallback.

use crate::cart_data::CART;
use anyhow::Result;

/// The query positions a `BoolMap` covers, on both axes: the room and 32 more
/// on each side.
const MIN: isize = -32;
const SIDE: usize = 193;

/// A bit per query position. Bits, not bytes, so the maps (probed at random
/// from lane coordinates) stay cache-resident.
pub struct BoolMap([u64; (SIDE * SIDE).div_ceil(64)]);

impl BoolMap {
    /// The bits `f` says.
    fn of(f: impl Fn(i16, i16) -> bool) -> BoolMap {
        let mut map = BoolMap([0; (SIDE * SIDE).div_ceil(64)]);
        let at = |k: usize| (k as isize + MIN) as i16;
        for i in (0..SIDE * SIDE).filter(|i| f(at(i % SIDE), at(i / SIDE))) {
            map.0[i >> 6] |= 1 << (i & 63);
        }
        map
    }

    /// The bit at `(x, y)`; `None` outside the map.
    #[inline]
    pub fn get(&self, x: i16, y: i16) -> Option<bool> {
        // (Below `MIN` wraps, past `SIDE`.)
        let (x, y) = ((x as isize - MIN) as usize, (y as isize - MIN) as usize);
        if x >= SIDE || y >= SIDE {
            return None;
        }
        let i = x + y * SIDE;
        Some(self.0[i >> 6] >> (i & 63) & 1 != 0)
    }

    /// The bits at sixteen positions, as a mask; `None` with one outside the
    /// map.
    #[inline]
    pub fn get16(&self, x: &[i32; 16], y: &[i32; 16]) -> Option<u16> {
        use core::arch::x86_64::*;
        // SAFETY: AVX-512F is in every build (celeste-engine and celeste-rust
        // refuse one without); both columns are 64 readable bytes; a position
        // gathered is on the map (checked), its word one of the map's.
        unsafe {
            let side = _mm512_set1_epi32(SIDE as i32);
            let at = |v: &[i32; 16]| _mm512_sub_epi32(_mm512_loadu_si512(v.as_ptr().cast()), _mm512_set1_epi32(MIN as i32));
            let (x, y) = (at(x), at(y));
            // (Below `MIN` wraps, past `SIDE`.)
            if _mm512_cmplt_epu32_mask(x, side) & _mm512_cmplt_epu32_mask(y, side) != u16::MAX {
                return None;
            }
            let i = _mm512_add_epi32(x, _mm512_mullo_epi32(y, side));
            let words = _mm512_i32gather_epi32::<4>(_mm512_srli_epi32::<5>(i), self.0.as_ptr().cast());
            Some(_mm512_test_epi32_mask(words, _mm512_sllv_epi32(_mm512_set1_epi32(1), _mm512_and_si512(i, _mm512_set1_epi32(31)))))
        }
    }
}

/// The boxes the cart asks `tile_flag_at` with a constant `(w, h, flag)`
/// often: the player's hitbox against solids and against ice, and an
/// object's default 8x8 hitbox against solids. Every other box (the 10x10,
/// 16x16 and 18x18 hitboxes, a per-lane one) is the scan's.
pub const MAPPED: [(i16, i16, i16); 3] = [(6, 5, 0), (6, 5, ICE_FLAG), (8, 8, 0)];

/// The ice flag: `ice_at(x, y, w, h)` is `tile_flag_at(x, y, w, h, 4)`.
pub const ICE_FLAG: i16 = 4;

/// A ROOM's tiles as the cart's `tile_flag_at` reads them: per `MAPPED`
/// box its answer at every query position near the room, precomputed by
/// the scan, and the scan for every other query.
pub struct Room {
    pub x: i16,
    pub y: i16,
    /// `MAPPED[i]`'s answers, indexed by the QUERY's `(x, y)`.
    maps: [BoolMap; MAPPED.len()],
}

impl Room {
    /// Room `(x, y)`'s tiles, built once in the process: every block,
    /// kernel and interpreter of a room reads the one `Room`.
    pub fn of((x, y): (i16, i16)) -> &'static Room {
        static ROOMS: std::sync::Mutex<Vec<&'static Room>> = std::sync::Mutex::new(Vec::new());
        let mut all = ROOMS.lock().expect("the rooms");
        if let Some(r) = all.iter().find(|r| (r.x, r.y) == (x, y)) {
            return r;
        }
        let r: &'static Room = Box::leak(Box::new(Room::new(x, y)));
        all.push(r);
        r
    }

    fn new(x: i16, y: i16) -> Room {
        let maps = MAPPED.map(|(w, h, flag)| BoolMap::of(|qx, qy| scan(x, y, qx, qy, w, h, flag).expect("a mapped box's flag is one")));
        Room { x, y, maps }
    }

    /// The precomputed answers of `tile_flag_at(_, _, w, h, flag)`, if the
    /// box is `MAPPED`: a lane loop picks the map once per call.
    #[inline]
    pub fn map(&self, w: i16, h: i16, flag: i16) -> Option<&BoolMap> {
        MAPPED.iter().position(|&m| m == (w, h, flag)).map(|i| &self.maps[i])
    }

    /// `tile_flag_at(x, y, w, h, flag)`: the box's map where it covers the
    /// query, else the scan.
    pub fn flag_at(&self, x: i16, y: i16, w: i16, h: i16, flag: i16) -> Result<bool> {
        match self.map(w, h, flag).and_then(|m| m.get(x, y)) {
            Some(v) => Ok(v),
            None => scan(self.x, self.y, x, y, w, h, flag),
        }
    }
}

/// The tile scan: does any tile of room `(rx, ry)` under the box have
/// `flag`. The cart's loop, `for i=max(0,flr(x/8)),min(15,(x+w-1)/8)` (and
/// `j` likewise): its limit is a FRACTION, so the last column is the FLOOR
/// of `(x+w-1)/8`: a box wholly left of the room (`x+w-1` in [-7, -1])
/// scans nothing, not column 0 (rows likewise). The first column truncates
/// or floors alike under the `max`.
fn scan(rx: i16, ry: i16, x: i16, y: i16, w: i16, h: i16, flag: i16) -> Result<bool> {
    for ty in (y / 8).max(0)..=(y + h - 1).div_euclid(8).min(15) {
        for tx in (x / 8).max(0)..=(x + w - 1).div_euclid(8).min(15) {
            if CART.fget(CART.mget(rx * 16 + tx, ry * 16 + ty), flag)? {
                return Ok(true);
            }
        }
    }
    Ok(false)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Sixteen positions at once answer as each does, the map's edges and one
    /// past them included.
    #[test]
    fn sixteen_positions_answer_as_each_does() {
        let map = &Room::new(1, 0).maps[0];
        let (lo, hi) = (MIN as i32, MIN as i32 + SIDE as i32 - 1);
        let mut on = 0;
        for k in 0..20_000i32 {
            let at = |l: i32, m: i32| lo - (k % 50 == 0) as i32 + (k * m + l * 37) % (hi - lo + 1 + 2 * (k % 50 == 0) as i32);
            let (x, y): ([i32; 16], [i32; 16]) = (std::array::from_fn(|l| at(l as i32, 7)), std::array::from_fn(|l| at(l as i32, 13)));
            let each: Option<Vec<bool>> = x.iter().zip(&y).map(|(x, y)| map.get(*x as i16, *y as i16)).collect();
            let want = each.map(|e| e.iter().enumerate().fold(0u16, |m, (l, b)| m | (*b as u16) << l));
            assert_eq!(map.get16(&x, &y), want, "{x:?} {y:?}");
            on += want.is_some() as usize;
        }
        assert!((10_000..20_000).contains(&on), "{on} on the map");
    }

    /// Every `MAPPED` box answers the scan at every query position, in the
    /// maps' range and past it (the scan's), in an ice room and two others;
    /// the maps are not uniform.
    #[test]
    fn a_mapped_box_answers_the_scan_everywhere() {
        for (rx, ry) in [(1, 0), (3, 1), (6, 2)] {
            let room = Room::new(rx, ry);
            for (w, h, flag) in MAPPED {
                let map = room.map(w, h, flag).expect("a mapped box");
                let mut hits = 0;
                for y in -40..=170 {
                    for x in -40..=170 {
                        let want = scan(rx, ry, x, y, w, h, flag).expect("the scan");
                        assert_eq!(room.flag_at(x, y, w, h, flag).expect("flag_at"), want, "room ({rx},{ry}) {w}x{h} flag {flag} at ({x}, {y})");
                        let covered = (-32..=160).contains(&x) && (-32..=160).contains(&y);
                        assert_eq!(map.get(x, y), covered.then_some(want));
                        hits += want as usize;
                    }
                }
                assert!(hits > 0 || (flag == ICE_FLAG && (rx, ry) != (3, 1)), "room ({rx},{ry}) {w}x{h} flag {flag}: no hit");
            }
            assert!(room.map(1, 1, 0).is_none() && room.map(8, 8, ICE_FLAG).is_none(), "only the MAPPED boxes have a map");
        }
    }
}
