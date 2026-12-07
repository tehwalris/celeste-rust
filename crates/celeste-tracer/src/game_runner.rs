//! Game setup: the start-room configuration the whole search agrees on (the
//! cart substitution, the win room, the level index).

use anyhow::{ensure, Result};

/// The room that means "won" from start room `(x, y)`: the one the cart's
/// `next_room` loads after it, `(x + 1, y)`, or `(0, y + 1)` from a row's
/// last room. Compare BOTH coordinates: the wrapped exit changes `room.y`.
pub fn win_room((x, y): (i16, i16)) -> (i16, i16) {
    if x == 7 {
        (0, y + 1)
    } else {
        (x + 1, y)
    }
}

/// The room before `(x, y)` in the game (`win_room`'s inverse; none before
/// the first).
pub fn previous_room((x, y): (i16, i16)) -> Option<(i16, i16)> {
    match (x, y) {
        (0, 0) => None,
        (0, y) => Some((7, y - 1)),
        (x, y) => Some((x - 1, y)),
    }
}

/// The cart's `level_index()` of room (x, y).
pub fn level_index(x: i16, y: i16) -> i16 {
    x % 8 + y * 8
}

/// The room of LEVEL `level` (1-based, as the tasdatabase numbers its
/// files: `TAS<level>.tas`): `level_index`'s inverse.
pub fn room_of_level(level: i16) -> (i16, i16) {
    ((level - 1) % 8, (level - 1) / 8)
}

/// The level whose big chest holds the orb (`max_djump=2`): room (5,2).
pub const ORB_LEVEL: i16 = 21;

/// Point the game's `_init` at the configured start room. Strict: the lua
/// must contain the default call exactly once, so an edit cannot silently
/// disable the substitution.
pub fn apply_start_room(game_lua: &str, s: &crate::settings::Settings) -> Result<String> {
    const PAT: &str = "load_room(1, 0)";
    let count = game_lua.matches(PAT).count();
    ensure!(count == 1, "expected exactly one {PAT:?} in the game lua, found {count}");
    let (x, y) = s.room;
    // The orb sets `max_djump=2` for the rest of the game; a later room
    // must start as a play-through reaches it, with the orb taken.
    let orb = if level_index(x, y) > ORB_LEVEL && !s.category.gemskip() { "max_djump=2 " } else { "" };
    Ok(game_lua.replacen(PAT, &format!("{}load_room({}, {})", orb, x, y), 1))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_rooms_follow_each_other_and_the_start_is_put_in_once() {
        assert_eq!((win_room((1, 0)), win_room((7, 1)), previous_room((0, 0))), ((2, 0), (0, 2), None));
        for (x, y) in (0..4).flat_map(|y| (0..8).map(move |x| (x, y))) {
            assert_eq!(previous_room(win_room((x, y))), Some((x, y)));
        }
        let start = |src: &str, room| apply_start_room(src, &crate::settings::Settings { room, ..Default::default() });
        assert_eq!(start("load_room(1, 0)", (1, 0)).unwrap(), "load_room(1, 0)");
        // Past the orb's room, the second dash.
        assert_eq!(start("load_room(1, 0)", (5, 2)).unwrap(), "load_room(5, 2)");
        assert_eq!(start("load_room(1, 0)", (6, 2)).unwrap(), "max_djump=2 load_room(6, 2)");
        assert!(start("load_room(7,3)", (1, 0)).is_err() && start("load_room(1, 0) load_room(1, 0)", (1, 0)).is_err());
    }
}
