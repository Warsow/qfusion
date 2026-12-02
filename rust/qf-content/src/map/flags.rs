//! Canonical contents and surface flags of the map IR.
//!
//! The numeric values equal the Q3/FBSP lump values, so the FBSP converter
//! copies them unchanged and collision stays bit-identical.

/// World-geometry volume that is solid to the standard collision masks.
///
/// This bit is set on brush shaders and is included in
/// [`crate::map::flags::MASK_PLAYERSOLID`] and
/// [`crate::map::flags::MASK_DEADSOLID`].
pub const CONTENTS_SOLID: u32 = 1;

/// Volume containing lava.
pub const CONTENTS_LAVA: u32 = 8;

/// Volume containing slime.
pub const CONTENTS_SLIME: u32 = 16;

/// Volume containing ordinary water.
pub const CONTENTS_WATER: u32 = 32;

/// Invisible player-only collision clip volume.
pub const CONTENTS_PLAYERCLIP: u32 = 0x10000;

/// Volume occupied by a living or non-world entity body.
pub const CONTENTS_BODY: u32 = 0x200_0000;

/// Content bits that block a living player's box trace.
///
/// The mask includes world solids, player-clip brushes, and entity bodies.
pub const MASK_PLAYERSOLID: u32 = CONTENTS_SOLID | CONTENTS_PLAYERCLIP | CONTENTS_BODY;

/// Content bits that block a dead player's box trace.
///
/// Unlike [`crate::map::flags::MASK_PLAYERSOLID`], this mask omits entity bodies.
pub const MASK_DEADSOLID: u32 = CONTENTS_SOLID | CONTENTS_PLAYERCLIP;

/// Content bits for all supported liquid volumes.
///
/// This mask combines water, slime, and lava and is suitable for a bitwise
/// membership test; it is not a single liquid-volume bit.
pub const MASK_WATER: u32 = CONTENTS_WATER | CONTENTS_LAVA | CONTENTS_SLIME;

/// Surface must not apply damage when touched or hit.
pub const SURF_NODAMAGE: u32 = 0x1;

/// Surface is slippery.
pub const SURF_SLICK: u32 = 0x2;

/// Surface represents sky geometry.
pub const SURF_SKY: u32 = 0x4;

/// Surface is climbable as a ladder.
pub const SURF_LADDER: u32 = 0x8;

/// Surface is omitted from normal drawing.
pub const SURF_NODRAW: u32 = 0x80;

/// Surface is marked for compiler/render traversal to skip.
pub const SURF_SKIP: u32 = 0x200;

/// Surface/curve must be excluded from solid collision.
pub const SURF_NONSOLID: u32 = 0x4000;

/// Surface disables wall-jump behavior.
pub const SURF_NOWALLJUMP: u32 = 0x8_0000;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn values_match_fbsp() {
        assert_eq!(
            [
                CONTENTS_SOLID,
                CONTENTS_LAVA,
                CONTENTS_SLIME,
                CONTENTS_WATER,
                CONTENTS_PLAYERCLIP,
                CONTENTS_BODY
            ],
            [1, 8, 16, 32, 0x10000, 0x200_0000]
        );
        assert_eq!(
            [
                SURF_NODAMAGE,
                SURF_SLICK,
                SURF_SKY,
                SURF_LADDER,
                SURF_NODRAW,
                SURF_SKIP,
                SURF_NONSOLID,
                SURF_NOWALLJUMP
            ],
            [0x1, 0x2, 0x4, 0x8, 0x80, 0x200, 0x4000, 0x8_0000]
        );
        assert_eq!(MASK_PLAYERSOLID, 0x201_0001);
        assert_eq!(MASK_DEADSOLID, 0x1_0001);
        assert_eq!(MASK_WATER, 56);
    }
}
