use qf_math::Vec3;

use qf_content::bsp::Bsp;

use super::pmove::{CONTENTS_PLAYERCLIP, CONTENTS_SOLID, MASK_WATER, PmTrace, PmoveWorld};

/// Static movement collision against world model 0 of a parsed BSP.
///
/// Patch faces are collidable; inline submodels are not (movers wrap this in
/// `entities::MoverWorld`), and every hit reports entity 0 (the world).
/// Coordinates and box bounds are engine world units. The adapter does not
/// maintain per-frame state or touch entity maps; it performs a single BSP
/// trace or point contents query for each [`PmoveWorld`] call.
pub struct BspWorld<'a> {
    bsp: &'a Bsp,
}

impl<'a> BspWorld<'a> {
    /// Creates a static world adapter around `bsp`.
    ///
    /// The adapter uses BSP world model 0 and borrows the BSP for as long as
    /// `BspWorld` exists. It is read-only and can be shared by successive
    /// deterministic movement ticks.
    pub fn new(bsp: &'a Bsp) -> Self {
        Self { bsp }
    }
}

impl PmoveWorld for BspWorld<'_> {
    /// Traces world model 0 with the supplied axis-aligned box and content mask.
    ///
    /// A BSP trace error is converted to [`PmTrace::miss`] at `end`; for a valid
    /// trace, the fraction, endpoint, plane, surface flags, contents, and solid
    /// flags are copied, and a hit reports world entity `0`.
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, contents_mask: u32) -> PmTrace {
        let Ok(trace) = self.bsp.trace(
            start.to_array(),
            end.to_array(),
            mins.to_array(),
            maxs.to_array(),
            contents_mask,
        ) else {
            return PmTrace::miss(end);
        };
        let hit = trace.fraction < 1.0 || trace.start_solid;
        PmTrace {
            fraction: trace.fraction,
            end_position: trace.end_position,
            plane_normal: trace.plane.map_or(Vec3::ZERO, |plane| plane.normal),
            surface_flags: trace.surface_flags,
            contents: trace.contents,
            entity: if hit { 0 } else { -1 },
            start_solid: trace.start_solid,
            all_solid: trace.all_solid,
        }
    }

    /// Returns canonical liquid and solid/player-clip content bits at `point`.
    ///
    /// It performs separate zero-box BSP samples for water and solid/player-clip
    /// groups, so ordinary open air contributes no bits.
    fn point_contents(&self, point: Vec3) -> u32 {
        let pt = point.to_array();
        let inside = |mask: u32| {
            self.bsp
                .trace(pt, pt, [0.0; 3], [0.0; 3], mask)
                .map_or(
                    0,
                    |trace| if trace.start_solid { trace.contents } else { 0 },
                )
        };
        inside(MASK_WATER) | inside(CONTENTS_SOLID | CONTENTS_PLAYERCLIP)
    }
}
