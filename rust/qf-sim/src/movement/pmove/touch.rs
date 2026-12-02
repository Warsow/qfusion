use super::types::{PmoveState, PredictedEvent};
use qf_math::Vec3;

/// Pose of the player before the current command, for swept trigger touching.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct TouchContext {
    /// Player origin before the movement command, in world units.
    pub previous_origin: Vec3,
    /// Player velocity before the movement command, in world units per second.
    pub previous_velocity: Vec3,
    /// Pitch/yaw/roll in the legacy convention (pitch positive downward).
    pub command_angles: [i16; 3],
}

/// Game-side trigger touching, called where the legacy `PMoveTouchTriggers`
/// hook runs: after the move completes and before delta angles are refreshed.
pub trait PmoveTouch {
    /// Processes map triggers and game-side entity effects for the completed move.
    ///
    /// `state` is mutable and may be changed by teleport, jumppad, or other
    /// triggers. `context` contains the pre-move origin/velocity and exact
    /// 16-bit command angles. `events` can be appended in hook execution order;
    /// movement subsequently refreshes `PmoveState::delta_angles` after this call.
    fn touch_triggers(
        &mut self,
        state: &mut PmoveState,
        context: &TouchContext,
        events: &mut Vec<PredictedEvent>,
    );
}
