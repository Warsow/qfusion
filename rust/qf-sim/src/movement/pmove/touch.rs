use super::types::{PmoveState, PredictedEvent};
use qf_math::Vec3;

/// Pose of the player before the current command, for swept trigger touching.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct TouchContext {
    pub previous_origin: Vec3,
    pub previous_velocity: Vec3,
    /// Pitch/yaw/roll in the legacy convention (pitch positive downward).
    pub command_angles: [i16; 3],
}

/// Game-side trigger touching, called where the legacy `PMoveTouchTriggers`
/// hook runs: after the move completes and before delta angles are refreshed.
pub trait PmoveTouch {
    fn touch_triggers(
        &mut self,
        state: &mut PmoveState,
        context: &TouchContext,
        events: &mut Vec<PredictedEvent>,
    );
}
