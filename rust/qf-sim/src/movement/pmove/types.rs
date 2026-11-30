use super::consts::*;
use qf_math::Vec3;

#[derive(Clone, Copy, Debug, Eq, PartialEq, PartialOrd, Ord)]
pub enum PmType {
    Normal,
    /// Free flight without collision: the legacy noclip/spectator movement.
    Spectator,
    Gib,
    Freeze,
    Chasecam,
}

/// Events emitted by prediction. Numeric values match the legacy event ids.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[repr(u8)]
pub enum PmEvent {
    Dash = 9,
    WallJump = 10,
    WallJumpFailed = 11,
    DoubleJump = 12,
    Jump = 13,
    JumpPad = 14,
    Fall = 15,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PredictedEvent {
    pub event: PmEvent,
    pub parameter: i32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PmTrace {
    pub fraction: f32,
    pub end_position: Vec3,
    pub plane_normal: Vec3,
    pub surface_flags: u32,
    pub contents: u32,
    pub entity: i32,
    pub start_solid: bool,
    pub all_solid: bool,
}

impl PmTrace {
    pub fn miss(end: Vec3) -> Self {
        Self {
            fraction: 1.0,
            end_position: end,
            plane_normal: Vec3::ZERO,
            surface_flags: 0,
            contents: 0,
            entity: -1,
            start_solid: false,
            all_solid: false,
        }
    }
}

/// Collision and contents queries needed by movement.
pub trait PmoveWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, contents_mask: u32) -> PmTrace;
    fn point_contents(&self, point: Vec3) -> u32;
    fn is_player_entity(&self, _entity: i32) -> bool {
        false
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PmoveStats {
    pub features: u32,
    pub no_user_control: i32,
    pub knockback: i32,
    pub crouch_time: i32,
    pub zoom_time: i32,
    pub dash_time: i32,
    pub wall_jump_time: i32,
    pub no_auto_attack: i32,
    pub stun: i32,
    /// Negative selects the default.
    pub max_speed: i32,
    pub jump_speed: i32,
    pub dash_speed: i32,
    pub forward_time: i32,
    pub crouch_slide_time: i32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PmoveState {
    pub pm_type: PmType,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub flags: u32,
    pub pm_time: i32,
    pub gravity: i32,
    pub delta_angles: [i16; 3],
    pub stats: PmoveStats,
    pub view_angles: Vec3,
    pub view_height: f32,
    pub mins: Vec3,
    pub maxs: Vec3,
}

impl PmoveState {
    pub fn new(origin: Vec3) -> Self {
        Self {
            pm_type: PmType::Normal,
            origin,
            velocity: Vec3::ZERO,
            flags: 0,
            pm_time: 0,
            gravity: GRAVITY,
            delta_angles: [0; 3],
            stats: PmoveStats {
                features: PMFEAT_DEFAULT,
                max_speed: DEFAULT_PLAYER_SPEED as i32,
                jump_speed: DEFAULT_JUMP_SPEED as i32,
                dash_speed: DEFAULT_DASH_SPEED as i32,
                ..PmoveStats::default()
            },
            view_angles: Vec3::ZERO,
            view_height: PLAYER_STAND_VIEWHEIGHT as f32,
            mins: PLAYER_STAND_MINS,
            maxs: PLAYER_STAND_MAXS,
        }
    }

    pub fn on_ground(&self) -> bool {
        self.flags & PMF_ON_GROUND != 0
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PmoveCommand {
    pub msec: u8,
    pub buttons: u8,
    pub forward_move: i8,
    pub side_move: i8,
    pub up_move: i8,
    /// Pitch, yaw and roll as 16-bit angles (65536 per turn).
    pub angles: [i16; 3],
}

#[derive(Clone, Copy, Debug, Default)]
pub struct PmoveRules {
    pub fall_damage: bool,
    pub match_paused: bool,
    pub snap_initially: bool,
    pub skip_collision: bool,
    pub skip_ladders: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct PmoveResult {
    pub events: Vec<PredictedEvent>,
    pub touch_entities: Vec<i32>,
    /// Entity standing on, or `None` when airborne.
    pub ground_entity: Option<i32>,
    pub water_level: u8,
    pub water_type: u32,
    pub ladder: bool,
    pub step: f32,
}

/// `GS_ClipVelocity`.
pub(super) fn clip_velocity(velocity: Vec3, normal: Vec3, overbounce: f32) -> Vec3 {
    let mut backoff = velocity.dot(normal);
    if backoff <= 0.0 {
        backoff *= overbounce;
    } else {
        backoff /= overbounce;
    }
    let mut clipped = Vec3::from_fn(|i| velocity[i] - normal[i] * backoff);
    let old_speed = velocity.length();
    let new_speed = clipped.length();
    if new_speed > old_speed {
        clipped.normalize();
        clipped *= old_speed;
    }
    clipped
}

pub(super) fn is_walkable(normal: Vec3) -> bool {
    f64::from(normal[2]) >= 0.7
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn clipping_never_increases_speed() {
        let velocity = Vec3::new(-10.0, 5.0, 0.0);
        let clipped = clip_velocity(velocity, Vec3::X * 1.5, 1.01);
        assert!(clipped.length() <= velocity.length());
    }
}
