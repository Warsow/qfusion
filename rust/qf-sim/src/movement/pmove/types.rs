use super::consts::*;
use qf_math::Vec3;

/// Player movement mode controlling collision and available movement behavior.
///
/// Normal players run the complete walking state machine. Spectators use
/// collision-free 3D flight. Gib and freeze/chasecam modes retain non-normal
/// state-machine handling and select different bounds/collision masks.
#[derive(Clone, Copy, Debug, Eq, PartialEq, PartialOrd, Ord)]
pub enum PmType {
    /// Fully simulated player with standing/crouch/water/special movement.
    Normal,
    /// Free flight without collision: the legacy noclip/spectator movement.
    Spectator,
    /// Dead/gib player using dead-solid collision and gib bounds.
    Gib,
    /// Frozen player with no prediction movement and zero view height.
    Freeze,
    /// Chase-camera/player mode with no normal movement and zero view height.
    Chasecam,
}

/// Events emitted by prediction. Numeric values match the legacy event ids.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[repr(u8)]
pub enum PmEvent {
    /// Dash started; parameter encodes direction: `0` forward/none,
    /// `1` left, `2` right, or `3` backward.
    Dash = 9,
    /// Successful wall jump; parameter is the encoded normal direction.
    WallJump = 10,
    /// Wall jump while stunned/failed; parameter is the encoded normal direction.
    WallJumpFailed = 11,
    /// Jump while already moving upward; parameter is currently `0`.
    DoubleJump = 12,
    /// Normal or additive jump; parameter is currently `0`.
    Jump = 13,
    /// Jumppad/trigger-set launch event; parameter is implementation-dependent.
    JumpPad = 14,
    /// Landing fall event; parameter is the legacy fall-damage integer.
    Fall = 15,
}

/// One predicted movement event and its legacy numeric parameter.
///
/// Events are emitted in movement execution order and parameter values are
/// implementation-defined by the variant; recording converts the variant's
/// numeric `repr(u8)` into a pair `(event_id, parameter)`.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PredictedEvent {
    /// Legacy movement event ID from [`PmEvent`].
    pub event: PmEvent,
    /// Variant-specific integer parameter (direction, damage, or zero).
    pub parameter: i32,
}

/// Result of a swept box or point-like collision query.
///
/// All positions and bounds are engine world units. `fraction` is a movement
/// path fraction from `0.0` to `1.0`, `plane_normal` is unit-length when a
/// collision plane exists, and `entity` is `-1` for no entity, `0` for world,
/// or a positive brush/entity ID for entities.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PmTrace {
    /// Fraction of the requested sweep reached before impact, or `1.0` for clear.
    pub fraction: f32,
    /// Contact or sweep endpoint in engine world units.
    pub end_position: Vec3,
    /// Unit normal of the hit plane, or zero for a miss.
    pub plane_normal: Vec3,
    /// Surface flags at the hit, such as ladder, sky, slick, or no-wall-jump.
    pub surface_flags: u32,
    /// Content bits at a point or box hit.
    pub contents: u32,
    /// Hit entity ID: `-1` no entity, `0` world, positive brush/entity ID.
    pub entity: i32,
    /// Whether the sweep started inside solid geometry.
    pub start_solid: bool,
    /// Whether the swept box was completely inside solid geometry.
    pub all_solid: bool,
}

impl PmTrace {
    /// Creates a clear-sweep result ending exactly at `end`.
    ///
    /// The result has fraction `1.0`, zero plane normal, no surface or content
    /// bits, entity `-1`, and both solid flags false.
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

/// Collision-world interface needed by the movement state machine.
///
/// Implementations return engine-world traces and content bits in the legacy
/// convention. Coordinates and bounds are world units, `contents_mask` is a
/// bitmask of solid/liquid/content categories, and traces must be deterministic
/// for replay and parity purposes. A miss is conventionally [`PmTrace::miss`]
/// or a trace with `fraction == 1.0`.
pub trait PmoveWorld {
    /// Sweeps an axis-aligned box from `start` toward `end`.
    ///
    /// `mins` and `maxs` are box-relative bounds. Only content categories in
    /// `contents_mask` should block or be reported. The result's fraction,
    /// endpoint, plane, surface flags, contents, entity, and solid flags must
    /// match the implementation's collision conventions.
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, contents_mask: u32) -> PmTrace;
    /// Reports the content bits at `point`, or zero for ordinary open air.
    ///
    /// Movement uses this to classify water level and liquid type. Implementations
    /// should return the canonical `CONTENTS_*`/`MASK_*` bits, not rendering flags.
    fn point_contents(&self, point: Vec3) -> u32;
    /// Reports whether `entity` is a player-occupied entity for wall-jump filtering.
    ///
    /// The default is false, which allows traces to entities during normal
    /// wall-jump checks. Implementations that track players can return true for
    /// those IDs to exclude telefrag/player wall surfaces.
    fn is_player_entity(&self, _entity: i32) -> bool {
        false
    }
}

/// Mutable gameplay statistics controlling player movement capabilities and timers.
///
/// Timers and durations are legacy integer values, generally milliseconds.
/// Negative/unspecified values select defaults for supported movement speeds.
/// Feature availability is a bitset from the `PMFEAT_*` constants.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PmoveStats {
    /// Bitset of enabled movement features (`PMFEAT_*`).
    pub features: u32,
    /// If greater than zero, suppresses forward/side/up player control.
    pub no_user_control: i32,
    /// If greater than zero, suppresses normal knockback-sensitive movement effects.
    pub knockback: i32,
    /// Crouch transition timer, in milliseconds, from zero to `CROUCH_TIME`.
    pub crouch_time: i32,
    /// Zoom timer, in milliseconds, from zero to `ZOOM_TIME`.
    pub zoom_time: i32,
    /// Remaining dash timing state in milliseconds.
    pub dash_time: i32,
    /// Remaining wall-jump timing state in milliseconds.
    pub wall_jump_time: i32,
    /// Legacy no-auto-attack timer/countdown value; `tick_timers` decreases it.
    pub no_auto_attack: i32,
    /// If greater than zero, the player is stunned and wall jumps use the failed form.
    pub stun: i32,
    /// Maximum normal-player speed; negative selects `DEFAULT_PLAYER_SPEED`.
    pub max_speed: i32,
    /// Jump launch speed before gravity compensation; negative uses the default.
    pub jump_speed: i32,
    /// Dash launch speed; negative uses `DEFAULT_DASH_SPEED`.
    pub dash_speed: i32,
    /// Remaining forward-acceleration gating time.
    pub forward_time: i32,
    /// Remaining crouch-slide timer, in milliseconds.
    pub crouch_slide_time: i32,
}

/// Mutable state retained by the legacy-compatible player movement function.
///
/// Origin is in engine world units and velocity in world units per second.
/// `view_angles` and `delta_angles` follow the legacy 16-bit angle conventions
/// internally: `view_angles` components are degrees in legacy pitch-down form,
/// and `delta_angles` is the three 16-bit server delta angle components.
/// Bounding `mins`/`maxs` are relative to `origin`, and flags/timers use
/// `PMF_*`/`PMFEAT_*` constants.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PmoveState {
    /// Movement mode and collision behavior for the next tick.
    pub pm_type: PmType,
    /// Player movement origin in engine world units.
    pub origin: Vec3,
    /// Current player velocity in world units per second.
    pub velocity: Vec3,
    /// Movement state bitset composed from `PMF_*` constants.
    pub flags: u32,
    /// Remaining legacy movement pause timer in milliseconds.
    pub pm_time: i32,
    /// Vertical acceleration in world units per second squared.
    pub gravity: i32,
    /// Server/rewrite angle deltas as 16-bit angle shorts.
    pub delta_angles: [i16; 3],
    /// Mutable capabilities and special-movement timers.
    pub stats: PmoveStats,
    /// Legacy entity-angle view components in degrees.
    pub view_angles: Vec3,
    /// Rendering eye height above `origin`, in world units.
    pub view_height: f32,
    /// Current collision minimum relative to `origin`, in world units.
    pub mins: Vec3,
    /// Current collision maximum relative to `origin`, in world units.
    pub maxs: Vec3,
}

impl PmoveState {
    /// Creates a standing normal player state at `origin`.
    ///
    /// The state starts at rest, with gravity `850`, default movement features
    /// and speeds, standing bounds, 30-unit view height, zero flags/timers,
    /// and zero legacy view/delta angles.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_math::Vec3;
    /// use qf_sim::movement::pmove::{
    ///     PmType, PmoveState, PLAYER_STAND_VIEWHEIGHT,
    /// };
    ///
    /// let state = PmoveState::new(Vec3::new(10.0, -20.0, 60.0));
    /// assert_eq!(state.pm_type, PmType::Normal);
    /// assert_eq!(state.origin, Vec3::new(10.0, -20.0, 60.0));
    /// assert_eq!(state.velocity, Vec3::ZERO);
    /// assert_eq!(state.view_height, PLAYER_STAND_VIEWHEIGHT as f32);
    /// assert!(!state.on_ground());
    /// ```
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

    /// Returns whether the state currently carries the `PMF_ON_GROUND` flag.
    ///
    /// This is a direct flag test; it does not trace the world or infer contact
    /// from origin and velocity.
    pub fn on_ground(&self) -> bool {
        self.flags & PMF_ON_GROUND != 0
    }
}

/// One legacy `pmove` command for a fixed movement interval.
///
/// Normal callers use signed movement axes from `-127` to `127`, where `127`
/// is approximately full forward/right/up push. The fields themselves are `i8`
/// values and `pmove` does not clamp direct calls, so `-128` is representable
/// even though public fixed-tick adapters clamp to `127` magnitude. Angles are
/// 16-bit shorts (65536 per turn), and `msec` is the duration in milliseconds.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PmoveCommand {
    /// Command duration in milliseconds; normal fixed ticks use `8`.
    pub msec: u8,
    /// Legacy button bitset (`BUTTON_WALK`, `BUTTON_SPECIAL`, `BUTTON_ZOOM`).
    pub buttons: u8,
    /// Forward movement amount in legacy axis units.
    pub forward_move: i8,
    /// Right/side movement amount in legacy axis units.
    pub side_move: i8,
    /// Upward movement amount in legacy axis units.
    pub up_move: i8,
    /// Pitch, yaw, and roll as 16-bit angles (65536 per turn).
    /// Pitch is positive downward in legacy entity-angle convention.
    pub angles: [i16; 3],
}

/// Rules that modify movement integration and collision behavior for a tick.
///
/// The default is no special damage rule, no paused timers, no initial
/// snap, normal collision, and ladders enabled.
#[derive(Clone, Copy, Debug, Default)]
pub struct PmoveRules {
    /// Enables fall-damage event calculation instead of suppressing damage.
    pub fall_damage: bool,
    /// Prevents timer countdown and some timing transitions for this tick.
    pub match_paused: bool,
    /// Snaps an initially invalid origin to a nearby valid one before integration.
    pub snap_initially: bool,
    /// Moves linearly for integration without collision traces.
    pub skip_collision: bool,
    /// Disables ladder detection and ladder-derived vertical currents.
    pub skip_ladders: bool,
}

/// Summarized outcome of one `pmove` integration call.
///
/// The state itself is updated in place in [`PmoveState`]; this structure exposes
/// emitted events, touched entities, ground/water/ladder classifications, and
/// step height needed by replay and public APIs.
#[derive(Clone, Debug, PartialEq)]
pub struct PmoveResult {
    /// Predicted movement events emitted in execution order.
    pub events: Vec<PredictedEvent>,
    /// Distinct touched entity IDs recorded by this tick, in encounter order.
    pub touch_entities: Vec<i32>,
    /// Ground entity standing on, or `None` when airborne.
    /// `0` identifies the world and positive values identify brush movers/entities.
    pub ground_entity: Option<i32>,
    /// Water depth level: `0` none, `1` at the lowest sample, `2` at the midpoint
    /// sample, or `3` at the view-height sample.
    pub water_level: u8,
    /// Canonical water/liquid content bits at the sampled player position.
    pub water_type: u32,
    /// Whether the final categorized movement mode found ladder content.
    pub ladder: bool,
    /// Vertical step height selected this tick, in world units; zero means no step.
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
