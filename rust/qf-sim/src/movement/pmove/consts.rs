use qf_math::Vec3;

/// Legacy gravity acceleration in world units per second squared.
pub const GRAVITY: i32 = 850;
/// Reference gravity used to derive the gravity compensation ratio.
pub const BASE_GRAVITY: i32 = 800;
/// Ratio applied to legacy jump and special vertical speeds:
/// `GRAVITY / BASE_GRAVITY`, computed as `850.0 / 800.0`.
pub const GRAVITY_COMPENSATE: f32 = GRAVITY as f32 / BASE_GRAVITY as f32;
/// Maximum ordinary upward step traversal height in world units.
pub const STEP_SIZE: f32 = 18.0;
/// Time in milliseconds for crouching and uncrouching to complete.
pub const CROUCH_TIME: i32 = 100;
/// Time in milliseconds at which the zoom timer clamps.
pub const ZOOM_TIME: i32 = 60;
/// Default normal-player maximum horizontal speed in world units per second.
pub const DEFAULT_PLAYER_SPEED: f32 = 320.0;
/// Default standing jump launch speed before gravity compensation.
pub const DEFAULT_JUMP_SPEED: f32 = 280.0;
/// Default dash launch horizontal speed in world units per second.
pub const DEFAULT_DASH_SPEED: f32 = 450.0;
/// Maximum number of distinct touched entity IDs retained per movement tick.
pub const MAX_TOUCH: usize = 32;

/// Standing player collision minimum relative to the origin, in world units.
pub const PLAYER_STAND_MINS: Vec3 = Vec3::new(-16.0, -16.0, -24.0);
/// Standing player collision maximum relative to the origin, in world units.
pub const PLAYER_STAND_MAXS: Vec3 = Vec3::new(16.0, 16.0, 40.0);
/// Standing eye/view height relative to the player origin.
pub const PLAYER_STAND_VIEWHEIGHT: i32 = 30;
/// Fully crouched collision minimum relative to the origin, in world units.
pub const PLAYER_CROUCH_MINS: Vec3 = Vec3::new(-16.0, -16.0, -24.0);
/// Fully crouched collision maximum relative to the origin, in world units.
pub const PLAYER_CROUCH_MAXS: Vec3 = Vec3::new(16.0, 16.0, 16.0);
/// Fully crouched eye/view height relative to the player origin.
pub const PLAYER_CROUCH_VIEWHEIGHT: i32 = 12;
/// Gib player collision minimum relative to the origin, in world units.
pub const PLAYER_GIB_MINS: Vec3 = Vec3::new(-16.0, -16.0, 0.0);
/// Gib player collision maximum relative to the origin, in world units.
pub const PLAYER_GIB_MAXS: Vec3 = Vec3::new(16.0, 16.0, 16.0);
/// Gib player eye/view height relative to the player origin.
pub const PLAYER_GIB_VIEWHEIGHT: i32 = 8;

/// Canonical map content, surface, and collision-mask constants re-exported
/// from `qf-content`; these numeric bits match the BSP/FBSP lump values.
pub use qf_content::map::flags::{
    CONTENTS_BODY, CONTENTS_LAVA, CONTENTS_PLAYERCLIP, CONTENTS_SLIME, CONTENTS_SOLID,
    CONTENTS_WATER, MASK_DEADSOLID, MASK_PLAYERSOLID, MASK_WATER, SURF_LADDER, SURF_NODAMAGE,
    SURF_NOWALLJUMP, SURF_SKY, SURF_SLICK,
};

/// Legacy walk-mode button bit in `PmoveCommand::buttons`.
pub const BUTTON_WALK: u8 = 2;
/// Legacy special-movement button bit (dash/wall-jump) in `PmoveCommand::buttons`.
pub const BUTTON_SPECIAL: u8 = 4;
/// Legacy zoom button bit in `PmoveCommand::buttons`.
pub const BUTTON_ZOOM: u8 = 16;

/// Player is carrying a wall-jump count state.
pub const PMF_WALLJUMPCOUNT: u32 = 1 << 0;
/// Jump button is held and should prevent repeated non-continuous jump starts.
pub const PMF_JUMP_HELD: u32 = 1 << 1;
/// Player is currently categorized as standing on valid ground.
pub const PMF_ON_GROUND: u32 = 1 << 2;
/// A water-jump timing pause is active.
pub const PMF_TIME_WATERJUMP: u32 = 1 << 3;
/// A landing timing pause is active.
pub const PMF_TIME_LAND: u32 = 1 << 4;
/// A teleport timing pause is active and movement stays in place.
pub const PMF_TIME_TELEPORT: u32 = 1 << 5;
/// The movement state is marked so prediction should not run.
pub const PMF_NO_PREDICTION: u32 = 1 << 6;
/// A dash is currently active.
pub const PMF_DASHING: u32 = 1 << 7;
/// The special-movement button is held.
pub const PMF_SPECIAL_HELD: u32 = 1 << 8;
/// A wall-jump vertical/horizontal state is active.
pub const PMF_WALLJUMPING: u32 = 1 << 9;
/// Legacy double-jump state flag; cleared during non-normal mode cleanup.
pub const PMF_DOUBLEJUMPED: u32 = 1 << 10;
/// A jumppad timing state suppresses normal airborne control.
pub const PMF_JUMPPAD_TIME: u32 = 1 << 11;
/// A crouch-slide state is active.
pub const PMF_CROUCH_SLIDING: u32 = 1 << 12;

/// Feature bit enabling crouching and crouched collision bounds.
pub const PMFEAT_CROUCH: u32 = 1 << 0;
/// Feature bit enabling the deliberate walking speed mode.
pub const PMFEAT_WALK: u32 = 1 << 1;
/// Feature bit enabling normal and double jumping.
pub const PMFEAT_JUMP: u32 = 1 << 2;
/// Feature bit enabling dash movement.
pub const PMFEAT_DASH: u32 = 1 << 3;
/// Feature bit enabling wall-jump movement.
pub const PMFEAT_WALLJUMP: u32 = 1 << 4;
/// Feature bit enabling the forward-bunny acceleration mode.
pub const PMFEAT_FWDBUNNY: u32 = 1 << 5;
/// Feature bit enabling the air-control movement branch.
pub const PMFEAT_AIRCONTROL: u32 = 1 << 6;
/// Feature bit enabling zoom button/timer handling.
pub const PMFEAT_ZOOM: u32 = 1 << 7;
/// Feature bit enabling ghost/dead-solid collision behavior.
pub const PMFEAT_GHOSTMOVE: u32 = 1 << 8;
/// Feature bit enabling continuous rather than held-edge jump input.
pub const PMFEAT_CONTINOUSJUMP: u32 = 1 << 9;
/// Feature bit enabling crouch-slide movement.
pub const PMFEAT_CROUCHSLIDING: u32 = 1 << 14;
/// Mask containing all defined movement feature bits.
pub const PMFEAT_ALL: u32 = 0xFFFF;
/// Default feature mask: all features except ghost movement and crouch sliding.
pub const PMFEAT_DEFAULT: u32 = PMFEAT_ALL & !(PMFEAT_GHOSTMOVE | PMFEAT_CROUCHSLIDING);

pub(super) const SPEEDKEY: f32 = 500.0;
pub(super) const PM_DASHJUMP_TIMEDELAY: i32 = 1000;
pub(super) const PM_WALLJUMP_TIMEDELAY: i32 = 1300;
pub(super) const PM_WALLJUMP_FAILED_TIMEDELAY: i32 = 700;
pub(super) const PM_SPECIAL_CROUCH_INHIBIT: i32 = 400;
pub(super) const PM_AIRCONTROL_BOUNCE_DELAY: i32 = 200;
pub(super) const PM_OVERBOUNCE: f32 = 1.01;
pub(super) const PM_CROUCHSLIDE: i32 = 1500;
pub(super) const PM_CROUCHSLIDE_FADE: i32 = 500;
pub(super) const PM_CROUCHSLIDE_TIMEDELAY: i32 = 700;
pub(super) const PM_CROUCHSLIDE_CONTROL: f32 = 3.0;
pub(super) const PM_FORWARD_ACCEL_TIMEDELAY: i32 = 0;

pub(super) const DEFAULT_WALKSPEED: f32 = 160.0;
pub(super) const DEFAULT_CROUCHEDSPEED: f32 = 100.0;
pub(super) const DEFAULT_LADDERSPEED: f32 = 250.0;

pub(super) const PM_FRICTION: f32 = 8.0;
pub(super) const PM_WATERFRICTION: f32 = 1.0;
pub(super) const PM_WATERACCELERATE: f32 = 10.0;
pub(super) const PM_ACCELERATE: f32 = 12.0;
pub(super) const PM_DECELERATE: f32 = 12.0;
pub(super) const PM_AIRACCELERATE: f32 = 1.0;
pub(super) const PM_AIRDECELERATE: f32 = 2.0;
pub(super) const PM_AIRCONTROL: f32 = 150.0;
pub(super) const PM_STRAFEBUNNYACCEL: f32 = 70.0;
pub(super) const PM_WISHSPEED: f32 = 30.0;

pub(super) const PM_DASHUPSPEED: f32 = 174.0 * GRAVITY_COMPENSATE;
pub(super) const PM_WJUPSPEED: f32 = 330.0 * GRAVITY_COMPENSATE;
pub(super) const PM_FAILEDWJUPSPEED: f32 = 50.0 * GRAVITY_COMPENSATE;
pub(super) const PM_WJBOUNCEFACTOR: f32 = 0.3;
pub(super) const PM_FAILEDWJBOUNCEFACTOR: f32 = 0.1;

pub(super) const SLIDEMOVE_PLANEINTERACT_EPSILON: f64 = 0.05;
pub(super) const SLIDEMOVEFLAG_WALL_BLOCKED: u32 = 8;
pub(super) const SLIDEMOVEFLAG_TRAPPED: u32 = 4;
pub(super) const SLIDEMOVEFLAG_BLOCKED: u32 = 2;
pub(super) const MAX_CLIP_PLANES: usize = 5;

pub(super) const FALL_DAMAGE_MIN_DELTA: f32 = 675.0;
pub(super) const FALL_STEP_MIN_DELTA: f32 = 400.0;
pub(super) const MAX_FALLING_DAMAGE: f32 = 15.0;
pub(super) const FALL_DAMAGE_SCALE: f32 = 1.0;
