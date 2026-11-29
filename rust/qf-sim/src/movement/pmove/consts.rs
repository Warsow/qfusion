use qf_math::Vec3;

pub const GRAVITY: i32 = 850;
pub const BASE_GRAVITY: i32 = 800;
pub const GRAVITY_COMPENSATE: f32 = GRAVITY as f32 / BASE_GRAVITY as f32;
pub const STEP_SIZE: f32 = 18.0;
pub const CROUCH_TIME: i32 = 100;
pub const ZOOM_TIME: i32 = 60;
pub const DEFAULT_PLAYER_SPEED: f32 = 320.0;
pub const DEFAULT_JUMP_SPEED: f32 = 280.0;
pub const DEFAULT_DASH_SPEED: f32 = 450.0;
pub const MAX_TOUCH: usize = 32;

pub const PLAYER_STAND_MINS: Vec3 = Vec3::new(-16.0, -16.0, -24.0);
pub const PLAYER_STAND_MAXS: Vec3 = Vec3::new(16.0, 16.0, 40.0);
pub const PLAYER_STAND_VIEWHEIGHT: i32 = 30;
pub const PLAYER_CROUCH_MINS: Vec3 = Vec3::new(-16.0, -16.0, -24.0);
pub const PLAYER_CROUCH_MAXS: Vec3 = Vec3::new(16.0, 16.0, 16.0);
pub const PLAYER_CROUCH_VIEWHEIGHT: i32 = 12;
pub const PLAYER_GIB_MINS: Vec3 = Vec3::new(-16.0, -16.0, 0.0);
pub const PLAYER_GIB_MAXS: Vec3 = Vec3::new(16.0, 16.0, 16.0);
pub const PLAYER_GIB_VIEWHEIGHT: i32 = 8;

pub use qf_content::map::flags::{
    CONTENTS_BODY, CONTENTS_LAVA, CONTENTS_PLAYERCLIP, CONTENTS_SLIME, CONTENTS_SOLID,
    CONTENTS_WATER, MASK_DEADSOLID, MASK_PLAYERSOLID, MASK_WATER, SURF_LADDER, SURF_NODAMAGE,
    SURF_NOWALLJUMP, SURF_SKY, SURF_SLICK,
};

pub const BUTTON_WALK: u8 = 2;
pub const BUTTON_SPECIAL: u8 = 4;
pub const BUTTON_ZOOM: u8 = 16;

pub const PMF_WALLJUMPCOUNT: u32 = 1 << 0;
pub const PMF_JUMP_HELD: u32 = 1 << 1;
pub const PMF_ON_GROUND: u32 = 1 << 2;
pub const PMF_TIME_WATERJUMP: u32 = 1 << 3;
pub const PMF_TIME_LAND: u32 = 1 << 4;
pub const PMF_TIME_TELEPORT: u32 = 1 << 5;
pub const PMF_NO_PREDICTION: u32 = 1 << 6;
pub const PMF_DASHING: u32 = 1 << 7;
pub const PMF_SPECIAL_HELD: u32 = 1 << 8;
pub const PMF_WALLJUMPING: u32 = 1 << 9;
pub const PMF_DOUBLEJUMPED: u32 = 1 << 10;
pub const PMF_JUMPPAD_TIME: u32 = 1 << 11;
pub const PMF_CROUCH_SLIDING: u32 = 1 << 12;

pub const PMFEAT_CROUCH: u32 = 1 << 0;
pub const PMFEAT_WALK: u32 = 1 << 1;
pub const PMFEAT_JUMP: u32 = 1 << 2;
pub const PMFEAT_DASH: u32 = 1 << 3;
pub const PMFEAT_WALLJUMP: u32 = 1 << 4;
pub const PMFEAT_FWDBUNNY: u32 = 1 << 5;
pub const PMFEAT_AIRCONTROL: u32 = 1 << 6;
pub const PMFEAT_ZOOM: u32 = 1 << 7;
pub const PMFEAT_GHOSTMOVE: u32 = 1 << 8;
pub const PMFEAT_CONTINOUSJUMP: u32 = 1 << 9;
pub const PMFEAT_CROUCHSLIDING: u32 = 1 << 14;
pub const PMFEAT_ALL: u32 = 0xFFFF;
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
