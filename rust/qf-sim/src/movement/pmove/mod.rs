#![allow(clippy::needless_range_loop)] // index loops mirror the legacy per-axis C code
//! Port of the legacy Warsow player movement (`source/common/facilities/gs_pmove.cpp`).
//!
//! The implementation is independent of rendering, windowing and the BSP
//! format: it moves a [`crate::movement::pmove::PmoveState`] through any
//! [`crate::movement::pmove::PmoveWorld`]. The same code
//! can therefore run for local play, server authority and client prediction.
//!
//! Arithmetic deliberately mirrors the legacy `float` code, including its few
//! `double` promotions (`M_PI`, `0.001`, `SLIDEMOVE_PLANEINTERACT_EPSILON`),
//! because the ordering of branches and the exact event/flag transitions are
//! compared against recorded legacy traces. Trigger touching and entity
//! interaction are game-side concerns: they plug in through
//! [`crate::movement::pmove::PmoveTouch`].

use qf_math::{Angles, Basis, Vec3, angle_to_short, short_to_angle};

use super::directions::dir_to_byte;

mod categorize;
mod consts;
mod moves;
mod slide;
mod special;
mod touch;
mod types;

/// Re-exports the public movement constants and canonical content/surface masks.
pub use consts::{
    BASE_GRAVITY, BUTTON_SPECIAL, BUTTON_WALK, BUTTON_ZOOM, CONTENTS_BODY, CONTENTS_LAVA,
    CONTENTS_PLAYERCLIP, CONTENTS_SLIME, CONTENTS_SOLID, CONTENTS_WATER, CROUCH_TIME,
    DEFAULT_DASH_SPEED, DEFAULT_JUMP_SPEED, DEFAULT_PLAYER_SPEED, GRAVITY, GRAVITY_COMPENSATE,
    MASK_DEADSOLID, MASK_PLAYERSOLID, MASK_WATER, MAX_TOUCH, PLAYER_CROUCH_MAXS,
    PLAYER_CROUCH_MINS, PLAYER_CROUCH_VIEWHEIGHT, PLAYER_GIB_MAXS, PLAYER_GIB_MINS,
    PLAYER_GIB_VIEWHEIGHT, PLAYER_STAND_MAXS, PLAYER_STAND_MINS, PLAYER_STAND_VIEWHEIGHT,
    PMF_CROUCH_SLIDING, PMF_DASHING, PMF_DOUBLEJUMPED, PMF_JUMP_HELD, PMF_JUMPPAD_TIME,
    PMF_NO_PREDICTION, PMF_ON_GROUND, PMF_SPECIAL_HELD, PMF_TIME_LAND, PMF_TIME_TELEPORT,
    PMF_TIME_WATERJUMP, PMF_WALLJUMPCOUNT, PMF_WALLJUMPING, PMFEAT_AIRCONTROL, PMFEAT_ALL,
    PMFEAT_CONTINOUSJUMP, PMFEAT_CROUCH, PMFEAT_CROUCHSLIDING, PMFEAT_DASH, PMFEAT_DEFAULT,
    PMFEAT_FWDBUNNY, PMFEAT_GHOSTMOVE, PMFEAT_JUMP, PMFEAT_WALK, PMFEAT_WALLJUMP, PMFEAT_ZOOM,
    STEP_SIZE, SURF_LADDER, SURF_NODAMAGE, SURF_NOWALLJUMP, SURF_SKY, SURF_SLICK, ZOOM_TIME,
};

/// Re-exports the trigger-touch context and hook interface.
pub use touch::{PmoveTouch, TouchContext};

/// Re-exports movement modes, events, traces, commands, rules, state, and world interface.
pub use types::{
    PmEvent, PmTrace, PmType, PmoveCommand, PmoveResult, PmoveRules, PmoveState, PmoveStats,
    PmoveWorld, PredictedEvent,
};

use consts::{
    DEFAULT_CROUCHEDSPEED, DEFAULT_LADDERSPEED, DEFAULT_WALKSPEED, FALL_DAMAGE_MIN_DELTA,
    FALL_DAMAGE_SCALE, FALL_STEP_MIN_DELTA, MAX_CLIP_PLANES, MAX_FALLING_DAMAGE, PM_ACCELERATE,
    PM_AIRACCELERATE, PM_AIRCONTROL, PM_AIRCONTROL_BOUNCE_DELAY, PM_AIRDECELERATE, PM_CROUCHSLIDE,
    PM_CROUCHSLIDE_CONTROL, PM_CROUCHSLIDE_FADE, PM_CROUCHSLIDE_TIMEDELAY, PM_DASHJUMP_TIMEDELAY,
    PM_DASHUPSPEED, PM_DECELERATE, PM_FAILEDWJBOUNCEFACTOR, PM_FAILEDWJUPSPEED,
    PM_FORWARD_ACCEL_TIMEDELAY, PM_FRICTION, PM_OVERBOUNCE, PM_SPECIAL_CROUCH_INHIBIT,
    PM_STRAFEBUNNYACCEL, PM_WALLJUMP_FAILED_TIMEDELAY, PM_WALLJUMP_TIMEDELAY, PM_WATERACCELERATE,
    PM_WATERFRICTION, PM_WISHSPEED, PM_WJBOUNCEFACTOR, PM_WJUPSPEED,
    SLIDEMOVE_PLANEINTERACT_EPSILON, SLIDEMOVEFLAG_BLOCKED, SLIDEMOVEFLAG_TRAPPED,
    SLIDEMOVEFLAG_WALL_BLOCKED, SPEEDKEY,
};

/// Advances one legacy movement command (`Pmove`) without a game-side touch hook.
///
/// `rules` controls timer pause, initial snapping, collision skipping, ladder
/// skipping, and fall damage. `state` is mutated in place and must contain the
/// pre-command origin, velocity, flags, timers, bounds, and view angles.
/// `command.msec` becomes the fixed frame duration in seconds, axes are converted
/// at 500 units per second keyed by 127, and the collision mask is selected from
/// `PmoveState::pm_type`.
///
/// The returned [`PmoveResult`] contains only the per-tick events, touched
/// entities, ground/water/ladder classifications, and step height. It does not
/// include the updated state; read those values back from `state`.
pub fn pmove<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    state: &mut PmoveState,
    command: &PmoveCommand,
) -> PmoveResult {
    Mover::new(world, rules, state, *command, None).run()
}

/// Advances one movement command and then invokes a game-side trigger hook.
///
/// This is the legacy game-module sequence: integrate movement, call
/// `PmoveTouch::touch_triggers` with the pre-move origin/velocity and command
/// angles, then refresh `PmoveState::delta_angles` so trigger rewrites of view
/// angles are reflected in the next command. `touch` may modify `state` and
/// append predicted events to the returned tick outcome.
///
/// Without the hook, use [`pmove`] instead. Collision, timing, and replay
/// behavior inside movement are identical; only map/game-side trigger touching
/// and post-move delta-angle refresh are added.
pub fn pmove_with_touch<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    state: &mut PmoveState,
    command: &PmoveCommand,
    touch: &mut dyn PmoveTouch,
) -> PmoveResult {
    Mover::new(world, rules, state, *command, Some(touch)).run()
}

struct Mover<'a, W: PmoveWorld + ?Sized> {
    world: &'a W,
    rules: &'a PmoveRules,
    ps: &'a mut PmoveState,
    touch_hook: Option<&'a mut dyn PmoveTouch>,
    previous_velocity: Vec3,
    cmd: PmoveCommand,
    contents_mask: u32,
    events: Vec<PredictedEvent>,
    touch: Vec<i32>,
    ground_entity: i32,
    water_level: u8,
    water_type: u32,
    pm_ladder: bool,
    step: f32,

    origin: Vec3,
    velocity: Vec3,
    forward: Vec3,
    right: Vec3,
    up: Vec3,
    flat_forward: Vec3,
    frame_time: f32,
    ground_surface_flags: u32,
    ground_normal: Vec3,
    previous_origin: Vec3,
    ladder: bool,
    forward_push: f32,
    side_push: f32,
    up_push: f32,
    max_player_speed: f32,
    max_walk_speed: f32,
    max_crouched_speed: f32,
    jump_player_speed: f32,
    dash_player_speed: f32,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CalcPosition {
    WasGood,
    Corrected,
    Unsolved,
}

impl<'a, W: PmoveWorld + ?Sized> Mover<'a, W> {
    fn new(
        world: &'a W,
        rules: &'a PmoveRules,
        ps: &'a mut PmoveState,
        cmd: PmoveCommand,
        touch_hook: Option<&'a mut dyn PmoveTouch>,
    ) -> Self {
        Self {
            world,
            rules,
            ps,
            touch_hook,
            previous_velocity: Vec3::ZERO,
            cmd,
            contents_mask: 0,
            events: Vec::new(),
            touch: Vec::new(),
            ground_entity: -1,
            water_level: 0,
            water_type: 0,
            pm_ladder: false,
            step: 0.0,
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            forward: Vec3::ZERO,
            right: Vec3::ZERO,
            up: Vec3::ZERO,
            flat_forward: Vec3::ZERO,
            frame_time: 0.0,
            ground_surface_flags: 0,
            ground_normal: Vec3::ZERO,
            previous_origin: Vec3::ZERO,
            ladder: false,
            forward_push: 0.0,
            side_push: 0.0,
            up_push: 0.0,
            max_player_speed: 0.0,
            max_walk_speed: 0.0,
            max_crouched_speed: 0.0,
            jump_player_speed: 0.0,
            dash_player_speed: 0.0,
        }
    }

    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        self.world.trace(start, mins, maxs, end, self.contents_mask)
    }

    fn emit(&mut self, event: PmEvent, parameter: i32) {
        self.events.push(PredictedEvent { event, parameter });
    }

    fn add_touch_entity(&mut self, entity: i32) {
        if self.touch.len() >= MAX_TOUCH || entity < 0 || self.touch.contains(&entity) {
            return;
        }
        self.touch.push(entity);
    }

    fn feature(&self, feature: u32) -> bool {
        self.ps.stats.features & feature != 0
    }

    fn flag(&self, flag: u32) -> bool {
        self.ps.flags & flag != 0
    }

    fn begin_move(&mut self) {
        self.touch.clear();
        self.ground_entity = -1;
        self.water_type = 0;
        self.water_level = 0;
        self.step = 0.0;

        if !self.rules.skip_collision && self.rules.snap_initially {
            let (result, good) = self.calc_good_position(self.ps.origin);
            if result == CalcPosition::Corrected {
                self.ps.origin = good;
            }
        }
        self.origin = self.ps.origin;
        self.velocity = self.ps.velocity;
        self.previous_origin = self.ps.origin;
        self.previous_velocity = self.ps.velocity;
    }

    fn touch_triggers(&mut self) {
        let Some(hook) = self.touch_hook.as_mut() else {
            return;
        };
        let context = TouchContext {
            previous_origin: self.previous_origin,
            previous_velocity: self.previous_velocity,
            command_angles: self.cmd.angles,
        };
        hook.touch_triggers(self.ps, &context, &mut self.events);
        // Triggers may have turned the view (teleport): refresh delta angles.
        for i in 0..3 {
            let view = angle_to_short(self.ps.view_angles[i]) as i16;
            self.ps.delta_angles[i] = view.wrapping_sub(self.cmd.angles[i]);
        }
    }

    fn end_move(&mut self) {
        self.ps.origin = self.origin;
        self.ps.velocity = self.velocity;
    }

    fn run(mut self) -> PmoveResult {
        profiling::scope!("qf-sim::pmove");
        self.begin_move();

        let fall_velocity = if self.velocity[2] < 0.0 {
            self.velocity[2].abs()
        } else {
            0.0
        };
        self.frame_time = (f64::from(self.cmd.msec) * 0.001) as f32;

        self.max_player_speed = self.ps.stats.max_speed as f32;
        if self.max_player_speed < 0.0 {
            self.max_player_speed = DEFAULT_PLAYER_SPEED;
        }
        self.jump_player_speed = self.ps.stats.jump_speed as f32 * GRAVITY_COMPENSATE;
        if self.jump_player_speed < 0.0 {
            self.jump_player_speed = DEFAULT_JUMP_SPEED * GRAVITY_COMPENSATE;
        }
        self.dash_player_speed = self.ps.stats.dash_speed as f32;
        if self.dash_player_speed < 0.0 {
            self.dash_player_speed = DEFAULT_DASH_SPEED;
        }
        self.max_walk_speed = DEFAULT_WALKSPEED.min(self.max_player_speed * 0.66);
        self.max_crouched_speed = DEFAULT_CROUCHEDSPEED.min(self.max_player_speed * 0.5);

        self.contents_mask = match self.ps.pm_type {
            PmType::Freeze | PmType::Chasecam => {
                self.ps.flags |= PMF_NO_PREDICTION;
                0
            }
            PmType::Gib => {
                self.ps.flags |= PMF_NO_PREDICTION;
                MASK_DEADSOLID
            }
            PmType::Spectator => {
                self.ps.flags &= !PMF_NO_PREDICTION;
                MASK_DEADSOLID
            }
            PmType::Normal => {
                self.ps.flags &= !PMF_NO_PREDICTION;
                if self.feature(PMFEAT_GHOSTMOVE) {
                    MASK_DEADSOLID
                } else {
                    MASK_PLAYERSOLID
                }
            }
        };

        if !self.rules.match_paused {
            self.tick_timers();
        }

        self.forward_push = f32::from(self.cmd.forward_move) * SPEEDKEY / 127.0;
        self.side_push = f32::from(self.cmd.side_move) * SPEEDKEY / 127.0;
        self.up_push = f32::from(self.cmd.up_move) * SPEEDKEY / 127.0;

        if self.ps.stats.no_user_control > 0 {
            self.forward_push = 0.0;
            self.side_push = 0.0;
            self.up_push = 0.0;
            self.cmd.buttons = 0;
        }

        // Forward acceleration needs +forward held without strafing for a while.
        if self.forward_push <= 0.0 || self.side_push != 0.0 {
            self.ps.stats.forward_time = PM_FORWARD_ACCEL_TIMEDELAY;
        }

        if self.ps.pm_type != PmType::Normal {
            if !self.rules.match_paused {
                self.clear_dash();
                self.clear_wall_jump();
                self.ps.stats.stun = 0;
                self.ps.stats.knockback = 0;
                self.ps.stats.crouch_time = 0;
                self.ps.stats.zoom_time = 0;
                self.ps.flags &= !(PMF_JUMPPAD_TIME
                    | PMF_DOUBLEJUMPED
                    | PMF_TIME_WATERJUMP
                    | PMF_TIME_LAND
                    | PMF_TIME_TELEPORT
                    | PMF_SPECIAL_HELD);
                self.adjust_bbox();
            }

            if self.ps.pm_type == PmType::Spectator {
                self.apply_mouse_angles_clamp();
                self.fly_move(false);
            } else {
                self.forward_push = 0.0;
                self.side_push = 0.0;
                self.up_push = 0.0;
            }

            self.unstick_position();
            self.end_move();
            return self.finish();
        }

        self.apply_mouse_angles_clamp();
        self.adjust_bbox();
        self.check_zoom();
        self.categorize_position();

        let old_ground_entity = self.ground_entity;
        self.check_special_movement();

        if self.flag(PMF_TIME_TELEPORT) {
            // A teleport pause stays exactly in place.
        } else if self.flag(PMF_TIME_WATERJUMP) {
            self.add_gravity();
            if self.velocity[2] < 0.0 {
                self.ps.flags &= !(PMF_TIME_WATERJUMP | PMF_TIME_LAND | PMF_TIME_TELEPORT);
                self.ps.pm_time = 0;
            }
            self.step_slide_move();
        } else {
            // The order of these steps is part of the movement behaviour.
            self.check_jump();
            self.check_dash();
            self.check_wall_jump();
            self.check_crouch_slide();
            self.friction();

            if self.water_level >= 2 {
                self.water_move();
            } else {
                let mut angles = self.ps.view_angles;
                if angles[0] > 180.0 {
                    angles[0] -= 360.0;
                }
                angles[0] /= 3.0;
                let Basis { forward, right, up } =
                    Angles::from_array(angles.to_array()).to_vectors();
                self.forward = forward;
                self.right = right;
                self.up = up;

                // Looking straight up or down needs a special flat direction.
                self.flat_forward = if forward[2] == -1.0 {
                    up
                } else if forward[2] == 1.0 {
                    -up
                } else {
                    forward
                };
                self.flat_forward[2] = 0.0;
                self.flat_forward.normalize();

                self.move_walk();
            }
        }

        self.unstick_position();
        self.categorize_position();
        self.end_move();
        self.touch_triggers();

        // Mirrors the legacy "triggers may force ground off" guard.
        if !self.flag(PMF_ON_GROUND) && self.ground_entity != -1 {
            self.ground_entity = -1;
            self.velocity[2] = 0.0;
        }

        if self.ground_entity != -1 {
            // Keep the dash flag for at least 50 ms so a fresh dash is not removed.
            if self.ps.stats.dash_time < PM_DASHJUMP_TIMEDELAY - 50 {
                self.ps.flags &= !PMF_DASHING;
            }
            if self.ps.stats.wall_jump_time < PM_WALLJUMP_TIMEDELAY - 50 {
                self.clear_wall_jump();
            }
        }

        if old_ground_entity == -1 {
            let mut fall_delta = fall_velocity
                - if self.velocity[2] < 0.0 {
                    self.velocity[2].abs()
                } else {
                    0.0
                };
            match self.water_level {
                3 => fall_delta = 0.0,
                2 => fall_delta *= 0.25,
                1 => fall_delta *= 0.5,
                _ => {}
            }

            if fall_delta > FALL_STEP_MIN_DELTA {
                let damage = if !self.rules.fall_damage
                    || self.ground_surface_flags & SURF_NODAMAGE != 0
                    || self.flag(PMF_JUMPPAD_TIME)
                {
                    0.0
                } else {
                    (((fall_delta - FALL_DAMAGE_MIN_DELTA) / 10.0) * FALL_DAMAGE_SCALE)
                        .clamp(0.0, MAX_FALLING_DAMAGE)
                };
                self.emit(PmEvent::Fall, damage as i32);
            }
            self.ps.flags &= !PMF_JUMPPAD_TIME;
        }

        self.finish()
    }

    fn finish(self) -> PmoveResult {
        PmoveResult {
            events: self.events,
            touch_entities: self.touch,
            ground_entity: (self.ground_entity != -1).then_some(self.ground_entity),
            water_level: self.water_level,
            water_type: self.water_type,
            ladder: self.pm_ladder,
            step: self.step,
        }
    }
}
