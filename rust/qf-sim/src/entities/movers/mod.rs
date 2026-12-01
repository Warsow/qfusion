//! Brush movers: `func_door`, `func_door_rotating`, `func_plat`, `func_button`
//! and `func_rotating`, ported from `g_func.cpp` with the pusher of
//! `g_phys.cpp` (`SV_Physics_Pusher` / `SV_Push`).
//!
//! Movers are stepped once per 8 ms tick after the player's movement, in the
//! legacy order: for every team captain in entity order, the thinks of the
//! whole team run, then the team is pushed along its velocities. Active walking`n//! players can be pushed, ridden on or crushed.

use bevy_ecs::prelude::{Component, Entity, Resource, World};
use qf_math::{Angles, Bounds, Vec3};

use qf_content::bsp::ModelPose;
use qf_content::bsp::entities::Entity as LumpEntity;

use super::components;
use super::components::{Enabled, Level, LumpIndex, Registry, TouchKind, UseKind, Volume};
use super::logic;
use super::parse::{atof, atoi, entity_angles, movedir, seconds_to_ms};
use super::{BrushModels, MoverPose, TriggerEvent};
use crate::movement::pmove::PmoveWorld;

/// `game.frametime` in milliseconds: one tick.
const FRAME_MS: i64 = 8;
const FRAME_S: f32 = 0.008;
const DOOR_START_OPEN: i32 = 1;
const DOOR_CRUSHER: i32 = 4;
const DOOR_TOGGLE: i32 = 32;
const DOOR_X_AXIS: i32 = 64;
const DOOR_Y_AXIS: i32 = 128;
const DOOR_REVERSE: i32 = 2;
const PLAT_LOW_TRIGGER: i32 = 1;
const ROTATING_START_OFF: i32 = 1;
const ROTATING_REVERSE: i32 = 2;
const ROTATING_X_AXIS: i32 = 4;
const ROTATING_Y_AXIS: i32 = 8;
const ROTATING_STOP: i32 = 32;
const DOOR_TRIGGER_RETRIGGER_MS: i64 = 1000;
const DOOR_TRIGGER_MARGIN: f32 = 80.0;
const PLAT_TRIGGER_MARGIN: f32 = 25.0;
const PLAT_WAIT_MS: i64 = 3000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum MoverKind {
    Door,
    DoorRotating,
    Plat,
    Button,
    Rotating,
    Explosive,
    Wall,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum State {
    Bottom,
    Top,
    Up,
    Down,
    Stopped,
    Accel,
    FullSpeed,
    Decel,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum MoverThink {
    MoveBegin,
    MoveWatch,
    MoveDone,
    AngleBegin,
    AngleWatch,
    AngleDone,
    DoorGoDown,
    PlatGoDown,
    ButtonReturn,
    RotateAccel,
    RotateDecel,
    SpawnDoorTrigger,
    CalcMoveSpeed,
    Explode,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum EndFunc {
    DoorHitTop,
    DoorHitBottom,
    PlatHitTop,
    PlatHitBottom,
    ButtonWait,
    ButtonDone,
}

/// `moveinfo` linear movement: position is a function of the server time.
#[derive(Clone, Copy, Debug)]
struct Linear {
    begin: Vec3,
    end: Vec3,
    timestamp: i64,
    duration: i64,
}

#[derive(Clone, Debug, Component)]
pub(super) struct Mover {
    pub entity: Entity,
    pub lump: usize,
    pub kind: MoverKind,
    pub model: usize,
    pub origin: Vec3,
    pub angles: Vec3,
    /// Local bounds of the brush model.
    mins: Vec3,
    maxs: Vec3,
    velocity: Vec3,
    avelocity: Vec3,
    linear: Option<Linear>,
    pub state: State,
    speed: f32,
    wait_s: f32,
    movedir: Vec3,
    distance: f32,
    start_origin: Vec3,
    end_origin: Vec3,
    start_angles: Vec3,
    end_angles: Vec3,
    dest: Vec3,
    dest_angles: Vec3,
    end_func: Option<EndFunc>,
    think: Option<(i64, MoverThink)>,
    spawnflags: i32,
    dmg: i32,
    health: i32,
    max_health: i32,
    accel: f32,
    decel: f32,
    current_speed: f32,
    team: Option<String>,
    leader_lump: usize,
    next_lump: Option<usize>,
    follower: bool,
    pushes: bool,
    trigger_stamp: i64,
    touchable: bool,
    pub active: bool,
    can_use: bool,
    delay_s: f32,
    initial_active: bool,
    initial_can_use: bool,
    initial_max_health: i32,
}

impl Mover {
    /// Debug text without the ECS entity id, which depends on spawn layout.
    pub(super) fn canonical(&self, mover_lumps: &[usize]) -> String {
        let canonical = Self {
            entity: Entity::PLACEHOLDER,
            leader_lump: mover_lumps
                .binary_search(&self.leader_lump)
                .expect("mover team leader"),
            next_lump: self.next_lump.map(|lump| {
                mover_lumps
                    .binary_search(&lump)
                    .expect("mover team follower")
            }),
            ..self.clone()
        };

        format!("{canonical:?}")
            .replace("leader_lump:", "leader:")
            .replace("next_lump:", "next:")
    }
}

/// Stable mover lookup and the team captain whose frame is running.
#[derive(Resource, Default)]
pub(in crate::entities) struct MoverIndex {
    pub mover_lumps: Vec<usize>,
    current_captain: Option<usize>,
}

fn mover_entity(world: &World, lump: usize) -> Entity {
    world
        .resource::<Registry>()
        .by_lump
        .get(lump)
        .copied()
        .flatten()
        .unwrap_or_else(|| panic!("mover lump {lump} has no entity"))
}

fn mv(world: &mut World, lump: usize) -> &mut Mover {
    let entity = mover_entity(world, lump);
    world
        .get_mut::<Mover>(entity)
        .unwrap_or_else(|| panic!("lump {lump} has no mover component"))
        .into_inner()
}

fn now(world: &World) -> i64 {
    world.resource::<Level>().time_ms
}

fn team_of(world: &World, lump: usize) -> Vec<usize> {
    let leader = world
        .get::<Mover>(mover_entity(world, lump))
        .expect("mover component")
        .leader_lump;
    let mut chain = vec![leader];
    while let Some(next) = world
        .get::<Mover>(mover_entity(world, *chain.last().unwrap()))
        .expect("mover component")
        .next_lump
    {
        chain.push(next);
    }
    chain
}

pub(in crate::entities) fn pose_of(pose: &MoverPose) -> ModelPose {
    let angles = Angles::from_array(pose.angles.to_array());
    ModelPose {
        origin: pose.origin,
        axis: (!angles.is_zero()).then(|| angles.to_axis()),
    }
}

/// `GClip_LinkEntity` bounds: rotated models use a sphere around the origin.
fn abs_bounds(origin: Vec3, angles: Vec3, mins: Vec3, maxs: Vec3) -> Bounds {
    if angles.is_zero() {
        Bounds::at(origin, mins, maxs).expanded_scalar(1.0)
    } else {
        let radius = mins.abs().max(maxs.abs()).length();
        Bounds::new(
            origin - Vec3::splat(radius + 1.0),
            origin + Vec3::splat(radius + 1.0),
        )
    }
}

struct Ctx<'a, 'b, 'p> {
    models: &'a dyn BrushModels,
    world: &'a dyn PmoveWorld,
    players: &'b mut [PushedPlayer<'p>],
}

mod push;
mod spawn;
mod step;
mod world;

pub(in crate::entities) use self::spawn::spawn_all;
pub(in crate::entities) use self::step::{
    destroy_explosive, reset_explosives, shoot, step, touched_by_player, trigger_touched, use_mover,
};
pub use world::{MoverWorld, PushedPlayer};

#[derive(Resource, Default)]
pub(in crate::entities) struct MoverPoseCache(pub Vec<MoverPose>);

pub(in crate::entities) use self::world::{refresh_mover_poses, sync_mover_poses};
