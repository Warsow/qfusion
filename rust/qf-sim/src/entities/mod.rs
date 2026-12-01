//! Map entities that react to the player: jump pads, teleporters, hurt volumes,
//! generic triggers and the target entities they fire.
//!
//! Behaviour follows the legacy game module (`g_trigger.cpp`, `g_target.cpp`,
//! `g_utils.cpp:G_UseTargets/KillBox`, `client.cpp:G_TeleportPlayer`,
//! `g_clip.cpp:G_PMoveTouchTriggers` and `gs_misc.cpp:GS_TouchPushTrigger`).
//! The system is independent of rendering and windowing and runs from the
//! fixed-tick movement through [`crate::movement::pmove::PmoveTouch`], so a server and client
//! prediction can share it.
//!
//! Every lump entity is an entity of a private `bevy_ecs` world held by
//! [`MapEntities`]; no Bevy type is part of the public interface.
//!
//! Known differences from the legacy game:
//! - `G_PickTarget` chooses randomly among same-named targets, and
//!   `target_delay` applies a random jitter; this picks the first target and
//!   ignores the jitter, so the simulation stays deterministic.
//! - A jump pad whose target is not above it (NaN or zero airtime) is removed.
//! - The local player is the only activator. Player-dependent uses
//!   (`target_kill`, `target_teleporter`) act only while a player is present,
//!   so they are lost during a [`MapEntities::think`] without one.
//! - `KillBox` reports overlapping registered players by slot plus the occupants
//!   from [`MapEntities::set_occupants`] as [`TriggerEvent::Telefrag`]; the
//!   world-solid early-out of the legacy box trace is not ported.
//! - No health, team, race or `trigger_relay` RANDOM logic: damage and kills
//!   are reported as events, `START_OFF` volumes stay off until used.
//! - Thinks run at the start of the tick's touch pass rather than later in
//!   `G_RunFrame`.

const CONTENT_SOLID: u32 = super::movement::pmove::CONTENTS_SOLID;

mod brush_models;
mod components;
#[cfg(test)]
mod determinism_tests;
mod events;
mod gametype;
mod hash;
mod logic;
mod map_entities;
#[cfg(test)]
mod mover_tests;
mod movers;
mod objectives;
mod parse;
mod pickups;
#[cfg(test)]
mod player_tests;
mod players;
mod schedule;
mod spawn;
#[cfg(test)]
mod tests;
mod touch;
mod weapons;

pub use brush_models::BrushModels;
pub use events::{Destination, MoverPose, Occupant, SpawnWarning, TriggerEvent, Victim};
pub use gametype::Gametype;
pub use map_entities::MapEntities;
pub use movers::{MoverWorld, PushedPlayer};
pub use objectives::{
    BombObjectiveState, BombPhase, BombSiteSpec, BombStateData, DueTimer, ScheduledTimerSpec,
    SiteExplosionSpec,
};
pub use touch::PlayerTouch;
pub use weapons::ProjectileView;

#[derive(Clone, Debug, PartialEq)]
pub struct EntityAssetRequirements {
    pub lump_index: usize,
    pub origin: Option<qf_math::Vec3>,
    pub angles: qf_math::Vec3,
    pub models: Vec<qf_content::assets::EntityModelReference>,
    pub visible: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct DynamicModelView {
    pub id: u32,
    pub origin: qf_math::Vec3,
    pub yaw_degrees: f32,
    pub models: Vec<qf_content::assets::EntityModelReference>,
}

pub const DEFAULT_ENEMY_MODEL: &str = qf_content::assets::paths::models::DEFAULT_PLAYER_MODEL;
pub const DEFAULT_ENEMY_SKIN: &str = qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN;

/// Authoritative construction state for a fixed-position enemy.
#[derive(Clone, Debug, PartialEq)]
pub struct EnemySpec {
    pub origin: qf_math::Vec3,
    pub yaw_degrees: f32,
    pub health: f32,
    pub model: qf_content::assets::EntityModelReference,
    pub skin: Option<String>,
}

impl EnemySpec {
    pub fn player(origin: qf_math::Vec3, yaw_degrees: f32, health: f32) -> Self {
        Self {
            origin,
            yaw_degrees,
            health,
            model: qf_content::assets::EntityModelReference {
                model: DEFAULT_ENEMY_MODEL.to_owned(),
                attach_to_tag: None,
                animated: false,
            },
            skin: Some(DEFAULT_ENEMY_SKIN.to_owned()),
        }
    }

    pub fn with_model(
        origin: qf_math::Vec3,
        yaw_degrees: f32,
        health: f32,
        model: qf_content::assets::EntityModelReference,
        skin: Option<String>,
    ) -> Self {
        Self {
            origin,
            yaw_degrees,
            health,
            model,
            skin,
        }
    }
}

impl From<(qf_math::Vec3, f32, f32)> for EnemySpec {
    fn from((origin, yaw_degrees, health): (qf_math::Vec3, f32, f32)) -> Self {
        Self::player(origin, yaw_degrees, health)
    }
}

impl From<(qf_math::Vec3, f32, u32)> for EnemySpec {
    fn from((origin, yaw_degrees, health): (qf_math::Vec3, f32, u32)) -> Self {
        Self::player(origin, yaw_degrees, health as f32)
    }
}

impl From<(qf_math::Vec3, f32, i32)> for EnemySpec {
    fn from((origin, yaw_degrees, health): (qf_math::Vec3, f32, i32)) -> Self {
        Self::player(origin, yaw_degrees, health as f32)
    }
}

impl
    From<(
        qf_math::Vec3,
        f32,
        f32,
        qf_content::assets::EntityModelReference,
        Option<String>,
    )> for EnemySpec
{
    fn from(
        (origin, yaw_degrees, health, model, skin): (
            qf_math::Vec3,
            f32,
            f32,
            qf_content::assets::EntityModelReference,
            Option<String>,
        ),
    ) -> Self {
        Self::with_model(origin, yaw_degrees, health, model, skin)
    }
}

impl
    From<(
        qf_math::Vec3,
        f32,
        u32,
        qf_content::assets::EntityModelReference,
        Option<String>,
    )> for EnemySpec
{
    fn from(
        (origin, yaw_degrees, health, model, skin): (
            qf_math::Vec3,
            f32,
            u32,
            qf_content::assets::EntityModelReference,
            Option<String>,
        ),
    ) -> Self {
        Self::with_model(origin, yaw_degrees, health as f32, model, skin)
    }
}

impl
    From<(
        qf_math::Vec3,
        f32,
        i32,
        qf_content::assets::EntityModelReference,
        Option<String>,
    )> for EnemySpec
{
    fn from(
        (origin, yaw_degrees, health, model, skin): (
            qf_math::Vec3,
            f32,
            i32,
            qf_content::assets::EntityModelReference,
            Option<String>,
        ),
    ) -> Self {
        Self::with_model(origin, yaw_degrees, health as f32, model, skin)
    }
}

/// Deterministic read-only snapshot of a static enemy.
#[derive(Clone, Debug, PartialEq)]
pub struct EnemyView {
    pub id: u32,
    pub origin: qf_math::Vec3,
    pub yaw_degrees: f32,
    pub health: f32,
    pub max_health: f32,
    pub alive: bool,
    pub visible: bool,
    pub model: qf_content::assets::EntityModelReference,
    pub skin: Option<String>,
}

pub const DEFAULT_LEVEL_GRAVITY: f32 = 850.0;

/// Brush movers stepped by [`MapEntities::step_movers`].
pub const SUPPORTED_MOVERS: &[&str] = &[
    "func_door",
    "func_door_rotating",
    "func_plat",
    "func_button",
    "func_rotating",
    "func_explosive",
    "func_wall",
];

/// Classnames with a volume or a think that fire targets.
pub const SUPPORTED_TRIGGERS: &[&str] = &[
    "trigger_push",
    "trigger_teleport",
    "trigger_hurt",
    "trigger_multiple",
    "trigger_once",
    "trigger_counter",
    "trigger_always",
    "trigger_relay",
];
/// Classnames fired by triggers.
pub const SUPPORTED_ACTIONS: &[&str] = &[
    "target_relay",
    "target_delay",
    "target_kill",
    "target_print",
    "target_teleporter",
    "func_killbox",
];
/// Classnames used only as aiming points or destinations, or without effect.
pub const SUPPORTED_TARGETS: &[&str] = &[
    "target_position",
    "info_notnull",
    "target_push",
    "misc_teleporter_dest",
    "info_teleport_destination",
    // Only sets `edict_t::gravity`, which pmove never reads.
    "trigger_gravity",
];

fn is_inert(classname: &str) -> bool {
    classname == "worldspawn" || SUPPORTED_TARGETS.contains(&classname)
}

#[cfg(test)]
use super::movement::player::StepError;
#[cfg(test)]
use super::movement::pmove::{
    PMF_ON_GROUND, PMF_TIME_TELEPORT, PmEvent, PmType, PmoveState, PredictedEvent, TouchContext,
};
#[cfg(test)]
use super::movement::walk::{WalkCommand, WalkPlayer};
#[cfg(test)]
use bevy_ecs::prelude::World;
#[cfg(test)]
use brush_models::sweep_box;
#[cfg(test)]
use parse::atof;
#[cfg(test)]
use qf_content::bsp::entities::Entity;
#[cfg(test)]
use qf_math::Vec3;
