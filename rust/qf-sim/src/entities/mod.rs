//! Mode-blind map entity simulation shared by prediction and server simulation.
//!
//! The private ECS contains generic map entities, players, movers, projectiles,
//! and simulation timers. Gametype, bot, script, HUD, and objective compatibility
//! data is kept outside the ECS and does not participate in schedules or hashes.
//!
//! Full player ticks run the deterministic phases `Movement -> Weapons -> Touch
//! -> Movers -> Timers -> Replication -> Finish`. The public API exposes stable
//! lump indices and player slots, never Bevy entities.
//!
//! Spawn filtering is supplied transiently through [`MapSpawnFilter`](crate::entities::MapSpawnFilter):
//!
//! ```rust
//! use qf_math::Vec3;
//! use qf_sim::entities::{BrushModels, MapEntities, MapSpawnFilter};
//!
//! struct EmptyModels;
//! impl BrushModels for EmptyModels {
//!     fn model_bounds(&self, _: usize) -> Option<(Vec3, Vec3)> { None }
//!     fn box_touches_model(&self, _: usize, _: Vec3, _: Vec3, _: Vec3) -> bool { false }
//! }
//!
//! let entities: Vec<qf_content::bsp::entities::Entity> = Vec::new();
//! let map = MapEntities::spawn_with_filter(&entities, &EmptyModels, &MapSpawnFilter::free_for_all());
//! assert_eq!(map.trigger_count(), 0);
//! ```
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
mod replication;
mod schedule;
mod spawn;
#[cfg(test)]
mod tests;
mod timers;
mod touch;
mod weapons;

pub use brush_models::BrushModels;
pub use events::{Destination, MoverPose, Occupant, SpawnWarning, TriggerEvent, Victim};
pub use gametype::{Gametype, MapSpawnFilter};
pub use map_entities::MapEntities;
pub use movers::{MoverWorld, PushedPlayer};
#[doc(hidden)]
pub use objectives::{
    BombObjectiveState, BombPhase, BombSiteSpec, BombStateData, DueTimer, ScheduledTimerSpec,
    SiteExplosionSpec,
};
pub use replication::{NetKey, NetPlayerRep, NetScope, ReplicationDelta};
pub use timers::{FiredSimTimer, SimTimerSpec, TimerId};
pub use touch::PlayerTouch;
pub use weapons::ProjectileView;

/// Presentation assets and placement requirements for one live lump entity.
#[derive(Clone, Debug, PartialEq)]
pub struct EntityAssetRequirements {
    /// Zero-based index of the source entity in the BSP entity lump.
    pub lump_index: usize,
    /// Entity origin when the presentation asset has an origin component.
    pub origin: Option<qf_math::Vec3>,
    /// Entity pitch, yaw and roll angles in the legacy convention.
    pub angles: qf_math::Vec3,
    /// Models and attach points required to present this entity.
    pub models: Vec<qf_content::assets::EntityModelReference>,
    /// Whether the entity is currently visible.
    pub visible: bool,
}

/// Presentation snapshot of one caller-managed dynamic model.
#[derive(Clone, Debug, PartialEq)]
pub struct DynamicModelView {
    /// Caller-assigned stable ID used to update or remove this presentation model.
    pub id: u32,
    /// World-space origin of the dynamic model.
    pub origin: qf_math::Vec3,
    /// Yaw angle in degrees.
    pub yaw_degrees: f32,
    /// Model references currently assigned to this ID.
    pub models: Vec<qf_content::assets::EntityModelReference>,
    /// Optional skin assigned to this dynamic model.
    pub skin: Option<String>,
}

/// Default level gravity used when no entity lump supplies a different value.
pub const DEFAULT_LEVEL_GRAVITY: f32 = 850.0;

/// Brush movers stepped by [`crate::entities::MapEntities::step_movers`].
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
