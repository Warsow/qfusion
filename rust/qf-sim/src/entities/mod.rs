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
//! [`crate::entities::MapEntities`]; no Bevy type is part of the public interface.
//!
//! # Scheduling and IDs
//! [`crate::entities::MapEntities`] advances a fixed-tick, single-threaded ECS schedule. When
//! a full player tick is requested, the schedule runs movement, weapons,
//! player-trigger thinks/touches, pickups and timers, mover stepping and bomb
//! world-model synchronization in that order. Thinks are also available
//! without a player, and a standalone `pmove` touch pass can run only the
//! touch portion. Schedule state is reset after each pass.
//!
//! Map entities use the 0-based position in the parsed entity lump as their
//! stable lump ID. Player IDs are engine slot numbers, capped at 64 and used
//! in ascending slot order. Dynamic presentation models use caller-assigned
//! `u32` IDs, while projectiles use their own spawn-ordered `u32` IDs.
//! Collision-facing trace entities return the lump ID rather than a Bevy
//! [`bevy_ecs::entity::Entity`].
//!
//! # Player and entity lifecycle
//! A [`crate::entities::MapEntities`] world may hold a walking or noclip player, a roster
//! entry for gametype use, or no player at all. Players are inserted and
//! replaced by slot; removing a slot despawns that player's ECS entity.
//! Walking state is authoritative and is synchronized with hitboxes after
//! movement. Dead, noclip and spectator players are not damageable. Trigger
//! and weapon code produces events and damage requests instead of applying
//! arbitrary gameplay rules itself.
//!
//! Map lump entities are instantiated once, but can be enabled, delayed,
//! hidden, despawned or destroyed by the supported action and mover logic.
//! Unsupported classnames are retained in [`crate::entities::MapEntities::unsupported_classnames`]
//! as lump-count diagnostics rather than affecting deterministic simulation.
//! The public API drains event queues explicitly; draining a queue removes
//! the returned events.
//!
//! # Movers, collisions and determinism
//! Movers expose ordered [`crate::entities::MoverPose`] values for the active brush models.
//! [`crate::entities::MoverWorld`] overlays those poses onto a static
//! [`crate::movement::pmove::PmoveWorld`] collision
//! implementation, so the nearest hit and point contents include both static
//! world geometry and active movers. Pusher systems carry walking players,
//! update their ground entity and may emit [`crate::entities::TriggerEvent::Crush`] events.
//! [`crate::entities::BrushModels`] supplies inline-model bounds and traces; its default trace
//! is axis-aligned and implementations may provide transformed collision.
//!
//! Selection and timing that could otherwise introduce replay divergence are
//! intentionally deterministic: target selection uses lump order, target-delay
//! jitter is omitted, and random draws use seeded streams. The seed, fixed
//! tick and purpose make [`crate::entities::MapEntities::rng_stream`] independent for each
//! gameplay consumer. The map entity world is not tied to wall-clock or
//! rendering state.
//!
//! Known differences from the legacy game:
//! - `G_PickTarget` chooses randomly among same-named targets, and
//!   `target_delay` applies a random jitter; this picks the first target and
//!   ignores the jitter, so the simulation stays deterministic.
//! - A jump pad whose target is not above it (NaN or zero airtime) is removed.
//! - The local player is the only activator. Player-dependent uses
//!   (`target_kill`, `target_teleporter`) act only while a player is present,
//!   so they are lost during a [`crate::entities::MapEntities::think`] without one.
//! - `KillBox` reports overlapping registered players by slot plus the occupants
//!   from [`crate::entities::MapEntities::set_occupants`] as [`crate::entities::TriggerEvent::Telefrag`]; the
//!   world-solid early-out of the legacy box trace is not ported.
//! - No health, team, race or `trigger_relay` RANDOM logic: damage and kills
//!   are reported as events, `START_OFF` volumes stay off until used.
//! - Thinks run at the start of the tick's touch pass rather than later in
//!   `G_RunFrame`.
//!
//! # Example: spawn in a gametype
//! A BSP implementation supplies brush data; an empty entity set is enough to
//! demonstrate creation and fixed-tick state.
//!
//! ```rust
//! use qf_math::Vec3;
//! use qf_sim::entities::{BrushModels, Gametype, MapEntities};
//!
//! struct EmptyModels;
//!
//! impl BrushModels for EmptyModels {
//!     fn model_bounds(&self, _index: usize) -> Option<(Vec3, Vec3)> {
//!         None
//!     }
//!
//!     fn box_touches_model(
//!         &self,
//!         _index: usize,
//!         _origin: Vec3,
//!         _mins: Vec3,
//!         _maxs: Vec3,
//!     ) -> bool {
//!         false
//!     }
//! }
//!
//! let models = EmptyModels;
//! let entities: Vec<qf_content::bsp::entities::Entity> = Vec::new();
//! let map = MapEntities::spawn_for_gametype(
//!     &entities,
//!     &models,
//!     &Gametype::free_for_all(),
//! );
//! assert_eq!(map.trigger_count(), 0);
//! assert_eq!(map.tick(), 0);
//! ```
//!
//! # Example: round-trip a bomb phase
//! Bomb phases are stable strings at public API boundaries and can be restored
//! with [`crate::entities::BombPhase::from_name`].
//!
//! ```rust
//! use qf_math::Vec3;
//! use qf_sim::entities::{BombObjectiveState, BombPhase};
//!
//! let mut bomb = BombObjectiveState::default();
//! bomb.phase = BombPhase::Armed;
//! bomb.origin = Vec3::new(64.0, 32.0, -16.0);
//!
//! assert_eq!(bomb.phase.as_str(), "armed");
//! assert_eq!(BombPhase::from_name("armed"), Some(BombPhase::Armed));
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
