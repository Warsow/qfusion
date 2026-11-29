//! Offline gametype hosting: a map-agnostic engine side plus Rhai-owned rules.

pub mod combat;
pub mod firing;
pub mod host;
pub mod inventory;
pub mod items;
pub mod pickups;
pub mod replay;
pub mod rng;
pub mod roster;
pub mod weapons;

pub use combat::{DamageCause, DamageOutcome, DamageRequest, Player, Team, apply_damage_amount};
pub use firing::{Combatant, PlayerInput, Projectile, WeaponEvent, Weapons};
pub use host::{GameError, GameEvent, GameHost, GameWorld, OwnedBspWorld, TICK_MS, Value};
pub use inventory::{Inventory, WeaponState};
pub use items::{ItemDef, ItemId, ItemKind};
pub use pickups::{Pickup, PickupEvent, Pickups};
pub use rng::Rng;
pub use weapons::{WeaponDef, WeaponId};

/// Built-in Bomb and Defuse gametype (port of the legacy `bomb` AngelScript gametype).
pub const BOMB_SCRIPT: &str = include_str!("../../scripts/gametypes/bomb.rhai");
