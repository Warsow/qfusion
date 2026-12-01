//! Script-free combat state and rules: weapon and item tables, inventories, firing,
//! pickups and the engine-owned player record.

pub mod firing;
pub mod inventory;
pub mod items;
pub mod pickups;
pub mod player;
pub mod weapons;

pub use firing::{
    CombatTarget, Combatant, EnemyCombatant, EnemyTarget, LASERGUN_TRACE_EXTENT, PlayerInput,
    Projectile, WeaponEvent, Weapons,
};
pub use inventory::{Inventory, WeaponState};
pub use items::{ItemDef, ItemId, ItemKind};
pub use pickups::{Pickup, PickupEvent, Pickups};
pub use player::{DamageCause, DamageOutcome, DamageRequest, Player, Team, apply_damage_amount};
pub use weapons::{WeaponDef, WeaponId};
