//! Combat state, definitions, and stateless firing rules.
//!
//! This module owns the data and kernels used to represent weapons, damage,
//! player inventories, world pickups, and weapon events.  Its tables and
//! state machines do not read the wall clock or an audio device; a caller
//! supplies fixed-step durations in milliseconds and owns how those results are
//! applied to entities or gametype scripts.
//!
//! Spatial values are [`qf_math::Vec3`] coordinates and game-unit distances,
//! following the movement and BSP modules.  Times in this module are either
//! milliseconds (`*_ms`) or, for a few local sound/weapon adapters, simulation
//! seconds; they are not elapsed real time.  Deterministic firing helpers also
//! accept an explicit RNG stream where needed.
//!
//! # Runnable example
//!
//! ```
//! use qf_sim::combat::{apply_damage_amount, Inventory, WeaponId};
//!
//! let mut inventory = Inventory::default();
//! inventory.give_weapon(WeaponId::Gunblade, 0);
//! inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
//! assert!(inventory.can_fire());
//!
//! let outcome = apply_damage_amount(true, 100.0, 100.0, 30.0);
//! assert!((outcome.health - 89.8).abs() < 1e-5);
//! assert!((outcome.armor - 80.2).abs() < 1e-5);
//! assert!(outcome.alive);
//! assert!(!outcome.died);
//! ```

pub mod firing;
pub mod inventory;
pub mod items;
pub mod pickups;
pub mod player;
pub mod weapons;

pub use firing::{CombatTarget, LASERGUN_TRACE_EXTENT, PlayerInput, Projectile, WeaponEvent};
pub use inventory::{Inventory, WeaponState};
pub use items::{ItemDef, ItemId, ItemKind};
pub use pickups::{Pickup, PickupEvent, Pickups};
pub use player::{DamageCause, DamageOutcome, DamageRequest, Player, Team, apply_damage_amount};
pub use weapons::{WeaponDef, WeaponId};
