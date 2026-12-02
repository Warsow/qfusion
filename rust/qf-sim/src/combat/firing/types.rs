//! Shared data types for stateless weapon-firing kernels.
//!
//! Distances and origins use [`qf_math::Vec3`] game units.  Weapon timers and
//! projectile ages use milliseconds, while projectile motion receives
//! millisecond steps and converts them to seconds internally.  These types
//! contain no wall-clock or random source; deterministic firing code receives
//! an explicit [`crate::rng::Rng`] where random offsets are needed.

use qf_math::{Bounds, Vec3};

use crate::combat::weapons::WeaponId;
use crate::movement::pmove::{PLAYER_STAND_MAXS, PLAYER_STAND_MINS};

/// Standing player minimum bounds used by combat sweeps.
pub const PLAYER_MINS: Vec3 = PLAYER_STAND_MINS;
/// Standing player maximum bounds used by combat sweeps.
pub const PLAYER_MAXS: Vec3 = PLAYER_STAND_MAXS;
/// Legacy conversion factor used by knockback impulses.
pub const KNOCKBACK_PUSH: f32 = 1000.0 / 200.0;
/// Maximum knockback impulse applied per individual hit.
pub const MAX_KNOCKBACK: f32 = 200.0;
/// Gravity acceleration applied to grenade projectiles, in game units/s^2.
pub const GRENADE_GRAVITY: f32 = 800.0;
/// Grenade wall-bounce restitution coefficient.
pub const GRENADE_RESTITUTION: f32 = 0.5;
/// Lasergun world and target trace half-extent in game units.
pub const LASERGUN_TRACE_EXTENT: f32 = 0.5;
/// Projectile spawn distance ahead of the firing origin, in game units.
pub const PROJECTILE_PRESTEP: f32 = 72.0;
/// Fallback and absolute projectile-age cap in milliseconds.
pub const MAX_PROJECTILE_AGE_MS: u32 = 10_000;
/// RNG substream purpose value used for fire/spread draws.
pub const RNG_PURPOSE_FIRE: u32 = 0x1000;

/// One fixed simulation step's explicit firing input.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct PlayerInput {
    /// Whether the player is holding the fire control.
    pub fire: bool,
    /// Requested direct weapon selection, consumed once by `advance_shooter_weapon`.
    pub select: Option<WeaponId>,
    /// Requested weapon-cycle step, consumed once by `advance_shooter_weapon`;
    /// positive values cycle toward later IDs and negative values toward earlier IDs.
    pub cycle: i32,
}

/// A combat entity that can receive a trace or splash target.
///
/// The current implementation identifies player targets by slot; world
/// geometry is represented by the separate Pmove/world trace result.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CombatTarget {
    /// A player entity/slot with the given zero-based entity-slot index.
    Player(
        /// Zero-based entity-slot index.
        usize,
    ),
}

impl CombatTarget {
    /// Creates a player combat target.
    pub fn player(slot: usize) -> Self {
        Self::Player(slot)
    }
}

/// One stateless weapon event emitted for an entity or adapter to apply.
///
/// The variants report firing, tracing, projectile creation, impacts, and
/// damage; they do not themselves mutate a player or world.
#[derive(Clone, Debug, PartialEq)]
pub enum WeaponEvent {
    /// A weapon began a shot and identified its muzzle origin and direction.
    Fired {
        /// Player-slot index of the shooter.
        player: usize,
        /// Weapon used for the shot.
        weapon: WeaponId,
        /// Muzzle origin in world/game units.
        origin: Vec3,
        /// Shot direction in world/game units.
        direction: Vec3,
    },
    /// A visual tracer or beam segment from one point to another.
    Tracer {
        /// Player-slot index of the shooter.
        player: usize,
        /// Weapon producing the tracer.
        weapon: WeaponId,
        /// Segment start in world/game units.
        from: Vec3,
        /// Segment end in world/game units.
        to: Vec3,
    },
    /// A projectile that was spawned and should be tracked.
    Projectile {
        /// Caller-unique projectile identity used for loop and bounce tracking.
        id: u32,
        /// Projectile weapon type.
        weapon: WeaponId,
        /// Projectile origin in world/game units.
        origin: Vec3,
        /// Projectile velocity in game units per second.
        velocity: Vec3,
    },
    /// An impact at a world or player surface.
    Impact {
        /// Weapon responsible for the impact.
        weapon: WeaponId,
        /// Impact point in world/game units.
        origin: Vec3,
        /// Surface or swept-hit normal.
        normal: Vec3,
        /// Player slot hit directly, if this impact has one.
        victim: Option<usize>,
    },
    /// Positive or negative damage amount applied to a victim by an attacker.
    Damage {
        /// Player slot receiving damage.
        victim: usize,
        /// Player slot that generated the damage.
        attacker: usize,
        /// Weapon used for the damage.
        weapon: WeaponId,
        /// Requested damage amount before caller-side armor handling.
        amount: f32,
    },
}

impl WeaponEvent {
    /// Returns the direct or damage victim represented by this event, if any.
    ///
    /// Firing, tracer, projectile, and world-only impact events do not have a
    /// victim target.  An impact with a player slot and a damage event each
    /// return `CombatTarget::Player(...)`.
    pub fn victim(&self) -> Option<CombatTarget> {
        match self {
            Self::Impact {
                victim: Some(slot), ..
            } => Some(CombatTarget::Player(*slot)),
            Self::Damage { victim, .. } => Some(CombatTarget::Player(*victim)),
            Self::Impact { victim: None, .. } => None,
            _ => None,
        }
    }

    /// Returns the attacker slot for a damage event, or `None` for every other event.
    pub fn attacker(&self) -> Option<usize> {
        match self {
            Self::Damage { attacker, .. } => Some(*attacker),
            _ => None,
        }
    }
}

/// In-flight projectile state advanced by [`crate::combat::firing::step_projectile`].
#[derive(Clone, Debug, PartialEq)]
pub struct Projectile {
    /// Caller-unique projectile identity.
    pub id: u32,
    /// Player slot that fired or owns the projectile.
    pub owner: usize,
    /// Weapon table entry determining speed, lifetime, and splash behavior.
    pub weapon: WeaponId,
    /// Current origin in world/game units.
    pub origin: Vec3,
    /// Current velocity in game units per second.
    pub velocity: Vec3,
    /// Accumulated projectile lifetime in milliseconds.
    pub age_ms: u32,
}

/// Collision bounds and target identity for one possible player in a fire sweep.
#[derive(Clone, Copy, Debug)]
pub struct TargetBounds {
    /// Combat target associated with these bounds.
    pub target: CombatTarget,
    /// World-space standing or caller-provided bounds.
    pub bounds: Bounds,
}

/// Alias for a caller-held target-bounds snapshot of [`TargetBounds`].
pub type TargetSnapshot = TargetBounds;
