//! Stateless weapon-firing data and combat identities.

use qf_math::{Bounds, Vec3};

use crate::combat::weapons::WeaponId;
use crate::movement::pmove::{PLAYER_STAND_MAXS, PLAYER_STAND_MINS};

pub const PLAYER_MINS: Vec3 = PLAYER_STAND_MINS;
pub const PLAYER_MAXS: Vec3 = PLAYER_STAND_MAXS;
pub const KNOCKBACK_PUSH: f32 = 1000.0 / 200.0;
pub const MAX_KNOCKBACK: f32 = 200.0;
pub const GRENADE_GRAVITY: f32 = 800.0;
pub const GRENADE_RESTITUTION: f32 = 0.5;
pub const LASERGUN_TRACE_EXTENT: f32 = 0.5;
pub const PROJECTILE_PRESTEP: f32 = 72.0;
pub const MAX_PROJECTILE_AGE_MS: u32 = 10_000;
pub const RNG_PURPOSE_FIRE: u32 = 0x1000;

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct PlayerInput {
    pub fire: bool,
    pub select: Option<WeaponId>,
    pub cycle: i32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CombatTarget {
    Player(usize),
    Enemy(u32),
}

impl CombatTarget {
    pub fn player(slot: usize) -> Self {
        Self::Player(slot)
    }

    pub fn enemy(id: u32) -> Self {
        Self::Enemy(id)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum WeaponEvent {
    Fired {
        player: usize,
        weapon: WeaponId,
        origin: Vec3,
        direction: Vec3,
    },
    Tracer {
        player: usize,
        weapon: WeaponId,
        from: Vec3,
        to: Vec3,
    },
    Projectile {
        id: u32,
        weapon: WeaponId,
        origin: Vec3,
        velocity: Vec3,
    },
    Impact {
        weapon: WeaponId,
        origin: Vec3,
        normal: Vec3,
        victim: Option<usize>,
    },
    EnemyImpact {
        weapon: WeaponId,
        origin: Vec3,
        normal: Vec3,
        victim: u32,
    },
    Damage {
        victim: usize,
        attacker: usize,
        weapon: WeaponId,
        amount: f32,
    },
    EnemyDamage {
        victim: u32,
        attacker: usize,
        weapon: WeaponId,
        amount: f32,
    },
}

impl WeaponEvent {
    pub fn victim(&self) -> Option<CombatTarget> {
        match self {
            Self::Impact {
                victim: Some(slot), ..
            } => Some(CombatTarget::Player(*slot)),
            Self::EnemyImpact { victim, .. } => Some(CombatTarget::Enemy(*victim)),
            Self::Damage { victim, .. } => Some(CombatTarget::Player(*victim)),
            Self::EnemyDamage { victim, .. } => Some(CombatTarget::Enemy(*victim)),
            Self::Impact { victim: None, .. } => None,
            _ => None,
        }
    }

    pub fn attacker(&self) -> Option<usize> {
        match self {
            Self::Damage { attacker, .. } | Self::EnemyDamage { attacker, .. } => Some(*attacker),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Projectile {
    pub id: u32,
    pub owner: usize,
    pub weapon: WeaponId,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub age_ms: u32,
}

#[derive(Clone, Copy, Debug)]
pub struct TargetBounds {
    pub target: CombatTarget,
    pub bounds: Bounds,
}

pub type TargetSnapshot = TargetBounds;
