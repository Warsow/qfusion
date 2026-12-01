//! Stateless splash and knockback kernels.

use qf_math::{Bounds, Vec3};

use super::types::CombatTarget;
use super::types::{KNOCKBACK_PUSH, MAX_KNOCKBACK};
use crate::combat::weapons::WeaponId;
use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SplashEffect {
    pub damage: f32,
    pub knockback: f32,
    pub push_direction: Vec3,
}

pub fn knockback_delta(current_impulse: Vec3, direction: Vec3, knockback: f32) -> Vec3 {
    let knockback = knockback.min(MAX_KNOCKBACK);
    if knockback > 0.0 {
        current_impulse + direction * (knockback * KNOCKBACK_PUSH)
    } else {
        current_impulse
    }
}

#[allow(clippy::too_many_arguments)]
pub fn eval_splash_target(
    bounds: Bounds,
    world: &dyn PmoveWorld,
    weapon: WeaponId,
    owner: usize,
    center: Vec3,
    target: CombatTarget,
    skip: Option<CombatTarget>,
) -> Option<SplashEffect> {
    if skip == Some(target) {
        return None;
    }
    let def = weapon.def();
    if def.splash_radius <= 0.0 {
        return None;
    }
    let nearest = Vec3::from_fn(|axis| center[axis].clamp(bounds.mins[axis], bounds.maxs[axis]));
    let distance = (nearest - center).length();
    if distance >= def.splash_radius {
        return None;
    }
    if world
        .trace(
            center,
            Vec3::ZERO,
            Vec3::ZERO,
            bounds.center(),
            CONTENTS_SOLID,
        )
        .fraction
        < 1.0
    {
        return None;
    }
    let fraction = 1.0 - distance / def.splash_radius;
    let mut damage = (def.damage * fraction).max(def.splash_min_damage);
    let knockback = (def.knockback * fraction).max(def.splash_min_knockback);
    if target == CombatTarget::Player(owner) {
        damage *= def.self_damage_ratio;
    }
    Some(SplashEffect {
        damage,
        knockback,
        push_direction: (bounds.center() - center).normalized_or(Vec3::Z),
    })
}

pub fn eval_radius_damage_player(
    origin: Vec3,
    player_origin: Vec3,
    radius: f64,
    damage: f64,
    falloff: bool,
    world: &dyn PmoveWorld,
) -> Option<f64> {
    if !radius.is_finite() || radius <= 0.0 || !damage.is_finite() || damage <= 0.0 {
        return None;
    }
    if world
        .trace(
            origin,
            Vec3::ZERO,
            Vec3::ZERO,
            player_origin,
            CONTENTS_SOLID,
        )
        .fraction
        < 1.0
    {
        return None;
    }
    let distance = f64::from((player_origin - origin).length());
    if distance >= radius {
        return None;
    }
    let amount = if falloff {
        damage * (1.0 - distance / radius)
    } else {
        damage
    };
    (amount > 0.0).then_some(amount)
}
