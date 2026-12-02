//! Stateless splash, radial damage, and knockback kernels.
//!
//! Splash evaluation uses game-unit distances, the Pmove world for line-of-
//! sight, and immutable [`crate::combat::weapons::WeaponDef`] values.  It emits no damage event and
//! mutates no player; callers apply returned damage and knockback.

use qf_math::{Bounds, Vec3};

use super::types::CombatTarget;
use super::types::{KNOCKBACK_PUSH, MAX_KNOCKBACK};
use crate::combat::weapons::WeaponId;
use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};

/// Damage and push direction produced for one splash target.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SplashEffect {
    /// Damage amount after distance falloff and self-damage ratio.
    pub damage: f32,
    /// Knockback magnitude after distance falloff and minimum-clamping.
    pub knockback: f32,
    /// Normalized direction from splash center to target bounds center.
    pub push_direction: Vec3,
}

/// Adds a capped knockback impulse to an existing impulse.
///
/// `knockback` is capped by [`MAX_KNOCKBACK`] before it is converted with
/// [`KNOCKBACK_PUSH`].  A zero or negative knockback leaves `current_impulse`
/// unchanged; a positive value adds `direction * knockback * 1000/200`.
pub fn knockback_delta(current_impulse: Vec3, direction: Vec3, knockback: f32) -> Vec3 {
    let knockback = knockback.min(MAX_KNOCKBACK);
    if knockback > 0.0 {
        current_impulse + direction * (knockback * KNOCKBACK_PUSH)
    } else {
        current_impulse
    }
}

/// Evaluates a weapon splash against one player target snapshot.
///
/// `bounds` are the target's standing or caller-selected collision bounds and
/// `center` is the explosion origin.  `skip` excludes a direct victim,
/// `owner` identifies possible self damage, and `world` verifies
/// center-to-target-center line of sight.  Distance is measured from `center`
/// to the nearest point of `bounds`; at the radius boundary or behind blocking
/// geometry the function returns `None`.
///
/// Damage and knockback use `1 - distance/radius`, then clamp to the weapon
/// minimums.  Owner targets receive the weapon's `self_damage_ratio` on damage.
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

/// Evaluates a simple finite-radius damage amount for one player origin.
///
/// Returns `None` for negative/non-finite radius or damage, a target at or
/// beyond `radius`, or geometry blocking the origin-to-player trace.  With
/// `falloff == true`, damage is `damage * (1 - distance/radius)`; otherwise
/// the full damage value is returned if positive and inside the radius.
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
