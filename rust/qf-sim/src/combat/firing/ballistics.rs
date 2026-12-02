//! Stateless weapon-selection and projectile-motion kernels.
//!
//! The functions mutate only the inventory/input or projectile argument passed
//! by the caller.  They do not schedule events or maintain a global projectile
//! list.  Frame/projectile durations are milliseconds, and a caller supplies
//! target snapshots plus the Pmove world abstraction for collision queries.

use qf_math::Vec3;

use super::sweep_targets;
use super::types::{
    CombatTarget, GRENADE_GRAVITY, GRENADE_RESTITUTION, MAX_PROJECTILE_AGE_MS, PlayerInput,
    Projectile, TargetBounds,
};
use crate::combat::inventory::{Inventory, WeaponState};
use crate::combat::weapons::WeaponId;
use crate::movement::pmove::PmoveWorld;

/// Advances an inventory by one fixed step and consumes the caller's explicit
/// selection/cycle/fire input.
///
/// Selection and cycle requests are processed even when `input.fire` is false.
/// Direct selection is consumed once; a cycle step is consumed once via
/// [`std::mem::take`].  If the held weapon is empty while fire is held, the
/// function asks the inventory to select its best available weapon and does not
/// start a shot.  A successful shot consumes exactly one weapon ammo cost and
/// starts that weapon's refire state.
///
/// Returns the weapon that fired in this call, or `None` for no shot.
pub fn advance_shooter_weapon(
    inventory: &mut Inventory,
    input: &mut PlayerInput,
    dt_ms: u32,
) -> Option<WeaponId> {
    inventory.tick(dt_ms);
    if let Some(weapon) = input.select.take() {
        inventory.request_select(weapon);
    }
    let cycle = std::mem::take(&mut input.cycle);
    if cycle != 0
        && let Some(weapon) = inventory.cycle(cycle)
    {
        inventory.request_select(weapon);
    }
    if !input.fire {
        return None;
    }
    let weapon = inventory.selected()?;
    if inventory.state() == WeaponState::Ready && !inventory.has_ammo(weapon) {
        inventory.select_best();
        return None;
    }
    if !inventory.can_fire() {
        return None;
    }
    inventory.spend_shot(weapon);
    inventory.begin_refire();
    Some(weapon)
}

/// Result of advancing one projectile for one fixed simulation step.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum ProjectileStepOutcome {
    /// The projectile remains in flight.
    Alive,
    /// The projectile detonated and should generate impact/splash events.
    Detonate {
        /// Detonation or terminal lifetime point in world/game units.
        point: Vec3,
        /// Surface normal for a direct hit, or `Vec3::Z` for a lifetime detonation.
        normal: Vec3,
        /// Normalized direction of the projectile velocity at detonation.
        direction: Vec3,
        /// Direct player target hit, or `None` for world/lifetime/no direct hit.
        victim: Option<CombatTarget>,
    },
}

/// Advances one projectile by `dt_ms` and performs a swept target/world query.
///
/// Grenades add gravity to vertical velocity with [`GRENADE_GRAVITY`] and
/// bounce from solid world hits using [`GRENADE_RESTITUTION`].  Their wall
/// bounce moves the origin 0.5 game units along the surface normal.  Every
/// non-grenade direct target or solid world collision detonates immediately.
/// Direct target hits ignore the owner because [`sweep_targets`] is called with
/// the projectile owner's player target.
///
/// Projectile age and lifetime are measured in milliseconds.  An effective
/// lifetime uses the weapon timeout, while a zero timeout uses
/// [`MAX_PROJECTILE_AGE_MS`]; the implementation caps both at
/// [`MAX_PROJECTILE_AGE_MS`].
pub fn step_projectile(
    projectile: &mut Projectile,
    targets: &[TargetBounds],
    world: &dyn PmoveWorld,
    dt_ms: u32,
) -> ProjectileStepOutcome {
    let dt = dt_ms as f32 / 1000.0;
    let def = projectile.weapon.def();
    let grenade = projectile.weapon == WeaponId::GrenadeLauncher;
    projectile.age_ms += dt_ms;
    if grenade {
        projectile.velocity[2] -= GRENADE_GRAVITY * dt;
    }
    let end = projectile.origin + projectile.velocity * dt;
    let hit = sweep_targets(
        targets,
        world,
        CombatTarget::Player(projectile.owner),
        projectile.origin,
        end,
    );
    let direction = projectile.velocity.normalized_or(Vec3::Z);
    if hit.fraction < 1.0 {
        if hit.victim.is_none() && grenade {
            let normal = hit.normal;
            let along = projectile.velocity.dot(normal);
            projectile.velocity -= normal * ((1.0 + GRENADE_RESTITUTION) * along);
            projectile.origin = hit.point + normal * 0.5;
        } else {
            return ProjectileStepOutcome::Detonate {
                point: hit.point,
                normal: hit.normal,
                direction,
                victim: hit.victim,
            };
        }
    } else {
        projectile.origin = end;
    }
    let lifetime = if def.timeout > 0 {
        def.timeout
    } else {
        MAX_PROJECTILE_AGE_MS
    };
    if projectile.age_ms >= lifetime.min(MAX_PROJECTILE_AGE_MS) {
        ProjectileStepOutcome::Detonate {
            point: projectile.origin,
            normal: Vec3::Z,
            direction,
            victim: None,
        }
    } else {
        ProjectileStepOutcome::Alive
    }
}
