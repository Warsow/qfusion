//! Stateless inventory and projectile-motion steps.

use qf_math::Vec3;

use super::sweep_targets;
use super::types::{
    CombatTarget, GRENADE_GRAVITY, GRENADE_RESTITUTION, MAX_PROJECTILE_AGE_MS, PlayerInput,
    Projectile, TargetBounds,
};
use crate::combat::inventory::{Inventory, WeaponState};
use crate::combat::weapons::WeaponId;
use crate::movement::pmove::PmoveWorld;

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

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum ProjectileStepOutcome {
    Alive,
    Detonate {
        point: Vec3,
        normal: Vec3,
        direction: Vec3,
        victim: Option<CombatTarget>,
    },
}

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
