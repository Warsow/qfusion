use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::combat::firing::{
    CombatTarget, GRENADE_RESTITUTION, LASERGUN_TRACE_EXTENT, PROJECTILE_PRESTEP, RNG_PURPOSE_FIRE,
    TargetBounds, WeaponEvent, advance_shooter_weapon, is_continuous_beam, muzzle, ray_basis,
    spread_offsets, sweep_penetrating_targets, sweep_targets,
};
use crate::combat::inventory::{Inventory, WeaponState};
use crate::movement::player::TICK_DURATION;
use crate::rng::Rng;

use super::super::components::{Level, Outbox, SimRng};
use super::super::movers::{MoverPoseCache, MoverWorld};
use super::super::players::{Noclip, SlotIndex, Walker};
use super::super::replication::{FiringLaser, LastFiredWeapon};
use super::super::schedule::Borrowed;
use super::super::weapons::{HasPendingKnockback, PendingShots, ShotIds, TargetQuery, WeaponCmd};
use super::projectiles::detonate_on_targets;

fn collect_target_order(target_order: &mut Vec<(u8, Entity)>, targets: &mut TargetQuery<'_, '_>) {
    target_order.clear();
    target_order.extend(
        targets
            .iter_mut()
            .filter(|(_, _, _, health, alive, damageable, _)| {
                alive.0 && damageable.0 && health.0 > 0.0
            })
            .map(|(entity, _, slot, _, _, _, _)| (slot.0, entity)),
    );
    target_order.sort_unstable_by_key(|&(slot, _)| slot);
}

pub(super) fn target_of(target_order: &[(u8, Entity)], target: CombatTarget) -> Option<Entity> {
    let CombatTarget::Player(slot) = target;
    let slot = u8::try_from(slot).ok()?;
    target_order
        .iter()
        .find_map(|&(indexed, entity)| (indexed == slot).then_some(entity))
}

pub(super) fn fill_target_bounds(
    bounds: &mut Vec<TargetBounds>,
    target_order: &[(u8, Entity)],
    targets: &mut TargetQuery<'_, '_>,
) {
    bounds.clear();
    for &(slot, entity) in target_order {
        let Ok((_, hitbox, _, health, alive, damageable, _)) = targets.get_mut(entity) else {
            continue;
        };
        if !alive.0 || !damageable.0 || health.0 <= 0.0 {
            continue;
        }
        bounds.push(TargetBounds {
            target: CombatTarget::Player(usize::from(slot)),
            bounds: qf_math::Bounds::at(hitbox.origin, hitbox.mins, hitbox.maxs),
        });
    }
}

pub(super) fn target_active(
    target_order: &[(u8, Entity)],
    targets: &mut TargetQuery<'_, '_>,
    target: CombatTarget,
) -> bool {
    let Some(entity) = target_of(target_order, target) else {
        return false;
    };
    targets
        .get(entity)
        .is_ok_and(|(_, _, _, health, alive, damageable, _)| {
            alive.0 && damageable.0 && health.0 > 0.0
        })
}

fn shooter_alive(targets: &TargetQuery<'_, '_>, entity: Entity) -> bool {
    targets
        .get(entity)
        .is_ok_and(|(_, _, _, health, alive, _, _)| alive.0 && health.0 > 0.0)
}

fn laser_is_eligible(command: &WeaponCmd, inventory: &Inventory, noclip: bool) -> bool {
    let laser = crate::combat::WeaponId::Lasergun;
    !noclip
        && command.0.fire
        && inventory.selected() == Some(laser)
        && inventory.pending().is_none()
        && matches!(inventory.state(), WeaponState::Ready | WeaponState::Firing)
        && inventory.has_ammo(laser)
}

fn update_laser_state(
    firing_laser: &mut FiringLaser,
    command: &WeaponCmd,
    inventory: &Inventory,
    noclip: bool,
) {
    let firing = laser_is_eligible(command, inventory, noclip);
    if firing_laser.0 != firing {
        firing_laser.0 = firing;
    }
}

pub(super) fn collision_world<'a>(
    borrowed: &'a Borrowed,
    movers: &'a MoverPoseCache,
) -> MoverWorld<'a> {
    MoverWorld::new(borrowed.world(), borrowed.models(), &movers.poses)
}
#[allow(clippy::too_many_arguments)]
fn fire_weapon(
    owner: usize,
    weapon: crate::combat::WeaponId,
    start: Vec3,
    forward: Vec3,
    targets: &mut TargetQuery<'_, '_>,
    target_order: &[(u8, Entity)],
    active: &mut Vec<TargetBounds>,
    world: &dyn crate::movement::pmove::PmoveWorld,
    rng: &mut Rng,
    shot_ids: &mut ShotIds,
    pending_shots: &mut PendingShots,
    pending_knockback: &mut HasPendingKnockback,
    events: &mut Vec<WeaponEvent>,
) {
    let def = weapon.def();
    events.push(WeaponEvent::Fired {
        player: owner,
        weapon,
        origin: start,
        direction: forward,
    });
    if def.is_projectile() {
        let spawn_end = start + forward * PROJECTILE_PRESTEP;
        fill_target_bounds(active, target_order, targets);
        let spawn_hit = sweep_targets(active, world, CombatTarget::Player(owner), start, spawn_end);
        let mut origin = spawn_hit.point;
        let mut velocity = forward * def.speed;
        if spawn_hit.fraction < 1.0 {
            if weapon == crate::combat::WeaponId::GrenadeLauncher && spawn_hit.victim.is_none() {
                let along = velocity.dot(spawn_hit.normal);
                velocity -= spawn_hit.normal * ((1.0 + GRENADE_RESTITUTION) * along);
                origin += spawn_hit.normal * 0.5;
            } else {
                detonate_on_targets(
                    targets,
                    target_order,
                    world,
                    weapon,
                    owner,
                    spawn_hit.point,
                    spawn_hit.normal,
                    forward,
                    spawn_hit.victim,
                    pending_knockback,
                    events,
                );
                return;
            }
        }
        let id = shot_ids.0;
        shot_ids.0 += 1;
        pending_shots.0.push(crate::combat::firing::Projectile {
            id,
            owner,
            weapon,
            origin,
            velocity,
            age_ms: 0,
        });
        events.push(WeaponEvent::Projectile {
            id,
            weapon,
            origin,
            velocity,
        });
        return;
    }

    let (right, up) = ray_basis(forward);
    let riot_phase = (weapon == crate::combat::WeaponId::Riotgun).then(|| rng.below(256) as f32);
    for pellet in 0..def.projectiles_per_shot.max(1) {
        let (r, u) = spread_offsets(weapon, pellet, riot_phase, rng);
        let end = start + forward * def.ray_range + right * r + up * u;
        let direction = (end - start).normalized_or(Vec3::Z);
        fill_target_bounds(active, target_order, targets);
        let (terminal, hits) = if is_continuous_beam(weapon) {
            let target_pad = if weapon == crate::combat::WeaponId::Lasergun {
                LASERGUN_TRACE_EXTENT
            } else {
                0.0
            };
            sweep_penetrating_targets(
                active,
                world,
                CombatTarget::Player(owner),
                start,
                end,
                target_pad,
            )
        } else {
            let hit = sweep_targets(active, world, CombatTarget::Player(owner), start, end);
            let hits = hit.victim.map(|_| vec![hit]).unwrap_or_default();
            (hit, hits)
        };
        events.push(WeaponEvent::Tracer {
            player: owner,
            weapon,
            from: start,
            to: terminal.point,
        });
        for hit in &hits {
            super::projectiles::apply_instant_hit(
                targets,
                target_order,
                owner,
                weapon,
                direction,
                hit,
                pending_knockback,
                events,
            );
        }
        if terminal.fraction < 1.0 && terminal.victim.is_none() {
            super::projectiles::apply_instant_hit(
                targets,
                target_order,
                owner,
                weapon,
                direction,
                &terminal,
                pending_knockback,
                events,
            );
        }
    }
}

#[allow(clippy::too_many_arguments)]
pub(in crate::entities) fn step_weapon_state_and_fire(
    level: Res<Level>,
    sim_rng: Res<SimRng>,
    borrowed: Res<Borrowed>,
    movers: Res<MoverPoseCache>,
    slot_index: Res<SlotIndex>,
    mut shot_ids: ResMut<ShotIds>,
    mut pending_shots: ResMut<PendingShots>,
    mut pending_knockback: ResMut<HasPendingKnockback>,
    mut outbox: ResMut<Outbox>,
    mut shooter_order: Local<Vec<(u8, Entity)>>,
    mut target_order: Local<Vec<(u8, Entity)>>,
    mut active: Local<Vec<TargetBounds>>,
    mut shooters: Query<(
        Entity,
        &Walker,
        &mut Inventory,
        &mut WeaponCmd,
        &Noclip,
        &mut FiringLaser,
        &mut LastFiredWeapon,
    )>,
    mut targets: TargetQuery,
) {
    profiling::scope!("qf-sim::schedule::weapons");
    shooter_order.clear();
    shooter_order.extend(
        slot_index
            .0
            .iter()
            .copied()
            .enumerate()
            .filter_map(|(slot, entity)| entity.map(|entity| (slot as u8, entity))),
    );
    let mut target_order_ready = false;
    let dt_ms = TICK_DURATION.as_millis() as u32;
    for &(slot, entity) in shooter_order.iter() {
        let Ok((_, walker, mut inventory, mut command, noclip, mut firing_laser, mut last_fired)) =
            shooters.get_mut(entity)
        else {
            continue;
        };
        let inventory_before = inventory.clone();
        if !shooter_alive(&targets, entity) {
            command.0.select = None;
            command.0.cycle = 0;
            if firing_laser.0 {
                firing_laser.0 = false;
            }
            continue;
        }
        let Some(weapon) = advance_shooter_weapon(&mut inventory, &mut command.0, dt_ms) else {
            if *inventory == inventory_before {
                let _ = inventory.bypass_change_detection();
            }
            update_laser_state(&mut firing_laser, &command, &inventory, noclip.0);
            continue;
        };
        if !target_order_ready {
            collect_target_order(&mut target_order, &mut targets);
            target_order_ready = true;
        }
        let spatial = collision_world(&borrowed, &movers);
        let angles = walker.0.view_angles.to_entity();
        let forward = qf_math::Angles::new(angles.pitch, angles.yaw, 0.0)
            .to_vectors()
            .forward;
        let start = muzzle(walker.0.state.origin, walker.0.state.view_height);
        let mut rng = Rng::substream(sim_rng.seed, level.tick, RNG_PURPOSE_FIRE + u32::from(slot));
        fire_weapon(
            usize::from(slot),
            weapon,
            start,
            forward,
            &mut targets,
            &target_order,
            &mut active,
            &spatial,
            &mut rng,
            &mut shot_ids,
            &mut pending_shots,
            &mut pending_knockback,
            &mut outbox.weapons,
        );
        if last_fired.0 != Some(weapon) {
            last_fired.0 = Some(weapon);
        }
        update_laser_state(&mut firing_laser, &command, &inventory, noclip.0);
        if *inventory == inventory_before {
            let _ = inventory.bypass_change_detection();
        }
    }
}
