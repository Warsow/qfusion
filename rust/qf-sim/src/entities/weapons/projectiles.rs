use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::combat::firing::{
    CombatTarget, Hit, ProjectileStepOutcome, TargetBounds, WeaponEvent, eval_splash_target,
    knockback_delta, step_projectile,
};
use crate::combat::weapons::WeaponId;
use crate::movement::player::TICK_DURATION;

use super::super::components::{Knockback, Level, Outbox, Slot};
use super::super::movers::MoverPoseCache;
use super::super::players::Walker;
use super::super::replication::{NetDespawnLog, NetDirty, NetEntity, NetKey, NetScope};
use super::super::schedule::Borrowed;
use super::fire::{collision_world, fill_target_bounds, target_active, target_of};
use super::{
    ActiveShotCount, HasPendingKnockback, PendingShots, Shot, ShotAssets, ShotQuery, TargetQuery,
};

#[allow(clippy::too_many_arguments)]
pub(super) fn apply_instant_hit(
    targets: &mut TargetQuery<'_, '_>,
    target_order: &[(u8, Entity)],
    owner: usize,
    weapon: WeaponId,
    direction: Vec3,
    hit: &Hit,
    pending_knockback: &mut HasPendingKnockback,
    events: &mut Vec<WeaponEvent>,
) {
    let def = weapon.def();
    match hit.victim {
        Some(target @ CombatTarget::Player(victim)) => {
            if !target_active(target_order, targets, target) {
                return;
            }
            let Some(entity) = target_of(target_order, target) else {
                return;
            };
            if def.knockback > 0.0
                && let Ok((_, _, _, _, _, _, knockback)) = targets.get_mut(entity)
                && let Some(mut knockback) = knockback
            {
                knockback.0 = knockback_delta(knockback.0, direction, def.knockback);
                pending_knockback.0 = true;
            }
            events.push(WeaponEvent::Damage {
                victim,
                attacker: owner,
                weapon,
                amount: def.damage,
            });
            events.push(WeaponEvent::Impact {
                weapon,
                origin: hit.point,
                normal: hit.normal,
                victim: Some(victim),
            });
        }
        None => events.push(WeaponEvent::Impact {
            weapon,
            origin: hit.point,
            normal: hit.normal,
            victim: None,
        }),
    }
}

#[allow(clippy::too_many_arguments)]
pub(super) fn splash_on_targets(
    targets: &mut TargetQuery<'_, '_>,
    target_order: &[(u8, Entity)],
    world: &dyn crate::movement::pmove::PmoveWorld,
    weapon: WeaponId,
    owner: usize,
    center: Vec3,
    skip: Option<CombatTarget>,
    pending_knockback: &mut HasPendingKnockback,
    events: &mut Vec<WeaponEvent>,
) {
    if weapon.def().splash_radius <= 0.0 {
        return;
    }
    for &(slot, entity) in target_order {
        let target = CombatTarget::Player(usize::from(slot));
        let bounds = {
            let Ok((_, hitbox, _, health, alive, damageable, _)) = targets.get_mut(entity) else {
                continue;
            };
            if !alive.0 || !damageable.0 || health.0 <= 0.0 {
                continue;
            }
            qf_math::Bounds::at(hitbox.origin, hitbox.mins, hitbox.maxs)
        };
        let Some(effect) = eval_splash_target(bounds, world, weapon, owner, center, target, skip)
        else {
            continue;
        };
        let CombatTarget::Player(victim) = target;
        if effect.knockback > 0.0
            && let Ok((_, _, _, _, _, _, Some(mut knockback))) = targets.get_mut(entity)
        {
            knockback.0 = knockback_delta(knockback.0, effect.push_direction, effect.knockback);
            pending_knockback.0 = true;
        }
        if effect.damage > 0.0 {
            events.push(WeaponEvent::Damage {
                victim,
                attacker: owner,
                weapon,
                amount: effect.damage,
            });
        }
    }
}

#[allow(clippy::too_many_arguments)]
pub(super) fn detonate_on_targets(
    targets: &mut TargetQuery<'_, '_>,
    target_order: &[(u8, Entity)],
    world: &dyn crate::movement::pmove::PmoveWorld,
    weapon: WeaponId,
    owner: usize,
    point: Vec3,
    normal: Vec3,
    direction: Vec3,
    victim: Option<CombatTarget>,
    pending_knockback: &mut HasPendingKnockback,
    events: &mut Vec<WeaponEvent>,
) {
    let hit = Hit {
        fraction: 1.0,
        point,
        normal,
        victim,
    };
    apply_instant_hit(
        targets,
        target_order,
        owner,
        weapon,
        direction,
        &hit,
        pending_knockback,
        events,
    );
    splash_on_targets(
        targets,
        target_order,
        world,
        weapon,
        owner,
        point + normal,
        victim,
        pending_knockback,
        events,
    );
}

#[allow(clippy::too_many_arguments)]
pub(in crate::entities) fn step_projectiles(
    borrowed: Res<Borrowed>,
    movers: Res<MoverPoseCache>,
    mut pending_shots: ResMut<PendingShots>,
    mut active_shots: ResMut<ActiveShotCount>,
    mut pending_knockback: ResMut<HasPendingKnockback>,
    mut outbox: ResMut<Outbox>,
    mut shot_order: Local<Vec<(u32, Entity)>>,
    mut target_order: Local<Vec<(u8, Entity)>>,
    mut active: Local<Vec<TargetBounds>>,
    mut commands: Commands,
    mut despawns: ResMut<NetDespawnLog>,
    level: Res<Level>,
    mut shots: ShotQuery,
    mut targets: TargetQuery,
) {
    if shots.is_empty() && pending_shots.0.is_empty() {
        return;
    }
    profiling::scope!("qf-sim::schedule::projectiles");
    target_order.clear();
    target_order.extend(targets.iter().filter_map(
        |(entity, _, slot, health, alive, damageable, _)| {
            if !alive.0 || !damageable.0 || health.0 <= 0.0 {
                return None;
            }
            Some((slot.0, entity))
        },
    ));
    target_order.sort_unstable_by_key(|&(slot, _)| slot);
    shot_order.clear();
    shot_order.extend(shots.iter().map(|(entity, shot)| (shot.0.id, entity)));
    shot_order.sort_unstable_by_key(|&(id, _)| id);
    let mut despawned = 0;
    let mut spawned = 0;
    let spatial = collision_world(&borrowed, &movers);
    let dt_ms = TICK_DURATION.as_millis() as u32;
    for &(_, entity) in shot_order.iter() {
        let outcome = {
            let Ok((_, mut shot)) = shots.get_mut(entity) else {
                continue;
            };
            fill_target_bounds(&mut active, &target_order, &mut targets);
            step_projectile(&mut shot.0, &active, &spatial, dt_ms)
        };
        if let ProjectileStepOutcome::Detonate {
            point,
            normal,
            direction,
            victim,
        } = outcome
        {
            let Ok((_, shot)) = shots.get(entity) else {
                continue;
            };
            detonate_on_targets(
                &mut targets,
                &target_order,
                &spatial,
                shot.0.weapon,
                shot.0.owner,
                point,
                normal,
                direction,
                victim,
                &mut pending_knockback,
                &mut outbox.weapons,
            );
            despawns
                .0
                .push((level.tick as u32, NetKey::Projectile(shot.0.id)));
            commands.entity(entity).despawn();
            despawned += 1;
        }
    }
    pending_shots
        .0
        .sort_unstable_by_key(|projectile| projectile.id);
    for mut projectile in pending_shots.0.drain(..) {
        fill_target_bounds(&mut active, &target_order, &mut targets);
        let outcome = step_projectile(&mut projectile, &active, &spatial, dt_ms);
        match outcome {
            ProjectileStepOutcome::Alive => {
                let assets = ShotAssets::for_weapon(projectile.weapon)
                    .expect("projectile weapon has no asset metadata");
                let id = projectile.id;
                commands.spawn((
                    Shot(projectile),
                    assets,
                    NetEntity {
                        key: NetKey::Projectile(id),
                        scope: NetScope::Global,
                    },
                    NetDirty::default(),
                ));
                spawned += 1;
            }
            ProjectileStepOutcome::Detonate {
                point,
                normal,
                direction,
                victim,
            } => detonate_on_targets(
                &mut targets,
                &target_order,
                &spatial,
                projectile.weapon,
                projectile.owner,
                point,
                normal,
                direction,
                victim,
                &mut pending_knockback,
                &mut outbox.weapons,
            ),
        }
    }
    active_shots.0 = shot_order.len() - despawned + spawned;
}

pub(in crate::entities) fn apply_knockback(
    mut pending_knockback: ResMut<HasPendingKnockback>,
    mut players: Query<(&mut Walker, &mut Knockback), With<Slot>>,
) {
    pending_knockback.0 = false;
    if !players
        .iter()
        .any(|(_, knockback)| knockback.0 != Vec3::ZERO)
    {
        return;
    }
    profiling::scope!("qf-sim::schedule::knockback");
    for (mut walker, mut knockback) in &mut players {
        if knockback.0 != Vec3::ZERO {
            walker.0.state.velocity += knockback.0;
            knockback.0 = Vec3::ZERO;
        }
    }
}
