//! Weapons as components and a system of the fixed-tick schedule.
//!
//! Player entities own inventory, input, and alive state. The system runs after
//! movement, steps projectile entities in place, and reports pure combat events through
//! the outbox. Damage is only reported: the authoritative player state owns health.
use bevy_ecs::prelude::*;
use qf_content::assets::paths::{models, sounds};
use qf_math::Vec3;

use crate::combat::firing::{
    Combatant, EnemyCombatant, PlayerInput, Projectile, WeaponEvent, Weapons,
};
use crate::combat::inventory::Inventory;
use crate::combat::weapons::WeaponId;
use crate::movement::player::TICK_DURATION;

use super::components::{
    Alive, Damageable, EnemyId, Health, Hitbox, Knockback, Level, MaxHealth, Outbox, Placement,
    SimRng,
};
use super::movers::MoverWorld;
use super::players::{Walker, in_slot_order};
use super::schedule::Borrowed;

/// Attack/select buttons of the usercmd; select and cycle are consumed by the tick.
#[derive(Component, Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct WeaponCmd(pub PlayerInput);

/// A projectile in flight.
#[derive(Component, Clone, Debug, PartialEq)]
pub(super) struct Shot(pub Projectile);

/// Immutable asset metadata carried by a projectile ECS entity.
#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct ShotAssets {
    pub model: &'static str,
    pub optional_model: bool,
    pub loop_sound: Option<&'static str>,
}

impl ShotAssets {
    pub(super) fn for_weapon(weapon: WeaponId) -> Option<Self> {
        let (model, optional_model, loop_sound) = match weapon {
            WeaponId::Gunblade => (models::PROJECTILE_GUNBLADE, false, None),
            WeaponId::GrenadeLauncher => (models::PROJECTILE_GRENADE, false, None),
            WeaponId::RocketLauncher => {
                (models::PROJECTILE_ROCKET, false, Some(sounds::ROCKET_FLY))
            }
            WeaponId::Plasmagun => (models::PROJECTILE_PLASMA, false, Some(sounds::PLASMA_FLY)),
            WeaponId::Shockwave => (models::PROJECTILE_SHOCKWAVE, true, None),
            _ => return None,
        };
        Some(Self {
            model,
            optional_model,
            loop_sound,
        })
    }
}

/// Public projectile state together with its rendering/audio metadata.
#[derive(Clone, Debug, PartialEq)]
pub struct ProjectileView {
    pub projectile: Projectile,
    pub model: &'static str,
    pub optional_model: bool,
    pub loop_sound: Option<&'static str>,
}

/// Next projectile id; ids order projectiles within a tick.
#[derive(Resource, Default)]
pub(super) struct ShotIds(pub u32);

pub(super) fn install(world: &mut World) {
    world.init_resource::<ShotIds>();
}

/// Projectiles in id order.
pub(super) fn shots(world: &World) -> Vec<Projectile> {
    projectile_views(world)
        .into_iter()
        .map(|view| view.projectile)
        .collect()
}

pub(super) fn projectile_views(world: &World) -> Vec<ProjectileView> {
    let Some(mut query) = world.try_query::<(&Shot, &ShotAssets)>() else {
        return Vec::new();
    };
    let mut shots: Vec<_> = query
        .iter(world)
        .map(|(shot, assets)| ProjectileView {
            projectile: shot.0.clone(),
            model: assets.model,
            optional_model: assets.optional_model,
            loop_sound: assets.loop_sound,
        })
        .collect();
    shots.sort_unstable_by_key(|view| view.projectile.id);
    shots
}

fn enemy_targets(world: &World) -> Vec<EnemyCombatant> {
    let Some(mut query) = world.try_query::<(
        &EnemyId,
        &Placement,
        &Hitbox,
        &Health,
        &MaxHealth,
        &Alive,
        &Damageable,
    )>() else {
        return Vec::new();
    };
    let mut enemies: Vec<_> = query
        .iter(world)
        .filter(|(_, _, _, health, _, alive, damageable)| alive.0 && damageable.0 && health.0 > 0.0)
        .map(
            |(id, placement, hitbox, health, max_health, alive, damageable)| EnemyCombatant {
                id: id.0,
                origin: placement.origin,
                mins: hitbox.mins,
                maxs: hitbox.maxs,
                health: health.0,
                max_health: max_health.0,
                alive: alive.0,
                damage_active: damageable.0,
            },
        )
        .collect();
    enemies.sort_unstable_by_key(|enemy| enemy.id);
    enemies
}

fn apply_enemy_events(world: &mut World, events: &[WeaponEvent]) {
    for event in events {
        let WeaponEvent::EnemyDamage { victim, amount, .. } = *event else {
            continue;
        };
        if !amount.is_finite() || amount <= 0.0 {
            continue;
        }
        let existing = world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(world)
            .find_map(|(entity, enemy)| (enemy.0 == victim).then_some(entity));
        let Some(entity) = existing else {
            continue;
        };
        if !world.get::<Damageable>(entity).is_some_and(|value| value.0)
            || !world.get::<Alive>(entity).is_some_and(|value| value.0)
        {
            continue;
        }
        let Some(health) = world.get::<Health>(entity).map(|value| value.0) else {
            continue;
        };
        if health <= 0.0 {
            continue;
        }
        let health = (health - amount).max(0.0);
        world.get_mut::<Health>(entity).expect("enemy health").0 = health;
        if health <= 0.0 {
            world.get_mut::<Alive>(entity).expect("enemy alive").0 = false;
            world
                .get_mut::<Damageable>(entity)
                .expect("enemy damageable")
                .0 = false;
        }
    }
}

pub(super) fn step(world: &mut World) {
    profiling::scope!("qf-sim::schedule::weapons");
    let players = in_slot_order(world);
    let mut enemies = enemy_targets(world);
    let mut existing: Vec<(Entity, u32)> = world
        .query::<(Entity, &Shot)>()
        .iter(world)
        .map(|(entity, shot)| (entity, shot.0.id))
        .collect();
    existing.sort_unstable_by_key(|&(_, id)| id);
    if players.is_empty() && existing.is_empty() {
        return;
    }
    let tick = world.resource::<Level>().tick;
    let seed = world.resource::<SimRng>().seed;
    let next_id = world.resource::<ShotIds>().0;

    // Slots index the combatants directly; absent slots are dead placeholders.
    let size = players.last().map_or(0, |&(slot, _)| usize::from(slot) + 1);
    let mut combatants = vec![Combatant::default(); size];
    for &(slot, entity) in &players {
        let Some(walker) = world.get::<Walker>(entity) else {
            continue;
        };
        let angles = walker.0.view_angles.to_entity();
        combatants[usize::from(slot)] = Combatant {
            alive: world.get::<Alive>(entity).is_none_or(|alive| alive.0),
            origin: world
                .get::<Hitbox>(entity)
                .map_or(walker.0.state.origin, |hitbox| hitbox.origin),
            mins: world
                .get::<Hitbox>(entity)
                .map_or(walker.0.state.mins, |hitbox| hitbox.mins),
            maxs: world
                .get::<Hitbox>(entity)
                .map_or(walker.0.state.maxs, |hitbox| hitbox.maxs),
            view_height: walker.0.state.view_height,
            yaw: angles.yaw,
            pitch: angles.pitch,
            inventory: world.get::<Inventory>(entity).cloned().unwrap_or_default(),
            input: world
                .get::<WeaponCmd>(entity)
                .map_or_else(Default::default, |c| c.0),
            impulse: Vec3::ZERO,
        };
    }

    let (mut events, next_id) = world.resource_scope(|world, borrowed: Mut<Borrowed>| {
        let spatial = MoverWorld::new(
            borrowed.world(),
            borrowed.models(),
            super::movers::poses(world),
        );
        let mut firing = Weapons::from_parts(Vec::new(), next_id);
        let mut events = firing.step_players_with_enemies(
            &mut combatants,
            &mut enemies,
            &spatial,
            seed,
            tick,
            TICK_DURATION.as_millis() as u32,
        );
        let (mut fresh, next_id) = firing.into_parts();
        fresh.sort_unstable_by_key(|projectile| projectile.id);

        // Legacy order fires all players first, then steps existing shots followed by
        // newly assigned ids. Surviving existing entities are mutated in place.
        for (entity, _) in existing {
            let alive = {
                let Some(mut shot) = world.get_mut::<Shot>(entity) else {
                    continue;
                };
                Weapons::step_projectile_with_enemies(
                    &mut shot.0,
                    &mut combatants,
                    &mut enemies,
                    &spatial,
                    TICK_DURATION.as_millis() as u32,
                    &mut events,
                )
            };
            if !alive {
                world.despawn(entity);
            }
        }
        for mut projectile in fresh {
            if Weapons::step_projectile_with_enemies(
                &mut projectile,
                &mut combatants,
                &mut enemies,
                &spatial,
                TICK_DURATION.as_millis() as u32,
                &mut events,
            ) {
                let assets = ShotAssets::for_weapon(projectile.weapon)
                    .expect("projectile weapon has no asset metadata");
                world.spawn((Shot(projectile), assets));
            }
        }
        (events, next_id)
    });
    apply_enemy_events(world, &events);
    world.resource_mut::<ShotIds>().0 = next_id;

    for &(slot, entity) in &players {
        let combatant = std::mem::take(&mut combatants[usize::from(slot)]);
        let mut entity = world.entity_mut(entity);
        entity.insert((
            combatant.inventory,
            WeaponCmd(combatant.input),
            Knockback(combatant.impulse),
        ));
        if let Some(mut walker) = entity.get_mut::<Walker>() {
            walker.0.state.velocity += combatant.impulse;
        }
    }
    world.resource_mut::<Outbox>().weapons.append(&mut events);
}

/// Weapon events queued since the last call.
pub(super) fn take_events(world: &mut World) -> Vec<WeaponEvent> {
    std::mem::take(&mut world.resource_mut::<Outbox>().weapons)
}
