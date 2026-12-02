use bevy_ecs::prelude::*;

use crate::combat::Inventory;
use crate::combat::player::{Player as PlayerView, START_HEALTH, Team};

use super::super::components::{Alive, Damageable, Hitbox, Slot};
use super::{
    Armor, Health, MaxHealth, MovementLock, Noclip, PlayerStats, SLOT_CAPACITY, SlotIndex, TeamC,
    Walker, default_walker, entity_of, refresh_noclip_players, spawn,
};
pub(crate) fn add_roster_player(world: &mut World, team: Team) -> usize {
    if !world.contains_resource::<MovementLock>() {
        world.insert_resource(MovementLock(true));
    }
    if !world.contains_resource::<SlotIndex>() {
        world.insert_resource(SlotIndex::default());
    }
    let occupied: std::collections::BTreeSet<u8> = world
        .query::<(Entity, &Slot)>()
        .iter(world)
        .map(|(_, slot)| slot.0)
        .collect();
    let slot = (0..SLOT_CAPACITY as u8)
        .find(|slot| !occupied.contains(slot))
        .expect("maximum player slot count exceeded");
    spawn(world, slot, default_walker().0);
    let entity = entity_of(world, slot).expect("spawned player must exist");
    world.entity_mut(entity).insert((
        TeamC(team),
        Alive(false),
        Damageable(false),
        Health(0.0),
        MaxHealth(START_HEALTH),
        Armor(0.0),
        Inventory::default(),
        PlayerStats::default(),
        Noclip(team.is_spectator()),
    ));
    refresh_noclip_players(world);
    usize::from(slot)
}

pub(crate) fn player_count(world: &World) -> usize {
    world.get_resource::<SlotIndex>().map_or(0, |index| {
        index
            .0
            .iter()
            .enumerate()
            .filter(|(slot, entity)| {
                entity.is_some_and(|entity| {
                    world
                        .get::<Slot>(entity)
                        .is_some_and(|indexed| usize::from(indexed.0) == *slot)
                })
            })
            .count()
    })
}

pub(crate) fn roster_entity(world: &World, slot: usize) -> Option<Entity> {
    let entity = world
        .get_resource::<SlotIndex>()?
        .0
        .get(slot)
        .copied()
        .flatten()?;
    world
        .get::<Slot>(entity)
        .is_some_and(|indexed| usize::from(indexed.0) == slot)
        .then_some(entity)
}

pub(crate) fn get_player(world: &World, slot: usize) -> Option<PlayerView> {
    let entity = roster_entity(world, slot)?;
    let walker = &world.get::<Walker>(entity)?.0;
    Some(PlayerView {
        team: world.get::<TeamC>(entity)?.0,
        alive: world.get::<Alive>(entity)?.0,
        health: world.get::<Health>(entity)?.0,
        armor: world.get::<Armor>(entity)?.0,
        origin: walker.state.origin,
        velocity: walker.state.velocity,
        yaw: walker.view_angles.yaw,
        pitch: walker.view_angles.pitch,
        inventory: world.get::<Inventory>(entity)?.clone(),
        stats: world.get::<PlayerStats>(entity)?.0.clone(),
    })
}

#[allow(clippy::collapsible_if)]
pub(crate) fn with_player_mut<R>(
    world: &mut World,
    slot: usize,
    f: impl FnOnce(&mut PlayerView) -> R,
) -> Option<R> {
    let entity = roster_entity(world, slot)?;
    let mut player = get_player(world, slot)?;
    let previous_team = player.team;
    let previous_origin = player.origin;
    let result = f(&mut player);
    if player.team.is_spectator() {
        player.alive = false;
    }
    let current_noclip = world.get::<Noclip>(entity).is_some_and(|noclip| noclip.0);
    let desired_noclip = if player.team.is_spectator() {
        true
    } else if previous_team.is_spectator() {
        false
    } else {
        current_noclip
    };
    let damageable = player.alive && !desired_noclip && !player.team.is_spectator();
    {
        let mut entity_mut = world.entity_mut(entity);
        if entity_mut
            .get::<Noclip>()
            .is_none_or(|value| value.0 != desired_noclip)
        {
            entity_mut.insert(Noclip(desired_noclip));
        }
        if entity_mut
            .get::<TeamC>()
            .is_none_or(|value| value.0 != player.team)
        {
            entity_mut.insert(TeamC(player.team));
        }
        if entity_mut
            .get::<Alive>()
            .is_none_or(|value| value.0 != player.alive)
        {
            entity_mut.insert(Alive(player.alive));
        }
        if entity_mut
            .get::<Damageable>()
            .is_none_or(|value| value.0 != damageable)
        {
            entity_mut.insert(Damageable(damageable));
        }
        if entity_mut
            .get::<Health>()
            .is_none_or(|value| value.0 != player.health)
        {
            entity_mut.insert(Health(player.health));
        }
        if entity_mut
            .get::<MaxHealth>()
            .is_none_or(|value| value.0 != START_HEALTH)
        {
            entity_mut.insert(MaxHealth(START_HEALTH));
        }
        if entity_mut
            .get::<Armor>()
            .is_none_or(|value| value.0 != player.armor)
        {
            entity_mut.insert(Armor(player.armor));
        }
        if entity_mut
            .get::<Inventory>()
            .is_none_or(|value| value != &player.inventory)
        {
            entity_mut.insert(player.inventory);
        }
        if entity_mut
            .get::<PlayerStats>()
            .is_none_or(|value| value.0 != player.stats)
        {
            entity_mut.insert(PlayerStats(player.stats));
        }
        let pose_changed = entity_mut.get::<Walker>().is_some_and(|walker| {
            walker.0.state.origin != player.origin
                || walker.0.state.velocity != player.velocity
                || walker.0.view_angles.yaw != player.yaw
                || walker.0.view_angles.pitch != player.pitch
        });
        if pose_changed {
            if let Some(mut walker) = entity_mut.get_mut::<Walker>() {
                walker.0.state.origin = player.origin;
                walker.0.state.velocity = player.velocity;
                walker.0.view_angles = qf_math::ViewAngles::new(player.pitch, player.yaw, 0.0);
            }
        }
        let next_hitbox = entity_mut.get::<Walker>().map(|walker| Hitbox {
            origin: walker.0.state.origin,
            mins: walker.0.state.mins,
            maxs: walker.0.state.maxs,
        });
        if let Some(next) = next_hitbox {
            let changed = entity_mut.get::<Hitbox>().is_none_or(|current| {
                current.origin != next.origin
                    || current.mins != next.mins
                    || current.maxs != next.maxs
            });
            if changed {
                entity_mut.insert(next);
            }
        }
    }
    if !player.alive {
        if let Some(mut laser) = world.get_mut::<super::super::replication::FiringLaser>(entity) {
            if laser.0 {
                laser.0 = false;
            }
        }
    }
    if previous_origin != player.origin {
        if let Some(mut seq) = world.get_mut::<super::super::replication::TeleportSeq>(entity) {
            seq.0 = seq.0.wrapping_add(1);
        }
    }
    refresh_noclip_players(world);
    Some(result)
}
pub(crate) fn movement_locked(world: &World) -> Option<bool> {
    world.get_resource::<MovementLock>().map(|lock| lock.0)
}
