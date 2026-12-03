//! Players as entities of the map world: one entity per slot with its usercmd and
//! movement state, moved by the `Movement` system of the schedule.
//!
//! `pmove` stays a pure function: the system takes the [`WalkPlayer`] out of its
//! component, builds the movement command from the [`WalkCommand`] and calls it with
//! a touch hook bound to this world. The hook runs at the same point of the move as
//! the legacy `PMoveTouchTriggers`, so touches (which may change the move's state)
//! behave exactly as through [`PlayerTouch`](super::PlayerTouch).

use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::combat::Inventory;
use crate::combat::player::{START_HEALTH, Team};
use crate::movement::pmove::PmoveStats;
use crate::movement::walk::{WalkCommand, WalkPlayer};

use super::components::{Alive, Damageable, Hitbox, Knockback, Slot};

pub(super) use super::components::{Health, MaxHealth};

mod collision;
mod roster_state;
mod systems;
#[cfg(test)]
mod tests;

pub(super) use roster_state::{
    add_roster_player, get_player, movement_locked, player_count, roster_entity, with_player_mut,
};
pub(super) use systems::{step_noclip_players, step_walking_players, sync_player_hitboxes};

/// The usercmd applied by the next tick.
#[derive(Component, Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct Cmd(pub WalkCommand);

/// Movement state and rules of the player.
#[derive(Component, Clone, Debug)]
pub(super) struct Walker(pub WalkPlayer);

/// Free flight without collision or touches (spectators), instead of `pmove`.
#[derive(Component, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct Noclip(pub bool);

/// What the last tick fed to and got back from `pmove`.
#[derive(Component, Clone, Debug, Default)]
pub(super) struct LastTick(pub Option<crate::movement::walk::TickOutcome>);

/// First error of a run, reported to the caller after it.
#[derive(Resource, Default)]
pub(super) struct Fault(pub Option<crate::movement::player::StepError>);

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct TeamC(pub Team);

#[derive(Component, Clone, Copy, Debug, PartialEq)]
pub(super) struct Armor(pub f32);

#[derive(Component, Clone, Debug, Default, PartialEq)]
pub(super) struct PlayerStats(pub std::collections::BTreeMap<String, i64>);

/// `set_movement_locked`: whether player movement input is frozen by the gametype.
#[derive(Resource, Debug)]
pub(super) struct MovementLock(pub bool);

#[derive(Component, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct UnlockedStats(pub Option<PmoveStats>);

/// Slot -> entity, sparse and stable.
#[derive(Resource, Debug, Default)]
pub(super) struct SlotIndex(pub Vec<Option<Entity>>);

#[derive(Resource, Debug, Default)]
pub(super) struct HasNoclipPlayers(pub bool);

pub(super) const SLOT_CAPACITY: usize = 64;
pub(super) type SlotOrder = [Option<Entity>; SLOT_CAPACITY];

pub(super) fn init_resources(world: &mut World) {
    if !world.contains_resource::<MovementLock>() {
        world.insert_resource(MovementLock(false));
    }
    world.insert_resource(SlotIndex::default());
    for (slot, entity) in in_slot_order(world) {
        sync_slot_index(world, usize::from(slot), entity);
    }
    set_movement_lock(world, true);
}

fn sync_slot_index(world: &mut World, slot: usize, entity: Entity) {
    if !world.contains_resource::<SlotIndex>() {
        world.insert_resource(SlotIndex::default());
    }
    let mut index = world.resource_mut::<SlotIndex>();
    let expected = slot + 1;
    if index.0.len() < expected {
        index.0.resize(expected, None);
    }
    index.0[slot] = Some(entity);
}

pub(super) fn default_walker() -> Walker {
    Walker(WalkPlayer::from_noclip(
        &crate::movement::player::NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: qf_math::ViewAngles::ZERO,
        },
    ))
}

pub(super) fn spawn(world: &mut World, slot: u8, player: WalkPlayer) {
    spawn_with_teleport(world, slot, player, true);
}

pub(super) fn spawn_preserving_teleport(world: &mut World, slot: u8, player: WalkPlayer) {
    spawn_with_teleport(world, slot, player, false);
}

#[allow(clippy::collapsible_if)]
fn spawn_with_teleport(world: &mut World, slot: u8, player: WalkPlayer, bump_teleport: bool) {
    assert!(
        usize::from(slot) < SLOT_CAPACITY,
        "player slot exceeds supported capacity"
    );
    let origin = player.state.origin;
    let mins = player.state.mins;
    let maxs = player.state.maxs;
    let incoming_stats = player.state.stats;
    if !world.contains_resource::<MovementLock>() {
        world.insert_resource(MovementLock(false));
    }
    let existing = entity_of(world, slot);
    let entity = existing.unwrap_or_else(|| world.spawn_empty().id());
    {
        let mut entity_mut = world.entity_mut(entity);

        if existing.is_none() {
            entity_mut.insert((Slot(slot), Walker(player), Hitbox { origin, mins, maxs }));
            entity_mut.insert((
                Cmd::default(),
                Knockback::default(),
                Noclip::default(),
                LastTick::default(),
                Inventory::default(),
                super::weapons::WeaponCmd::default(),
                Alive(true),
                Damageable(true),
                TeamC(Team::Alpha),
                Health(START_HEALTH),
                MaxHealth(START_HEALTH),
                Armor(0.0),
                PlayerStats::default(),
            ));
        } else {
            if !entity_mut.contains::<Cmd>() {
                entity_mut.insert(Cmd::default());
            }
            if !entity_mut.contains::<Knockback>() {
                entity_mut.insert(Knockback::default());
            }
            if !entity_mut.contains::<Noclip>() {
                entity_mut.insert(Noclip::default());
            }
            if !entity_mut.contains::<LastTick>() {
                entity_mut.insert(LastTick::default());
            }
            if !entity_mut.contains::<Inventory>() {
                entity_mut.insert(Inventory::default());
            }
            if !entity_mut.contains::<super::weapons::WeaponCmd>() {
                entity_mut.insert(super::weapons::WeaponCmd::default());
            }
            if !entity_mut.contains::<Alive>() {
                entity_mut.insert(Alive(true));
            }
            if !entity_mut.contains::<TeamC>() {
                entity_mut.insert(TeamC(Team::Alpha));
            }
            if !entity_mut.contains::<Health>() {
                entity_mut.insert(Health(START_HEALTH));
            }
            if !entity_mut.contains::<MaxHealth>() {
                entity_mut.insert(MaxHealth(START_HEALTH));
            }
            if !entity_mut.contains::<Armor>() {
                entity_mut.insert(Armor(0.0));
            }
            if !entity_mut.contains::<PlayerStats>() {
                entity_mut.insert(PlayerStats::default());
            }
            if !entity_mut.contains::<Damageable>() {
                entity_mut.insert(Damageable(true));
            }
            if let Some(mut walker) = entity_mut.get_mut::<Walker>() {
                walker.0 = player;
            } else {
                entity_mut.insert(Walker(player));
            }
            if let Some(mut hitbox) = entity_mut.get_mut::<Hitbox>() {
                hitbox.origin = origin;
                hitbox.mins = mins;
                hitbox.maxs = maxs;
            } else {
                entity_mut.insert(Hitbox { origin, mins, maxs });
            }
        }
    }
    sync_slot_index(world, usize::from(slot), entity);
    super::replication::initialize_player(world, entity, slot);
    if existing.is_some() && bump_teleport {
        if let Some(mut seq) = world.get_mut::<super::replication::TeleportSeq>(entity) {
            seq.0 = seq.0.wrapping_add(1);
        }
    }
    if world
        .get_resource::<MovementLock>()
        .is_some_and(|lock| lock.0)
    {
        world
            .entity_mut(entity)
            .insert(UnlockedStats(Some(incoming_stats)));
        if let Some(mut walker) = world.get_mut::<Walker>(entity) {
            apply_locked_stats(&mut walker.0.state.stats);
        }
    } else if !world.entity(entity).contains::<UnlockedStats>() {
        world.entity_mut(entity).insert(UnlockedStats::default());
    }
    refresh_noclip_players(world);
}
pub(super) fn despawn(world: &mut World, slot: u8) -> bool {
    let entity = entity_of(world, slot);
    let removed = entity.is_some_and(|entity| {
        super::replication::record_despawn(world, super::replication::NetKey::Player(slot));
        world.despawn(entity)
    });
    if removed
        && let Some(mut index) = world.get_resource_mut::<SlotIndex>()
        && let Some(entry) = index.0.get_mut(usize::from(slot))
    {
        *entry = None;
    }
    if removed {
        refresh_noclip_players(world);
    }
    removed
}

#[allow(clippy::collapsible_if)]
pub(super) fn set_movement_lock(world: &mut World, locked: bool) {
    let current = world
        .get_resource::<MovementLock>()
        .is_some_and(|value| value.0);
    if current == locked {
        return;
    }
    if !world.contains_resource::<MovementLock>() {
        world.insert_resource(MovementLock(locked));
    } else {
        world.resource_mut::<MovementLock>().0 = locked;
    }
    let entities: Vec<_> = slot_order(world).into_iter().flatten().collect();
    for entity in entities {
        if locked {
            let stats = world
                .get::<Walker>(entity)
                .map(|walker| walker.0.state.stats);
            if let Some(stats) = stats {
                world.entity_mut(entity).insert(UnlockedStats(Some(stats)));
                if let Some(mut walker) = world.get_mut::<Walker>(entity) {
                    apply_locked_stats(&mut walker.0.state.stats);
                }
            }
        } else {
            let previous = world.get::<UnlockedStats>(entity).and_then(|stats| stats.0);
            if let Some(stats) = previous {
                if let Some(mut walker) = world.get_mut::<Walker>(entity) {
                    walker.0.state.stats = stats;
                }
            }
            world.entity_mut(entity).insert(UnlockedStats(None));
        }
    }
}

fn apply_locked_stats(stats: &mut PmoveStats) {
    stats.features = 0;
    stats.no_user_control = stats.no_user_control.max(1);
    stats.max_speed = 0;
    stats.jump_speed = 0;
    stats.dash_speed = 0;
}
pub(super) fn refresh_noclip_players(world: &mut World) {
    let has_noclip = world.query::<&Noclip>().iter(world).any(|noclip| noclip.0);
    world.insert_resource(HasNoclipPlayers(has_noclip));
}

pub(super) fn entity_of(world: &mut World, slot: u8) -> Option<Entity> {
    if let Some(entity) = world
        .get_resource::<SlotIndex>()
        .and_then(|index| index.0.get(usize::from(slot)).copied())
        .flatten()
        && world
            .get::<Slot>(entity)
            .is_some_and(|indexed| indexed.0 == slot)
    {
        return Some(entity);
    }
    let entity = world
        .query::<(Entity, &Slot)>()
        .iter(world)
        .find(|(_, value)| value.0 == slot)
        .map(|(entity, _)| entity)?;
    sync_slot_index(world, usize::from(slot), entity);
    Some(entity)
}

/// Players in ascending slot order.
pub(super) fn in_slot_order(world: &mut World) -> Vec<(u8, Entity)> {
    let mut players: Vec<(u8, Entity)> = world
        .query::<(Entity, &Slot)>()
        .iter(world)
        .map(|(entity, slot)| (slot.0, entity))
        .collect();
    players.sort_unstable_by_key(|&(slot, entity)| (slot, entity));
    players
}

/// Stable indexed players in ascending slot order, without allocation.
pub(super) fn slot_order(world: &World) -> SlotOrder {
    let mut slots = [None; SLOT_CAPACITY];
    let Some(index) = world.get_resource::<SlotIndex>() else {
        return slots;
    };
    for (slot, entity) in index.0.iter().copied().take(SLOT_CAPACITY).enumerate() {
        let Some(entity) = entity else {
            continue;
        };
        if world
            .get::<Slot>(entity)
            .is_some_and(|value| usize::from(value.0) == slot)
        {
            slots[slot] = Some(entity);
        }
    }
    slots
}

/// Players in ascending slot order, without needing `&mut World`.
pub(super) fn in_slot_order_ro(world: &World) -> Vec<(u8, Entity)> {
    slot_order(world)
        .into_iter()
        .enumerate()
        .filter_map(|(slot, entity)| entity.map(|entity| (slot as u8, entity)))
        .collect()
}
