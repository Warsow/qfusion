use bevy_ecs::prelude::*;

use crate::combat::Inventory;
use crate::combat::pickups::{
    PickupEvent, apply_item_parts, item_bounds, player_touch_bounds, respawn_if_due,
};

use super::components::{Alive, Health};
use super::components::{EntityVisible, Level, LumpIndex, Outbox, PickupItem, Placement};
use super::players::{Armor, Noclip, PlayerStats, TeamC, Walker};

pub(super) fn step(world: &mut World) {
    let now_ms = u64::try_from(world.resource::<Level>().time_ms.max(0)).unwrap_or(0);
    respawn_due(world, now_ms);
    touch_players(world, now_ms);
}

fn pickup_entities(world: &mut World) -> Vec<(usize, Entity, PickupItem, qf_math::Vec3)> {
    let mut query = world.query::<(Entity, &LumpIndex, &PickupItem, &Placement)>();
    let mut pickups: Vec<_> = query
        .iter(world)
        .map(|(entity, lump, pickup, placement)| (lump.0, entity, *pickup, placement.origin))
        .collect();
    pickups.sort_unstable_by_key(|&(lump, ..)| lump);
    pickups
}

fn respawn_due(world: &mut World, now_ms: u64) {
    for (lump, entity, pickup, origin) in pickup_entities(world) {
        let event = {
            let Some(mut current) = world.get_mut::<PickupItem>(entity) else {
                continue;
            };
            respawn_if_due(&mut current.state, lump, pickup.item, now_ms)
        };
        if let Some(event) = event {
            world.entity_mut(entity).insert(EntityVisible(true));
            world.resource_mut::<Outbox>().pickups.push((event, origin));
        }
    }
}

fn touch_players(world: &mut World, now_ms: u64) {
    let pickups = pickup_entities(world);
    for (slot, player) in super::players::in_slot_order(world) {
        if !world.get::<Alive>(player).is_some_and(|alive| alive.0)
            || world.get::<Noclip>(player).is_some_and(|noclip| noclip.0)
            || world
                .get::<TeamC>(player)
                .is_some_and(|team| team.0.is_spectator())
        {
            continue;
        }
        let Some(player_origin) = world
            .get::<Walker>(player)
            .map(|walker| walker.0.state.origin)
        else {
            continue;
        };
        let player_bounds = player_touch_bounds(player_origin);
        for (lump, pickup_entity, pickup, pickup_origin) in &pickups {
            let Some(current) = world.get::<PickupItem>(*pickup_entity) else {
                continue;
            };
            if current.item != pickup.item
                || current.state != crate::combat::pickups::PickupState::Available
                || !player_bounds.intersects(&item_bounds(*pickup_origin))
            {
                continue;
            }

            let taken = {
                let mut query =
                    world.query::<(&mut Health, &mut Armor, &mut Inventory, &mut PlayerStats)>();
                let Ok((mut health, mut armor, mut inventory, mut stats)) =
                    query.get_mut(world, player)
                else {
                    continue;
                };
                apply_item_parts(
                    &mut health.0,
                    &mut armor.0,
                    &mut inventory,
                    &mut stats.0,
                    pickup.item.def(),
                )
            };
            if !taken {
                continue;
            }

            let def = pickup.item.def();
            if let Some(mut pickup) = world.get_mut::<PickupItem>(*pickup_entity) {
                pickup.state = crate::combat::pickups::PickupState::RespawnAt(
                    now_ms + u64::from(def.respawn_ms),
                );
            }
            world
                .entity_mut(*pickup_entity)
                .insert(EntityVisible(false));
            world.resource_mut::<Outbox>().pickups.push((
                PickupEvent::PickedUp {
                    pickup: *lump,
                    item: pickup.item,
                    player: usize::from(slot),
                },
                *pickup_origin,
            ));
        }
    }
}
