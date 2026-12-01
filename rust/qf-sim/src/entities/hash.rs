//! Canonical state hash of the entity world, for determinism checks.
//!
//! Entities are visited in lump order and ECS entity ids are never hashed, so the
//! result does not depend on spawn layout, archetype order or query iteration order.

use std::fmt::Debug;
use std::fmt::Write;

use bevy_ecs::prelude::*;

use super::components::{
    Alive, Classname, Damageable, DynamicModelId, Enabled, EnemyId, EntityAssets, EntitySkin,
    EntityVisible, Health, Hitbox, Level, Links, LumpIndex, MaxHealth, Occupants, Outbox,
    PickupItem, Placement, Registry, ScriptRng, SpeakerComp, Think, Timing, TouchKind, UseKind,
    Volume,
};
use super::movers::{Mover, MoverIndex};

const FNV_OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const FNV_PRIME: u64 = 0x0000_0100_0000_01B3;

struct Fnv(u64);

impl std::fmt::Write for Fnv {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        self.bytes(s.as_bytes());
        Ok(())
    }
}

impl Fnv {
    fn bytes(&mut self, bytes: &[u8]) {
        for byte in bytes {
            self.0 = (self.0 ^ u64::from(*byte)).wrapping_mul(FNV_PRIME);
        }
    }

    fn text(&mut self, value: &impl Debug) {
        let _ = write!(self, "{value:?}");
        // Field separator so adjacent values cannot run together.
        self.bytes(&[0xFF]);
    }
}

fn component<T: Component + Debug>(hash: &mut Fnv, world: &World, entity: Entity) {
    match world.get::<T>(entity) {
        Some(value) => hash.text(value),
        None => hash.bytes(&[0]),
    }
}

pub(super) fn state_hash(world: &World) -> u64 {
    let mut hash = Fnv(FNV_OFFSET);
    let level = world.resource::<Level>();
    hash.text(&(level.time_ms, level.tick, level.gravity.to_bits()));
    hash.text(&world.resource::<ScriptRng>().rng.state());

    for slot in &world.resource::<Registry>().by_lump {
        let Some(entity) = *slot else {
            hash.bytes(&[1]);
            continue;
        };
        component::<LumpIndex>(&mut hash, world, entity);
        component::<Classname>(&mut hash, world, entity);
        component::<Links>(&mut hash, world, entity);
        component::<Placement>(&mut hash, world, entity);
        component::<Volume>(&mut hash, world, entity);
        component::<Timing>(&mut hash, world, entity);
        component::<Enabled>(&mut hash, world, entity);
        match world.get::<TouchKind>(entity) {
            Some(TouchKind::MoverTrigger { owner, plat }) => {
                let owner = world
                    .resource::<MoverIndex>()
                    .mover_lumps
                    .binary_search(owner)
                    .expect("mover index");
                hash.text(&TouchKind::MoverTrigger { owner, plat: *plat });
            }
            Some(value) => hash.text(value),
            None => hash.bytes(&[0]),
        }
        match world.get::<UseKind>(entity) {
            Some(UseKind::Mover(lump)) => {
                let index = world
                    .resource::<MoverIndex>()
                    .mover_lumps
                    .binary_search(lump)
                    .expect("mover index");
                hash.text(&UseKind::Mover(index));
            }
            Some(value) => hash.text(value),
            None => hash.bytes(&[0]),
        }
        component::<Think>(&mut hash, world, entity);
        component::<PickupItem>(&mut hash, world, entity);
        component::<EntityVisible>(&mut hash, world, entity);
        match world.get::<SpeakerComp>(entity) {
            Some(speaker) => hash.text(&speaker.0.looping_on),
            None => hash.bytes(&[0]),
        }
    }

    let mut dynamic = Vec::new();
    if let Some(mut query) =
        world.try_query::<(&DynamicModelId, &Placement, &EntityAssets, &EntityVisible)>()
    {
        dynamic.extend(
            query.iter(world).map(|(id, placement, assets, visible)| {
                (id.0, *placement, assets.clone(), *visible)
            }),
        );
    }
    dynamic.sort_unstable_by_key(|(id, ..)| *id);
    for (id, placement, assets, visible) in dynamic {
        hash.text(&id);
        hash.text(&(
            placement.origin[0].to_bits(),
            placement.origin[1].to_bits(),
            placement.origin[2].to_bits(),
        ));
        hash.text(&(
            placement.angles[0].to_bits(),
            placement.angles[1].to_bits(),
            placement.angles[2].to_bits(),
        ));
        hash.text(&assets.models);
        hash.text(&visible);
    }

    let mut enemies = Vec::new();
    if let Some(mut query) = world.try_query::<(
        &EnemyId,
        &Placement,
        &Hitbox,
        &Health,
        &MaxHealth,
        &Alive,
        &Damageable,
        &EntityVisible,
        &EntityAssets,
        &EntitySkin,
    )>() {
        enemies.extend(query.iter(world).map(
            |(
                id,
                placement,
                hitbox,
                health,
                max_health,
                alive,
                damageable,
                visible,
                assets,
                skin,
            )| {
                (
                    id.0,
                    *placement,
                    *hitbox,
                    *health,
                    *max_health,
                    *alive,
                    *damageable,
                    *visible,
                    assets.clone(),
                    skin.clone(),
                )
            },
        ));
    }
    enemies.sort_unstable_by_key(|(id, ..)| *id);
    for (id, placement, hitbox, health, max_health, alive, damageable, visible, assets, skin) in
        enemies
    {
        hash.text(&id);
        hash.text(&(
            placement.origin[0].to_bits(),
            placement.origin[1].to_bits(),
            placement.origin[2].to_bits(),
            placement.angles[1].to_bits(),
        ));
        hash.text(&(
            hitbox.mins[0].to_bits(),
            hitbox.mins[1].to_bits(),
            hitbox.mins[2].to_bits(),
            hitbox.maxs[0].to_bits(),
            hitbox.maxs[1].to_bits(),
            hitbox.maxs[2].to_bits(),
        ));
        hash.text(&(
            health.0.to_bits(),
            max_health.0.to_bits(),
            alive.0,
            damageable.0,
        ));
        hash.text(&visible);
        hash.text(&assets.models[0]);
        hash.text(&skin.0);
    }

    if let Some(movers) = world.get_resource::<MoverIndex>() {
        for &lump in &movers.mover_lumps {
            let entity = world.resource::<Registry>().by_lump[lump].expect("mover entity");
            hash.text(
                &world
                    .get::<Mover>(entity)
                    .expect("mover component")
                    .canonical(&movers.mover_lumps),
            );
        }
    }
    hash.text(&world.resource::<Occupants>().0);
    let outbox = world.resource::<Outbox>();
    hash.text(&outbox.events);
    hash.text(&outbox.pickups);
    hash.text(&outbox.sounds);
    hash.text(&super::players::movement_locked(world));
    for (slot, entity) in super::players::in_slot_order_ro(world) {
        hash.text(&slot);
        component::<super::players::Cmd>(&mut hash, world, entity);
        component::<super::players::Walker>(&mut hash, world, entity);
        component::<super::players::Noclip>(&mut hash, world, entity);
        component::<super::players::LastTick>(&mut hash, world, entity);
        component::<super::players::TeamC>(&mut hash, world, entity);
        hash.text(&world.get::<Health>(entity).map(|v| v.0.to_bits()));
        hash.text(
            &world
                .get::<super::players::Armor>(entity)
                .map(|v| v.0.to_bits()),
        );
        component::<super::players::PlayerStats>(&mut hash, world, entity);
        component::<crate::combat::Inventory>(&mut hash, world, entity);
        component::<super::weapons::WeaponCmd>(&mut hash, world, entity);
        component::<Alive>(&mut hash, world, entity);
    }
    hash.text(&world.get_resource::<super::weapons::ShotIds>().map(|s| s.0));
    hash.text(&super::weapons::shots(world));
    hash.0
}

#[cfg(test)]
mod tests {
    use super::{FNV_OFFSET, Fnv};

    #[test]
    fn text_matches_allocated_debug_formatting() {
        #[allow(dead_code)]
        #[derive(Debug)]
        struct Composite {
            name: &'static str,
            values: Vec<Option<(i32, f64, bool)>>,
        }

        let values = [
            Composite {
                name: "first",
                values: vec![Some((7, 12.5, true)), None],
            },
            Composite {
                name: "second",
                values: vec![None, Some((-3, -0.25, false))],
            },
        ];

        for value in values {
            let mut streamed = Fnv(FNV_OFFSET);
            streamed.text(&value);

            let mut allocated = Fnv(FNV_OFFSET);
            allocated.bytes(format!("{value:?}").as_bytes());
            allocated.bytes(&[0xFF]);

            assert_eq!(streamed.0, allocated.0);
        }
    }
}
