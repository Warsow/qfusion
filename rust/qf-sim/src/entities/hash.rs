//! Canonical, allocation-free binary state hash of the entity world.

use bevy_ecs::prelude::*;
use qf_math::{Bounds, Vec3};

use super::components::*;
use super::movers::MoverIndex;
use super::objectives::{
    BombObjective, BombSiteComp, DueTimers, ScheduledTimerComp, SiteIndex, TimerId, TimerIds,
};

#[path = "hash_types.rs"]
mod hash_types;

const FNV_OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const FNV_PRIME: u64 = 0x0000_0100_0000_01B3;

pub(in crate::entities) struct Fnv(pub(in crate::entities) u64);

impl Fnv {
    fn new() -> Self {
        Self(FNV_OFFSET)
    }

    pub(in crate::entities) fn u8_ref(&mut self, value: &u8) {
        self.u8(*value);
    }
    pub(in crate::entities) fn bool_ref(&mut self, value: &bool) {
        self.bool(*value);
    }
    pub(in crate::entities) fn i32_ref(&mut self, value: &i32) {
        self.i32(*value);
    }
    pub(in crate::entities) fn u32_ref(&mut self, value: &u32) {
        self.u32(*value);
    }
    pub(in crate::entities) fn i64_ref(&mut self, value: &i64) {
        self.i64(*value);
    }

    pub(in crate::entities) fn bytes(&mut self, bytes: &[u8]) {
        for &byte in bytes {
            self.0 = (self.0 ^ u64::from(byte)).wrapping_mul(FNV_PRIME);
        }
    }

    pub(in crate::entities) fn u8(&mut self, value: u8) {
        self.bytes(&[value]);
    }
    pub(in crate::entities) fn bool(&mut self, value: bool) {
        self.u8(u8::from(value));
    }
    pub(in crate::entities) fn i8(&mut self, value: i8) {
        self.u8(value as u8);
    }
    pub(in crate::entities) fn i16(&mut self, value: i16) {
        self.bytes(&value.to_le_bytes());
    }
    pub(in crate::entities) fn u32(&mut self, value: u32) {
        self.bytes(&value.to_le_bytes());
    }
    pub(in crate::entities) fn i32(&mut self, value: i32) {
        self.bytes(&value.to_le_bytes());
    }
    pub(in crate::entities) fn u64(&mut self, value: u64) {
        self.bytes(&value.to_le_bytes());
    }
    pub(in crate::entities) fn i64(&mut self, value: i64) {
        self.bytes(&value.to_le_bytes());
    }

    pub(in crate::entities) fn f32_bits(&mut self, value: f32) {
        self.u32(if value == 0.0 { 0 } else { value.to_bits() });
    }

    pub(in crate::entities) fn f64_bits(&mut self, value: f64) {
        self.u64(if value == 0.0 { 0 } else { value.to_bits() });
    }

    pub(in crate::entities) fn str(&mut self, value: &str) {
        self.u64(value.len() as u64);
        self.bytes(value.as_bytes());
    }

    pub(in crate::entities) fn vec2(&mut self, value: [f32; 2]) {
        self.f32_bits(value[0]);
        self.f32_bits(value[1]);
    }

    pub(in crate::entities) fn vec3(&mut self, value: Vec3) {
        let components = value.to_array();
        self.vec2([components[0], components[1]]);
        self.f32_bits(components[2]);
    }

    pub(in crate::entities) fn angles(&mut self, value: Vec3) {
        self.vec3(value);
    }

    pub(in crate::entities) fn bounds(&mut self, value: Bounds) {
        self.vec3(value.mins);
        self.vec3(value.maxs);
    }

    pub(in crate::entities) fn opt<T: ?Sized>(
        &mut self,
        value: Option<&T>,
        mut field: impl FnMut(&mut Self, &T),
    ) {
        self.bool(value.is_some());
        if let Some(value) = value {
            field(self, value);
        }
    }

    pub(in crate::entities) fn slice<T>(
        &mut self,
        values: &[T],
        mut field: impl FnMut(&mut Self, &T),
    ) {
        self.u64(values.len() as u64);
        for value in values {
            field(self, value);
        }
    }

    pub(in crate::entities) fn component<T: Component>(
        &mut self,
        world: &World,
        entity: Entity,
        field: impl FnOnce(&mut Self, &T),
    ) {
        match world.get::<T>(entity) {
            Some(value) => {
                self.bool(true);
                field(self, value);
            }
            None => self.bool(false),
        }
    }
}

pub(super) fn state_hash(world: &World) -> u64 {
    let mut hash = Fnv::new();
    let level = world.resource::<Level>();
    hash.i64(level.time_ms);
    hash.u64(level.tick);
    hash.f32_bits(level.gravity);
    hash.u64(world.resource::<SimRng>().seed);
    hash.u64(world.resource::<ScriptRng>().rng.state());

    let mover_lumps = world
        .get_resource::<MoverIndex>()
        .map(|index| index.mover_lumps.as_slice())
        .unwrap_or_default();
    for slot in &world.resource::<Registry>().by_lump {
        let Some(entity) = *slot else {
            hash.bool(false);
            continue;
        };
        hash.bool(true);
        hash.component(world, entity, |hash, value: &LumpIndex| {
            hash.u64(value.0 as u64)
        });
        hash.component(world, entity, |hash, value: &Classname| hash.str(&value.0));
        hash.component(world, entity, hash_types::links);
        hash.component(world, entity, hash_types::placement);
        hash.component(world, entity, hash_types::volume);
        hash.component(world, entity, hash_types::timing);
        hash.component(world, entity, |hash, value: &Enabled| hash.bool(value.0));
        hash.component(world, entity, |hash, value: &TouchKind| {
            hash_types::touch(hash, value, mover_lumps)
        });
        hash.component(world, entity, |hash, value: &UseKind| {
            hash_types::use_kind(hash, value, mover_lumps)
        });
        hash.component(world, entity, hash_types::think);
        hash.component(world, entity, hash_types::pickup);
        hash.component(world, entity, |hash, value: &EntityVisible| {
            hash.bool(value.0)
        });
        hash.component(world, entity, hash_types::speaker);
    }

    hash_dynamic_models(world, &mut hash);
    hash_enemies(world, &mut hash);
    if let Some(movers) = world.get_resource::<MoverIndex>() {
        hash.u64(movers.mover_lumps.len() as u64);
        for &lump in &movers.mover_lumps {
            let entity = world.resource::<Registry>().by_lump[lump].expect("mover entity");
            super::movers::hash::state(
                &mut hash,
                world
                    .get::<super::movers::Mover>(entity)
                    .expect("mover component"),
                &movers.mover_lumps,
            );
        }
    } else {
        hash.u64(0);
    }

    hash.slice(&world.resource::<Occupants>().0, hash_types::occupant);
    hash_types::outbox(&mut hash, world.resource::<Outbox>());
    hash.bool(super::players::movement_locked(world).unwrap_or(false));
    if let Some(mut players) = world.try_query::<(Entity, &super::components::Slot)>() {
        hash.u64(players.iter(world).count() as u64);
        for slot in 0..=u8::MAX {
            let Some(entity) = players
                .iter(world)
                .find_map(|(entity, indexed)| (indexed.0 == slot).then_some(entity))
            else {
                continue;
            };
            hash.u8(slot);
            hash.component(world, entity, hash_types::command);
            hash.component(world, entity, hash_types::walker);
            hash.component(world, entity, hash_types::hitbox);
            hash.component(world, entity, |hash, value: &Knockback| hash.vec3(value.0));
            hash.component(world, entity, |hash, value: &super::players::Noclip| {
                hash.bool(value.0)
            });
            hash.component(world, entity, hash_types::last_tick);
            hash.component(world, entity, hash_types::team);
            hash.component(world, entity, |hash, value: &Health| hash.f32_bits(value.0));
            hash.component(world, entity, |hash, value: &MaxHealth| {
                hash.f32_bits(value.0)
            });
            hash.component(world, entity, |hash, value: &super::players::Armor| {
                hash.f32_bits(value.0)
            });
            hash.component(world, entity, |hash, value: &Damageable| hash.bool(value.0));
            hash.component(world, entity, hash_types::stats);
            hash.component(world, entity, hash_types::inventory);
            hash.component(world, entity, hash_types::weapon_cmd);
            hash.component(world, entity, |hash, value: &Alive| hash.bool(value.0));
        }
    } else {
        hash.u64(0);
    }

    hash.opt(
        world.get_resource::<super::weapons::ShotIds>(),
        |hash, value| hash.u32(value.0),
    );
    hash_shots(world, &mut hash);
    hash.opt(
        world.get_resource::<super::weapons::PendingShots>(),
        |hash, value| hash.slice(&value.0, hash_types::projectile),
    );
    hash.opt(world.get_resource::<BombObjective>(), |hash, value| {
        hash.opt(value.0.as_ref(), hash_types::bomb_state)
    });
    hash_bomb_sites(world, &mut hash);
    hash.opt(world.get_resource::<TimerIds>(), |hash, value| {
        hash.u32(value.0)
    });
    hash_timers(world, &mut hash);
    hash.opt(world.get_resource::<DueTimers>(), |hash, value| {
        hash.slice(&value.0, hash_types::scheduled_timer)
    });
    hash.0
}

fn hash_dynamic_models(world: &World, hash: &mut Fnv) {
    let Some(mut query) =
        world.try_query::<(&DynamicModelId, &Placement, &EntityAssets, &EntityVisible)>()
    else {
        hash.u64(0);
        return;
    };
    let count = query.iter(world).count();
    hash.u64(count as u64);
    let mut previous = None;
    while let Some(id) = query
        .iter(world)
        .filter_map(|(id, _, _, _)| (previous.is_none_or(|old| id.0 > old)).then_some(id.0))
        .min()
    {
        for (current, placement, assets, visible) in query.iter(world) {
            if current.0 == id {
                hash.u32(id);
                hash_types::placement(hash, placement);
                hash_types::assets(hash, assets);
                hash.bool(visible.0);
                break;
            }
        }
        previous = Some(id);
    }
}

fn hash_enemies(world: &World, hash: &mut Fnv) {
    let Some(mut query) = world.try_query::<(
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
    )>() else {
        hash.u64(0);
        return;
    };
    hash.u64(query.iter(world).count() as u64);
    let mut previous = None;
    while let Some(id) = query
        .iter(world)
        .filter_map(|(id, ..)| (previous.is_none_or(|old| id.0 > old)).then_some(id.0))
        .min()
    {
        for (
            current,
            placement,
            hitbox,
            health,
            max_health,
            alive,
            damageable,
            visible,
            assets,
            skin,
        ) in query.iter(world)
        {
            if current.0 == id {
                hash.u32(id);
                hash_types::placement(hash, placement);
                hash_types::hitbox(hash, hitbox);
                hash.f32_bits(health.0);
                hash.f32_bits(max_health.0);
                hash.bool(alive.0);
                hash.bool(damageable.0);
                hash.bool(visible.0);
                hash_types::assets(hash, assets);
                hash.opt(skin.0.as_deref(), Fnv::str);
                break;
            }
        }
        previous = Some(id);
    }
}

fn hash_shots(world: &World, hash: &mut Fnv) {
    let Some(mut query) = world.try_query::<&super::weapons::Shot>() else {
        hash.u64(0);
        return;
    };
    hash.u64(query.iter(world).count() as u64);
    let mut previous = None;
    while let Some(id) = query
        .iter(world)
        .filter_map(|shot| (previous.is_none_or(|old| shot.0.id > old)).then_some(shot.0.id))
        .min()
    {
        for shot in query.iter(world) {
            if shot.0.id == id {
                hash_types::projectile(hash, &shot.0);
                break;
            }
        }
        previous = Some(id);
    }
}

fn hash_bomb_sites(world: &World, hash: &mut Fnv) {
    let Some(mut query) = world.try_query::<(&SiteIndex, &BombSiteComp)>() else {
        hash.u64(0);
        return;
    };
    hash.u64(query.iter(world).count() as u64);
    let mut previous = None;
    while let Some(id) = query
        .iter(world)
        .filter_map(|(index, _)| (previous.is_none_or(|old| index.0 > old)).then_some(index.0))
        .min()
    {
        for (index, site) in query.iter(world) {
            if index.0 == id {
                hash.u8(id);
                hash_types::bomb_site(hash, &site.0);
                break;
            }
        }
        previous = Some(id);
    }
}

fn hash_timers(world: &World, hash: &mut Fnv) {
    let Some(mut query) = world.try_query::<(&TimerId, &ScheduledTimerComp)>() else {
        hash.u64(0);
        return;
    };
    hash.u64(query.iter(world).count() as u64);
    let mut previous = None;
    while let Some(id) = query
        .iter(world)
        .filter_map(|(index, _)| (previous.is_none_or(|old| index.0 > old)).then_some(index.0))
        .min()
    {
        for (index, timer) in query.iter(world) {
            if index.0 == id {
                hash.u32(id);
                hash_types::scheduled_timer(hash, &timer.0);
                break;
            }
        }
        previous = Some(id);
    }
}

#[cfg(test)]
mod tests {
    use super::Fnv;

    #[test]
    fn binary_hash_is_deterministic() {
        let encode = || {
            let mut hash = Fnv::new();
            hash.str("objective");
            hash.slice(&[1_i64, 2, 3], Fnv::i64_ref);
            hash.vec2([12.5, -3.25]);
            hash.0
        };
        assert_eq!(encode(), encode());
    }

    #[test]
    fn signed_zero_has_canonical_float_bits() {
        let mut positive = Fnv::new();
        positive.f32_bits(0.0);
        positive.f64_bits(0.0);
        let mut negative = Fnv::new();
        negative.f32_bits(-0.0);
        negative.f64_bits(-0.0);
        assert_eq!(positive.0, negative.0);
    }
}
