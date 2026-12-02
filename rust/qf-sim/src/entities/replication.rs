use std::collections::{BTreeMap, VecDeque};

use bevy_ecs::prelude::*;

use super::components::{
    Alive, EntityAssets, EntitySkin, EntityVisible, Health, Level, Placement, Registry, Slot,
};
use super::movers;
use super::players::{Armor, Noclip, TeamC, Walker};
use super::weapons::{Shot, WeaponCmd};
use crate::combat::{Inventory, WeaponId};
use crate::entities::{DynamicModelView, MoverPose};
use crate::movement::pmove::PmoveState;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum NetKey {
    Player(u8),
    Mover(u16),
    LumpVisible(u16),
    Projectile(u32),
    DynamicModel(u32),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NetScope {
    Global,
    OwnerOnly(u8),
    GlobalAndOwner,
}

#[derive(Clone, Debug, PartialEq)]
pub struct NetPlayerRep {
    pub slot: u8,
    pub team: crate::combat::player::Team,
    pub alive: bool,
    pub noclip: bool,
    pub health: f32,
    pub armor: f32,
    pub pmove: PmoveState,
    pub view_angles: qf_math::ViewAngles,
    pub teleport_seq: u8,
    pub firing_laser: bool,
    pub last_fired_weapon: Option<WeaponId>,
    pub inventory: Inventory,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct ReplicationDelta {
    pub server_tick: u32,
    pub base_tick: Option<u32>,
    pub players: Vec<NetPlayerRep>,
    pub removed_players: Vec<u8>,
    pub movers: Vec<MoverPose>,
    pub projectiles: Vec<crate::combat::Projectile>,
    pub removed_projectiles: Vec<u32>,
    pub lump_visibility: Vec<(u16, bool)>,
    pub dynamic_models: Vec<DynamicModelView>,
    pub removed_dynamic_models: Vec<u32>,
}

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct NetEntity {
    pub key: NetKey,
    pub scope: NetScope,
}

#[derive(Component, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct NetDirty {
    pub changed_tick: u32,
}

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct TeleportSeq(pub u8);

#[derive(Component, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct FiringLaser(pub bool);

#[derive(Component, Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) struct LastFiredWeapon(pub Option<WeaponId>);

#[derive(Component, Clone, Debug)]
pub(super) struct LumpVisibilityProjection {
    pub lump_index: u16,
    pub visible: bool,
}

#[derive(Component, Clone, Debug)]
pub(super) struct MoverProjection {
    pub lump_index: u16,
    pub pose: MoverPose,
    pub active: bool,
}

/// Compatibility sink for gameplay paths that still report a despawn directly.
///
/// Replication tombstones are derived atomically from the committed projection during
/// publication, so this log is deliberately not read by baseline or delta collection.
#[derive(Resource, Default)]
pub(super) struct NetDespawnLog(pub Vec<(u32, NetKey)>);

/// Coherent immutable replication state at the latest published tick boundary.
#[derive(Resource, Clone, Debug, Default)]
pub(super) struct PublishedReplication {
    pub published_tick: u32,
    pub exhausted: bool,
    pub players: BTreeMap<u8, (NetPlayerRep, u32)>,
    pub movers: BTreeMap<u16, (MoverPose, u32)>,
    pub lump_visibility: BTreeMap<u16, (bool, u32)>,
    pub projectiles: BTreeMap<u32, (crate::combat::Projectile, u32)>,
    pub dynamic_models: BTreeMap<u32, (DynamicModelView, u32)>,
    pub tombstones: VecDeque<(u32, NetKey)>,
}

#[derive(Clone, Debug, Default)]
struct LiveReplication {
    players: BTreeMap<u8, NetPlayerRep>,
    movers: BTreeMap<u16, MoverPose>,
    lump_visibility: BTreeMap<u16, bool>,
    projectiles: BTreeMap<u32, crate::combat::Projectile>,
    dynamic_models: BTreeMap<u32, DynamicModelView>,
}

pub(super) fn record_despawn(world: &mut World, _key: NetKey) {
    // Despawns are observed by the next atomic projection commit.
    let _ = world;
}

pub(super) fn latch_epoch(world: &mut World) {
    if world.resource::<Level>().tick <= u64::from(u32::MAX) {
        return;
    }
    let mut published = world.resource_mut::<PublishedReplication>();
    published.exhausted = true;
    published.tombstones.clear();
    world.resource_mut::<NetDespawnLog>().0.clear();
}

pub(super) fn initialize_player(world: &mut World, entity: Entity, slot: u8) {
    let mut entity = world.entity_mut(entity);
    if !entity.contains::<NetEntity>() {
        entity.insert(NetEntity {
            key: NetKey::Player(slot),
            scope: NetScope::GlobalAndOwner,
        });
    }
    if !entity.contains::<NetDirty>() {
        entity.insert(NetDirty::default());
    }
    if !entity.contains::<TeleportSeq>() {
        entity.insert(TeleportSeq(0));
    }
    if !entity.contains::<FiringLaser>() {
        entity.insert(FiringLaser::default());
    }
    if !entity.contains::<LastFiredWeapon>() {
        entity.insert(LastFiredWeapon::default());
    }
}

pub(super) fn stamp_projections(world: &mut World) {
    let lump_projections: Vec<_> = {
        let mut query = world.query::<(Entity, &LumpVisibilityProjection)>();
        query
            .iter(world)
            .map(|(entity, value)| (entity, value.clone()))
            .collect()
    };
    for (entity, projection) in lump_projections {
        let visible = current_lump_visibility(world, projection.lump_index);
        if projection.visible != visible
            && let Some(mut value) = world.get_mut::<LumpVisibilityProjection>(entity)
        {
            value.visible = visible;
        }
    }
    let poses: BTreeMap<usize, MoverPose> = world
        .resource::<movers::MoverPoseCache>()
        .poses
        .iter()
        .cloned()
        .map(|pose| (pose.entity, pose))
        .collect();
    let mover_projections: Vec<_> = {
        let mut query = world.query::<(Entity, &MoverProjection)>();
        query
            .iter(world)
            .map(|(entity, value)| (entity, value.clone()))
            .collect()
    };
    for (entity, projection) in mover_projections {
        let next_pose = poses.get(&usize::from(projection.lump_index));
        let next_active = next_pose.is_some();
        let pose_changed = next_pose.is_some_and(|pose| projection.pose != *pose);
        if (projection.active != next_active || pose_changed)
            && let Some(mut value) = world.get_mut::<MoverProjection>(entity)
        {
            value.active = next_active;
            if let Some(pose) = next_pose {
                value.pose = *pose;
            }
        }
    }
}

fn player(world: &World, entity: Entity, slot: u8) -> Option<NetPlayerRep> {
    let walker = world.get::<Walker>(entity)?;
    Some(NetPlayerRep {
        slot,
        team: world.get::<TeamC>(entity)?.0,
        alive: world.get::<Alive>(entity)?.0,
        noclip: world.get::<Noclip>(entity).is_some_and(|value| value.0),
        health: world.get::<Health>(entity)?.0,
        armor: world.get::<Armor>(entity)?.0,
        pmove: walker.0.state,
        view_angles: walker.0.view_angles,
        teleport_seq: world.get::<TeleportSeq>(entity).map_or(0, |seq| seq.0),
        firing_laser: world
            .get::<FiringLaser>(entity)
            .is_some_and(|value| value.0)
            && laser_eligible(world, entity),
        last_fired_weapon: world
            .get::<LastFiredWeapon>(entity)
            .and_then(|value| value.0),
        inventory: world.get::<Inventory>(entity)?.clone(),
    })
}

fn laser_eligible(world: &World, entity: Entity) -> bool {
    let laser = WeaponId::Lasergun;
    world.get::<Alive>(entity).is_some_and(|alive| alive.0)
        && !world.get::<Noclip>(entity).is_some_and(|noclip| noclip.0)
        && world
            .get::<WeaponCmd>(entity)
            .is_some_and(|command| command.0.fire)
        && world.get::<Inventory>(entity).is_some_and(|inventory| {
            inventory.selected() == Some(laser)
                && inventory.pending().is_none()
                && matches!(
                    inventory.state(),
                    crate::combat::inventory::WeaponState::Ready
                        | crate::combat::inventory::WeaponState::Firing
                )
                && inventory.has_ammo(laser)
        })
}

fn dynamic_model(
    id: u32,
    placement: &Placement,
    assets: &EntityAssets,
    skin: Option<&EntitySkin>,
) -> DynamicModelView {
    DynamicModelView {
        id,
        origin: placement.origin,
        yaw_degrees: placement.angles[1],
        models: assets.models.clone(),
        skin: skin.and_then(|skin| skin.0.clone()),
    }
}

fn current_lump_visibility(world: &World, id: u16) -> bool {
    let Some(entity) = world
        .resource::<Registry>()
        .by_lump
        .get(usize::from(id))
        .copied()
        .flatten()
    else {
        return false;
    };
    (world.get::<EntityAssets>(entity).is_some() || world.get::<movers::Mover>(entity).is_some())
        && world
            .get::<EntityVisible>(entity)
            .is_none_or(|visible| visible.0)
        && world
            .get::<movers::Mover>(entity)
            .is_none_or(|mover| mover.active)
}

fn live_replication(world: &World) -> LiveReplication {
    let mut live = LiveReplication::default();
    if let Some(mut query) = world.try_query::<(Entity, &Slot)>() {
        for (entity, slot) in query.iter(world) {
            if let Some(value) = player(world, entity, slot.0) {
                live.players.insert(slot.0, value);
            }
        }
    }
    for pose in &world.resource::<movers::MoverPoseCache>().poses {
        if let Ok(id) = u16::try_from(pose.entity) {
            live.movers.insert(id, *pose);
        }
    }
    if let Some(mut query) = world.try_query::<&Shot>() {
        for shot in query.iter(world) {
            live.projectiles.insert(shot.0.id, shot.0.clone());
        }
    }
    if let Some(mut query) = world.try_query::<&LumpVisibilityProjection>() {
        for projection in query.iter(world) {
            live.lump_visibility.insert(
                projection.lump_index,
                current_lump_visibility(world, projection.lump_index),
            );
        }
    }
    if let Some(mut query) = world.try_query::<(
        &super::components::DynamicModelId,
        &Placement,
        &EntityAssets,
        &EntityVisible,
        Option<&EntitySkin>,
    )>() {
        for (id, placement, assets, visible, skin) in query.iter(world) {
            if visible.0 {
                live.dynamic_models
                    .insert(id.0, dynamic_model(id.0, placement, assets, skin));
            }
        }
    }
    live
}

fn reconcile<K, V>(
    published: &mut BTreeMap<K, (V, u32)>,
    live: BTreeMap<K, V>,
    tick: u32,
    to_key: impl Fn(K) -> NetKey,
    tombstones: &mut VecDeque<(u32, NetKey)>,
    changed: &mut Vec<NetKey>,
) where
    K: Clone + Copy + Ord,
    V: Clone + PartialEq,
{
    let removed: Vec<K> = published
        .keys()
        .filter(|key| !live.contains_key(key))
        .copied()
        .collect();
    for key in removed {
        published.remove(&key);
        tombstones.push_back((tick, to_key(key)));
    }
    for (key, value) in live {
        match published.get_mut(&key) {
            Some((old_value, changed_tick)) if *old_value != value => {
                *old_value = value;
                *changed_tick = tick;
                changed.push(to_key(key));
            }
            Some(_) => {}
            None => {
                published.insert(key, (value, tick));
                changed.push(to_key(key));
            }
        }
    }
}

fn prune_tombstones(published: &mut PublishedReplication) {
    published
        .tombstones
        .retain(|(tick, _)| published.published_tick.saturating_sub(*tick) <= 256);
}

fn stamp_dirty(world: &mut World, keys: &[NetKey], tick: u32) {
    let matching: Vec<Entity> = {
        let mut query = world.query::<(Entity, &NetEntity)>();
        query
            .iter(world)
            .filter_map(|(entity, net)| keys.contains(&net.key).then_some(entity))
            .collect()
    };
    for entity in matching {
        if let Some(mut dirty) = world.get_mut::<NetDirty>(entity) {
            dirty.changed_tick = tick;
        }
    }
}

pub(super) fn initialize_published_replication(world: &mut World) {
    let live = live_replication(world);
    {
        let mut published = world.resource_mut::<PublishedReplication>();
        *published = PublishedReplication {
            published_tick: 0,
            players: live
                .players
                .into_iter()
                .map(|(key, value)| (key, (value, 0)))
                .collect(),
            movers: live
                .movers
                .into_iter()
                .map(|(key, value)| (key, (value, 0)))
                .collect(),
            lump_visibility: live
                .lump_visibility
                .into_iter()
                .map(|(key, value)| (key, (value, 0)))
                .collect(),
            projectiles: live
                .projectiles
                .into_iter()
                .map(|(key, value)| (key, (value, 0)))
                .collect(),
            dynamic_models: live
                .dynamic_models
                .into_iter()
                .map(|(key, value)| (key, (value, 0)))
                .collect(),
            ..Default::default()
        };
    }
    let keys: Vec<_> = world
        .resource::<PublishedReplication>()
        .players
        .keys()
        .copied()
        .map(NetKey::Player)
        .chain(
            world
                .resource::<PublishedReplication>()
                .movers
                .keys()
                .copied()
                .map(NetKey::Mover),
        )
        .chain(
            world
                .resource::<PublishedReplication>()
                .lump_visibility
                .keys()
                .copied()
                .map(NetKey::LumpVisible),
        )
        .chain(
            world
                .resource::<PublishedReplication>()
                .projectiles
                .keys()
                .copied()
                .map(NetKey::Projectile),
        )
        .chain(
            world
                .resource::<PublishedReplication>()
                .dynamic_models
                .keys()
                .copied()
                .map(NetKey::DynamicModel),
        )
        .collect();
    stamp_dirty(world, &keys, 0);
}

/// Atomically advances the published projection only at a real tick boundary.
pub(super) fn commit_published_replication(world: &mut World) {
    let level_tick = world.resource::<Level>().tick;
    if level_tick > u64::from(u32::MAX) {
        latch_epoch(world);
        return;
    }
    let tick = level_tick as u32;
    if tick <= world.resource::<PublishedReplication>().published_tick {
        return;
    }
    let live = live_replication(world);
    let mut changed = Vec::new();
    {
        let mut published = world.resource_mut::<PublishedReplication>();
        let mut tombstones = std::mem::take(&mut published.tombstones);
        reconcile(
            &mut published.players,
            live.players,
            tick,
            NetKey::Player,
            &mut tombstones,
            &mut changed,
        );
        reconcile(
            &mut published.movers,
            live.movers,
            tick,
            NetKey::Mover,
            &mut tombstones,
            &mut changed,
        );
        reconcile(
            &mut published.lump_visibility,
            live.lump_visibility,
            tick,
            NetKey::LumpVisible,
            &mut tombstones,
            &mut changed,
        );
        reconcile(
            &mut published.projectiles,
            live.projectiles,
            tick,
            NetKey::Projectile,
            &mut tombstones,
            &mut changed,
        );
        reconcile(
            &mut published.dynamic_models,
            live.dynamic_models,
            tick,
            NetKey::DynamicModel,
            &mut tombstones,
            &mut changed,
        );
        published.tombstones = tombstones;
        published.published_tick = tick;
        prune_tombstones(&mut published);
    }
    world.resource_mut::<NetDespawnLog>().0.clear();
    stamp_dirty(world, &changed, tick);
}

fn live_fallback(world: &World) -> ReplicationDelta {
    let live = live_replication(world);
    ReplicationDelta {
        server_tick: world.resource::<Level>().tick as u32,
        players: live.players.into_values().collect(),
        movers: live.movers.into_values().collect(),
        projectiles: live.projectiles.into_values().collect(),
        lump_visibility: live.lump_visibility.into_iter().collect(),
        dynamic_models: live.dynamic_models.into_values().collect(),
        ..Default::default()
    }
}

pub(super) fn baseline(world: &World) -> ReplicationDelta {
    let published = world.resource::<PublishedReplication>();
    if published.exhausted {
        return live_fallback(world);
    }
    ReplicationDelta {
        server_tick: published.published_tick,
        players: published
            .players
            .values()
            .map(|(value, _)| value.clone())
            .collect(),
        movers: published.movers.values().map(|(value, _)| *value).collect(),
        projectiles: published
            .projectiles
            .values()
            .map(|(value, _)| value.clone())
            .collect(),
        lump_visibility: published
            .lump_visibility
            .iter()
            .map(|(&key, (value, _))| (key, *value))
            .collect(),
        dynamic_models: published
            .dynamic_models
            .values()
            .map(|(value, _)| value.clone())
            .collect(),
        ..Default::default()
    }
}

pub(super) fn delta(world: &World, ack_tick: u32) -> Option<ReplicationDelta> {
    let published = world.resource::<PublishedReplication>();
    if published.exhausted
        || ack_tick > published.published_tick
        || published.published_tick - ack_tick > 256
    {
        return None;
    }
    let mut result = ReplicationDelta {
        server_tick: published.published_tick,
        base_tick: Some(ack_tick),
        ..Default::default()
    };
    if ack_tick == published.published_tick {
        return Some(result);
    }
    result.players.extend(
        published
            .players
            .values()
            .filter(|(_, tick)| *tick > ack_tick)
            .map(|(value, _)| value.clone()),
    );
    result.movers.extend(
        published
            .movers
            .values()
            .filter(|(_, tick)| *tick > ack_tick)
            .map(|(value, _)| *value),
    );
    result.lump_visibility.extend(
        published
            .lump_visibility
            .iter()
            .filter(|(_, (_, tick))| *tick > ack_tick)
            .map(|(&key, (value, _))| (key, *value)),
    );
    result.projectiles.extend(
        published
            .projectiles
            .values()
            .filter(|(_, tick)| *tick > ack_tick)
            .map(|(value, _)| value.clone()),
    );
    result.dynamic_models.extend(
        published
            .dynamic_models
            .values()
            .filter(|(_, tick)| *tick > ack_tick)
            .map(|(value, _)| value.clone()),
    );
    for &(_tick, key) in published
        .tombstones
        .iter()
        .filter(|(tick, _)| *tick > ack_tick)
    {
        match key {
            NetKey::Player(slot) if !published.players.contains_key(&slot) => {
                result.removed_players.push(slot)
            }
            NetKey::Projectile(id) if !published.projectiles.contains_key(&id) => {
                result.removed_projectiles.push(id)
            }
            NetKey::DynamicModel(id) if !published.dynamic_models.contains_key(&id) => {
                result.removed_dynamic_models.push(id)
            }
            _ => {}
        }
    }
    result.players.sort_unstable_by_key(|value| value.slot);
    result.removed_players.sort_unstable();
    result.removed_players.dedup();
    result.movers.sort_unstable_by_key(|value| value.entity);
    result.projectiles.sort_unstable_by_key(|value| value.id);
    result.removed_projectiles.sort_unstable();
    result.removed_projectiles.dedup();
    result.lump_visibility.sort_unstable_by_key(|(id, _)| *id);
    result.dynamic_models.sort_unstable_by_key(|value| value.id);
    result.removed_dynamic_models.sort_unstable();
    result.removed_dynamic_models.dedup();
    Some(result)
}
