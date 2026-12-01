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
use crate::combat::player::{Player as PlayerView, START_HEALTH, Team};
use crate::movement::player::{PlayerCommand, StepError};
use crate::movement::pmove::{
    CONTENTS_BODY, PmTrace, PmoveState, PmoveTouch, PmoveWorld, PredictedEvent, TouchContext,
};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};

use super::components::{
    Alive, Damageable, Health, Hitbox, Knockback, MaxHealth, Player, PlayerPresence, Slot,
};
use super::movers::{self, MoverWorld};
use super::schedule::{Borrowed, take_predicted};
use super::{BrushModels, logic};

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
pub(super) struct LastTick(pub Option<TickOutcome>);

/// First error of a run, reported to the caller after it.
#[derive(Resource, Default)]
pub(super) struct Fault(pub Option<StepError>);

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct TeamC(pub Team);

#[derive(Component, Clone, Copy, Debug, PartialEq)]
pub(super) struct Armor(pub f32);

#[derive(Component, Clone, Debug, Default, PartialEq)]
pub(super) struct PlayerStats(pub std::collections::BTreeMap<String, i64>);

/// `set_movement_locked`: whether player movement input is frozen by the gametype.
#[derive(Resource, Debug)]
pub(super) struct MovementLock(pub bool);

/// Per-tick published HUD values, by slot.
#[derive(Resource, Debug, Default)]
pub(super) struct HudState(
    pub std::collections::BTreeMap<usize, std::collections::BTreeMap<String, crate::value::Value>>,
);

/// Slot -> entity, sparse and stable.
#[derive(Resource, Debug, Default)]
pub(super) struct SlotIndex(pub Vec<Option<Entity>>);

#[derive(Resource, Debug, Default)]
pub(super) struct HasNoclipPlayers(pub bool);

pub(super) const SLOT_CAPACITY: usize = 64;
pub(super) type SlotOrder = [Option<Entity>; SLOT_CAPACITY];

pub(super) fn init_resources(world: &mut World) {
    world.insert_resource(MovementLock(true));
    world.insert_resource(HudState::default());
    world.insert_resource(SlotIndex::default());
    for (slot, entity) in in_slot_order(world) {
        sync_slot_index(world, usize::from(slot), entity);
    }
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

fn default_walker() -> Walker {
    Walker(WalkPlayer::from_noclip(
        &crate::movement::player::NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: qf_math::ViewAngles::ZERO,
        },
    ))
}

pub(super) fn spawn(world: &mut World, slot: u8, player: WalkPlayer) {
    assert!(
        usize::from(slot) < SLOT_CAPACITY,
        "player slot exceeds supported capacity"
    );
    let origin = player.state.origin;
    let mins = player.state.mins;
    let maxs = player.state.maxs;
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
    refresh_noclip_players(world);
}

pub(super) fn add_roster_player(world: &mut World, team: Team) -> usize {
    if !world.contains_resource::<MovementLock>() {
        world.insert_resource(MovementLock(true));
    }
    if !world.contains_resource::<HudState>() {
        world.insert_resource(HudState::default());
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

pub(super) fn player_count(world: &World) -> usize {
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

pub(super) fn roster_entity(world: &World, slot: usize) -> Option<Entity> {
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

pub(super) fn get_player(world: &World, slot: usize) -> Option<PlayerView> {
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

pub(super) fn with_player_mut<R>(
    world: &mut World,
    slot: usize,
    f: impl FnOnce(&mut PlayerView) -> R,
) -> Option<R> {
    let entity = roster_entity(world, slot)?;
    let mut player = get_player(world, slot)?;
    let previous_team = player.team;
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
    let mut entity_mut = world.entity_mut(entity);
    entity_mut.insert(Noclip(desired_noclip));
    entity_mut.insert((
        TeamC(player.team),
        Alive(player.alive),
        Damageable(damageable),
        Health(player.health),
        MaxHealth(START_HEALTH),
        Armor(player.armor),
        player.inventory,
        PlayerStats(player.stats),
    ));
    if let Some(mut walker) = entity_mut.get_mut::<Walker>() {
        walker.0.state.origin = player.origin;
        walker.0.state.velocity = player.velocity;
        walker.0.view_angles = qf_math::ViewAngles::new(player.pitch, player.yaw, 0.0);
    }
    let hitbox = entity_mut.get::<Walker>().map(|walker| Hitbox {
        origin: walker.0.state.origin,
        mins: walker.0.state.mins,
        maxs: walker.0.state.maxs,
    });
    if let Some(hitbox) = hitbox {
        if let Some(mut existing_hitbox) = entity_mut.get_mut::<Hitbox>() {
            *existing_hitbox = hitbox;
        } else {
            entity_mut.insert(hitbox);
        }
    }
    refresh_noclip_players(world);
    Some(result)
}

pub(super) fn movement_locked(world: &World) -> Option<bool> {
    world.get_resource::<MovementLock>().map(|lock| lock.0)
}

pub(super) fn despawn(world: &mut World, slot: u8) -> bool {
    let removed = entity_of(world, slot).is_some_and(|entity| world.despawn(entity));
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

/// Touch hook run inside `pmove`: thinks and the touch pass for the moving player.
struct TouchHook<'a> {
    world: &'a mut World,
    models: &'a dyn BrushModels,
    slot: u8,
}

impl PmoveTouch for TouchHook<'_> {
    fn touch_triggers(
        &mut self,
        state: &mut PmoveState,
        context: &TouchContext,
        events: &mut Vec<PredictedEvent>,
    ) {
        let world = &mut *self.world;
        world.resource_mut::<Player>().0 = Some(PlayerPresence {
            state: *state,
            context: *context,
            slot: Some(self.slot),
        });
        let swept = logic::swept_bounds(state, context.previous_origin);
        logic::run_thinks(world);
        logic::touch_pass(world, self.models, swept);
        if let Some(player) = world.resource_mut::<Player>().0.take() {
            *state = player.state;
        }
        take_predicted(world, events);
    }
}

const PLAYER_ENTITY_BASE: i32 = 1_000_000;
const TRACE_EPSILON: f32 = 1.0 / 32.0;

#[derive(Clone, Copy)]
struct PlayerBody {
    entity: i32,
    origin: Vec3,
    mins: Vec3,
    maxs: Vec3,
}

struct PlayerWorld<'a> {
    world: &'a dyn PmoveWorld,
    bodies: &'a [Option<PlayerBody>; SLOT_CAPACITY],
}

impl PmoveWorld for PlayerWorld<'_> {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let mut best = self.world.trace(start, mins, maxs, end, mask);
        if mask & CONTENTS_BODY == 0 || (best.fraction == 0.0 && best.entity == 0) {
            return best;
        }
        for body in self.bodies.iter().flatten().copied() {
            let trace = trace_player_body(body, start, mins, maxs, end);
            if trace.all_solid || trace.fraction < best.fraction {
                best = trace;
            } else if trace.start_solid {
                best.start_solid = true;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        let mut contents = self.world.point_contents(point);
        if self
            .bodies
            .iter()
            .flatten()
            .any(|&body| trace_player_body(body, point, Vec3::ZERO, Vec3::ZERO, point).start_solid)
        {
            contents |= CONTENTS_BODY;
        }
        contents
    }

    fn is_player_entity(&self, entity: i32) -> bool {
        entity >= PLAYER_ENTITY_BASE || self.world.is_player_entity(entity)
    }
}

fn player_bodies(
    world: &World,
    slots: &SlotOrder,
    exclude: Entity,
) -> [Option<PlayerBody>; SLOT_CAPACITY] {
    let mut bodies = [None; SLOT_CAPACITY];
    for (slot, entity) in slots.iter().copied().enumerate() {
        let Some(entity) = entity.filter(|entity| *entity != exclude) else {
            continue;
        };
        let (Some(walker), Some(alive)) = (world.get::<Walker>(entity), world.get::<Alive>(entity))
        else {
            continue;
        };
        if !alive.0 || world.get::<Noclip>(entity).is_some_and(|value| value.0) {
            continue;
        }
        bodies[slot] = Some(PlayerBody {
            entity: PLAYER_ENTITY_BASE + slot as i32,
            origin: walker.0.state.origin,
            mins: walker.0.state.mins,
            maxs: walker.0.state.maxs,
        });
    }
    bodies
}
#[derive(Clone, Copy)]
struct CollisionPlane {
    normal: Vec3,
    dist: f32,
}

fn trace_player_body(body: PlayerBody, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
    let world_start = start;
    let world_end = end;
    let offset = (body.mins + body.maxs) * 0.5;
    let low = body.mins - offset;
    let high = body.maxs - offset;
    let start = (start - offset) - body.origin;
    let end = (end - offset) - body.origin;

    let a = high.x;
    let b = high.y;
    let diagonal = (a * a + b * b).sqrt();
    let cos = b / diagonal;
    let sin = a / diagonal;
    let diagonal_dist = a * b / (a * a * cos * cos + b * b * sin * sin).sqrt();
    let planes = [
        CollisionPlane {
            normal: Vec3::X,
            dist: high.x,
        },
        CollisionPlane {
            normal: -Vec3::X,
            dist: -low.x,
        },
        CollisionPlane {
            normal: Vec3::Y,
            dist: high.y,
        },
        CollisionPlane {
            normal: -Vec3::Y,
            dist: -low.y,
        },
        CollisionPlane {
            normal: Vec3::Z,
            dist: high.z,
        },
        CollisionPlane {
            normal: -Vec3::Z,
            dist: -low.z,
        },
        CollisionPlane {
            normal: Vec3::new(cos, sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(-cos, sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(-cos, -sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(cos, -sin, 0.0),
            dist: diagonal_dist,
        },
    ];

    let mut enter_fraction = -1.0;
    let mut leave_fraction = 1.0;
    let mut lead_plane = None;
    let mut get_out = false;
    let mut start_out = false;
    let start_world_support = |plane: CollisionPlane| {
        support_point(start, mins, maxs, plane.normal).dot(plane.normal) - plane.dist
    };
    let end_world_support = |plane: CollisionPlane| {
        support_point(end, mins, maxs, plane.normal).dot(plane.normal) - plane.dist
    };
    for &plane in &planes {
        let d1 = start_world_support(plane);
        let d2 = end_world_support(plane);
        if d2 > 0.0 {
            get_out = true;
        }
        if d1 > 0.0 {
            start_out = true;
        }
        if d1 > 0.0 && d2 >= d1 {
            return PmTrace::miss(world_end);
        }
        if d1 <= 0.0 && d2 <= 0.0 {
            continue;
        }
        let difference = d1 - d2;
        if difference > 0.0 {
            let fraction = (d1 - TRACE_EPSILON) * (1.0 / difference);
            if fraction > enter_fraction {
                enter_fraction = fraction;
                lead_plane = Some(plane.normal);
            }
        } else if difference < 0.0 {
            let fraction = (d1 + TRACE_EPSILON) * (1.0 / difference);
            if fraction < leave_fraction {
                leave_fraction = fraction;
            }
        }
    }

    if !start_out {
        return PmTrace {
            fraction: if get_out { 1.0 } else { 0.0 },
            end_position: if get_out { world_end } else { world_start },
            plane_normal: Vec3::ZERO,
            surface_flags: 0,
            contents: CONTENTS_BODY,
            entity: body.entity,
            start_solid: true,
            all_solid: !get_out,
        };
    }
    if enter_fraction - (1.0 / 1024.0) <= leave_fraction
        && enter_fraction > -1.0
        && enter_fraction < 1.0
    {
        let fraction = enter_fraction.max(0.0);
        return PmTrace {
            fraction,
            end_position: world_start.lerp(world_end, fraction),
            plane_normal: lead_plane.unwrap_or(Vec3::ZERO),
            surface_flags: 0,
            contents: CONTENTS_BODY,
            entity: body.entity,
            start_solid: false,
            all_solid: false,
        };
    }
    PmTrace::miss(world_end)
}

fn support_point(origin: Vec3, mins: Vec3, maxs: Vec3, normal: Vec3) -> Vec3 {
    Vec3::from_fn(|axis| {
        origin[axis]
            + if normal[axis] < 0.0 {
                maxs[axis]
            } else {
                mins[axis]
            }
    })
}

/// Advances noclip players in ascending slot order without an exclusive world borrow.
pub(super) fn step_noclip_players(
    locked: Res<MovementLock>,
    slot_index: Res<SlotIndex>,
    mut fault: ResMut<Fault>,
    mut scratch: Local<Vec<(u8, Entity)>>,
    mut players: Query<(Entity, &Cmd, &Noclip, &mut Walker, &mut LastTick)>,
) {
    let _ = locked.0;
    scratch.clear();
    for (slot, entity) in slot_index.0.iter().copied().enumerate() {
        let Some(entity) = entity else {
            continue;
        };
        if players
            .get(entity)
            .is_ok_and(|(_, _, noclip, _, _)| noclip.0)
        {
            scratch.push((slot as u8, entity));
        }
    }
    if scratch.is_empty() {
        return;
    }
    profiling::scope!("qf-sim::schedule::noclip");
    for &(slot, entity) in scratch.iter() {
        let Ok((_, cmd, _, mut walker, mut last_tick)) = players.get_mut(entity) else {
            continue;
        };
        let _ = slot;
        let mut flier = walker.0.to_noclip();
        let step = flier.step(PlayerCommand {
            forward: cmd.0.forward,
            right: cmd.0.right,
            up: cmd.0.up,
            view_angles: cmd.0.view_angles,
        });
        match step {
            Ok(()) => {
                walker.0.state.origin = flier.position;
                walker.0.state.velocity = Vec3::ZERO;
                walker.0.view_angles = flier.view_angles;
                walker.0.ground_entity = None;
                walker.0.touched.clear();
                last_tick.0 = None;
            }
            Err(error) => {
                fault.0.get_or_insert(error);
            }
        }
    }
}

/// Steps walking players in ascending slot order with a mid-move touch hook.
pub(super) fn step_walking_players(world: &mut World) {
    profiling::scope!("qf-sim::schedule::movement");
    let time_ms = world.resource::<super::components::Level>().time_ms;
    let slots = slot_order(world);
    world.resource_scope(|world, borrowed: Mut<Borrowed>| {
        let (models, collision) = (borrowed.models(), borrowed.world());
        for (slot, entity) in slots
            .iter()
            .copied()
            .enumerate()
            .filter_map(|(slot, entity)| entity.map(|entity| (slot as u8, entity)))
        {
            let Some(mut walker) = world.get::<Walker>(entity).map(|w| w.0.clone()) else {
                continue;
            };
            if world.get::<Noclip>(entity).is_some_and(|n| n.0) {
                continue;
            }
            let poses = {
                let mut cache = world.resource_mut::<movers::MoverPoseCache>();
                cache.bypass_change_detection().refreshed = false;
                std::mem::take(&mut cache.bypass_change_detection().poses)
            };
            let command = world
                .get::<Cmd>(entity)
                .map_or_else(Default::default, |c| c.0);
            let bodies = player_bodies(world, &slots, entity);
            let movers = MoverWorld::new(collision, models, &poses);
            let solid = PlayerWorld {
                world: &movers,
                bodies: &bodies,
            };
            let result = {
                let mut hook = TouchHook {
                    world,
                    models,
                    slot,
                };
                walker.step_with_outcome(&solid, command, Some(&mut hook))
            };
            match result {
                Ok(outcome) => {
                    if world.get_entity(entity).is_ok() {
                        if let Some(mut w) = world.get_mut::<Walker>(entity) {
                            w.0 = walker.clone();
                        }
                        if let Some(mut lt) = world.get_mut::<LastTick>(entity) {
                            lt.0 = Some(outcome);
                        }
                        for &touched in &walker.touched {
                            if solid.is_player_entity(touched) {
                                continue;
                            }
                            if let Ok(lump) = usize::try_from(touched) {
                                movers::touched_by_player(world, lump, time_ms);
                            }
                        }
                    }
                }
                Err(error) => {
                    if let Some(mut w) = world.get_mut::<Walker>(entity) {
                        w.0 = walker;
                    }
                    let fault = &mut world.resource_mut::<Fault>().0;
                    fault.get_or_insert(error);
                }
            }
            {
                let mut cache = world.resource_mut::<movers::MoverPoseCache>();
                if !cache.refreshed {
                    cache.bypass_change_detection().poses = poses;
                }
            }
        }
    });
}

/// Synchronizes ECS hitboxes and damageability from the authoritative walk state.
#[allow(clippy::type_complexity)]
pub(super) fn sync_player_hitboxes(
    mut players: Query<
        (
            &Walker,
            &Alive,
            &Noclip,
            &TeamC,
            &mut Hitbox,
            &mut Damageable,
        ),
        With<Slot>,
    >,
) {
    for (walker, alive, noclip, team, mut hitbox, mut damageable) in &mut players {
        hitbox.origin = walker.0.state.origin;
        hitbox.mins = walker.0.state.mins;
        hitbox.maxs = walker.0.state.maxs;
        damageable.0 = alive.0 && !noclip.0 && !team.0.is_spectator();
    }
}
#[cfg(test)]
mod tests {
    use super::*;

    struct EmptyWorld;

    impl PmoveWorld for EmptyWorld {
        fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
            PmTrace::miss(end)
        }

        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    fn body() -> PlayerBody {
        PlayerBody {
            entity: PLAYER_ENTITY_BASE,
            origin: Vec3::ZERO,
            mins: Vec3::new(-16.0, -16.0, -24.0),
            maxs: Vec3::new(16.0, 16.0, 40.0),
        }
    }

    #[test]
    fn player_body_uses_legacy_octagonal_hull() {
        let hit = trace_player_body(
            body(),
            Vec3::new(0.0, -50.0, 8.0),
            Vec3::ZERO,
            Vec3::ZERO,
            Vec3::new(0.0, 50.0, 8.0),
        );
        assert!(hit.fraction < 1.0);
        assert_eq!(hit.plane_normal, -Vec3::Y);

        let corner = trace_player_body(
            body(),
            Vec3::new(-50.0, -50.0, 8.0),
            Vec3::ZERO,
            Vec3::ZERO,
            Vec3::new(50.0, 50.0, 8.0),
        );
        assert!(corner.fraction < 1.0);
        assert!(
            corner.plane_normal.x.abs() > 0.7 && corner.plane_normal.y.abs() > 0.7,
            "{:?}",
            corner.plane_normal
        );
    }

    #[test]
    fn player_world_blocks_other_bodies_only_for_body_masks() {
        let empty = EmptyWorld;
        let mut bodies = [None; SLOT_CAPACITY];
        bodies[0] = Some(body());
        let world = PlayerWorld {
            world: &empty,
            bodies: &bodies,
        };
        let start = Vec3::new(50.0, 0.0, 8.0);
        let end = Vec3::new(-50.0, 0.0, 8.0);
        let block = world.trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_BODY);
        assert!(block.fraction < 1.0);
        assert_eq!(block.entity, PLAYER_ENTITY_BASE);
        assert!(world.is_player_entity(block.entity));

        assert_eq!(
            world
                .trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_BODY >> 1)
                .fraction,
            1.0
        );
    }
}
