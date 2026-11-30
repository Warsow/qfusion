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
use crate::movement::player::{PlayerCommand, StepError};
use crate::movement::pmove::{
    CONTENTS_BODY, PmTrace, PmoveState, PmoveTouch, PmoveWorld, PredictedEvent, TouchContext,
};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};

use super::components::{Player, PlayerPresence, Slot};
use super::movers::{self, MoverWorld};
use super::schedule::{Borrowed, take_predicted};
use super::weapons::Alive;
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
pub(super) struct Health(pub f32);

#[derive(Component, Clone, Copy, Debug, PartialEq)]
pub(super) struct Armor(pub f32);

#[derive(Component, Clone, Debug, Default, PartialEq)]
pub(super) struct PlayerStats(pub std::collections::BTreeMap<String, i64>);

pub(super) fn spawn(world: &mut World, slot: u8, player: WalkPlayer) {
    match entity_of(world, slot) {
        Some(entity) => {
            world.entity_mut(entity).insert(Walker(player));
        }
        None => {
            world.spawn((
                Slot(slot),
                Cmd::default(),
                Walker(player),
                Noclip::default(),
                LastTick::default(),
                Inventory::default(),
                super::weapons::WeaponCmd::default(),
                super::weapons::Alive(true),
                TeamC(Team::Alpha),
                Health(START_HEALTH),
                Armor(0.0),
                PlayerStats::default(),
            ));
        }
    }
}

pub(super) fn despawn(world: &mut World, slot: u8) -> bool {
    entity_of(world, slot).is_some_and(|entity| world.despawn(entity))
}

pub(super) fn entity_of(world: &mut World, slot: u8) -> Option<Entity> {
    world
        .query::<(Entity, &Slot)>()
        .iter(world)
        .find(|(_, s)| s.0 == slot)
        .map(|(entity, _)| entity)
}

/// Players in ascending slot order.
pub(super) fn in_slot_order(world: &mut World) -> Vec<(u8, Entity)> {
    let mut players: Vec<(u8, Entity)> = world
        .query::<(Entity, &Slot)>()
        .iter(world)
        .map(|(entity, slot)| (slot.0, entity))
        .collect();
    players.sort_unstable_by_key(|&(slot, _)| slot);
    players
}

/// Players in ascending slot order, without needing `&mut World`.
pub(super) fn in_slot_order_ro(world: &World) -> Vec<(u8, Entity)> {
    let Some(mut query) = world.try_query::<(Entity, &Slot)>() else {
        return Vec::new();
    };
    let mut players: Vec<(u8, Entity)> = query
        .iter(world)
        .map(|(entity, slot)| (slot.0, entity))
        .collect();
    players.sort_unstable_by_key(|&(slot, _)| slot);
    players
}

/// Touch hook run inside `pmove`: thinks and the touch pass for the moving player.
struct TouchHook<'a> {
    world: &'a mut World,
    models: &'a dyn BrushModels,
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
    bodies: Vec<PlayerBody>,
}

impl PmoveWorld for PlayerWorld<'_> {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let mut best = self.world.trace(start, mins, maxs, end, mask);
        if mask & CONTENTS_BODY == 0 || (best.fraction == 0.0 && best.entity == 0) {
            return best;
        }
        for &body in &self.bodies {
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

fn player_bodies(world: &mut World) -> Vec<PlayerBody> {
    world
        .query::<(&Slot, &Walker, &Alive, Option<&Noclip>)>()
        .iter(world)
        .filter(|(_, _, alive, noclip)| alive.0 && noclip.is_none_or(|value| !value.0))
        .map(|(slot, walker, _, _)| PlayerBody {
            entity: PLAYER_ENTITY_BASE + i32::from(slot.0),
            origin: walker.0.state.origin,
            mins: walker.0.state.mins,
            maxs: walker.0.state.maxs,
        })
        .collect()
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
        let world = PlayerWorld {
            world: &empty,
            bodies: vec![body()],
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

/// The `Movement` system: every player moves once, in slot order.
pub(super) fn movement(world: &mut World) {
    profiling::scope!("qf-sim::schedule::movement");
    let time_ms = world.resource::<super::components::Level>().time_ms;
    let players = in_slot_order(world);
    world.resource_scope(|world, borrowed: Mut<Borrowed>| {
        let (models, collision) = (borrowed.models(), borrowed.world());
        for (_, entity) in players {
            let Some(Walker(mut walker)) = world.entity_mut(entity).take::<Walker>() else {
                continue;
            };
            let command = world
                .get::<Cmd>(entity)
                .map_or_else(Default::default, |c| c.0);
            if world.get::<Noclip>(entity).is_some_and(|n| n.0) {
                let mut flier = walker.to_noclip();
                let step = flier.step(PlayerCommand {
                    forward: command.forward,
                    right: command.right,
                    up: command.up,
                    view_angles: command.view_angles,
                });
                match step {
                    Ok(()) => {
                        walker.state.origin = flier.position;
                        walker.state.velocity = Vec3::ZERO;
                        walker.view_angles = flier.view_angles;
                        walker.ground_entity = None;
                        walker.touched.clear();
                        world
                            .entity_mut(entity)
                            .insert((Walker(walker), LastTick(None)));
                    }
                    Err(error) => {
                        world.entity_mut(entity).insert(Walker(walker));
                        world.resource_mut::<Fault>().0.get_or_insert(error);
                    }
                }
                continue;
            }
            let bodies = player_bodies(world);
            let movers = MoverWorld::new(collision, models, movers::poses(world));
            let solid = PlayerWorld {
                world: &movers,
                bodies,
            };
            let result = {
                let mut hook = TouchHook { world, models };
                walker.step_with_outcome(&solid, command, Some(&mut hook))
            };
            match result {
                Ok(outcome) => {
                    for &touched in &walker.touched {
                        if solid.is_player_entity(touched) {
                            continue;
                        }
                        if let Ok(lump) = usize::try_from(touched) {
                            movers::touched_by_player(world, lump, time_ms);
                        }
                    }
                    world
                        .entity_mut(entity)
                        .insert((Walker(walker), LastTick(Some(outcome))));
                }
                Err(error) => {
                    world.entity_mut(entity).insert(Walker(walker));
                    let fault = &mut world.resource_mut::<Fault>().0;
                    fault.get_or_insert(error);
                }
            }
        }
    });
}
