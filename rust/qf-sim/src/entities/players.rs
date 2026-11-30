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
use crate::movement::pmove::{PmoveState, PmoveTouch, PredictedEvent, TouchContext};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};

use super::components::{Player, PlayerPresence, Slot};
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
            let solid = MoverWorld::new(collision, models, movers::poses(world));
            let result = {
                let mut hook = TouchHook { world, models };
                walker.step_with_outcome(&solid, command, Some(&mut hook))
            };
            match result {
                Ok(outcome) => {
                    for &touched in &walker.touched {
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
