use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::movement::player::PlayerCommand;
use crate::movement::pmove::{PmoveState, PmoveTouch, PmoveWorld, PredictedEvent, TouchContext};

use super::super::components::{Alive, Damageable, Hitbox, Level, Player, PlayerPresence, Slot};
use super::super::movers::{self, MoverWorld};
use super::super::schedule::{Borrowed, take_predicted};
use super::super::{BrushModels, logic};
use super::collision::{PlayerWorld, player_bodies};
use super::{Cmd, Fault, LastTick, MovementLock, Noclip, SlotIndex, TeamC, Walker, slot_order};
pub(crate) struct TouchHook<'a> {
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

pub(crate) fn step_noclip_players(
    locked: Res<MovementLock>,
    slot_index: Res<SlotIndex>,
    mut fault: ResMut<Fault>,
    mut scratch: Local<Vec<(u8, Entity)>>,
    mut players: Query<(Entity, &Cmd, &Noclip, &mut Walker, &mut LastTick)>,
) {
    if locked.0 {
        return;
    }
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
                let changed = walker.0.state.origin != flier.position
                    || walker.0.state.velocity != Vec3::ZERO
                    || walker.0.view_angles != flier.view_angles
                    || walker.0.state.view_angles
                        != Vec3::from_array(flier.view_angles.to_entity().to_array())
                    || walker.0.ground_entity.is_some()
                    || !walker.0.touched.is_empty();
                if changed {
                    walker.0.state.origin = flier.position;
                    walker.0.state.velocity = Vec3::ZERO;
                    walker.0.view_angles = flier.view_angles;
                    walker.0.state.view_angles =
                        Vec3::from_array(flier.view_angles.to_entity().to_array());
                    walker.0.ground_entity = None;
                    walker.0.touched.clear();
                }
                if last_tick.0.is_some() {
                    last_tick.0 = None;
                }
            }
            Err(error) => {
                fault.0.get_or_insert(error);
            }
        }
    }
}

/// Steps walking players in ascending slot order with a mid-move touch hook.
pub(crate) fn step_walking_players(world: &mut World) {
    profiling::scope!("qf-sim::schedule::movement");
    let time_ms = world.resource::<Level>().time_ms;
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
                        for &touched in &walker.touched {
                            if solid.is_player_entity(touched) {
                                continue;
                            }
                            if let Ok(lump) = usize::try_from(touched) {
                                movers::touched_by_player(world, lump, time_ms);
                            }
                        }
                        if let Some(mut w) = world.get_mut::<Walker>(entity) {
                            let changed = w.0.state != walker.state
                                || w.0.view_angles != walker.view_angles
                                || w.0.events != walker.events
                                || w.0.touched != walker.touched
                                || w.0.ground_entity != walker.ground_entity;
                            if changed {
                                w.0 = walker;
                            }
                        }
                        if let Some(mut lt) = world.get_mut::<LastTick>(entity) {
                            lt.0 = Some(outcome);
                        }
                    }
                }
                Err(error) => {
                    if let Some(mut w) = world.get_mut::<Walker>(entity) {
                        let changed = w.0.state != walker.state
                            || w.0.view_angles != walker.view_angles
                            || w.0.events != walker.events
                            || w.0.touched != walker.touched
                            || w.0.ground_entity != walker.ground_entity;
                        if changed {
                            w.0 = walker;
                        }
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
pub(crate) fn sync_player_hitboxes(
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
        if hitbox.origin != walker.0.state.origin {
            hitbox.origin = walker.0.state.origin;
        }
        if hitbox.mins != walker.0.state.mins {
            hitbox.mins = walker.0.state.mins;
        }
        if hitbox.maxs != walker.0.state.maxs {
            hitbox.maxs = walker.0.state.maxs;
        }
        let next = alive.0 && !noclip.0 && !team.0.is_spectator();
        if damageable.0 != next {
            damageable.0 = next;
        }
    }
}
