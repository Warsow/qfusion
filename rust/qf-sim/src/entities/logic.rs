//! Systems of the entity world: touch search, thinks, `G_UseTargets`, teleporting
//! and telefragging. All of it runs on plain `&mut World` so the order of
//! execution is explicit and deterministic.

use bevy_ecs::prelude::*;
use qf_math::{Angles, Bounds, Vec3};

use crate::movement::pmove::{
    PMF_JUMPPAD_TIME, PMF_ON_GROUND, PMF_TIME_TELEPORT, PMF_WALLJUMPCOUNT, PmEvent, PmType,
    PmoveState, PredictedEvent, TouchContext,
};

use super::components::{
    Enabled, Level, Links, LumpIndex, Occupants, Outbox, PendingTouches, Placement, Player,
    SpeakerComp, Think, ThinkKind, Timing, TouchKind, UseKind, Volume,
};
use super::parse::seconds_to_ms;
use super::{BrushModels, Destination, TriggerEvent, Victim};

type TouchQuery = (
    Entity,
    &'static LumpIndex,
    &'static Volume,
    &'static Enabled,
);

#[derive(Resource)]
pub(super) struct LogicQueries {
    thinks: QueryState<(Entity, &'static Think, Option<&'static LumpIndex>)>,
    touches: QueryState<TouchQuery, With<TouchKind>>,
    due_scratch: Vec<(i64, usize, u64, Entity, ThinkKind)>,
    touch_scratch: Vec<(usize, Entity)>,
}

pub(super) fn install(world: &mut World) {
    let thinks = QueryState::new(world);
    let touches = QueryState::new(world);
    world.insert_resource(LogicQueries {
        thinks,
        touches,
        due_scratch: Vec::new(),
        touch_scratch: Vec::new(),
    });
}

fn emit(world: &mut World, event: TriggerEvent) {
    world.resource_mut::<Outbox>().events.push(event);
}

fn now(world: &World) -> i64 {
    world.resource::<Level>().time_ms
}

fn lump_of(world: &World, entity: Entity) -> usize {
    world.get::<LumpIndex>(entity).map_or(usize::MAX, |l| l.0)
}

fn exists(world: &World, entity: Entity) -> bool {
    world.get_entity(entity).is_ok()
}

/// Live entities whose `targetname` matches, in lump order (`G_Find`).
fn find_by_targetname(world: &mut World, name: &str) -> Vec<Entity> {
    let mut query = world.query::<(Entity, &LumpIndex, &Links)>();
    let mut found: Vec<(usize, Entity)> = query
        .iter(world)
        .filter(|(_, _, links)| {
            links
                .targetname
                .as_deref()
                .is_some_and(|candidate| candidate.eq_ignore_ascii_case(name))
        })
        .map(|(entity, lump, _)| (lump.0, entity))
        .collect();
    found.sort_unstable();
    found.into_iter().map(|(_, entity)| entity).collect()
}

/// `G_TriggerWait` (non-race): true when the entity may fire now.
fn trigger_wait(world: &mut World, entity: Entity, time_ms: i64) -> bool {
    let Some(mut timing) = world.get_mut::<Timing>(entity) else {
        return true;
    };
    if timing.ready_after >= time_ms {
        return false;
    }
    timing.ready_after = time_ms + seconds_to_ms(timing.wait_s);
    true
}

/// `G_UseTargets`.
pub(super) fn use_targets(world: &mut World, source: Entity) {
    let Some(links) = world.get::<Links>(source).cloned() else {
        return;
    };
    let lump = lump_of(world, source);
    let time_ms = now(world);

    if links.delay_ms != 0 {
        world.spawn((
            LumpIndex(lump),
            Links {
                targetname: None,
                delay_ms: 0,
                ..links
            },
            Think {
                due_ms: time_ms + links.delay_ms,
                kind: ThinkKind::DelayedUse,
            },
        ));
        return;
    }

    if let Some(text) = links.message.filter(|text| !text.is_empty()) {
        emit(world, TriggerEvent::Message { entity: lump, text });
    }

    if let Some(name) = &links.killtarget {
        for victim in find_by_targetname(world, name) {
            world.despawn(victim);
        }
        if !exists(world, source) {
            return;
        }
    }

    if let Some(name) = &links.target {
        for target in find_by_targetname(world, name) {
            if target == source || world.get::<UseKind>(target).is_none() {
                continue;
            }
            let target_lump = lump_of(world, target);
            emit(
                world,
                TriggerEvent::Used {
                    source: lump,
                    target: target_lump,
                },
            );
            use_entity(world, target);
            if !exists(world, source) {
                return;
            }
        }
    }
}

/// `multi_trigger`.
fn multi_trigger(world: &mut World, entity: Entity) {
    let time_ms = now(world);
    if !trigger_wait(world, entity, time_ms) {
        return;
    }
    use_targets(world, entity);
    let wait_s = world.get::<Timing>(entity).map_or(0.0, |t| t.wait_s);
    if wait_s <= 0.0 {
        world.despawn(entity);
    }
}

/// Runs the entity's `use` callback.
pub(super) fn use_entity(world: &mut World, entity: Entity) {
    let Some(kind) = world.get::<UseKind>(entity).copied() else {
        return;
    };
    let lump = lump_of(world, entity);
    match kind {
        UseKind::Multi => multi_trigger(world, entity),
        UseKind::Mover(index) => super::movers::use_mover(world, index),
        UseKind::Speaker => {
            let activator_origin = world
                .resource::<Player>()
                .0
                .as_ref()
                .map(|player| player.state.origin);
            let event = world
                .get_mut::<SpeakerComp>(entity)
                .map(|mut speaker| speaker.0.trigger(activator_origin));
            if let Some(event) = event {
                world.resource_mut::<Outbox>().sounds.push(event);
            }
        }
        UseKind::Enable => {
            if let Some(mut enabled) = world.get_mut::<Enabled>(entity) {
                enabled.0 = true;
            }
            world.entity_mut(entity).insert(UseKind::Multi);
        }
        UseKind::Relay => use_targets(world, entity),
        UseKind::Delay { wait_s } => {
            let due_ms = now(world) + seconds_to_ms(wait_s);
            world.entity_mut(entity).insert(Think {
                due_ms,
                kind: ThinkKind::Delay,
            });
        }
        UseKind::Kill => {
            if let Some(player) = world.resource::<Player>().0 {
                emit(
                    world,
                    TriggerEvent::Kill {
                        entity: lump,
                        victim: player.slot,
                    },
                );
            }
        }
        UseKind::Teleporter { spectator_only } => target_teleporter(world, entity, spectator_only),
        UseKind::Counter { remaining, silent } => {
            if remaining == 0 {
                return;
            }
            let remaining = remaining - 1;
            world
                .entity_mut(entity)
                .insert(UseKind::Counter { remaining, silent });
            if remaining != 0 {
                if !silent {
                    emit(
                        world,
                        TriggerEvent::Message {
                            entity: lump,
                            text: format!("{remaining} more to go..."),
                        },
                    );
                }
                return;
            }
            if !silent {
                emit(
                    world,
                    TriggerEvent::Message {
                        entity: lump,
                        text: "Sequence completed!".to_owned(),
                    },
                );
            }
            multi_trigger(world, entity);
        }
        UseKind::HurtToggle => {
            if let Some(mut enabled) = world.get_mut::<Enabled>(entity) {
                enabled.0 = !enabled.0;
            }
        }
        UseKind::Print { silent } => {
            let text = world.get::<Links>(entity).and_then(|l| l.message.clone());
            if let Some(text) = text.filter(|t| !silent && !t.is_empty()) {
                emit(world, TriggerEvent::Message { entity: lump, text });
            }
        }
        UseKind::Killbox => {
            let Some(volume) = world.get::<Volume>(entity).copied() else {
                return;
            };
            let b = Bounds::at(volume.origin, volume.mins, volume.maxs);
            kill_box(world, lump, b.mins, b.maxs, true);
        }
    }
}

/// `target_teleporter_use`: sends the player to the first matching destination.
fn target_teleporter(world: &mut World, entity: Entity, spectator_only: bool) {
    let Some(player) = world.resource::<Player>().0 else {
        return;
    };
    if player.state.pm_type > PmType::Spectator {
        return;
    }
    if spectator_only && player.state.pm_type != PmType::Spectator {
        return;
    }
    let Some(target) = world
        .get::<Links>(entity)
        .and_then(|links| links.target.clone())
    else {
        return;
    };
    let Some(destination) = find_by_targetname(world, &target)
        .into_iter()
        .find_map(|found| world.get::<Placement>(found).copied())
    else {
        return;
    };
    let lump = lump_of(world, entity);
    teleport_local(
        world,
        lump,
        Destination {
            origin: destination.origin,
            angles: destination.angles,
        },
    );
}

/// `G_TeleportPlayer` for the local player, followed by `KillBox`.
fn teleport_local(world: &mut World, lump: usize, destination: Destination) {
    let Some(mut player) = world.resource::<Player>().0 else {
        return;
    };
    let player_slot = player.slot;
    let origin = player.state.origin;
    let velocity = teleport_player(&mut player.state, &player.context, &destination);
    let bounds = absolute_box(&player.state);
    world.resource_mut::<Player>().0 = Some(player);
    if let Some(slot) = player_slot
        && let Some(entity) = super::players::entity_of(world, slot)
        && let Some(mut seq) = world.get_mut::<super::replication::TeleportSeq>(entity)
    {
        seq.0 = seq.0.wrapping_add(1);
    }
    emit(
        world,
        TriggerEvent::Teleport {
            entity: lump,
            actor: player_slot,
            origin,
            destination,
            velocity,
        },
    );
    kill_box(world, lump, bounds.mins, bounds.maxs, false);
}
/// `G_TeleportPlayer` for the movement state; returns the new velocity.
fn teleport_player(
    state: &mut PmoveState,
    context: &TouchContext,
    destination: &Destination,
) -> Vec3 {
    // Racesow behaviour: only the horizontal speed before the move is kept.
    let speed = context.previous_velocity.length_xy();
    let forward = Angles::from_array(destination.angles.to_array())
        .to_vectors()
        .forward;
    state.velocity = forward * speed;
    state.view_angles = destination.angles;
    state.origin = destination.origin;
    state.flags |= PMF_TIME_TELEPORT;
    state.pm_time = 1;
    state.velocity
}

fn absolute_box(state: &PmoveState) -> Bounds {
    Bounds::at(state.origin, state.mins, state.maxs)
}

/// `KillBox`: every other solid player inside the box is telefragged. Touching
/// faces do not count. `include_player` also reports the local player.
fn kill_box(world: &mut World, source: usize, mins: Vec3, maxs: Vec3, include_player: bool) {
    let kill_bounds = Bounds::new(mins, maxs);
    let active_slot = world.resource::<Player>().0.and_then(|player| player.slot);
    let mut victims = Vec::new();
    {
        let mut query = world.query::<(
            &super::components::Slot,
            &super::components::Alive,
            &super::players::TeamC,
            &super::components::Hitbox,
        )>();
        let mut slots: Vec<_> = query
            .iter(world)
            .filter(|(slot, alive, team, hitbox)| {
                alive.0
                    && !team.0.is_spectator()
                    && (include_player || active_slot != Some(slot.0))
                    && kill_bounds.overlaps_open(&Bounds::at(
                        hitbox.origin,
                        hitbox.mins,
                        hitbox.maxs,
                    ))
            })
            .map(|(slot, _, _, _)| slot.0)
            .collect();
        slots.sort_unstable();
        victims.extend(slots.into_iter().map(Victim::Slot));
    }
    if include_player
        && active_slot.is_none()
        && let Some(player) = world.resource::<Player>().0
        && kill_bounds.overlaps_open(&absolute_box(&player.state))
    {
        victims.push(Victim::Player);
    }
    victims.extend(
        world
            .resource::<Occupants>()
            .0
            .iter()
            .filter(|occupant| {
                kill_bounds.overlaps_open(&Bounds::at(
                    occupant.origin,
                    occupant.mins,
                    occupant.maxs,
                ))
            })
            .map(|occupant| Victim::Occupant(occupant.id)),
    );
    for victim in victims {
        emit(
            world,
            TriggerEvent::Telefrag {
                entity: source,
                victim,
            },
        );
    }
}
/// Runs due thinks in (time, lump, entity) order.
pub(super) fn run_thinks(world: &mut World) {
    let time_ms = now(world);
    let mut due = world.resource_scope(|world, mut queries: Mut<LogicQueries>| {
        let mut due = std::mem::take(&mut queries.bypass_change_detection().due_scratch);
        due.extend(
            queries
                .thinks
                .iter(world)
                .filter(|(_, think, _)| think.due_ms <= time_ms)
                .map(|(entity, think, lump)| {
                    (
                        think.due_ms,
                        lump.map_or(usize::MAX, |l| l.0),
                        entity.to_bits(),
                        entity,
                        think.kind,
                    )
                }),
        );
        due.sort_unstable_by_key(|&(due_ms, lump, bits, ..)| (due_ms, lump, bits));
        due
    });

    for (.., entity, kind) in due.drain(..) {
        // A previous think may have freed the entity or rescheduled it.
        if world
            .get::<Think>(entity)
            .is_none_or(|think| think.due_ms > time_ms)
        {
            continue;
        }
        world.entity_mut(entity).remove::<Think>();
        use_targets(world, entity);
        if matches!(kind, ThinkKind::Always | ThinkKind::DelayedUse) && exists(world, entity) {
            world.despawn(entity);
        }
    }

    due.clear();
    world
        .resource_mut::<LogicQueries>()
        .bypass_change_detection()
        .due_scratch = due;
}
/// `G_PMoveTouchTriggers`: touch search over the box swept before the tick's thinks
/// ran, then the touches in entity number order.
pub(super) fn touch_pass(world: &mut World, models: &dyn BrushModels, swept: (Vec3, Vec3)) {
    let time_ms = now(world);

    let (mins, maxs) = swept;
    let mut pending = world.resource_scope(|world, mut queries: Mut<LogicQueries>| {
        let mut candidates = std::mem::take(&mut queries.bypass_change_detection().touch_scratch);
        candidates.clear();
        candidates.extend(
            queries
                .touches
                .iter(world)
                .filter(|(_, _, volume, enabled)| {
                    enabled.0
                        && (0..3).all(|axis| {
                            mins[axis] <= volume.absmax[axis] && maxs[axis] >= volume.absmin[axis]
                        })
                        // Model 0 marks a plain box volume (door and plat triggers).
                        && (volume.model == 0
                            || models.box_touches_model(volume.model, volume.origin, mins, maxs))
                })
                .map(|(entity, lump, ..)| (lump.0, entity)),
        );
        candidates.sort_unstable();

        let mut pending = std::mem::take(&mut world.resource_mut::<PendingTouches>().0);
        pending.clear();
        pending.extend(candidates.iter().map(|(_, entity)| *entity));

        candidates.clear();
        queries.bypass_change_detection().touch_scratch = candidates;
        pending
    });

    for entity in pending.drain(..) {
        touch_entity(world, entity, time_ms);
    }

    pending.clear();
    world.resource_mut::<PendingTouches>().0 = pending;
}
fn touch_entity(world: &mut World, entity: Entity, time_ms: i64) {
    let Some(kind) = world.get::<TouchKind>(entity).copied() else {
        return;
    };
    let Some(mut player) = world.resource::<Player>().0 else {
        return;
    };
    let lump = lump_of(world, entity);
    match kind {
        TouchKind::Push { velocity, once } => {
            if !trigger_wait(world, entity, time_ms) {
                return;
            }
            if player.state.pm_type == PmType::Normal {
                let origin = player.state.origin;
                let actor = player.slot;
                player.state.velocity = velocity;
                player.state.flags &= !(PMF_WALLJUMPCOUNT | PMF_ON_GROUND);
                player.state.flags |= PMF_JUMPPAD_TIME;
                world.resource_mut::<Player>().0 = Some(player);
                world
                    .resource_mut::<Outbox>()
                    .predicted
                    .push(PredictedEvent {
                        event: PmEvent::JumpPad,
                        parameter: 0,
                    });
                emit(
                    world,
                    TriggerEvent::JumpPad {
                        entity: lump,
                        actor,
                        origin,
                        velocity,
                    },
                );
            }
            if once {
                world.despawn(entity);
            }
        }
        TouchKind::Teleport {
            destination,
            spectator_only,
        } => {
            if player.state.pm_type > PmType::Spectator
                || (spectator_only && player.state.pm_type != PmType::Spectator)
            {
                return;
            }
            let Some(mut timing) = world.get_mut::<Timing>(entity) else {
                return;
            };
            if timing.ready_after > time_ms {
                return;
            }
            timing.ready_after = time_ms + seconds_to_ms(timing.wait_s);
            teleport_local(world, lump, destination);
        }
        TouchKind::Hurt {
            damage,
            kill,
            no_protection,
        } => {
            if trigger_wait(world, entity, time_ms) {
                emit(
                    world,
                    TriggerEvent::Hurt {
                        entity: lump,
                        victim: player.slot,
                        damage,
                        kill,
                        no_protection,
                    },
                );
            }
        }
        TouchKind::Multi { not_player } => {
            if !not_player {
                multi_trigger(world, entity);
            }
        }
        TouchKind::MoverTrigger { owner, plat } => {
            if player.state.pm_type == PmType::Normal {
                super::movers::trigger_touched(world, owner, plat);
            }
        }
    }
}

/// Search box of `G_PMoveTouchTriggers`, covering the path since `previous`.
pub(super) fn swept_bounds(state: &PmoveState, previous: Vec3) -> (Vec3, Vec3) {
    let mut mins = Vec3::ZERO;
    let mut maxs = Vec3::ZERO;
    for axis in 0..3 {
        let current = state.origin[axis];
        if previous[axis] < current {
            mins[axis] = previous[axis] + state.maxs[axis];
            if mins[axis] > current + state.mins[axis] {
                mins[axis] = current + state.mins[axis];
            }
            maxs[axis] = current + state.maxs[axis];
        } else {
            mins[axis] = current + state.mins[axis];
            maxs[axis] = previous[axis] + state.mins[axis];
            if maxs[axis] < current + state.maxs[axis] {
                maxs[axis] = current + state.maxs[axis];
            }
        }
    }
    (mins, maxs)
}
