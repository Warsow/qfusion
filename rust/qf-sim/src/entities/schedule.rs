//! The fixed-tick schedule of the entity world.
//!
//! One [`Schedule`] with chained sets `Touch -> Movers -> Finish`, run by the
//! [`MapEntities`](super::MapEntities) entry points on a single thread. Which sets do
//! work in a given run is selected by [`Run`], so callers that still drive the player
//! movement themselves (it runs between the thinks and the touches) keep their order
//! until movement becomes a system of this schedule.
//!
//! Systems are exclusive (`&mut World`). Caller-owned data that cannot live in the
//! world (brush models, static collision) is lent through [`Borrowed`].

use std::ptr::NonNull;

use bevy_ecs::prelude::*;
use bevy_ecs::schedule::{IntoScheduleConfigs, Schedule, ScheduleLabel, SingleThreadedExecutor};
use qf_math::Vec3;

use crate::movement::pmove::{PmoveState, PmoveWorld, PredictedEvent};

use super::components::{Alive, Hitbox, Outbox, Player};
use super::movers::PushedPlayer;
use super::{BrushModels, logic, movers, pickups, players};

#[derive(ScheduleLabel, Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct MapTick;

#[derive(SystemSet, Debug, Clone, PartialEq, Eq, Hash)]
enum Phase {
    Movement,
    Weapons,
    Touch,
    Movers,
    Objectives,
    Finish,
}

/// Work selected for the next run of the schedule.
#[derive(Resource, Default)]
pub(super) struct Run {
    pub players: bool,
    pub thinks: bool,
    pub touch: bool,
    pub movers: bool,
}

/// Inputs and outputs of the touch pass.
#[derive(Resource, Default)]
pub(super) struct TouchFrame {
    pub swept: (Vec3, Vec3),
}

/// Inputs and outputs of the mover pass.
#[derive(Resource, Default)]
pub(super) struct MoverFrame {
    /// The pushed player's state and ground entity, written back after the run.
    pub player: Option<(PmoveState, Option<i32>)>,
}

/// Caller-owned references with their lifetimes erased for the duration of one run.
///
/// Invariant: set by [`Lend::new`] and cleared by [`Lend::drop`] around a single
/// `run_schedule`, so a non-null pointer is only observable while the referents are
/// alive and borrowed. Systems read them on the calling thread only (single-threaded
/// executor).
#[derive(Resource, Default)]
pub(super) struct Borrowed {
    models: Option<NonNull<dyn BrushModels>>,
    world: Option<NonNull<dyn PmoveWorld>>,
}

// SAFETY: the pointers are only non-null inside `run`, which executes every system on
// the calling thread; outside it the resource holds no pointers.
unsafe impl Send for Borrowed {}
unsafe impl Sync for Borrowed {}

impl Borrowed {
    pub(super) fn models(&self) -> &dyn BrushModels {
        let ptr = self.models.expect("brush models lent for this run");
        // SAFETY: see the type invariant.
        unsafe { ptr.as_ref() }
    }

    pub(super) fn world(&self) -> &dyn PmoveWorld {
        let ptr = self.world.expect("collision world lent for this run");
        // SAFETY: see the type invariant.
        unsafe { ptr.as_ref() }
    }
}

/// Lends `models` (and `collision`) to the schedule until dropped.
struct Lend<'w>(&'w mut World);

impl<'w> Lend<'w> {
    fn new(
        world: &'w mut World,
        models: Option<&dyn BrushModels>,
        collision: Option<&dyn PmoveWorld>,
    ) -> Self {
        let mut borrowed = world.resource_mut::<Borrowed>();
        // SAFETY: only the trait object lifetime bound is erased; `Lend` clears the
        // pointers before the borrows end, including on unwind.
        borrowed.models = models.map(|m| unsafe {
            std::mem::transmute::<NonNull<dyn BrushModels + '_>, NonNull<dyn BrushModels>>(
                NonNull::from(m),
            )
        });
        borrowed.world = collision.map(|w| unsafe {
            std::mem::transmute::<NonNull<dyn PmoveWorld + '_>, NonNull<dyn PmoveWorld>>(
                NonNull::from(w),
            )
        });
        Self(world)
    }
}

impl Drop for Lend<'_> {
    fn drop(&mut self) {
        let mut borrowed = self.0.resource_mut::<Borrowed>();
        borrowed.models = None;
        borrowed.world = None;
    }
}

/// Runs the schedule once with the lent references.
pub(super) fn run(
    world: &mut World,
    models: Option<&dyn BrushModels>,
    collision: Option<&dyn PmoveWorld>,
) {
    let lend = Lend::new(world, models, collision);
    lend.0.run_schedule(MapTick);
}

pub(super) fn install(world: &mut World) {
    world.init_resource::<Run>();
    world.init_resource::<TouchFrame>();
    world.init_resource::<MoverFrame>();
    world.init_resource::<Borrowed>();
    world.init_resource::<players::Fault>();
    world.init_resource::<players::SlotIndex>();
    world.init_resource::<players::HasNoclipPlayers>();
    world.init_resource::<pickups::HasActivePickups>();
    world.init_resource::<super::objectives::ActiveTimerCount>();
    world.insert_resource(players::MovementLock(true));
    super::logic::install(world);
    super::weapons::install(world);

    let mut schedule = Schedule::new(MapTick);
    schedule.set_executor(SingleThreadedExecutor::new());
    schedule.configure_sets(
        (
            Phase::Movement,
            Phase::Weapons,
            Phase::Touch,
            Phase::Movers,
            Phase::Objectives,
            Phase::Finish,
        )
            .chain(),
    );
    schedule.add_systems((
        (
            players::step_noclip_players.run_if(|noclip: Res<players::HasNoclipPlayers>| noclip.0),
            players::step_walking_players,
            players::sync_player_hitboxes,
        )
            .chain()
            .run_if(|run: Res<Run>| run.players)
            .in_set(Phase::Movement),
        (
            super::weapons::step_weapon_state_and_fire,
            (super::weapons::step_projectiles, ApplyDeferred)
                .chain()
                .run_if(
                    |shots: Res<super::weapons::ActiveShotCount>,
                     pending: Res<super::weapons::PendingShots>| {
                        shots.0 > 0 || !pending.0.is_empty()
                    },
                ),
            super::weapons::apply_knockback
                .run_if(|pending: Res<super::weapons::HasPendingKnockback>| pending.0),
        )
            .chain()
            .run_if(|run: Res<Run>| run.players)
            .in_set(Phase::Weapons),
        (
            thinks.run_if(|run: Res<Run>| run.thinks || run.touch),
            pickups::respawn_pickups.run_if(
                |run: Res<Run>, active: Res<pickups::HasActivePickups>| run.players && active.0,
            ),
            pickups::touch_pickups.run_if(
                |run: Res<Run>, active: Res<pickups::HasActivePickups>| run.players && active.0,
            ),
            touch_pass.run_if(|run: Res<Run>| run.touch),
            (super::objectives::step_scheduled_timers, ApplyDeferred)
                .chain()
                .run_if(|timers: Res<super::objectives::ActiveTimerCount>| timers.0 > 0),
        )
            .chain()
            .in_set(Phase::Touch),
        (
            movers_step.run_if(|run: Res<Run>| run.movers),
            movers::sync_mover_poses,
        )
            .chain()
            .in_set(Phase::Movers),
        (super::objectives::sync_bomb_world_model, ApplyDeferred)
            .chain()
            .run_if(|run: Res<Run>| run.players || run.thinks || run.movers)
            .run_if(|bomb: Res<super::objectives::BombObjective>| bomb.is_changed())
            .in_set(Phase::Objectives),
        finish.in_set(Phase::Finish),
    ));
    world.add_schedule(schedule);
}

pub(super) fn initialize(world: &mut World) {
    let _ = world.try_schedule_scope(MapTick, |world, schedule| {
        let _ = schedule.initialize(world);
    });
}

/// Allocates one-shot executor state while no gameplay systems are selected.
pub(super) fn warmup(world: &mut World) {
    *world.resource_mut::<Run>() = Run::default();
    world.run_schedule(MapTick);
}

fn thinks(world: &mut World) {
    profiling::scope!("qf-sim::schedule::thinks");
    logic::run_thinks(world);
}

fn touch_pass(world: &mut World) {
    profiling::scope!("qf-sim::schedule::touch");
    let swept = world.resource::<TouchFrame>().swept;
    world.resource_scope(|world, borrowed: Mut<Borrowed>| {
        logic::touch_pass(world, borrowed.models(), swept);
    });
}

fn movers_step(world: &mut World) {
    profiling::scope!("qf-sim::schedule::movers");
    if world.resource::<players::Fault>().0.is_some() {
        return;
    }
    let time_ms = world.resource::<super::components::Level>().time_ms;
    let run_players = world.resource::<Run>().players;
    type Frame = (Entity, Option<u8>, PmoveState, Option<i32>);
    let mut frames: [Option<Frame>; 64] = [None; 64];
    let mut frame_count = 0;
    if run_players {
        for (slot, entity) in players::slot_order(world)
            .into_iter()
            .enumerate()
            .filter_map(|(slot, entity)| entity.map(|entity| (slot as u8, entity)))
        {
            let Some(alive) = world.get::<Alive>(entity).map(|value| value.0) else {
                continue;
            };
            let noclip = world
                .get::<players::Noclip>(entity)
                .is_some_and(|value| value.0);
            let spectator = world
                .get::<players::TeamC>(entity)
                .is_some_and(|team| team.0.is_spectator());
            if !alive || noclip || spectator {
                continue;
            }
            let Some(walker) = world.get::<players::Walker>(entity) else {
                continue;
            };
            frames[frame_count] =
                Some((entity, Some(slot), walker.0.state, walker.0.ground_entity));
            frame_count += 1;
        }
    } else if let Some((state, ground)) = world.resource_mut::<MoverFrame>().player.take() {
        frames[0] = Some((Entity::PLACEHOLDER, None, state, ground));
        frame_count = 1;
    }
    world.resource_scope(|world, borrowed: Mut<Borrowed>| {
        let mut pushed: [Option<PushedPlayer<'_>>; 64] = std::array::from_fn(|_| None);
        for (index, frame) in frames.iter_mut().take(frame_count).enumerate() {
            let (_, slot, state, ground) = frame.as_mut().unwrap();
            pushed[index] = Some(PushedPlayer {
                slot: *slot,
                state,
                ground_entity: *ground,
            });
        }
        movers::step(
            world,
            borrowed.models(),
            borrowed.world(),
            time_ms,
            &mut pushed[..frame_count],
        );
    });
    if run_players {
        for (entity, _, state, _) in frames.into_iter().take(frame_count).flatten() {
            if let Some(mut walker) = world.get_mut::<players::Walker>(entity) {
                walker.0.state = state;
            }
            if let Some(mut hitbox) = world.get_mut::<Hitbox>(entity) {
                hitbox.origin = state.origin;
                hitbox.mins = state.mins;
                hitbox.maxs = state.maxs;
            }
        }
    } else {
        world.resource_mut::<MoverFrame>().player = frames
            .into_iter()
            .flatten()
            .next()
            .map(|(_, _, state, ground)| (state, ground));
    }
}
fn finish(mut run: ResMut<Run>) {
    profiling::scope!("qf-sim::schedule::finish");
    *run = Run::default();
}
/// Moves queued predicted events out of the outbox.
#[allow(clippy::extend_with_drain)]
pub(super) fn take_predicted(world: &mut World, predicted: &mut Vec<PredictedEvent>) {
    for event in world.resource_mut::<Outbox>().predicted.drain(..) {
        predicted.push(event);
    }
}

/// Clears the local player after a pass.
pub(super) fn take_player(world: &mut World) -> Option<super::components::PlayerPresence> {
    let player = world.resource_mut::<Player>().0.take();
    if let Some(player) = &player {
        let _ = player.slot;
    }
    player
}
