use bevy_ecs::prelude::{Component, Entity, Resource, World};

use super::components::Level;

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TimerId(pub u32);

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SimTimerSpec {
    pub delay_ms: i64,
    pub repeat_ms: Option<i64>,
    pub tag: String,
    pub payload: i64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FiredSimTimer {
    pub id: TimerId,
    pub tag: String,
    pub payload: i64,
    pub due_ms: i64,
}

#[derive(Component, Clone, Debug, PartialEq, Eq)]
pub(super) struct ScheduledTimerComp {
    pub spec: SimTimerSpec,
    pub due_ms: i64,
}

#[derive(Resource, Default)]
pub(super) struct TimerSequence(pub u64);

#[derive(Resource, Default)]
pub(super) struct DueTimers(pub Vec<FiredSimTimer>);

#[derive(Resource, Default)]
pub(super) struct TimerClock(pub Option<i64>);

pub(super) fn schedule(world: &mut World, spec: SimTimerSpec) -> TimerId {
    if let Some(repeat) = spec.repeat_ms {
        assert!(repeat > 0, "repeating timer interval must be positive");
    }
    let next = world.resource::<TimerSequence>().0;
    let id = TimerId(u32::try_from(next).expect("timer id overflow"));
    let next_sequence = next.checked_add(1).expect("timer id overflow");
    let delay = spec.delay_ms.max(0);
    let due_ms = world
        .resource::<Level>()
        .time_ms
        .checked_add(delay)
        .expect("timer due time overflow");
    world.resource_mut::<TimerSequence>().0 = next_sequence;
    world.spawn((id, ScheduledTimerComp { spec, due_ms }));
    id
}

pub(super) fn cancel(world: &mut World, id: TimerId) -> bool {
    let entity = world
        .query::<(Entity, &TimerId)>()
        .iter(world)
        .find_map(|(entity, current)| (*current == id).then_some(entity));
    entity.is_some_and(|entity| world.despawn(entity))
}

pub(super) fn clear(world: &mut World) {
    let entities: Vec<_> = world
        .query::<(Entity, &TimerId)>()
        .iter(world)
        .map(|(entity, _)| entity)
        .collect();
    for entity in entities {
        world.despawn(entity);
    }
    world.resource_mut::<DueTimers>().0.clear();
}

pub(super) fn drain(world: &mut World) -> Vec<FiredSimTimer> {
    std::mem::take(&mut world.resource_mut::<DueTimers>().0)
}

#[allow(clippy::collapsible_if)]
pub(super) fn step(world: &mut World) {
    let now = world.resource::<Level>().time_ms;
    let last = world.resource::<TimerClock>().0;
    if last.is_some_and(|last| now <= last) {
        return;
    }
    world.resource_mut::<TimerClock>().0 = Some(now);
    let mut due: Vec<_> = world
        .query::<(Entity, &TimerId, &ScheduledTimerComp)>()
        .iter(world)
        .filter(|(_, _, timer)| timer.due_ms <= now)
        .map(|(entity, id, timer)| (*id, entity, timer.clone()))
        .collect();
    due.sort_unstable_by_key(|(id, _, _)| *id);
    let mut fired = Vec::new();
    let mut remove = Vec::new();
    for (id, entity, mut timer) in due {
        let mut remove_timer = false;
        loop {
            if timer.due_ms > now {
                break;
            }
            fired.push(FiredSimTimer {
                id,
                tag: timer.spec.tag.clone(),
                payload: timer.spec.payload,
                due_ms: timer.due_ms,
            });
            let Some(repeat_ms) = timer.spec.repeat_ms else {
                remove_timer = true;
                break;
            };
            // Keep the event just queued above; remove the timer rather than wrapping its next deadline.
            let Some(next_due) = timer.due_ms.checked_add(repeat_ms) else {
                remove_timer = true;
                break;
            };
            timer.due_ms = next_due;
        }
        if remove_timer {
            remove.push(entity);
        } else if let Some(mut current) = world.get_mut::<ScheduledTimerComp>(entity) {
            current.due_ms = timer.due_ms;
        }
    }
    fired.sort_unstable_by_key(|timer| (timer.id, timer.due_ms));
    world.resource_mut::<DueTimers>().0.extend(fired);
    for entity in remove {
        world.despawn(entity);
    }
}

pub(super) fn run_timers(world: &mut World) {
    profiling::scope!("qf-sim::schedule::timers");
    step(world);
}
