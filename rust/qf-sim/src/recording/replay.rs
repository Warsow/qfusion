use crate::movement::pmove::{
    PmType, PmoveRules, PmoveState, PmoveTouch, PmoveWorld, PredictedEvent, TouchContext, pmove,
    pmove_with_touch,
};

use super::{Recording, TickResult};

/// Trigger hook that touches nothing. Walking in the client always goes through the touch
/// path, which also refreshes delta angles after the move, so replays take it too.
pub(super) struct NoTouch;

impl PmoveTouch for NoTouch {
    fn touch_triggers(
        &mut self,
        _: &mut PmoveState,
        _: &TouchContext,
        _: &mut Vec<PredictedEvent>,
    ) {
    }
}

/// Replays the commands of a recording through the movement code without map entities,
pub fn replay<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
) -> Vec<TickResult> {
    replay_with(world, rules, recording, |_| {})
}

///
/// Like [`replay`] but calls the closure with the tick index ahead of each tick.
pub fn replay_with<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
    before_tick: impl FnMut(usize),
) -> Vec<TickResult> {
    replay_impl(world, rules, recording, false, before_tick)
}

/// Like [`replay_with`] but restarts every tick from the previous recorded state, so each
/// step is judged on its own (matching `qf-movecmp --per-step`).
pub fn replay_per_step<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
    before_tick: impl FnMut(usize),
) -> Vec<TickResult> {
    replay_impl(world, rules, recording, true, before_tick)
}

fn replay_impl<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
    per_step: bool,
    mut before_tick: impl FnMut(usize),
) -> Vec<TickResult> {
    let mut state = recording.initial.state;
    let mut out = Vec::with_capacity(recording.ticks.len());
    for (index, tick) in recording.ticks.iter().enumerate() {
        before_tick(index);
        if per_step && index > 0 {
            apply_recorded(&mut state, &recording.ticks[index - 1].result);
        }
        state.pm_type = PmType::Normal;
        let result = if recording.touch_hook {
            pmove_with_touch(world, rules, &mut state, &tick.command, &mut NoTouch)
        } else {
            pmove(world, rules, &mut state, &tick.command)
        };
        let mut replayed = TickResult::from_state(&state, &result, tick.result.trigger);
        if tick.result.trigger {
            apply_recorded(&mut state, &tick.result);
            replayed = TickResult::from_state(&state, &result, true);
            // The entity system, absent here, produced these events and touches.
            replayed.events = tick.result.events.clone();
            replayed.touches = tick.result.touches.clone();
        }
        out.push(replayed);
    }
    out
}

/// Overwrites the movement-visible state with a recorded tick result.
pub fn apply_recorded(state: &mut PmoveState, recorded: &TickResult) {
    state.origin = recorded.origin;
    state.velocity = recorded.velocity;
    state.flags = recorded.flags;
    state.pm_time = recorded.pm_time;
    state.view_height = recorded.view_height;
    state.maxs[2] = recorded.maxs_z;
    state.delta_angles = recorded.delta_angles;
}
