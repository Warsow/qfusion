//! Replays recorded movement commands through `pmove` against supplied collision geometry.
//!
//! Replay always starts from the `Recording::initial` state and resets
//! [`crate::movement::pmove::PmType`] to normal for every tick.
//! [`crate::recording::replay`] uses the
//! recording's touch-hook setting; when trigger processing was enabled, entity observations
//! are restored from the recording because this module has no entity world.
//! [`crate::recording::replay_per_step`]
//! instead installs the previous recorded tick result before every tick after tick zero, so
//! each tick can be compared independently of accumulated replay drift.
//!
//! None of these functions verify [`crate::recording::MapIdentity::matches`]; callers loading a recording
//! should check the BSP bytes against the recorded identity before replay.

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

/// Replays all recording commands through `pmove` against `world`.
///
/// The replay begins at the recording's initial state and carries movement state from one tick
/// to the next. If `recording.touch_hook` is true, it runs `pmove_with_touch` through a
/// no-op trigger hook; if false, it runs `pmove` directly. Map-trigger ticks apply their
/// recorded movement-visible state and restore the recorded event/touch lists. The returned
/// vector has one [`crate::recording::TickResult`] per input tick, in recording order.
pub fn replay<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
) -> Vec<TickResult> {
    replay_with(world, rules, recording, |_| {})
}

/// Replays as [`crate::recording::replay`] while calling `before_tick` immediately before each tick.
///
/// `before_tick` receives the zero-based tick index before replay state is advanced or
/// trigger/per-step state is applied. It is useful for logging traces or snapshots keyed to
/// the exact replay position. No state is returned through the closure.
pub fn replay_with<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    recording: &Recording,
    before_tick: impl FnMut(usize),
) -> Vec<TickResult> {
    replay_impl(world, rules, recording, false, before_tick)
}

/// Replays every tick independently of accumulated replay drift.
///
/// Before tick zero the replay starts at the recording's initial state. Immediately before
/// every later tick, [`crate::recording::apply_recorded`] installs the previous tick's recorded movement state.
/// Thus each tick is run from the preceding recorded state rather than the state produced by
/// replay. `before_tick` is called before that per-step state replacement and has the same
/// zero-based semantics as [`crate::recording::replay_with`].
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

/// Overwrites movement-visible fields in `state` with a recorded tick result.
///
/// This copies origin, velocity, movement flags, `pm_time`, view height, vertical max bound,
/// and delta angles. It does not copy grounded/water/ladder/step observations directly:
/// ground state is represented by the copied flags, while the other observations are fields
/// of [`crate::recording::TickResult`] rather than persistent
/// [`crate::movement::pmove::PmoveState`] fields.
pub fn apply_recorded(state: &mut PmoveState, recorded: &TickResult) {
    state.origin = recorded.origin;
    state.velocity = recorded.velocity;
    state.flags = recorded.flags;
    state.pm_time = recorded.pm_time;
    state.view_height = recorded.view_height;
    state.maxs[2] = recorded.maxs_z;
    state.delta_angles = recorded.delta_angles;
}
