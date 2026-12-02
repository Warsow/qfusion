//! Accumulates movement tick logs into a complete [`crate::recording::Recording`].
//!
//! A recorder owns the map identity and initial movement state and appends one
//! [`crate::recording::TickRecord`] for every logged walking tick.
//! [`crate::recording::Recorder::push`] copies the
//! movement command and post-tick state; it does not rerun collision or map trigger code.
//! [`crate::recording::Recorder::finish`] consumes the accumulator and returns the owned recording.

use crate::movement::pmove::PmoveState;
use crate::movement::walk::TickLogEntry;

use super::{InitialState, MapIdentity, Recording, TickRecord, TickResult};

/// Accumulates logged simulation ticks into a [`crate::recording::Recording`].
pub struct Recorder {
    recording: Recording,
}

impl Recorder {
    /// Starts an empty recording with map identity, initial state, and generator metadata.
    ///
    /// `tick_rate_hz` describes the simulation rate stored in the text header. `touch_hook`
    /// records whether map-trigger touching was enabled. `state` is copied as the
    /// pre-tick-zero initial state, so later movement mutations do not alter the recorder.
    pub fn start(
        map: MapIdentity,
        generator: &str,
        tick_rate_hz: u32,
        touch_hook: bool,
        state: &PmoveState,
    ) -> Self {
        Self {
            recording: Recording {
                map,
                tick_rate_hz,
                touch_hook,
                generator: generator.to_string(),
                initial: InitialState { state: *state },
                ticks: Vec::new(),
            },
        }
    }

    /// Appends one movement tick log entry.
    ///
    /// The entry's exact command is copied as the tick command. Its result snapshot includes
    /// post-tick origin, velocity, flags, timers, bounds, water/ladder state, and touches.
    /// `trigger_events > 0` is stored as the tick's trigger bit. Predicted movement events
    /// and touched entity IDs are copied from `entry.outcome.result` by
    /// [`crate::recording::TickResult::from_state`].
    pub fn push(&mut self, entry: &TickLogEntry) {
        self.recording.ticks.push(TickRecord {
            command: entry.outcome.command,
            result: TickResult::from_state(
                &entry.state,
                &entry.outcome.result,
                entry.trigger_events > 0,
            ),
        });
    }

    /// Returns the number of tick records appended so far.
    pub fn tick_count(&self) -> usize {
        self.recording.ticks.len()
    }

    /// Stops recording and returns the owned [`crate::recording::Recording`].
    ///
    /// This consumes the recorder and has no reset or partial-result variant.
    pub fn finish(self) -> Recording {
        self.recording
    }
}
