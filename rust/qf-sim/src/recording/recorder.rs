use crate::movement::pmove::PmoveState;
use crate::movement::walk::TickLogEntry;

use super::{InitialState, MapIdentity, Recording, TickRecord, TickResult};

/// Accumulates logged simulation ticks into a [`Recording`].
pub struct Recorder {
    recording: Recording,
}

impl Recorder {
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

    pub fn tick_count(&self) -> usize {
        self.recording.ticks.len()
    }

    pub fn finish(self) -> Recording {
        self.recording
    }
}
