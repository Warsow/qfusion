//! Versioned movement recordings: the exact per-tick `usercmd` fed to `pmove`, the initial
//! player state, the map identity and the Rust engine's resulting per-tick state.
//!
//! The text format is documented in `rust/docs/movement-and-collision.md`. Floats are printed with
//! Rust's shortest round-trip formatting, so parsing a file reproduces the exact `f32`
//! values and replaying it is bit-for-bit deterministic on the same build.

use qf_math::Vec3;

use crate::movement::pmove::{PmoveCommand, PmoveResult, PmoveState};

pub const FORMAT_NAME: &str = "qfusion-movement-recording";
pub const FORMAT_VERSION: u32 = 1;

/// Which map a recording was made on.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct MapIdentity {
    pub name: String,
    /// BSP entry or path the map was loaded from.
    pub entry: String,
    pub size: u64,
    /// FNV-1a 64 of the BSP bytes, see [`fnv1a64`].
    pub fnv1a64: u64,
}

impl MapIdentity {
    pub fn of_bsp(name: &str, entry: &str, bytes: &[u8]) -> Self {
        Self {
            name: name.to_string(),
            entry: entry.to_string(),
            size: bytes.len() as u64,
            fnv1a64: fnv1a64(bytes),
        }
    }

    pub fn matches(&self, bytes: &[u8]) -> bool {
        self.size == bytes.len() as u64 && self.fnv1a64 == fnv1a64(bytes)
    }
}

pub fn fnv1a64(bytes: &[u8]) -> u64 {
    bytes.iter().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01b3)
    })
}

/// The player at the first recorded tick, before any command is applied.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct InitialState {
    pub state: PmoveState,
}

/// Engine output of one tick.
#[derive(Clone, Debug, PartialEq)]
pub struct TickResult {
    pub origin: Vec3,
    pub velocity: Vec3,
    pub grounded: bool,
    pub flags: u32,
    pub pm_time: i32,
    pub view_height: f32,
    pub maxs_z: f32,
    pub delta_angles: [i16; 3],
    pub water_level: u8,
    pub ladder: bool,
    pub step: f32,
    /// Map trigger events (jump pads, teleporters, ...) fired during this tick. Movement-only
    /// replays take the recorded state at these ticks, because the legacy movement
    /// reference has no entity system.
    pub trigger: bool,
    /// `(legacy event id, parameter)` in emission order.
    pub events: Vec<(i32, i32)>,
    pub touches: Vec<i32>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct TickRecord {
    pub command: PmoveCommand,
    pub result: TickResult,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Recording {
    pub map: MapIdentity,
    pub tick_rate_hz: u32,
    /// Whether map triggers were evaluated (the touch path of pmove, which also refreshes
    /// delta angles after the move). Replays take the same path.
    pub touch_hook: bool,
    pub generator: String,
    pub initial: InitialState,
    pub ticks: Vec<TickRecord>,
}

impl TickResult {
    pub fn from_state(state: &PmoveState, result: &PmoveResult, trigger: bool) -> Self {
        Self {
            origin: state.origin,
            velocity: state.velocity,
            grounded: state.on_ground(),
            flags: state.flags,
            pm_time: state.pm_time,
            view_height: state.view_height,
            maxs_z: state.maxs[2],
            delta_angles: state.delta_angles,
            water_level: result.water_level,
            ladder: result.ladder,
            step: result.step,
            trigger,
            events: result
                .events
                .iter()
                .map(|event| (i32::from(event.event as u8), event.parameter))
                .collect(),
            touches: result.touch_entities.clone(),
        }
    }
}

mod format;
mod recorder;
mod replay;
mod sample;
#[cfg(test)]
mod tests;

#[cfg(test)]
use replay::NoTouch;

pub use format::{ParseError, TICK_COLUMNS};
pub use recorder::Recorder;
pub use replay::{apply_recorded, replay, replay_per_step, replay_with};
pub use sample::{ScriptStep, record_script, sample_script};
