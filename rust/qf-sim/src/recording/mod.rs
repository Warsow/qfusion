//! Versioned movement recordings: the exact per-tick `usercmd` fed to `pmove`, the initial
//! player state, the map identity and the Rust engine's resulting per-tick state.
//!
//! The text format is documented in `rust/docs/movement-and-collision.md`. Finite
//! floats use Rust's round-trip formatting. Reproducible replay also requires
//! matching movement behavior and collision geometry.
//!
//! Time and coordinate fields follow the movement API: tick data is normally emitted at
//! 125 Hz with 8 ms commands, but `Recording::tick_rate_hz` describes the value stored in
//! a recording. `PmoveCommand::msec` and `PmoveState::pm_time` are millisecond fields, origins and
//! velocities use `qf_math::Vec3` engine units, and a Pmove angle component is stored in
//! legacy 16-bit shorts with 65536 units per turn. [`crate::recording::TickResult::from_state`] snapshots
//! the movement-visible state after a tick.
//!
//! [`crate::recording::Recording::from_text`] accepts only format
//! [`crate::recording::FORMAT_VERSION`], exact tick columns, finite tick-row
//! floats and header vector components, and a header tick count that equals
//! the number of rows. The `start_view_height` header uses ordinary `f32`
//! parsing without a finiteness check. The parser returns
//! [`crate::recording::ParseError`] for malformed or unsupported input. [`crate::recording::MapIdentity::matches`] additionally
//! requires both the recorded byte count and FNV-1a hash to match the supplied BSP bytes;
//! replay code should verify this map identity before applying a recording.

use qf_math::Vec3;

use crate::movement::pmove::{PmoveCommand, PmoveResult, PmoveState};

/// Magic name at the start of the movement-recording text format.
pub const FORMAT_NAME: &str = "qfusion-movement-recording";

/// Format version accepted by [`crate::recording::Recording::from_text`] and written by
/// [`crate::recording::Recording::to_text`].
pub const FORMAT_VERSION: u32 = 1;

/// Map identity used to verify that replay geometry is the geometry used for a recording.
///
/// The name and entry identify the map for diagnostics and map lookup. The byte count and
/// `fnv1a64` hash are the replay verification fields; `sha256` provides a cryptographic content
/// identity when the BSP bytes are available. The version 1 text format does not serialize
/// `sha256`, so identities parsed from text have the default zero digest.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct MapIdentity {
    /// Short map name used for human-readable identification and default pack lookup.
    pub name: String,
    /// BSP entry or path the map was loaded from, for example `maps/wbomb1.bsp`.
    pub entry: String,
    /// Exact byte length of the BSP data used to make the recording.
    pub size: u64,
    /// FNV-1a 64-bit hash of the BSP bytes, see [`crate::recording::fnv1a64`].
    pub fnv1a64: u64,
    /// SHA-256 digest of the BSP bytes, computed by [`qf_content::sha256::sha256_bytes`].
    ///
    /// This field is not represented in the version 1 text format and is zero for identities
    /// parsed from text.
    pub sha256: [u8; 32],
}

impl MapIdentity {
    /// Builds an identity from a map name, BSP entry, and the complete BSP byte slice.
    ///
    /// `size` is `bytes.len()` as `u64`; `fnv1a64` is computed by
    /// [`crate::recording::fnv1a64`], and `sha256` by
    /// [`qf_content::sha256::sha256_bytes`].
    pub fn of_bsp(name: &str, entry: &str, bytes: &[u8]) -> Self {
        Self {
            name: name.to_string(),
            entry: entry.to_string(),
            size: bytes.len() as u64,
            fnv1a64: fnv1a64(bytes),
            sha256: qf_content::sha256::sha256_bytes(bytes),
        }
    }

    /// Reports whether `bytes` match this identity's size and FNV-1a hash.
    ///
    /// This function intentionally does not compare `name` or `entry`; those fields are
    /// descriptive, while size and hash validate the geometric data.
    pub fn matches(&self, bytes: &[u8]) -> bool {
        self.size == bytes.len() as u64 && self.fnv1a64 == fnv1a64(bytes)
    }
}

/// Computes the FNV-1a 64-bit hash of `bytes`.
///
/// The operation uses the standard offset-basis `0xcbf29ce484222325` and prime
/// `0x00000100000001b3`, with wrapping multiplication after every byte.
pub fn fnv1a64(bytes: &[u8]) -> u64 {
    bytes.iter().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01b3)
    })
}

/// Player movement state at the first recorded tick, before any command is applied.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct InitialState {
    /// Complete movement state copied into the replay state before tick zero.
    pub state: PmoveState,
}

/// Engine movement output of one recorded tick.
///
/// Origins and velocities are engine-space `f32` vectors. Boolean and unsigned fields are
/// serialized as text and replayed without additional normalization.
#[derive(Clone, Debug, PartialEq)]
pub struct TickResult {
    /// Position of the player origin after the tick.
    pub origin: Vec3,
    /// Player velocity after the tick, in engine units per second.
    pub velocity: Vec3,
    /// Whether the movement state carries `PMF_ON_GROUND`.
    ///
    /// This is taken by direct flag test; replay and parsing do not infer ground contact
    /// from origin or velocity.
    pub grounded: bool,
    /// Movement flag bitfield stored on `PmoveState`.
    pub flags: u32,
    /// Movement's internal millisecond timer after the tick.
    pub pm_time: i32,
    /// Standing or crouched eye-to-origin view height after the tick.
    pub view_height: f32,
    /// Vertical maximum bound after the tick.
    pub maxs_z: f32,
    /// Legacy 16-bit delta-angle components after the tick.
    pub delta_angles: [i16; 3],
    /// Water level classification recorded after the tick.
    pub water_level: u8,
    /// Whether the player ended the tick on a ladder.
    pub ladder: bool,
    /// Vertical step/landing distance reported by movement.
    pub step: f32,
    /// Whether map trigger events fired during this tick.
    ///
    /// Movement-only replays apply the recorded movement state at trigger ticks because the
    /// legacy movement reference has no entity system.
    pub trigger: bool,
    /// `(legacy event id, parameter)` pairs in engine emission order.
    pub events: Vec<(i32, i32)>,
    /// Entity IDs touched during the tick, in replay-observation order.
    pub touches: Vec<i32>,
}

/// One input command and the movement result produced for that tick.
#[derive(Clone, Debug, PartialEq)]
pub struct TickRecord {
    /// Exact `PmoveCommand` fed to movement for this tick.
    pub command: PmoveCommand,
    /// Movement-visible result and entity observations for this tick.
    pub result: TickResult,
}

/// A complete movement recording.
///
/// Ticks are ordered by their array index, which is also their tick index in text serialization.
/// The initial state and all tick results describe the same fixed build and map identity.
#[derive(Clone, Debug, PartialEq)]
pub struct Recording {
    /// BSP identity of the map on which this recording was made.
    pub map: MapIdentity,
    /// Nominal simulation tick rate, in Hz.
    pub tick_rate_hz: u32,
    /// Whether map triggers were evaluated through `pmove_with_touch`.
    ///
    /// Replays take the same touch path, including the delta-angle refresh performed after
    /// movement when this value is true.
    pub touch_hook: bool,
    /// Free-form generator description written to text recordings.
    pub generator: String,
    /// Movement state before tick zero.
    pub initial: InitialState,
    /// Ordered tick commands and results.
    pub ticks: Vec<TickRecord>,
}

impl TickResult {
    /// Creates a snapshot from a movement state and one tick result.
    ///
    /// `trigger` marks whether entity trigger processing occurred. The function maps
    /// `PmoveResult` events to `(legacy event id, parameter)` pairs and clones touched entity
    /// IDs. It does not run trigger or collision code itself.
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
