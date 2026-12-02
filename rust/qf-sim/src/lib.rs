//! Deterministic simulation, movement, combat, entity, and recording APIs for qfusion.
//!
//! # Execution model
//!
//! The simulation is stepped explicitly: [`crate::movement::player::TICK_DURATION`] is 8 ms and
//! [`crate::movement::player::TICK_RATE_HZ`] is 125 Hz. [`crate::sim::Sim::tick`] advances exactly one
//! fixed tick and does not wait for a wall-clock frame; an owning server or client decides
//! how many ticks to execute. Movement frames accumulate elapsed `Duration` values and
//! consume complete 8 ms ticks, retaining any remainder. Equal total elapsed
//! time produces the same tick count regardless of frame grouping; equivalent
//! simulated state also requires the same per-tick inputs.
//!
//! Coordinate and time fields use the engine-facing units used throughout the code:
//! `qf_math::Vec3` components are engine-world units; this crate does not define a
//! metres-to-units conversion. Velocities are engine units per second, and millisecond fields
//! such as `PmoveCommand::msec` and `pm_time` are in milliseconds.
//! View pitches and yaws from `qf_math::ViewAngles` are degrees in the public view API;
//! legacy movement commands encode those angles as 16-bit shorts (65536 per turn).
//!
//! # Determinism
//!
//! [`crate::rng::Rng`] supplies gameplay randomness. [`crate::sim::Sim::new`] seeds the entity world and
//! state hash, while [`crate::rng::Rng::substream`] derives a separate stream for each seed, tick,
//! and purpose. Consumers therefore do not shift one another's random sequence. [`crate::sim::SimLog`]
//! additionally records input operations and per-tick state hashes for replay and regression
//! checking. Hashes are deterministic comparison aids, not cryptographic identifiers.
//!
//! # Recordings and replay
//!
//! [`crate::recording`] stores a movement recording as a versioned text format containing the initial
//! [`crate::movement::pmove::PmoveState`], each [`crate::movement::pmove::PmoveCommand`], and the resulting
//! tick state. [`crate::recording::Recording::to_text`] and [`crate::recording::Recording::from_text`]
//! serialize and validate that format. [`crate::recording::replay`] reruns commands against supplied
//! collision geometry; entity trigger events and touches, when absent from movement-only
//! replays, are preserved from the recording.
//!
//! # Errors and invariants
//!
//! Frame accumulation reports [`crate::movement::player::StepError`] for non-finite movement input,
//! elapsed-time overflow, or an elapsed duration too large for a tick count. Parsing movement
//! recordings reports [`crate::recording::ParseError`] with a source line and a message. A text
//! recording must have the expected format version and, after its tick header, exact tick columns.
//! Tick-row `f32` values must be finite; header vector fields also reject non-finite components,
//! while `start_view_height` uses the ordinary `f32` parser; a tick count must match the declared
//! header count. `Rng::below` requires a positive
//! `count`; passing zero panics via the index reduction.
//!
//! # Examples
//!
//! Fixed-tick timing and repeatable random substreams:
//!
//! ```rust
//! use qf_sim::movement::player::TICK_DURATION;
//! use qf_sim::rng::Rng;
//!
//! assert_eq!(TICK_DURATION.as_millis(), 8);
//! let mut first = Rng::substream(1234, 20, 7);
//! let mut second = Rng::substream(1234, 20, 7);
//! assert_eq!(first.next_u64(), second.next_u64());
//! assert_eq!(first.state(), second.state());
//! ```
//!
//! A movement recording can be serialized and parsed again:
//!
//! ```rust
//! use qf_math::Vec3;
//! use qf_sim::movement::pmove::PmoveState;
//! use qf_sim::recording::{
//!     InitialState, MapIdentity, Recording,
//! };
//!
//! let state = PmoveState::new(Vec3::new(10.0, -20.0, 60.0));
//! let recording = Recording {
//!     map: MapIdentity::of_bsp("sample", "maps/sample.bsp", b"BSP"),
//!     tick_rate_hz: 125,
//!     touch_hook: false,
//!     generator: "qf-sim example".into(),
//!     initial: InitialState { state },
//!     ticks: Vec::new(),
//! };
//! let text = recording.to_text();
//! let parsed = Recording::from_text(&text).expect("the text just written is valid");
//! assert_eq!(parsed.map.sha256, [0; 32]);
//! let mut legacy_expected = recording;
//! legacy_expected.map.sha256 = [0; 32];
//! assert_eq!(parsed, legacy_expected);
//! assert_eq!(parsed.to_text().as_bytes(), text.as_bytes());
//! ```

/// Combat inventory, player damage, weapons, projectiles, items, and pickups.
pub mod combat;

/// Trace-log parsing and movement replay/report comparison utilities.
pub mod compare;

/// Map entities, movers, objectives, player systems, and entity-state hashing.
pub mod entities;

/// Fixed-step noclip/walking movement, player movement, directions, and pmove.
pub mod movement;

/// Versioned movement recordings and deterministic replay support.
pub mod recording;

/// Seeded deterministic random-number streams used by gameplay systems.
pub mod rng;

/// Engine-owned fixed-tick simulation and render-facing state snapshots.
pub mod sim;

/// Sound events, speaker systems, and movement/weapon sound helpers.
pub mod sound;

/// Generic diagnostic values for scripts and public data plumbing.
pub mod value;
