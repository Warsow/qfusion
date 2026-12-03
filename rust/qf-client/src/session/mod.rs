//! Local client sessions, shared session DTOs, loadouts, and tick recording.
//!
//! This module is the client-facing surface for playing an embedded
//! [`crate::session::LocalGameSession`]. A session is advanced at the simulation's fixed 125 Hz
//! rate (one tick every 8 milliseconds): callers provide elapsed wall time and
//! movement input, and [`crate::session::types::ClientSession::step`] accounts for as many complete
//! ticks as fit, retaining sub-tick time for the next call after a successful step.
//!
//! Bomb and Freeplay sessions share the same [`crate::session::LocalGameSession`] implementation.
//! The [`crate::session::BombSession`] and [`crate::session::FreeplaySession`] names are aliases that document the
//! intended gametype; they do not enforce a gametype at the type level.
//! [`crate::session::ActiveSession`] provides an enum wrapper when a caller needs to distinguish
//! active session variants.
//!
//! [`crate::session::Loadout`] and [`crate::session::BombHud`] describe player choices and synchronized match state.
//! [`crate::session::MovementRecorder`] separately records tick logs in `.qfrec` format.
//!
//! # Example
//! Select and validate a simple bomb loadout without creating a map or a session:
//!
//! ```rust
//! use qf_client::session::Loadout;
//!
//! let pair = ["rl", "eb"];
//! assert_eq!(Loadout::primary_args(pair).as_deref(), Some("rl eb"));
//! assert_eq!(Loadout::primary_args(["rl", "rl"]), None);
//! assert!(Loadout::is_valid_secondary("pg"));
//! assert!(!Loadout::is_valid_secondary("rl"));
//! ```

/// Enum wrappers for active client session implementations.
pub mod active;
/// Asynchronous pack download boundary and worker.
pub mod download;
/// Script-HUD synchronization and GameHost event extraction for local sessions.
pub mod hud_sync;
/// Deterministic interpolation of materialized authoritative snapshots.
pub mod interp;
/// Bomb primary and secondary loadout definitions.
pub mod loadout;
/// The GameHost-backed local Bomb and Freeplay session implementation.
pub mod local;
/// Adapter that implements [`crate::session::types::ClientSession`] for [`crate::session::LocalGameSession`].
pub mod local_client;
/// Managed local qf-server process lifecycle and startup handshake.
pub mod local_server;
/// Fixed-tick advancement and per-tick event collection for local sessions.
pub mod local_tick;
/// Client networking protocol and runtime integration.
pub mod net;
/// Fixed-tick client-side movement prediction.
pub mod predict;
/// `.qfrec` movement recording lifecycle.
pub mod recorder;
/// Public session DTOs, errors, and the [`crate::session::types::ClientSession`] abstraction.
pub mod types;

pub use active::ActiveSession;
pub use local::{BombFrameEvents, LocalGameSession};
pub use local_server::{
    LocalServerConfig, LocalServerError, LocalServerProcess, ServerReadyInfo, resolve_server_binary,
};
/// A bomb-oriented name for the shared local session implementation.
pub type BombSession = LocalGameSession;
/// A Freeplay-oriented name for the shared local session implementation.
pub type FreeplaySession = LocalGameSession;
/// A compact name for the shared local simulation implementation.
pub type LocalSim = LocalGameSession;

pub use loadout::Loadout;
pub use recorder::{MovementRecorder, RecorderEvent};
pub use types::*;
