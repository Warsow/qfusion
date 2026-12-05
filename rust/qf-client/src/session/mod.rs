//! Network-authoritative client sessions, shared DTOs, loadouts, and recording.
//!
//! [`crate::session::worker::SessionController`] supervises startup and runs one
//! [`crate::session::net::NetworkSession`] owner for the nonblocking UDP connection, optional
//! local-server child, content downloads, active network phase, and movement recorder. The
//! Sans-I/O typestate in [`crate::session::net`] verifies mounted content before sending Begin;
//! active snapshots and visibility remain authoritative and pose-redacted.
//!
//! [`crate::session::Loadout`] describes the built-in Bomb option projection, while generic
//! gametype options are exposed by the active network session. [`crate::session::MovementRecorder`]
//! records client movement in `.qfrec` format.
//!
//! # Example
//! Validate a simple Bomb weapon-pair projection without starting a session:
//!
//! ```rust
//! use qf_client::session::Loadout;
//!
//! assert_eq!(Loadout::primary_args(["rl", "eb"]).as_deref(), Some("rl eb"));
//! assert_eq!(Loadout::primary_args(["rl", "rl"]), None);
//! ```

/// Network-active typestate exposed for session consumers.
pub mod active;
/// Asynchronous pack download boundary and worker.
pub mod download;
/// Deterministic interpolation of materialized authoritative snapshots.
pub mod interp;
/// Bomb option projection helpers.
pub mod loadout;
/// Managed local qf-server process lifecycle and startup handshake.
pub mod local_server;
/// Client networking protocol and runtime integration.
pub mod net;
/// Fixed-tick client-side movement prediction.
pub mod predict;
/// `.qfrec` movement recording lifecycle.
pub mod recorder;
/// Shared network session DTOs and state.
pub mod types;
/// Supervised session startup and dedicated network-session ownership.
pub mod worker;

pub use loadout::Loadout;
pub use local_server::{
    LocalServerConfig, LocalServerError, LocalServerProcess, ServerReadyInfo, resolve_server_binary,
};
pub use net::{Active, ClientPhase, ConnectionError, ConnectionUiStatus, NetworkSession};
pub use recorder::{MovementRecorder, RecorderEvent};
pub use types::*;
pub use worker::{
    LaunchProgress, SessionActiveView, SessionController, SessionLaunchWorker, SessionWorkerView,
    WorkerStepOutput,
};
