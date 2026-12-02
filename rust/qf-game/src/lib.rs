//! Offline game hosting with a deterministic engine/simulation layer and Rhai-owned
//! gametype rules.
//!
//! [`crate::host::GameHost`] owns the simulation, map entity catalog, collision world, script
//! state, hook fault count, and output queues. Rhai scripts own match rules and state:
//! round lifecycle, objectives, teams, scoring, HUD values, commands, and round-specific
//! decisions. The host supplies the fixed 8 ms tick clock, player and weapon primitives,
//! map/entity queries, trace and radius-damage operations, timers, a deterministic random
//! source, and event dispatch. Scripts do not call wall-clock APIs or module loaders.
//!
//! Every host is configured for a gametype entity roster and must compile a script with
//! both `init(g)` and `tick(g)` functions. Construction invokes `init`; subsequent
//! `tick(g)` calls advance the simulation and then run the script hook. Optional hooks
//! include match lifecycle, join/team/command callbacks, damage callbacks, reload,
//! and HUD generation. Hook failures become [`crate::host::GameError`] values and may also
//! produce a `script_fault` [`crate::host::GameEvent`].
//!
//! Map positions and trace vectors use the simulation's engine coordinate system.
//! [`crate::TICK_MS`] is 8 ms, so [`crate::host::GameHost::now_ms`] returns `tick_count * 8`. The script
//! sandbox counts operations rather than wall time and limits one hook to
//! [`crate::host::MAX_HOOK_OPERATIONS`] operations. `GameHost::reload_script` swaps a
//! development script without replacing Rhai script state.
//!
//! # Example
//!
//! Create a host with an empty collision world and run one 8 ms tick:
//!
//! ```
//! use qf_game::GameHost;
//! use qf_math::Vec3;
//! use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
//! use std::sync::Arc;
//!
//! struct EmptyWorld;
//!
//! impl PmoveWorld for EmptyWorld {
//!     fn trace(
//!         &self,
//!         _start: Vec3,
//!         _mins: Vec3,
//!         _maxs: Vec3,
//!         end: Vec3,
//!         _mask: u32,
//!     ) -> PmTrace {
//!         PmTrace::miss(end)
//!     }
//!     fn point_contents(&self, _point: Vec3) -> u32 {
//!         0
//!     }
//! }
//!
//! let script = "fn init(g) {} fn tick(g) {}";
//! let mut host = GameHost::new(script, Arc::new(EmptyWorld), &[], &[], None, 1).unwrap();
//! host.tick().unwrap();
//! assert_eq!(host.now_ms(), qf_game::TICK_MS);
//! ```

/// Generic host and collision-model types used by gametype scripts.
pub mod host;

/// Deterministic input-log recording and replay support.
pub mod replay;

pub use host::{GameError, GameEvent, GameHost, GameWorld, OwnedBspWorld, TICK_MS};

/// Built-in Bomb and Defuse gametype rules, included verbatim from the package Rhai script.
///
/// This source is a port of the legacy `bomb` gametype rules. Pass it to
/// [`crate::host::GameHost::from_bsp`] or an equivalent constructor and use the bomb gametype entity
/// roster unless overriding with an explicit [`qf_sim::entities::Gametype`].
pub const BOMB_SCRIPT: &str = include_str!("../scripts/gametypes/bomb.rhai");

/// Minimal placeholder freeplay gametype rules.
///
/// This source is intended for maps and callers that use the freeplay entity roster.
/// Create it with [`qf_sim::entities::Gametype::freeplay`] through
/// [`crate::host::GameHost::from_bsp_for_gametype`] or [`crate::host::GameHost::new_for_gametype`].
pub const FREEPLAY_SCRIPT: &str = include_str!("../scripts/gametypes/freeplay.rhai");
