//! Offline gametype hosting: a map-agnostic engine side plus Rhai-owned rules.

pub mod host;
pub mod replay;

pub use host::{GameError, GameEvent, GameHost, GameWorld, OwnedBspWorld, TICK_MS};

/// Built-in Bomb and Defuse gametype (port of the legacy `bomb` AngelScript gametype).
pub const BOMB_SCRIPT: &str = include_str!("../scripts/gametypes/bomb.rhai");

/// Minimal placeholder Freeplay gametype rules.
pub const FREEPLAY_SCRIPT: &str = include_str!("../scripts/gametypes/freeplay.rhai");
