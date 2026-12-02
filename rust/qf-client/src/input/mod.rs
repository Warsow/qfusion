//! Keyboard, mouse, weapon, and cursor input state for the client.
//!
//! [`crate::input::router`] translates Winit events according to the active [`crate::command::InputContext`].
//! [`crate::input::state`] keeps held keys, mouse look, grab state, and the accumulated frame input.
//! [`crate::input::weapon`] translates held fire and one-shot weapon selections/cycles into per-tick combat
//! input.  The router, state, and weapon APIs are also re-exported here for convenience.

/// Winit event routing and keyboard/menu/editor key translation.
pub mod router;

/// Consolidated client look and gameplay movement input state.
pub mod state;

/// Held fire and one-shot weapon selection state.
pub mod weapon;

pub use router::*;
pub use state::*;
pub use weapon::*;
