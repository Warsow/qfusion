//! Runtime support for parsing HUD state and executing Warsow-style HUD programs.
//!
//! The runtime has two main responsibilities:
//! [`crate::hud::runtime::env`] supplies the mutable frame
//! state and virtual images/configuration strings that HUD expressions read, and
//! [`crate::hud::runtime::exec`] evaluates parsed statements and appends rendering
//! commands to a [`qf_render::canvas::Canvas`]. Public convenience exports are
//! available from this module and from [`crate::hud::runtime::env`] and
//! [`crate::hud::runtime::exec`].
#![allow(dead_code)]

/// HUD frame environment, state providers, and transient event tracking.
pub mod env;
/// HUD script parsing, cursor, and command execution support.
pub mod exec;
/// Shared weapon and rendering helpers.
pub mod widgets;

#[cfg(test)]
mod tests;

pub use env::*;
pub use exec::*;
