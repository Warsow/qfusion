//! Command execution and cursor state for HUD programs.
//!
//! [`crate::hud::runtime::exec::HudExecutor`] walks a parsed [`qf_content::hud::HudProgram`] statement by
//! statement. Numerical expressions are evaluated against
//! [`HudEnv`], cursor and alignment state is
//! held in [`crate::hud::runtime::exec::CursorState`], and drawing statements
//! append canvas commands. The public [`crate::hud::runtime::exec::commands`] and
//! [`crate::hud::runtime::exec::cursor`] submodules contain implementation support;
//! [`crate::hud::runtime::exec::eval`] contains the statement evaluator.

/// Specialized clock, weapon, obituary, and model draw helpers.
pub mod commands;
/// Cursor, scaling, alignment, and custom-weapon state.
pub mod cursor;
/// Parsed HUD statement execution and expression evaluation.
pub mod eval;

pub use cursor::{CursorState, ScaleMode};
pub use eval::HudExecutor;
