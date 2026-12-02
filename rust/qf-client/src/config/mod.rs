//! User configuration paths and configurable character key bindings.
//!
//! [`crate::config::keybinds`] loads TOML character bindings and translates typed characters into
//! [`crate::command::ClientCommand`] values.  [`crate::config::paths`] derives the platform-specific
//! QFusion configuration directory and the HUD/keybind file locations.

/// Character-key binding definitions and loading helpers.
pub mod keybinds;

/// Platform-specific QFusion configuration paths.
pub mod paths;
