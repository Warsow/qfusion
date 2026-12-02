//! Platform-specific locations for persistent QFusion client configuration.

use std::path::PathBuf;

/// Resolve the base QFusion configuration directory.
///
/// On Windows this uses `%APPDATA%\qfusion`.  On other targets it uses
/// `$XDG_CONFIG_HOME/qfusion` when `XDG_CONFIG_HOME` is set, then `$HOME/.config/qfusion`.
/// `None` is returned when the platform-specific environment source is unavailable.
pub fn config_dir() -> Option<PathBuf> {
    let base = if cfg!(windows) {
        std::env::var_os("APPDATA").map(PathBuf::from)
    } else {
        std::env::var_os("XDG_CONFIG_HOME")
            .map(PathBuf::from)
            .or_else(|| std::env::var_os("HOME").map(|home| PathBuf::from(home).join(".config")))
    };
    base.map(|base| base.join("qfusion"))
}

/// Resolve the managed QFusion download cache directory.
///
/// This is <config_dir>/downloads/basewsw when [config_dir] succeeds, and
/// None otherwise. It only derives a path and does not create directories.
pub fn downloads_dir() -> Option<PathBuf> {
    config_dir().map(|dir| dir.join("downloads").join("basewsw"))
}

/// Resolve the optional HUD layout file path.
///
/// This is `<config_dir>/hud.toml` when [`config_dir`] succeeds, and `None` otherwise.
pub fn hud_layout_path() -> Option<PathBuf> {
    config_dir().map(|dir| dir.join("hud.toml"))
}

/// Resolve the optional character-key bindings file path.
///
/// This is `<config_dir>/keybinds.toml` when [`config_dir`] succeeds, and `None` otherwise.
pub fn keybinds_path() -> Option<PathBuf> {
    config_dir().map(|dir| dir.join("keybinds.toml"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn derived_paths_share_config_directory() {
        if let Some(config) = config_dir() {
            assert_eq!(hud_layout_path(), Some(config.join("hud.toml")));
            assert_eq!(keybinds_path(), Some(config.join("keybinds.toml")));
            assert_eq!(
                downloads_dir(),
                Some(config.join("downloads").join("basewsw"))
            );
        } else {
            assert_eq!(hud_layout_path(), None);
            assert_eq!(keybinds_path(), None);
            assert_eq!(downloads_dir(), None);
        }
    }
}
