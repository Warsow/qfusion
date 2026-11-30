use std::path::PathBuf;

/// User config directory for qfusion.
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

pub fn hud_layout_path() -> Option<PathBuf> {
    config_dir().map(|dir| dir.join("hud.toml"))
}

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
        } else {
            assert_eq!(hud_layout_path(), None);
            assert_eq!(keybinds_path(), None);
        }
    }
}
