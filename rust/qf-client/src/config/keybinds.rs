//! Configurable character-key bindings for client actions.
//!
//! Bindings are stored as TOML under `[keys]`, for example:
//!
//! ```toml
//! [keys]
//! team_menu = "t"
//! loadout_menu = "l"
//! ```
//!
//! [`crate::config::keybinds::Keybinds::parse`] is side-effect free and reports unknown action names, malformed values,
//! and duplicate bindings as warning strings.  [`crate::config::keybinds::Keybinds::load`] falls back to defaults for a
//! missing file and reports read or TOML failures without preventing the client from starting.
//!
//! # Example
//!
//! ```
//! use qf_client::config::keybinds::Keybinds;
//! use qf_client::command::ClientCommand;
//!
//! let (binds, warnings) = Keybinds::parse(
//!     "[keys]\nteam_menu = \"T\"\nbogus = \"x\"\n",
//! );
//! assert!(warnings.iter().any(|warning| warning.contains("unknown action")));
//! assert_eq!(binds.action_for("t"), Some(qf_client::config::keybinds::Action::TeamMenu));
//! assert_eq!(binds.command_for("t"), Some(ClientCommand::OpenTeamMenu));
//! ```

use std::collections::BTreeMap;
use std::path::Path;

use serde::{Deserialize, Serialize};

use crate::command::{ClientCommand, LoadoutMenuId};

/// Character-configurable client action.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Action {
    /// Play the in-client test sound.
    SoundTest,
    /// Drop the bomb through the `drop` game command.
    DropBomb,
    /// Commit suicide through the `suicide` game command.
    Suicide,
    /// Open the loadout menu.
    LoadoutMenu,
    /// Open the team-selection menu.
    TeamMenu,
    /// Open the HUD settings screen.
    HudEditor,
}

impl Action {
    /// Every configurable action, in stable configuration and duplicate-check order.
    pub const ALL: [Action; 6] = [
        Action::SoundTest,
        Action::DropBomb,
        Action::Suicide,
        Action::LoadoutMenu,
        Action::TeamMenu,
        Action::HudEditor,
    ];

    /// TOML action name and textual key used by configuration diagnostics.
    pub fn name(self) -> &'static str {
        match self {
            Action::SoundTest => "sound_test",
            Action::DropBomb => "drop_bomb",
            Action::Suicide => "suicide",
            Action::LoadoutMenu => "loadout_menu",
            Action::TeamMenu => "team_menu",
            Action::HudEditor => "hud_editor",
        }
    }

    /// Character assigned when no override or when a duplicate/invalid override is discarded.
    pub fn default_key(self) -> char {
        match self {
            Action::SoundTest => 'b',
            Action::DropBomb => 'g',
            Action::Suicide => 'k',
            Action::LoadoutMenu => 'l',
            Action::TeamMenu => 'm',
            Action::HudEditor => 'h',
        }
    }
}

#[derive(Default, Serialize, Deserialize)]
struct File {
    #[serde(default)]
    keys: BTreeMap<String, String>,
}

/// Effective character bindings for the configurable client actions.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Keybinds {
    keys: BTreeMap<Action, char>,
}

/// Builds the six default character bindings from [`Action::ALL`].
impl Default for Keybinds {
    fn default() -> Self {
        Self {
            keys: Action::ALL
                .iter()
                .map(|action| (*action, action.default_key()))
                .collect(),
        }
    }
}

impl Keybinds {
    /// Return the effective character for an action.
    ///
    /// The configured value is returned; this also falls back to [`Action::default_key`] if
    /// the in-memory map does not contain the action.
    pub fn key(&self, action: Action) -> char {
        self.keys
            .get(&action)
            .copied()
            .unwrap_or_else(|| action.default_key())
    }

    /// Find the action for a single-character typed string.
    ///
    /// The input is ASCII-lowercased and must contain exactly one Unicode character.
    /// Two-character strings and characters without a binding return `None`.
    pub fn action_for(&self, typed: &str) -> Option<Action> {
        let mut chars = typed.chars();
        let c = chars.next()?.to_ascii_lowercase();
        if chars.next().is_some() {
            return None;
        }
        Action::ALL
            .into_iter()
            .find(|action| self.key(*action) == c)
    }

    /// Translate a typed character into the client's corresponding command.
    ///
    /// `drop` and `suicide` become free-form [`crate::command::ClientCommand::GameCommand`] values, while
    /// loadout, team, sound, and HUD editor actions map to their direct UI or session
    /// commands.
    pub fn command_for(&self, typed: &str) -> Option<ClientCommand> {
        match self.action_for(typed)? {
            Action::SoundTest => Some(ClientCommand::PlayTestSound),
            Action::DropBomb => Some(ClientCommand::GameCommand {
                name: "drop".into(),
                args: String::new(),
            }),
            Action::Suicide => Some(ClientCommand::GameCommand {
                name: "suicide".into(),
                args: String::new(),
            }),
            Action::LoadoutMenu => Some(ClientCommand::OpenLoadoutMenu(LoadoutMenuId::Loadout)),
            Action::TeamMenu => Some(ClientCommand::OpenTeamMenu),
            Action::HudEditor => Some(ClientCommand::OpenHudSettings),
        }
    }

    /// Parse a TOML keybind document and collect recoverable warnings.
    ///
    /// Valid action names are the values returned by [`Action::name`].  Each value must be one
    /// printable non-space character; it is lowercased in the returned map.  Unknown names,
    /// malformed values, and duplicate bindings are ignored or reset according to
    /// [`Action::ALL`] order.  Broken TOML returns the default map and one `invalid keybinds`
    /// warning.
    pub fn parse(text: &str) -> (Self, Vec<String>) {
        let mut warnings = Vec::new();
        let file: File = match toml::from_str(text) {
            Ok(file) => file,
            Err(error) => return (Self::default(), vec![format!("invalid keybinds: {error}")]),
        };
        let mut binds = Self::default();
        for (name, value) in &file.keys {
            let Some(action) = Action::ALL.into_iter().find(|action| action.name() == name) else {
                warnings.push(format!("unknown action `{name}`"));
                continue;
            };
            let mut chars = value.chars();
            match (chars.next(), chars.next()) {
                (Some(c), None) if c.is_ascii_graphic() && c != ' ' => {
                    binds.keys.insert(action, c.to_ascii_lowercase());
                }
                _ => warnings.push(format!("`{name}`: expected a single printable key")),
            }
        }
        for (index, action) in Action::ALL.iter().enumerate() {
            let key = binds.key(*action);
            if Action::ALL[..index]
                .iter()
                .any(|earlier| binds.key(*earlier) == key)
            {
                warnings.push(format!("`{}`: key `{key}` already bound", action.name()));
                binds.keys.insert(*action, action.default_key());
            }
        }
        (binds, warnings)
    }

    /// Load keybinds from [`crate::config::paths::keybinds_path`], or return defaults.
    ///
    /// If no platform config directory can be resolved, this method skips filesystem access
    /// and returns defaults.  If the file is absent, [`Self::load`] also uses defaults.
    pub fn load_default() -> (Self, Vec<String>) {
        match crate::config::paths::keybinds_path() {
            Some(path) => Self::load(&path),
            None => (Self::default(), Vec::new()),
        }
    }

    /// Load and parse keybinds from an explicit path.
    ///
    /// A missing file silently yields defaults.  Read errors and TOML errors yield defaults
    /// plus a warning string containing the path or TOML diagnostic.
    pub fn load(path: &Path) -> (Self, Vec<String>) {
        match std::fs::read_to_string(path) {
            Ok(text) => Self::parse(&text),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                (Self::default(), Vec::new())
            }
            Err(error) => (
                Self::default(),
                vec![format!("{}: {error}", path.display())],
            ),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_map_back_to_actions() {
        let binds = Keybinds::default();
        for action in Action::ALL {
            assert_eq!(
                binds.action_for(&action.default_key().to_string()),
                Some(action)
            );
        }
        assert_eq!(binds.action_for("M"), Some(Action::TeamMenu));
        assert_eq!(binds.action_for("mm"), None);
        assert_eq!(binds.action_for("z"), None);
    }

    #[test]
    fn commands_map_to_client_commands() {
        let binds = Keybinds::default();
        assert_eq!(binds.command_for("b"), Some(ClientCommand::PlayTestSound));
        assert_eq!(
            binds.command_for("g"),
            Some(ClientCommand::GameCommand {
                name: "drop".into(),
                args: String::new()
            })
        );
        assert_eq!(
            binds.command_for("l"),
            Some(ClientCommand::OpenLoadoutMenu(LoadoutMenuId::Loadout))
        );
    }

    #[test]
    fn overrides_apply_and_unknown_is_warned() {
        let (binds, warnings) = Keybinds::parse("[keys]\nteam_menu = \"T\"\nbogus = \"x\"\n");
        assert_eq!(binds.action_for("t"), Some(Action::TeamMenu));
        assert_eq!(binds.action_for("m"), None);
        assert_eq!(warnings.len(), 1);
    }

    #[test]
    fn duplicates_and_invalid_values_fall_back() {
        let (binds, warnings) =
            Keybinds::parse("[keys]\nteam_menu = \"l\"\nloadout_menu = \"\"\nsuicide = \"ab\"\n");
        assert_eq!(binds.key(Action::LoadoutMenu), 'l');
        assert_eq!(binds.key(Action::TeamMenu), 'm');
        assert_eq!(binds.key(Action::Suicide), 'k');
        assert_eq!(warnings.len(), 3);
    }

    #[test]
    fn broken_toml_gives_defaults() {
        let (binds, warnings) = Keybinds::parse("[keys");
        assert_eq!(binds, Keybinds::default());
        assert_eq!(warnings.len(), 1);
    }
}
