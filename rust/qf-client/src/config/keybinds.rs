//! Configurable character-key bindings for client actions.

use std::collections::BTreeMap;
use std::path::Path;

use serde::{Deserialize, Serialize};

use crate::command::{ClientCommand, LoadoutMenuId};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Action {
    SoundTest,
    DropBomb,
    Suicide,
    LoadoutMenu,
    TeamMenu,
    HudEditor,
}

impl Action {
    pub const ALL: [Action; 6] = [
        Action::SoundTest,
        Action::DropBomb,
        Action::Suicide,
        Action::LoadoutMenu,
        Action::TeamMenu,
        Action::HudEditor,
    ];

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

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Keybinds {
    keys: BTreeMap<Action, char>,
}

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
    pub fn key(&self, action: Action) -> char {
        self.keys
            .get(&action)
            .copied()
            .unwrap_or_else(|| action.default_key())
    }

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

    pub fn load_default() -> (Self, Vec<String>) {
        match crate::config::paths::keybinds_path() {
            Some(path) => Self::load(&path),
            None => (Self::default(), Vec::new()),
        }
    }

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
