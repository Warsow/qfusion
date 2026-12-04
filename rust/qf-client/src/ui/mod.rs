//! UI state for menus and the legacy HUD layout editor.
//!
//! [`crate::ui::UiManager`] owns the currently open menu and optional editor, routes pointer and keyboard
//! input to those states, and draws them onto the HUD canvas.  Menu actions are represented by
//! [`crate::command::ClientCommand`] values and are applied by the application command handler.
//! The module re-exports the menu toolkit and editor types used by event handling.

pub mod hud_editor;
pub mod loadout;
pub mod menu;

pub use hud_editor::{EditorKey, EditorOutcome, HudEditor};
use loadout::authoritative_page_id;
pub use loadout::options_menu;
pub use menu::{Bounds, LobbyMenuContext, Menu, MenuItem, MenuKey, UiAction};

use crate::command::{InputContext, LoadoutMenuId, TeamChoice};
use crate::hud::layout::HudLayout;
use qf_render::canvas::{Canvas, Screen};

/// Coordinates the active menu, legacy HUD editor, and cursor overlay.
///
/// Exactly one UI mode is intended to be active at a time: the editor supersedes menu input,
/// and opening or closing the menu/editor transitions the state through the methods below.
pub struct UiManager {
    /// Current pause, lobby, team, options, or HUD settings menu.
    pub menu: Menu,
    /// Working legacy HUD layout editor; `None` outside editor mode.
    pub hud_editor: Option<HudEditor>,
    /// Latest cursor position in screen pixels.
    pub cursor: [f32; 2],
    option_menu_id: Option<LoadoutMenuId>,
}

impl Default for UiManager {
    fn default() -> Self {
        Self {
            menu: Menu::pause(),
            hud_editor: None,
            cursor: [0.0, 0.0],
            option_menu_id: None,
        }
    }
}

impl UiManager {
    /// Return whether a menu or HUD editor is currently active.
    pub fn is_active(&self) -> bool {
        self.menu.is_open() || self.hud_editor.is_some()
    }

    /// Select the input context for the currently active UI.
    ///
    /// The HUD editor has priority over a menu, followed by menu, then game.
    pub fn input_context(&self) -> InputContext {
        if self.hud_editor.is_some() {
            InputContext::HudEditor
        } else if self.menu.is_open() {
            InputContext::Menu
        } else {
            InputContext::Game
        }
    }

    /// Replace the menu with the generic pause menu and open it.
    pub fn open_pause(&mut self) {
        self.option_menu_id = None;
        self.menu = Menu::pause();
        self.menu.open();
    }

    /// Replace the menu with the session-specific lobby/in-game menu and open it.
    ///
    /// This also clears the HUD editor state.
    pub fn open_in_game(&mut self, ctx: &LobbyMenuContext) {
        self.option_menu_id = None;
        self.hud_editor = None;
        self.menu = Menu::in_game(ctx);
        self.menu.open();
    }

    /// Replace the menu with a HUD settings menu for the supplied layout and presets.
    pub fn open_hud_settings(&mut self, layout: &HudLayout, available_huds: &[String]) {
        self.option_menu_id = None;
        self.menu = Menu::hud_settings(layout, available_huds);
        self.menu.open();
    }

    /// Rebuild the HUD settings menu and restore a bounded selected index.
    pub fn refresh_hud_settings(
        &mut self,
        selected: usize,
        layout: &HudLayout,
        available_huds: &[String],
    ) {
        self.option_menu_id = None;
        self.menu = Menu::hud_settings(layout, available_huds);
        self.menu.set_selected(selected);
        self.menu.open();
    }

    /// Replace the menu with team selection and open it.
    pub fn open_team(&mut self, current: TeamChoice) {
        self.option_menu_id = None;
        self.menu = Menu::team(current);
        self.menu.open();
    }

    /// Replace the menu with the requested schema-driven options page and open it.
    pub fn open_loadout(
        &mut self,
        schema: &[qf_protocol::GametypeOptionDef],
        values: &std::collections::BTreeMap<String, String>,
        id: LoadoutMenuId,
    ) {
        self.option_menu_id = Some(id.clone());
        self.menu = options_menu(schema, values, &id);
        self.menu.open();
    }

    /// Rebuild the open options page from authoritative values without losing its selection.
    pub fn refresh_loadout(
        &mut self,
        schema: &[qf_protocol::GametypeOptionDef],
        values: &std::collections::BTreeMap<String, String>,
    ) {
        let Some(id) = self.option_menu_id.clone() else {
            return;
        };
        let id = authoritative_page_id(schema, values, &id);
        self.option_menu_id = Some(id.clone());
        let selected = self.menu.selected();
        self.menu = options_menu(schema, values, &id);
        self.menu.open();
        self.menu.set_selected(selected);
    }

    /// Return the identifier for the currently open options page, if any.
    pub fn option_menu_id(&self) -> Option<&LoadoutMenuId> {
        self.option_menu_id.as_ref()
    }

    /// Close the menu and create a working HUD layout editor from `layout`.
    pub fn start_hud_editor(&mut self, layout: &HudLayout) {
        self.option_menu_id = None;
        self.menu.close();
        self.hud_editor = Some(HudEditor::new(layout));
    }

    /// Close the menu and remove the HUD editor.
    pub fn close_menu(&mut self) {
        self.option_menu_id = None;
        self.menu.close();
        self.hud_editor = None;
    }

    /// Update cursor state and hover-highlight the menu.
    pub fn pointer_hover(&mut self, screen: &Screen, cursor: [f32; 2]) {
        self.cursor = cursor;
        self.menu.hover(screen, cursor);
    }
    /// Update cursor state and forward pointer movement to the active HUD editor.
    ///
    /// Returns [`crate::ui::hud_editor::EditorOutcome::None`] when no editor is active.
    pub fn pointer_move(&mut self, screen: &Screen, cursor: [f32; 2]) -> EditorOutcome {
        self.cursor = cursor;
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_move(screen, cursor)
        } else {
            EditorOutcome::None
        }
    }
    /// Update cursor state and begin an editor drag for an element under the pointer.
    pub fn pointer_down(&mut self, screen: &Screen, cursor: [f32; 2]) {
        self.cursor = cursor;
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_down(screen, cursor);
        }
    }
    /// End an active HUD editor pointer drag.
    pub fn pointer_up(&mut self) {
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_up();
        }
    }
    /// Update cursor state and activate a menu item under the pointer.
    ///
    /// Clicking outside menu items or while the menu is closed returns `None`.
    pub fn pointer_click(&mut self, screen: &Screen, cursor: [f32; 2]) -> Option<UiAction> {
        self.cursor = cursor;
        self.menu.click(screen, cursor)
    }

    /// Route menu-key navigation and activation.
    pub fn key(&mut self, key: MenuKey) -> Option<UiAction> {
        self.menu.key(key)
    }
    /// Route a key to the active HUD editor.
    ///
    /// Returns [`crate::ui::hud_editor::EditorOutcome::None`] when no editor is active.
    pub fn editor_key(&mut self, key: EditorKey) -> EditorOutcome {
        if let Some(editor) = &mut self.hud_editor {
            editor.key(key)
        } else {
            EditorOutcome::None
        }
    }

    /// Draw the open menu and active legacy editor onto a HUD canvas.
    pub fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        self.menu.draw(screen, Some(self.cursor), canvas);
        if let Some(editor) = &self.hud_editor {
            editor.draw(screen, canvas);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_protocol::{GametypeOptionDef, OptionChoice, OptionKind};
    use std::collections::BTreeMap;

    #[test]
    fn refresh_moves_to_the_page_containing_the_authoritative_selection() {
        let choices = (0..20)
            .map(|index| OptionChoice {
                value: format!("choice{index}"),
                label: format!("Choice {index}"),
            })
            .collect();
        let schema = [GametypeOptionDef {
            id: "map".into(),
            label: "Map".into(),
            command: "map".into(),
            kind: OptionKind::SingleSelect,
            choices,
        }];
        let mut values = BTreeMap::from([("map".to_owned(), "choice1".to_owned())]);
        let mut ui = UiManager::default();
        ui.open_loadout(
            &schema,
            &values,
            LoadoutMenuId::Option {
                id: "map".into(),
                page: 0,
            },
        );
        assert_eq!(ui.menu.title(), "MAP [1/2]");
        values.insert("map".into(), "choice18".into());
        ui.refresh_loadout(&schema, &values);
        assert_eq!(ui.menu.title(), "MAP [2/2]");
        assert!(
            ui.menu
                .items()
                .iter()
                .any(|item| item.label == "> CHOICE 18")
        );
    }

    #[test]
    fn open_options_refreshes_from_authority_without_optimistic_mutation() {
        let schema = [GametypeOptionDef {
            id: "carrier".into(),
            label: "Carrier".into(),
            command: "carrier".into(),
            kind: OptionKind::Toggle,
            choices: vec![
                OptionChoice {
                    value: "on".into(),
                    label: "On".into(),
                },
                OptionChoice {
                    value: "off".into(),
                    label: "Off".into(),
                },
            ],
        }];
        let mut values = BTreeMap::from([("carrier".to_owned(), "on".to_owned())]);
        let mut ui = UiManager::default();
        ui.open_loadout(&schema, &values, LoadoutMenuId::Loadout);
        assert_eq!(ui.menu.items()[0].label, "CARRIER: ON");
        assert_eq!(
            ui.key(MenuKey::Activate),
            Some(UiAction::SetOption {
                command: "carrier".into(),
                args: "off".into()
            })
        );
        assert_eq!(ui.menu.items()[0].label, "CARRIER: ON");
        values.insert("carrier".into(), "off".into());
        ui.refresh_loadout(&schema, &values);
        assert_eq!(ui.menu.items()[0].label, "CARRIER: OFF");
        assert_eq!(ui.menu.selected(), 0);
    }
}
