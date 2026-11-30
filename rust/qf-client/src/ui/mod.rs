//! UI menus and the legacy HUD layout editor.

pub mod hud_editor;
pub mod loadout;
pub mod menu;

pub use hud_editor::{EditorKey, EditorOutcome, HudEditor};
pub use loadout::loadout_menu;
pub use menu::{Bounds, LobbyMenuContext, Menu, MenuItem, MenuKey, UiAction};

use crate::command::{InputContext, LoadoutMenuId, TeamChoice};
use crate::hud::layout::HudLayout;
use crate::session::Loadout;
use qf_render::canvas::{Canvas, Screen};

pub struct UiManager {
    pub menu: Menu,
    pub hud_editor: Option<HudEditor>,
    pub cursor: [f32; 2],
}

impl Default for UiManager {
    fn default() -> Self {
        Self {
            menu: Menu::pause(),
            hud_editor: None,
            cursor: [0.0, 0.0],
        }
    }
}

impl UiManager {
    pub fn is_active(&self) -> bool {
        self.menu.is_open() || self.hud_editor.is_some()
    }

    pub fn input_context(&self) -> InputContext {
        if self.hud_editor.is_some() {
            InputContext::HudEditor
        } else if self.menu.is_open() {
            InputContext::Menu
        } else {
            InputContext::Game
        }
    }

    pub fn open_pause(&mut self) {
        self.menu = Menu::pause();
        self.menu.open();
    }

    pub fn open_in_game(&mut self, ctx: &LobbyMenuContext) {
        self.hud_editor = None;
        self.menu = Menu::in_game(ctx);
        self.menu.open();
    }

    pub fn open_hud_settings(&mut self, layout: &HudLayout, available_huds: &[String]) {
        self.menu = Menu::hud_settings(layout, available_huds);
        self.menu.open();
    }

    pub fn refresh_hud_settings(
        &mut self,
        selected: usize,
        layout: &HudLayout,
        available_huds: &[String],
    ) {
        self.menu = Menu::hud_settings(layout, available_huds);
        self.menu.set_selected(selected);
        self.menu.open();
    }

    pub fn open_team(&mut self, current: TeamChoice) {
        self.menu = Menu::team(current);
        self.menu.open();
    }

    pub fn open_loadout(&mut self, loadout: &Loadout, id: LoadoutMenuId) {
        self.menu = loadout_menu(loadout, id);
        self.menu.open();
    }

    pub fn start_hud_editor(&mut self, layout: &HudLayout) {
        self.menu.close();
        self.hud_editor = Some(HudEditor::new(layout));
    }

    pub fn close_menu(&mut self) {
        self.menu.close();
        self.hud_editor = None;
    }

    pub fn pointer_hover(&mut self, screen: &Screen, cursor: [f32; 2]) {
        self.cursor = cursor;
        self.menu.hover(screen, cursor);
    }
    pub fn pointer_move(&mut self, screen: &Screen, cursor: [f32; 2]) -> EditorOutcome {
        self.cursor = cursor;
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_move(screen, cursor)
        } else {
            EditorOutcome::None
        }
    }
    pub fn pointer_down(&mut self, screen: &Screen, cursor: [f32; 2]) {
        self.cursor = cursor;
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_down(screen, cursor);
        }
    }
    pub fn pointer_up(&mut self) {
        if let Some(editor) = &mut self.hud_editor {
            editor.pointer_up();
        }
    }
    pub fn pointer_click(&mut self, screen: &Screen, cursor: [f32; 2]) -> Option<UiAction> {
        self.cursor = cursor;
        self.menu.click(screen, cursor)
    }

    pub fn key(&mut self, key: MenuKey) -> Option<UiAction> {
        self.menu.key(key)
    }
    pub fn editor_key(&mut self, key: EditorKey) -> EditorOutcome {
        if let Some(editor) = &mut self.hud_editor {
            editor.key(key)
        } else {
            EditorOutcome::None
        }
    }

    pub fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        self.menu.draw(screen, Some(self.cursor), canvas);
        if let Some(editor) = &self.hud_editor {
            editor.draw(screen, canvas);
        }
    }
}
