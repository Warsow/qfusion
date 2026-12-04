//! Immediate-mode menu toolkit drawn on the HUD [`qf_render::canvas::Canvas`].
//!
//! Pure layout, hit-testing and input handling (no window or GPU types). A menu never touches
//! gameplay state: it returns [`crate::ui::menu::UiAction`] values that the client applies at a frame boundary.
// Screens added by later PRs build on the full toolkit surface.
//!
//! # Example
//!
//! ```
//! use qf_client::ui::menu::{Menu, MenuKey, UiAction};
//!
//! let mut menu = Menu::pause();
//! menu.open();
//! assert_eq!(menu.key(MenuKey::Activate), Some(UiAction::ResumeGame));
//! assert_eq!(menu.key(MenuKey::Back), Some(UiAction::ResumeGame));
//! ```
#![allow(dead_code)]

use crate::command::{InputContext, TeamChoice};
use crate::session::GametypeKind;
use qf_render::canvas::{Canvas, Rect, Screen, text_size};

/// Menu action alias for a queued [`crate::command::ClientCommand`].
pub type UiAction = crate::command::ClientCommand;

/// Session snapshot fields used to construct the lobby/in-game menu.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LobbyMenuContext {
    /// Active gametype used for title and available menu actions.
    pub gametype: GametypeKind,
    /// Match state text such as warmup, countdown, playing, or postmatch.
    pub match_state: String,
    /// Current team choice used for team menus.
    pub team_choice: TeamChoice,
    /// Whether the local player is currently spectating.
    pub is_spectating: bool,
    /// Whether readiness controls should be shown.
    pub can_ready: bool,
    /// Whether the current player is ready.
    pub is_ready: bool,
    /// Whether the active gametype declares any schema-driven options.
    pub has_options: bool,
}

/// Logical menu navigation operations.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum MenuKey {
    /// Move to the previous item, wrapping at the menu boundary.
    Up,
    /// Move to the next item, wrapping at the menu boundary.
    Down,
    /// Activate the selected item.
    Activate,
    /// Use the menu's configured back action.
    Back,
}

/// A visible menu row and the command it produces.
#[derive(Clone, Debug, PartialEq)]
pub struct MenuItem {
    /// Text rendered in the menu.
    pub label: String,
    /// Command emitted on activation.
    pub action: UiAction,
}

/// Rectangle in screen pixels used for layout and hit testing.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Bounds {
    /// Left edge in screen pixels.
    pub x: f32,
    /// Top edge in screen pixels.
    pub y: f32,
    /// Width in screen pixels.
    pub w: f32,
    /// Height in screen pixels.
    pub h: f32,
}

impl Bounds {
    /// Return whether `point` is inside this rectangle.
    ///
    /// The right and bottom edges are exclusive: a point on `x + w` or `y + h` is outside.
    pub fn contains(&self, point: [f32; 2]) -> bool {
        point[0] >= self.x
            && point[0] < self.x + self.w
            && point[1] >= self.y
            && point[1] < self.y + self.h
    }

    fn rect(&self, color: [f32; 4]) -> Rect {
        Rect {
            x: self.x,
            y: self.y,
            w: self.w,
            h: self.h,
            color,
        }
    }
}

const PIXEL: f32 = 3.0;
const PAD: f32 = 4.0;
const MIN_CHARS: usize = 16;

fn options_item() -> MenuItem {
    MenuItem {
        label: "OPTIONS".into(),
        action: UiAction::OpenLoadoutMenu(crate::command::LoadoutMenuId::Loadout),
    }
}

/// Immediate-mode menu state and renderer.
///
/// A menu owns only title/items/open/selection state.  It translates pointer and keyboard input
/// to cloned [`UiAction`] commands and has no access to the simulation or window.
pub struct Menu {
    open: bool,
    title: String,
    items: Vec<MenuItem>,
    selected: usize,
    /// Command produced by Escape/back navigation.
    pub back_action: UiAction,
}

impl Menu {
    /// Create a closed menu with a title, items, and resume as the default back action.
    pub fn new(title: &str, items: Vec<MenuItem>) -> Self {
        Self {
            open: false,
            title: title.to_owned(),
            items,
            selected: 0,
            back_action: UiAction::ResumeGame,
        }
    }

    /// Set the action used by [`crate::ui::menu::MenuKey::Back`] and return the modified menu.
    pub fn set_back_action(mut self, action: UiAction) -> Self {
        self.back_action = action;
        self
    }

    /// Build the lobby/in-game menu for a session snapshot.
    ///
    /// Bomb titles include the recognized match phase; custom gametypes use their server name.
    /// Spectators receive Join and Spectate rows, and either role receives an options row only
    /// when the server declared a non-empty schema. HUD settings, the legacy layout editor, and
    /// Quit are appended.
    pub fn in_game(ctx: &LobbyMenuContext) -> Self {
        let title = match &ctx.gametype {
            GametypeKind::Bomb => {
                let phase = match ctx.match_state.as_str() {
                    "playing" => "LIVE".to_owned(),
                    "warmup" => "WARMUP".to_owned(),
                    "countdown" => "COUNTDOWN".to_owned(),
                    "postmatch" => "POSTMATCH".to_owned(),
                    state => state.to_uppercase(),
                };
                format!("BOMB - {phase}")
            }
            GametypeKind::Freeplay => "FREEPLAY".to_owned(),
            GametypeKind::Custom(name) if name.trim().is_empty() => "CUSTOM GAMETYPE".to_owned(),
            GametypeKind::Custom(name) => name.trim().to_uppercase(),
        };
        let mut items = Vec::new();
        if ctx.is_spectating {
            items.push(MenuItem {
                label: "JOIN".into(),
                action: UiAction::OpenTeamMenu,
            });
            items.push(MenuItem {
                label: "SPECTATE".into(),
                action: UiAction::ResumeGame,
            });
            if ctx.has_options {
                items.push(options_item());
            }
        } else {
            items.push(MenuItem {
                label: "RESUME".into(),
                action: UiAction::ResumeGame,
            });
            if ctx.can_ready {
                items.push(MenuItem {
                    label: if ctx.is_ready {
                        "NOT READY".to_owned()
                    } else {
                        "READY".to_owned()
                    },
                    action: UiAction::ToggleReady,
                });
            }
            if ctx.has_options {
                items.push(options_item());
            }
            items.push(MenuItem {
                label: "SWITCH TEAM".into(),
                action: UiAction::OpenTeamMenu,
            });
            items.push(MenuItem {
                label: "SPECTATE".into(),
                action: UiAction::SetTeam(TeamChoice::Spectator),
            });
        }
        items.push(MenuItem {
            label: "HUD SETTINGS".into(),
            action: UiAction::OpenHudSettings,
        });
        items.push(MenuItem {
            label: "LEGACY LAYOUT".into(),
            action: UiAction::OpenHudEditor,
        });
        items.push(MenuItem {
            label: "QUIT".into(),
            action: UiAction::Quit,
        });
        Self::new(&title, items).set_back_action(UiAction::ResumeGame)
    }

    /// Build the generic pause menu.
    ///
    /// It contains Resume, HUD Settings, Legacy Layout, and Quit.
    pub fn pause() -> Self {
        Self::new(
            "MENU",
            vec![
                MenuItem {
                    label: "RESUME".into(),
                    action: UiAction::ResumeGame,
                },
                MenuItem {
                    label: "HUD SETTINGS".into(),
                    action: UiAction::OpenHudSettings,
                },
                MenuItem {
                    label: "LEGACY LAYOUT".into(),
                    action: UiAction::OpenHudEditor,
                },
                MenuItem {
                    label: "QUIT".into(),
                    action: UiAction::Quit,
                },
            ],
        )
    }

    /// Build the HUD settings menu from layout toggles and available preset names.
    ///
    /// Speed modes `0`, `1`, `2`, and other values display OFF, BOTTOM, CENTER, and SWAP
    /// CLOCK respectively.  An unavailable preset name is displayed as `adem`.  Back returns
    /// to the in-game pause menu.
    pub fn hud_settings(layout: &crate::hud::layout::HudLayout, available_huds: &[String]) -> Self {
        let speed = match layout.show_speed {
            0 => "OFF",
            1 => "BOTTOM",
            2 => "CENTER",
            _ => "SWAP CLOCK",
        };
        let hud = if available_huds
            .iter()
            .any(|name| name.eq_ignore_ascii_case(&layout.hud))
        {
            &layout.hud
        } else {
            "adem"
        };
        Self::new(
            "HUD SETTINGS",
            vec![
                MenuItem {
                    label: format!("HUD: {}", hud.to_uppercase()),
                    action: UiAction::CycleHudPreset,
                },
                MenuItem {
                    label: format!("SPEED: {speed}"),
                    action: UiAction::CycleSpeedMode,
                },
                MenuItem {
                    label: format!("FPS: {}", if layout.show_fps { "ON" } else { "OFF" }),
                    action: UiAction::ToggleHudFps,
                },
                MenuItem {
                    label: format!(
                        "MINIMAP: {}",
                        if layout.show_minimap != 0 {
                            "ON"
                        } else {
                            "OFF"
                        }
                    ),
                    action: UiAction::ToggleHudMinimap,
                },
                MenuItem {
                    label: format!(
                        "KEYSTATE: {}",
                        if layout.show_pressed_keys {
                            "ON"
                        } else {
                            "OFF"
                        }
                    ),
                    action: UiAction::ToggleHudKeys,
                },
                MenuItem {
                    label: format!(
                        "STRAFE HUD: {}",
                        if layout.show_strafe { "ON" } else { "OFF" }
                    ),
                    action: UiAction::ToggleHudStrafe,
                },
                MenuItem {
                    label: format!(
                        "ITEM TIMERS: {}",
                        if layout.show_item_timers { "ON" } else { "OFF" }
                    ),
                    action: UiAction::ToggleHudTimers,
                },
                MenuItem {
                    label: format!("CROSSHAIR: {}", layout.crosshair.style.name()),
                    action: UiAction::CycleCrosshairStyle,
                },
                MenuItem {
                    label: "CROSSHAIR COLOR".into(),
                    action: UiAction::CycleCrosshairColor,
                },
                MenuItem {
                    label: "BACK".into(),
                    action: UiAction::BackToPause,
                },
            ],
        )
        .set_back_action(UiAction::BackToPause)
    }
    /// Build the team join screen.
    ///
    /// The current choice is marked with a leading `>` label.  The menu returns
    /// [`crate::command::ClientCommand::BackToPause`] for Escape/back.
    pub fn team(current: TeamChoice) -> Self {
        let item = |label: &str, choice: TeamChoice| MenuItem {
            label: if choice == current {
                format!("> {label}")
            } else {
                label.to_owned()
            },
            action: UiAction::SetTeam(choice),
        };
        Self::new(
            "JOIN TEAM",
            vec![
                item("ALPHA", TeamChoice::Alpha),
                item("BETA", TeamChoice::Beta),
                item("ANY TEAM", TeamChoice::AnyTeam),
                item("SPECTATE", TeamChoice::Spectator),
                MenuItem {
                    label: "BACK".into(),
                    action: UiAction::BackToPause,
                },
            ],
        )
        .set_back_action(UiAction::BackToPause)
    }

    /// Return the current menu title.
    pub fn title(&self) -> &str {
        &self.title
    }

    /// Return whether menu input and drawing are currently active.
    pub fn is_open(&self) -> bool {
        self.open
    }

    /// Translate open/closed state to `Menu` or `Game` input context.
    pub fn context(&self) -> InputContext {
        if self.open {
            InputContext::Menu
        } else {
            InputContext::Game
        }
    }

    /// Open the menu and reset selection to the first item.
    pub fn open(&mut self) {
        self.open = true;
        self.selected = 0;
    }

    /// Close the menu without changing its title/items/selection.
    pub fn close(&mut self) {
        self.open = false;
    }

    /// Close an open menu or open a closed menu.
    pub fn toggle(&mut self) {
        if self.open {
            self.close();
        } else {
            self.open();
        }
    }

    /// Set selection to a bounded item index.
    ///
    /// An empty menu keeps selection unchanged.
    pub fn set_selected(&mut self, index: usize) {
        if !self.items.is_empty() {
            self.selected = index.min(self.items.len() - 1);
        }
    }

    /// Return the current item index.
    pub fn selected(&self) -> usize {
        self.selected
    }

    /// Return all menu items in display order.
    pub fn items(&self) -> &[MenuItem] {
        &self.items
    }

    /// Calculate panel and item bounds in the supplied screen-pixel coordinate system.
    ///
    /// Layout width/height scale with [`qf_render::canvas::Screen::scale`]; the panel is centered in the screen.
    /// The returned item bounds exclude the outer panel padding.
    pub fn layout(&self, screen: &Screen) -> (Bounds, Vec<Bounds>) {
        let pixel = PIXEL * screen.scale;
        let pad = PAD * screen.scale;
        let chars = self
            .items
            .iter()
            .map(|i| i.label.chars().count())
            .chain([self.title.chars().count(), MIN_CHARS])
            .max()
            .unwrap_or(MIN_CHARS);
        let text = text_size(chars, pixel);
        let row = text[1] + pad * 2.0;
        let width = text[0] + pad * 4.0;
        let height = row * (self.items.len() as f32 + 1.0) + pad * 2.0;
        let panel = Bounds {
            x: (screen.width - width) * 0.5,
            y: (screen.height - height) * 0.5,
            w: width,
            h: height,
        };
        let items = (0..self.items.len())
            .map(|i| Bounds {
                x: panel.x + pad,
                y: panel.y + pad + row * (i as f32 + 1.0),
                w: width - pad * 2.0,
                h: row,
            })
            .collect();
        (panel, items)
    }

    /// Selects the item under the cursor, if any.
    pub fn hover(&mut self, screen: &Screen, cursor: [f32; 2]) {
        if !self.open {
            return;
        }
        let (_, items) = self.layout(screen);
        if let Some(i) = items.iter().position(|b| b.contains(cursor)) {
            self.selected = i;
        }
    }

    /// Activates the item under the cursor; clicks elsewhere do nothing.
    pub fn click(&mut self, screen: &Screen, cursor: [f32; 2]) -> Option<UiAction> {
        if !self.open {
            return None;
        }
        let (_, items) = self.layout(screen);
        let i = items.iter().position(|b| b.contains(cursor))?;
        self.selected = i;
        Some(self.items[i].action.clone())
    }

    /// Apply menu-key navigation and return an action only for activation/back.
    ///
    /// Up and Down wrap through the item list.  This method does nothing and returns `None`
    /// when the menu is closed or has no items.
    pub fn key(&mut self, key: MenuKey) -> Option<UiAction> {
        if !self.open || self.items.is_empty() {
            return None;
        }
        let count = self.items.len();
        match key {
            MenuKey::Up => self.selected = (self.selected + count - 1) % count,
            MenuKey::Down => self.selected = (self.selected + 1) % count,
            MenuKey::Activate => return Some(self.items[self.selected].action.clone()),
            MenuKey::Back => return Some(self.back_action.clone()),
        }
        None
    }

    /// Draw a dimmed-screen panel, title, items, selection, and optional cursor.
    ///
    /// Closed menus append nothing to `canvas`.  Screen coordinates and text scale use
    /// `screen.scale`; cursor, if supplied, is drawn as a small white square.
    pub fn draw(&self, screen: &Screen, cursor: Option<[f32; 2]>, canvas: &mut Canvas) {
        if !self.open {
            return;
        }
        let pixel = PIXEL * screen.scale;
        let pad = PAD * screen.scale;
        canvas.rects.push(
            Bounds {
                x: 0.0,
                y: 0.0,
                w: screen.width,
                h: screen.height,
            }
            .rect([0.0, 0.0, 0.0, 0.55]),
        );
        let (panel, items) = self.layout(screen);
        canvas.rects.push(panel.rect([0.08, 0.08, 0.1, 0.92]));
        let title = text_size(self.title.chars().count(), pixel);
        canvas.shadowed_text(
            &self.title,
            [panel.x + (panel.w - title[0]) * 0.5, panel.y + pad * 2.0],
            pixel,
            [1.0, 0.8, 0.2, 1.0],
        );
        for (i, (bounds, item)) in items.iter().zip(&self.items).enumerate() {
            let selected = i == self.selected;
            if selected {
                canvas.rects.push(bounds.rect([0.25, 0.3, 0.45, 0.9]));
            }
            let label = text_size(item.label.chars().count(), pixel);
            let color = if selected {
                [1.0, 1.0, 1.0, 1.0]
            } else {
                [0.75, 0.75, 0.75, 1.0]
            };
            canvas.shadowed_text(
                &item.label,
                [
                    bounds.x + (bounds.w - label[0]) * 0.5,
                    bounds.y + (bounds.h - label[1]) * 0.5,
                ],
                pixel,
                color,
            );
        }
        if let Some([x, y]) = cursor {
            let size = pixel * 3.0;
            canvas.rects.push(Rect {
                x,
                y,
                w: size,
                h: size,
                color: [1.0, 1.0, 1.0, 1.0],
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SCREEN: Screen = Screen {
        width: 1000.0,
        height: 600.0,
        scale: 1.0,
    };

    fn open_menu() -> Menu {
        let mut menu = Menu::pause();
        menu.open();
        menu
    }

    #[test]
    fn closed_menu_routes_to_game_and_ignores_input() {
        let mut menu = Menu::pause();
        assert_eq!(menu.context(), InputContext::Game);
        assert_eq!(menu.key(MenuKey::Activate), None);
        assert_eq!(menu.click(&SCREEN, [500.0, 300.0]), None);
        let mut canvas = Canvas::default();
        menu.draw(&SCREEN, None, &mut canvas);
        assert!(canvas.rects.is_empty());
    }

    #[test]
    fn team_menu_marks_current_and_emits_choices() {
        let mut menu = Menu::team(TeamChoice::Beta);
        menu.open();
        let labels: Vec<_> = menu.items().iter().map(|i| i.label.as_str()).collect();
        assert_eq!(labels, ["ALPHA", "> BETA", "ANY TEAM", "SPECTATE", "BACK"]);
        assert_eq!(menu.back_action, UiAction::BackToPause);
        assert_eq!(
            menu.key(MenuKey::Activate),
            Some(UiAction::SetTeam(TeamChoice::Alpha))
        );
        menu.set_selected(2);
        assert_eq!(
            menu.key(MenuKey::Activate),
            Some(UiAction::SetTeam(TeamChoice::AnyTeam))
        );
        menu.set_selected(4);
        assert_eq!(menu.key(MenuKey::Back), Some(UiAction::BackToPause));
    }

    #[test]
    fn in_game_spectator_menu_uses_join_and_spectate() {
        let ctx = LobbyMenuContext {
            gametype: GametypeKind::Bomb,
            match_state: "warmup".into(),
            team_choice: TeamChoice::Spectator,
            is_spectating: true,
            can_ready: false,
            is_ready: false,
            has_options: true,
        };
        let menu = Menu::in_game(&ctx);
        assert_eq!(menu.title.as_str(), "BOMB - WARMUP");
        assert_eq!(
            menu.items()
                .iter()
                .map(|i| i.label.as_str())
                .collect::<Vec<_>>(),
            [
                "JOIN",
                "SPECTATE",
                "OPTIONS",
                "HUD SETTINGS",
                "LEGACY LAYOUT",
                "QUIT"
            ]
        );
    }

    #[test]
    fn in_game_bomb_ready_live_and_freeplay_titles() {
        let not_ready = LobbyMenuContext {
            gametype: GametypeKind::Bomb,
            match_state: "warmup".into(),
            team_choice: TeamChoice::Alpha,
            is_spectating: false,
            can_ready: true,
            is_ready: false,
            has_options: true,
        };
        let menu = Menu::in_game(&not_ready);
        assert_eq!(menu.title.as_str(), "BOMB - WARMUP");
        assert!(menu.items().iter().any(|i| i.label == "READY"));
        let ready = LobbyMenuContext {
            is_ready: true,
            match_state: "countdown".into(),
            ..not_ready.clone()
        };
        assert!(
            Menu::in_game(&ready)
                .items()
                .iter()
                .any(|i| i.label == "NOT READY")
        );
        let live = LobbyMenuContext {
            match_state: "playing".into(),
            is_ready: false,
            can_ready: false,
            ..not_ready.clone()
        };
        assert_eq!(Menu::in_game(&live).title.as_str(), "BOMB - LIVE");
        let freeplay = LobbyMenuContext {
            gametype: GametypeKind::Freeplay,
            match_state: "playing".into(),
            is_ready: false,
            can_ready: false,
            ..not_ready
        };
        assert_eq!(Menu::in_game(&freeplay).title.as_str(), "FREEPLAY");
    }

    #[test]
    fn custom_gametype_title_is_not_mislabeled_as_bomb_and_options_are_schema_gated() {
        let custom = LobbyMenuContext {
            gametype: GametypeKind::Custom("Arena-X".into()),
            match_state: "playing".into(),
            team_choice: TeamChoice::Alpha,
            is_spectating: true,
            can_ready: false,
            is_ready: false,
            has_options: true,
        };
        let menu = Menu::in_game(&custom);
        assert_eq!(menu.title(), "ARENA-X");
        assert!(menu.items().iter().any(|item| item.label == "OPTIONS"));

        let empty_schema = LobbyMenuContext {
            has_options: false,
            ..custom
        };
        assert!(
            !Menu::in_game(&empty_schema)
                .items()
                .iter()
                .any(|item| item.label == "OPTIONS")
        );
    }

    #[test]
    fn toggle_switches_context() {
        let mut menu = Menu::pause();
        menu.toggle();
        assert_eq!(menu.context(), InputContext::Menu);
        menu.toggle();
        assert_eq!(menu.context(), InputContext::Game);
    }

    #[test]
    fn keys_wrap_and_activate() {
        let mut menu = open_menu();
        assert_eq!(menu.key(MenuKey::Up), None);
        assert_eq!(menu.selected(), 3);
        assert_eq!(menu.key(MenuKey::Activate), Some(UiAction::Quit));
        menu.key(MenuKey::Down);
        assert_eq!(menu.selected(), 0);
        assert_eq!(menu.key(MenuKey::Activate), Some(UiAction::ResumeGame));
        assert_eq!(menu.key(MenuKey::Back), Some(UiAction::ResumeGame));
    }

    #[test]
    fn layout_is_centered_and_items_inside_panel() {
        let menu = open_menu();
        let (panel, items) = menu.layout(&SCREEN);
        assert!((panel.x + panel.w * 0.5 - 500.0).abs() < 0.01);
        assert!((panel.y + panel.h * 0.5 - 300.0).abs() < 0.01);
        assert_eq!(items.len(), 4);
        for b in &items {
            assert!(panel.contains([b.x, b.y]));
            assert!(panel.contains([b.x + b.w - 1.0, b.y + b.h - 1.0]));
        }
        assert!(items[0].y + items[0].h <= items[1].y);
    }

    #[test]
    fn hover_and_click_hit_test_items() {
        let mut menu = open_menu();
        let (_, items) = menu.layout(&SCREEN);
        let center = |b: &Bounds| [b.x + b.w * 0.5, b.y + b.h * 0.5];
        menu.hover(&SCREEN, center(&items[1]));
        assert_eq!(menu.selected(), 1);
        assert_eq!(
            menu.click(&SCREEN, center(&items[0])),
            Some(UiAction::ResumeGame)
        );
        assert_eq!(menu.click(&SCREEN, [1.0, 1.0]), None);
    }

    #[test]
    fn layout_scales_with_dpi() {
        let menu = open_menu();
        let (a, _) = menu.layout(&SCREEN);
        let (b, _) = menu.layout(&Screen {
            scale: 2.0,
            ..SCREEN
        });
        assert!((b.w - a.w * 2.0).abs() < 0.01);
    }

    #[test]
    fn draw_stays_inside_screen() {
        let menu = open_menu();
        let mut canvas = Canvas::default();
        menu.draw(&SCREEN, Some([10.0, 10.0]), &mut canvas);
        assert!(canvas.rects.len() > 4);
        for r in &canvas.rects {
            assert!(r.x >= 0.0 && r.y >= 0.0);
            assert!(r.x + r.w <= SCREEN.width + 0.01 && r.y + r.h <= SCREEN.height + 0.01);
        }
    }
}
