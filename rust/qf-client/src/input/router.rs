//! Winit event translation from UI/game context into input state and commands.

use winit::event::{ElementState, MouseButton, MouseScrollDelta};
use winit::keyboard::{Key, KeyCode, NamedKey};

use crate::command::{ClientCommand, CommandQueue, InputContext};
use crate::config::keybinds::Keybinds;

use super::state::{InputState, SENSITIVITY_STEP};

#[derive(Clone, Debug, PartialEq)]
pub enum UiKeyEvent {
    Quit,
    ToggleFullscreen,
    OpenPauseMenu,
    AdjustSensitivity(f32),
    ToggleRecording,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MenuNavKey {
    Up,
    Down,
    Activate,
    Back,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EditorNavKey {
    Next,
    Previous,
    Save,
    Cancel,
}

#[allow(clippy::too_many_arguments)]
pub fn route_keyboard_input(
    state: &mut InputState,
    keybinds: &Keybinds,
    context: InputContext,
    code: Option<KeyCode>,
    logical: &Key,
    element_state: ElementState,
    repeat: bool,
    queue: &mut CommandQueue,
) {
    if let Some(code) = code {
        if element_state == ElementState::Pressed {
            state.pressed_keys.insert(code);
        } else {
            state.pressed_keys.remove(&code);
        }
    }
    if context == InputContext::Menu {
        if element_state == ElementState::Pressed && !repeat {
            match logical {
                Key::Named(NamedKey::F11) => queue.push(ClientCommand::ToggleFullscreen),
                Key::Named(NamedKey::Enter) if state.alt_held() => {
                    queue.push(ClientCommand::ToggleFullscreen)
                }
                Key::Named(NamedKey::Escape) if state.shift_held() => {
                    queue.push(ClientCommand::Quit)
                }
                Key::Named(NamedKey::F9) => queue.push(ClientCommand::ToggleRecording),
                _ => {}
            }
        }
        return;
    }
    if context != InputContext::Game || element_state != ElementState::Pressed || repeat {
        return;
    }

    match logical {
        Key::Named(NamedKey::F11) => queue.push(ClientCommand::ToggleFullscreen),
        Key::Named(NamedKey::Enter) if state.alt_held() => {
            queue.push(ClientCommand::ToggleFullscreen)
        }
        Key::Named(NamedKey::Escape) => {
            if state.shift_held() {
                queue.push(ClientCommand::Quit);
            } else {
                queue.push(ClientCommand::OpenPauseMenu);
            }
        }
        Key::Character(key) if key.as_ref() == "+" || key.as_ref() == "=" => {
            let sensitivity = state.adjust_sensitivity(SENSITIVITY_STEP);
            queue.push(ClientCommand::AdjustSensitivity(sensitivity));
        }
        Key::Character(key) if key.as_ref() == "-" || key.as_ref() == "_" => {
            let sensitivity = state.adjust_sensitivity(-SENSITIVITY_STEP);
            queue.push(ClientCommand::AdjustSensitivity(sensitivity));
        }
        Key::Named(NamedKey::F9) => queue.push(ClientCommand::ToggleRecording),
        Key::Character(typed) if !state.weapon_input.select_key(typed.as_ref()) => {
            if let Some(command) = keybinds.command_for(typed.as_ref()) {
                queue.push(command);
            }
        }
        _ => {}
    }
}

pub fn translate_keyboard_input(
    state: &mut InputState,
    keybinds: &Keybinds,
    context: InputContext,
    code: Option<KeyCode>,
    logical: &Key,
    element_state: ElementState,
    repeat: bool,
) -> Vec<ClientCommand> {
    let mut queue = CommandQueue::default();
    route_keyboard_input(
        state,
        keybinds,
        context,
        code,
        logical,
        element_state,
        repeat,
        &mut queue,
    );
    queue.drain().collect()
}

pub fn route_mouse_input(
    state: &mut InputState,
    button: MouseButton,
    element_state: ElementState,
    ui_active: bool,
) {
    match button {
        MouseButton::Left => {
            if element_state == ElementState::Pressed && !state.mouse_grabbed {
                // The host window performs the actual grab; state consumers mark grabbing afterward.
            }
            state.weapon_input.set_fire(
                element_state == ElementState::Pressed && state.mouse_grabbed && !ui_active,
            );
        }
        MouseButton::Right => {
            state.right_mouse_down = element_state == ElementState::Pressed;
        }
        _ => {}
    }
}

pub fn route_mouse_wheel(state: &mut InputState, delta: MouseScrollDelta, ui_active: bool) {
    if !state.mouse_grabbed || ui_active {
        return;
    }
    let lines = match delta {
        MouseScrollDelta::LineDelta(_, y) => y,
        MouseScrollDelta::PixelDelta(position) => position.y as f32 / 40.0,
    };
    state.weapon_input.cycle(-(lines.round() as i32));
}

pub fn route_cursor_moved(state: &mut InputState, x: f64, y: f64) {
    state.cursor = [x as f32, y as f32];
}

pub fn route_focused(state: &mut InputState, focused: bool, ui_active: bool) {
    if focused {
        if !ui_active {
            state.set_grab_state(true);
        }
    } else {
        state.on_focus_lost();
    }
}

pub fn menu_key_for(logical: &Key, shift: bool, alt: bool) -> Option<MenuNavKey> {
    match logical {
        Key::Named(NamedKey::ArrowUp) => Some(MenuNavKey::Up),
        Key::Named(NamedKey::ArrowDown) => Some(MenuNavKey::Down),
        Key::Named(NamedKey::Enter) if !alt => Some(MenuNavKey::Activate),
        Key::Named(NamedKey::Escape) if !shift => Some(MenuNavKey::Back),
        _ => None,
    }
}

pub fn editor_key_for(logical: &Key, shift: bool) -> Option<EditorNavKey> {
    match logical {
        Key::Named(NamedKey::Tab) if shift => Some(EditorNavKey::Previous),
        Key::Named(NamedKey::Tab) => Some(EditorNavKey::Next),
        Key::Named(NamedKey::Enter) => Some(EditorNavKey::Save),
        Key::Named(NamedKey::Escape) => Some(EditorNavKey::Cancel),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn routes_fullscreen_quit_escape_and_recording() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        let binds = Keybinds::default();
        let mut queue = CommandQueue::default();
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Game,
            Some(KeyCode::F11),
            &Key::Named(NamedKey::F11),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Game,
            Some(KeyCode::Escape),
            &Key::Named(NamedKey::Escape),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        assert_eq!(
            queue.drain().collect::<Vec<_>>(),
            vec![
                ClientCommand::ToggleFullscreen,
                ClientCommand::OpenPauseMenu
            ]
        );
    }

    #[test]
    fn routes_sensitivity_weapons_and_keybind_commands() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        let binds = Keybinds::default();
        let mut queue = CommandQueue::default();
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Game,
            None,
            &Key::Character("+".into()),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Game,
            None,
            &Key::Character("5".into()),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Game,
            None,
            &Key::Character("g".into()),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        let commands = queue.drain().collect::<Vec<_>>();
        assert!(matches!(
            commands.first(),
            Some(ClientCommand::AdjustSensitivity(3.5))
        ));
        assert!(commands.contains(&ClientCommand::GameCommand {
            name: "drop".into(),
            args: String::new()
        }));
    }

    #[test]
    fn menu_context_allows_only_named_global_shortcuts() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        let binds = Keybinds::default();
        let mut queue = CommandQueue::default();

        state.pressed_keys.insert(KeyCode::ShiftLeft);
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Menu,
            Some(KeyCode::Escape),
            &Key::Named(NamedKey::Escape),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        assert_eq!(
            menu_key_for(&Key::Named(NamedKey::Escape), true, false),
            None
        );

        state.pressed_keys.remove(&KeyCode::ShiftLeft);
        state.pressed_keys.insert(KeyCode::AltLeft);
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Menu,
            Some(KeyCode::Enter),
            &Key::Named(NamedKey::Enter),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        assert_eq!(
            menu_key_for(&Key::Named(NamedKey::Enter), false, true),
            None
        );

        state.pressed_keys.remove(&KeyCode::AltLeft);
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Menu,
            Some(KeyCode::F9),
            &Key::Named(NamedKey::F9),
            ElementState::Pressed,
            false,
            &mut queue,
        );
        route_keyboard_input(
            &mut state,
            &binds,
            InputContext::Menu,
            Some(KeyCode::KeyG),
            &Key::Character("g".into()),
            ElementState::Pressed,
            false,
            &mut queue,
        );

        assert_eq!(
            queue.drain().collect::<Vec<_>>(),
            vec![
                ClientCommand::Quit,
                ClientCommand::ToggleFullscreen,
                ClientCommand::ToggleRecording,
            ]
        );
    }
    #[test]
    fn mouse_wheel_mouse_and_focus_update_input() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.set_grab_state(true);
        route_mouse_input(&mut state, MouseButton::Right, ElementState::Pressed, false);
        assert!(state.right_mouse_down);
        route_mouse_wheel(&mut state, MouseScrollDelta::LineDelta(0.0, 1.0), false);
        route_cursor_moved(&mut state, 12.0, 34.0);
        assert_eq!(state.cursor, [12.0, 34.0]);
        route_focused(&mut state, false, false);
        assert!(!state.mouse_grabbed);
    }
}
