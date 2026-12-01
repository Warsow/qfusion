use std::sync::Arc;
use std::time::Instant;

use qf_content::assets::AssetManager;

use winit::application::ApplicationHandler;
use winit::event::{DeviceEvent, DeviceId, ElementState, MouseButton, WindowEvent};
use winit::event_loop::ActiveEventLoop;
use winit::keyboard::{Key, PhysicalKey};
use winit::window::{Fullscreen, Window, WindowId};

use crate::audio::GameSound;
use crate::cli::CliOptions;
use crate::command::{ClientCommand, CommandQueue};
use crate::config::keybinds::Keybinds;
use crate::content::{LoadedMap, load_content};
use crate::hud::HudController;
use crate::input::{
    InputState, route_cursor_moved, route_focused, route_keyboard_input, route_mouse_input,
    route_mouse_wheel,
};
use crate::session::{ActiveSession, ClientSession, MovementRecorder};
use crate::ui::{MenuKey, UiManager};
pub struct App {
    pub window: Option<Arc<Window>>,
    pub renderer: Option<qf_render::Renderer>,
    pub audio: Option<GameSound>,
    pub map: LoadedMap,
    pub assets: Arc<AssetManager>,
    pub session: ActiveSession,
    pub input: InputState,
    pub commands: CommandQueue,
    pub keybinds: Keybinds,
    pub hud: HudController,
    pub ui: UiManager,
    pub recorder: MovementRecorder,
    pub fx: qf_render::fx::Fx,
    pub start_instant: Instant,
    pub last_frame: Option<Instant>,
    pub fullscreen: bool,
    pub trace_frames: Option<u64>,
    pub traced_frames: u64,
}

impl App {
    pub fn new(
        options: &CliOptions,
        map: LoadedMap,
        mut session: ActiveSession,
        trace_frames: Option<u64>,
    ) -> Self {
        let assets = Arc::new(load_content(&options.game_dirs, map.map_pk3()));
        session.set_asset_manager(Arc::clone(&assets));
        let input = InputState::new(session.view().1, options.sensitivity, options.fov);
        let hud = HudController::new(&assets, &map, options.hud_override.as_deref());
        let (keybinds, warnings) = Keybinds::load_default();
        for warning in warnings {
            tracing::warn!(%warning, "keybind ignored");
        }
        let mut app = Self {
            window: None,
            renderer: None,
            audio: None,
            map,
            assets,
            session,
            input,
            commands: CommandQueue::default(),
            keybinds,
            hud,
            ui: UiManager::default(),
            recorder: MovementRecorder::default(),
            fx: qf_render::fx::Fx::default(),
            start_instant: Instant::now(),
            last_frame: None,
            fullscreen: options.fullscreen,
            trace_frames,
            traced_frames: 0,
        };
        app.start_audio();
        if let Some(path) = &options.record_path {
            app.start_recording(Some(path.clone()));
        }
        app
    }
}

impl ApplicationHandler for App {
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        if self.window.is_some() {
            return;
        }
        let attrs = Window::default_attributes()
            .with_title("qfusion - WASD move, Space jump, C crouch, Right mouse dash, Shift zoom, R/F or Space/C fly up/down, arrows look, B test sound, +/- sensitivity, F11/Alt+Enter fullscreen, M team, L loadout, Esc menu, Shift+Esc quit")
            .with_fullscreen(self.fullscreen.then_some(Fullscreen::Borderless(None)));
        let window = match event_loop.create_window(attrs) {
            Ok(window) => Arc::new(window),
            Err(error) => {
                tracing::error!(%error, "failed to create window");
                event_loop.exit();
                return;
            }
        };
        let size = window.inner_size();
        let movers = self.session.movers();
        let entity_assets = self.session.entity_asset_requirements();
        let static_assets = self.session.static_asset_references().unwrap_or_default();
        match qf_render::Renderer::new(
            self.input.fov,
            Arc::clone(&window),
            (size.width, size.height),
            &self.assets,
            &self.map.render_map_data(&movers),
            &entity_assets,
            &static_assets,
        ) {
            Ok(renderer) => self.renderer = Some(renderer),
            Err(error) => {
                tracing::error!(%error, "failed to initialize renderer");
                event_loop.exit();
                return;
            }
        }
        self.window = Some(window);
        if self.session.is_spectating() {
            self.open_in_game_menu();
        } else {
            self.set_mouse_grab(true);
        }
        self.window.as_ref().expect("window").request_redraw();
    }

    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _id: DeviceId, event: DeviceEvent) {
        if let DeviceEvent::MouseMotion { delta } = event {
            self.input.on_mouse_motion(delta);
        }
    }

    fn window_event(&mut self, event_loop: &ActiveEventLoop, _id: WindowId, event: WindowEvent) {
        match event {
            WindowEvent::CloseRequested => event_loop.exit(),
            WindowEvent::KeyboardInput { event, .. } => {
                let code = match event.physical_key {
                    PhysicalKey::Code(code) => Some(code),
                    _ => None,
                };
                if let Some(code) = code {
                    self.input.update_physical_key(code, event.state);
                }
                if event.state == ElementState::Pressed && !event.repeat {
                    if self.ui.hud_editor.is_some() {
                        let key = crate::app_commands::hud_editor_key(
                            &event.logical_key,
                            self.input.shift_held(),
                        );
                        if let Some(key) = key {
                            let outcome = self.ui.editor_key(key);
                            self.finish_editor(outcome);
                        }
                        return;
                    }
                    if self.ui.menu.is_open() {
                        if let Some(key) = crate::input::menu_key_for(
                            &event.logical_key,
                            self.input.shift_held(),
                            self.input.alt_held(),
                        ) {
                            let menu_key = match key {
                                crate::input::MenuNavKey::Up => MenuKey::Up,
                                crate::input::MenuNavKey::Down => MenuKey::Down,
                                crate::input::MenuNavKey::Activate => MenuKey::Activate,
                                crate::input::MenuNavKey::Back => MenuKey::Back,
                            };
                            if let Some(action) = self.ui.key(menu_key) {
                                self.commands.push(action);
                                self.process_commands(event_loop);
                            }
                            return;
                        }
                        if !matches!(&event.logical_key, Key::Named(_)) {
                            return;
                        }
                    }
                }
                route_keyboard_input(
                    &mut self.input,
                    &self.keybinds,
                    self.ui.input_context(),
                    None,
                    &event.logical_key,
                    event.state,
                    event.repeat,
                    &mut self.commands,
                );
                if !self.commands.is_empty() {
                    self.process_commands(event_loop);
                }
            }
            WindowEvent::CursorMoved { position, .. } => {
                route_cursor_moved(&mut self.input, position.x, position.y);
                let screen = self.screen();
                self.ui.pointer_hover(&screen, self.input.cursor);
                let outcome = self.ui.pointer_move(&screen, self.input.cursor);
                self.finish_editor(outcome);
            }
            WindowEvent::MouseInput {
                state,
                button: MouseButton::Left,
                ..
            } if self.ui.hud_editor.is_some() => {
                let screen = self.screen();
                if state == ElementState::Pressed {
                    self.ui.pointer_down(&screen, self.input.cursor);
                } else {
                    self.ui.pointer_up();
                }
            }
            WindowEvent::MouseInput { state, button, .. }
                if self.input.mouse_grabbed
                    && !self.ui.is_active()
                    && self.session.is_spectating()
                    && state == ElementState::Pressed =>
            {
                match button {
                    MouseButton::Left => {
                        self.commands.push(ClientCommand::SpectateCycleTarget);
                        self.process_commands(event_loop);
                    }
                    MouseButton::Right => {
                        self.commands.push(ClientCommand::SpectateToggleMode);
                        self.process_commands(event_loop);
                    }
                    _ => {}
                }
            }
            WindowEvent::MouseInput {
                state: ElementState::Pressed,
                button: MouseButton::Left,
                ..
            } if self.ui.menu.is_open() => {
                let screen = self.screen();
                if let Some(action) = self.ui.pointer_click(&screen, self.input.cursor) {
                    self.commands.push(action);
                }
                self.process_commands(event_loop);
            }
            WindowEvent::MouseInput {
                state: ElementState::Pressed,
                button: MouseButton::Left,
                ..
            } if !self.input.mouse_grabbed => self.set_mouse_grab(true),
            WindowEvent::MouseInput { state, button, .. } => {
                route_mouse_input(&mut self.input, button, state, self.ui.is_active())
            }
            WindowEvent::MouseWheel { delta, .. } => {
                route_mouse_wheel(&mut self.input, delta, self.ui.is_active())
            }
            WindowEvent::Focused(focused) => {
                route_focused(&mut self.input, focused, self.ui.is_active());
                self.set_mouse_grab(focused && !self.ui.is_active());
            }
            WindowEvent::Resized(size) => {
                if let Some(renderer) = &mut self.renderer {
                    renderer.resize(size.width, size.height);
                }
            }
            WindowEvent::ScaleFactorChanged { .. } => {
                if let (Some(renderer), Some(window)) = (&mut self.renderer, &self.window) {
                    let size = window.inner_size();
                    renderer.resize(size.width, size.height);
                }
            }
            WindowEvent::RedrawRequested => self.redraw(event_loop),
            _ => {}
        }
    }

    fn exiting(&mut self, _event_loop: &ActiveEventLoop) {
        self.stop_recording();
    }
}
