//! Windowed application state and Winit event-loop integration.
//!
//! [`crate::app::App`] owns the native window and renderer once they are created, plus the loaded map,
//! mounted assets, active session, input/keybind state, HUD/UI, movement recorder, effects,
//! and frame timing.  Event handling translates Winit input into
//! [`crate::command::ClientCommand`] values, while redraw catch-up is implemented by the
//! `App::redraw` method in the [`crate::frame`] module.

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

/// Top-level state for one windowed QFusion client run.
///
/// Construction happens before Winit resumes and can initialize assets, audio, keybinds, and
/// recording.  The native window and renderer remain `None` until `resumed` successfully
/// creates them.  Per-frame simulation and rendering operate on this state through the
/// Winit event-loop implementation and the redraw method in [`crate::frame`].
pub struct App {
    /// Native window after Winit resume; `None` before window creation.
    pub window: Option<Arc<Window>>,
    /// Renderer after successful initialization; `None` before resume or on failure.
    pub renderer: Option<qf_render::Renderer>,
    /// Started audio system; `None` if initialization failed or session audio is unavailable.
    pub audio: Option<GameSound>,
    /// Parsed and prepared map BSP, world mesh, identity, and spawn.
    pub map: LoadedMap,
    /// Mounted and shader-loaded content used for map, HUD, and entities.
    pub assets: Arc<AssetManager>,
    /// Active session implementation and snapshot/simulation state.
    pub session: ActiveSession,
    /// Held keyboard/mouse/weapon input and current view angles.
    pub input: InputState,
    /// Commands emitted by event routing and waiting for frame-boundary handling.
    pub commands: CommandQueue,
    /// Effective character key bindings loaded from configuration.
    pub keybinds: Keybinds,
    /// HUD runtime, layout, scripts, and counters.
    pub hud: HudController,
    /// Menu and legacy HUD editor state.
    pub ui: UiManager,
    /// Movement recorder destination and collected tick state.
    pub recorder: MovementRecorder,
    /// Short-lived visual effects.
    pub fx: qf_render::fx::Fx,
    /// Monotonic instant at application construction.
    pub start_instant: Instant,
    /// Previous successful redraw instant, used to calculate elapsed frame duration.
    pub last_frame: Option<Instant>,
    /// Whether the window was requested to start or remain in borderless fullscreen.
    pub fullscreen: bool,
    /// Optional frame count at which a profiling run exits.
    pub trace_frames: Option<u64>,
    /// Number of redraw frames processed since construction.
    pub traced_frames: u64,
}

impl App {
    /// Construct application state for a prepared map and active session.
    ///
    /// This loads and mounts content, attaches the asset manager to the session, initializes
    /// input from the session view and CLI sensitivity/FOV, creates the HUD and keybind state,
    /// initializes audio, and starts recording when `options.record_path` is set.  Window,
    /// renderer, and audio can remain optional; construction does not create a native window.
    ///
    /// Keybind warnings are logged and do not prevent construction.  Audio initialization
    /// failures are also logged and leave [`Self::audio`] as `None`.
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
    /// Create the window and renderer once Winit resumes.
    ///
    /// A repeated resume call is ignored if a window already exists.  Window or renderer
    /// creation failures are logged and request event-loop exit.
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

    /// Forward raw mouse-motion device events to accumulated mouse state.
    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _id: DeviceId, event: DeviceEvent) {
        if let DeviceEvent::MouseMotion { delta } = event {
            self.input.on_mouse_motion(delta);
        }
    }

    /// Dispatch keyboard, cursor, mouse, focus, resize, and redraw window events.
    ///
    /// UI/editor key handling takes priority in their respective modes.  Spectator mouse
    /// buttons, normal gameplay fire, menu clicks, and window grab changes are routed to their
    /// corresponding input or command handlers.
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

    /// Stop an active movement recording as the event loop exits.
    fn exiting(&mut self, _event_loop: &ActiveEventLoop) {
        self.stop_recording();
    }
}
