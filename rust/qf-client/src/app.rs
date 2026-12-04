//! Windowed application state and Winit event-loop integration.
//!
//! A network session exists before the window, while verified map, HUD, audio,
//! and world-scene state are attached only after its first authoritative snapshot.

use std::path::PathBuf;
use std::sync::Arc;
use std::time::{Duration, Instant};

use qf_content::assets::AssetManager;
use qf_render::canvas::{Canvas, Screen};
use qf_sim::combat::Team;
use winit::application::ApplicationHandler;
use winit::event::{DeviceEvent, DeviceId, ElementState, MouseButton, WindowEvent};
use winit::event_loop::ActiveEventLoop;
use winit::keyboard::{Key, NamedKey, PhysicalKey};
use winit::window::{Fullscreen, Window, WindowId};

use crate::audio::GameSound;
use crate::cli::CliOptions;
use crate::client_renderer::ClientRenderer;
use crate::command::{ClientCommand, CommandQueue};
use crate::config::keybinds::Keybinds;
use crate::hud::HudController;
use crate::input::{
    InputState, route_cursor_moved, route_focused, route_keyboard_input, route_mouse_input,
    route_mouse_wheel,
};
use crate::session::{ConnectionUiStatus, NetworkSession};
use crate::session_factory::SessionLaunch;
use crate::ui::{MenuKey, UiManager};

#[derive(Default)]
struct ProtocolClock {
    origin: Option<Instant>,
}

impl ProtocolClock {
    fn time_at(&mut self, instant: Instant) -> qf_protocol::MonoTime {
        let origin = *self.origin.get_or_insert(instant);
        qf_protocol::MonoTime(instant.saturating_duration_since(origin))
    }

    fn elapsed_at(&self, instant: Instant) -> Duration {
        self.origin.map_or(Duration::ZERO, |origin| {
            instant.saturating_duration_since(origin)
        })
    }
}

/// Top-level state for one windowed QFusion client run.
pub struct App {
    /// Native window after Winit resume; `None` before window creation.
    pub window: Option<Arc<Window>>,
    /// Surface renderer, created once with its status overlay and no scene.
    pub renderer: Option<ClientRenderer>,
    /// Active map-bound audio system.
    pub audio: Option<GameSound>,
    /// Initial or currently verified assets used by world and overlay presentation.
    pub assets: Arc<AssetManager>,
    /// Network-only session and optional local-server child owner.
    pub session: NetworkSession,
    /// Held keyboard/mouse/weapon input and current view angles.
    pub input: InputState,
    /// Commands emitted by event routing and waiting for frame-boundary handling.
    pub commands: CommandQueue,
    /// Effective character key bindings loaded from configuration.
    pub keybinds: Keybinds,
    /// Map-bound HUD; unavailable until a verified active session exists.
    pub hud: Option<HudController>,
    /// Menu and legacy HUD editor state.
    pub ui: UiManager,
    /// Short-lived visual effects.
    pub fx: qf_render::fx::Fx,
    /// Lazily anchored monotonic clock shared with the connection phase.
    protocol_clock: ProtocolClock,
    /// Previous successful redraw instant for frame elapsed-time calculation.
    pub last_frame: Option<Instant>,
    /// Optional frame count at which a profiling run exits.
    pub trace_frames: Option<u64>,
    /// Number of redraw frames processed since construction.
    pub traced_frames: u64,
    /// Latest fatal pump/step error, kept visible until the user dismisses it.
    pub fatal_error: Option<String>,
    /// CLI values retained for map-bound initialization and settings.
    pub options: CliOptions,
    /// Remote player slots whose previous beam may need clearing after redaction/removal.
    pub remote_beam_slots: std::collections::BTreeSet<usize>,
    /// CLI recording path retained until a local walking state becomes available.
    pub(crate) auto_record_path: Option<PathBuf>,
    shutdown_done: bool,
}

impl App {
    pub(crate) fn protocol_time_at(&mut self, instant: Instant) -> qf_protocol::MonoTime {
        self.protocol_clock.time_at(instant)
    }

    pub(crate) fn protocol_elapsed_at(&self, instant: Instant) -> Duration {
        self.protocol_clock.elapsed_at(instant)
    }

    /// Construct a session-owning app; verified map-bound state waits for activation.
    pub fn new(options: &CliOptions, launch: SessionLaunch, trace_frames: Option<u64>) -> Self {
        let (keybinds, warnings) = Keybinds::load_default();
        for warning in warnings {
            tracing::warn!(%warning, "keybind ignored");
        }
        Self {
            window: None,
            renderer: None,
            audio: None,
            assets: Arc::new(AssetManager::new()),
            session: launch.session,
            input: InputState::new([0.0; 3], options.sensitivity, options.fov),
            commands: CommandQueue::default(),
            keybinds,
            hud: None,
            ui: UiManager::default(),
            fx: qf_render::fx::Fx::default(),
            protocol_clock: ProtocolClock::default(),
            last_frame: None,
            trace_frames,
            traced_frames: 0,
            fatal_error: None,
            options: options.clone(),
            remote_beam_slots: Default::default(),
            auto_record_path: options.record_path.clone(),
            shutdown_done: false,
        }
    }

    /// Attach the verified active generation to the existing surface and initialize map state.
    pub(crate) fn attach_active_generation(&mut self) -> Result<bool, String> {
        self.try_start_auto_recording();
        let Some(active) = self.session.active() else {
            return Ok(false);
        };
        let generation = active.spawn_count();
        let Some(renderer) = self.renderer.as_mut() else {
            return Ok(false);
        };
        if !renderer.needs_generation(generation) {
            return Ok(false);
        }

        let snapshot = active.snapshot();
        let assets = Arc::clone(active.assets());
        let visibility = active.visibility();
        renderer
            .attach_scene(
                generation,
                &assets,
                active.loaded_map(),
                &snapshot.entity_assets,
                &active.audio_init_data().static_assets,
                &snapshot.movers,
                &visibility,
            )
            .map_err(|error| error.to_string())?;

        self.assets = assets;
        self.input.view_angles = snapshot.sim_view_angles;
        self.hud = Some(HudController::new(
            &self.assets,
            active.loaded_map(),
            self.options.hud_override.as_deref(),
        ));
        self.audio = None;
        self.fx = qf_render::fx::Fx::default();
        self.remote_beam_slots.clear();
        self.start_audio();
        if snapshot.local_team == Team::Spectator {
            self.open_in_game_menu();
        } else {
            self.ui.close_menu();
            self.set_mouse_grab(true);
        }
        Ok(true)
    }

    /// Return the currently visible status, including fatal runtime errors.
    pub(crate) fn connection_status(&self) -> ConnectionUiStatus {
        self.fatal_error.as_ref().map_or_else(
            || self.session.status(),
            |error| ConnectionUiStatus::Error(error.clone()),
        )
    }

    /// Build the connection modal shown before activation or after a fatal error.
    pub(crate) fn status_canvas(&self, screen: &Screen) -> Canvas {
        let mut canvas = Canvas::default();
        let (title, detail) = match self.connection_status() {
            ConnectionUiStatus::Connecting { addr } => (
                format!("CONNECTING TO {addr}"),
                "WAITING FOR SERVER".to_owned(),
            ),
            ConnectionUiStatus::Downloading {
                pak_name,
                bytes_done,
                bytes_total,
                ..
            } => {
                let percent = if bytes_total == 0 {
                    0
                } else {
                    ((u128::from(bytes_done.min(bytes_total)) * 100) / u128::from(bytes_total))
                        as u32
                };
                (
                    format!("DOWNLOADING {pak_name} - {percent}%"),
                    format!("{bytes_done} / {bytes_total} BYTES"),
                )
            }
            ConnectionUiStatus::Loading { map_name } => (
                format!("LOADING {map_name}"),
                "VERIFYING MAP AND ASSETS".to_owned(),
            ),
            ConnectionUiStatus::WaitingForSnapshot { map_name } => (
                format!("LOADING {map_name}"),
                "WAITING FOR AUTHORITATIVE SNAPSHOT".to_owned(),
            ),
            ConnectionUiStatus::Error(error) => (
                "CONNECTION ERROR".to_owned(),
                format!("{}  [ESC / ENTER TO EXIT]", bounded_ascii(&error, 112)),
            ),
            ConnectionUiStatus::Disconnected => {
                ("DISCONNECTED".to_owned(), "[ESC TO EXIT]".to_owned())
            }
            ConnectionUiStatus::Active => ("CONNECTED".to_owned(), String::new()),
        };
        let title = bounded_ascii(&title, 112);
        let detail = bounded_ascii(&detail, 112);
        let panel_width = screen.width.clamp(280.0, 760.0);
        let panel_height = 112.0;
        let left = ((screen.width - panel_width) * 0.5).max(0.0);
        let top = ((screen.height - panel_height) * 0.5).max(0.0);
        canvas.draw_solid_rect(
            left,
            top,
            panel_width,
            panel_height,
            [0.015, 0.02, 0.035, 0.94],
        );
        canvas.draw_solid_rect(left, top, panel_width, 2.0, [0.18, 0.62, 0.88, 1.0]);
        let pixel = 2.0_f32.min((screen.height / 400.0).max(1.0));
        let title_x = (screen.width - title.chars().count() as f32 * 6.0 * pixel) * 0.5;
        let detail_x = (screen.width - detail.chars().count() as f32 * 6.0 * pixel) * 0.5;
        canvas.text(
            &title,
            [title_x.max(left + 16.0), top + 32.0],
            pixel,
            [0.92, 0.96, 1.0, 1.0],
        );
        canvas.text(
            &detail,
            [detail_x.max(left + 16.0), top + 62.0],
            pixel,
            [0.68, 0.78, 0.87, 1.0],
        );
        canvas
    }

    /// Flush recording and shut down the network session/managed child exactly once.
    pub(crate) fn shutdown_session(&mut self) {
        if self.shutdown_done {
            return;
        }
        if let Some(path) = self.auto_record_path.take() {
            tracing::warn!(
                path = %path.display(),
                "recording path remained pending and was not started before shutdown"
            );
        }
        self.stop_recording();
        self.session.shutdown();
        self.shutdown_done = true;
    }

    /// Create the window and one status-capable renderer on resume.
    fn create_window(&mut self, event_loop: &ActiveEventLoop) {
        if self.window.is_some() {
            return;
        }
        let attrs = Window::default_attributes()
            .with_title("qfusion - WASD move, Space jump, C crouch, Right mouse dash, Shift zoom, arrows look, B test sound, F11 fullscreen, M team, L options, Esc menu")
            .with_fullscreen(self.options.fullscreen.then_some(Fullscreen::Borderless(None)));
        let window = match event_loop.create_window(attrs) {
            Ok(window) => Arc::new(window),
            Err(error) => {
                self.fatal_error = Some(format!("failed to create window: {error}"));
                self.shutdown_session();
                event_loop.exit();
                return;
            }
        };
        let size = window.inner_size();
        match ClientRenderer::new(
            self.input.fov,
            Arc::clone(&window),
            (size.width, size.height),
            Arc::clone(&self.assets),
        ) {
            Ok(renderer) => self.renderer = Some(renderer),
            Err(error) => {
                self.fatal_error = Some(format!("failed to initialize renderer: {error}"));
                self.shutdown_session();
                event_loop.exit();
                return;
            }
        }
        self.window = Some(window);
        if let Some(window) = &self.window {
            window.request_redraw();
        }
    }

    fn handle_connection_key(
        &mut self,
        event_loop: &ActiveEventLoop,
        event: &winit::event::KeyEvent,
    ) -> bool {
        if event.state != ElementState::Pressed || event.repeat {
            return false;
        }
        let is_escape = matches!(&event.logical_key, Key::Named(NamedKey::Escape));
        let is_enter = matches!(&event.logical_key, Key::Named(NamedKey::Enter));
        let status = self.connection_status();
        let is_error = matches!(status, ConnectionUiStatus::Error(_));
        if is_error && (is_escape || is_enter) {
            self.shutdown_session();
            event_loop.exit();
            return true;
        }
        if self.session.active().is_none() && is_escape {
            self.shutdown_session();
            event_loop.exit();
            return true;
        }
        self.session.active().is_none() || self.fatal_error.is_some()
    }

    /// Dispatch Winit input while preserving menu/editor priority.
    fn handle_window_event(
        &mut self,
        event_loop: &ActiveEventLoop,
        _id: WindowId,
        event: WindowEvent,
    ) {
        match event {
            WindowEvent::CloseRequested => {
                self.shutdown_session();
                event_loop.exit();
            }
            WindowEvent::KeyboardInput { event, .. } => {
                if self.handle_connection_key(event_loop, &event) {
                    return;
                }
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
            WindowEvent::MouseInput { .. }
                if self.session.active().is_none() || self.fatal_error.is_some() => {}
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
                    && self
                        .current_snapshot()
                        .is_some_and(|snapshot| snapshot.is_spectating)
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
            WindowEvent::MouseWheel { .. }
                if self.session.active().is_none() || self.fatal_error.is_some() => {}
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
}

fn bounded_ascii(text: &str, max_chars: usize) -> String {
    let mut output = String::new();
    for (index, ch) in text.chars().enumerate() {
        if index >= max_chars {
            output.push_str("...");
            break;
        }
        output.push(if ch.is_ascii() && !ch.is_ascii_control() {
            ch
        } else {
            '?'
        });
    }
    output
}

impl ApplicationHandler for App {
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        self.create_window(event_loop);
    }

    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _id: DeviceId, event: DeviceEvent) {
        if let DeviceEvent::MouseMotion { delta } = event {
            self.input.on_mouse_motion(delta);
        }
    }

    fn window_event(&mut self, event_loop: &ActiveEventLoop, id: WindowId, event: WindowEvent) {
        self.handle_window_event(event_loop, id, event);
    }

    fn exiting(&mut self, _event_loop: &ActiveEventLoop) {
        self.shutdown_session();
    }
}

impl Drop for App {
    fn drop(&mut self) {
        self.shutdown_session();
    }
}

#[cfg(test)]
mod tests {
    use std::net::SocketAddr;
    use std::time::Duration;

    use qf_protocol::MonoTime;

    use super::ProtocolClock;
    use crate::session::net::{ClientPhase, ConnectConfig};

    #[test]
    fn delayed_first_redraw_starts_handshake_at_protocol_zero() {
        let session_created = std::time::Instant::now();
        let mut phase = ClientPhase::connect(
            ConnectConfig {
                addr: "127.0.0.1:27910".parse::<SocketAddr>().unwrap(),
                nonce: 7,
                name: "delayed-window".into(),
                user_info: Vec::new(),
                password: None,
                initial_team: None,
                no_downloads: false,
                downloads_dir: None,
            },
            MonoTime::ZERO,
        )
        .unwrap();
        let mut app_clock = ProtocolClock::default();

        let first_redraw = session_created + Duration::from_secs(6);
        let first_now = app_clock.time_at(first_redraw);
        assert_eq!(first_now, MonoTime::ZERO);

        let mut datagram = [0_u8; 1200];
        assert!(
            phase
                .poll_transmit(first_now, &mut datagram)
                .unwrap()
                .is_some()
        );
        assert_eq!(
            app_clock.time_at(first_redraw + Duration::from_millis(125)),
            MonoTime(Duration::from_millis(125))
        );
    }
}
