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
use winit::event_loop::{ActiveEventLoop, ControlFlow};
use winit::keyboard::{Key, KeyCode, NamedKey, PhysicalKey};
use winit::window::{Fullscreen, Window, WindowId};

use crate::audio::GameSound;
use crate::cli::CliOptions;
use crate::client_renderer::ClientRenderer;
use crate::command::{ClientCommand, CommandQueue};
use crate::config::keybinds::Keybinds;
use crate::hud::HudController;
use crate::input::MAX_ARROW_LOOK_ELAPSED;
use crate::input::{
    InputState, route_cursor_moved, route_focused, route_keyboard_input, route_mouse_input,
    route_mouse_wheel,
};
use crate::session::{ConnectionUiStatus, LaunchProgress, SessionController, SessionLaunchWorker};
use crate::ui::{MenuKey, UiManager};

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
    pub session: SessionController,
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
    shutdown_requested: bool,
    launch_worker: Option<SessionLaunchWorker>,
    launch_progress: LaunchProgress,
    pub(crate) lobby_menu_open: bool,
    pub(crate) team_menu_open: bool,
    pub(crate) last_lobby_context: Option<crate::ui::LobbyMenuContext>,
    pub(crate) pending_team: Option<(crate::command::TeamChoice, Instant)>,
    pub(crate) pending_ready: Option<(bool, Instant)>,
    pub(crate) command_notice: Option<String>,
    render_paused: bool,
    render_error: Option<String>,
    next_render_retry: Option<Instant>,
}

impl App {
    pub(crate) fn protocol_time_at(&mut self, instant: Instant) -> qf_protocol::MonoTime {
        self.session.protocol_time_at(instant)
    }

    pub(crate) fn protocol_elapsed_at(&self, instant: Instant) -> Duration {
        self.session.protocol_elapsed_at(instant)
    }

    /// Construct a session-owning app; verified map-bound state waits for activation.
    pub fn new(options: &CliOptions, trace_frames: Option<u64>) -> Self {
        let (keybinds, warnings) = Keybinds::load_default();
        for warning in warnings {
            tracing::warn!(%warning, "keybind ignored");
        }
        Self {
            window: None,
            renderer: None,
            audio: None,
            assets: Arc::new(AssetManager::new()),
            session: SessionController::new(),
            input: InputState::new([0.0; 3], options.sensitivity, options.fov),
            commands: CommandQueue::default(),
            keybinds,
            hud: None,
            ui: UiManager::default(),
            fx: qf_render::fx::Fx::default(),
            last_frame: None,
            trace_frames,
            traced_frames: 0,
            fatal_error: None,
            options: options.clone(),
            remote_beam_slots: Default::default(),
            auto_record_path: options.record_path.clone(),
            shutdown_done: false,
            shutdown_requested: false,
            launch_worker: None,
            launch_progress: LaunchProgress::Preparing,
            lobby_menu_open: false,
            team_menu_open: false,
            last_lobby_context: None,
            pending_team: None,
            pending_ready: None,
            command_notice: None,
            render_paused: false,
            render_error: None,
            next_render_retry: None,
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
                visibility,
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
                ("STARTING SESSION".to_owned(), self.launch_progress.detail())
            }
            ConnectionUiStatus::Active => (
                "CONNECTED".to_owned(),
                self.command_notice
                    .clone()
                    .or_else(|| self.render_error.clone())
                    .unwrap_or_default(),
            ),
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

    /// Cancel startup and stop the sole network-session owner.
    pub(crate) fn shutdown_session(&mut self) {
        self.shutdown_requested = true;
        if self.shutdown_done {
            if let Some(worker) = &self.launch_worker {
                worker.cancel();
            }
            return;
        }
        if let Some(path) = self.auto_record_path.take() {
            tracing::warn!(path = %path.display(), "recording path remained pending and was not started before shutdown");
        }
        if let Some(worker) = &self.launch_worker {
            worker.cancel();
        }
        self.stop_recording();
        self.session.shutdown();
        self.shutdown_done = true;
    }

    pub(crate) fn request_exit(&mut self, event_loop: &ActiveEventLoop) {
        self.shutdown_session();
        event_loop.exit();
    }

    fn start_session_launch(&mut self) {
        if self.shutdown_requested
            || self.fatal_error.is_some()
            || self.launch_worker.is_some()
            || self.session.is_installed()
        {
            return;
        }
        match SessionLaunchWorker::start(self.options.clone(), false) {
            Ok(worker) => self.launch_worker = Some(worker),
            Err(error) => {
                self.launch_progress = LaunchProgress::Failed(error.clone());
                self.fatal_error = Some(error);
            }
        }
    }

    fn poll_session_launch(&mut self) {
        let completion = if let Some(worker) = &mut self.launch_worker {
            self.launch_progress = worker.progress();
            worker.try_take_result()
        } else {
            None
        };
        let Some(result) = completion else { return };
        self.launch_worker = None;
        match result {
            Ok(mut launch) if self.shutdown_requested => {
                launch.session.shutdown();
                self.launch_progress = LaunchProgress::Cancelled;
            }
            Ok(launch) => {
                if let Err(error) = self.session.install(launch) {
                    self.fatal_error = Some(error);
                } else {
                    self.launch_progress = LaunchProgress::Ready;
                }
            }
            Err(_) if self.shutdown_requested => self.launch_progress = LaunchProgress::Cancelled,
            Err(error) => {
                self.launch_progress = LaunchProgress::Failed(error.clone());
                self.fatal_error = Some(error);
            }
        }
    }

    pub(crate) fn observe_surface_outcome(
        &mut self,
        outcome: crate::client_renderer::SurfaceAcquireOutcome,
    ) {
        if outcome.is_acquired() {
            self.render_paused = false;
            self.render_error = None;
            self.next_render_retry = None;
        } else {
            self.render_paused = true;
            self.next_render_retry = Some(Instant::now() + Duration::from_millis(100));
            if outcome.is_unrecoverable() {
                self.render_error =
                    Some("PRESENTATION PAUSED: unrecoverable surface validation error".into());
            }
        }
        self.refresh_window_title();
    }

    pub(crate) fn set_command_notice(&mut self, notice: impl Into<String>) {
        self.command_notice = Some(notice.into());
        self.refresh_window_title();
    }

    fn refresh_window_title(&self) {
        let Some(window) = &self.window else { return };
        let mut title = "qfusion".to_owned();
        if let Some(notice) = self
            .command_notice
            .as_deref()
            .or(self.render_error.as_deref())
        {
            title.push_str(" — ");
            title.push_str(&bounded_ascii(notice, 96));
        }
        window.set_title(&title);
    }

    pub(crate) fn refresh_authoritative_ui(&mut self) {
        let Some(context) = self.lobby_menu_context() else {
            return;
        };
        if self.lobby_menu_open && self.last_lobby_context.as_ref() != Some(&context) {
            let selected = self.ui.menu.selected();
            self.ui.open_in_game(&context);
            self.ui.menu.set_selected(selected);
        }
        if self.team_menu_open && self.last_lobby_context.as_ref() != Some(&context) {
            let selected = self.ui.menu.selected();
            self.ui.open_team(context.team_choice);
            self.ui.menu.set_selected(selected);
        }
        if let Some((team, _)) = self.pending_team
            && context.team_choice == team
        {
            self.pending_team = None;
            self.command_notice = None;
            if self.team_menu_open {
                self.team_menu_open = false;
                if team == crate::command::TeamChoice::Spectator {
                    let selected = self.ui.menu.selected();
                    self.ui.open_in_game(&context);
                    self.ui.menu.set_selected(selected);
                    self.lobby_menu_open = true;
                    self.input.on_ui_transition(true);
                    self.set_mouse_grab(false);
                } else {
                    self.lobby_menu_open = false;
                    self.ui.close_menu();
                    self.set_mouse_grab(true);
                }
            }
            self.refresh_window_title();
        }
        if let Some((ready, _)) = self.pending_ready
            && context.is_ready == ready
        {
            self.pending_ready = None;
            self.command_notice = None;
            self.refresh_window_title();
        }
        let now = Instant::now();
        if self.pending_team.is_some_and(|(_, submitted)| {
            now.saturating_duration_since(submitted) > Duration::from_secs(3)
        }) {
            self.pending_team = None;
            self.set_command_notice("TEAM CHANGE NOT CONFIRMED BY SERVER");
        }
        if self.pending_ready.is_some_and(|(_, submitted)| {
            now.saturating_duration_since(submitted) > Duration::from_secs(3)
        }) {
            self.pending_ready = None;
            self.set_command_notice("READY CHANGE NOT CONFIRMED BY SERVER");
        }
        self.last_lobby_context = Some(context);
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
            self.request_exit(event_loop);
            return true;
        }
        if self.session.active().is_none() && is_escape {
            self.request_exit(event_loop);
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
        if matches!(
            &event,
            WindowEvent::KeyboardInput { .. }
                | WindowEvent::MouseInput { .. }
                | WindowEvent::RedrawRequested
        ) && let Ok((jump, special)) = self.session.take_pending_action_edges()
        {
            self.input.commit_action_edges(jump, special);
        }
        match event {
            WindowEvent::CloseRequested => self.request_exit(event_loop),
            WindowEvent::KeyboardInput { event, .. } => {
                if self.handle_connection_key(event_loop, &event) {
                    return;
                }
                let code = match event.physical_key {
                    PhysicalKey::Code(code) => Some(code),
                    _ => None,
                };
                if let Some(code) = code {
                    if self.ui.input_context() == crate::command::InputContext::Game {
                        self.input.update_physical_key(code, event.state);
                    } else if matches!(
                        code,
                        KeyCode::ShiftLeft
                            | KeyCode::ShiftRight
                            | KeyCode::AltLeft
                            | KeyCode::AltRight
                    ) {
                        if event.state == ElementState::Pressed {
                            self.input.pressed_keys.insert(code);
                        } else {
                            self.input.pressed_keys.remove(&code);
                        }
                    } else if event.state == ElementState::Released {
                        self.input.pressed_keys.remove(&code);
                    }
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
            WindowEvent::RedrawRequested => {
                if self.last_frame.is_some_and(|last| {
                    Instant::now().saturating_duration_since(last) > MAX_ARROW_LOOK_ELAPSED
                }) {
                    self.input.clear_gameplay_inputs();
                }
                let retry = self
                    .next_render_retry
                    .is_some_and(|deadline| Instant::now() >= deadline);
                if retry {
                    self.render_paused = false;
                }
                if !self.render_paused
                    && self
                        .renderer
                        .as_ref()
                        .is_some_and(ClientRenderer::is_drawable)
                {
                    self.redraw(event_loop);
                }
            }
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
        self.start_session_launch();
    }

    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _id: DeviceId, event: DeviceEvent) {
        if let DeviceEvent::MouseMotion { delta } = event {
            self.input.on_mouse_motion(delta);
        }
    }

    fn window_event(&mut self, event_loop: &ActiveEventLoop, id: WindowId, event: WindowEvent) {
        self.handle_window_event(event_loop, id, event);
    }

    fn about_to_wait(&mut self, event_loop: &ActiveEventLoop) {
        self.poll_session_launch();
        self.refresh_authoritative_ui();
        if self.shutdown_requested && self.launch_worker.is_none() {
            event_loop.exit();
            return;
        }
        let drawable = self
            .renderer
            .as_ref()
            .is_some_and(ClientRenderer::is_drawable);
        let retry = self
            .next_render_retry
            .is_some_and(|deadline| Instant::now() >= deadline);
        if retry {
            self.render_paused = false;
            self.next_render_retry = Some(Instant::now() + Duration::from_millis(100));
        }
        if drawable
            && (!self.render_paused || retry)
            && let Some(window) = &self.window
        {
            window.request_redraw();
        }
        let interval = if drawable && !self.render_paused {
            Duration::from_millis(16)
        } else {
            Duration::from_millis(100)
        };
        event_loop.set_control_flow(ControlFlow::WaitUntil(Instant::now() + interval));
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
    use super::*;

    #[test]
    fn protocol_clock_is_zero_until_the_session_origin_is_installed() {
        let session = SessionController::new();
        let now = Instant::now();
        assert_eq!(session.protocol_time_at(now), qf_protocol::MonoTime::ZERO);
        assert_eq!(session.protocol_elapsed_at(now), Duration::ZERO);
    }
}
