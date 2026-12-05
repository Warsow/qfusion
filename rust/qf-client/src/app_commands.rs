//! Application adapters for editor input and queued network-client commands.

use winit::event_loop::ActiveEventLoop;
use winit::keyboard::{Key, NamedKey};
use winit::window::{CursorGrabMode, Fullscreen};

use crate::app::App;
use crate::audio::GameSound;
use crate::command::{ClientCommand, LoadoutMenuId, TeamChoice};
use crate::hud::Screen;
use crate::session::{RecorderEvent, SessionSnapshot};
use crate::ui::{EditorKey, EditorOutcome, LobbyMenuContext};

/// Translate character and named keys while the legacy HUD editor owns input.
pub(crate) fn hud_editor_key(logical: &Key, shift: bool) -> Option<EditorKey> {
    match logical {
        Key::Named(NamedKey::Tab) if shift => Some(EditorKey::Prev),
        Key::Named(NamedKey::Tab) => Some(EditorKey::Next),
        Key::Named(NamedKey::Enter) => Some(EditorKey::Save),
        Key::Named(NamedKey::Escape) => Some(EditorKey::Cancel),
        Key::Character(c) => match c.as_str() {
            "e" | "E" => Some(EditorKey::Toggle),
            "+" | "=" => Some(EditorKey::ScaleUp),
            "-" | "_" => Some(EditorKey::ScaleDown),
            "c" => Some(EditorKey::NextColor),
            "C" => Some(EditorKey::PrevColor),
            "r" => Some(EditorKey::Reset),
            "R" => Some(EditorKey::ResetAll),
            "x" | "X" => Some(EditorKey::Style),
            "]" => Some(EditorKey::SizeUp),
            "[" => Some(EditorKey::SizeDown),
            "." => Some(EditorKey::ThicknessUp),
            "," => Some(EditorKey::ThicknessDown),
            "'" => Some(EditorKey::GapUp),
            ";" => Some(EditorKey::GapDown),
            _ => None,
        },
        _ => None,
    }
}

impl App {
    /// Current authoritative snapshot, when the network session is active.
    pub(crate) fn current_snapshot(&self) -> Option<SessionSnapshot> {
        self.session.active().map(|active| active.snapshot())
    }

    /// Initialize audio from the verified active session, including one-shot initial speaker events.
    pub(crate) fn start_audio(&mut self) {
        let Some(active) = self.session.active() else {
            return;
        };
        match GameSound::from_init(active.audio_init_data()) {
            Ok(audio) => self.audio = Some(audio),
            Err(error) => tracing::warn!(%error, "audio unavailable (press B to retry)"),
        }
    }

    /// Try to acquire confined/locked mouse grab and synchronize cursor/input state.
    pub(crate) fn set_mouse_grab(&mut self, grab: bool) {
        let grab = grab && self.session.active().is_some() && self.fatal_error.is_none();
        let Some(window) = &self.window else { return };
        let grabbed = grab
            && window
                .set_cursor_grab(CursorGrabMode::Confined)
                .or_else(|_| window.set_cursor_grab(CursorGrabMode::Locked))
                .is_ok();
        if !grabbed {
            let _ = window.set_cursor_grab(CursorGrabMode::None);
            self.input.clear_gameplay_inputs();
        }
        window.set_cursor_visible(!grabbed);
        self.input.set_grab_state(grabbed);
        self.input.on_ui_transition(self.ui.is_active());
    }

    /// Compute physical pixel size and Winit DPI scale for HUD/UI layout.
    pub(crate) fn screen(&self) -> Screen {
        let [width, height] = self
            .renderer
            .as_ref()
            .map(crate::client_renderer::ClientRenderer::size)
            .unwrap_or([1.0, 1.0]);
        Screen {
            width,
            height,
            scale: self
                .window
                .as_ref()
                .map_or(1.0, |window| window.scale_factor() as f32),
        }
    }

    /// Toggle borderless fullscreen and resize the existing surface.
    pub(crate) fn toggle_fullscreen(&mut self) {
        let Some(window) = &self.window else { return };
        let fullscreen = window.fullscreen().is_none();
        window.set_fullscreen(fullscreen.then_some(Fullscreen::Borderless(None)));
        if let Some(renderer) = &mut self.renderer {
            let size = window.inner_size();
            renderer.resize(size.width, size.height);
        }
        if self.input.mouse_grabbed {
            self.set_mouse_grab(true);
        }
    }

    /// Retry audio initialization if needed, then play the test menu sound.
    pub(crate) fn play_sound(&mut self) {
        if self.audio.is_none() {
            self.start_audio();
        }
        if let Some(audio) = &mut self.audio {
            audio.play_test_sound();
        }
    }

    /// Apply a recorder lifecycle event to the HUD and trace log.
    pub(crate) fn recording_status(&mut self, event: RecorderEvent) {
        let path = self
            .session
            .latest()
            .recording_path
            .as_ref()
            .map(|path| path.display().to_string());
        match event {
            RecorderEvent::Started => {
                if let Some(hud) = &mut self.hud {
                    hud.record.set_recording(0);
                    hud.record.show_message("REC STARTED");
                }
                tracing::info!(path = path.as_deref().unwrap_or(""), "recording started");
            }
            RecorderEvent::NeedWalkMode => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC NEED WALK");
                }
                tracing::warn!("recording needs an active walking player");
            }
            RecorderEvent::TickCount(ticks) => {
                if let Some(hud) = &mut self.hud {
                    hud.record.set_recording(ticks);
                }
            }
            RecorderEvent::Saved => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC SAVED");
                }
            }
            RecorderEvent::SaveFailed => {
                if let Some(hud) = &mut self.hud {
                    hud.record.show_message("REC FAILED");
                }
            }
        }
    }

    /// Start recording from the current verified map and exact predicted walking state.
    pub(crate) fn start_recording(&mut self, path: Option<std::path::PathBuf>) -> RecorderEvent {
        match self.session.start_recording(path) {
            Ok(event) => {
                self.recording_status(event);
                event
            }
            Err(error) => {
                self.set_command_notice(format!("RECORDING FAILED: {error}"));
                RecorderEvent::NeedWalkMode
            }
        }
    }

    /// Start the CLI-requested recording once, retaining its path until walking is available.
    pub(crate) fn try_start_auto_recording(&mut self) {
        let Some(path) = self.auto_record_path.clone() else {
            return;
        };
        if self.session.latest().recording
            || !self
                .session
                .active()
                .is_some_and(|active| active.local_walk_pmove_state().is_some())
        {
            return;
        }
        if self.start_recording(Some(path)) == RecorderEvent::Started {
            self.auto_record_path = None;
        }
    }

    /// Stop and flush the active recording.
    pub(crate) fn stop_recording(&mut self) {
        if self.session.latest().recording {
            match self.session.stop_recording() {
                Ok(event) => self.recording_status(event),
                Err(error) => self.set_command_notice(format!("RECORDING STOP FAILED: {error}")),
            }
        }
    }

    /// Refresh the HUD recording tick counter after network stepping.
    pub(crate) fn collect_recorded_ticks(&mut self) {
        let view = self.session.latest();
        if view.recording {
            self.recording_status(RecorderEvent::TickCount(view.recording_ticks));
        }
    }

    /// Build the lobby context from authoritative active-session values.
    pub(crate) fn lobby_menu_context(&self) -> Option<LobbyMenuContext> {
        let active = self.session.active()?;
        let snapshot = active.snapshot();
        Some(LobbyMenuContext {
            gametype: snapshot.gametype,
            match_state: snapshot.match_state,
            team_choice: snapshot.team_choice,
            is_spectating: snapshot.is_spectating,
            can_ready: snapshot.can_ready,
            is_ready: snapshot.is_ready,
            has_options: !active.options_schema.is_empty(),
        })
    }

    /// Open the active network lobby and release mouse grab.
    pub(crate) fn open_in_game_menu(&mut self) {
        if let Some(ctx) = self.lobby_menu_context() {
            self.ui.open_in_game(&ctx);
            self.lobby_menu_open = true;
            self.team_menu_open = false;
            self.last_lobby_context = Some(ctx);
            self.input.on_ui_transition(true);
            self.set_mouse_grab(false);
        }
    }

    /// Rebuild the HUD settings menu and save the selected layout.
    pub(crate) fn refresh_hud_settings(&mut self, selected: usize) {
        if let Some(hud) = &mut self.hud {
            self.ui
                .refresh_hud_settings(selected, &hud.layout, &hud.available_huds);
            hud.save_layout();
        }
    }

    /// Apply or cancel a HUD editor outcome.
    pub(crate) fn finish_editor(&mut self, outcome: EditorOutcome) {
        match outcome {
            EditorOutcome::None => {}
            EditorOutcome::Changed => {
                if let (Some(editor), Some(hud)) = (&self.ui.hud_editor, &mut self.hud) {
                    hud.apply_layout(editor.layout());
                }
            }
            EditorOutcome::Save(layout) => {
                if let Some(hud) = &mut self.hud {
                    hud.apply_layout(&layout);
                    hud.save_layout();
                }
                self.ui.hud_editor = None;
                self.set_mouse_grab(true);
            }
            EditorOutcome::Cancel => {
                if let Some(editor) = self.ui.hud_editor.take()
                    && let Some(hud) = &mut self.hud
                {
                    hud.apply_layout(editor.original());
                }
                self.set_mouse_grab(true);
            }
        }
    }

    /// Open a schema-driven gametype options page when the server declares options.
    pub(crate) fn open_option_menu(&mut self, id: LoadoutMenuId) {
        let Some(active) = self.session.active() else {
            return;
        };
        if active.options_schema.is_empty() {
            return;
        }
        self.ui
            .open_loadout(&active.options_schema, &active.options_values, id);
        self.lobby_menu_open = false;
        self.team_menu_open = false;
        self.last_lobby_context = None;
        self.input.on_ui_transition(true);
        self.set_mouse_grab(false);
    }

    fn refresh_option_menu(&mut self) {
        if self.ui.option_menu_id().is_none() {
            return;
        }
        let Some(active) = self.session.active() else {
            return;
        };
        if active.options_schema.is_empty() {
            return;
        }
        self.ui
            .refresh_loadout(&active.options_schema, &active.options_values);
    }

    fn option_request_is_authoritative(&self, command: &str, args: &str) -> bool {
        let Some(active) = self.session.active() else {
            return false;
        };
        let Some(option) = active
            .options_schema
            .iter()
            .find(|option| option.command == command)
        else {
            return false;
        };
        let Some(value) = active
            .options_values
            .get(&option.id)
            .or_else(|| active.options_values.get(&option.command))
        else {
            return false;
        };
        option_values_match(option.kind, args, value)
    }

    /// Drain and apply queued commands in FIFO order.
    pub(crate) fn process_commands(&mut self, event_loop: &ActiveEventLoop) {
        let commands = self.commands.drain().collect::<Vec<_>>();
        for command in commands {
            let refresh_hud = matches!(
                &command,
                ClientCommand::CycleHudPreset
                    | ClientCommand::CycleSpeedMode
                    | ClientCommand::ToggleHudFps
                    | ClientCommand::ToggleHudMinimap
                    | ClientCommand::ToggleHudKeys
                    | ClientCommand::ToggleHudStrafe
                    | ClientCommand::ToggleHudTimers
                    | ClientCommand::CycleCrosshairStyle
                    | ClientCommand::CycleCrosshairColor
            );
            let selected = self.ui.menu.selected();
            match command {
                ClientCommand::ResumeGame => {
                    self.ui.close_menu();
                    self.lobby_menu_open = false;
                    self.team_menu_open = false;
                    self.last_lobby_context = None;
                    self.input.on_ui_transition(false);
                    self.set_mouse_grab(true);
                }
                ClientCommand::Quit => self.request_exit(event_loop),
                ClientCommand::OpenPauseMenu | ClientCommand::BackToPause => {
                    self.open_in_game_menu();
                }
                ClientCommand::OpenHudSettings => {
                    if let Some(hud) = &self.hud {
                        self.ui.open_hud_settings(&hud.layout, &hud.available_huds);
                        self.lobby_menu_open = false;
                        self.team_menu_open = false;
                        self.last_lobby_context = None;
                        self.input.on_ui_transition(true);
                        self.set_mouse_grab(false);
                    }
                }
                ClientCommand::OpenHudEditor => {
                    if let Some(hud) = &self.hud {
                        self.ui.start_hud_editor(&hud.layout);
                        self.lobby_menu_open = false;
                        self.team_menu_open = false;
                        self.last_lobby_context = None;
                        self.input.on_ui_transition(true);
                        self.set_mouse_grab(false);
                    }
                }
                ClientCommand::OpenTeamMenu => {
                    if let Some(snapshot) = self.current_snapshot() {
                        self.ui.open_team(snapshot.team_choice);
                        self.lobby_menu_open = false;
                        self.team_menu_open = true;
                        self.last_lobby_context = self.lobby_menu_context();
                        self.input.on_ui_transition(true);
                        self.set_mouse_grab(false);
                    }
                }
                ClientCommand::OpenLoadoutMenu(id) => self.open_option_menu(id),
                ClientCommand::CycleHudPreset => {
                    if let Some(hud) = &mut self.hud {
                        hud.cycle_preset(&self.assets);
                    }
                }
                ClientCommand::CycleSpeedMode => {
                    if let Some(hud) = &mut self.hud {
                        hud.cycle_speed_mode();
                    }
                }
                ClientCommand::ToggleHudFps => {
                    if let Some(hud) = &mut self.hud {
                        hud.toggle_fps();
                    }
                }
                ClientCommand::ToggleHudMinimap => {
                    if let Some(hud) = &mut self.hud {
                        hud.toggle_minimap();
                    }
                }
                ClientCommand::ToggleHudKeys => {
                    if let Some(hud) = &mut self.hud {
                        hud.toggle_keys();
                    }
                }
                ClientCommand::ToggleHudStrafe => {
                    if let Some(hud) = &mut self.hud {
                        hud.toggle_strafe();
                    }
                }
                ClientCommand::ToggleHudTimers => {
                    if let Some(hud) = &mut self.hud {
                        hud.toggle_timers();
                    }
                }
                ClientCommand::CycleCrosshairStyle => {
                    if let Some(hud) = &mut self.hud {
                        hud.cycle_crosshair_style();
                    }
                }
                ClientCommand::CycleCrosshairColor => {
                    if let Some(hud) = &mut self.hud {
                        hud.cycle_crosshair_color();
                    }
                }
                ClientCommand::ToggleFullscreen => self.toggle_fullscreen(),
                ClientCommand::AdjustSensitivity(value) => println!("sensitivity {value}"),
                ClientCommand::SetFov(value) => {
                    self.input.fov = value;
                    if let Some(renderer) = &mut self.renderer {
                        renderer.set_fov_x(value);
                    }
                }
                ClientCommand::PlayTestSound => self.play_sound(),
                ClientCommand::ToggleRecording => {
                    if self.session.latest().recording {
                        self.stop_recording();
                    } else {
                        self.start_recording(None);
                    }
                }
                ClientCommand::SpectateCycleTarget => {
                    if let Err(error) = self.session.cycle_spectate_target() {
                        self.set_command_notice(format!("SPECTATE REQUEST FAILED: {error}"));
                    }
                }
                ClientCommand::SpectateToggleMode => {
                    if let Err(error) = self.session.toggle_spectate_mode() {
                        self.set_command_notice(format!("SPECTATE REQUEST FAILED: {error}"));
                    }
                }
                ClientCommand::SetTeam(choice) => {
                    let wire = match choice {
                        TeamChoice::Alpha => qf_protocol::messages::TeamChoiceWire::Alpha,
                        TeamChoice::Beta => qf_protocol::messages::TeamChoiceWire::Beta,
                        TeamChoice::AnyTeam => qf_protocol::messages::TeamChoiceWire::AnyTeam,
                        TeamChoice::Spectator => qf_protocol::messages::TeamChoiceWire::Spectator,
                    };
                    match self.session.join_team(wire) {
                        Ok(()) => {
                            self.pending_team = Some((choice, std::time::Instant::now()));
                            self.set_command_notice(
                                "TEAM CHANGE SENT; WAITING FOR SERVER CONFIRMATION",
                            );
                        }
                        Err(error) => {
                            self.set_command_notice(format!("TEAM CHANGE FAILED: {error}"))
                        }
                    }
                }
                ClientCommand::ToggleReady => {
                    let desired = self.current_snapshot().map(|snapshot| !snapshot.is_ready);
                    if let Some(snapshot) = self
                        .current_snapshot()
                        .filter(|snapshot| snapshot.can_ready)
                    {
                        match self.session.toggle_ready() {
                            Ok(()) => {
                                self.pending_ready = Some((
                                    desired.unwrap_or(snapshot.is_ready),
                                    std::time::Instant::now(),
                                ));
                                self.set_command_notice(
                                    "READY CHANGE SENT; WAITING FOR SERVER CONFIRMATION",
                                );
                            }
                            Err(error) => {
                                self.set_command_notice(format!("READY CHANGE FAILED: {error}"))
                            }
                        }
                    } else {
                        self.set_command_notice(
                            "READY CHANGE IS NOT AVAILABLE IN THE CURRENT ROUND",
                        );
                    }
                }
                ClientCommand::SetOption { command, args } => {
                    match self.session.set_option(command.clone(), args.clone()) {
                        Ok(()) => {
                            self.refresh_option_menu();
                            self.commands.push(ClientCommand::RefreshOptionsMenu {
                                command,
                                args,
                                remaining: 120,
                            });
                        }
                        Err(error) => {
                            self.set_command_notice(format!("OPTION REQUEST FAILED: {error}"))
                        }
                    }
                }
                ClientCommand::RefreshOptionsMenu {
                    command,
                    args,
                    remaining,
                } => {
                    self.refresh_option_menu();
                    if remaining > 0
                        && self.ui.option_menu_id().is_some()
                        && !self.option_request_is_authoritative(&command, &args)
                    {
                        self.commands.push(ClientCommand::RefreshOptionsMenu {
                            command,
                            args,
                            remaining: remaining - 1,
                        });
                    }
                }
                ClientCommand::GameCommand { name, args } => {
                    if let Err(error) = self.session.send_game_command(name, args) {
                        self.set_command_notice(format!("GAME COMMAND FAILED: {error}"));
                    }
                }
            }
            if refresh_hud {
                self.refresh_hud_settings(selected);
            }
        }
    }
}

fn option_values_match(kind: qf_protocol::OptionKind, requested: &str, value: &str) -> bool {
    match kind {
        qf_protocol::OptionKind::Toggle => {
            toggle_value(requested).is_some() && toggle_value(requested) == toggle_value(value)
        }
        qf_protocol::OptionKind::MultiSelect { count: 2 } => {
            let requested = requested.split_ascii_whitespace().collect::<Vec<_>>();
            let value = value.split_ascii_whitespace().collect::<Vec<_>>();
            requested.len() == 2
                && value.len() == 2
                && ((requested[0] == value[0] && requested[1] == value[1])
                    || (requested[0] == value[1] && requested[1] == value[0]))
        }
        _ => requested == value,
    }
}

fn toggle_value(value: &str) -> Option<bool> {
    if ["on", "true", "yes", "1"]
        .iter()
        .any(|truthy| value.eq_ignore_ascii_case(truthy))
    {
        Some(true)
    } else if ["off", "false", "no", "0"]
        .iter()
        .any(|falsey| value.eq_ignore_ascii_case(falsey))
    {
        Some(false)
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hud::layout::HudLayout;
    use crate::input::InputState;
    use crate::ui::HudEditor;
    use winit::event::ElementState;
    use winit::keyboard::KeyCode;

    #[test]
    fn option_ack_matching_uses_authoritative_values_without_ordering_assumptions() {
        assert!(option_values_match(
            qf_protocol::OptionKind::Toggle,
            "off",
            "0"
        ));
        assert!(!option_values_match(
            qf_protocol::OptionKind::Toggle,
            "on",
            "off"
        ));
        assert!(option_values_match(
            qf_protocol::OptionKind::MultiSelect { count: 2 },
            "rl lg",
            "lg rl"
        ));
        assert!(!option_values_match(
            qf_protocol::OptionKind::SingleSelect,
            "new",
            "old"
        ));
    }

    #[test]
    fn shift_tab_in_hud_editor_selects_previous_element() {
        let mut state = InputState::new([0.0; 3], 3.0, 100.0);
        state.update_physical_key(KeyCode::ShiftLeft, ElementState::Pressed);
        let key = hud_editor_key(&Key::Named(NamedKey::Tab), state.shift_held());
        assert_eq!(key, Some(EditorKey::Prev));
        let mut editor = HudEditor::new(&HudLayout::default());
        assert_eq!(editor.key(key.unwrap()), EditorOutcome::None);
        assert_eq!(editor.selected(), crate::hud::layout::CROSSHAIR);
        state.update_physical_key(KeyCode::ShiftLeft, ElementState::Released);
        assert!(!state.shift_held());
    }
}
