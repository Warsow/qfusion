use winit::event_loop::ActiveEventLoop;
use winit::keyboard::{Key, NamedKey};
use winit::window::{CursorGrabMode, Fullscreen};

use crate::app::App;
use crate::audio::GameSound;
use crate::command::ClientCommand;
use crate::hud::Screen;
use crate::session::{ClientSession, RecorderEvent};
use crate::ui::{EditorKey, EditorOutcome, LobbyMenuContext};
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
    pub(crate) fn start_audio(&mut self) {
        let Some(init) = self.session.audio_init_data() else {
            tracing::warn!("audio unavailable: session assets are not initialized");
            return;
        };
        match GameSound::from_init(&init) {
            Ok(audio) => self.audio = Some(audio),
            Err(error) => tracing::warn!(%error, "audio unavailable (press B to retry)"),
        }
    }

    pub(crate) fn set_mouse_grab(&mut self, grab: bool) {
        let Some(window) = &self.window else { return };
        let grabbed = grab
            && window
                .set_cursor_grab(CursorGrabMode::Confined)
                .or_else(|_| window.set_cursor_grab(CursorGrabMode::Locked))
                .is_ok();
        if !grab {
            let _ = window.set_cursor_grab(CursorGrabMode::None);
            self.input.clear_gameplay_inputs();
        }
        window.set_cursor_visible(!grabbed);
        self.input.set_grab_state(grabbed);
    }

    pub(crate) fn screen(&self) -> Screen {
        let [width, height] = self
            .renderer
            .as_ref()
            .map(qf_render::Renderer::size)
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

    pub(crate) fn toggle_fullscreen(&mut self) {
        let Some(window) = &self.window else { return };
        self.fullscreen = window.fullscreen().is_none();
        window.set_fullscreen(self.fullscreen.then_some(Fullscreen::Borderless(None)));
        if let Some(renderer) = &mut self.renderer {
            let size = window.inner_size();
            renderer.resize(size.width, size.height);
        }
        let grabbed = self.input.mouse_grabbed;
        if grabbed {
            self.set_mouse_grab(true);
        }
    }

    pub(crate) fn play_sound(&mut self) {
        if self.audio.is_none() {
            self.start_audio();
        }
        if let Some(audio) = &mut self.audio {
            audio.play_test_sound();
        }
    }

    pub(crate) fn recording_status(&mut self, event: RecorderEvent) {
        match event {
            RecorderEvent::Started => {
                self.session.set_tick_logging(true);
                self.hud.record.set_recording(0);
                tracing::info!(path = %self.recorder.path().expect("recording path").display(), "recording started");
            }
            RecorderEvent::NeedWalkMode => {
                self.hud.record.show_message("REC NEED WALK");
                tracing::warn!("recording needs walk mode");
            }
            RecorderEvent::TickCount(ticks) => self.hud.record.set_recording(ticks),
            RecorderEvent::Saved => {
                self.session.set_tick_logging(false);
                self.hud.record.show_message("REC SAVED");
            }
            RecorderEvent::SaveFailed => {
                self.session.set_tick_logging(false);
                self.hud.record.show_message("REC FAILED");
            }
        }
    }

    pub(crate) fn start_recording(&mut self, path: Option<std::path::PathBuf>) {
        let event = self
            .recorder
            .start(self.map.identity.clone(), self.session.walk_state(), path);
        self.recording_status(event);
    }

    pub(crate) fn stop_recording(&mut self) {
        if self.recorder.is_recording() {
            let event = self.recorder.stop_recording();
            self.recording_status(event);
        }
    }

    pub(crate) fn collect_recorded_ticks(&mut self) {
        if !self.recorder.is_recording() {
            return;
        }
        let entries = self.session.take_tick_log();
        let event = self.recorder.collect_recorded_ticks(&entries);
        self.recording_status(event);
        if !self.session.is_walking() {
            self.stop_recording();
        }
    }

    pub(crate) fn lobby_menu_context(&mut self) -> LobbyMenuContext {
        let snapshot = self.session.snapshot();
        LobbyMenuContext {
            gametype: snapshot.gametype,
            match_state: snapshot.match_state,
            team_choice: snapshot.team_choice,
            is_spectating: snapshot.is_spectating,
            can_ready: snapshot.can_ready,
            is_ready: snapshot.is_ready,
            has_loadout: snapshot.loadout.is_some(),
        }
    }

    pub(crate) fn open_in_game_menu(&mut self) {
        let ctx = self.lobby_menu_context();
        self.ui.open_in_game(&ctx);
        self.set_mouse_grab(false);
    }

    pub(crate) fn refresh_hud_settings(&mut self, selected: usize) {
        self.ui
            .refresh_hud_settings(selected, &self.hud.layout, &self.hud.available_huds);
        self.hud.save_layout();
    }

    pub(crate) fn finish_editor(&mut self, outcome: EditorOutcome) {
        match outcome {
            EditorOutcome::None => {}
            EditorOutcome::Changed => {
                if let Some(editor) = &self.ui.hud_editor {
                    self.hud.apply_layout(editor.layout());
                }
            }
            EditorOutcome::Save(layout) => {
                self.hud.apply_layout(&layout);
                self.hud.save_layout();
                self.ui.hud_editor = None;
                self.set_mouse_grab(true);
            }
            EditorOutcome::Cancel => {
                if let Some(editor) = self.ui.hud_editor.take() {
                    self.hud.apply_layout(editor.original());
                }
                self.set_mouse_grab(true);
            }
        }
    }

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
                    self.set_mouse_grab(true);
                }
                ClientCommand::Quit => event_loop.exit(),
                ClientCommand::OpenPauseMenu => {
                    self.open_in_game_menu();
                }
                ClientCommand::BackToPause => {
                    self.open_in_game_menu();
                }
                ClientCommand::OpenHudSettings => {
                    self.ui
                        .open_hud_settings(&self.hud.layout, &self.hud.available_huds);
                    self.set_mouse_grab(false);
                }
                ClientCommand::OpenHudEditor => {
                    self.ui.start_hud_editor(&self.hud.layout);
                    self.set_mouse_grab(false);
                }
                ClientCommand::OpenTeamMenu => {
                    self.ui.open_team(self.session.team_choice());
                    self.set_mouse_grab(false);
                }
                ClientCommand::OpenLoadoutMenu(id) => {
                    if let Some(loadout) = self.session.loadout() {
                        self.ui.open_loadout(&loadout, id);
                        self.set_mouse_grab(false);
                    }
                }
                ClientCommand::CycleHudPreset => self.hud.cycle_preset(&self.assets),
                ClientCommand::CycleSpeedMode => self.hud.cycle_speed_mode(),
                ClientCommand::ToggleHudFps => self.hud.toggle_fps(),
                ClientCommand::ToggleHudMinimap => self.hud.toggle_minimap(),
                ClientCommand::ToggleHudKeys => self.hud.toggle_keys(),
                ClientCommand::ToggleHudStrafe => self.hud.toggle_strafe(),
                ClientCommand::ToggleHudTimers => self.hud.toggle_timers(),
                ClientCommand::CycleCrosshairStyle => self.hud.cycle_crosshair_style(),
                ClientCommand::CycleCrosshairColor => self.hud.cycle_crosshair_color(),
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
                    if self.recorder.is_recording() {
                        self.stop_recording();
                    } else {
                        self.start_recording(None);
                    }
                }
                ClientCommand::SetTeam(choice) => {
                    if let Err(error) = self.session.set_team(choice) {
                        tracing::error!(%error, "failed to change team");
                    } else {
                        let (_, view_angles) = self.session.view();
                        self.input.view_angles = view_angles;
                    }
                    self.ui.close_menu();
                    self.set_mouse_grab(true);
                }
                ClientCommand::ToggleReady => {
                    if let Err(error) = self.session.toggle_ready() {
                        tracing::error!(%error, "failed to toggle ready");
                    }
                    self.ui.close_menu();
                    self.set_mouse_grab(true);
                }
                ClientCommand::SetCarrierPref(enabled) => {
                    if let Err(error) = self.session.set_carrier_pref(enabled) {
                        tracing::error!(%error, "failed to set carrier preference");
                    }
                    if let Some(loadout) = self.session.loadout() {
                        self.ui
                            .open_loadout(&loadout, crate::command::LoadoutMenuId::Loadout);
                        self.ui.menu.set_selected(2);
                    }
                }
                ClientCommand::SpectateCycleTarget => {
                    self.session.cycle_chase_target();
                    self.input.view_angles = self.session.view().1;
                }
                ClientCommand::SpectateToggleMode => {
                    self.session.toggle_spectator_mode();
                    self.input.view_angles = self.session.view().1;
                }
                ClientCommand::SetPrimary(primary) => {
                    if let Err(error) = self.session.set_primary(primary) {
                        tracing::error!(%error, "failed to change primary weapons");
                    }
                    if let Some(loadout) = self.session.loadout() {
                        self.ui
                            .open_loadout(&loadout, crate::command::LoadoutMenuId::Loadout);
                    }
                }
                ClientCommand::SetSecondary(secondary) => {
                    if let Err(error) = self.session.set_secondary(secondary) {
                        tracing::error!(%error, "failed to change secondary weapon");
                    }
                    if let Some(loadout) = self.session.loadout() {
                        self.ui
                            .open_loadout(&loadout, crate::command::LoadoutMenuId::Loadout);
                    }
                }
                ClientCommand::GameCommand { name, args } => {
                    if let Err(error) = self.session.game_command(&name, &args) {
                        tracing::error!(%error, %name, "game command failed");
                    }
                }
            }
            if refresh_hud {
                self.refresh_hud_settings(selected);
            }
        }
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
