use std::sync::Arc;
use std::time::Instant;

use qf_content::assets::AssetManager;
use qf_math::{Vec3, ViewAngles};
use qf_render::camera::CameraView;
use qf_render::model::DynamicProp;
use qf_render::scene::SceneFrame;
use qf_sim::combat::{LASERGUN_TRACE_EXTENT, WeaponId, WeaponState};

use winit::application::ApplicationHandler;
use winit::event::{DeviceEvent, DeviceId, ElementState, MouseButton, WindowEvent};
use winit::event_loop::ActiveEventLoop;
use winit::keyboard::{Key, KeyCode, NamedKey, PhysicalKey};
use winit::window::{CursorGrabMode, Fullscreen, Window, WindowId};

use crate::audio::{FrameAudio, GameSound};
use crate::cli::CliOptions;
use crate::command::{ClientCommand, CommandQueue};
use crate::config::keybinds::Keybinds;
use crate::content::{LoadedMap, load_content};
use crate::hud::runtime::HudKeyState;
use crate::hud::{HudController, HudFrameContext, Screen};
use crate::input::{
    InputState, route_cursor_moved, route_focused, route_keyboard_input, route_mouse_input,
    route_mouse_wheel,
};
use crate::session::{ActiveSession, ClientSession, MovementRecorder, RecorderEvent};
use crate::ui::{EditorKey, EditorOutcome, LobbyMenuContext, MenuKey, UiManager};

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

fn hud_editor_key(logical: &Key, shift: bool) -> Option<EditorKey> {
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

    fn start_audio(&mut self) {
        let Some(init) = self.session.audio_init_data() else {
            tracing::warn!("audio unavailable: session assets are not initialized");
            return;
        };
        match GameSound::from_init(&init) {
            Ok(audio) => self.audio = Some(audio),
            Err(error) => tracing::warn!(%error, "audio unavailable (press B to retry)"),
        }
    }

    fn set_mouse_grab(&mut self, grab: bool) {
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

    fn screen(&self) -> Screen {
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

    fn toggle_fullscreen(&mut self) {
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

    fn play_sound(&mut self) {
        if self.audio.is_none() {
            self.start_audio();
        }
        if let Some(audio) = &mut self.audio {
            audio.play_test_sound();
        }
    }

    fn recording_status(&mut self, event: RecorderEvent) {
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

    fn start_recording(&mut self, path: Option<std::path::PathBuf>) {
        let event = self
            .recorder
            .start(self.map.identity.clone(), self.session.walk_state(), path);
        self.recording_status(event);
    }

    fn stop_recording(&mut self) {
        if self.recorder.is_recording() {
            let event = self.recorder.stop_recording();
            self.recording_status(event);
        }
    }

    fn collect_recorded_ticks(&mut self) {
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

    fn lobby_menu_context(&mut self) -> LobbyMenuContext {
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

    fn open_in_game_menu(&mut self) {
        let ctx = self.lobby_menu_context();
        self.ui.open_in_game(&ctx);
        self.set_mouse_grab(false);
    }

    fn refresh_hud_settings(&mut self, selected: usize) {
        self.ui
            .refresh_hud_settings(selected, &self.hud.layout, &self.hud.available_huds);
        self.hud.save_layout();
    }

    fn finish_editor(&mut self, outcome: EditorOutcome) {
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

    fn process_commands(&mut self, event_loop: &ActiveEventLoop) {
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

    fn redraw(&mut self, event_loop: &ActiveEventLoop) {
        profiling::scope!("client::redraw");
        if !self.commands.is_empty() {
            self.process_commands(event_loop);
        }
        let now = Instant::now();
        let elapsed = self
            .last_frame
            .replace(now)
            .map_or(std::time::Duration::ZERO, |last| now.duration_since(last));
        let zoom_time = self.session.zoom_time();
        let walk = self.input.step_frame_input(
            elapsed,
            zoom_time,
            self.session.is_walking(),
            !self.ui.is_active(),
        );
        let step = {
            profiling::scope!("client::sim_catchup");
            match self.session.step(&self.map, elapsed, walk, &mut || {
                self.input.weapon_input.take()
            }) {
                Ok(step) => step,
                Err(error) => {
                    tracing::error!(%error, "player simulation failed");
                    event_loop.exit();
                    return;
                }
            }
        };
        self.fx.add_explosions(&step.explosions);
        if let Some(audio) = &mut self.audio {
            profiling::scope!("client::audio_explosions");
            audio.play_explosions(&step.explosions);
        }
        self.collect_recorded_ticks();
        let (eye, sim_angles) = self.session.view();
        self.input
            .sync_view_after_step(sim_angles, step.view_rewritten);
        for event in &step.events.triggers {
            tracing::debug!(?event, "trigger event");
        }
        let snapshot = self.session.snapshot();
        if let Some(audio) = &mut self.audio {
            profiling::scope!("client::audio_update");
            audio.update(FrameAudio {
                eye,
                yaw: self.input.view_angles[1],
                local_player: snapshot.local_slot,
                inventory: snapshot.inventory.as_ref(),
                fire_held: snapshot.can_shoot && self.input.weapon_input.is_firing(),
                movement: &step.events.movement,
                triggers: &step.events.triggers,
                weapons: &step.events.weapons,
                projectiles: &snapshot.projectiles,
                pickups: &step.events.pickup_sounds,
                movers: &snapshot.movers,
                dt: elapsed.as_secs_f32(),
            });
            audio.handle_sim_sounds(&step.events.sounds);
        }
        self.fx.update(
            elapsed.as_secs_f32(),
            &step.events.weapons,
            &snapshot.projectiles,
        );
        let laser_firing = snapshot.can_shoot
            && self.input.weapon_input.is_firing()
            && snapshot.inventory.as_ref().is_some_and(|inventory| {
                inventory.selected() == Some(WeaponId::Lasergun)
                    && inventory.target() == Some(WeaponId::Lasergun)
                    && inventory.state() == WeaponState::Firing
            });
        if laser_firing || self.fx.has_laser_beam(snapshot.local_slot) {
            let start = Vec3::from_array(eye);
            let end = start
                + ViewAngles::from_array(self.input.view_angles).forward()
                    * WeaponId::Lasergun.def().ray_range;
            let extent = Vec3::splat(LASERGUN_TRACE_EXTENT);
            let trace = self.session.trace_solid(start, -extent, extent, end);
            self.fx.track_laser_beam(
                snapshot.local_slot,
                start,
                trace.end_position,
                self.input.view_angles,
                laser_firing,
            );
        }
        let mut dynamic_props = Vec::new();
        for dynamic in &snapshot.dynamic_models {
            let light = self.map.sample_prop_light(dynamic.origin);
            for model in &dynamic.models {
                dynamic_props.push(DynamicProp {
                    stable_id: dynamic.id,
                    model: model.model.clone(),
                    skin: None,
                    attach_to_tag: model.attach_to_tag.clone(),
                    origin: dynamic.origin,
                    yaw_degrees: dynamic.yaw_degrees,
                    animated: model.animated,
                    visible: true,
                    light,
                });
            }
        }
        for enemy in &snapshot.enemies {
            dynamic_props.push(DynamicProp::enemy(
                enemy.id,
                enemy.model.model.clone(),
                enemy.skin.clone(),
                enemy.origin,
                enemy.yaw_degrees,
                enemy.visible,
                self.map.sample_prop_light(enemy.origin),
            ));
        }
        for player in &snapshot.players {
            if !player.is_local && player.alive && snapshot.chase_target != Some(player.slot) {
                dynamic_props.push(DynamicProp::enemy(
                    0x4000_0000 | player.slot as u32,
                    qf_content::assets::paths::models::DEFAULT_PLAYER_MODEL.to_owned(),
                    Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN.to_owned()),
                    player.origin,
                    player.yaw,
                    true,
                    self.map.sample_prop_light(player.origin),
                ));
            }
        }
        let screen = self.screen();
        self.hud.sync_frame(
            &self.map,
            &snapshot,
            Some(&step),
            HudFrameContext {
                now_secs: self.start_instant.elapsed().as_secs_f32(),
                dt: elapsed.as_secs_f32(),
                view_angles: self.input.view_angles,
                aspect: screen.width / screen.height,
                fov_x: self.input.fov,
                keys: HudKeyState {
                    forward: self.input.pressed_keys.contains(&KeyCode::KeyW),
                    backward: self.input.pressed_keys.contains(&KeyCode::KeyS),
                    left: self.input.pressed_keys.contains(&KeyCode::KeyA),
                    right: self.input.pressed_keys.contains(&KeyCode::KeyD),
                    fire: self.input.weapon_input.is_firing(),
                    jump: self.input.pressed_keys.contains(&KeyCode::Space),
                    crouch: self.input.pressed_keys.contains(&KeyCode::KeyC),
                    special: self.input.right_mouse_down,
                },
                scoreboard: self.input.scoreboard_held(),
                ui_active: self.ui.is_active(),
                cursor: self.input.cursor,
            },
        );
        if let Some(renderer) = &mut self.renderer {
            let dynamic_lights = self.fx.dynamic_lights();
            renderer.set_entities_visible(&step.events.visibility);
            renderer.set_dynamic_props(&self.assets, &dynamic_props);
            let canvas = {
                profiling::scope!("client::hud_build");
                self.hud.build_canvas(
                    &screen,
                    snapshot.is_spectating,
                    snapshot.bomb_hud.as_ref(),
                    self.ui.is_active(),
                    |screen, canvas| self.ui.draw(screen, canvas),
                )
            };
            renderer.render(
                &SceneFrame {
                    camera: CameraView {
                        eye,
                        view_angles: self.input.view_angles,
                        aspect: screen.width / screen.height,
                        fov_x: self.input.fov,
                        zoom_time: snapshot.zoom_time,
                    },
                    time: self.start_instant.elapsed().as_secs_f32(),
                    movers: &snapshot.movers,
                    projectiles: &snapshot.projectiles,
                    fx: &self.fx,
                    local_player: Some(snapshot.local_slot),
                    dynamic_lights: &dynamic_lights,
                    view_weapon: None,
                    player_models: &[],
                },
                canvas,
                screen.scale,
            );
        }
        if let Some(window) = &self.window {
            window.request_redraw();
        }
        profiling::finish_frame!();
        self.traced_frames += 1;
        if self
            .trace_frames
            .is_some_and(|limit| self.traced_frames >= limit)
        {
            event_loop.exit();
        }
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
                        let key = hud_editor_key(&event.logical_key, self.input.shift_held());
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hud::layout::HudLayout;
    use crate::ui::HudEditor;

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
