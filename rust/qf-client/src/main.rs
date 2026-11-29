//! Window/input lifecycle (winit). Wires input events to renderer and audio.
//! Renders a parsed BSP world mesh. Mouse look uses raw device motion (cursor events are ignored). Escape releases the grab, click or focus re-grabs, Shift+Escape or window close exits.

mod bomb;
mod crosshair;
mod fx;
mod game_sound;
mod headless;
mod hud;
mod hud_editor;
mod hud_layout;
mod item_models;
mod keybinds;
mod loadout;
mod local_sim;
mod menu;
mod model_render;
mod pickup_view;
mod render;
mod weapon_hud;
mod weapon_input;
mod world;

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

use hud::HudElement;
use qf_engine::content::bsp::{Bsp, WorldMesh, read_pk3_entry};
use qf_engine::content::shader::ShaderLib;
use qf_engine::simulation::combat::Team;
use qf_engine::simulation::entities::{MapEntities, TriggerEvent};
use qf_engine::simulation::movement::bsp_world::BspWorld;
use qf_engine::simulation::movement::player::NoclipPlayer;
use qf_engine::simulation::movement::walk::WalkCommand;
use qf_engine::simulation::recording::{MapIdentity, Recorder};
use winit::application::ApplicationHandler;
use winit::event::{
    DeviceEvent, DeviceId, ElementState, MouseButton, MouseScrollDelta, WindowEvent,
};
use winit::event_loop::{ActiveEventLoop, ControlFlow, EventLoop};
use winit::keyboard::{Key, KeyCode, NamedKey, PhysicalKey};
use winit::window::{CursorGrabMode, Fullscreen, Window, WindowId};

const USAGE: &str = "usage: qf-client <map.bsp | pack.pk3> [--entry maps/wbomb1.bsp] [--sensitivity 3.0] [--game-dir <basewsw>]... [--team alpha|beta] [--freeplay] [--fullscreen] [--fov 110] [--record FILE] [--screenshot out.png [--shot-eye x,y,z] [--shot-angles p,y,r] [--shot-size WxH]]\nF9 starts/stops a movement recording (see docs/movement-recording.md); --record FILE starts one at launch.";

/// Legacy defaults (`source/client/cgame/cg_input.cpp`): view delta is
/// counts * sensitivity * m_yaw/m_pitch with m_yaw = m_pitch = 0.022; acceleration
/// (`m_accel`) and `m_filter` default to off and are not implemented.
const DEGREES_PER_COUNT: f32 = 0.022;
const SENSITIVITY_STEP: f32 = 0.5;
const MIN_SENSITIVITY: f32 = 0.5;
const DEFAULT_SENSITIVITY: f32 = 3.0;
const MAX_PITCH: f32 = 89.0;

struct App {
    window: Option<Arc<Window>>,
    renderer: Option<render::Renderer>,
    audio: Option<game_sound::GameSound>,
    pickups: pickup_view::PickupView,
    game_dirs: Vec<PathBuf>,
    map_pk3: Option<PathBuf>,
    world_mesh: Option<WorldMesh>,
    bsp: Arc<Bsp>,
    /// Local Bomb and Defuse match; absent with `--freeplay`.
    bomb: Option<bomb::BombSession>,
    simulation: local_sim::LocalSim,
    /// Look direction owned by the client. The simulation only sees it on 125 Hz ticks, so
    /// re-reading it from there would drop input on frames that run no tick.
    view_angles: [f32; 3],
    pressed_keys: HashSet<KeyCode>,
    right_mouse_down: bool,
    hud_ups: hud::UpsCounter,
    hud_fps: hud::FpsCounter,
    hud_record: hud::RecordIndicator,
    /// Fed once the client runs on Sim (no inventory before that).
    weapon_hud: weapon_hud::WeaponHud,
    crosshair: crosshair::Crosshair,
    /// Collected from the keyboard and mouse; handed to the simulation once per frame.
    weapon_input: weapon_input::WeaponInput,
    fx: fx::Fx,
    recorder: Option<Recorder>,
    record_path: Option<PathBuf>,
    map: MapIdentity,
    hud_canvas: hud::Canvas,
    sensitivity: f32,
    mouse_grabbed: bool,
    menu: menu::Menu,
    keybinds: keybinds::Keybinds,
    layout: hud_layout::HudLayout,
    hud_editor: Option<hud_editor::HudEditor>,
    /// Last cursor position in window pixels, for menu hit-testing.
    cursor: [f32; 2],
    /// The first raw motion after a grab can carry a stale jump; drop it.
    skip_next_motion: bool,
    /// Raw motion accumulated since the last frame; consumed once per redraw.
    mouse_delta: [f64; 2],
    last_frame: Option<Instant>,
    /// Start in borderless fullscreen (`--fullscreen`).
    fullscreen: bool,
    /// Horizontal field of view in degrees (`--fov`).
    fov: f32,
}

impl App {
    #[allow(clippy::too_many_arguments)]
    fn new(
        bsp: Arc<Bsp>,
        bomb: Option<bomb::BombSession>,
        world_mesh: WorldMesh,
        player: NoclipPlayer,
        sensitivity: f32,
        game_dirs: Vec<PathBuf>,
        map_pk3: Option<PathBuf>,
        map: MapIdentity,
        record_path: Option<PathBuf>,
    ) -> Self {
        let entities = MapEntities::spawn(&bsp.parsed_entities, &*bsp);
        for warning in entities.warnings() {
            eprintln!(
                "entity {} ({}): {}",
                warning.entity, warning.classname, warning.reason
            );
        }
        println!(
            "map entities: {} triggers simulated, {} classnames unsupported",
            entities.trigger_count(),
            entities.unsupported_classnames().len()
        );
        let mut simulation = local_sim::LocalSim::new(&player, entities);
        let layout = match hud_layout::layout_path() {
            Some(path) => {
                let (layout, error) = hud_layout::HudLayout::load(&path);
                if let Some(error) = error {
                    eprintln!("hud layout ignored: {error}");
                }
                layout
            }
            None => hud_layout::HudLayout::default(),
        };
        let keybinds = match keybinds::keybinds_path() {
            Some(path) => {
                let (binds, warnings) = keybinds::Keybinds::load(&path);
                for warning in warnings {
                    eprintln!("keybinds: {warning}");
                }
                binds
            }
            None => keybinds::Keybinds::default(),
        };
        let mut hud_ups = hud::UpsCounter::new();
        hud_ups.set_layout(layout.get(hud_layout::UPS));
        let mut hud_fps = hud::FpsCounter::new();
        hud_fps.set_layout(layout.get(hud_layout::FPS));
        let mut hud_record = hud::RecordIndicator::new();
        hud_record.set_layout(layout.get(hud_layout::RECORD));
        let mut weapon_hud = weapon_hud::WeaponHud::new();
        weapon_hud.set_layout(&layout);
        let mut crosshair = crosshair::Crosshair::new();
        crosshair.set_layout(&layout);
        let mut app = Self {
            window: None,
            renderer: None,
            audio: None,
            pickups: pickup_view::PickupView::new(&bsp.parsed_entities),
            game_dirs,
            map_pk3,
            world_mesh: Some(world_mesh),
            bsp,
            bomb,
            view_angles: simulation.view().1,
            simulation,
            pressed_keys: HashSet::new(),
            right_mouse_down: false,
            hud_ups,
            hud_fps,
            hud_record,
            weapon_hud,
            crosshair,
            weapon_input: weapon_input::WeaponInput::default(),
            fx: fx::Fx::default(),
            recorder: None,
            record_path: None,
            map,
            hud_canvas: hud::Canvas::default(),
            sensitivity,
            mouse_grabbed: false,
            menu: menu::Menu::pause(),
            keybinds,
            layout,
            hud_editor: None,
            cursor: [0.0; 2],
            skip_next_motion: false,
            mouse_delta: [0.0; 2],
            last_frame: None,
            fullscreen: false,
            fov: render::DEFAULT_FOV_X,
        };
        app.start_audio();
        if let Some(path) = record_path {
            app.start_recording(Some(path));
        }
        app
    }

    /// Starts recording walking ticks. Recording only copies each tick's command and result,
    /// so it cannot change the simulation.
    fn start_recording(&mut self, path: Option<PathBuf>) {
        let Some(walk) = (if let Some(bomb) = &self.bomb {
            bomb.walk()
        } else {
            self.simulation.walk()
        }) else {
            self.hud_record.show_message("REC NEED WALK");
            eprintln!("recording needs walk mode");
            return;
        };
        let initial = walk.state;
        // Entities are installed, so live ticks take the trigger-aware path.
        let generator = concat!("qf-client ", env!("CARGO_PKG_VERSION"));
        self.recorder = Some(Recorder::start(
            self.map.clone(),
            generator,
            125,
            true,
            &initial,
        ));
        self.record_path = Some(path.unwrap_or_else(default_recording_path));
        if self.bomb.is_none() {
            self.simulation.set_tick_logging(true);
        }
        self.hud_record.set_recording(0);
        println!("recording started");
    }

    /// Drains logged ticks into the recorder; stops and saves if the player left walk mode.
    fn collect_recorded_ticks(&mut self) {
        let Some(recorder) = &mut self.recorder else {
            return;
        };
        if self.bomb.is_none() {
            for entry in self.simulation.take_tick_log() {
                recorder.push(&entry);
            }
        }
        let ticks = recorder.tick_count();
        let is_walking = self
            .bomb
            .as_ref()
            .map_or_else(|| self.simulation.is_walking(), |bomb| bomb.is_walking());
        if is_walking {
            self.hud_record.set_recording(ticks);
        } else {
            self.stop_recording();
        }
    }

    fn stop_recording(&mut self) {
        if self.bomb.is_none() {
            self.simulation.set_tick_logging(false);
        }
        let (Some(recorder), Some(path)) = (self.recorder.take(), self.record_path.take()) else {
            return;
        };
        let recording = recorder.finish();
        match std::fs::write(&path, recording.to_text()) {
            Ok(()) => {
                println!(
                    "saved recording: {} ticks -> {}",
                    recording.ticks.len(),
                    path.display()
                );
                self.hud_record.show_message("REC SAVED");
            }
            Err(e) => {
                eprintln!("failed to save recording {}: {e}", path.display());
                self.hud_record.show_message("REC FAILED");
            }
        }
    }

    fn start_audio(&mut self) {
        let vfs = game_sound::mount_content(&self.game_dirs, self.map_pk3.as_deref());
        match game_sound::GameSound::new(vfs, &self.bsp) {
            Ok(a) => self.audio = Some(a),
            Err(e) => eprintln!("audio unavailable: {e} (press B to retry)"),
        }
    }

    fn key_axis(&self, positive: KeyCode, negative: KeyCode) -> f32 {
        let positive = if self.pressed_keys.contains(&positive) {
            1.0
        } else {
            0.0
        };
        let negative = if self.pressed_keys.contains(&negative) {
            1.0
        } else {
            0.0
        };
        positive - negative
    }

    fn set_mouse_grab(&mut self, grab: bool) {
        let Some(window) = &self.window else { return };
        if grab {
            let grabbed = window
                .set_cursor_grab(CursorGrabMode::Confined)
                .or_else(|_| window.set_cursor_grab(CursorGrabMode::Locked))
                .is_ok();
            self.skip_next_motion = grabbed;
            window.set_cursor_visible(!grabbed);
            self.mouse_grabbed = grabbed;
        } else {
            let _ = window.set_cursor_grab(CursorGrabMode::None);
            window.set_cursor_visible(true);
            self.mouse_grabbed = false;
            // Released input never fires: menus and lost focus drop held fire.
            self.weapon_input.clear();
        }
        self.mouse_delta = [0.0; 2];
    }

    fn screen(&self) -> hud::Screen {
        let (width, height) = self.renderer.as_ref().map_or((1.0, 1.0), |r| {
            let [w, h] = r.size();
            (w, h)
        });
        hud::Screen {
            width,
            height,
            scale: self
                .window
                .as_ref()
                .map_or(1.0, |w| w.scale_factor() as f32),
        }
    }

    /// Whether a menu or the HUD editor owns the input (gameplay input is neutral).
    fn ui_active(&self) -> bool {
        self.menu.is_open() || self.hud_editor.is_some()
    }

    fn apply_layout(&mut self, layout: &hud_layout::HudLayout) {
        self.hud_ups.set_layout(layout.get(hud_layout::UPS));
        self.hud_fps.set_layout(layout.get(hud_layout::FPS));
        self.hud_record.set_layout(layout.get(hud_layout::RECORD));
        self.weapon_hud.set_layout(layout);
        self.crosshair.set_layout(layout);
        self.layout = layout.clone();
    }

    fn start_hud_editor(&mut self) {
        self.menu.close();
        self.hud_editor = Some(hud_editor::HudEditor::new(&self.layout));
        self.set_mouse_grab(false);
    }

    fn finish_editor(&mut self, outcome: hud_editor::EditorOutcome) {
        use hud_editor::EditorOutcome;
        match outcome {
            EditorOutcome::None => {}
            EditorOutcome::Changed => {
                if let Some(editor) = &self.hud_editor {
                    let layout = editor.layout().clone();
                    self.apply_layout(&layout);
                }
            }
            EditorOutcome::Save(layout) => {
                self.apply_layout(&layout);
                if let Some(path) = hud_layout::layout_path()
                    && let Err(error) = layout.save(&path)
                {
                    eprintln!("hud layout not saved: {}: {error}", path.display());
                }
                self.hud_editor = None;
                self.set_mouse_grab(true);
            }
            EditorOutcome::Cancel => {
                if let Some(editor) = self.hud_editor.take() {
                    self.apply_layout(editor.original());
                }
                self.set_mouse_grab(true);
            }
        }
    }

    fn open_menu(&mut self) {
        self.menu = menu::Menu::pause();
        self.menu.open();
        self.set_mouse_grab(false);
    }

    fn apply_ui_action(&mut self, action: menu::UiAction, event_loop: &ActiveEventLoop) {
        match action {
            menu::UiAction::Resume => {
                self.menu.close();
                self.set_mouse_grab(true);
            }
            menu::UiAction::Quit => event_loop.exit(),
            menu::UiAction::EditHud => self.start_hud_editor(),
            menu::UiAction::OpenMenu(id) => {
                if let Some(bomb) = &self.bomb {
                    self.menu = bomb.loadout.menu(id);
                    self.menu.open();
                }
            }
            menu::UiAction::SetPrimary(pair) => {
                if let Some(bomb) = &mut self.bomb {
                    bomb.set_primary(pair);
                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                    self.menu.open();
                }
            }
            menu::UiAction::SetSecondary(weapon) => {
                if let Some(bomb) = &mut self.bomb {
                    bomb.set_secondary(weapon);
                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                    self.menu.open();
                }
            }
            menu::UiAction::SetTeam(choice) => {
                if let Some(bomb) = &mut self.bomb {
                    bomb.set_team(choice);
                }
                self.menu.close();
                self.set_mouse_grab(true);
            }
            menu::UiAction::Command { name, args } => {
                if let Some(bomb) = &mut self.bomb {
                    bomb.command(&name, &args);
                }
            }
        }
    }

    fn alt_held(&self) -> bool {
        self.pressed_keys.contains(&KeyCode::AltLeft)
            || self.pressed_keys.contains(&KeyCode::AltRight)
    }

    /// Borderless fullscreen on the current monitor. The surface is resized by the `Resized`
    /// event the window system sends; the grab is re-applied because some platforms drop it on
    /// a mode change. `view_angles` is client-owned, so look direction is untouched.
    fn toggle_fullscreen(&mut self) {
        let Some(window) = &self.window else { return };
        let fullscreen = window.fullscreen().is_none();
        window.set_fullscreen(fullscreen.then_some(Fullscreen::Borderless(None)));
        if let Some(r) = &mut self.renderer {
            let size = window.inner_size();
            r.resize(size.width, size.height);
        }
        if self.mouse_grabbed {
            self.set_mouse_grab(true);
        }
    }

    fn play_sound(&mut self) {
        if self.audio.is_none() {
            self.start_audio();
        }
        if let Some(a) = &mut self.audio {
            a.play_test_sound();
        }
    }
}

impl ApplicationHandler for App {
    fn resumed(&mut self, event_loop: &ActiveEventLoop) {
        if self.window.is_some() {
            return;
        }
        let attrs = Window::default_attributes()
            .with_title("qfusion - WASD move, Space jump, C crouch, Right mouse/Shift dash, V walk/noclip, R/F noclip up/down, arrows look, B test sound, +/- sensitivity, F11/Alt+Enter fullscreen, Esc release mouse, Shift+Esc quit")
            .with_fullscreen(self.fullscreen.then_some(Fullscreen::Borderless(None)));
        let window = match event_loop.create_window(attrs) {
            Ok(w) => Arc::new(w),
            Err(e) => {
                eprintln!("failed to create window: {e}");
                event_loop.exit();
                return;
            }
        };
        let Some(world_mesh) = self.world_mesh.take() else {
            eprintln!("failed to initialize renderer: parsed BSP mesh is unavailable");
            event_loop.exit();
            return;
        };
        let mut submodels: Vec<(usize, WorldMesh)> = Vec::new();
        let mover_poses = if let Some(bomb) = &self.bomb {
            bomb.movers()
        } else {
            self.simulation.movers()
        };
        for pose in mover_poses {
            if submodels.iter().all(|(m, _)| *m != pose.model) {
                match self.bsp.model_mesh(pose.model) {
                    Ok(mesh) => submodels.push((pose.model, mesh)),
                    Err(e) => eprintln!("mover model *{}: {e}", pose.model),
                }
            }
        }
        let content = load_content(&self.game_dirs, self.map_pk3.as_deref());
        match render::Renderer::new(
            self.fov,
            window.clone(),
            &content,
            &self.bsp,
            &world_mesh,
            submodels,
        ) {
            Ok(r) => self.renderer = Some(r),
            Err(e) => {
                eprintln!("failed to initialize renderer: {e}");
                event_loop.exit();
                return;
            }
        }
        window.request_redraw();
        self.window = Some(window);
        self.set_mouse_grab(true);
    }

    fn device_event(&mut self, _event_loop: &ActiveEventLoop, _id: DeviceId, event: DeviceEvent) {
        if let DeviceEvent::MouseMotion { delta } = event
            && self.mouse_grabbed
        {
            if std::mem::take(&mut self.skip_next_motion) {
                return;
            }
            self.mouse_delta[0] += delta.0;
            self.mouse_delta[1] += delta.1;
        }
    }

    fn window_event(&mut self, event_loop: &ActiveEventLoop, _id: WindowId, event: WindowEvent) {
        match event {
            WindowEvent::CloseRequested => event_loop.exit(),
            WindowEvent::KeyboardInput { event, .. } => {
                if let PhysicalKey::Code(code) = event.physical_key {
                    if event.state == ElementState::Pressed {
                        self.pressed_keys.insert(code);
                    } else {
                        self.pressed_keys.remove(&code);
                    }
                }
                if event.state == ElementState::Pressed && !event.repeat {
                    if self.hud_editor.is_some() {
                        let shift = self.pressed_keys.contains(&KeyCode::ShiftLeft)
                            || self.pressed_keys.contains(&KeyCode::ShiftRight);
                        let key = match &event.logical_key {
                            Key::Named(NamedKey::Tab) if shift => Some(hud_editor::EditorKey::Prev),
                            Key::Named(NamedKey::Tab) => Some(hud_editor::EditorKey::Next),
                            Key::Named(NamedKey::Enter) => Some(hud_editor::EditorKey::Save),
                            Key::Named(NamedKey::Escape) => Some(hud_editor::EditorKey::Cancel),
                            Key::Character(c) => match c.as_str() {
                                "e" | "E" => Some(hud_editor::EditorKey::Toggle),
                                "+" | "=" => Some(hud_editor::EditorKey::ScaleUp),
                                "-" | "_" => Some(hud_editor::EditorKey::ScaleDown),
                                "c" => Some(hud_editor::EditorKey::NextColor),
                                "C" => Some(hud_editor::EditorKey::PrevColor),
                                "r" => Some(hud_editor::EditorKey::Reset),
                                "R" => Some(hud_editor::EditorKey::ResetAll),
                                "x" | "X" => Some(hud_editor::EditorKey::Style),
                                "]" => Some(hud_editor::EditorKey::SizeUp),
                                "[" => Some(hud_editor::EditorKey::SizeDown),
                                "." => Some(hud_editor::EditorKey::ThicknessUp),
                                "," => Some(hud_editor::EditorKey::ThicknessDown),
                                "'" => Some(hud_editor::EditorKey::GapUp),
                                ";" => Some(hud_editor::EditorKey::GapDown),
                                _ => None,
                            },
                            _ => None,
                        };
                        if let Some(key) = key {
                            let outcome = self.hud_editor.as_mut().map(|e| e.key(key));
                            if let Some(outcome) = outcome {
                                self.finish_editor(outcome);
                            }
                        }
                        return;
                    }
                    if self.menu.is_open() {
                        let shift = self.pressed_keys.contains(&KeyCode::ShiftLeft)
                            || self.pressed_keys.contains(&KeyCode::ShiftRight);
                        let menu_key = match &event.logical_key {
                            Key::Named(NamedKey::ArrowUp) => Some(menu::MenuKey::Up),
                            Key::Named(NamedKey::ArrowDown) => Some(menu::MenuKey::Down),
                            Key::Named(NamedKey::Enter) if !self.alt_held() => {
                                Some(menu::MenuKey::Activate)
                            }
                            Key::Named(NamedKey::Escape) if !shift => Some(menu::MenuKey::Back),
                            _ => None,
                        };
                        if let Some(key) = menu_key {
                            if let Some(action) = self.menu.key(key) {
                                self.apply_ui_action(action, event_loop);
                            }
                            return;
                        }
                        // Gameplay binds are inert while a menu is open.
                        if !matches!(event.logical_key, Key::Named(_)) {
                            return;
                        }
                    }
                    match event.logical_key {
                        Key::Named(NamedKey::F11) => self.toggle_fullscreen(),
                        Key::Named(NamedKey::Enter) if self.alt_held() => self.toggle_fullscreen(),
                        Key::Named(NamedKey::Escape) => {
                            let shift = self.pressed_keys.contains(&KeyCode::ShiftLeft)
                                || self.pressed_keys.contains(&KeyCode::ShiftRight);
                            if shift {
                                event_loop.exit();
                            } else {
                                self.open_menu();
                            }
                        }
                        Key::Character(ref key) if key == "+" || key == "=" => {
                            self.sensitivity += SENSITIVITY_STEP;
                            println!("sensitivity {}", self.sensitivity);
                        }
                        Key::Character(ref key) if key == "-" || key == "_" => {
                            self.sensitivity =
                                (self.sensitivity - SENSITIVITY_STEP).max(MIN_SENSITIVITY);
                            println!("sensitivity {}", self.sensitivity);
                        }
                        Key::Named(NamedKey::F9) => {
                            if self.recorder.is_some() {
                                self.stop_recording();
                            } else {
                                self.start_recording(None);
                            }
                        }
                        Key::Character(ref typed) if self.weapon_input.select_key(typed) => {}
                        Key::Character(ref typed) => match self.keybinds.action_for(typed) {
                            Some(keybinds::Action::SoundTest) => self.play_sound(),
                            Some(keybinds::Action::DropBomb) => {
                                if let Some(bomb) = &mut self.bomb {
                                    bomb.command("drop", "");
                                }
                            }
                            Some(keybinds::Action::Suicide) => {
                                if let Some(bomb) = &mut self.bomb {
                                    bomb.command("suicide", "");
                                }
                            }
                            Some(keybinds::Action::LoadoutMenu) => {
                                if let Some(bomb) = &self.bomb {
                                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                                    self.menu.open();
                                    self.set_mouse_grab(false);
                                }
                            }
                            Some(keybinds::Action::TeamMenu) => {
                                if let Some(bomb) = &self.bomb {
                                    self.menu = menu::Menu::team(bomb.team_choice());
                                    self.menu.open();
                                    self.set_mouse_grab(false);
                                }
                            }
                            Some(keybinds::Action::HudEditor) => self.start_hud_editor(),
                            None => {}
                        },
                        _ => {}
                    }
                }
            }
            WindowEvent::CursorMoved { position, .. } => {
                self.cursor = [position.x as f32, position.y as f32];
                let screen = self.screen();
                self.menu.hover(&screen, self.cursor);
                let cursor = self.cursor;
                let outcome = self
                    .hud_editor
                    .as_mut()
                    .map(|editor| editor.pointer_move(&screen, cursor));
                if let Some(outcome) = outcome {
                    self.finish_editor(outcome);
                }
            }
            WindowEvent::MouseInput {
                state,
                button: MouseButton::Left,
                ..
            } if self.hud_editor.is_some() => {
                let screen = self.screen();
                let cursor = self.cursor;
                if let Some(editor) = &mut self.hud_editor {
                    if state == ElementState::Pressed {
                        editor.pointer_down(&screen, cursor);
                    } else {
                        editor.pointer_up();
                    }
                }
            }
            WindowEvent::MouseInput {
                state: ElementState::Pressed,
                button: MouseButton::Left,
                ..
            } if self.menu.is_open() => {
                let screen = self.screen();
                if let Some(action) = self.menu.click(&screen, self.cursor) {
                    self.apply_ui_action(action, event_loop);
                }
            }
            WindowEvent::MouseInput {
                state,
                button: MouseButton::Right,
                ..
            } => self.right_mouse_down = state == ElementState::Pressed,
            WindowEvent::MouseInput {
                state: ElementState::Pressed,
                button: MouseButton::Left,
                ..
            } if !self.mouse_grabbed => self.set_mouse_grab(true),
            WindowEvent::MouseInput {
                state,
                button: MouseButton::Left,
                ..
            } => self.weapon_input.set_fire(
                state == ElementState::Pressed && self.mouse_grabbed && !self.ui_active(),
            ),
            WindowEvent::MouseWheel { delta, .. } if self.mouse_grabbed && !self.ui_active() => {
                let lines = match delta {
                    MouseScrollDelta::LineDelta(_, y) => y,
                    MouseScrollDelta::PixelDelta(pos) => pos.y as f32 / 40.0,
                };
                // Wheel up selects the previous weapon, like the legacy client.
                self.weapon_input.cycle(-(lines.round() as i32));
            }
            WindowEvent::Focused(false) => {
                self.pressed_keys.clear();
                self.right_mouse_down = false;
                self.set_mouse_grab(false);
            }
            WindowEvent::Focused(true) => {
                if !self.ui_active() {
                    self.set_mouse_grab(true);
                }
            }
            WindowEvent::Resized(size) => {
                if let Some(r) = &mut self.renderer {
                    r.resize(size.width, size.height);
                }
            }
            WindowEvent::ScaleFactorChanged { .. } => {
                if let (Some(r), Some(w)) = (&mut self.renderer, &self.window) {
                    let size = w.inner_size();
                    r.resize(size.width, size.height);
                }
            }
            WindowEvent::RedrawRequested => {
                let now = Instant::now();
                let elapsed = self
                    .last_frame
                    .replace(now)
                    .map_or(Duration::ZERO, |last| now.duration_since(last));
                let look_speed = 90.0 * elapsed.as_secs_f32();
                let mut view_angles = self.view_angles;
                view_angles[0] += self.key_axis(KeyCode::ArrowUp, KeyCode::ArrowDown) * look_speed;
                view_angles[1] +=
                    self.key_axis(KeyCode::ArrowRight, KeyCode::ArrowLeft) * look_speed;
                let [dx, dy] = std::mem::take(&mut self.mouse_delta);
                let degrees = DEGREES_PER_COUNT * self.sensitivity;
                view_angles[1] -= dx as f32 * degrees;
                view_angles[0] =
                    (view_angles[0] - dy as f32 * degrees).clamp(-MAX_PITCH, MAX_PITCH);
                let is_walking = self
                    .bomb
                    .as_ref()
                    .map_or_else(|| self.simulation.is_walking(), |bomb| bomb.is_walking());
                let up = if is_walking {
                    self.key_axis(KeyCode::Space, KeyCode::KeyC)
                } else {
                    self.key_axis(KeyCode::KeyR, KeyCode::KeyF)
                };
                let in_game = !self.ui_active();
                let command = WalkCommand {
                    forward: if in_game {
                        self.key_axis(KeyCode::KeyW, KeyCode::KeyS)
                    } else {
                        0.0
                    },
                    right: if in_game {
                        self.key_axis(KeyCode::KeyD, KeyCode::KeyA)
                    } else {
                        0.0
                    },
                    up: if in_game { up } else { 0.0 },
                    special: in_game
                        && (self.right_mouse_down
                            || self.pressed_keys.contains(&KeyCode::ShiftLeft)),
                    view_angles: qf_math::ViewAngles::from_array(view_angles),
                };
                self.view_angles = view_angles;
                let world = BspWorld::new(&self.bsp);
                let can_shoot = self.bomb.as_ref().is_none_or(|bomb| bomb.can_shoot());
                let (frame, respawned) = if let Some(bomb) = &mut self.bomb {
                    bomb.set_alive(can_shoot);
                    bomb.apply_movement_lock();
                    match bomb.advance_frame(elapsed, command, &mut self.weapon_input) {
                        Ok((frame, respawned)) => (
                            local_sim::FrameEvents {
                                ticks: frame.ticks,
                                triggers: frame.triggers,
                                weapons: frame.weapons,
                                movement: frame.movement,
                            },
                            respawned,
                        ),
                        Err(error) => {
                            eprintln!("{error}");
                            event_loop.exit();
                            return;
                        }
                    }
                } else {
                    self.simulation.set_alive(can_shoot);
                    match self.simulation.advance(
                        &world,
                        &*self.bsp,
                        elapsed,
                        command,
                        &mut self.weapon_input,
                    ) {
                        Ok(frame) => (frame, false),
                        Err(error) => {
                            eprintln!("player simulation failed: {error}");
                            event_loop.exit();
                            return;
                        }
                    }
                };
                if let Some(bomb) = &mut self.bomb {
                    let explosions = std::mem::take(&mut bomb.explosions);
                    if let Some(audio) = &mut self.audio {
                        audio.play_explosions(&explosions);
                    }
                }
                self.collect_recorded_ticks();
                let trigger_events = frame.triggers;
                let teleported = trigger_events
                    .iter()
                    .any(|event| matches!(event, TriggerEvent::Teleport { .. }));
                let (eye, sim_angles) = if let Some(bomb) = &self.bomb {
                    bomb.view()
                } else {
                    self.simulation.view()
                };
                self.view_angles =
                    view_after_frame(self.view_angles, sim_angles, teleported || respawned);
                for event in &trigger_events {
                    println!("trigger: {event:?}");
                }
                if let Some(audio) = &mut self.audio {
                    let mover_poses = if let Some(bomb) = &self.bomb {
                        bomb.movers()
                    } else {
                        self.simulation.movers()
                    };
                    audio.update(
                        eye,
                        self.view_angles[1],
                        frame.movement,
                        &trigger_events,
                        &mover_poses,
                        elapsed.as_secs_f32(),
                    );
                }
                let pickup_changes = self.pickups.update(eye, elapsed);
                self.weapon_hud.snapshot = if let Some(bomb) = &self.bomb {
                    bomb.inventory()
                        .map(|inventory| weapon_hud::WeaponSnapshot::from_inventory(&inventory))
                } else {
                    self.simulation
                        .inventory()
                        .map(weapon_hud::WeaponSnapshot::from_inventory)
                };
                let projectiles = if let Some(bomb) = &self.bomb {
                    bomb.projectiles()
                } else {
                    self.simulation.projectiles()
                };
                if let Some(r) = &mut self.renderer {
                    for (entity, visible) in pickup_changes {
                        r.set_entity_visible(entity, visible);
                    }
                    let [width, height] = r.size();
                    let scale = self
                        .window
                        .as_ref()
                        .map_or(1.0, |w| w.scale_factor() as f32);
                    let screen = hud::Screen {
                        width,
                        height,
                        scale,
                    };
                    self.hud_ups.update(&hud::HudState {
                        velocity: if let Some(bomb) = &self.bomb {
                            bomb.velocity()
                        } else {
                            self.simulation.velocity()
                        },
                        frame_seconds: elapsed.as_secs_f32(),
                    });
                    self.hud_canvas.clear();
                    self.fx.update(elapsed.as_secs_f32(), &frame.weapons);
                    self.fx.draw(
                        &mut self.hud_canvas,
                        &projectiles,
                        eye,
                        self.view_angles,
                        self.fov,
                        [width, height],
                    );
                    self.hud_record.update(&hud::HudState {
                        velocity: qf_math::Vec3::ZERO,
                        frame_seconds: elapsed.as_secs_f32(),
                    });
                    self.hud_fps.update(&hud::HudState {
                        velocity: qf_math::Vec3::ZERO,
                        frame_seconds: elapsed.as_secs_f32(),
                    });
                    self.hud_ups.draw(&screen, &mut self.hud_canvas);
                    self.hud_fps.draw(&screen, &mut self.hud_canvas);
                    self.hud_record.draw(&screen, &mut self.hud_canvas);
                    self.weapon_hud.draw(&screen, &mut self.hud_canvas);
                    if !self.menu.is_open() {
                        self.crosshair.draw(&screen, &mut self.hud_canvas);
                    }
                    if let Some(bomb) = &self.bomb {
                        bomb.hud.draw(&screen, &mut self.hud_canvas);
                    }
                    self.menu
                        .draw(&screen, Some(self.cursor), &mut self.hud_canvas);
                    if let Some(editor) = &self.hud_editor {
                        editor.draw(&screen, &mut self.hud_canvas);
                    }
                    let movers = if let Some(bomb) = &self.bomb {
                        bomb.movers()
                    } else {
                        self.simulation.movers()
                    };
                    r.render(eye, self.view_angles, &movers, &self.hud_canvas);
                }
                if let Some(w) = &self.window {
                    w.request_redraw();
                }
            }
            _ => {}
        }
    }

    fn exiting(&mut self, _event_loop: &ActiveEventLoop) {
        self.stop_recording();
    }
}

/// The simulation only stores view angles when a 125 Hz tick runs, so adopting them on every
/// frame would discard the frame's mouse/arrow delta whenever no tick ran. Only teleporters,
/// and gametype spawns, which rewrite the look direction inside the simulation, override the
/// client-owned angles.
fn view_after_frame(client: [f32; 3], simulation: [f32; 3], rewritten: bool) -> [f32; 3] {
    if rewritten { simulation } else { client }
}

fn default_recording_path() -> PathBuf {
    let seconds = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_secs());
    PathBuf::from(format!("qf-recording-{seconds}.qfrec"))
}

struct Screenshot {
    path: PathBuf,
    eye: Option<[f32; 3]>,
    angles: Option<[f32; 3]>,
    size: (u32, u32),
}

struct Options {
    bsp: Arc<Bsp>,
    bomb: Option<bomb::BombSession>,
    mesh: WorldMesh,
    player: NoclipPlayer,
    sensitivity: f32,
    game_dirs: Vec<PathBuf>,
    map_pk3: Option<PathBuf>,
    map: MapIdentity,
    record_path: Option<PathBuf>,
    screenshot: Option<Screenshot>,
    fullscreen: bool,
    fov: f32,
}

fn parse_triple(value: Option<String>, flag: &str) -> Result<[f32; 3], String> {
    let parsed: Vec<f32> = value
        .as_deref()
        .unwrap_or_default()
        .split(',')
        .map_while(|v| v.trim().parse().ok())
        .collect();
    parsed
        .try_into()
        .map_err(|_| format!("{flag} requires three comma-separated numbers"))
}

fn load_content(game_dirs: &[PathBuf], map_pk3: Option<&Path>) -> world::Content {
    let mut shaders = ShaderLib::new();
    let vfs = game_sound::mount_content(game_dirs, map_pk3);
    let scripts = shaders.load_vfs(&vfs);
    println!(
        "content: {scripts} shaders parsed ({} script warnings)",
        shaders.warnings.len()
    );
    if std::env::var_os("QF_SHADER_WARNINGS").is_some() {
        for w in &shaders.warnings {
            eprintln!("shader: {w}");
        }
    }
    world::Content { vfs, shaders }
}

fn load_world_mesh() -> Result<Option<Options>, String> {
    let mut args = std::env::args().skip(1);
    let Some(input) = args.next() else {
        return Err("missing map input".into());
    };
    if input == "--help" || input == "-h" {
        println!("{USAGE}");
        return Ok(None);
    }

    let mut entry = String::from("maps/wbomb1.bsp");
    let mut sensitivity = DEFAULT_SENSITIVITY;
    let mut record_path = None;
    let mut game_dirs = Vec::new();
    let mut team = Team::Alpha;
    let mut freeplay = false;
    let mut screenshot: Option<Screenshot> = None;
    let mut fullscreen = false;
    let mut fov = render::DEFAULT_FOV_X;
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--fullscreen" => fullscreen = true,
            "--screenshot" => {
                screenshot = Some(Screenshot {
                    path: PathBuf::from(args.next().ok_or("--screenshot requires a path")?),
                    eye: None,
                    angles: None,
                    size: (1280, 720),
                });
            }
            "--shot-eye" | "--shot-angles" | "--shot-size" => {
                let shot = screenshot
                    .as_mut()
                    .ok_or_else(|| format!("{arg} must follow --screenshot"))?;
                match arg.as_str() {
                    "--shot-eye" => shot.eye = Some(parse_triple(args.next(), &arg)?),
                    "--shot-angles" => shot.angles = Some(parse_triple(args.next(), &arg)?),
                    _ => {
                        shot.size = args
                            .next()
                            .and_then(|v| {
                                let (w, h) = v.split_once('x')?;
                                Some((w.parse().ok()?, h.parse().ok()?))
                            })
                            .filter(|&(w, h)| w > 0 && h > 0)
                            .ok_or("--shot-size requires WIDTHxHEIGHT")?
                    }
                }
            }
            "--freeplay" => freeplay = true,
            "--team" => {
                team = match args.next().as_deref() {
                    Some("alpha") => Team::Alpha,
                    Some("beta") => Team::Beta,
                    _ => return Err("--team requires alpha or beta".into()),
                }
            }
            "--entry" => entry = args.next().ok_or("--entry requires a value")?,
            "--game-dir" => {
                game_dirs.push(PathBuf::from(
                    args.next().ok_or("--game-dir requires a value")?,
                ));
            }
            "--sensitivity" => {
                sensitivity = args
                    .next()
                    .and_then(|v| v.parse::<f32>().ok())
                    .filter(|v| v.is_finite() && *v > 0.0)
                    .ok_or("--sensitivity requires a positive number")?
            }
            "--fov" => {
                fov = args
                    .next()
                    .and_then(|v| v.parse::<f32>().ok())
                    .filter(|v| *v > 1.0 && *v < 179.0)
                    .ok_or("--fov requires horizontal degrees between 1 and 179")?
            }
            "--record" => {
                record_path = Some(PathBuf::from(
                    args.next().ok_or("--record requires a file")?,
                ))
            }
            _ => return Err(format!("unknown argument {arg}")),
        }
    }

    let path = Path::new(&input);
    let data = if input.to_lowercase().ends_with(".pk3") {
        read_pk3_entry(path, &entry)?
    } else {
        std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?
    };
    let bsp = Bsp::parse(&data).map_err(|e| e.to_string())?;
    let is_pk3 = input.to_lowercase().ends_with(".pk3");
    let (map_entry, map_name) = if is_pk3 {
        let stem = Path::new(&entry).file_stem().and_then(|s| s.to_str());
        (entry.clone(), stem.unwrap_or("map").to_string())
    } else {
        let stem = path.file_stem().and_then(|s| s.to_str()).unwrap_or("map");
        (format!("maps/{stem}.bsp"), stem.to_string())
    };
    let map = MapIdentity::of_bsp(&map_name, &map_entry, &data);
    let player = NoclipPlayer::spawn(&bsp.parsed_entities).map_err(|e| e.to_string())?;
    let mesh = bsp.model_mesh(0).map_err(|e| e.to_string())?;

    println!(
        "loaded {input}: {} vertices, {} triangles, {} faces skipped",
        mesh.positions.len(),
        mesh.indices.len() / 3,
        mesh.skipped_faces
    );
    if let Some((mins, maxs)) = mesh.bounds() {
        println!("world bounds: {mins:?} .. {maxs:?}");
    }
    let bsp = Arc::new(bsp);
    let bomb = if freeplay {
        None
    } else {
        Some(bomb::BombSession::new(bsp.clone(), team, 1).map_err(|e| e.to_string())?)
    };
    for diagnostic in &bsp.diagnostics {
        eprintln!("BSP: {diagnostic}");
    }
    Ok(Some(Options {
        bsp,
        bomb,
        mesh,
        player,
        sensitivity,
        game_dirs,
        fullscreen,
        fov,
        map_pk3: input
            .to_lowercase()
            .ends_with(".pk3")
            .then(|| path.to_path_buf()),
        map,
        record_path,
        screenshot,
    }))
}

fn take_screenshot(options: &Options, shot: &Screenshot) -> Result<(), Box<dyn std::error::Error>> {
    let content = load_content(&options.game_dirs, options.map_pk3.as_deref());
    let mut eye = options.player.position;
    eye[2] += 30.0;
    let angles = options.player.view_angles;
    headless::screenshot(
        &shot.path,
        &content,
        &options.bsp,
        &options.mesh,
        shot.eye.unwrap_or(eye.to_array()),
        shot.angles.unwrap_or(angles.to_array()),
        shot.size,
        options.fov,
    )
}

fn main() {
    let options = match load_world_mesh() {
        Ok(Some(map)) => map,
        Ok(None) => return,
        Err(e) => {
            eprintln!("error: {e}\n{USAGE}");
            std::process::exit(1);
        }
    };
    if let Some(shot) = &options.screenshot {
        if let Err(e) = take_screenshot(&options, shot) {
            eprintln!("screenshot failed: {e}");
            std::process::exit(1);
        }
        println!("wrote {}", shot.path.display());
        return;
    }

    let event_loop = match EventLoop::new() {
        Ok(l) => l,
        Err(e) => {
            eprintln!("failed to create event loop: {e}");
            std::process::exit(1);
        }
    };
    event_loop.set_control_flow(ControlFlow::Poll);
    let mut app = App::new(
        options.bsp,
        options.bomb,
        options.mesh,
        options.player,
        options.sensitivity,
        options.game_dirs,
        options.map_pk3,
        options.map,
        options.record_path,
    );
    app.fullscreen = options.fullscreen;
    app.fov = options.fov;
    if let Err(e) = event_loop.run_app(&mut app) {
        eprintln!("event loop error: {e}");
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_view_delta_survives_frames_without_ticks() {
        let stale_simulation = [0.0, 10.0, 0.0];
        let mut view = stale_simulation;
        for _ in 0..100 {
            // Each frame adds a small mouse delta; no tick ran, so the simulation is stale.
            view[1] -= 0.5;
            view = view_after_frame(view, stale_simulation, false);
        }
        assert_eq!(view[1], 10.0 - 50.0);
    }

    #[test]
    fn teleport_or_spawn_overrides_client_view() {
        assert_eq!(
            view_after_frame([0.0, 1.0, 0.0], [0.0, 90.0, 0.0], true),
            [0.0, 90.0, 0.0]
        );
    }
}
