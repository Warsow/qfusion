//! Window/input lifecycle (winit). Wires input events to renderer and audio.
//! Renders a parsed BSP world mesh. Mouse look uses raw device motion (cursor events are ignored). Escape releases the grab, click or focus re-grabs, Shift+Escape or window close exits.

mod bomb;
mod crosshair;
mod font;
mod fx;
mod fx_render;
mod game_sound;
#[cfg(feature = "profile")]
mod gpu_profile;
mod headless;
mod hud;
mod hud_editor;
mod hud_layout;
mod hud_material;
mod hud_model_pass;
#[allow(unused_imports)]
mod hud_runtime;
mod hud_world_overlays;
mod keybinds;
mod loadout;
mod local_sim;
mod menu;
mod model_render;
mod pickup_view;
mod render;
mod telemetry;
mod upload;
mod weapon_hud;
mod weapon_input;
mod world;

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

use hud::HudElement;
use qf_content::assets::AssetManager;
use qf_content::assets::paths;
use qf_content::bsp::{Bsp, WorldMesh, read_pk3_bsp};
use qf_sim::combat::Team;
use qf_sim::entities::{MapEntities, TriggerEvent};
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::ZOOM_TIME;
use qf_sim::movement::walk::WalkCommand;
use qf_sim::recording::{MapIdentity, Recorder};
use winit::application::ApplicationHandler;
use winit::event::{
    DeviceEvent, DeviceId, ElementState, MouseButton, MouseScrollDelta, WindowEvent,
};
use winit::event_loop::{ActiveEventLoop, ControlFlow, EventLoop};
use winit::keyboard::{Key, KeyCode, NamedKey, PhysicalKey};
use winit::window::{CursorGrabMode, Fullscreen, Window, WindowId};

const USAGE: &str = "usage: qf-client <map.bsp | pack.pk3> [--entry maps/example.bsp] [--sensitivity 3.0] [--game-dir <basewsw>]... [--team alpha|beta] [--freeplay] [--hud <name>] [--fullscreen] [--fov 100] [--record FILE] [--trace FILE] [--trace-frames N] [--screenshot out.png [--shot-eye x,y,z] [--shot-angles p,y,r] [--shot-size WxH]]\nPK3 map entries are auto-detected when exactly one maps/*.bsp exists; --entry overrides detection.\nF9 starts/stops a movement recording (see rust/docs/movement-and-collision.md); --record FILE starts one at launch.";

/// Legacy defaults (`source/client/cgame/cg_input.cpp`): view delta is
/// counts * sensitivity * m_yaw/m_pitch with m_yaw = m_pitch = 0.022; acceleration
/// (`m_accel`) and `m_filter` default to off and are not implemented.
const DEGREES_PER_COUNT: f32 = 0.022;
const SENSITIVITY_STEP: f32 = 0.5;
const MIN_SENSITIVITY: f32 = 0.5;
const DEFAULT_SENSITIVITY: f32 = 3.0;
const MAX_PITCH: f32 = 89.0;

enum ClientSim {
    Bomb(Box<bomb::BombSession>),
    Freeplay(Box<local_sim::LocalSim>),
}

impl ClientSim {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        match self {
            Self::Bomb(bomb) => bomb.set_asset_manager(assets),
            Self::Freeplay(sim) => sim.set_asset_manager(assets),
        }
    }

    fn asset_manager(&self) -> Arc<AssetManager> {
        match self {
            Self::Bomb(bomb) => bomb
                .asset_manager()
                .expect("client asset manager is registered during startup"),
            Self::Freeplay(sim) => sim.asset_manager(),
        }
    }

    fn static_asset_references(&self) -> Arc<[qf_content::assets::AssetReference]> {
        match self {
            Self::Bomb(bomb) => bomb
                .static_asset_references()
                .expect("static asset references are registered during startup"),
            Self::Freeplay(sim) => sim.static_asset_references(),
        }
    }

    fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        match self {
            Self::Bomb(bomb) => bomb.entity_asset_requirements(),
            Self::Freeplay(sim) => sim.entity_asset_requirements(),
        }
    }

    fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        match self {
            Self::Bomb(bomb) => bomb.dynamic_models(),
            Self::Freeplay(sim) => sim.dynamic_models(),
        }
    }

    fn enemy_views(&self) -> Vec<qf_sim::entities::EnemyView> {
        match self {
            Self::Bomb(bomb) => bomb.enemy_views(),
            Self::Freeplay(sim) => sim.enemy_views(),
        }
    }

    fn speaker_sounds(&self) -> Vec<String> {
        match self {
            Self::Bomb(bomb) => bomb.speaker_sounds(),
            Self::Freeplay(sim) => sim.speaker_sounds(),
        }
    }

    fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        match self {
            Self::Bomb(bomb) => bomb.initial_speaker_events(),
            Self::Freeplay(sim) => sim.initial_speaker_events(),
        }
    }

    fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        match self {
            Self::Bomb(bomb) => bomb.speaker_warnings(),
            Self::Freeplay(sim) => sim.speaker_warnings().to_vec(),
        }
    }

    fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        match self {
            Self::Bomb(bomb) => bomb.mover_sound_specs(),
            Self::Freeplay(sim) => sim.mover_sound_specs(),
        }
    }

    fn bomb(&self) -> Option<&bomb::BombSession> {
        match self {
            Self::Bomb(bomb) => Some(bomb),
            Self::Freeplay(_) => None,
        }
    }

    fn bomb_mut(&mut self) -> Option<&mut bomb::BombSession> {
        match self {
            Self::Bomb(bomb) => Some(bomb),
            Self::Freeplay(_) => None,
        }
    }

    fn walk(&mut self) -> Option<&qf_sim::movement::walk::WalkPlayer> {
        match self {
            Self::Bomb(bomb) => bomb.walk(),
            Self::Freeplay(sim) => sim.walk(),
        }
    }

    fn is_walking(&mut self) -> bool {
        match self {
            Self::Bomb(bomb) => bomb.is_walking(),
            Self::Freeplay(sim) => sim.is_walking(),
        }
    }

    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        match self {
            Self::Bomb(bomb) => bomb.view(),
            Self::Freeplay(sim) => sim.view(),
        }
    }

    fn velocity(&mut self) -> qf_math::Vec3 {
        match self {
            Self::Bomb(bomb) => bomb.velocity(),
            Self::Freeplay(sim) => sim.velocity(),
        }
    }

    fn zoom_time(&mut self) -> i32 {
        match self {
            Self::Bomb(bomb) => bomb.zoom_time(),
            Self::Freeplay(sim) => sim.zoom_time(),
        }
    }

    fn health_armor(&mut self) -> (i32, i32) {
        match self {
            Self::Bomb(bomb) => (bomb.hud.health as i32, bomb.hud.armor as i32),
            Self::Freeplay(sim) => sim.health_armor(),
        }
    }
    fn inventory(&mut self) -> Option<qf_sim::combat::Inventory> {
        match self {
            Self::Bomb(bomb) => bomb.inventory(),
            Self::Freeplay(sim) => sim.inventory().cloned(),
        }
    }

    fn projectiles(&mut self) -> Vec<qf_sim::combat::Projectile> {
        match self {
            Self::Bomb(bomb) => bomb.projectiles(),
            Self::Freeplay(sim) => sim.projectiles(),
        }
    }

    fn movers(&self) -> Vec<qf_sim::entities::MoverPose> {
        match self {
            Self::Bomb(bomb) => bomb.movers(),
            Self::Freeplay(sim) => sim.movers(),
        }
    }

    fn local_player(&self) -> usize {
        self.bomb()
            .map_or(local_sim::LOCAL_SLOT as usize, bomb::BombSession::player_id)
    }

    fn can_shoot(&self) -> bool {
        self.bomb().is_none_or(bomb::BombSession::can_shoot)
    }
}
fn load_hud_program(assets: &AssetManager, name: &str) -> Option<qf_content::hud::HudProgram> {
    match assets.load_hud(name) {
        Ok(program) => {
            tracing::info!(hud = %program.name, statements = program.statements.len(), "loaded Warsow HUD");
            for image in &program.precached_images {
                let _ = assets.image(image);
            }
            Some(program)
        }
        Err(error) => {
            tracing::warn!(hud = name, %error, "Warsow HUD unavailable");
            None
        }
    }
}

fn collect_minimap_sites(
    entities: &[qf_content::bsp::entities::Entity],
) -> Vec<hud_runtime::HudMiniMapIcon> {
    let mut site_index = 0;
    entities
        .iter()
        .filter_map(|entity| {
            let class = entity.get("classname")?;
            if !class.eq_ignore_ascii_case("misc_capture_area_indicator")
                && !class.eq_ignore_ascii_case("capture_area_indicator")
            {
                return None;
            }
            let fallback_letter = match site_index {
                0 => "a",
                1 => "b",
                2 => "c",
                3 => "d",
                _ => return None,
            };
            site_index += 1;
            let explicit_letter = ["indicator", "letter", "targetname", "target"]
                .iter()
                .find_map(|key| entity.get(key))
                .map(|value| value.trim().to_ascii_lowercase());
            let shader = match explicit_letter.as_deref().unwrap_or(fallback_letter) {
                "a" => "gfx/bomb/minimap_a",
                "b" => "gfx/bomb/minimap_b",
                "c" => "gfx/hud/capture_c",
                "d" => "gfx/hud/capture_d",
                _ => return None,
            };
            Some(hud_runtime::HudMiniMapIcon {
                origin: entity
                    .get("origin")
                    .and_then(qf_math::Vec3::parse)
                    .unwrap_or(qf_math::Vec3::ZERO),
                shader: shader.to_owned(),
                size: 18.0,
                color: [1.0; 4],
            })
        })
        .collect()
}
fn collect_minimap_items(
    entities: &[qf_content::bsp::entities::Entity],
    requirements: &[qf_sim::entities::EntityAssetRequirements],
) -> Vec<hud_runtime::HudMiniMapItem> {
    requirements
        .iter()
        .filter(|requirement| requirement.visible)
        .filter_map(|requirement| {
            let entity = entities.get(requirement.lump_index)?;
            let item = qf_content::items::item_by_classname(entity.get("classname")?)?;
            Some(hud_runtime::HudMiniMapItem {
                origin: requirement.origin?,
                item_tag: item.tag,
            })
        })
        .collect()
}
struct App {
    window: Option<Arc<Window>>,
    renderer: Option<render::Renderer>,
    audio: Option<game_sound::GameSound>,
    world_mesh: Option<WorldMesh>,
    bsp: Arc<Bsp>,
    simulation: ClientSim,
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
    available_huds: Vec<String>,
    regular_hud: Option<qf_content::hud::HudProgram>,
    spec_hud: Option<qf_content::hud::HudProgram>,
    hud_env: hud_runtime::HudEnv,
    start_instant: Instant,
    last_selected_weapon: Option<qf_sim::combat::WeaponId>,
    minimap_sites: Vec<hud_runtime::HudMiniMapIcon>,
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
    trace_frames: Option<u64>,
    traced_frames: u64,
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
        trace_frames: Option<u64>,
        hud_override: Option<String>,
    ) -> Self {
        let assets = Arc::new(load_content(&game_dirs, map_pk3.as_deref()));
        let mut simulation = match bomb {
            Some(bomb) => ClientSim::Bomb(Box::new(bomb)),
            None => {
                let entities = MapEntities::spawn(&bsp.parsed_entities, &*bsp);
                for warning in entities.warnings() {
                    tracing::warn!(
                        entity = warning.entity,
                        classname = %warning.classname,
                        reason = %warning.reason,
                        "entity spawn warning"
                    );
                }
                tracing::info!(
                    triggers = entities.trigger_count(),
                    unsupported_classnames = entities.unsupported_classnames().len(),
                    "map entities initialized"
                );
                ClientSim::Freeplay(Box::new(local_sim::LocalSim::new(&player, entities)))
            }
        };
        simulation.set_asset_manager(assets);
        let mut layout = match hud_layout::layout_path() {
            Some(path) => {
                let (layout, error) = hud_layout::HudLayout::load(&path);
                if let Some(error) = error {
                    tracing::warn!(path = %path.display(), %error, "HUD layout ignored");
                }
                layout
            }
            None => hud_layout::HudLayout::default(),
        };
        if let Some(name) = hud_override {
            layout.hud = name.trim().to_owned();
            if layout.hud.is_empty() {
                layout.hud = "adem".to_owned();
            }
        }
        let hud_assets = simulation.asset_manager();
        let available_huds = hud_assets.list_huds();
        let regular_hud = load_hud_program(&hud_assets, &layout.hud)
            .or_else(|| load_hud_program(&hud_assets, "adem"))
            .or_else(|| load_hud_program(&hud_assets, "default"));
        let spec_hud = load_hud_program(&hud_assets, &layout.spec_hud);
        let minimap_sites = collect_minimap_sites(&bsp.parsed_entities);
        let mut hud_env = hud_runtime::HudEnv::new(1.0, 1.0);
        hud_env.toggles = layout.to_hud_toggles();
        hud_env.map_name = map.name.clone();
        hud_env.minimap_icons = minimap_sites.clone();
        hud_env.has_minimap_texture = hud_assets.has_image(&format!("minimaps/{}", map.name));
        let keybinds = match keybinds::keybinds_path() {
            Some(path) => {
                let (binds, warnings) = keybinds::Keybinds::load(&path);
                for warning in warnings {
                    tracing::warn!(%warning, "keybind ignored");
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
            world_mesh: Some(world_mesh),
            bsp,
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
            available_huds,
            regular_hud,
            spec_hud,
            hud_env,
            start_instant: Instant::now(),
            last_selected_weapon: None,
            minimap_sites,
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
            trace_frames,
            traced_frames: 0,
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
        let Some(initial) = self.simulation.walk().map(|walk| walk.state) else {
            self.hud_record.show_message("REC NEED WALK");
            tracing::warn!("recording needs walk mode");
            return;
        };
        let generator = concat!("qf-client ", env!("CARGO_PKG_VERSION"));
        self.recorder = Some(Recorder::start(
            self.map.clone(),
            generator,
            125,
            true,
            &initial,
        ));
        self.record_path = Some(path.unwrap_or_else(default_recording_path));
        if let ClientSim::Freeplay(sim) = &mut self.simulation {
            sim.set_tick_logging(true);
        }
        self.hud_record.set_recording(0);
        tracing::info!(path = %self.record_path.as_ref().expect("record path").display(), "recording started");
    }

    fn collect_recorded_ticks(&mut self) {
        let Some(recorder) = &mut self.recorder else {
            return;
        };
        if let ClientSim::Freeplay(sim) = &mut self.simulation {
            for entry in sim.take_tick_log() {
                recorder.push(&entry);
            }
        }
        let ticks = recorder.tick_count();
        if self.simulation.is_walking() {
            self.hud_record.set_recording(ticks);
        } else {
            self.stop_recording();
        }
    }

    fn stop_recording(&mut self) {
        if let ClientSim::Freeplay(sim) = &mut self.simulation {
            sim.set_tick_logging(false);
        }
        let (Some(recorder), Some(path)) = (self.recorder.take(), self.record_path.take()) else {
            return;
        };
        let recording = recorder.finish();
        match std::fs::write(&path, recording.to_text()) {
            Ok(()) => {
                tracing::info!(ticks = recording.ticks.len(), path = %path.display(), "recording saved");
                self.hud_record.show_message("REC SAVED");
            }
            Err(e) => {
                tracing::error!(path = %path.display(), %e, "failed to save recording");
                self.hud_record.show_message("REC FAILED");
            }
        }
    }

    fn start_audio(&mut self) {
        let speaker_sounds = self.simulation.speaker_sounds();
        let initial_speaker_events = self.simulation.initial_speaker_events();
        let speaker_warnings = self.simulation.speaker_warnings();
        match game_sound::GameSound::from_ecs(
            self.simulation.asset_manager(),
            self.simulation.static_asset_references(),
            &speaker_sounds,
            &initial_speaker_events,
            &speaker_warnings,
            self.simulation.mover_sound_specs(),
        ) {
            Ok(a) => self.audio = Some(a),
            Err(error) => tracing::warn!(
                %error,
                "audio unavailable (press B to retry)"
            ),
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

    fn reload_huds(&mut self) {
        let assets = self.simulation.asset_manager();
        self.regular_hud = load_hud_program(&assets, &self.layout.hud)
            .or_else(|| load_hud_program(&assets, "adem"))
            .or_else(|| load_hud_program(&assets, "default"));
        self.spec_hud = load_hud_program(&assets, &self.layout.spec_hud);
        self.hud_env.toggles = self.layout.to_hud_toggles();
    }

    fn save_hud_layout(&self) {
        if let Some(path) = hud_layout::layout_path()
            && let Err(error) = self.layout.save(&path)
        {
            tracing::error!(path = %path.display(), %error, "HUD settings not saved");
        }
    }

    fn open_hud_settings(&mut self) {
        self.menu = menu::Menu::hud_settings(&self.layout, &self.available_huds);
        self.menu.open();
        self.set_mouse_grab(false);
    }

    fn refresh_hud_settings(&mut self, selected: usize) {
        self.apply_layout(&self.layout.clone());
        self.menu = menu::Menu::hud_settings(&self.layout, &self.available_huds);
        self.menu.set_selected(selected);
        self.menu.open();
        self.hud_env.toggles = self.layout.to_hud_toggles();
        self.save_hud_layout();
    }

    fn cycle_hud_preset(&mut self) {
        let mut names = self.available_huds.clone();
        names.sort_by_key(|name| {
            ["adem", "classic", "default", "default_touch", "spec"]
                .iter()
                .position(|preferred| preferred.eq_ignore_ascii_case(name))
                .unwrap_or(usize::MAX)
        });
        if names.is_empty() {
            return;
        }
        let index = names
            .iter()
            .position(|name| name.eq_ignore_ascii_case(&self.layout.hud));
        self.layout.hud = names[(index.map_or(0, |i| i + 1)) % names.len()].clone();
        self.reload_huds();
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
                    tracing::error!(path = %path.display(), %error, "HUD layout not saved");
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
            menu::UiAction::OpenHudSettings => self.open_hud_settings(),
            menu::UiAction::BackToPause => self.open_menu(),
            menu::UiAction::CycleHudPreset => {
                let selected = self.menu.selected();
                self.cycle_hud_preset();
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::CycleSpeedMode => {
                let selected = self.menu.selected();
                self.layout.show_speed = (self.layout.show_speed + 1) % 4;
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::ToggleHudFps => {
                let selected = self.menu.selected();
                self.layout.show_fps = !self.layout.show_fps;
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::ToggleHudMinimap => {
                let selected = self.menu.selected();
                self.layout.show_minimap = if self.layout.show_minimap == 0 { 1 } else { 0 };
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::ToggleHudKeys => {
                let selected = self.menu.selected();
                self.layout.show_pressed_keys = !self.layout.show_pressed_keys;
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::ToggleHudStrafe => {
                let selected = self.menu.selected();
                self.layout.show_strafe = !self.layout.show_strafe;
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::ToggleHudTimers => {
                let selected = self.menu.selected();
                self.layout.show_item_timers = !self.layout.show_item_timers;
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::CycleCrosshairStyle => {
                let selected = self.menu.selected();
                self.layout.crosshair.style = self.layout.crosshair.style.next();
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::CycleCrosshairColor => {
                let selected = self.menu.selected();
                let palette = [
                    [0.3, 1.0, 0.3, 1.0],
                    [1.0; 4],
                    [0.2, 1.0, 1.0, 1.0],
                    [1.0, 1.0, 0.2, 1.0],
                    [1.0, 0.2, 0.2, 1.0],
                    [1.0, 0.2, 1.0, 1.0],
                ];
                let current = self
                    .layout
                    .get(hud_layout::CROSSHAIR)
                    .color
                    .unwrap_or(crate::crosshair::DEFAULT_COLOR);
                let index = palette
                    .iter()
                    .position(|color| *color == current)
                    .map_or(0, |i| i + 1);
                let mut element = self.layout.get(hud_layout::CROSSHAIR);
                element.color = Some(palette[index % palette.len()]);
                self.layout.set(hud_layout::CROSSHAIR, element);
                self.refresh_hud_settings(selected);
            }
            menu::UiAction::OpenMenu(id) => {
                if let Some(bomb) = self.simulation.bomb() {
                    self.menu = bomb.loadout.menu(id);
                    self.menu.open();
                }
            }
            menu::UiAction::SetPrimary(pair) => {
                if let Some(bomb) = self.simulation.bomb_mut() {
                    bomb.set_primary(pair);
                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                    self.menu.open();
                }
            }
            menu::UiAction::SetSecondary(weapon) => {
                if let Some(bomb) = self.simulation.bomb_mut() {
                    bomb.set_secondary(weapon);
                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                    self.menu.open();
                }
            }
            menu::UiAction::SetTeam(choice) => {
                if let Some(bomb) = self.simulation.bomb_mut() {
                    bomb.set_team(choice);
                }
                self.menu.close();
                self.set_mouse_grab(true);
            }
            menu::UiAction::Command { name, args } => {
                if let Some(bomb) = self.simulation.bomb_mut() {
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
            .with_title("qfusion - WASD move, Space jump, C crouch, Right mouse dash, Shift zoom, V walk/noclip, R/F noclip up/down, arrows look, B test sound, +/- sensitivity, F11/Alt+Enter fullscreen, Esc release mouse, Shift+Esc quit")
            .with_fullscreen(self.fullscreen.then_some(Fullscreen::Borderless(None)));
        let window = match event_loop.create_window(attrs) {
            Ok(w) => Arc::new(w),
            Err(e) => {
                tracing::error!(error = %e, "failed to create window");
                event_loop.exit();
                return;
            }
        };
        let Some(world_mesh) = self.world_mesh.take() else {
            tracing::error!("failed to initialize renderer: parsed BSP mesh is unavailable");
            event_loop.exit();
            return;
        };
        let mut submodels: Vec<(usize, WorldMesh)> = Vec::new();
        let mover_poses = if let Some(bomb) = self.simulation.bomb() {
            bomb.movers()
        } else {
            self.simulation.movers()
        };
        for pose in mover_poses {
            if submodels.iter().all(|(m, _)| *m != pose.model) {
                match self.bsp.model_mesh(pose.model) {
                    Ok(mesh) => submodels.push((pose.model, mesh)),
                    Err(error) => tracing::warn!(
                        model = pose.model,
                        %error,
                        "mover model failed to load"
                    ),
                }
            }
        }
        let assets = self.simulation.asset_manager();
        let entity_assets = self.simulation.entity_asset_requirements();
        let static_assets = self.simulation.static_asset_references();
        match render::Renderer::new(
            self.fov,
            window.clone(),
            &assets,
            &self.bsp,
            &world_mesh,
            submodels,
            &entity_assets,
            &static_assets,
        ) {
            Ok(r) => self.renderer = Some(r),
            Err(e) => {
                tracing::error!(error = %e, "failed to initialize renderer");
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
                                if let Some(bomb) = self.simulation.bomb_mut() {
                                    bomb.command("drop", "");
                                }
                            }
                            Some(keybinds::Action::Suicide) => {
                                if let Some(bomb) = self.simulation.bomb_mut() {
                                    bomb.command("suicide", "");
                                }
                            }
                            Some(keybinds::Action::LoadoutMenu) => {
                                if let Some(bomb) = self.simulation.bomb() {
                                    self.menu = bomb.loadout.menu(loadout::MenuId::Loadout);
                                    self.menu.open();
                                    self.set_mouse_grab(false);
                                }
                            }
                            Some(keybinds::Action::TeamMenu) => {
                                if let Some(bomb) = self.simulation.bomb() {
                                    self.menu = menu::Menu::team(bomb.team_choice());
                                    self.menu.open();
                                    self.set_mouse_grab(false);
                                }
                            }
                            Some(keybinds::Action::HudEditor) => self.open_hud_settings(),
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
                profiling::scope!("client::redraw");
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
                let zoom_time = self.simulation.zoom_time();
                let sensitivity_scale = if zoom_time > 0 {
                    render::zoomed_fov(self.fov, ZOOM_TIME) / self.fov
                } else {
                    1.0
                };
                let degrees = DEGREES_PER_COUNT * self.sensitivity * sensitivity_scale;
                view_angles[1] -= dx as f32 * degrees;
                view_angles[0] =
                    (view_angles[0] - dy as f32 * degrees).clamp(-MAX_PITCH, MAX_PITCH);
                let is_walking = self.simulation.is_walking();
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
                    special: in_game && self.right_mouse_down,
                    zoom: in_game
                        && (self.pressed_keys.contains(&KeyCode::ShiftLeft)
                            || self.pressed_keys.contains(&KeyCode::ShiftRight)),
                    view_angles: qf_math::ViewAngles::from_array(view_angles),
                };
                self.view_angles = view_angles;
                let can_shoot = self.simulation.can_shoot();
                let (mut frame, respawned) = {
                    let world = BspWorld::new(&self.bsp);
                    profiling::scope!("client::sim_catchup");
                    match &mut self.simulation {
                        ClientSim::Bomb(bomb) => {
                            bomb.set_alive(can_shoot);
                            bomb.apply_movement_lock();
                            match bomb.advance_frame(elapsed, command, &mut self.weapon_input) {
                                Ok((frame, respawned)) => (
                                    local_sim::FrameEvents {
                                        ticks: frame.ticks,
                                        triggers: frame.triggers,
                                        weapons: frame.weapons,
                                        movement: frame.movement,
                                        visibility: frame.visibility,
                                        pickup_events: frame.pickup_events,
                                        pickup_sounds: frame.pickup_sounds,
                                        sounds: frame.sounds,
                                    },
                                    respawned,
                                ),
                                Err(error) => {
                                    tracing::error!(%error, "Bomb simulation failed");
                                    event_loop.exit();
                                    return;
                                }
                            }
                        }
                        ClientSim::Freeplay(sim) => {
                            sim.set_alive(can_shoot);
                            match sim.advance(
                                &world,
                                &*self.bsp,
                                elapsed,
                                command,
                                &mut self.weapon_input,
                            ) {
                                Ok(frame) => (frame, false),
                                Err(error) => {
                                    tracing::error!(%error, "player simulation failed");
                                    event_loop.exit();
                                    return;
                                }
                            }
                        }
                    }
                };
                if let Some(bomb) = self.simulation.bomb_mut() {
                    let explosions = std::mem::take(&mut bomb.explosions);
                    self.fx.add_explosions(&explosions);
                    if let Some(audio) = &mut self.audio {
                        profiling::scope!("client::audio_explosions");
                        audio.play_explosions(&explosions);
                    }
                }
                self.collect_recorded_ticks();
                let trigger_events = std::mem::take(&mut frame.triggers);
                let teleported = trigger_events
                    .iter()
                    .any(|event| matches!(event, TriggerEvent::Teleport { .. }));
                let (eye, sim_angles) = self.simulation.view();
                self.view_angles =
                    view_after_frame(self.view_angles, sim_angles, teleported || respawned);
                for event in &trigger_events {
                    tracing::debug!(?event, "trigger event");
                }
                let inventory = self.simulation.inventory();
                self.weapon_hud.snapshot = inventory
                    .as_ref()
                    .map(weapon_hud::WeaponSnapshot::from_inventory);
                let projectiles = self.simulation.projectiles();
                let movers = self.simulation.movers();
                let now_secs = self.start_instant.elapsed().as_secs_f32();
                let dt = elapsed.as_secs_f32();
                self.hud_env.toggles = self.layout.to_hud_toggles();
                self.hud_env.update_frame(now_secs, dt);
                self.hud_env.tracker.keys = hud_runtime::HudKeyState {
                    forward: self.pressed_keys.contains(&KeyCode::KeyW),
                    backward: self.pressed_keys.contains(&KeyCode::KeyS),
                    left: self.pressed_keys.contains(&KeyCode::KeyA),
                    right: self.pressed_keys.contains(&KeyCode::KeyD),
                    fire: self.weapon_input.is_firing(),
                    jump: self.pressed_keys.contains(&KeyCode::Space),
                    crouch: self.pressed_keys.contains(&KeyCode::KeyC),
                    special: self.right_mouse_down,
                };
                for event in &frame.pickup_events {
                    match event {
                        qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, item, .. } => {
                            if let Some(hud_item) =
                                qf_content::items::item_by_classname(item.def().classname)
                            {
                                self.hud_env.tracker.record_pickup(hud_item.tag, now_secs);
                                self.hud_env
                                    .tracker
                                    .item_timers
                                    .push(hud_runtime::ItemTimer {
                                        item_tag: hud_item.tag,
                                        remaining_secs: item.def().respawn_ms as f32 / 1000.0,
                                        location_id: *pickup as i32,
                                        team: 0,
                                    });
                            }
                        }
                        qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => {
                            self.hud_env
                                .tracker
                                .item_timers
                                .retain(|timer| timer.location_id != *pickup as i32);
                        }
                    }
                }
                self.hud_env.velocity = self.simulation.velocity();
                self.hud_env
                    .tracker
                    .update_strafe(self.hud_env.velocity, self.view_angles, dt);
                self.hud_env.eye = qf_math::Vec3::from_array(eye);
                self.hud_env.view_angles = self.view_angles;
                self.hud_env.fps = self.hud_fps.shown() as f32;
                self.hud_env.scoreboard = self.pressed_keys.contains(&KeyCode::Tab);
                self.hud_env.hide_crosshair = self.ui_active();
                self.hud_env.mouse = self.cursor;
                self.hud_env.minimap_items = collect_minimap_items(
                    &self.bsp.parsed_entities,
                    &self.simulation.entity_asset_requirements(),
                );
                self.hud_env.minimap_icons = self.minimap_sites.clone();
                if let Some(bomb) = self.simulation.bomb() {
                    self.hud_env.players = bomb.hud_players();
                    self.hud_env.teammate_markers =
                        bomb.teammate_markers(&BspWorld::new(&self.bsp), self.hud_env.eye);
                    let (alpha_alive, beta_alive) = bomb.team_alive_counts();
                    self.hud_env.apply_bomb_state(&hud_runtime::BombState {
                        match_state: bomb.hud.match_state.clone(),
                        team: Some(match bomb.team_choice() {
                            menu::TeamChoice::Alpha => Team::Alpha,
                            menu::TeamChoice::Beta => Team::Beta,
                            menu::TeamChoice::Spectator => Team::Alpha,
                        }),
                        score_alpha: bomb.hud.score[0] as i32,
                        score_beta: bomb.hud.score[1] as i32,
                        clock_ms: bomb.hud.clock_ms,
                        alpha_alive,
                        beta_alive,
                        is_attacker: bomb.hud.attacker,
                        alive: bomb.hud.alive,
                        carrying: bomb.hud.carrying,
                        bomb: bomb.hud.bomb.clone(),
                        progress: bomb.hud.progress,
                    });
                    self.hud_env.set_vitals(
                        bomb.hud.alive && !bomb.is_spectating(),
                        bomb.hud.health as i32,
                        bomb.hud.armor as i32,
                    );
                    if let Some(origin) = bomb.hud.bomb_origin {
                        self.hud_env
                            .minimap_icons
                            .push(hud_runtime::HudMiniMapIcon {
                                origin,
                                shader: if bomb.hud.bomb == "carried" {
                                    "gfx/hud/icons/vsay/gotoquad"
                                } else {
                                    "gfx/hud/icons/drop/bomb"
                                }
                                .to_owned(),
                                size: 18.0,
                                color: [1.0; 4],
                            });
                    }
                } else {
                    let (health, armor) = self.simulation.health_armor();
                    self.hud_env.set_vitals(health > 0, health, armor);
                    self.hud_env.players = vec![hud_runtime::HudPlayer {
                        id: 1,
                        name: "PLAYER 1".into(),
                        team: qf_content::hud::constants::TEAM_ALPHA,
                        origin: qf_math::Vec3::from_array(eye),
                        alive: true,
                        is_self: true,
                    }];
                    self.hud_env.teammate_markers.clear();
                }
                if let Some(model) = self.bsp.models.first() {
                    self.hud_env.world_mins = qf_math::Vec3::from_array(model.mins);
                    self.hud_env.world_maxs = qf_math::Vec3::from_array(model.maxs);
                }
                self.hud_env.teammate_mvp = render::view_projection(
                    eye,
                    self.view_angles,
                    self.renderer.as_ref().map_or(1.0, |r| {
                        let [w, h] = r.size();
                        w / h
                    }),
                    self.fov,
                );
                if let Some(snapshot) = self.weapon_hud.snapshot.clone() {
                    if snapshot.selected != self.last_selected_weapon && snapshot.selected.is_some()
                    {
                        self.hud_env.tracker.trigger_weapon_cross();
                        self.last_selected_weapon = snapshot.selected;
                    }
                    self.hud_env.set_weapon_snapshot(snapshot);
                }
                self.hud_env.crosshair = hud_runtime::HudCrosshair {
                    shape: self.layout.crosshair,
                    color: self
                        .layout
                        .get(hud_layout::CROSSHAIR)
                        .color
                        .unwrap_or(crate::crosshair::DEFAULT_COLOR),
                };
                self.hud_env.help_text.clear();
                if let Some(bomb) = self.simulation.bomb_mut() {
                    for (attacker, victim, weapon) in std::mem::take(&mut bomb.hud_kills) {
                        let players = bomb.hud_players();
                        let attacker_player =
                            attacker.and_then(|id| players.iter().find(|p| p.id == id as i32 + 1));
                        let victim_player = players.iter().find(|p| p.id == victim as i32 + 1);
                        self.hud_env.tracker.record_kill(
                            attacker_player.map(|p| p.name.clone()),
                            attacker_player.map_or(0, |p| p.team),
                            victim_player.map_or_else(
                                || format!("PLAYER {}", victim + 1),
                                |p| p.name.clone(),
                            ),
                            victim_player.map_or(0, |p| p.team),
                            hud_runtime::weapon_id_to_tag(weapon),
                            now_secs,
                        );
                    }
                    for text in std::mem::take(&mut bomb.hud_announcements) {
                        self.hud_env.help_text = text.clone();
                        self.hud_env.tracker.record_award(text, now_secs);
                    }
                }
                if let Some(audio) = &mut self.audio {
                    profiling::scope!("client::audio_update");
                    audio.update(game_sound::FrameAudio {
                        eye,
                        yaw: self.view_angles[1],
                        local_player: self.simulation.local_player(),
                        inventory: inventory.as_ref(),
                        fire_held: can_shoot && self.weapon_input.is_firing(),
                        movement: &frame.movement,
                        triggers: &trigger_events,
                        weapons: &frame.weapons,
                        projectiles: &projectiles,
                        pickups: &frame.pickup_sounds,
                        movers: &movers,
                        dt: elapsed.as_secs_f32(),
                    });
                    audio.handle_sim_sounds(&frame.sounds);
                }
                self.fx
                    .update(elapsed.as_secs_f32(), &frame.weapons, &projectiles);
                let mut dynamic_props = Vec::new();
                for dynamic in self.simulation.dynamic_models() {
                    let light =
                        model_render::sample_prop_light(&self.bsp.lightgrid, dynamic.origin);
                    for model in dynamic.models {
                        dynamic_props.push(model_render::DynamicProp {
                            stable_id: dynamic.id,
                            model: model.model,
                            skin: None,
                            attach_to_tag: model.attach_to_tag,
                            origin: dynamic.origin,
                            yaw_degrees: dynamic.yaw_degrees,
                            animated: model.animated,
                            visible: true,
                            light,
                        });
                    }
                }
                for enemy in self.simulation.enemy_views() {
                    let light = model_render::sample_prop_light(&self.bsp.lightgrid, enemy.origin);
                    dynamic_props.push(model_render::DynamicProp::enemy(
                        enemy.id,
                        enemy.model.model,
                        enemy.skin,
                        enemy.origin,
                        enemy.yaw_degrees,
                        enemy.visible,
                        light,
                    ));
                }
                if let Some(r) = &mut self.renderer {
                    r.set_entities_visible(&frame.visibility);
                    r.set_dynamic_props(&self.simulation.asset_manager(), &dynamic_props);
                    {
                        profiling::scope!("client::hud_build");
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
                            velocity: self.simulation.velocity(),
                            frame_seconds: elapsed.as_secs_f32(),
                        });
                        self.hud_canvas.clear();
                        self.hud_record.update(&hud::HudState {
                            velocity: qf_math::Vec3::ZERO,
                            frame_seconds: elapsed.as_secs_f32(),
                        });
                        self.hud_fps.update(&hud::HudState {
                            velocity: qf_math::Vec3::ZERO,
                            frame_seconds: elapsed.as_secs_f32(),
                        });
                        self.hud_env.vid_width = screen.width;
                        self.hud_env.vid_height = screen.height;
                        let spectating = self
                            .simulation
                            .bomb()
                            .is_some_and(bomb::BombSession::is_spectating);
                        let program = if spectating && self.spec_hud.is_some() {
                            self.spec_hud.as_ref()
                        } else {
                            self.regular_hud.as_ref()
                        };
                        if let Some(program) = program {
                            hud_runtime::HudExecutor::execute_program(
                                program,
                                &self.hud_env,
                                &mut self.hud_canvas,
                            );
                            self.hud_record.draw(&screen, &mut self.hud_canvas);
                        } else {
                            self.hud_ups.draw(&screen, &mut self.hud_canvas);
                            self.hud_fps.draw(&screen, &mut self.hud_canvas);
                            self.hud_record.draw(&screen, &mut self.hud_canvas);
                            self.weapon_hud.draw(&screen, &mut self.hud_canvas);
                            if !(self.menu.is_open() || self.hud_editor.is_some()) {
                                self.crosshair.draw(&screen, &mut self.hud_canvas);
                            }
                            if let Some(bomb) = self.simulation.bomb() {
                                bomb.hud.draw(&screen, &mut self.hud_canvas);
                            }
                        }
                        self.menu
                            .draw(&screen, Some(self.cursor), &mut self.hud_canvas);
                        if let Some(editor) = &self.hud_editor {
                            editor.draw(&screen, &mut self.hud_canvas);
                        }
                    }
                    r.render(
                        eye,
                        self.view_angles,
                        self.simulation.zoom_time(),
                        &movers,
                        &projectiles,
                        &self.fx,
                        &self.hud_canvas,
                    );
                }
                if let Some(w) = &self.window {
                    w.request_redraw();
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
    team: Team,
    freeplay: bool,
    mesh: WorldMesh,
    player: NoclipPlayer,
    sensitivity: f32,
    game_dirs: Vec<PathBuf>,
    map_pk3: Option<PathBuf>,
    map: MapIdentity,
    record_path: Option<PathBuf>,
    screenshot: Option<Screenshot>,
    hud_override: Option<String>,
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

fn load_content(game_dirs: &[PathBuf], map_pk3: Option<&Path>) -> AssetManager {
    let mut assets = game_sound::mount_content(game_dirs, map_pk3);
    let scripts = assets.load_shaders();
    tracing::info!(
        scripts,
        warnings = assets.shader_warnings().len(),
        "shader scripts loaded"
    );
    if std::env::var_os("QF_SHADER_WARNINGS").is_some() {
        for warning in assets.shader_warnings() {
            tracing::warn!(%warning, "shader script warning");
        }
    }
    assets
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

    let mut entry = None;
    let mut sensitivity = DEFAULT_SENSITIVITY;
    let mut record_path = None;
    let mut game_dirs = Vec::new();
    let mut team = Team::Alpha;
    let mut freeplay = false;
    let mut screenshot: Option<Screenshot> = None;
    let mut hud_override = None;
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
            "--hud" => hud_override = Some(args.next().ok_or("--hud requires a name")?),
            "--team" => {
                team = match args.next().as_deref() {
                    Some("alpha") => Team::Alpha,
                    Some("beta") => Team::Beta,
                    _ => return Err("--team requires alpha or beta".into()),
                }
            }
            "--entry" => {
                entry = Some(args.next().ok_or("--entry requires a value")?);
            }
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
            "--trace" => {
                let _ = args.next().ok_or("--trace requires a file")?;
            }
            "--trace-frames" => {
                let value = args
                    .next()
                    .ok_or("--trace-frames requires a positive frame count")?;
                telemetry::parse_frame_limit(&value)?;
            }
            _ => return Err(format!("unknown argument {arg}")),
        }
    }

    let path = Path::new(&input);
    let is_pk3 = input.to_lowercase().ends_with(".pk3");
    let (map_entry, data) = if is_pk3 {
        read_pk3_bsp(path, entry.as_deref())?
    } else {
        let stem = path.file_stem().and_then(|s| s.to_str()).unwrap_or("map");
        (
            paths::map_bsp(stem),
            std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?,
        )
    };
    let bsp = Bsp::parse(&data).map_err(|e| e.to_string())?;
    let map_name = Path::new(&map_entry)
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("map")
        .to_string();
    let map = MapIdentity::of_bsp(&map_name, &map_entry, &data);
    let player = NoclipPlayer::spawn(&bsp.parsed_entities).map_err(|e| e.to_string())?;
    let mesh = bsp.model_mesh(0).map_err(|e| e.to_string())?;

    tracing::info!(
        input = %input,
        vertices = mesh.positions.len(),
        triangles = mesh.indices.len() / 3,
        skipped_faces = mesh.skipped_faces,
        "map loaded"
    );
    if let Some((mins, maxs)) = mesh.bounds() {
        tracing::info!(?mins, ?maxs, "world bounds");
    }
    let bsp = Arc::new(bsp);
    for diagnostic in &bsp.diagnostics {
        tracing::warn!(%diagnostic, "BSP diagnostic");
    }
    Ok(Some(Options {
        bsp,
        team,
        freeplay,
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
        hud_override,
    }))
}

fn take_screenshot(options: &Options, shot: &Screenshot) -> Result<(), Box<dyn std::error::Error>> {
    let content = std::sync::Arc::new(load_content(&options.game_dirs, options.map_pk3.as_deref()));
    let mut eye = options.player.position;
    eye[2] += 30.0;
    let angles = options.player.view_angles;
    if options.hud_override.is_none() {
        return headless::screenshot(
            &shot.path,
            &content,
            &options.bsp,
            &options.mesh,
            shot.eye.unwrap_or(eye.to_array()),
            shot.angles.unwrap_or(angles.to_array()),
            shot.size,
            options.fov,
            options.freeplay,
        );
    }

    let (mut layout, _) = hud_layout::layout_path().map_or_else(
        || (hud_layout::HudLayout::default(), None),
        |path| hud_layout::HudLayout::load(&path),
    );
    if let Some(name) = &options.hud_override {
        layout.hud = name.trim().to_owned();
    }
    let program = load_hud_program(&content, &layout.hud)
        .or_else(|| load_hud_program(&content, "adem"))
        .or_else(|| load_hud_program(&content, "default"))
        .ok_or("no Warsow HUD script is available")?;
    let mut view_eye = shot.eye.unwrap_or(eye.to_array());
    let mut view_angles = shot.angles.unwrap_or(angles.to_array());
    let mut env = hud_runtime::HudEnv::new(shot.size.0 as f32, shot.size.1 as f32);
    env.toggles = layout.to_hud_toggles();
    env.time_secs = 0.0;
    env.fps = 60.0;
    env.eye = qf_math::Vec3::from_array(view_eye);
    env.view_angles = view_angles;
    env.map_name = options.map.name.clone();
    env.has_minimap_texture = content.has_image(&format!("minimaps/{}", options.map.name));
    env.minimap_icons = collect_minimap_sites(&options.bsp.parsed_entities);
    env.teammate_mvp = render::view_projection(
        view_eye,
        view_angles,
        shot.size.0 as f32 / shot.size.1 as f32,
        options.fov,
    );
    if let Some(model) = options.bsp.models.first() {
        env.world_mins = qf_math::Vec3::from_array(model.mins);
        env.world_maxs = qf_math::Vec3::from_array(model.maxs);
    }
    let mut simulation = if options.freeplay {
        let entities = MapEntities::spawn_for_gametype(
            &options.bsp.parsed_entities,
            &*options.bsp,
            &qf_sim::entities::Gametype::free_for_all(),
        );
        let mut sim = local_sim::LocalSim::new(&options.player, entities);
        sim.set_asset_manager(content.clone());
        ClientSim::Freeplay(Box::new(sim))
    } else {
        let mut bomb = bomb::BombSession::new(options.bsp.clone(), options.team, 1)?;
        bomb.set_asset_manager(content.clone());
        bomb.advance_frame(
            Duration::from_millis(5016),
            WalkCommand::default(),
            &mut weapon_input::WeaponInput::default(),
        )?;
        if shot.eye.is_none() && shot.angles.is_none() {
            (view_eye, view_angles) = bomb.view();
        }
        ClientSim::Bomb(Box::new(bomb))
    };
    env.eye = qf_math::Vec3::from_array(view_eye);
    env.view_angles = view_angles;
    env.teammate_mvp = render::view_projection(
        view_eye,
        view_angles,
        shot.size.0 as f32 / shot.size.1 as f32,
        options.fov,
    );
    let entity_assets = simulation.entity_asset_requirements();
    env.minimap_items = collect_minimap_items(&options.bsp.parsed_entities, &entity_assets);
    let inventory = simulation.inventory();
    let world = headless::ScreenshotWorld {
        mover_poses: simulation.movers(),
        entity_assets,
        static_assets: simulation.static_asset_references(),
    };
    if let Some(bomb) = simulation.bomb() {
        let (alpha, beta) = bomb.team_alive_counts();
        env.players = bomb.hud_players();
        env.apply_bomb_state(&hud_runtime::BombState {
            match_state: bomb.hud.match_state.clone(),
            team: Some(options.team),
            score_alpha: bomb.hud.score[0] as i32,
            score_beta: bomb.hud.score[1] as i32,
            clock_ms: bomb.hud.clock_ms,
            alpha_alive: alpha,
            beta_alive: beta,
            is_attacker: bomb.hud.attacker,
            alive: bomb.hud.alive,
            carrying: bomb.hud.carrying,
            bomb: bomb.hud.bomb.clone(),
            progress: bomb.hud.progress,
        });
        env.set_vitals(
            bomb.hud.alive && !bomb.is_spectating(),
            bomb.hud.health as i32,
            bomb.hud.armor as i32,
        );
    } else {
        let (health, armor) = simulation.health_armor();
        env.set_vitals(health > 0, health, armor);
    }
    if let Some(inventory) = inventory {
        env.set_weapon_snapshot(weapon_hud::WeaponSnapshot::from_inventory(&inventory));
    }
    env.crosshair = hud_runtime::HudCrosshair {
        shape: layout.crosshair,
        color: layout
            .get(hud_layout::CROSSHAIR)
            .color
            .unwrap_or(crate::crosshair::DEFAULT_COLOR),
    };
    headless::screenshot_with_hud(
        &shot.path,
        content,
        &options.bsp,
        &options.mesh,
        view_eye,
        view_angles,
        shot.size,
        options.fov,
        world,
        program,
        env,
    )
}

fn main() {
    let trace_options = match telemetry::TraceOptions::from_args() {
        Ok(options) => options,
        Err(error) => {
            eprintln!("error: {error}\n{USAGE}");
            std::process::exit(1);
        }
    };
    let _telemetry = match telemetry::Telemetry::init(&trace_options) {
        Ok(telemetry) => telemetry,
        Err(error) => {
            eprintln!("error: {error}");
            std::process::exit(1);
        }
    };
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
            tracing::error!(error = %e, "failed to create event loop");
            std::process::exit(1);
        }
    };
    event_loop.set_control_flow(ControlFlow::Poll);
    let bomb = if options.freeplay {
        None
    } else {
        match bomb::BombSession::new(options.bsp.clone(), options.team, 1) {
            Ok(bomb) => Some(bomb),
            Err(error) => {
                tracing::error!(%error, "failed to create Bomb simulation");
                std::process::exit(1);
            }
        }
    };
    let mut app = App::new(
        options.bsp,
        bomb,
        options.mesh,
        options.player,
        options.sensitivity,
        options.game_dirs,
        options.map_pk3,
        options.map,
        options.record_path,
        trace_options.frames,
        options.hud_override,
    );
    app.fullscreen = options.fullscreen;
    app.fov = options.fov;
    if let Err(e) = event_loop.run_app(&mut app) {
        tracing::error!(error = %e, "event loop error");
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
