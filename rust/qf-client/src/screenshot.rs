//! Headless world-only and network-backed screenshot rendering.
//!
//! A local map screenshot without `--hud` stays on the pure headless renderer path. HUD
//! screenshots and every remote screenshot use a verified [`crate::session::NetworkSession`], so the rendered
//! map, props, projectiles, and visibility come from the same authoritative projection as the
//! windowed client.

use std::error::Error;
use std::io;
use std::sync::Arc;
use std::thread;
use std::time::{Duration, Instant};

use qf_content::assets::AssetReference;
use qf_content::bsp::lightgrid::GridLight;
use qf_math::Vec3;
use qf_render::canvas::{Canvas, Screen};
use qf_render::fx::EffectLights;
use qf_render::headless::ScreenshotWorld;
use qf_sim::combat::PlayerInput;
use qf_sim::movement::walk::WalkCommand;

use crate::cli::{CliOptions, ScreenshotArgs};
use crate::content::{LoadedMap, load_content};
use crate::hud::runtime::HudKeyState;
use crate::hud::{HudController, HudFrameContext};
use crate::session::{ConnectionUiStatus, GametypeKind, NetworkSession, SessionSnapshot};
use crate::session_factory::create_session;
use crate::world_props::project_world_props;

const SESSION_ACTIVATION_TIMEOUT: Duration = Duration::from_secs(45);
const BOMB_START_TIMEOUT: Duration = Duration::from_secs(45);
const PUMP_INTERVAL: Duration = Duration::from_millis(8);

/// Render one screenshot to the requested PNG path.
///
/// A local map without a HUD uses only [`qf_render::headless::screenshot`], and does not create
/// a server or network session. Local HUD screenshots start a child server through the shared
/// session factory (requesting `start_match` for Bomb); remote screenshots connect through the
/// same factory, with or without a HUD. Remote no-HUD screenshots use an empty overlay canvas,
/// rather than assuming a positional local map exists.
///
/// Network screenshots render the first verified active snapshot. Only a local Bomb screenshot
/// that explicitly starts its child server's match waits for the authoritative playing state;
/// remote screenshots capture the current warmup/countdown state. The network session is shut
/// down on every return path.
pub fn run_screenshot(options: &CliOptions, shot: &ScreenshotArgs) -> Result<(), Box<dyn Error>> {
    if options.hud_override.is_none() && options.input.is_some() {
        return render_local_world_only(options, shot);
    }

    render_network_screenshot(options, shot)
}

/// Build the exact presentation world consumed by the headless renderer.
///
/// Dynamic models and player props use the shared windowed-client projection. In particular,
/// roster metadata cannot manufacture a model for a player whose authoritative pose was
/// redacted, and entity skins remain attached to their projected props.
pub fn project_screenshot_world(
    snapshot: &SessionSnapshot,
    network_players: &[crate::session::NetPlayerView],
    static_assets: Arc<[AssetReference]>,
    visibility: &[(usize, bool)],
    sample_light: impl FnMut(Vec3) -> GridLight,
) -> ScreenshotWorld {
    ScreenshotWorld {
        mover_poses: snapshot.movers.clone(),
        entity_assets: snapshot.entity_assets.clone(),
        static_assets,
        dynamic_props: project_world_props(snapshot, network_players, sample_light),
        visibility: visibility.to_vec(),
        projectiles: snapshot.projectiles.clone(),
    }
}

fn render_local_world_only(
    options: &CliOptions,
    shot: &ScreenshotArgs,
) -> Result<(), Box<dyn Error>> {
    let input = options
        .input
        .as_deref()
        .ok_or_else(|| screenshot_error("local world-only screenshot requires a map input"))?;
    let map = LoadedMap::load(input, options.entry.as_deref())
        .map_err(|error| screenshot_error(format!("failed to load screenshot map: {error}")))?;
    let assets = load_content(&options.game_dirs, map.map_pk3());
    let (eye, angles) = map_camera(&map, shot);
    let dynamic_lights = screenshot_lights(shot);

    qf_render::headless::screenshot(
        &shot.path,
        &assets,
        map.bsp(),
        map.world_mesh(),
        eye,
        angles,
        shot.size,
        options.fov,
        options.freeplay,
        &dynamic_lights,
    )
}

fn render_network_screenshot(
    options: &CliOptions,
    shot: &ScreenshotArgs,
) -> Result<(), Box<dyn Error>> {
    let start_local_bomb_match = starts_local_bomb_match(options);
    let launch = create_session(options, start_local_bomb_match).map_err(screenshot_error)?;
    let clock_origin = launch.clock_origin;
    let mut session = ShutdownOnDrop(launch.session);

    pump_until_active(&mut session.0, clock_origin)?;
    let mut last_step = Instant::now();
    let mut snapshot = if start_local_bomb_match {
        active_snapshot(&session.0)?
    } else if options.input.is_some() {
        advance_active(&mut session.0, clock_origin, &mut last_step)?
    } else {
        active_snapshot(&session.0)?
    };
    if start_local_bomb_match {
        wait_for_bomb_start(&mut session.0, clock_origin, &mut last_step, &mut snapshot)?;
    }
    render_active_snapshot(&session.0, clock_origin, options, shot, snapshot)
}

fn starts_local_bomb_match(options: &CliOptions) -> bool {
    options.input.is_some()
        && options.hud_override.is_some()
        && matches!(&options.gametype, GametypeKind::Bomb)
}

fn active_snapshot(session: &NetworkSession) -> Result<SessionSnapshot, Box<dyn Error>> {
    session
        .active()
        .map(|active| active.snapshot())
        .ok_or_else(|| screenshot_error("screenshot session left the active phase"))
}

fn pump_until_active(
    session: &mut NetworkSession,
    clock_origin: Instant,
) -> Result<(), Box<dyn Error>> {
    let started = Instant::now();
    loop {
        session
            .pump(qf_protocol::MonoTime(clock_origin.elapsed()))
            .map_err(|error| screenshot_error(format!("screenshot connection failed: {error}")))?;
        let status = session.status();
        match status {
            ConnectionUiStatus::Active => return Ok(()),
            ConnectionUiStatus::Error(message) => {
                return Err(screenshot_error(format!(
                    "screenshot connection failed: {message}"
                )));
            }
            ConnectionUiStatus::Disconnected => {
                return Err(screenshot_error(
                    "screenshot connection disconnected before activation",
                ));
            }
            status if started.elapsed() >= SESSION_ACTIVATION_TIMEOUT => {
                return Err(screenshot_error(format!(
                    "timed out waiting for an active screenshot session (last status: {})",
                    describe_status(status)
                )));
            }
            _ => thread::sleep(PUMP_INTERVAL),
        }
    }
}

fn advance_active(
    session: &mut NetworkSession,
    clock_origin: Instant,
    last_step: &mut Instant,
) -> Result<SessionSnapshot, Box<dyn Error>> {
    let now = Instant::now();
    let elapsed = now.saturating_duration_since(*last_step);
    *last_step = now;
    let mut no_weapon_input = || PlayerInput::default();
    session
        .step(
            qf_protocol::MonoTime(clock_origin.elapsed()),
            elapsed,
            WalkCommand::default(),
            &mut no_weapon_input,
        )
        .map_err(|error| screenshot_error(format!("screenshot session step failed: {error}")))?;
    session
        .active()
        .map(|active| active.snapshot())
        .ok_or_else(|| screenshot_error("screenshot session left the active phase"))
}

fn wait_for_bomb_start(
    session: &mut NetworkSession,
    clock_origin: Instant,
    last_step: &mut Instant,
    snapshot: &mut SessionSnapshot,
) -> Result<(), Box<dyn Error>> {
    let started = Instant::now();
    while !bomb_match_started(snapshot) {
        if started.elapsed() >= BOMB_START_TIMEOUT {
            return Err(screenshot_error(format!(
                "timed out waiting for authoritative Bomb match setup to finish (state: {})",
                snapshot.match_state
            )));
        }
        thread::sleep(PUMP_INTERVAL);
        *snapshot = advance_active(session, clock_origin, last_step)?;
    }
    Ok(())
}

fn bomb_match_started(snapshot: &SessionSnapshot) -> bool {
    snapshot
        .bomb_hud
        .as_ref()
        .is_some_and(|bomb| matches!(bomb.match_state.as_str(), "playing" | "postmatch"))
}

fn render_active_snapshot(
    session: &NetworkSession,
    clock_origin: Instant,
    options: &CliOptions,
    shot: &ScreenshotArgs,
    snapshot: SessionSnapshot,
) -> Result<(), Box<dyn Error>> {
    let active = session
        .active()
        .ok_or_else(|| screenshot_error("screenshot session left the active phase"))?;
    let map = active.loaded_map();
    let assets = Arc::clone(active.assets());
    let (eye, angles) = resolve_camera(snapshot.eye, snapshot.sim_view_angles, shot);
    let network_players = active.network_players();
    let visibility = active.visibility();
    let world = project_screenshot_world(
        &snapshot,
        &network_players,
        Arc::clone(&active.audio_init_data().static_assets),
        &visibility,
        |origin| map.sample_prop_light(origin),
    );
    let dynamic_lights = screenshot_lights(shot);
    let size = (shot.size.0.max(1), shot.size.1.max(1));

    if let Some(hud_name) = options.hud_override.as_deref() {
        let mut hud = HudController::new(assets.as_ref(), map, Some(hud_name));
        if hud.regular_hud.is_none() {
            return Err(screenshot_error("no Warsow HUD script is available"));
        }
        let mut hud_snapshot = snapshot.clone();
        hud_snapshot.eye = eye;
        hud_snapshot.sim_view_angles = angles;
        hud.sync_frame(
            map,
            &hud_snapshot,
            None,
            HudFrameContext {
                now_secs: clock_origin.elapsed().as_secs_f32(),
                dt: 0.0,
                view_angles: angles,
                aspect: size.0 as f32 / size.1 as f32,
                fov_x: options.fov,
                keys: HudKeyState::default(),
                scoreboard: false,
                ui_active: false,
                cursor: [0.0; 2],
            },
        );
        let screen = Screen {
            width: size.0 as f32,
            height: size.1 as f32,
            scale: 1.0,
        };
        let canvas = hud.build_canvas(
            &screen,
            snapshot.is_spectating,
            snapshot.bomb_hud.as_ref(),
            false,
            |_, _| {},
        );
        return qf_render::headless::screenshot_with_hud(
            &shot.path,
            assets,
            map.bsp(),
            map.world_mesh(),
            eye,
            angles,
            size,
            options.fov,
            world,
            canvas,
            &dynamic_lights,
        );
    }

    // The remote no-HUD case still needs the verified active world. An empty canvas keeps the
    // headless API's world projection path without constructing a HUD controller or local map.
    let canvas = Canvas::default();
    qf_render::headless::screenshot_with_hud(
        &shot.path,
        assets,
        map.bsp(),
        map.world_mesh(),
        eye,
        angles,
        size,
        options.fov,
        world,
        &canvas,
        &dynamic_lights,
    )
}

fn map_camera(map: &LoadedMap, shot: &ScreenshotArgs) -> ([f32; 3], [f32; 3]) {
    let default_eye = (map.initial_spawn().position + Vec3::Z * 30.0).to_array();
    let default_angles = map.initial_spawn().view_angles.to_array();
    resolve_camera(default_eye, default_angles, shot)
}

fn resolve_camera(
    default_eye: [f32; 3],
    default_angles: [f32; 3],
    shot: &ScreenshotArgs,
) -> ([f32; 3], [f32; 3]) {
    (
        shot.eye.unwrap_or(default_eye),
        shot.angles.unwrap_or(default_angles),
    )
}

fn screenshot_lights(shot: &ScreenshotArgs) -> Vec<qf_render::DynamicLight> {
    let mut lights = EffectLights::default();
    for &origin in &shot.lights {
        lights.explosion(
            Vec3::new(origin[0], origin[1], origin[2]),
            qf_render::fx::EXPLOSION_LIGHT_RADIUS,
        );
    }
    lights.lights()
}

fn describe_status(status: ConnectionUiStatus) -> String {
    match status {
        ConnectionUiStatus::Disconnected => "disconnected".to_owned(),
        ConnectionUiStatus::Connecting { addr } => format!("connecting to {addr}"),
        ConnectionUiStatus::Downloading {
            pak_name,
            bytes_done,
            bytes_total,
            pak_index,
            pak_count,
        } => {
            let percent = if bytes_total == 0 {
                0
            } else {
                bytes_done
                    .saturating_mul(100)
                    .checked_div(bytes_total)
                    .unwrap_or(0)
                    .min(100)
            };
            format!("downloading {pak_name} ({percent}%, pack {pak_index}/{pak_count})")
        }
        ConnectionUiStatus::Loading { map_name } => format!("loading {map_name}"),
        ConnectionUiStatus::WaitingForSnapshot { map_name } => {
            format!("waiting for the first snapshot of {map_name}")
        }
        ConnectionUiStatus::Active => "active".to_owned(),
        ConnectionUiStatus::Error(message) => format!("error: {message}"),
    }
}

fn screenshot_error(message: impl Into<String>) -> Box<dyn Error> {
    Box::new(io::Error::other(message.into()))
}

struct ShutdownOnDrop(NetworkSession);

impl Drop for ShutdownOnDrop {
    fn drop(&mut self) {
        self.0.shutdown();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn screenshot_camera_overrides_are_independent() {
        let shot = ScreenshotArgs {
            path: "test.png".into(),
            eye: Some([1.0, 2.0, 3.0]),
            angles: None,
            size: (320, 200),
            lights: Vec::new(),
        };
        assert_eq!(
            resolve_camera([4.0, 5.0, 6.0], [7.0, 8.0, 9.0], &shot),
            ([1.0, 2.0, 3.0], [7.0, 8.0, 9.0])
        );
    }

    #[test]
    fn bomb_wait_requires_authoritative_started_hud_state() {
        let mut snapshot = test_snapshot(GametypeKind::Bomb);
        assert!(!bomb_match_started(&snapshot));
        snapshot.bomb_hud = Some(crate::session::BombHud {
            match_state: "countdown".into(),
            round_state: "pre".into(),
            round: 1,
            clock_ms: 0,
            score: [0, 0],
            team: 1,
            attacker: true,
            alive: true,
            health: 100,
            armor: 0,
            carrying: false,
            bomb: "base".into(),
            bomb_origin: None,
            site: String::new(),
            plant_site: String::new(),
            progress: 0.0,
            winner: -1,
            can_shoot: false,
            ready: false,
            carrier_pref: false,
            spectating: false,
        });
        assert!(!bomb_match_started(&snapshot));
        snapshot.bomb_hud.as_mut().unwrap().match_state = "playing".into();
        assert!(bomb_match_started(&snapshot));
        snapshot.bomb_hud.as_mut().unwrap().match_state = "postmatch".into();
        assert!(bomb_match_started(&snapshot));
    }

    #[test]
    fn only_local_bomb_screenshots_request_and_wait_for_match_start() {
        use crate::cli::{CliAction, parse_args_from};

        let parse = |args: &[&str]| match parse_args_from(args.iter().map(|arg| (*arg).to_owned()))
            .unwrap()
        {
            CliAction::Run(options) => options,
            CliAction::Help => panic!("screenshot options should parse as a run"),
        };

        let local_world_only = parse(&["map.pk3", "--screenshot", "shot.png"]);
        assert!(!starts_local_bomb_match(&local_world_only));

        let local_bomb_hud = parse(&["map.pk3", "--hud", "adem", "--screenshot", "shot.png"]);
        assert!(starts_local_bomb_match(&local_bomb_hud));

        let remote_no_hud = parse(&["--connect", "127.0.0.1:27960", "--screenshot", "shot.png"]);
        assert!(!starts_local_bomb_match(&remote_no_hud));

        let remote_hud = parse(&[
            "--connect",
            "127.0.0.1:27960",
            "--hud",
            "adem",
            "--screenshot",
            "shot.png",
        ]);
        assert!(!starts_local_bomb_match(&remote_hud));

        let local_freeplay = parse(&[
            "map.pk3",
            "--hud",
            "adem",
            "--freeplay",
            "--screenshot",
            "shot.png",
        ]);
        assert!(!starts_local_bomb_match(&local_freeplay));
    }
    fn test_snapshot(gametype: GametypeKind) -> SessionSnapshot {
        SessionSnapshot {
            gametype,
            match_state: "warmup".into(),
            is_ready: false,
            can_ready: false,
            spectator_mode: None,
            chase_target: None,
            chase_target_name: None,
            chase_team: None,
            team_counts: (1, 0),
            local_slot: 0,
            local_team: qf_sim::combat::Team::Alpha,
            eye: [0.0; 3],
            sim_view_angles: [0.0; 3],
            velocity: Vec3::ZERO,
            zoom_time: 0,
            health: 100,
            armor: 0,
            alive: true,
            is_walking: false,
            is_spectating: false,
            can_shoot: false,
            inventory: None,
            projectiles: Vec::new(),
            movers: Vec::new(),
            dynamic_models: Vec::new(),
            entity_assets: Vec::new(),
            players: Vec::new(),
            team_alive_counts: (1, 0),
            team_choice: crate::command::TeamChoice::Alpha,
            bomb_hud: None,
            loadout: None,
        }
    }
}
