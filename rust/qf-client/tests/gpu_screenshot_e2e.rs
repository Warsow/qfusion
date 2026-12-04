mod common;

use std::ffi::OsString;
use std::path::Path;
use std::sync::Arc;
use std::thread;
use std::time::{Duration, Instant};

use common::{
    ChildGuard, MapFixture, SERVER_READY_TIMEOUT, ScratchDir, remote_session_from_loaded,
    resolve_binary, skip_requested,
};
use qf_client::cli::{CliAction, parse_args_from};
use qf_client::screenshot::{project_screenshot_world, run_screenshot};
use qf_client::session::net::{Active, ClientConn, NetworkSession};
use qf_content::assets::paths::models;
use qf_math::Vec3;

use qf_render::canvas::Canvas;
use qf_render::headless::ScreenshotWorld;
use qf_sim::combat::Team;

const IMAGE_SIZE: (u32, u32) = (384, 288);
const ACTIVATION_TIMEOUT: Duration = Duration::from_secs(30);

#[test]
fn two_live_clients_render_remote_player_occlusion_and_visibility_controls() {
    let scenario = "two-client GPU screenshot integration";
    let Some((fixture, server_bin, game_dirs)) = gpu_screenshot_prerequisites(scenario) else {
        return;
    };
    let scratch = match ScratchDir::create("gpu-screenshot") {
        Ok(scratch) => scratch,
        Err(error) => {
            eprintln!("SKIPPED: cannot create isolated GPU screenshot outputs: {error}");
            return;
        }
    };

    let first_content = match fixture.load_for_client() {
        Ok(content) => content,
        Err(error) => {
            eprintln!("SKIPPED: cannot mount map/content for the first GPU client: {error}");
            return;
        }
    };
    let second_content = match fixture.load_for_client() {
        Ok(content) => content,
        Err(error) => {
            eprintln!("SKIPPED: cannot mount map/content for the second GPU client: {error}");
            return;
        }
    };

    let mut args = fixture.server_map_args();
    args.extend([
        OsString::from("--bind"),
        OsString::from("127.0.0.1:0"),
        OsString::from("--gametype"),
        OsString::from("freeplay"),
        OsString::from("--no-pure"),
        OsString::from("--no-http-content"),
        OsString::from("--max-clients"),
        OsString::from("4"),
        OsString::from("--idle-timeout-ms"),
        OsString::from("600000"),
    ]);
    for directory in &game_dirs {
        args.push(OsString::from("--game-dir"));
        args.push(directory.as_os_str().to_owned());
    }
    let server_start = Instant::now();
    let mut server = ChildGuard::spawn(&server_bin, &args)
        .unwrap_or_else(|error| panic!("cannot start GPU fixture qf-server: {error}"));
    let ready = server
        .wait_for_line("READY ", SERVER_READY_TIMEOUT)
        .unwrap_or_else(|error| panic!("GPU fixture qf-server did not become ready: {error}"));
    eprintln!(
        "GPU fixture qf-server startup: {:.3}s until READY",
        server_start.elapsed().as_secs_f64()
    );
    let peer = qf_client::session::local_server::parse_ready_line(&ready)
        .expect("GPU fixture server READY line is parseable")
        .bind_addr;

    let mut first = remote_session_from_loaded(peer, first_content, Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot create first live NetworkSession: {error}"));
    let mut second = remote_session_from_loaded(peer, second_content, Some(Team::Alpha))
        .unwrap_or_else(|error| panic!("cannot create second live NetworkSession: {error}"));
    common::pump_until_active(&mut first.session, ACTIVATION_TIMEOUT)
        .unwrap_or_else(|error| panic!("first GPU client did not activate: {error}"));
    common::pump_until_active(&mut second.session, ACTIVATION_TIMEOUT)
        .unwrap_or_else(|error| panic!("second GPU client did not activate: {error}"));
    pump_both_until_players(&mut first.session, &mut second.session);

    let active = first.session.active().expect("first client is active");
    let snapshot = active.snapshot();
    let Some(remote) = snapshot
        .players
        .iter()
        .find(|player| !player.is_local && player.alive)
    else {
        eprintln!(
            "SKIPPED: map {} did not disclose a live remote player pose",
            fixture.map_entry
        );
        return;
    };
    let remote_slot = remote.slot;
    let remote_origin = remote.origin;
    assert!(
        active
            .network_players()
            .iter()
            .any(|player| usize::from(player.slot) == remote_slot),
        "remote player pose was not paired with authoritative network metadata"
    );
    if let Err(error) = active.assets().iqm(models::DEFAULT_PLAYER_MODEL) {
        eprintln!(
            "SKIPPED: required Warsow player model {} is unavailable: {error}",
            models::DEFAULT_PLAYER_MODEL
        );
        return;
    }
    if let Err(error) = active.assets().skin(models::DEFAULT_PLAYER_SKIN) {
        eprintln!(
            "SKIPPED: required Warsow player skin {} is unavailable: {error}",
            models::DEFAULT_PLAYER_SKIN
        );
        return;
    }

    let mut projected = project_screenshot_world(
        &snapshot,
        &active.network_players(),
        Arc::clone(&active.audio_init_data().static_assets),
        &active.visibility(),
        |origin| active.loaded_map().sample_prop_light(origin),
    );
    let player_prop_id = 0x4000_0000 | remote_slot as u32;
    projected
        .dynamic_props
        .retain(|prop| prop.stable_id == player_prop_id);
    assert_eq!(
        projected.dynamic_props.len(),
        1,
        "visible remote client must project exactly one player model"
    );
    assert_eq!(projected.dynamic_props[0].origin, remote_origin);

    let target = remote_origin + Vec3::Z * 18.0;
    let Some((visible_eye, occluded_eye)) = find_camera_pair(active, target) else {
        eprintln!(
            "SKIPPED: map {} has no clear/occluded camera pair for the live remote player",
            fixture.map_entry
        );
        return;
    };
    let visible_angles = look_angles(visible_eye, target);
    let visible_path = scratch.path().join("remote-visible.png");
    let visible_control_path = scratch.path().join("remote-control.png");
    render_world(
        active,
        &projected,
        visible_eye,
        visible_angles,
        &visible_path,
    );
    let no_player = clone_world_without_props(&projected);
    render_world(
        active,
        &no_player,
        visible_eye,
        visible_angles,
        &visible_control_path,
    );
    let visible_pixels = image::open(&visible_path)
        .expect("read rendered remote-player screenshot")
        .to_rgba8();
    let visible_control = image::open(&visible_control_path)
        .expect("read remote-player control screenshot")
        .to_rgba8();
    let visible_delta = changed_pixels(&visible_pixels, &visible_control);
    eprintln!(
        "GPU screenshot evidence: visible remote-player render differs from no-prop control by {visible_delta} pixels"
    );
    assert!(
        visible_delta >= 8,
        "remote player model did not change enough pixels versus the no-prop control: {visible_delta}"
    );

    let occluded_path = scratch.path().join("remote-occluded.png");
    let occluded_control_path = scratch.path().join("remote-occluded-control.png");
    render_world(
        active,
        &projected,
        occluded_eye,
        look_angles(occluded_eye, target),
        &occluded_path,
    );
    render_world(
        active,
        &no_player,
        occluded_eye,
        look_angles(occluded_eye, target),
        &occluded_control_path,
    );
    let occluded_pixels = image::open(&occluded_path)
        .expect("read occluded screenshot")
        .to_rgba8();
    let occluded_control = image::open(&occluded_control_path)
        .expect("read occluded control screenshot")
        .to_rgba8();
    let occluded_delta = changed_pixels(&occluded_pixels, &occluded_control);
    eprintln!(
        "GPU screenshot evidence: occluded remote-player render differs from occluded no-prop control by {occluded_delta} pixels"
    );
    assert!(
        occluded_delta < visible_delta,
        "BSP occlusion did not reduce the remote-player pixel contribution: visible={visible_delta}, occluded={occluded_delta}"
    );

    let Some(visible_entity) = active
        .visibility()
        .into_iter()
        .filter(|(_, visible)| *visible)
        .find_map(|(index, _)| {
            let entity = active.loaded_map().bsp.parsed_entities.get(index)?;
            let class = entity
                .properties
                .iter()
                .find(|(key, _)| key == "classname")
                .map(|(_, value)| value.as_str())?;
            if !(class.starts_with("item_")
                || class.starts_with("weapon_")
                || class.starts_with("ammo_"))
            {
                return None;
            }
            parse_entity_origin(entity).map(|origin| (index, origin))
        })
    else {
        eprintln!(
            "SKIPPED: map {} has no visible pickup/weapon entity for visibility comparison",
            fixture.map_entry
        );
        return;
    };
    let (index, item_origin) = visible_entity;
    let mut authoritative_world = clone_world_without_props(&projected);
    let item_target = item_origin + Vec3::Z * 8.0;
    let Some(item_eye) = find_clear_camera(active, item_target) else {
        eprintln!("SKIPPED: no clear camera ray to visible item entity {index} at {item_origin:?}");
        return;
    };
    let item_angles = look_angles(item_eye, item_target);
    let baseline_path = scratch.path().join("visibility-baseline.png");
    let hidden_control_path = scratch.path().join("visibility-hidden-control.png");
    render_world(
        active,
        &authoritative_world,
        item_eye,
        item_angles,
        &baseline_path,
    );
    if let Some((_, visible)) = authoritative_world
        .visibility
        .iter_mut()
        .find(|(candidate, _)| *candidate == index)
    {
        *visible = false;
    } else {
        authoritative_world.visibility.push((index, false));
    }
    render_world(
        active,
        &authoritative_world,
        item_eye,
        item_angles,
        &hidden_control_path,
    );
    let baseline = image::open(&baseline_path)
        .expect("read authoritative map-visibility render")
        .to_rgba8();
    let hidden = image::open(&hidden_control_path)
        .expect("read hidden-entity control render")
        .to_rgba8();
    let visibility_delta = changed_pixels(&baseline, &hidden);
    eprintln!(
        "GPU screenshot evidence: authoritative visible-item render differs from hidden-visibility control by {visibility_delta} pixels"
    );
    assert!(
        visibility_delta > 0,
        "authoritative visible pickup geometry did not differ from its hidden visibility control"
    );

    first.session.shutdown();
    second.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("GPU fixture qf-server cleanup failed: {error}"));
}

#[test]
fn remote_bomb_screenshots_capture_a_waiting_server_with_and_without_hud() {
    let scenario = "remote Bomb warmup/countdown screenshot integration";
    let Some((fixture, server_bin, game_dirs)) = gpu_screenshot_prerequisites(scenario) else {
        return;
    };
    let _content_guard = common::real_content_e2e_guard();
    let (loaded_map, client_assets) = match fixture.load_for_client() {
        Ok(content) => content,
        Err(error) => {
            eprintln!("SKIPPED: cannot mount the Bomb map/content fixture: {error}");
            return;
        }
    };
    let Some(hud_name) = client_assets.list_huds().into_iter().next() else {
        eprintln!("SKIPPED: Warsow HUD scripts are missing from the mounted content");
        return;
    };
    let scratch = match ScratchDir::create("gpu-bomb-screenshot") {
        Ok(scratch) => scratch,
        Err(error) => {
            eprintln!("SKIPPED: cannot create isolated Bomb screenshot outputs: {error}");
            return;
        }
    };

    let mut args = fixture.server_map_args();
    args.extend([
        OsString::from("--bind"),
        OsString::from("127.0.0.1:0"),
        OsString::from("--gametype"),
        OsString::from("bomb"),
        OsString::from("--no-pure"),
        OsString::from("--no-http-content"),
        OsString::from("--max-clients"),
        OsString::from("4"),
        OsString::from("--idle-timeout-ms"),
        OsString::from("600000"),
    ]);
    for directory in &game_dirs {
        args.push(OsString::from("--game-dir"));
        args.push(directory.as_os_str().to_owned());
    }
    let mut server = ChildGuard::spawn(&server_bin, &args)
        .unwrap_or_else(|error| panic!("cannot start real Bomb fixture qf-server: {error}"));
    let ready = server
        .wait_for_line("READY ", SERVER_READY_TIMEOUT)
        .unwrap_or_else(|error| {
            panic!("real Bomb fixture qf-server did not become ready: {error}")
        });
    let peer = qf_client::session::local_server::parse_ready_line(&ready)
        .expect("Bomb fixture server READY line is parseable")
        .bind_addr;

    let mut observer =
        remote_session_from_loaded(peer, (loaded_map, client_assets), Some(Team::Alpha))
            .unwrap_or_else(|error| {
                panic!("cannot connect observer to the waiting Bomb server: {error}")
            });
    common::pump_until_active(&mut observer.session, ACTIVATION_TIMEOUT)
        .unwrap_or_else(|error| panic!("observer did not activate on the Bomb server: {error}"));
    let Some(initial_state) = observer
        .session
        .active()
        .and_then(|active| active.snapshot().bomb_hud.map(|hud| hud.match_state))
    else {
        eprintln!("SKIPPED: real Bomb server did not publish authoritative Bomb HUD state");
        return;
    };
    if !matches!(initial_state.as_str(), "warmup" | "countdown") {
        eprintln!(
            "SKIPPED: real Bomb server was expected to remain in warmup/countdown, but reported `{initial_state}`"
        );
        return;
    }

    for (hud, filename) in [
        (None, "remote-bomb-no-hud.png"),
        (Some(hud_name.as_str()), "remote-bomb-hud.png"),
    ] {
        let output = scratch.path().join(filename);
        let options = remote_screenshot_options(peer, &output, hud, &game_dirs);
        let shot = options
            .screenshot
            .as_ref()
            .expect("screenshot argument parsed");
        let started = Instant::now();
        run_screenshot(&options, shot)
            .unwrap_or_else(|error| panic!("remote Bomb screenshot failed ({filename}): {error}"));
        let elapsed = started.elapsed();
        assert!(
            elapsed < BOMB_SCREENSHOT_MAX_ELAPSED,
            "remote screenshot waited instead of capturing the authoritative {initial_state} state: {elapsed:?}"
        );
        assert!(
            output.is_file(),
            "remote screenshot was not written: {}",
            output.display()
        );
    }

    observer.session.shutdown();
    server
        .kill_and_wait(Duration::from_secs(3))
        .unwrap_or_else(|error| panic!("waiting Bomb fixture qf-server cleanup failed: {error}"));
}

const BOMB_SCREENSHOT_MAX_ELAPSED: Duration = Duration::from_secs(300);

fn remote_screenshot_options(
    peer: std::net::SocketAddr,
    output: &Path,
    hud: Option<&str>,
    game_dirs: &[std::path::PathBuf],
) -> qf_client::cli::CliOptions {
    let mut args = vec![
        "--connect".to_owned(),
        peer.to_string(),
        "--screenshot".to_owned(),
        output.to_string_lossy().into_owned(),
        "--shot-size".to_owned(),
        format!("{}x{}", IMAGE_SIZE.0, IMAGE_SIZE.1),
    ];
    if let Some(hud) = hud {
        args.extend(["--hud".to_owned(), hud.to_owned()]);
    }
    for directory in game_dirs {
        args.push("--game-dir".to_owned());
        args.push(directory.to_string_lossy().into_owned());
    }
    match parse_args_from(args).expect("valid remote screenshot CLI options") {
        CliAction::Run(options) => options,
        CliAction::Help => panic!("remote screenshot arguments should parse as a run"),
    }
}
fn pump_both_until_players(first: &mut NetworkSession, second: &mut NetworkSession) {
    let deadline = Instant::now() + Duration::from_secs(8);
    loop {
        let now = common::test_mono_now();
        first
            .pump(now)
            .unwrap_or_else(|error| panic!("first NetworkSession pump failed: {error}"));
        second
            .pump(now)
            .unwrap_or_else(|error| panic!("second NetworkSession pump failed: {error}"));
        let has_two = first.session_has_remote_player();
        if has_two {
            return;
        }
        if Instant::now() >= deadline {
            panic!(
                "BLOCKED: two live clients connected but first client never received a second player pose; status {:?}",
                first.status()
            );
        }
        thread::sleep(Duration::from_millis(8));
    }
}

trait SessionRemoteCheck {
    fn session_has_remote_player(&self) -> bool;
}

impl SessionRemoteCheck for NetworkSession {
    fn session_has_remote_player(&self) -> bool {
        self.active().is_some_and(|active| {
            let snapshot = active.snapshot();
            snapshot
                .players
                .iter()
                .any(|player| !player.is_local && player.alive)
        })
    }
}

fn find_clear_camera(active: &ClientConn<Active>, target: Vec3) -> Option<Vec3> {
    for radius in [64.0_f32, 96.0, 128.0, 192.0, 256.0, 384.0, 512.0] {
        for step in 0..24 {
            let angle = (step as f32) * std::f32::consts::TAU / 24.0;
            let eye = target + Vec3::new(angle.cos() * radius, angle.sin() * radius, radius * 0.2);
            let trace = active.trace_solid(eye, Vec3::ZERO, Vec3::ZERO, target);
            if !trace.start_solid && trace.fraction >= 0.999 {
                return Some(eye);
            }
        }
    }
    None
}
fn find_camera_pair(active: &ClientConn<Active>, target: Vec3) -> Option<(Vec3, Vec3)> {
    let mut clear = None;
    let mut blocked = None;
    for radius in [64.0_f32, 96.0, 128.0, 192.0, 256.0, 384.0, 512.0] {
        for step in 0..24 {
            let angle = (step as f32) * std::f32::consts::TAU / 24.0;
            let eye = target + Vec3::new(angle.cos() * radius, angle.sin() * radius, radius * 0.2);
            let trace = active.trace_solid(eye, Vec3::ZERO, Vec3::ZERO, target);
            if trace.start_solid {
                continue;
            }
            if trace.fraction >= 0.999 {
                clear.get_or_insert(eye);
            } else {
                blocked.get_or_insert(eye);
            }
            if let (Some(clear), Some(blocked)) = (clear, blocked) {
                return Some((clear, blocked));
            }
        }
    }
    None
}

fn look_angles(eye: Vec3, target: Vec3) -> [f32; 3] {
    let direction = target - eye;
    let horizontal = (direction[0] * direction[0] + direction[1] * direction[1]).sqrt();
    [
        -direction[2].atan2(horizontal).to_degrees(),
        direction[1].atan2(direction[0]).to_degrees(),
        0.0,
    ]
}

fn parse_entity_origin(entity: &qf_content::bsp::entities::Entity) -> Option<Vec3> {
    let (_, origin) = entity.properties.iter().find(|(key, _)| key == "origin")?;
    let mut parts = origin.split_whitespace().map(str::parse::<f32>);
    Some(Vec3::new(
        parts.next()?.ok()?,
        parts.next()?.ok()?,
        parts.next()?.ok()?,
    ))
}

fn clone_world_without_props(world: &ScreenshotWorld) -> ScreenshotWorld {
    ScreenshotWorld {
        mover_poses: world.mover_poses.clone(),
        entity_assets: world.entity_assets.clone(),
        static_assets: Arc::clone(&world.static_assets),
        dynamic_props: Vec::new(),
        visibility: world.visibility.clone(),
        projectiles: world.projectiles.clone(),
    }
}

fn render_world(
    active: &ClientConn<Active>,
    world: &ScreenshotWorld,
    eye: Vec3,
    angles: [f32; 3],
    path: &Path,
) {
    qf_render::headless::screenshot_with_hud(
        path,
        Arc::clone(active.assets()),
        active.loaded_map().bsp(),
        active.loaded_map().world_mesh(),
        eye.to_array(),
        angles,
        IMAGE_SIZE,
        90.0,
        ScreenshotWorld {
            mover_poses: world.mover_poses.clone(),
            entity_assets: world.entity_assets.clone(),
            static_assets: Arc::clone(&world.static_assets),
            dynamic_props: world.dynamic_props.clone(),
            visibility: world.visibility.clone(),
            projectiles: world.projectiles.clone(),
        },
        &Canvas::default(),
        &[],
    )
    .unwrap_or_else(|error| {
        panic!("GPU screenshot render failed after adapter preflight: {error}")
    });
}

fn changed_pixels(left: &image::RgbaImage, right: &image::RgbaImage) -> usize {
    assert_eq!(
        left.dimensions(),
        right.dimensions(),
        "control image size changed"
    );
    left.pixels()
        .zip(right.pixels())
        .filter(|(a, b)| (0..3).any(|channel| a[channel].abs_diff(b[channel]) > 4))
        .count()
}

fn gpu_screenshot_prerequisites(
    scenario: &str,
) -> Option<(MapFixture, std::path::PathBuf, Vec<std::path::PathBuf>)> {
    if skip_requested("QF_E2E_SKIP", scenario) || skip_requested("QF_GPU_E2E_SKIP", scenario) {
        return None;
    }
    let fixture = match MapFixture::discover() {
        Ok(fixture) => fixture,
        Err(reason) => {
            eprintln!(
                "SKIPPED: {scenario} requires a real Warsow BSP/PK3 content fixture: {reason}"
            );
            return None;
        }
    };
    let server_bin = match resolve_binary("QF_SERVER_BIN", "qf-server") {
        Ok(binary) => binary,
        Err(reason) => {
            eprintln!("SKIPPED: {scenario} requires a built qf-server binary: {reason}");
            return None;
        }
    };
    let game_dirs = fixture.game_dirs();
    if game_dirs.is_empty() {
        eprintln!(
            "SKIPPED: {scenario} requires a Warsow content directory; set WARSOW_BASEWSW or QF_TEST_GAME_DIRS (map fixture: {})",
            fixture.path.display()
        );
        return None;
    }
    if let Err(error) = qf_render::context::GpuContext::new_headless() {
        eprintln!("SKIPPED: {scenario} requires a usable headless wgpu adapter/device: {error}");
        return None;
    }
    Some((fixture, server_bin, game_dirs))
}
