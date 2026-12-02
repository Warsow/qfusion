//! Headless and HUD-composited screenshot rendering.
//!
//! [`crate::screenshot::run_screenshot`] loads content, constructs optional explosion lights, chooses a camera,
//! and writes a PNG.  When no HUD override is supplied it renders the BSP headlessly directly.
//! When a HUD override is supplied it creates a local session, advances it through a fixed
//! 5.016-second setup interval, synchronizes a HUD frame, and composites the HUD canvas.

use std::sync::Arc;
use std::time::Duration;

use qf_math::Vec3;
use qf_sim::combat::PlayerInput;

use qf_sim::movement::walk::WalkCommand;

use crate::cli::{CliOptions, ScreenshotArgs};
use crate::content::{LoadedMap, load_content};
use crate::hud::runtime::HudKeyState;
use crate::hud::{HudController, HudFrameContext, Screen};
use crate::session::{ActiveSession, ClientSession, LocalGameSession};

/// Render one screenshot to `shot.path` according to CLI and screenshot options.
///
/// The default camera is the map initial spawn plus 30 world units on Z, with the initial
/// spawn angles.  `shot.eye` and `shot.angles` replace those defaults independently.  Shot
/// lights become explosion effect lights in world coordinates.
///
/// If `options.hud_override` is `None`, the function calls the headless BSP renderer and does
/// not initialize a session.  Otherwise it creates a local session, advances bomb matches to
/// the established post-start setup point, requires a regular Warsow HUD script, builds one
/// HUD frame at the requested aspect and FOV, and renders the screenshot with the session world
/// snapshot.
///
/// # Errors
///
/// Returns filesystem/headless-rendering errors, local-session construction or fixed-step
/// errors, a missing Warsow HUD script error, unavailable static assets, or renderer output
/// errors from the underlying screenshot implementation.
pub fn run_screenshot(
    options: &CliOptions,
    shot: &ScreenshotArgs,
    map: &LoadedMap,
) -> Result<(), Box<dyn std::error::Error>> {
    let assets = Arc::new(load_content(&options.game_dirs, map.map_pk3()));
    let eye = (map.initial_spawn().position + Vec3::Z * 30.0).to_array();
    let angles = map.initial_spawn().view_angles.to_array();
    let mut effect_lights = qf_render::fx::EffectLights::default();
    for &origin in &shot.lights {
        effect_lights.explosion(
            Vec3::new(origin[0], origin[1], origin[2]),
            qf_render::fx::EXPLOSION_LIGHT_RADIUS,
        );
    }
    let dynamic_lights = effect_lights.lights();
    if options.hud_override.is_none() {
        return qf_render::headless::screenshot(
            &shot.path,
            &assets,
            map.bsp(),
            map.world_mesh(),
            shot.eye.unwrap_or(eye),
            shot.angles.unwrap_or(angles),
            shot.size,
            options.fov,
            options.gametype == crate::session::GametypeKind::Freeplay,
            &dynamic_lights,
        );
    }

    let screenshot_team = options.team.or(Some(qf_sim::combat::Team::Alpha));
    let local = LocalGameSession::new(
        options.gametype,
        map.bsp_arc(),
        map.initial_spawn(),
        screenshot_team,
        1,
        options.enemy,
    )?;
    let mut session = ActiveSession::Local(Box::new(local));
    session.set_asset_manager(Arc::clone(&assets));
    if options.gametype == crate::session::GametypeKind::Bomb
        && let ActiveSession::Local(local) = &mut session
    {
        local.force_start_match()?;
    }
    session.step(
        map,
        Duration::from_millis(5016),
        WalkCommand::default(),
        &mut || PlayerInput::default(),
    )?;
    session.set_asset_manager(Arc::clone(&assets));

    let (session_eye, session_angles) = session.view();
    let view_eye = if shot.eye.is_none() && shot.angles.is_none() {
        session_eye
    } else {
        shot.eye.unwrap_or(eye)
    };
    let view_angles = if shot.eye.is_none() && shot.angles.is_none() {
        session_angles
    } else {
        shot.angles.unwrap_or(angles)
    };

    let mut hud = HudController::new(&assets, map, options.hud_override.as_deref());
    if hud.regular_hud.is_none() {
        return Err("no Warsow HUD script is available".into());
    }
    let snapshot = session.snapshot();
    hud.sync_frame(
        map,
        &snapshot,
        None,
        HudFrameContext {
            now_secs: if options.freeplay { 0.0 } else { 5.016 },
            dt: 0.0,
            view_angles,
            aspect: shot.size.0 as f32 / shot.size.1 as f32,
            fov_x: options.fov,
            keys: HudKeyState::default(),
            scoreboard: false,
            ui_active: false,
            cursor: [0.0; 2],
        },
    );
    hud.env.time_secs = 0.0;
    hud.env.fps = 60.0;
    let screen = Screen {
        width: shot.size.0 as f32,
        height: shot.size.1 as f32,
        scale: 1.0,
    };
    let canvas = hud.build_canvas(
        &screen,
        snapshot.is_spectating,
        snapshot.bomb_hud.as_ref(),
        false,
        |_, _| {},
    );
    let world = qf_render::headless::ScreenshotWorld {
        mover_poses: snapshot.movers,
        entity_assets: snapshot.entity_assets,
        static_assets: session
            .static_asset_references()
            .ok_or("session static assets are unavailable")?,
    };

    qf_render::headless::screenshot_with_hud(
        &shot.path,
        assets,
        map.bsp(),
        map.world_mesh(),
        view_eye,
        view_angles,
        shot.size,
        options.fov,
        world,
        canvas,
        &dynamic_lights,
    )
}
