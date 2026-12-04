use std::sync::Arc;

use qf_client::command::TeamChoice;
use qf_client::screenshot::project_screenshot_world;
use qf_client::session::{GametypeKind, NetPlayerView, SessionPlayer, SessionSnapshot};
use qf_content::assets::{AssetReference, EntityModelReference};
use qf_content::bsp::lightgrid::GridLight;
use qf_math::Vec3;
use qf_sim::combat::Team;
use qf_sim::entities::DynamicModelView;

fn snapshot() -> SessionSnapshot {
    SessionSnapshot {
        gametype: GametypeKind::Freeplay,
        match_state: "playing".into(),
        is_ready: false,
        can_ready: false,
        spectator_mode: None,
        chase_target: None,
        chase_target_name: None,
        chase_team: None,
        team_counts: (2, 0),
        local_slot: 0,
        local_team: Team::Alpha,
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
        team_alive_counts: (2, 0),
        team_choice: TeamChoice::Alpha,
        bomb_hud: None,
        loadout: None,
    }
}

fn player(slot: usize, origin: Vec3, local: bool) -> SessionPlayer {
    SessionPlayer {
        slot,
        name: format!("PLAYER {slot}"),
        team: Team::Alpha,
        origin,
        yaw: 90.0,
        pitch: 0.0,
        alive: true,
        is_local: local,
    }
}

fn network_player(slot: u8, carrier: bool) -> NetPlayerView {
    NetPlayerView {
        slot,
        is_bot: false,
        is_carrier: carrier,
        firing_laser: false,
        teleport_seq: 0,
        velocity: Vec3::ZERO,
        health: 100,
        armor: 0,
        inventory: None,
    }
}

fn empty_static_assets() -> Arc<[AssetReference]> {
    Arc::from(Vec::<AssetReference>::new())
}

#[test]
fn screenshot_projection_preserves_dynamic_skin_and_never_materializes_redacted_players() {
    let mut snapshot = snapshot();
    let visible_pose = Vec3::new(20.0, 30.0, 40.0);
    snapshot.players = vec![player(0, Vec3::ZERO, true), player(2, visible_pose, false)];
    snapshot.dynamic_models.push(DynamicModelView {
        id: 17,
        origin: Vec3::new(5.0, 6.0, 7.0),
        yaw_degrees: 30.0,
        models: vec![EntityModelReference {
            model: "models/test/item.md3".into(),
            attach_to_tag: None,
            animated: false,
        }],
        skin: Some("models/test/blue.skin".into()),
    });

    // Slot 3 has roster metadata but no materialized pose, as when its pose is redacted.
    let world = project_screenshot_world(
        &snapshot,
        &[network_player(2, true), network_player(3, true)],
        empty_static_assets(),
        &[(4, false), (8, true)],
        |_| GridLight::default(),
    );

    assert_eq!(world.dynamic_props[0].stable_id, 17);
    assert_eq!(
        world.dynamic_props[0].skin.as_deref(),
        Some("models/test/blue.skin")
    );
    assert_eq!(world.dynamic_props[1].stable_id, 0x4000_0000 | 2);
    assert_eq!(world.dynamic_props[1].origin, visible_pose);
    assert_eq!(world.dynamic_props[2].stable_id, 0x5000_0000 | 2);
    assert!(
        world
            .dynamic_props
            .iter()
            .all(|prop| prop.stable_id != (0x4000_0000 | 3) && prop.stable_id != (0x5000_0000 | 3))
    );
    assert!(
        world
            .dynamic_props
            .iter()
            .all(|prop| prop.origin != Vec3::ZERO)
    );
}

#[test]
fn screenshot_projection_retains_full_authoritative_visibility_baseline() {
    let snapshot = snapshot();
    let baseline = [(2, false), (7, true), (15, false)];

    let world = project_screenshot_world(&snapshot, &[], empty_static_assets(), &baseline, |_| {
        GridLight::default()
    });

    assert_eq!(world.visibility, baseline.to_vec());
    assert!(world.visibility.contains(&(15, false)));
}
