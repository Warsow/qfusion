mod common;

use common::{Harness, simple_map, test_match, world_models};
use qf_protocol::ServerFlags;
use qf_server::gametype::RhaiGametypeHost;
use qf_server::{ServerConfig, ServerMatch};

fn rules() -> &'static str {
    r#"
        fn spawn_filter() { #{ mode_tag: "sandbox", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { }
    "#
}

#[test]
fn gametype_requires_the_frozen_hook_arities() {
    let missing = r#"fn spawn_filter() { #{} } fn init() {} fn tick(g) {}"#;
    assert!(
        RhaiGametypeHost::compile(missing).is_err(),
        "init without its context parameter is not a valid gametype hook"
    );
    let valid = RhaiGametypeHost::compile(rules()).expect("fixed required hook ABI");
    assert_ne!(valid.script_hash().0, [0; 32]);
}

#[test]
fn eval_and_host_escape_capabilities_are_not_available_to_scripts() {
    let eval_script = r#"
        fn spawn_filter() { #{ mode_tag: "sandbox", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { eval("40 + 2"); }
        fn tick(g) { }
    "#;
    let eval_blocked = match RhaiGametypeHost::compile(eval_script) {
        Err(_) => true,
        Ok(host) => {
            let models = world_models(false);
            let map = simple_map();
            let config = ServerConfig {
                seed: 0,
                max_clients: 4,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            };
            ServerMatch::with_world(
                config,
                std::sync::Arc::new(common::SyntheticWorld::default()),
                std::sync::Arc::new(common::SyntheticModels::from_models(&models)),
                &map,
                &models,
                Box::new(host),
            )
            .is_err()
        }
    };
    assert!(
        eval_blocked,
        "dynamic eval is blocked during compilation or initialization"
    );

    let no_sim_api = r#"
        fn spawn_filter() { #{ mode_tag: "sandbox", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { g.sim_mut(); }
    "#;
    let models = world_models(false);
    let map = simple_map();
    let mut game = test_match(
        no_sim_api,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0,
    );
    assert!(
        game.tick(&[])
            .unwrap_err()
            .to_string()
            .contains("unknown gametype API")
    );
    assert_eq!(
        game.published_tick(),
        0,
        "a host-capability fault does not publish a half-frame"
    );
}

#[test]
fn script_fault_rolls_back_gametype_state_and_does_not_commit_a_tick() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "fault", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { this.count = 0; }
        fn tick(g) { this.count += 1; throw "intentional tick fault"; }
    "#;
    let models = world_models(false);
    let map = simple_map();
    let mut game = test_match(script, &map, &models, common::SyntheticWorld::default(), 11);
    let before = game.state_hash();
    let error = game.tick(&[]).unwrap_err().to_string();
    assert!(error.contains("intentional tick fault"), "{error}");
    assert_eq!(game.published_tick(), 0);
    assert_eq!(
        game.state_hash(),
        before,
        "failed hooks restore this-state and leave simulation time untouched"
    );
}

#[test]
fn read_only_publication_hooks_cannot_mutate_player_authority() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "readonly", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { }
        fn hud(g, id) { g.set_health(id, 1.0); #{} }
    "#;
    let models = world_models(false);
    let map = simple_map();
    let mut game = test_match(script, &map, &models, common::SyntheticWorld::default(), 6);
    game.add_human(
        common::slot_id(0),
        "readonly".to_owned(),
        qf_sim::combat::Team::Alpha,
    )
    .unwrap();
    let error = game.tick(&[]).unwrap_err().to_string();
    assert!(error.contains("read-only hook"), "{error}");
    assert_eq!(
        game.published_tick(),
        0,
        "the failed metadata query leaves the previous frame visible"
    );
}

#[test]
fn only_the_public_with_world_boundary_is_needed_for_test_games() {
    let models = world_models(false);
    let map = simple_map();
    let config = ServerConfig {
        seed: 8,
        max_clients: 4,
        flags: ServerFlags {
            pure: false,
            cheats: false,
            instagib: false,
        },
    };
    let game_type = RhaiGametypeHost::compile(rules()).unwrap();
    let game = ServerMatch::with_world(
        config,
        std::sync::Arc::new(common::SyntheticWorld::default()),
        std::sync::Arc::new(common::SyntheticModels::from_models(&models)),
        &map,
        &models,
        Box::new(game_type),
    )
    .unwrap();
    let mut h = Harness::new(game);
    assert_eq!(h.game.published_tick(), 0);
    h.tick();
    assert_eq!(h.game.published_tick(), 1);
}
