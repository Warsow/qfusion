mod common;

use common::{Harness, bomb_map, test_match, world_models};
use qf_math::Vec3;
use qf_protocol::{ServerFlags, SlotId};
use qf_server::{
    ServerConfig, ServerMatch, ServerResult,
    bot::{BotContext, BotDecision, BotProgram, RhaiBotHost},
    gametype::{BOMB_SCRIPT, RhaiGametypeHost, ScriptValue},
};
use qf_sim::{
    combat::{PlayerInput, Team},
    movement::walk::WalkCommand,
};
use std::sync::{Arc, Mutex};

fn point(x: f32, y: f32, z: f32) -> Vec3 {
    Vec3::new(x, y, z)
}

const OBSERVER_BOT: &str = r#"
    fn init_bot(b) { }
    fn tick_bot(b) {
        if b.visible_enemies().len() > 0 {
            b.command("ready", "");
        }
    }
"#;

fn visibility_run(wall: bool) -> bool {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let world = if wall {
        common::SyntheticWorld::with_wall(point(480.0, -100.0, 0.0), point(520.0, 100.0, 180.0))
    } else {
        common::SyntheticWorld::default()
    };
    let mut h = Harness::new(test_match(BOMB_SCRIPT, &map, &models, world, 44));
    h.add_bot(
        0,
        "observer",
        Box::new(RhaiBotHost::compile(OBSERVER_BOT).unwrap()),
    );
    h.add_human(1, "enemy", Team::Beta);
    h.tick();
    h.ticks(4);
    h.local(0).is_ready
}

const SAVED_BOMB_ORIGIN_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "saved-origin", team_based: true, spawn_pickups: false, max_players_in_team: 5 } }
fn init(g) { this.saved_pos = [1_000.0, 0.0, 24.0]; }
fn tick(g) { this.saved_pos = g.origin(0); }
fn on_player_joined(g, id) {
    if id == 0 {
        g.set_team(id, 1);
        g.spawn_at(id, [1_000.0, 0.0, 24.0], 180.0);
    } else {
        g.set_team(id, 0);
        g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
    }
}
fn hud(g, id) {
    #{ gametype: "bomb", match_state: "playing", round_state: "round", bomb: "dropped",
       bomb_carrier: 0, bomb_origin: this.saved_pos, can_shoot: false }
}
"#;

#[derive(Default)]
struct BombOriginProbe {
    exposed: Arc<Mutex<Vec<bool>>>,
}

impl BombOriginProbe {
    fn observe(&self, b: &mut BotContext<'_>) -> ServerResult<()> {
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("HUD observation must be a map")
        };
        self.exposed
            .lock()
            .unwrap()
            .push(hud.contains_key("bomb_origin"));
        Ok(())
    }
}

impl BotProgram for BombOriginProbe {
    fn init_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<()> {
        self.observe(b)
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        self.observe(b)?;
        Ok(BotDecision::neutral())
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

#[test]
fn bot_cannot_receive_occluded_position_from_saved_fake_dropped_bomb() {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let world =
        common::SyntheticWorld::with_wall(point(480.0, -100.0, 0.0), point(520.0, 100.0, 180.0));
    let exposed = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        SAVED_BOMB_ORIGIN_SCRIPT,
        &map,
        &models,
        world,
        0xA51,
    ));
    h.add_human(0, "occluded-opponent", Team::Beta);
    h.add_bot(
        1,
        "observer",
        Box::new(BombOriginProbe {
            exposed: exposed.clone(),
        }),
    );
    h.tick();
    h.ticks(3);

    assert_eq!(h.bomb_hud(1).bomb, "dropped");
    assert!(h.bomb_hud(1).bomb_origin.is_none());
    let exposed = exposed.lock().unwrap();
    assert!(!exposed.is_empty());
    assert!(
        exposed.iter().all(|value| !value),
        "bot HUD snapshots must strip an occluded opponent position stored as a fake dropped bomb"
    );
}

#[test]
fn removed_hud_viewer_selector_is_reported_as_unknown_api() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "unknown-viewer", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { }
        fn hud(g, id) { g.set_hud_viewer(0); #{} }
    "#;
    let mut h = Harness::new(test_match(
        script,
        &common::simple_map(),
        &world_models(false),
        common::SyntheticWorld::default(),
        0xA52,
    ));
    h.add_human(0, "player", Team::Alpha);
    let error = h.game.tick(&[]).expect_err("removed API call must fail");
    assert!(
        error
            .to_string()
            .contains("unknown gametype API `g.set_hud_viewer`"),
        "unexpected error: {error}"
    );
}

#[test]
fn recipient_queries_and_option_output_close_saved_wall_probe_channels() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "option-wall", team_based: true, spawn_pickups: false, max_players_in_team: 5 } }
        fn init(g) { this.saved = [0.0, 0.0, 0.0]; }
        fn tick(g) { this.saved = g.origin(0); }
        fn options_schema(g) {
            [#{ id: "probe", label: "Probe", command: "probe", kind: "single", count: 1,
                choices: [#{ value: "ok", label: "OK" }, #{ value: "leaked", label: "Leaked" }] }]
        }
        fn option_values(g, id) {
            let direct = g.origin(0)[0];
            let radius = g.players_in_los_radius([1000.0, 0.0, 24.0], 8.0, -1).len();
            let forward = g.forward(0);
            let redacted = direct == 0.0 && radius == 0 && forward[0] == 0.0 && forward[1] == 0.0 && forward[2] == 0.0;
            #{ probe: if redacted { "ok" } else { "leaked" }, direct: direct.to_string(),
               radius: radius.to_string(), forward: forward.to_string(), saved: this.saved[0].to_string() }
        }
        fn on_player_joined(g, id) {
            if id == 0 {
                g.set_team(id, 1);
                g.spawn_at(id, [1_000.0, 0.0, 24.0], 180.0);
                g.set_health(id, 73.0);
                g.set_armor(id, 41.0);
                g.set_stat(id, "leak", 9);
            } else {
                g.set_team(id, 0);
                g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
            }
        }
    "#;
    let world =
        common::SyntheticWorld::with_wall(point(480.0, -100.0, 0.0), point(520.0, 100.0, 180.0));
    let mut h = Harness::new(test_match(
        script,
        &common::simple_map(),
        &world_models(false),
        world,
        0xA53,
    ));
    h.add_human(0, "opponent", Team::Beta);
    h.add_human(1, "recipient", Team::Alpha);
    h.tick();

    assert_eq!(h.game.options_schema().unwrap().len(), 1);
    assert_eq!(
        h.game.option_values(SlotId::new(1).unwrap()).unwrap(),
        vec![("probe".to_owned(), "ok".to_owned())],
        "recipient queries stay redacted and undeclared saved/spatial strings are stripped"
    );

    for spatial_api in ["origin", "velocity", "forward", "players_in_los_radius"] {
        let args = if spatial_api == "players_in_los_radius" {
            "[0.0, 0.0, 24.0], 8.0, -1"
        } else {
            "0"
        };
        let restricted = script.replace(
            "fn options_schema(g) {",
            &format!("fn options_schema(g) {{ g.{spatial_api}({args});"),
        );
        let game_type = RhaiGametypeHost::compile(&restricted).expect("valid probe syntax");
        let collision_world: Arc<dyn qf_server::GameWorld> =
            Arc::new(common::SyntheticWorld::with_wall(
                point(480.0, -100.0, 0.0),
                point(520.0, 100.0, 180.0),
            ));
        let brush_models: Arc<dyn qf_server::GameModels> =
            Arc::new(common::SyntheticModels::from_models(&world_models(false)));
        let error = ServerMatch::with_world(
            ServerConfig {
                seed: 0xA54,
                max_clients: 8,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            collision_world,
            brush_models,
            &common::simple_map(),
            &world_models(false),
            Box::new(game_type),
        )
        .err()
        .expect("schema spatial access must fail during init-time freezing");
        assert!(error.to_string().contains("spatially restricted hook"));
    }
}
#[test]
fn bot_uses_strict_center_los_even_when_wire_hull_peeks_around_cover() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "wire-bot-separation", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { this.ready = false; g.set_movement_locked(false); }
        fn tick(g) { }
        fn on_player_joined(g, id) {
            if id == 1 {
                g.set_team(id, 1);
                g.spawn_at(id, [800.0, 0.0, 24.0], 180.0);
            } else {
                g.set_team(id, 0);
                g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
            }
        }
        fn on_command(g, id, name, args) {
            if name == "ready" { this.ready = true; return true; }
            false
        }
        fn hud(g, id) { #{ gametype: "freeplay", match_state: "playing", round_state: "round", ready: this.ready, can_shoot: false } }
    "#;
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(800.0, 0.0, 24.0)],
        point(0.0, 500.0, 24.0),
        false,
    );
    let world =
        common::SyntheticWorld::with_wall(point(400.0, -100.0, 0.0), point(450.0, 2.0, 180.0));
    let mut h = Harness::new(test_match(script, &map, &world_models(false), world, 0xA63));
    h.add_bot(
        0,
        "strict-observer",
        Box::new(RhaiBotHost::compile(OBSERVER_BOT).unwrap()),
    );
    h.add_human(1, "partial-peek", Team::Beta);
    h.tick();
    h.ticks(4);

    let viewer_roster = h
        .frame()
        .roster_views
        .as_slice()
        .to_vec()
        .into_iter()
        .find(|(slot, _)| slot.as_u8() == 0)
        .unwrap()
        .1;
    let enemy = viewer_roster
        .iter()
        .find(|entry| entry.slot.as_u8() == 1)
        .unwrap();
    assert!(
        enemy.pose.is_some(),
        "the directed wire roster may reveal a genuinely visible hull point"
    );
    assert!(
        matches!(
            enemy.pose.as_ref().unwrap().inventory,
            qf_protocol::InventoryWire::Absent
        ),
        "a wire peek never authorizes enemy inventory"
    );
    assert!(
        !h.local(0).is_ready,
        "bot enemy observations remain strict center-eye LOS"
    );
}
#[test]
fn bot_visible_enemy_observation_respects_static_wall_occlusion() {
    assert!(
        visibility_run(false),
        "an unobstructed opponent is script-visible"
    );
    assert!(
        !visibility_run(true),
        "the same opponent behind a world wall is not exposed"
    );
}

#[test]
fn bot_operation_budget_failure_rolls_back_the_whole_staged_decision() {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let looping_bot = r#"
        fn init_bot(b) { }
        fn tick_bot(b) {
            b.set_move(1.0, 0.0, 0.0, false, false);
            b.set_fire(true);
            b.command("join", "beta");
            let i = 0;
            while true { i += 1; }
        }
    "#;
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        5,
    ));
    h.add_bot(
        0,
        "bounded",
        Box::new(RhaiBotHost::compile(looping_bot).unwrap()),
    );
    h.add_human(1, "opponent", Team::Beta);
    h.tick();
    let initial = h.roster(0).pose.unwrap().origin;
    h.ticks(10);
    assert!(
        !h.events.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player: 0, .. })
        )),
        "staged fire is discarded with the over-budget decision"
    );

    assert_eq!(
        h.roster(0).team,
        Team::Alpha,
        "queued join command is discarded when the operation budget is exhausted"
    );
    assert_eq!(
        h.roster(0).pose.unwrap().origin,
        initial,
        "staged movement is discarded together with the command and fire request"
    );
}

#[test]
fn bot_reload_is_atomic_and_reload_hook_commands_are_discarded() {
    let original = r#"
        fn init_bot(b) { }
        fn tick_bot(b) { }
    "#;
    let replacement = r#"
        fn init_bot(b) { }
        fn on_reload(b, old_version) { this.reload_seen = old_version; b.command("join", "beta"); }
        fn tick_bot(b) { if this.reload_seen == 4 { b.command("ready", ""); } }
    "#;
    let mut bot = RhaiBotHost::compile(original).unwrap();
    let before = bot.state_hash();
    assert!(
        bot.reload("fn tick_bot(b) {}", 3).is_err(),
        "missing required init hook rejects candidate source"
    );
    assert_eq!(
        bot.state_hash(),
        before,
        "failed candidate reload preserves the active program"
    );
    bot.reload(replacement, 4).unwrap();

    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        8,
    ));
    h.add_bot(0, "reloaded", Box::new(bot));
    h.add_human(1, "enemy", Team::Beta);
    h.tick();
    h.ticks(4);
    assert!(
        h.local(0).is_ready,
        "the reloaded hook executes and the next tick observes its state"
    );
    assert_eq!(
        h.roster(0).team,
        Team::Alpha,
        "on_reload cannot leak a queued command into match state"
    );
}

#[test]
fn adding_bot_does_not_advance_gametype_or_weapon_random_streams() {
    const RNG_GAME: &str = r#"
        fn spawn_filter() { #{ mode_tag: "rng", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { g.emit("announcement", #{ text: g.rand(1_000_000).to_string() }); }
        fn hud(g, id) { #{ can_shoot: true } }
        fn on_player_joined(g, id) {
            let origin = if id == 0 { [0.0, 0.0, 24.0] } else { [1_000.0, 1_000.0, 24.0] };
            g.spawn_at(id, origin, 0.0);
            if id == 0 {
                g.give_weapon(id, "rg", 100);
                g.select_weapon(id, "rg");
            }
        }
    "#;
    let random_bot = r#"
        fn init_bot(b) { }
        fn tick_bot(b) { b.rand(1_000_000); }
    "#;

    let run = |with_bot: bool| -> (Vec<String>, Vec<qf_sim::combat::WeaponEvent>) {
        let map = common::simple_map();
        let models = world_models(false);
        let mut h = Harness::new(test_match(
            RNG_GAME,
            &map,
            &models,
            common::SyntheticWorld::default(),
            0x5151,
        ));
        h.add_human(0, "shooter", Team::Alpha);
        if with_bot {
            h.add_bot(
                1,
                "rng-consumer",
                Box::new(RhaiBotHost::compile(random_bot).unwrap()),
            );
        }
        h.tick();
        for _ in 0..50 {
            h.tick_with(&[(
                0,
                WalkCommand::default(),
                PlayerInput {
                    fire: true,
                    ..PlayerInput::default()
                },
            )]);
        }
        let announcements = h
            .events
            .iter()
            .filter_map(common::announcement_text)
            .map(str::to_owned)
            .collect();
        let weapon_events = h
            .events
            .iter()
            .filter_map(|event| match event {
                qf_protocol::NetGameEvent::Weapon(event) => Some(event.clone()),
                _ => None,
            })
            .collect();
        (announcements, weapon_events)
    };

    let human_only = run(false);
    let with_bot = run(true);
    assert!(
        human_only.1.iter().any(|event| matches!(
            event,
            qf_sim::combat::WeaponEvent::Fired {
                player: 0,
                weapon: qf_sim::combat::WeaponId::Riotgun,
                ..
            }
        )),
        "at least one Riotgun shot makes the RNG comparison meaningful"
    );
    assert_eq!(
        human_only.0, with_bot.0,
        "gametype RNG uses its own substream"
    );
    assert_eq!(
        human_only.1, with_bot.1,
        "bot RNG consumption must not perturb human weapon spread or events"
    );
}

#[derive(Clone, Debug)]
struct ObjectiveObservation {
    labels: Vec<String>,
    visible_enemies: bool,
    transformed_alias: bool,
}

struct ObjectiveProbeBot {
    observations: Arc<Mutex<Vec<ObjectiveObservation>>>,
}

impl ObjectiveProbeBot {
    fn observe(&self, b: &mut BotContext<'_>) -> ServerResult<()> {
        let ScriptValue::Array(objectives) = b.call("objectives", &[])? else {
            panic!("objective observation must be an array")
        };
        let labels = objectives
            .iter()
            .filter_map(|objective| {
                let ScriptValue::Map(fields) = objective else {
                    return None;
                };
                match fields.get("label") {
                    Some(ScriptValue::String(label)) => Some(label.clone()),
                    _ => None,
                }
            })
            .collect();
        let transformed_alias = objectives.iter().any(|objective| {
            let ScriptValue::Map(fields) = objective else {
                return false;
            };
            if fields.get("label") != Some(&ScriptValue::String("A".into())) {
                return false;
            }
            let Some(ScriptValue::Array(origin)) = fields.get("origin") else {
                return false;
            };
            matches!(origin.first(), Some(ScriptValue::Float(x)) if *x > 64.0)
                || matches!(origin.first(), Some(ScriptValue::Int(x)) if *x > 64)
        });
        let ScriptValue::Array(enemies) = b.call("visible_enemies", &[])? else {
            panic!("enemy observation must be an array")
        };
        self.observations
            .lock()
            .unwrap()
            .push(ObjectiveObservation {
                labels,
                visible_enemies: !enemies.is_empty(),
                transformed_alias,
            });
        Ok(())
    }
}

impl BotProgram for ObjectiveProbeBot {
    fn init_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<()> {
        self.observe(b)
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        self.observe(b)?;
        Ok(BotDecision::neutral())
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

#[test]
fn objective_sites_are_init_only_static_and_do_not_hide_bomb_world_models() {
    let script = r#"
fn spawn_filter() {
    #{ mode_tag: "objective_probe", team_based: true, spawn_pickups: false, max_players_in_team: 5 }
}
fn init(g) {
    this.attempt = 0;
    this.alias = ();
    g.register_objective_site("A", [0.0, 0.0, 24.0]);
    g.register_objective_site("GroundProjection", [0.0, 0.0, -16.0]);
    g.set_world_model(0, "models/objects/misc/bomb_centered.md3", [0.0, 0.0, 24.0], 0.0);
    g.set_world_model(1, "models/objects/misc/bomb_centered.md3", [0.0, 0.0, -16.0], 0.0);
}
fn tick(g) {
    this.attempt += 1;
    if this.attempt == 3 {
        let enemy = g.origin(1);
        this.alias = [enemy[0] + 128.0, enemy[1], enemy[2]];
        g.register_objective_site("A", this.alias);
    }
}
fn on_player_joined(g, id) {
    if id == 0 {
        g.set_team(id, 0);
        g.spawn_at(id, [-1000.0, 0.0, 24.0], 0.0);
    } else {
        g.set_team(id, 1);
        g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
    }
}
fn hud(g, id) { #{ can_shoot: false } }
fn public_objectives(g, id) {
    let a_origin = [0.0, 0.0, 24.0];
    if this.alias != () {
        a_origin = this.alias;
    }
    [
        #{ kind: "bomb_site", label: "A", origin: a_origin },
        #{ kind: "bomb_site", label: "GroundProjection", origin: [0.0, 0.0, -16.0] }
    ]
}
"#;
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(-1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let world =
        common::SyntheticWorld::with_wall(point(-500.0, -100.0, 0.0), point(-450.0, 100.0, 180.0));
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(script, &map, &models, world, 0x42));
    h.add_human(1, "near-site-enemy", Team::Beta);
    h.add_bot(
        0,
        "objective-observer",
        Box::new(ObjectiveProbeBot {
            observations: observations.clone(),
        }),
    );

    h.game
        .tick(&[])
        .expect("first tick publishes bot observations");
    h.game
        .tick(&[])
        .expect("second tick publishes bot observations");

    let frame = h.frame();
    let bomb_models: Vec<_> = frame
        .replication
        .dynamic_models
        .iter()
        .filter(|model| {
            model.models.iter().any(|reference| {
                reference
                    .model
                    .contains("models/objects/misc/bomb_centered.md3")
            })
        })
        .collect();
    assert!(
        bomb_models.iter().any(|model| model.id == 0),
        "dropped bomb world-model marker remains present"
    );
    assert!(
        bomb_models.iter().any(|model| model.id == 1),
        "planted bomb world-model marker remains present"
    );

    let error = h
        .game
        .tick(&[])
        .expect_err("the gametype tick registration must reject runtime mutation");
    assert!(
        error
            .to_string()
            .contains("allowed only during gametype init"),
        "unexpected tick rejection: {error}"
    );

    let observed = observations.lock().unwrap();
    let Some(observation) = observed
        .iter()
        .find(|observation| observation.labels.iter().any(|label| label == "A"))
    else {
        panic!(
            "no published legitimate objective was observed: {:?}",
            *observed
        )
    };
    assert!(
        observation
            .labels
            .iter()
            .any(|label| label == "GroundProjection")
    );
    assert!(
        !observation.transformed_alias,
        "the rejected tick registration must never publish the transformed player alias"
    );
    assert!(
        !observation.visible_enemies,
        "the opponent near the static site is behind the wall and must stay occluded"
    );
    drop(observed);
}

#[test]
fn objective_site_registration_rejects_arbitrary_init_origin() {
    let script = r#"
fn spawn_filter() {
    #{ mode_tag: "invalid_objective", team_based: false, spawn_pickups: false, max_players_in_team: 0 }
}
fn init(g) {
    g.register_objective_site("RuntimeOnly", [9_999.0, 9_999.0, 9_999.0]);
}
fn tick(g) { }
fn public_objectives(g, id) { [] }
"#;
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(-1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let gametype = RhaiGametypeHost::compile(script).unwrap();
    let result = ServerMatch::with_world(
        ServerConfig {
            seed: 0x42,
            max_clients: 8,
            flags: ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
        },
        std::sync::Arc::new(common::SyntheticWorld::default()),
        std::sync::Arc::new(common::SyntheticModels::from_models(&models)),
        &entities,
        &models,
        Box::new(gametype),
    );
    let error = match result {
        Ok(_) => panic!("arbitrary init origin must reject server construction"),
        Err(error) => error,
    };
    assert!(
        error
            .to_string()
            .contains("not derived from a static catalog entity"),
        "unexpected init provenance rejection: {error}"
    );
}
