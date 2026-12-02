//! The gametype is not tied to wbomb1: it plays on a hand-made map with a different
//! layout (one site, no capture trigger, no explosion targets besides one blast).

mod common;

use std::sync::Arc;

use common::Harness;
use qf_content::bsp::entities::Entity;
use qf_game::{BOMB_SCRIPT, GameHost};
use qf_math::Vec3;
use qf_sim::combat::Team;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::value::Value;

/// Infinite floor at z = 0.
struct Floor;

impl PmoveWorld for Floor {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        let _ = maxs;
        let (from, to) = (start[2] + mins[2], end[2] + mins[2]);
        let mut trace = PmTrace::miss(end);
        if from < 0.0 {
            trace.start_solid = true;
            trace.fraction = 0.0;
            trace.end_position = start;
        } else if to < 0.0 {
            let fraction = from / (from - to);
            trace.fraction = fraction;
            trace.plane_normal = Vec3::Z;
            trace.end_position = start.lerp(end, fraction);
        }
        trace
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        u32::from(point[2] < 0.0)
    }
}

fn entity(pairs: &[(&str, &str)]) -> Entity {
    Entity {
        properties: pairs
            .iter()
            .map(|(k, v)| (k.to_string(), v.to_string()))
            .collect(),
    }
}

fn host(entities: &[Entity]) -> GameHost {
    GameHost::new(BOMB_SCRIPT, Arc::new(Floor), entities, &[], None, 5).unwrap()
}

fn map() -> Vec<Entity> {
    vec![
        entity(&[
            ("classname", "team_CTF_betaspawn"),
            ("origin", "0 0 24"),
            ("angle", "90"),
        ]),
        entity(&[
            ("classname", "team_CTF_alphaspawn"),
            ("origin", "1000 0 24"),
        ]),
        entity(&[
            ("classname", "misc_capture_area_indicator"),
            ("origin", "200 0 100"),
            ("target", "boom"),
        ]),
        entity(&[
            ("classname", "target_explosion"),
            ("targetname", "boom"),
            ("origin", "200 0 50"),
            ("radius", "300"),
            ("dmg", "150"),
            ("delay", "0.2"),
        ]),
    ]
}

fn harness(entities: &[Entity]) -> Harness {
    let mut host = host(entities);
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Beta).unwrap();
    host.start_match().unwrap();
    Harness::new(host, 2)
}

fn hud_bool(host: &mut GameHost, id: usize, key: &str) -> bool {
    match host.hud(id).unwrap().get(key) {
        Some(Value::Bool(value)) => *value,
        other => panic!("HUD {key} is {other:?}"),
    }
}

#[test]
fn host_starts_unlocked_in_warmup() {
    let mut host = host(&map());
    let alpha = host.add_player(Team::Alpha).unwrap();
    assert!(
        !host.movement_locked(),
        "warmup movement must remain unlocked"
    );
    assert_eq!(
        host.hud(alpha).unwrap().get("match_state"),
        Some(&Value::Str("warmup".into()))
    );
}

#[test]
fn spectator_join_is_ghosted_and_warmup_alpha_spawns_with_practice_and_suicide() {
    let mut host = host(&map());
    let spectator = host.add_player(Team::Spectator).unwrap();
    assert!(!host.player(spectator).alive);
    assert!(host.noclip(spectator));
    assert!(hud_bool(&mut host, spectator, "spectating"));
    assert!(!hud_bool(&mut host, spectator, "can_shoot"));

    let alpha = host.add_player(Team::Alpha).unwrap();
    assert!(host.player(alpha).alive);
    assert!(!host.noclip(alpha));
    assert!(hud_bool(&mut host, alpha, "can_shoot"));

    assert!(host.command(alpha, "primary", "lg eb").unwrap());
    let names: Vec<_> = host
        .player(alpha)
        .inventory
        .owned()
        .map(|(weapon, _)| weapon.def().name)
        .collect();
    assert!(names.contains(&"lasergun"));

    assert!(host.command(alpha, "suicide", "").unwrap());
    assert!(host.player(alpha).alive);
    assert_eq!(host.player(alpha).health, 100.0);
}

#[test]
fn ready_moves_to_countdown_pre_and_round_and_notready_aborts() {
    let mut host = host(&map());
    let alpha = host.add_player(Team::Alpha).unwrap();
    assert!(hud_bool(&mut host, alpha, "can_shoot"));

    assert!(host.command(alpha, "ready", "").unwrap());
    assert_eq!(
        host.hud(alpha).unwrap().get("match_state"),
        Some(&Value::Str("countdown".into()))
    );
    assert!(!hud_bool(&mut host, alpha, "can_shoot"));

    assert!(host.command(alpha, "notready", "").unwrap());
    assert_eq!(
        host.hud(alpha).unwrap().get("match_state"),
        Some(&Value::Str("warmup".into()))
    );
    assert!(!host.movement_locked());

    assert!(host.command(alpha, "ready", "").unwrap());
    let mut h = Harness::new(host, 1);
    h.run_until(20_000, |h| h.hud_text(alpha, "match_state") == "playing");
    assert_eq!(h.hud_text(alpha, "match_state"), "playing");
    assert_eq!(h.round_state(), "pre");
    assert!(!hud_bool(&mut h.host, alpha, "can_shoot"));

    h.run_until(20_000, |h| h.round_state() == "round");
    assert!(hud_bool(&mut h.host, alpha, "can_shoot"));
}

#[test]
fn switching_to_spectator_drops_a_live_round_bomb() {
    let mut h = harness(&map());
    h.start_round();
    assert!(h.host.hud(0).unwrap().get("carrying") == Some(&Value::Bool(true)));

    h.host.change_team(0, Team::Spectator).unwrap();
    assert_eq!(h.bomb_state(), "dropped");
    assert!(h.host.noclip(0));
    assert!(!h.host.player(0).alive);
    assert!(hud_bool(&mut h.host, 0, "spectating"));
}

#[test]
fn carrier_preference_updates_hud_and_bomb_selection() {
    let mut host = host(&map());
    let alpha_off = host.add_player(Team::Alpha).unwrap();
    let alpha_on = host.add_player(Team::Alpha).unwrap();
    let _beta = host.add_player(Team::Beta).unwrap();

    assert!(host.command(alpha_off, "carrier", "off").unwrap());
    assert!(!hud_bool(&mut host, alpha_off, "carrier_pref"));
    assert!(host.command(alpha_off, "carrier", "on").unwrap());
    assert!(hud_bool(&mut host, alpha_off, "carrier_pref"));

    assert!(host.command(alpha_off, "carrier", "0").unwrap());
    assert!(!hud_bool(&mut host, alpha_off, "carrier_pref"));

    host.start_match().unwrap();
    let mut h = Harness::new(host, 3);
    h.start_round();
    assert!(h.host.hud(alpha_on).unwrap().get("carrying") == Some(&Value::Bool(true)));
}
#[test]
fn plants_by_proximity_and_the_bomb_wins_the_round() {
    let mut h = harness(&map());
    h.start_round();
    let spawn = h.spawn_of(0);
    assert_eq!(
        spawn,
        Vec3::new(0.0, 0.0, 24.0),
        "attackers use the betaspawn entities"
    );
    h.held = vec![Some(Vec3::new(300.0, 0.0, 24.0)), Some(h.spawn_of(1))];
    h.run_until(2_000, |h| h.bomb_state() == "planting");
    h.run_until(6_000, |h| h.bomb_state() == "armed");
    h.run_until(40_000, |h| h.bomb_state() == "exploded");
    assert_eq!(h.round_won(), Some((0, "bomb_exploded".into())));
    assert!(!h.host.player(0).alive, "the planter stood in the blast");
    assert!(
        !h.host.player(1).alive,
        "an open-air blast reaches the defender too"
    );
}

#[test]
fn bomb_script_synchronizes_dynamic_world_model() {
    use qf_content::assets::paths::models;

    let mut h = harness(&map());
    h.start_round();
    assert!(
        h.host.dynamic_models().is_empty(),
        "carried bomb is not a world model"
    );

    h.held[0] = Some(Vec3::new(300.0, 0.0, 24.0));
    h.held[1] = Some(h.spawn_of(1));
    h.run_until(2_000, |h| h.bomb_state() == "planting");
    let model = h.host.dynamic_models();
    assert_eq!(model.len(), 1);
    assert_eq!(model[0].id, 0);
    assert_eq!(model[0].models[0].model, models::BOMB);

    h.run_until(6_000, |h| h.bomb_state() == "armed");
    assert_eq!(
        h.host.dynamic_models()[0].models[0].model,
        models::BOMB_ACTIVE
    );

    h.run_until(40_000, |h| h.bomb_state() == "exploded");
    assert!(h.host.dynamic_models().is_empty());

    let mut dropped = harness(&map());
    dropped.start_round();
    dropped.host.command(0, "drop", "").unwrap();
    assert_eq!(
        dropped.host.dynamic_models()[0].models[0].model,
        models::BOMB
    );
}
#[test]
fn rejects_maps_missing_the_objective() {
    let mut entities = map();
    entities.retain(|e| e.get("classname") != Some("misc_capture_area_indicator"));
    let result = GameHost::new(BOMB_SCRIPT, Arc::new(Floor), &entities, &[], None, 5);
    let error = result.expect_err("no bomb site").to_string();
    assert!(error.contains("misc_capture_area_indicator"), "{error}");
}

#[test]
fn moving_too_fast_prevents_planting() {
    let mut h = harness(&map());
    h.start_round();
    for _ in 0..200 {
        h.host.set_player_motion(
            0,
            Vec3::new(300.0, 0.0, 24.0),
            Vec3::new(500.0, 0.0, 0.0),
            0.0,
            0.0,
        );
        h.host.tick().unwrap();
        h.events.extend(h.host.take_events());
    }
    assert_eq!(h.bomb_state(), "carried");
}

#[test]
fn drop_command_tosses_the_bomb_and_a_teammate_can_pick_it_up_after_the_delay() {
    let mut h = harness(&map());
    h.start_round();
    h.held = vec![
        Some(Vec3::new(-900.0, 0.0, 24.0)),
        Some(Vec3::new(1000.0, 0.0, 24.0)),
    ];
    h.tick();
    assert!(h.host.command(0, "drop", "").unwrap());
    h.run_until(2_000, |h| h.bomb_state() == "dropped");
    let at = h.find("bomb_dropped")[0].vec3("origin").unwrap();
    h.held[0] = Some(Vec3::new(at[0] + 183.0, at[1], 24.0));
    h.run_until(3_000, |h| h.bomb_state() == "carried");
    assert_eq!(h.find("bomb_picked_up").len(), 1);
}

#[test]
fn team_damage_in_spawn_protection_is_reflected() {
    let mut host = host(&map());
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Beta).unwrap();
    host.start_match().unwrap();
    let mut h = Harness::new(host, 3);
    h.start_round();
    h.host.damage(1, Some(0), 40.0).unwrap();
    h.tick();
    assert_eq!(h.host.player(1).health, 100.0, "victim untouched");
    assert!(h.host.player(0).health < 100.0, "attacker punished");
    assert_eq!(h.find("punished").len(), 1);
}

#[test]
fn loadout_commands_validate_choices() {
    let mut h = harness(&map());
    h.run_until(20_000, |h| h.hud_text(0, "match_state") == "playing");
    assert!(h.host.command(0, "primary", "lg eb").unwrap());
    assert!(!h.host.command(0, "primary", "lg lg").unwrap());
    assert!(!h.host.command(0, "primary", "lg pg").unwrap());
    assert!(h.host.command(0, "secondary", "rg").unwrap());
    assert!(!h.host.command(0, "secondary", "rl").unwrap());
    let weapons: Vec<_> = h.host.player(0).inventory.owned().collect();
    let weapons: Vec<(&str, u32)> = weapons
        .iter()
        .map(|(weapon, ammo)| (weapon.def().name, *ammo))
        .collect();
    let names: Vec<&str> = weapons.iter().map(|(n, _)| *n).collect();
    assert_eq!(names, ["gunblade", "riotgun", "lasergun", "electrobolt"]);
    assert_eq!(weapons[2].1, 180);
}

#[test]
fn script_swap_rule_matches_legacy() {
    let mut engine = rhai::Engine::new();
    engine.set_max_expr_depths(64, 64);
    let ast = engine.compile(BOMB_SCRIPT).unwrap();
    let swap = |round: i64, limit: i64| -> bool {
        engine
            .call_fn(&mut rhai::Scope::new(), &ast, "swap_roles", (round, limit))
            .unwrap()
    };
    assert!(!swap(0, 16));
    assert!(swap(15, 16));
    assert!(!swap(16, 16));
    assert!(swap(30, 16));
    assert!(swap(0, 0));
    assert!(swap(0, 1));
}

mod replay {
    use super::*;
    use qf_game::replay::{GameLog, Op, Recorder, ReplayError};

    pub fn record() -> GameLog {
        let mut r = Recorder::new(host(&map()), BOMB_SCRIPT, 5, 50);
        r.input(Op::Join(Team::Alpha)).unwrap();
        r.input(Op::Join(Team::Beta)).unwrap();
        r.input(Op::StartMatch).unwrap();
        for tick in 0..6_000 {
            let carrier = if tick > 2_600 {
                Vec3::new(300.0, 0.0, 24.0)
            } else {
                Vec3::new(0.0, 0.0, 24.0)
            };
            for (id, origin) in [(0, carrier), (1, Vec3::new(1000.0, 0.0, 24.0))] {
                r.input(Op::Motion {
                    id,
                    origin,
                    velocity: Vec3::ZERO,
                    yaw: 0.0,
                    pitch: 0.0,
                })
                .unwrap();
            }
            if tick == 2_700 {
                r.input(Op::Command {
                    id: 1,
                    name: "drop".into(),
                    args: String::new(),
                })
                .unwrap();
            }
            r.input(Op::Tick).unwrap();
        }
        r.finish().unwrap()
    }

    fn replay(log: &GameLog) -> Result<(), ReplayError> {
        log.replay(&mut host(&map()), BOMB_SCRIPT)
    }

    #[test]
    fn a_recorded_round_replays_to_the_same_checkpoints() {
        let log = record();
        assert_eq!(log.checkpoints.len(), 120);
        replay(&log).unwrap();
        let reparsed = GameLog::from_text(&log.to_text()).unwrap();
        assert_eq!(reparsed, log);
        replay(&reparsed).unwrap();
    }

    #[test]
    fn a_changed_input_diverges_at_a_checkpoint() {
        let mut log = record();
        for op in &mut log.ops {
            if let Op::Motion { origin, .. } = op
                && origin[0] == 300.0
            {
                origin[0] = -900.0;
            }
        }
        assert!(matches!(replay(&log), Err(ReplayError::Diverged { .. })));
    }

    #[test]
    fn a_different_script_is_rejected() {
        let log = record();
        let error = log.replay(&mut host(&map()), "// other").unwrap_err();
        assert!(matches!(error, ReplayError::ScriptMismatch { .. }));
    }
}

#[test]
fn golden_checkpoint_hashes_are_platform_independent() {
    let log = replay::record();
    let identical = replay::record();
    assert_eq!(
        log.checkpoints, identical.checkpoints,
        "identical runs must have identical checkpoints"
    );
    let sample: Vec<u64> = [0, 59, 119].iter().map(|&i| log.checkpoints[i].1).collect();
    assert_eq!(sample, GOLDEN);
}

// ECS-unified clock/RNG and canonical state hash.
const GOLDEN: [u64; 3] = [0x16ffae111fe3f198, 0x3403058cfa863e5c, 0xa031415383e93cb4];
