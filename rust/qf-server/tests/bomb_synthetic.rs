mod common;

use common::{Harness, bomb_map, entity, model, origin_entity, test_match, walk, world_models};
use qf_math::Vec3;
use qf_protocol::{GametypeHudWire, NetGameEvent};
use qf_server::{
    ServerResult,
    bot::{BotContext, BotDecision, BotProgram},
    gametype::{BOMB_SCRIPT, ScriptValue},
};
use qf_sim::{
    combat::{PlayerInput, Team, WeaponId},
    movement::walk::WalkCommand,
};
use std::{
    collections::BTreeMap,
    sync::{Arc, Mutex},
};

fn point(x: f32, y: f32, z: f32) -> Vec3 {
    Vec3::new(x, y, z)
}

fn bomb_harness(entities: &[qf_content::bsp::entities::Entity], linked_mover: bool) -> Harness {
    let models = world_models(linked_mover);
    let game = test_match(
        BOMB_SCRIPT,
        entities,
        &models,
        common::SyntheticWorld::default(),
        0xB0B,
    );
    Harness::new(game)
}

fn live_round(harness: &mut Harness) {
    harness.start_match();
    harness.run_until(1_400, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });
}

fn announcements(h: &Harness) -> Vec<&str> {
    h.events
        .iter()
        .filter_map(common::announcement_text)
        .collect()
}

#[test]
fn warmup_ready_abort_countdown_and_round_start_are_published() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(900.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let mut h = bomb_harness(&entities, false);
    h.add_human(0, "alpha", Team::Alpha);
    h.add_human(1, "beta", Team::Beta);
    h.tick();

    let warmup = h.bomb_hud(0);
    assert_eq!(warmup.match_state, "warmup");
    assert_eq!(warmup.bomb, "idle");
    assert!(h.local(0).can_ready);

    assert!(h.command(0, "ready", ""));
    h.tick();
    assert_eq!(
        h.bomb_hud(0).match_state,
        "warmup",
        "all active players must be ready"
    );
    assert!(h.command(1, "ready", ""));
    h.tick();
    assert_eq!(h.bomb_hud(0).match_state, "countdown");
    assert!(h.local(0).can_ready);

    assert!(h.command(1, "notready", ""));
    h.tick();
    assert_eq!(
        h.bomb_hud(0).match_state,
        "warmup",
        "notready aborts countdown"
    );

    assert!(h.command(0, "ready", ""));
    h.tick();
    assert!(h.command(1, "ready", ""));
    h.tick();
    assert_eq!(h.bomb_hud(0).match_state, "countdown");
    assert!(!h.local(0).can_shoot);
    h.run_until(1_400, |h| h.bomb_hud(0).round_state == "round");

    let active = h.bomb_hud(0);
    assert_eq!(active.match_state, "playing");
    assert_eq!(active.round_state, "round");
    assert!(active.can_shoot);
    assert_eq!(active.round, 1);
    assert!(announcements(&h).contains(&"round_started"));
}

#[test]
fn bomb_carrier_can_drop_and_another_attacker_can_pick_it_up() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0), point(100.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(-1_000.0, 0.0, 24.0),
        false,
    );
    let mut h = bomb_harness(&entities, false);
    h.add_human(0, "one", Team::Alpha);
    h.add_human(1, "two", Team::Alpha);
    h.add_human(2, "defender", Team::Beta);
    h.tick();
    live_round(&mut h);

    let carrier = [0, 1]
        .into_iter()
        .find(|&slot| h.roster(slot).is_carrier)
        .expect("one attacker carries the bomb");
    let teammate = 1 - carrier;
    assert_eq!(h.bomb_hud(carrier).bomb, "carried");
    assert!(h.command(carrier, "drop", ""));
    h.tick();
    h.run_until(100, |h| h.bomb_hud(carrier).bomb == "dropped");
    assert!(!h.roster(carrier).is_carrier);

    for _ in 0..500 {
        if h.roster(teammate).is_carrier {
            break;
        }
        let bomb = h
            .bomb_hud(teammate)
            .bomb_origin
            .expect("dropped bomb position");
        let origin = h.roster(teammate).pose.unwrap().origin;
        let delta = bomb - origin;
        let yaw = delta[1].atan2(delta[0]).to_degrees();
        h.tick_with(&[(teammate, walk(yaw, 1.0), PlayerInput::default())]);
    }
    assert!(
        h.roster(teammate).is_carrier,
        "teammate eventually reaches and picks up the bomb"
    );
    assert_eq!(h.bomb_hud(teammate).bomb, "carried");
    assert!(announcements(&h).contains(&"bomb_dropped"));
    assert!(announcements(&h).contains(&"bomb_picked_up"));
}

#[test]
fn plant_requires_nearby_site_and_unoccluded_los_then_arms() {
    let entities = bomb_map(
        &[point(350.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let wall =
        common::SyntheticWorld::with_wall(point(160.0, -80.0, 0.0), point(190.0, 80.0, 180.0));
    let models = world_models(false);
    let mut blocked = Harness::new(test_match(BOMB_SCRIPT, &entities, &models, wall, 41));
    blocked.add_human(0, "attacker", Team::Alpha);
    blocked.add_human(1, "defender", Team::Beta);
    blocked.tick();
    live_round(&mut blocked);
    blocked.ticks(80);
    assert_eq!(
        blocked.bomb_hud(0).bomb,
        "carried",
        "a wall between site and carrier blocks planting"
    );

    let clear_map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let mut clear = bomb_harness(&clear_map, false);
    clear.add_human(0, "attacker", Team::Alpha);
    clear.add_human(1, "defender", Team::Beta);
    clear.tick();
    live_round(&mut clear);
    assert_eq!(clear.bomb_hud(0).bomb, "planting");
    clear.run_until(600, |h| h.bomb_hud(0).bomb == "armed");
    assert_eq!(clear.bomb_hud(0).site, "A");
    assert!(announcements(&clear).contains(&"bomb_planted"));
    assert!(announcements(&clear).contains(&"bomb_armed"));
}

#[test]
fn armed_bomb_can_be_defused_by_nearby_los_defender() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(50.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let mut h = bomb_harness(&entities, false);
    h.add_human(0, "attacker", Team::Alpha);
    h.add_human(1, "defender", Team::Beta);
    h.tick();
    live_round(&mut h);
    h.run_until(600, |h| h.bomb_hud(0).bomb == "armed");
    h.run_until(1_000, |h| h.bomb_hud(0).bomb == "defused");
    assert_eq!(h.bomb_hud(0).round_state, "finished");
    assert!(announcements(&h).contains(&"bomb_defused"));
}

#[test]
fn explosion_payload_fires_in_order_destroys_linked_mover_and_round_reset_restores_it() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        true,
    );
    let models = world_models(true);
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        9,
    ));
    h.add_human(0, "attacker", Team::Alpha);
    h.add_human(1, "defender", Team::Beta);
    h.tick();
    live_round(&mut h);
    h.run_until(600, |h| h.bomb_hud(0).bomb == "armed");
    h.run_until(4_000, |h| h.bomb_hud(0).bomb == "exploded");
    h.ticks(3);

    let explosion_index = h
        .events
        .iter()
        .position(|event| matches!(event, NetGameEvent::Explosion { .. }))
        .expect("linked target explosion event");
    let bomb_exploded_index = h
        .events
        .iter()
        .position(|event| common::announcement_text(event) == Some("bomb_exploded"))
        .expect("bomb explosion announcement");
    assert!(
        bomb_exploded_index < explosion_index,
        "primary bomb event precedes delayed linked payload"
    );
    assert!(
        h.frame()
            .replication
            .lump_visibility
            .iter()
            .any(|(lump, visible)| *lump == (entities.len() - 1) as u16 && !visible),
        "linked func_explosive is hidden after its scheduled timer"
    );

    h.run_until(1_000, |h| h.bomb_hud(0).round_state == "pre");
    assert!(
        h.frame()
            .replication
            .lump_visibility
            .iter()
            .any(|(lump, visible)| *lump == (entities.len() - 1) as u16 && *visible),
        "round pre restores destroyed mover visibility"
    );
}

#[test]
fn loadout_commands_replace_weapon_sets_and_ammo_deterministically() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let mut h = bomb_harness(&entities, false);
    h.add_human(0, "loadout", Team::Alpha);
    h.tick();

    let initial = h.local(0).inventory.unwrap();
    assert_eq!(initial.ammo(WeaponId::RocketLauncher), 15);
    assert_eq!(initial.ammo(WeaponId::Electrobolt), 15);
    assert_eq!(initial.ammo(WeaponId::Plasmagun), 140);
    assert!(!initial.infinite_ammo());

    assert!(h.command(0, "primary", "lg eb"));
    assert!(h.command(0, "secondary", "rg"));
    h.tick();
    let updated = h.local(0).inventory.unwrap();
    let owned: Vec<_> = updated.owned().map(|(weapon, _)| weapon).collect();
    assert_eq!(
        owned,
        [
            WeaponId::Gunblade,
            WeaponId::Riotgun,
            WeaponId::Lasergun,
            WeaponId::Electrobolt
        ]
    );
    assert_eq!(updated.ammo(WeaponId::Lasergun), 180);
    assert_eq!(updated.ammo(WeaponId::Riotgun), 15);

    let options = h.game.option_values(common::slot_id(0)).unwrap();
    assert!(options.contains(&("primary".to_owned(), "lg eb".to_owned())));
    assert!(options.contains(&("secondary".to_owned(), "rg".to_owned())));
}

#[test]
fn a_jump_pad_speed_above_the_plant_limit_keeps_the_bomb_carried() {
    let entities = vec![
        entity(&[("classname", "worldspawn"), ("gravity", "850")]),
        common::origin_entity("team_ctf_alphaspawn", point(1_000.0, 0.0, 24.0)),
        common::origin_entity("team_ctf_betaspawn", point(-200.0, 0.0, 24.0)),
        entity(&[
            ("classname", "misc_capture_area_indicator"),
            ("targetname", "site"),
            ("origin", "0 0 24"),
        ]),
        entity(&[
            ("classname", "trigger_capture_area"),
            ("model", "*2"),
            ("target", "site"),
        ]),
        entity(&[
            ("classname", "trigger_push"),
            ("model", "*1"),
            ("angle", "0"),
            ("speed", "50"),
        ]),
    ];
    let mut models = world_models(false);
    models.push(model(point(-32.0, -32.0, -24.0), point(32.0, 32.0, 64.0)));
    models.push(model(point(-16.0, -16.0, -24.0), point(16.0, 16.0, 40.0)));

    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        72,
    ));
    h.add_human(0, "carrier", Team::Alpha);
    h.add_human(1, "defender", Team::Beta);
    h.tick();
    live_round(&mut h);
    assert_eq!(
        h.roster(0).pose.unwrap().origin,
        point(-200.0, 0.0, 24.0),
        "the attacker starts at its mapped spawn, away from the jump pad"
    );

    for _ in 0..80 {
        h.tick_with(&[(0, walk(0.0, 1.0), PlayerInput::default())]);
        if h.events.iter().any(|event| {
            matches!(
                event,
                NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::JumpPad { .. })
            )
        }) {
            break;
        }
    }
    assert!(
        h.events.iter().any(|event| matches!(
            event,
            NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::JumpPad { .. })
        )),
        "the player entered the synthetic high-speed push volume"
    );
    assert!(
        h.roster(0).pose.unwrap().velocity.length() > 400.0,
        "the launch exceeds the plant speed limit"
    );
    h.ticks(20);
    assert_eq!(
        h.bomb_hud(0).bomb,
        "carried",
        "planting is suppressed while carrier speed exceeds 400"
    );
}

#[test]
fn round_state_resets_and_role_swap_keeps_mapped_spawn_pools_through_round_seventeen() {
    let fast_script = BOMB_SCRIPT
        .replace(
            "cvar_float(g, \"g_bomb_roundtime\", 60.0)",
            "cvar_float(g, \"g_bomb_roundtime\", 0.008)",
        )
        .replace(
            "cvar_float(g, \"g_countdown_time\", 5.0)",
            "cvar_float(g, \"g_countdown_time\", 0.008)",
        )
        .replace(
            "now - this.state_since >= 5000",
            "now - this.state_since >= 8",
        )
        .replace(
            "now - this.state_since >= 1500",
            "now - this.state_since >= 8",
        )
        .replace(
            "now - this.state_since >= 3000",
            "now - this.state_since >= 8",
        );
    let attack_spawns = [
        (point(0.0, 0.0, 24.0), 30.0),
        (point(160.0, 0.0, 24.0), 45.0),
    ];
    let defend_spawns = [
        (point(1_000.0, 0.0, 24.0), 90.0),
        (point(1_160.0, 0.0, 24.0), 135.0),
    ];
    let attack_origins: Vec<_> = attack_spawns.iter().map(|(origin, _)| *origin).collect();
    let defend_origins: Vec<_> = defend_spawns.iter().map(|(origin, _)| *origin).collect();
    let mut map = bomb_map(
        &attack_origins,
        &defend_origins,
        point(-1_000.0, 0.0, 24.0),
        false,
    );
    let (mut attack_index, mut defend_index) = (0, 0);
    for spawn in &mut map {
        let classname = spawn
            .properties
            .iter()
            .find(|(key, _)| key.as_str() == "classname")
            .map(|(_, value)| value.as_str());
        if classname == Some("team_ctf_betaspawn") {
            spawn.properties.push((
                "angle".to_owned(),
                attack_spawns[attack_index].1.to_string(),
            ));
            attack_index += 1;
        } else if classname == Some("team_ctf_alphaspawn") {
            spawn.properties.push((
                "angle".to_owned(),
                defend_spawns[defend_index].1.to_string(),
            ));
            defend_index += 1;
        }
    }
    map.push(entity(&[
        ("classname", "trigger_push"),
        ("model", "*1"),
        ("angle", "0"),
        ("speed", "800"),
    ]));
    let mut models = world_models(false);
    models.push(model(
        point(4_968.0, 4_968.0, 468.0),
        point(5_032.0, 5_032.0, 532.0),
    ));
    let world = common::SyntheticWorld::with_wall(
        point(4_940.0, 4_940.0, 440.0),
        point(5_060.0, 5_060.0, 560.0),
    );
    let mut h = Harness::new(test_match(&fast_script, &map, &models, world, 15));
    h.add_human(0, "alpha-one", Team::Alpha);
    h.add_human(1, "alpha-two", Team::Alpha);
    h.add_human(2, "beta-one", Team::Beta);
    h.add_human(3, "beta-two", Team::Beta);
    h.tick();
    h.start_match();
    h.tick();

    for round in 1..=17 {
        h.run_until(100, |h| {
            let hud = h.bomb_hud(0);
            hud.round == round && hud.round_state == "round"
        });
        let hud = h.bomb_hud(0);
        let attacker_team = if hud.attacker {
            Team::Alpha
        } else {
            Team::Beta
        };
        let expected_attacker = if round <= 15 { Team::Alpha } else { Team::Beta };
        assert_eq!(
            attacker_team, expected_attacker,
            "the role swap takes effect at round {round}"
        );

        let mut attacker_origins = Vec::new();
        for (slot, team) in [
            (0, Team::Alpha),
            (1, Team::Alpha),
            (2, Team::Beta),
            (3, Team::Beta),
        ] {
            let player = h.roster(slot);
            assert_eq!(player.team, team);
            let pose = player.pose.expect("active player spawn pose");
            let expected_pool = if team == attacker_team {
                &attack_spawns
            } else {
                &defend_spawns
            };
            let mapped_spawn = expected_pool
                .iter()
                .find(|(origin, _)| *origin == pose.origin)
                .unwrap_or_else(|| {
                    panic!(
                        "round {round}, slot {slot} spawned at {:?}, outside its mapped pool",
                        pose.origin
                    )
                });
            assert!(
                (pose.yaw - mapped_spawn.1).abs() < 0.01,
                "round {round}, slot {slot} keeps the mapped spawn yaw"
            );
            if team == attacker_team {
                assert!(
                    !attacker_origins.contains(&pose.origin),
                    "round {round} attackers occupy distinct mapped spawn origins"
                );
                attacker_origins.push(pose.origin);
                assert!(
                    (pose.origin - point(4_951.0, 5_000.0, 24.0)).length() > 100.0,
                    "attackers never spawn beside the distant jump pad"
                );
            }
        }
        assert_eq!(
            attacker_origins.len(),
            2,
            "both current attackers occupy mapped attack spawns"
        );

        let desired_winner = if round % 2 == 1 {
            Team::Alpha
        } else {
            Team::Beta
        };
        let losing_slots = if desired_winner == Team::Alpha {
            [2, 3]
        } else {
            [0, 1]
        };
        for slot in losing_slots {
            assert!(h.command(slot, "suicide", ""));
        }
        h.tick();
        assert_eq!(h.bomb_hud(0).round_state, "finished");
        let score = h.bomb_hud(0).score;
        assert!(
            score[0].abs_diff(score[1]) <= 1,
            "alternating winners avoid match-point termination: {score:?}"
        );
    }

    let switched = h.bomb_hud(0);
    assert_eq!(switched.round, 17);
    assert!(
        !switched.attacker,
        "Alpha attacks first; Beta takes the mapped attacker pool from round 16 on"
    );
    assert!(
        h.bomb_hud(2).attacker,
        "after the swap, Beta uses the mapped attack pool and Alpha the mapped defender pool"
    );
}

#[test]
fn early_round_friendly_fire_is_reflected_by_spawn_protection() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0), point(150.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(-1_000.0, 0.0, 24.0),
        false,
    );
    let mut h = bomb_harness(&entities, false);
    h.add_human(0, "shooter", Team::Alpha);
    h.add_human(1, "teammate", Team::Alpha);
    h.add_human(2, "defender", Team::Beta);
    h.tick();
    assert!(h.command(0, "primary", "lg eb"));
    h.tick();
    live_round(&mut h);

    let start = h.roster(0).pose.unwrap().origin;
    let target = h.roster(1).pose.unwrap().origin;
    let delta = target - start;
    let yaw = delta[1].atan2(delta[0]).to_degrees();
    h.tick_with(&[(
        0,
        walk(yaw, 0.0),
        PlayerInput {
            select: Some(WeaponId::Lasergun),
            fire: true,
            cycle: 0,
        },
    )]);
    for _ in 0..100 {
        if announcements(&h).contains(&"punished") {
            break;
        }
        h.tick_with(&[(
            0,
            walk(yaw, 0.0),
            PlayerInput {
                fire: true,
                ..PlayerInput::default()
            },
        )]);
    }

    assert!(
        announcements(&h).contains(&"punished"),
        "an early friendly hit invokes Bomb's spawn-protection punishment"
    );
    assert_eq!(
        h.local(1).health,
        100,
        "the protected teammate takes no friendly damage"
    );
    assert!(
        h.local(0).health < 100,
        "damage is reflected to the shooter"
    );
}

#[test]
fn carried_bomb_origin_is_hidden_from_occluded_enemies_but_public_when_dropped() {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0), point(0.0, 200.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0), point(0.0, 1_000.0, 24.0)],
        point(-1_000.0, 0.0, 24.0),
        false,
    );
    let world =
        common::SyntheticWorld::with_wall(point(400.0, -100.0, 0.0), point(450.0, 150.0, 180.0));
    let models = world_models(false);
    let mut h = Harness::new(test_match(BOMB_SCRIPT, &entities, &models, world, 0xB01));
    h.add_human(0, "attacker-one", Team::Alpha);
    h.add_human(1, "attacker-two", Team::Alpha);
    h.add_human(2, "defender-one", Team::Beta);
    h.add_human(3, "defender-two", Team::Beta);
    h.add_human(4, "spectator", Team::Spectator);
    h.tick();
    live_round(&mut h);

    let carrier = [0, 1]
        .into_iter()
        .find(|&slot| h.roster(slot).is_carrier)
        .expect("an attacker carries the bomb");
    let carrier_team = h.roster(carrier).team;
    let teammate = [0, 1]
        .into_iter()
        .find(|&slot| slot != carrier)
        .expect("attacker teammate exists");
    assert!(h.bomb_hud(teammate).bomb_origin.is_some());
    assert!(
        h.bomb_hud(4).bomb_origin.is_some(),
        "spectators see the carrier"
    );

    let enemy_origins = [2, 3]
        .into_iter()
        .filter(|&slot| h.roster(slot).team != carrier_team)
        .map(|slot| h.bomb_hud(slot).bomb_origin)
        .collect::<Vec<_>>();
    assert!(
        enemy_origins.iter().any(Option::is_none),
        "a wall hides the carrier"
    );
    assert!(
        enemy_origins.iter().any(Option::is_some),
        "LOS-visible carriers remain visible"
    );

    assert!(h.command(carrier, "drop", ""));
    h.tick();
    h.run_until(100, |h| h.bomb_hud(carrier).bomb == "dropped");
    assert!(
        enemy_origins.iter().any(Option::is_none),
        "the carried-phase enemy observation was hidden"
    );
    assert!(
        h.bomb_hud(2).bomb_origin.is_some() && h.bomb_hud(3).bomb_origin.is_some(),
        "a dropped bomb is public"
    );
}

#[derive(Default)]
struct CarriedOriginProbe {
    observed: Arc<Mutex<Vec<Option<Vec3>>>>,
}

impl BotProgram for CarriedOriginProbe {
    fn init_bot(&mut self, _b: &mut BotContext<'_>) -> ServerResult<()> {
        Ok(())
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("HUD observation must be a map")
        };
        let origin = hud.get("bomb_origin").and_then(script_vec3);
        let carrying = matches!(hud.get("carrying"), Some(ScriptValue::Bool(true)));
        self.observed.lock().unwrap().push(origin);

        let mut decision = BotDecision::neutral();
        if carrying {
            decision.walk = WalkCommand {
                forward: 1.0,
                ..WalkCommand::default()
            };
        }
        Ok(decision)
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

#[derive(Default)]
struct HudMapProbe {
    observed: Arc<Mutex<Vec<BTreeMap<String, ScriptValue>>>>,
}

impl BotProgram for HudMapProbe {
    fn init_bot(&mut self, _b: &mut BotContext<'_>) -> ServerResult<()> {
        Ok(())
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("HUD observation must be a map")
        };
        self.observed.lock().unwrap().push(hud);
        Ok(BotDecision::neutral())
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

fn script_vec3(value: &ScriptValue) -> Option<Vec3> {
    let ScriptValue::Array(values) = value else {
        return None;
    };
    let [
        ScriptValue::Float(x),
        ScriptValue::Float(y),
        ScriptValue::Float(z),
    ] = values.as_slice()
    else {
        return None;
    };
    Some(point(*x as f32, *y as f32, *z as f32))
}

fn frame_bomb_hud(frame: &qf_server::PublishedFrame, slot: u8) -> &qf_protocol::BombHudWire {
    frame
        .hud
        .iter()
        .find_map(|(id, hud)| {
            (id.as_u8() == slot).then(|| match hud {
                GametypeHudWire::Bomb(hud) => hud,
                other => panic!("expected bomb HUD, got {other:?}"),
            })
        })
        .expect("player HUD")
}

fn frame_player(frame: &qf_server::PublishedFrame, slot: u8) -> &qf_protocol::PlayerRosterEntry {
    frame
        .roster
        .iter()
        .find(|player| player.slot.as_u8() == slot)
        .expect("player roster entry")
}

fn frame_origin(frame: &qf_server::PublishedFrame, slot: u8) -> Vec3 {
    frame_player(frame, slot)
        .pose
        .as_ref()
        .expect("player pose")
        .origin
}

fn assert_carried_recipients(
    game: &qf_server::ServerMatch,
    base_tick: u32,
    carrier: u8,
    teammate: u8,
    spectator: u8,
    expected_origin: Vec3,
    require_enemy_visibility_pair: bool,
) -> qf_server::PublishedFrame {
    let full = game.frame(None).unwrap();
    let delta = game.frame(Some(base_tick)).unwrap();
    assert_eq!(full.server_tick, delta.server_tick);
    assert_eq!(delta.replication.base_tick, Some(base_tick));

    for frame in [&full, &delta] {
        let carrier_team = frame_player(frame, carrier).team;
        for slot in [carrier, teammate, spectator] {
            assert_eq!(
                frame_bomb_hud(frame, slot).bomb_origin,
                Some(expected_origin),
                "frame {} should publish the verified carrier origin to slot {slot}",
                frame.server_tick
            );
        }
        assert_eq!(frame_bomb_hud(frame, carrier).bomb, "carried");

        let enemy_origins = frame
            .roster
            .iter()
            .filter(|player| !player.team.is_spectator() && player.team != carrier_team)
            .map(|player| frame_bomb_hud(frame, player.slot.as_u8()).bomb_origin)
            .collect::<Vec<_>>();
        if require_enemy_visibility_pair {
            assert!(
                enemy_origins.contains(&Some(expected_origin)),
                "at least one LOS-visible opponent sees the carrier"
            );
            assert!(
                enemy_origins.iter().any(Option::is_none),
                "a wall-occluded opponent does not see the carrier"
            );
        }
    }
    full
}

fn carried_bomb_teleporter_map() -> (
    Vec<qf_content::bsp::entities::Entity>,
    Vec<qf_content::bsp::Model>,
) {
    let mut entities = bomb_map(
        &[point(0.0, 0.0, 24.0), point(0.0, 120.0, 24.0)],
        &[
            point(200.0, 300.0, 24.0),
            point(800.0, 0.0, 24.0),
            point(800.0, 300.0, 24.0),
            point(200.0, 0.0, 24.0),
        ],
        point(-1_000.0, -1_000.0, 24.0),
        false,
    );
    entities.push(entity(&[
        ("classname", "trigger_teleport"),
        ("model", "*1"),
        ("target", "carried_bomb_destination"),
        ("origin", "120 60 24"),
    ]));
    entities.push(entity(&[
        ("classname", "misc_teleporter_dest"),
        ("targetname", "carried_bomb_destination"),
        ("origin", "600 0 24"),
    ]));
    let mut models = world_models(false);
    models.push(model(point(-32.0, -140.0, -32.0), point(32.0, 140.0, 80.0)));
    (entities, models)
}

#[test]
fn carried_bomb_origin_tracks_poststep_carrier_through_wall_transition_and_teleport() {
    let (entities, models) = carried_bomb_teleporter_map();
    let world =
        common::SyntheticWorld::with_wall(point(400.0, -80.0, 0.0), point(450.0, 80.0, 180.0));
    let observed = Arc::new(Mutex::new(Vec::new()));
    let enemy_observations = (2..=5)
        .map(|slot| (slot, Arc::new(Mutex::new(Vec::new()))))
        .collect::<BTreeMap<_, _>>();
    let spectator_observed = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(BOMB_SCRIPT, &entities, &models, world, 0xC411));
    h.add_bot(
        1,
        "attacker-teammate",
        Box::new(CarriedOriginProbe {
            observed: observed.clone(),
        }),
    );
    h.add_human(0, "attacker", Team::Alpha);
    for (slot, name) in [
        (2, "defender-a"),
        (3, "defender-b"),
        (4, "defender-c"),
        (5, "defender-d"),
    ] {
        h.add_bot(
            slot,
            name,
            Box::new(CarriedOriginProbe {
                observed: enemy_observations[&slot].clone(),
            }),
        );
        assert!(h.command(slot, "join", "beta"));
    }
    h.add_bot(
        6,
        "spectator",
        Box::new(CarriedOriginProbe {
            observed: spectator_observed.clone(),
        }),
    );
    assert!(h.command(6, "spec", ""));
    h.tick();
    assert!(h.command(1, "carrier", "off"));
    h.tick();
    live_round(&mut h);

    let initial_base = h.game.published_tick().saturating_sub(1);
    let initial = h.game.frame(None).unwrap();
    let carrier = initial
        .roster
        .iter()
        .find(|player| player.is_carrier)
        .expect("round has a carrier")
        .slot
        .as_u8();
    let carrier_team = frame_player(&initial, carrier).team;
    let teammate = initial
        .roster
        .iter()
        .find(|player| player.team == carrier_team && player.slot.as_u8() != carrier)
        .expect("carrier teammate")
        .slot
        .as_u8();
    let spectator = initial
        .roster
        .iter()
        .find(|player| player.team.is_spectator())
        .expect("spectator")
        .slot
        .as_u8();
    assert_eq!(carrier_team, Team::Alpha);
    assert_eq!(
        carrier, 0,
        "the human carrier stays stationary until the test moves it"
    );

    let initial_origin = frame_origin(&initial, carrier);
    let initial_view = assert_carried_recipients(
        &h.game,
        initial_base,
        carrier,
        teammate,
        spectator,
        initial_origin,
        true,
    );
    let initially_hidden = initial_view
        .roster
        .iter()
        .filter(|player| !player.team.is_spectator() && player.team != carrier_team)
        .filter(|player| {
            frame_bomb_hud(&initial_view, player.slot.as_u8())
                .bomb_origin
                .is_none()
        })
        .map(|player| player.slot.as_u8())
        .collect::<Vec<_>>();
    assert_eq!(
        initially_hidden.len(),
        1,
        "one enemy is wall-occluded initially"
    );
    let hidden_start = frame_origin(&initial_view, initially_hidden[0]);
    assert!(
        (hidden_start - point(800.0, 0.0, 24.0)).length_squared() < 1.0,
        "initial hidden slot {} is at {hidden_start:?}; carrier {} at {:?}, teleport seq {}",
        initially_hidden[0],
        carrier,
        frame_origin(&initial_view, carrier),
        h.local(carrier).teleport_seq
    );

    let mut moved_more_than_one_unit = false;
    let mut teleport_seq = h.local(carrier).teleport_seq;
    let mut teleported = false;
    for _ in 0..80 {
        let before = h.game.frame(None).unwrap();
        let pre_step_origin = frame_origin(&before, carrier);
        let base_tick = h.game.published_tick();
        if carrier == 0 {
            h.tick_with(&[(carrier, walk(0.0, 1.0), PlayerInput::default())]);
        } else {
            h.tick();
        }
        let after = h.game.frame(None).unwrap();
        let after_origin = frame_origin(&after, carrier);
        let latest_bot_hud = observed
            .lock()
            .unwrap()
            .last()
            .copied()
            .expect("bot tick observed the pre-step HUD");
        assert_eq!(
            latest_bot_hud,
            Some(pre_step_origin),
            "teammate bot observes the carrier's pre-step origin"
        );
        for (slot, enemy_observed) in &enemy_observations {
            assert_eq!(
                enemy_observed.lock().unwrap().last().copied().unwrap(),
                frame_bomb_hud(&before, *slot).bomb_origin,
                "enemy bot {slot} observes its pre-step LOS-filtered carrier origin"
            );
        }
        assert_eq!(
            spectator_observed.lock().unwrap().last().copied().unwrap(),
            Some(pre_step_origin),
            "spectator bot observes the carrier's pre-step origin"
        );
        let _ = assert_carried_recipients(
            &h.game,
            base_tick,
            carrier,
            teammate,
            spectator,
            after_origin,
            false,
        );

        let next_teleport_seq = h.local(carrier).teleport_seq;
        if next_teleport_seq != teleport_seq {
            teleported = true;
            teleport_seq = next_teleport_seq;
            break;
        }
        moved_more_than_one_unit |= (after_origin - pre_step_origin).length() > 1.0;
    }
    assert!(
        moved_more_than_one_unit,
        "carrier moves more than one unit per tick"
    );
    assert!(teleported, "the real trigger_teleport moved the carrier");
    assert_ne!(teleport_seq, 0);

    let after_teleport_base = h.game.published_tick().saturating_sub(1);
    let after_teleport = h.game.frame(None).unwrap();
    let after_teleport_origin = frame_origin(&after_teleport, carrier);
    let after_teleport_view = assert_carried_recipients(
        &h.game,
        after_teleport_base,
        carrier,
        teammate,
        spectator,
        after_teleport_origin,
        true,
    );
    let hidden_after = after_teleport_view
        .roster
        .iter()
        .filter(|player| !player.team.is_spectator() && player.team != carrier_team)
        .filter(|player| {
            frame_bomb_hud(&after_teleport_view, player.slot.as_u8())
                .bomb_origin
                .is_none()
        })
        .map(|player| player.slot.as_u8())
        .collect::<Vec<_>>();
    assert_eq!(
        hidden_after.len(),
        1,
        "the wall still occludes one enemy after teleport"
    );
    assert_ne!(
        hidden_after[0], initially_hidden[0],
        "teleport changes the occluded opponent"
    );
    let hidden_end = frame_origin(&after_teleport_view, hidden_after[0]);
    assert!((hidden_end - point(200.0, 0.0, 24.0)).length_squared() < 1.0);

    let before_followup = frame_origin(&after_teleport_view, carrier);
    let base_tick = h.game.published_tick();
    if carrier == 0 {
        h.tick_with(&[(carrier, walk(0.0, 1.0), PlayerInput::default())]);
    } else {
        h.tick();
    }
    let after_followup = h.game.frame(None).unwrap();
    let followup_origin = frame_origin(&after_followup, carrier);
    assert_eq!(
        observed.lock().unwrap().last().copied().flatten(),
        Some(before_followup),
        "the bot HUD advances only with the pre-step carrier epoch"
    );
    for (slot, enemy_observed) in &enemy_observations {
        assert_eq!(
            enemy_observed.lock().unwrap().last().copied().unwrap(),
            frame_bomb_hud(&after_teleport_view, *slot).bomb_origin,
            "enemy bot {slot} receives the same-epoch post-teleport observation"
        );
    }
    assert_eq!(
        spectator_observed.lock().unwrap().last().copied().flatten(),
        Some(before_followup),
        "the spectator bot receives the same-epoch carrier position"
    );
    assert_carried_recipients(
        &h.game,
        base_tick,
        carrier,
        teammate,
        spectator,
        followup_origin,
        true,
    );
}

type RoundEndObservations = Arc<Mutex<Vec<BTreeMap<String, ScriptValue>>>>;

struct RoundEndCarrierProbe {
    observed: RoundEndObservations,
    walk_when_carrying: bool,
}

impl BotProgram for RoundEndCarrierProbe {
    fn init_bot(&mut self, _b: &mut BotContext<'_>) -> ServerResult<()> {
        Ok(())
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("HUD observation must be a map")
        };
        let carrying = matches!(hud.get("carrying"), Some(ScriptValue::Bool(true)));
        self.observed.lock().unwrap().push(hud);
        let mut decision = BotDecision::neutral();
        if self.walk_when_carrying && carrying {
            decision.walk = walk(180.0, 1.0);
        }
        Ok(decision)
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

fn round_end_script(timeout_round: bool) -> String {
    let mut script = BOMB_SCRIPT
        .replace(
            "round: ms(cvar_float(g, \"g_bomb_roundtime\", 60.0)),",
            "round: 60000,",
        )
        .replace(
            "time_limit: ms(cvar_float(g, \"g_timelimit\", 0.0) * 60.0),",
            "time_limit: 12000,",
        );
    if timeout_round {
        script = script.replace("round: 60000,", "round: 160,");
    }
    script
}

fn round_end_tracking_harness(
    script: &str,
    seed: u64,
) -> (Harness, BTreeMap<u8, RoundEndObservations>, u8, u8) {
    let entities = bomb_map(
        &[point(0.0, 0.0, 24.0), point(0.0, 100.0, 24.0)],
        &[point(800.0, 0.0, 24.0), point(800.0, 600.0, 24.0)],
        point(-1_000.0, -1_000.0, 24.0),
        false,
    );
    let world =
        common::SyntheticWorld::with_wall(point(400.0, -100.0, 0.0), point(450.0, 150.0, 180.0));
    let mut h = Harness::new(test_match(
        script,
        &entities,
        &world_models(false),
        world,
        seed,
    ));
    let mut observations = BTreeMap::new();
    for (slot, name, walk_when_carrying) in [
        (0, "carrier", true),
        (1, "teammate", false),
        (2, "defender-a", false),
        (3, "defender-b", false),
        (4, "spectator", false),
    ] {
        let observed = Arc::new(Mutex::new(Vec::new()));
        h.add_bot(
            slot,
            name,
            Box::new(RoundEndCarrierProbe {
                observed: observed.clone(),
                walk_when_carrying,
            }),
        );
        observations.insert(slot, observed);
    }
    h.command(1, "join", "alpha");
    h.command(1, "carrier", "off");
    h.command(2, "join", "beta");
    h.command(3, "join", "beta");
    h.command(4, "spec", "");
    h.tick();
    live_round(&mut h);

    assert!(h.roster(0).is_carrier, "the walking bot carries the bomb");
    assert_eq!(h.roster(1).team, Team::Alpha);
    assert_eq!(h.roster(2).team, Team::Beta);
    assert_eq!(h.roster(3).team, Team::Beta);
    assert!(h.roster(4).team.is_spectator());
    let hidden_enemy = [2, 3]
        .into_iter()
        .find(|&slot| h.bomb_hud(slot).bomb_origin.is_none())
        .expect("one defender is wall-occluded");
    let visible_enemy = [2, 3]
        .into_iter()
        .find(|&slot| h.bomb_hud(slot).bomb_origin.is_some())
        .expect("one defender has line of sight");
    (h, observations, hidden_enemy, visible_enemy)
}

fn round_end_tracking_step(
    h: &mut Harness,
    observations: &BTreeMap<u8, RoundEndObservations>,
    hidden_enemy: u8,
    visible_enemy: u8,
    require_enemy_visibility_pair: bool,
) -> qf_server::PublishedFrame {
    let before = h.frame();
    let base_tick = before.server_tick;
    let observed_counts = observations
        .iter()
        .map(|(&slot, observed)| (slot, observed.lock().unwrap().len()))
        .collect::<BTreeMap<_, _>>();
    let expected_bot_origins = observations
        .keys()
        .map(|&slot| (slot, frame_bomb_hud(&before, slot).bomb_origin))
        .collect::<BTreeMap<_, _>>();

    h.tick();

    let full = h.game.frame(None).unwrap();
    let expected_origin = frame_origin(&full, 0);
    let checked = assert_carried_recipients(
        &h.game,
        base_tick,
        0,
        1,
        4,
        expected_origin,
        require_enemy_visibility_pair,
    );
    let delta = h.game.frame(Some(base_tick)).unwrap();
    assert_eq!(delta.replication.base_tick, Some(base_tick));
    for frame in [&checked, &delta] {
        for slot in [0, 1, 4] {
            assert_eq!(
                frame_bomb_hud(frame, slot).bomb_origin,
                Some(expected_origin),
                "frame {} should show the post-step carrier origin to slot {slot}",
                frame.server_tick
            );
        }
        assert_eq!(
            frame_bomb_hud(frame, hidden_enemy).bomb_origin,
            None,
            "the wall-occluded enemy must not see the carrier"
        );
        let visible_origin = if frame_player(frame, visible_enemy).alive {
            Some(expected_origin)
        } else {
            None
        };
        assert_eq!(
            frame_bomb_hud(frame, visible_enemy).bomb_origin,
            visible_origin,
            "the LOS-visible enemy sees the live carrier"
        );
    }

    for (&slot, observed) in observations {
        let history = observed.lock().unwrap();
        assert_eq!(
            history.len(),
            observed_counts[&slot] + 1,
            "bot {slot} should observe exactly once per server tick"
        );
        let bot_origin = history
            .last()
            .unwrap()
            .get("bomb_origin")
            .and_then(script_vec3);
        let bot_player = frame_player(&checked, slot);
        let carrier_team = frame_player(&checked, 0).team;
        let expected_origin = if !bot_player.alive
            && !bot_player.team.is_spectator()
            && bot_player.team != carrier_team
        {
            None
        } else {
            expected_bot_origins[&slot]
        };
        assert_eq!(
            bot_origin, expected_origin,
            "bot {slot} receives the pre-step observation for the carrier's next move"
        );
    }
    checked
}

fn walk_round_end_through_postmatch(
    h: &mut Harness,
    observations: &BTreeMap<u8, RoundEndObservations>,
    hidden_enemy: u8,
    visible_enemy: u8,
    require_enemy_visibility_pair: bool,
    mut saw_finished: bool,
) {
    let mut saw_post = false;
    let mut previous_origin = frame_origin(&h.frame(), 0);
    let mut moved_while_finished = false;
    let mut moved_while_post = false;
    for _ in 0..512 {
        let frame = round_end_tracking_step(
            h,
            observations,
            hidden_enemy,
            visible_enemy,
            require_enemy_visibility_pair,
        );
        let hud = frame_bomb_hud(&frame, 0);
        saw_finished |= hud.round_state == "finished";
        saw_post |= hud.round_state == "post";
        let origin = frame_origin(&frame, 0);
        moved_while_finished |= hud.round_state == "finished" && origin != previous_origin;
        moved_while_post |= hud.round_state == "post" && origin != previous_origin;
        previous_origin = origin;
        if hud.match_state == "postmatch" {
            assert!(
                moved_while_finished,
                "the carrier kept walking through finished"
            );
            assert!(moved_while_post, "the carrier kept walking through post");
            assert!(saw_finished, "the round reached finished before postmatch");
            assert!(saw_post, "the round reached post before postmatch");
            let final_frame = round_end_tracking_step(
                h,
                observations,
                hidden_enemy,
                visible_enemy,
                require_enemy_visibility_pair,
            );
            assert_eq!(frame_bomb_hud(&final_frame, 0).match_state, "postmatch");
            return;
        }
    }
    panic!("match did not reach postmatch while tracking the carried bomb");
}

#[test]
fn carried_bomb_origin_tracks_walking_carrier_through_elimination_finished_post_and_postmatch() {
    let (mut h, observations, hidden_enemy, visible_enemy) =
        round_end_tracking_harness(&round_end_script(false), 0xD3F3);
    assert_eq!(h.bomb_hud(0).round_state, "round");

    assert!(h.command(hidden_enemy, "suicide", ""));
    let first_elimination =
        round_end_tracking_step(&mut h, &observations, hidden_enemy, visible_enemy, true);
    assert_eq!(frame_bomb_hud(&first_elimination, 0).round_state, "round");
    assert!(h.command(visible_enemy, "suicide", ""));
    let round_finished =
        round_end_tracking_step(&mut h, &observations, hidden_enemy, visible_enemy, false);
    assert_eq!(frame_bomb_hud(&round_finished, 0).round_state, "finished");

    walk_round_end_through_postmatch(
        &mut h,
        &observations,
        hidden_enemy,
        visible_enemy,
        false,
        true,
    );
}

#[test]
fn carried_bomb_origin_tracks_walking_carrier_through_timeout_finished_post_and_postmatch() {
    let (mut h, observations, hidden_enemy, visible_enemy) =
        round_end_tracking_harness(&round_end_script(true), 0xD3F4);
    assert_eq!(h.bomb_hud(0).round_state, "round");

    let mut round_finished = None;
    for _ in 0..100 {
        let frame =
            round_end_tracking_step(&mut h, &observations, hidden_enemy, visible_enemy, true);
        if frame_bomb_hud(&frame, 0).round_state == "finished" {
            round_finished = Some(frame);
            break;
        }
    }
    let round_finished = round_finished.unwrap_or_else(|| {
        panic!(
            "short round timer did not end the round; HUD: {:?}",
            h.bomb_hud(0)
        )
    });
    assert_eq!(frame_bomb_hud(&round_finished, 0).round_state, "finished");
    walk_round_end_through_postmatch(
        &mut h,
        &observations,
        hidden_enemy,
        visible_enemy,
        true,
        true,
    );
}
const UNREGISTERED_SITES_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "bad-sites", team_based: true, spawn_pickups: false, max_players_in_team: 5 } }
fn init(g) {
    g.register_objective_site("A", [0.0, 0.0, 24.0]);
    g.register_objective_site("B", [1_000.0, 0.0, 24.0]);
}
fn tick(g) { }
fn hud(g, id) {
    if id == 0 {
        #{ gametype: "bomb", bomb: "idle", site: "unexpected", bomb_site: "unexpected", plant_site: 17 }
    } else {
        #{ gametype: "bomb", bomb: "idle", site: 17, bomb_site: false, plant_site: "unexpected" }
    }
}
"#;

#[test]
fn unexpected_site_fields_are_cleared_and_registered_bomb_labels_are_preserved() {
    let mut entities = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    entities.push(origin_entity(
        "misc_capture_area_indicator",
        point(1_000.0, 0.0, 24.0),
    ));
    let models = world_models(false);
    let mut invalid = Harness::new(test_match(
        UNREGISTERED_SITES_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        0x517E,
    ));
    let site_probe = Arc::new(Mutex::new(Vec::new()));
    invalid.add_human(0, "invalid-site", Team::Alpha);
    invalid.add_bot(
        1,
        "site-probe",
        Box::new(HudMapProbe {
            observed: site_probe.clone(),
        }),
    );
    invalid.tick();
    invalid.tick();
    assert_eq!(invalid.bomb_hud(0).site, "");
    let bot_hud = site_probe
        .lock()
        .unwrap()
        .last()
        .cloned()
        .expect("bot received sanitized HUD fields");
    for key in ["site", "bomb_site", "plant_site"] {
        assert_eq!(bot_hud.get(key), Some(&ScriptValue::String(String::new())));
    }

    for (attack_origin, defend_origin, expected_label, seed) in [
        (
            point(-1_000.0, 0.0, 24.0),
            point(1_000.0, 0.0, 24.0),
            "A",
            0x517F,
        ),
        (
            point(1_000.0, 0.0, 24.0),
            point(-1_000.0, 0.0, 24.0),
            "B",
            0x5180,
        ),
    ] {
        let mut built_in_entities = bomb_map(
            &[attack_origin],
            &[defend_origin],
            point(-1_000.0, 0.0, 24.0),
            false,
        );
        built_in_entities.push(origin_entity(
            "misc_capture_area_indicator",
            point(1_000.0, 0.0, 24.0),
        ));
        let mut built_in = Harness::new(test_match(
            BOMB_SCRIPT,
            &built_in_entities,
            &models,
            common::SyntheticWorld::default(),
            seed,
        ));
        let bomb_site_probe = Arc::new(Mutex::new(Vec::new()));
        built_in.add_bot(
            1,
            "bomb-site-probe",
            Box::new(HudMapProbe {
                observed: bomb_site_probe.clone(),
            }),
        );
        built_in.add_human(0, "attacker", Team::Alpha);
        built_in.add_human(2, "defender", Team::Beta);
        built_in.tick();
        live_round(&mut built_in);
        built_in.run_until(20, |h| h.bomb_hud(0).site == expected_label);
        assert_eq!(built_in.bomb_hud(0).site, expected_label);
        let bot_hud = bomb_site_probe
            .lock()
            .unwrap()
            .last()
            .cloned()
            .expect("bot received registered BOMB site labels");
        assert_eq!(
            bot_hud.get("site"),
            Some(&ScriptValue::String(expected_label.into()))
        );
        assert_eq!(
            bot_hud.get("bomb_site"),
            Some(&ScriptValue::String(expected_label.into()))
        );
    }
}

const SPOOFED_CARRIED_BOMB_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "spoofed-carrier", team_based: true, spawn_pickups: false, max_players_in_team: 5 } }
fn init(g) { }
fn tick(g) { }
fn hud(g, id) {
    #{ gametype: "bomb", bomb: "carried", carrying: id == 0,
       bomb_carrier: 0, bomb_origin: [500.0, 0.0, 24.0] }
}
"#;

#[test]
fn carried_bomb_position_is_removed_when_no_pre_step_carrier_is_verified() {
    let mut h = Harness::new(test_match(
        SPOOFED_CARRIED_BOMB_SCRIPT,
        &common::simple_map(),
        &world_models(false),
        common::SyntheticWorld::default(),
        0x5F00F,
    ));
    let observed = Arc::new(Mutex::new(Vec::new()));
    h.add_human(0, "spoofing-carrier", Team::Alpha);
    h.add_human(1, "teammate", Team::Alpha);
    h.add_bot(
        2,
        "observer",
        Box::new(HudMapProbe {
            observed: observed.clone(),
        }),
    );
    h.add_human(3, "spectator", Team::Spectator);
    h.tick();
    h.tick();

    for slot in [0, 1, 2, 3] {
        assert_eq!(h.bomb_hud(slot).bomb_origin, None);
    }
    let bot_hud = observed
        .lock()
        .unwrap()
        .last()
        .cloned()
        .expect("bot observed the carried HUD");
    assert!(!bot_hud.contains_key("bomb_origin"));
}
