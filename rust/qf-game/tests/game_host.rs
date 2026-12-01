//! The generic gametype host with a tiny inline script (no map, no bomb rules).

use std::sync::Arc;

use qf_content::bsp::Model;
use qf_content::bsp::entities::Entity;
use qf_game::GameHost;
use qf_math::Vec3;
use qf_sim::combat::Team;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::value::Value;

/// Infinite floor at z = 0.
struct Floor;

impl PmoveWorld for Floor {
    fn trace(&self, start: Vec3, mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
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

const SCRIPT: &str = r#"
fn init(g) {
    this.ticks = 0;
    this.spawns = [];
    for e in g.entities() {
        if e.classname == "info_player_start" {
            this.spawns.push(e.origin);
        }
    }
    if this.spawns.len() == 0 { throw "no spawns"; }
}
fn on_player_joined(g, id) { g.spawn_at(id, this.spawns[0], 90.0); }
fn tick(g) {
    this.ticks += 1;
    if this.ticks == 5 { g.emit("five", #{ now: g.now(), roll: g.rand(1000) }); }
}
fn on_command(g, id, name, args) { name == "ping" }
fn on_damage(g, victim, attacker, amount) { g.apply_damage(victim, amount); }
fn hud(g, id) { #{ health: g.health(id), ticks: this.ticks } }
"#;

fn spawn_entity() -> Entity {
    Entity {
        properties: vec![
            ("classname".into(), "info_player_start".into()),
            ("origin".into(), "10 20 24".into()),
        ],
    }
}

fn host(seed: u64) -> GameHost {
    GameHost::new(SCRIPT, Arc::new(Floor), &[spawn_entity()], &[], None, seed).unwrap()
}

#[test]
fn script_discovers_entities_and_spawns_players() {
    let mut host = host(1);
    let id = host.add_player(Team::Alpha).unwrap();
    host.start_match().unwrap();
    let events = host.take_events();
    let spawn = events.iter().find(|e| e.kind == "spawn").unwrap();
    assert_eq!(spawn.vec3("origin"), Some(Vec3::new(10.0, 20.0, 24.0)));
    assert_eq!(host.player(id).origin, Vec3::new(10.0, 20.0, 24.0));
}

#[test]
fn ticks_advance_the_clock_by_one_tick_each() {
    let mut host = host(1);
    host.add_player(Team::Alpha).unwrap();
    for _ in 0..5 {
        host.tick().unwrap();
    }
    assert_eq!(host.now_ms(), 5 * qf_game::TICK_MS);
    let five = host
        .take_events()
        .into_iter()
        .find(|e| e.kind == "five")
        .unwrap();
    assert_eq!(five.int("now"), Some(40));
    assert_eq!(host.hud(0).unwrap().get("ticks"), Some(&Value::Int(5)));
}

#[test]
fn same_seed_gives_same_random_numbers_and_different_seeds_differ() {
    let roll = |seed| {
        let mut host = host(seed);
        host.add_player(Team::Alpha).unwrap();
        for _ in 0..5 {
            host.tick().unwrap();
        }
        host.take_events()
            .into_iter()
            .find(|e| e.kind == "five")
            .and_then(|e| e.int("roll"))
            .unwrap()
    };
    assert_eq!(roll(7), roll(7));
    assert_ne!(roll(7), roll(8));
}

#[test]
fn commands_damage_and_errors_go_through_the_script() {
    let mut host = host(1);
    let id = host.add_player(Team::Alpha).unwrap();
    assert!(host.command(id, "ping", "").unwrap());
    assert!(!host.command(id, "pong", "").unwrap());
    host.damage(id, None, 150.0).unwrap();
    let player = host.player(id);
    assert!(player.health < 100.0);
    assert!(player.armor < 100.0);
}

fn relay(properties: &[(&str, &str)]) -> Entity {
    Entity {
        properties: properties
            .iter()
            .map(|(k, v)| ((*k).into(), (*v).into()))
            .collect(),
    }
}

const USE_SCRIPT: &str = r#"
fn init(g) {}
fn tick(g) {
    if g.now() == 8 {
        g.emit("fired", #{ ok: g.use_entity(0), missing: g.use_entity(99), targets: g.fire_targets(2) });
    }
}
"#;

#[test]
fn scripts_fire_map_use_chains_and_see_them_as_events() {
    let entities = [
        relay(&[
            ("classname", "target_relay"),
            ("targetname", "a"),
            ("target", "b"),
        ]),
        relay(&[("classname", "target_relay"), ("targetname", "b")]),
        relay(&[("classname", "target_relay"), ("target", "b")]),
    ];
    let mut host = GameHost::new(USE_SCRIPT, Arc::new(Floor), &entities, &[], None, 1).unwrap();
    host.tick().unwrap();
    let events = host.take_events();
    let fired = events.iter().find(|e| e.kind == "fired").unwrap();
    assert_eq!(fired.fields.get("ok"), Some(&Value::Bool(true)));
    assert_eq!(fired.fields.get("missing"), Some(&Value::Bool(false)));
    let uses: Vec<_> = events
        .iter()
        .filter(|e| e.kind == "use")
        .map(|e| (e.int("source").unwrap(), e.int("target").unwrap()))
        .collect();
    assert_eq!(uses, vec![(0, 1), (2, 1)]);
}

#[test]
fn direct_host_damage_records_world_damage_and_killed_once() {
    let mut host = host(1);
    let id = host.add_player(Team::Alpha).unwrap();

    host.damage(id, None, 1000.0).unwrap();

    let events = host.take_sim_events();
    assert_eq!(
        events
            .iter()
            .filter(|event| matches!(
                event,
                qf_sim::sim::SimEvent::Damage(qf_sim::combat::DamageRequest {
                    victim,
                    attacker: None,
                    cause: qf_sim::combat::DamageCause::World,
                    ..
                }) if *victim == id
            ))
            .count(),
        1
    );
    assert_eq!(
        events
            .iter()
            .filter(|event| matches!(
                event,
                qf_sim::sim::SimEvent::Killed {
                    victim,
                    attacker: None,
                    cause: qf_sim::combat::DamageCause::World,
                } if *victim == id
            ))
            .count(),
        1
    );
}

#[test]
fn nested_apply_damage_reflection_emits_separate_attacker_events() {
    let script = r#"
fn init(g) {}
fn tick(g) {}
fn on_player_joined(g, id) { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
fn on_damage(g, victim, attacker, amount) {
    g.apply_damage(attacker, 250.0);
    g.apply_damage(victim, amount);
}
"#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let victim = host.add_player(Team::Alpha).unwrap();
    let attacker = host.add_player(Team::Alpha).unwrap();

    host.damage(victim, Some(attacker), 50.0).unwrap();

    let victim_player = host.player(victim);
    assert!(victim_player.alive);
    assert!(!host.player(attacker).alive);

    let events = host.take_sim_events();
    assert!(events.iter().any(|event| matches!(
        event,
        qf_sim::sim::SimEvent::Damage(qf_sim::combat::DamageRequest {
            victim: event_victim,
            ..
        }) if *event_victim == victim
    )));
    assert!(events.iter().any(|event| matches!(
        event,
        qf_sim::sim::SimEvent::Damage(qf_sim::combat::DamageRequest {
            victim: event_victim,
            cause: qf_sim::combat::DamageCause::World,
            ..
        }) if *event_victim == attacker
    )));
    assert!(events.iter().any(|event| matches!(
        event,
        qf_sim::sim::SimEvent::Killed {
            victim: event_victim,
            cause: qf_sim::combat::DamageCause::World,
            ..
        } if *event_victim == attacker
    )));
}

#[test]
fn engine_discovers_map_explosives_with_legacy_defaults() {
    let entities = [
        relay(&[
            ("classname", "target_explosion"),
            ("targetname", "boom"),
            ("origin", "10 20 30"),
            ("dmg", "50"),
            ("delay", "0.5"),
        ]),
        relay(&[
            ("classname", "target_explosion"),
            ("targetname", "other"),
            ("origin", "0 0 0"),
        ]),
        relay(&[
            ("classname", "target_explosion"),
            ("targetname", "boom"),
            ("origin", "1 2 3"),
            ("radius", "64"),
        ]),
    ];
    let script = r#"fn init(g) {
        let b = g.explosives("boom");
        g.emit("r", #{ n: b.len(), radius0: b[0].radius, damage0: b[0].damage, delay0: b[0].delay,
                       radius1: b[1].radius, damage1: b[1].damage, none: g.explosives("nope").len() });
    } fn tick(g) {}"#;
    let mut host = GameHost::new(script, Arc::new(Floor), &entities, &[], None, 1).unwrap();
    let events = host.take_events();
    let r = &events[0];
    assert_eq!(r.fields.get("n"), Some(&Value::Int(2)));
    assert_eq!(r.fields.get("radius0"), Some(&Value::Float(150.0)));
    assert_eq!(r.fields.get("damage0"), Some(&Value::Float(50.0)));
    assert_eq!(r.fields.get("delay0"), Some(&Value::Int(500)));
    assert_eq!(r.fields.get("radius1"), Some(&Value::Float(64.0)));
    assert_eq!(r.fields.get("damage1"), Some(&Value::Float(1.0)));
    assert_eq!(r.fields.get("none"), Some(&Value::Int(0)));
}

#[test]
fn entities_excluded_from_the_bomb_gametype_are_not_spawned() {
    let entities = [
        relay(&[("classname", "target_relay"), ("not_gametype", "bomb")]),
        relay(&[("classname", "target_relay")]),
    ];
    let script =
        "fn init(g) { g.emit(\"r\", #{ a: g.use_entity(0), b: g.use_entity(1) }); } fn tick(g) {}";
    let mut host = GameHost::new(script, Arc::new(Floor), &entities, &[], None, 1).unwrap();
    let events = host.take_events();
    let r = &events[0];
    assert_eq!(r.fields.get("a"), Some(&Value::Bool(false)));
    assert_eq!(r.fields.get("b"), Some(&Value::Bool(true)));
}

#[test]
fn hud_is_published_once_per_tick() {
    let mut host = host(1);
    let id = host.add_player(Team::Alpha).unwrap();
    host.tick().unwrap();
    let before = host.hud(id).unwrap();
    assert_eq!(before.get("ticks"), Some(&Value::Int(1)));
    host.damage(id, None, 150.0).unwrap();
    assert_eq!(host.hud(id).unwrap(), before, "stale until the next tick");
    host.tick().unwrap();
    let after = host.hud(id).unwrap();
    assert_eq!(after.get("ticks"), Some(&Value::Int(2)));
    assert_ne!(after.get("health"), before.get("health"));
}

#[test]
fn weapon_events_route_damage_through_the_script() {
    use qf_sim::combat::{WeaponEvent, WeaponId};
    let mut host = host(1);
    let id = host.add_player(Team::Alpha).unwrap();
    host.start_match().unwrap();
    let events = [
        WeaponEvent::Impact {
            weapon: WeaponId::Electrobolt,
            origin: Vec3::ZERO,
            normal: Vec3::Z,
            victim: Some(id),
        },
        WeaponEvent::Damage {
            victim: id,
            attacker: id,
            weapon: WeaponId::Electrobolt,
            amount: 40.0,
        },
    ];
    host.apply_weapon_events(&events).unwrap();
    assert!(host.player(id).health < 100.0);
}

const ENEMY_SCRIPT: &str = r#"
fn init(g) {
    g.spawn_enemy(7, [100.0, 20.0, 24.0], 90.0, 100.0);
}
fn tick(g) {}
fn on_enemy_damage(g, id, attacker, amount, remaining) {
    g.emit("enemy_damage", #{
        id: id,
        attacker: attacker,
        amount: amount,
        remaining: remaining
    });
}
"#;

#[test]
fn direct_enemy_damage_updates_the_sim_and_calls_the_enemy_hook() {
    let mut host = GameHost::new(ENEMY_SCRIPT, Arc::new(Floor), &[], &[], None, 1).unwrap();

    let enemy = &host.enemies()[0];
    assert_eq!(enemy.model.model, "models/players/viciious/tris.iqm");
    assert_eq!(
        enemy.skin.as_deref(),
        Some("models/players/viciious/default.skin")
    );

    assert!(host.apply_enemy_damage(7, 25.0).unwrap());
    assert_eq!(host.enemy_health(7), Some(75.0));
    assert!(host.enemy_alive(7));

    let event = host
        .take_events()
        .into_iter()
        .find(|event| event.kind == "enemy_damage")
        .unwrap();
    assert_eq!(event.int("id"), Some(7));
    assert_eq!(event.int("attacker"), Some(-1));
    assert_eq!(event.float("amount"), Some(25.0));
    assert_eq!(event.float("remaining"), Some(75.0));
}

#[test]
fn rhai_direct_enemy_damage_also_calls_the_enemy_hook() {
    let script = r#"
    fn init(g) {
        g.spawn_enemy(7, [100.0, 20.0, 24.0], 90.0, 100.0);
    }
    fn tick(g) {
        if g.now() == 8 {
            g.apply_enemy_damage(7, 25.0);
        }
    }
    fn on_enemy_damage(g, id, attacker, amount, remaining) {
        g.emit("enemy_damage", #{
            id: id,
            attacker: attacker,
            amount: amount,
            remaining: remaining
        });
    }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();

    host.tick().unwrap();
    assert_eq!(host.enemy_health(7), Some(75.0));
    let event = host
        .take_events()
        .into_iter()
        .find(|event| event.kind == "enemy_damage")
        .unwrap();
    assert_eq!(event.int("attacker"), Some(-1));
    assert_eq!(event.float("remaining"), Some(75.0));
}

#[test]
fn direct_enemy_damage_callbacks_drain_nested_events_before_next_hook() {
    let script = r#"
    fn init(g) {
        g.spawn_enemy(7, [100.0, 20.0, 24.0], 90.0, 100.0);
    }
    fn tick(g) {
        if g.now() == 8 {
            g.apply_enemy_damage(7, 25.0);
            g.emit("after_damage_call", #{});
        }
    }
    fn on_enemy_damage(g, id, attacker, amount, remaining) {
        g.emit("enemy_damage", #{ remaining: remaining });
        if remaining == 75.0 {
            g.apply_enemy_damage(id, 5.0);
        }
    }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();

    host.tick().unwrap();
    let events = host.take_events();
    assert_eq!(events[0].kind, "after_damage_call");
    let remaining: Vec<_> = events
        .iter()
        .filter(|event| event.kind == "enemy_damage")
        .map(|event| event.float("remaining"))
        .collect();
    assert_eq!(remaining, [Some(75.0), Some(70.0)]);
    assert_eq!(host.enemy_health(7), Some(70.0));
}

#[test]
fn zero_health_disables_enemy_damage_but_preserves_the_visual() {
    let mut host = GameHost::new(ENEMY_SCRIPT, Arc::new(Floor), &[], &[], None, 1).unwrap();

    assert!(host.apply_enemy_damage(7, 100.0).unwrap());
    assert_eq!(host.enemy_health(7), Some(0.0));
    assert!(!host.enemy_alive(7));
    let enemy = &host.enemies()[0];
    assert_eq!(enemy.id, 7);
    assert!(enemy.visible);
    assert!(!enemy.alive);

    assert!(!host.apply_enemy_damage(7, 10.0).unwrap());
    assert_eq!(host.enemy_health(7), Some(0.0));
    let hook_events: Vec<_> = host
        .take_events()
        .into_iter()
        .filter(|event| event.kind == "enemy_damage")
        .collect();
    assert_eq!(hook_events.len(), 1);
}

#[test]
fn enemy_spawn_replace_visibility_clear_and_explicit_model_are_script_owned() {
    let script = r#"
    fn init(g) {
        g.spawn_enemy(1, [10.0, 20.0, 24.0], 0.0, 100.0);
        g.spawn_enemy_with_model(
            1,
            "models/players/test/tris.iqm",
            "models/players/test/default.skin",
            [11.0, 21.0, 25.0],
            45.0,
            40.0
        );
        g.spawn_enemy_with_model(
            2,
            "models/players/test/no_skin.iqm",
            "",
            [30.0, 30.0, 30.0],
            0.0,
            20.0
        );
        g.set_enemy_visible(1, false);
    }
    fn tick(g) {
        if g.now() == 8 {
            g.clear_enemy(1);
            g.clear_enemy(2);
        }
    }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();

    let enemies = host.enemies();
    assert_eq!(enemies.len(), 2);
    assert_eq!(enemies[0].id, 1);
    assert_eq!(enemies[0].origin, Vec3::new(11.0, 21.0, 25.0));
    assert_eq!(enemies[0].yaw_degrees, 45.0);
    assert_eq!(enemies[0].health, 40.0);
    assert_eq!(enemies[0].max_health, 40.0);
    assert_eq!(enemies[0].model.model, "models/players/test/tris.iqm");
    assert_eq!(
        enemies[0].skin.as_deref(),
        Some("models/players/test/default.skin")
    );
    assert!(enemies[0].alive);
    assert!(!enemies[0].visible);
    assert_eq!(enemies[1].id, 2);
    assert_eq!(enemies[1].model.model, "models/players/test/no_skin.iqm");
    assert_eq!(enemies[1].skin, None);

    host.tick().unwrap();
    assert!(host.enemies().is_empty());
}

#[test]
fn weapon_enemy_damage_routes_to_on_enemy_damage_without_player_on_damage() {
    use qf_sim::combat::{WeaponEvent, WeaponId};
    let mut host = GameHost::new(ENEMY_SCRIPT, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let events = [WeaponEvent::EnemyDamage {
        victim: 7,
        attacker: 2,
        weapon: WeaponId::Electrobolt,
        amount: 30.0,
    }];

    host.apply_weapon_events(&events).unwrap();
    let event = host
        .take_events()
        .into_iter()
        .find(|event| event.kind == "enemy_damage")
        .unwrap();
    assert_eq!(event.int("id"), Some(7));
    assert_eq!(event.int("attacker"), Some(2));
    assert_eq!(event.float("amount"), Some(30.0));
    assert_eq!(event.float("remaining"), Some(70.0));
}

#[test]
fn enemy_api_rejects_invalid_ids_paths_health_and_coordinates() {
    let scripts = [
        r#"fn init(g) { g.spawn_enemy(-1, [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(4294967296, [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0, 0.0, 0.0], 0.0, 0.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0, 0.0, 0.0], 0.0, -1.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0/0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0, 0.0, 0.0], 0.0/0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy_with_model(1, "", "", [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy_with_model(1, "models/enemy.bin", "", [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy_with_model(1, "models/enemy.md3", "models/enemy.skin", [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy_with_model(1, "models/enemy.iqm", "models/enemy", [0.0, 0.0, 0.0], 0.0, 100.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0, 0.0, 0.0], 0.0, 100.0); g.apply_enemy_damage(1, 0.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.spawn_enemy(1, [0.0, 0.0, 0.0], 0.0, 100.0); g.apply_enemy_damage(1, -10.0); } fn tick(g) {}"#,
        r#"fn init(g) { g.enemy_health(99); } fn tick(g) {}"#,
        r#"fn init(g) { g.clear_enemy(99); } fn tick(g) {}"#,
        r#"fn init(g) { g.set_enemy_visible(99, true); } fn tick(g) {}"#,
        r#"fn init(g) { g.apply_enemy_damage(99, 10.0); } fn tick(g) {}"#,
    ];

    for script in scripts {
        let error = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1)
            .expect_err("invalid enemy script should fail");
        assert!(!error.to_string().is_empty(), "{error}");
    }
}

#[test]
fn script_errors_surface_as_results() {
    let error = GameHost::new(SCRIPT, Arc::new(Floor), &[], &[], None, 1)
        .expect_err("init throws without spawns");
    assert!(error.to_string().contains("no spawns"), "{error}");
    let missing = GameHost::new("fn tick(g) {}", Arc::new(Floor), &[], &[], None, 1);
    assert!(missing.is_err(), "init is a required hook");
}

#[test]
fn freeplay_gametype_spawns_pickups_but_bomb_hides_them() {
    use qf_sim::entities::Gametype;

    let entities = [relay(&[
        ("classname", "item_health_small"),
        ("origin", "0 0 24"),
    ])];
    let script = "fn init(g) {} fn tick(g) {}";

    let freeplay = GameHost::new_for_gametype(
        script,
        Arc::new(Floor),
        &entities,
        &[],
        None,
        &Gametype::freeplay(),
        1,
    )
    .unwrap();
    assert_eq!(freeplay.entity_visibility(), vec![(0, true)]);

    let bomb = GameHost::new_for_gametype(
        script,
        Arc::new(Floor),
        &entities,
        &[],
        None,
        &Gametype::bomb(),
        1,
    )
    .unwrap();
    assert_eq!(bomb.entity_visibility(), vec![(0, false)]);
}

#[test]
fn adding_a_spectator_is_dead_noclip_and_rhai_can_identify_it() {
    let script = r#"
    fn init(g) {}
    fn tick(g) {}
    fn on_command(g, id, name, args) {
        if name == "check_spectator" {
            g.emit("spectator_check", #{ value: g.is_spectator(id) });
            true
        } else {
            false
        }
    }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let id = host.add_player(Team::Spectator).unwrap();

    assert!(host.noclip(id));
    assert!(!host.player(id).alive);
    assert!(host.command(id, "check_spectator", "").unwrap());
    let event = host
        .take_events()
        .into_iter()
        .find(|e| e.kind == "spectator_check")
        .unwrap();
    assert_eq!(event.fields.get("value"), Some(&Value::Bool(true)));
}

#[test]
fn set_team_ghosts_and_clears_inventory_then_spawn_restores_playing_state() {
    let script = r#"
    fn init(g) {}
    fn tick(g) {}
    fn on_command(g, id, name, args) {
        if name == "load" {
            g.give_weapon(id, "rl", 10);
            true
        } else if name == "spectate" {
            g.set_team(id, 2);
            true
        } else if name == "play" {
            g.set_team(id, 0);
            g.spawn_at(id, [10.0, 20.0, 24.0], 90.0);
            true
        } else {
            false
        }
    }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let id = host.add_player(Team::Alpha).unwrap();

    assert!(host.command(id, "load", "").unwrap());
    assert!(
        host.inventory(id)
            .unwrap()
            .owns(qf_sim::combat::WeaponId::RocketLauncher)
    );

    assert!(host.command(id, "spectate", "").unwrap());
    let spectator = host.player(id);
    assert_eq!(spectator.team, Team::Spectator);
    assert!(!spectator.alive);
    assert_eq!(spectator.health, 0.0);
    assert_eq!(spectator.armor, 0.0);
    assert_eq!(host.inventory(id).unwrap().owned().count(), 0);
    assert!(host.noclip(id));

    assert!(host.command(id, "play", "").unwrap());
    assert_eq!(host.player(id).team, Team::Alpha);
    assert!(host.player(id).alive);
    assert!(!host.noclip(id));
}

#[test]
fn infinite_ammo_fires_repeatedly_without_consuming_ammo() {
    use qf_sim::combat::WeaponId;
    use qf_sim::combat::firing::PlayerInput;

    let script = r#"
    fn init(g) {}
    fn on_player_joined(g, id) {
        g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
        g.give_weapon(id, "rl", 10);
        g.set_infinite_ammo(id, true);
    }
    fn tick(g) {}
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let id = host.add_player(Team::Alpha).unwrap();

    assert_eq!(
        host.inventory(id).unwrap().ammo(WeaponId::RocketLauncher),
        10
    );
    host.push_weapon_input(
        id,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    for _ in 0..20 {
        host.tick().unwrap();
    }
    assert_eq!(
        host.inventory(id).unwrap().ammo(WeaponId::RocketLauncher),
        10
    );
}

#[test]
fn last_movement_outcome_distinguishes_walkers_and_noclip_spectators() {
    use qf_sim::movement::walk::WalkCommand;

    let script = r#"
    fn init(g) {}
    fn on_player_joined(g, id) { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
    fn tick(g) {}
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let id = host.add_player(Team::Alpha).unwrap();
    host.push_input(
        id,
        WalkCommand {
            forward: 1.0,
            ..WalkCommand::default()
        },
    );
    host.tick().unwrap();
    assert!(host.last_outcome(id).is_some());

    let spectator_script = "fn init(g) {} fn tick(g) {}";
    let mut spectator_host =
        GameHost::new(spectator_script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    let spectator = spectator_host.add_player(Team::Spectator).unwrap();
    spectator_host.push_input(
        spectator,
        WalkCommand {
            forward: 1.0,
            ..WalkCommand::default()
        },
    );
    spectator_host.tick().unwrap();
    assert!(spectator_host.last_outcome(spectator).is_none());
}

struct Boxes(Vec<(Vec3, Vec3)>);

impl qf_sim::entities::BrushModels for Boxes {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        self.0.get(index).copied()
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        self.0.get(index).is_some_and(|(lo, hi)| {
            (0..3).all(|axis| {
                maxs[axis] > lo[axis] + origin[axis] && mins[axis] < hi[axis] + origin[axis]
            })
        })
    }
}

struct FloorWall;

impl PmoveWorld for FloorWall {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        let wall_min = Vec3::new(100.0, -64.0, 0.0);
        let wall_max = Vec3::new(164.0, 64.0, 256.0);
        let overlaps = |point: Vec3| {
            (0..3).all(|axis| {
                point[axis] + maxs[axis] > wall_min[axis]
                    && point[axis] + mins[axis] < wall_max[axis]
            })
        };
        let mut trace = PmTrace::miss(end);
        if overlaps(start) {
            trace.start_solid = true;
            trace.all_solid = true;
            trace.fraction = 0.0;
            trace.end_position = start;
        } else if overlaps(end) {
            trace.fraction = 0.5;
            trace.end_position = start.lerp(end, 0.5);
            trace.plane_normal = -Vec3::X;
        } else {
            let (from, to) = (start[2] + mins[2], end[2] + mins[2]);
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
        }
        trace
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        u32::from(point[2] < 0.0)
    }
}

fn damage_script(use_line: &str) -> String {
    format!(
        r#"fn init(g) {{}}
fn on_player_joined(g, id) {{ g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }}
fn tick(g) {{ {use_line} }}
fn on_damage(g, victim, attacker, amount) {{
    g.emit("damage", #{{ victim: victim, attacker: attacker, amount: amount }});
    g.apply_damage(victim, amount);
}}"#
    )
}

fn model_host(script: &str, entities: &[Entity], world: Arc<dyn qf_game::GameWorld>) -> GameHost {
    let boxes: Arc<Boxes> = Arc::new(Boxes(vec![
        (Vec3::ZERO, Vec3::ZERO),
        (Vec3::new(-32.0, -32.0, -32.0), Vec3::new(32.0, 32.0, 32.0)),
        (Vec3::new(0.0, -32.0, 0.0), Vec3::new(64.0, 32.0, 128.0)),
    ]));
    GameHost::with_models(script, world, boxes, entities, &[], None, 1).unwrap()
}

#[test]
fn trigger_hurt_damage_is_attributed_to_the_real_slot() {
    let hurt = relay(&[
        ("classname", "trigger_hurt"),
        ("model", "*1"),
        ("dmg", "10"),
    ]);
    let mut host = model_host(&damage_script(""), &[hurt], Arc::new(Floor));
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.set_player_motion(0, Vec3::new(-200.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
    host.set_player_motion(1, Vec3::new(0.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);

    host.tick().unwrap();

    let damage = host
        .take_events()
        .into_iter()
        .find(|event| event.kind == "damage")
        .expect("slot 1 hurt callback");
    assert_eq!(damage.int("victim"), Some(1));
    assert_eq!(damage.int("attacker"), Some(-1));
    assert_eq!(host.player(0).health, 100.0);
    assert!(host.player(1).health < 100.0);
}

#[test]
fn mover_crush_damage_is_attributed_to_the_real_slot() {
    let door = relay(&[
        ("classname", "func_door"),
        ("model", "*2"),
        ("speed", "100"),
        ("dmg", "2"),
    ]);
    let script = damage_script("if g.now() == 8 { g.use_entity(0); }");
    let mut host = model_host(&script, &[door], Arc::new(FloorWall));
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.set_player_motion(0, Vec3::new(-500.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
    host.set_player_motion(1, Vec3::new(84.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);

    for _ in 0..40 {
        host.tick().unwrap();
    }

    let damages: Vec<_> = host
        .take_events()
        .into_iter()
        .filter(|event| event.kind == "damage")
        .collect();
    assert!(!damages.is_empty(), "slot 1 should be crushed");
    assert!(damages.iter().all(|event| event.int("victim") == Some(1)));
    assert_eq!(host.player(0).health, 100.0);
}

#[test]
fn teleporting_slot_zero_telefrags_the_other_slot() {
    let teleport = relay(&[
        ("classname", "trigger_teleport"),
        ("model", "*1"),
        ("target", "destination"),
    ]);
    let destination = relay(&[
        ("classname", "info_teleport_destination"),
        ("targetname", "destination"),
        ("origin", "100 0 24"),
    ]);
    let mut host = model_host(
        &damage_script(""),
        &[teleport, destination],
        Arc::new(Floor),
    );
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.set_player_motion(0, Vec3::new(0.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
    host.set_player_motion(1, Vec3::new(100.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);

    host.tick().unwrap();

    let events = host.take_sim_events();
    assert!(events.iter().any(|event| matches!(
        event,
        qf_sim::sim::SimEvent::Damage(qf_sim::combat::DamageRequest {
            victim: 1,
            cause: qf_sim::combat::DamageCause::Telefrag,
            ..
        })
    )));
}

#[test]
fn lethal_radius_damage_emits_blast_damage_and_killed_events() {
    let script = r#"
fn init(g) {}
fn tick(g) {
    for hit in g.radius_damage([0.0, 0.0, 32.0], 100.0, 1000.0, false) {
        this.on_damage(g, hit.victim, -1, hit.amount);
    }
}
fn on_damage(g, victim, attacker, amount) {
    g.apply_damage(victim, amount);
}
"#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 1).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.set_alive(0, true);
    host.set_player_motion(0, Vec3::new(0.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);

    host.tick().unwrap();

    assert!(!host.player(0).alive);
    let events = host.take_sim_events();
    assert_eq!(
        events
            .iter()
            .filter(|event| matches!(
                event,
                qf_sim::sim::SimEvent::Damage(qf_sim::combat::DamageRequest {
                    victim: 0,
                    attacker: None,
                    cause: qf_sim::combat::DamageCause::Blast,
                    ..
                })
            ))
            .count(),
        1
    );
    assert_eq!(
        events
            .iter()
            .filter(|event| matches!(
                event,
                qf_sim::sim::SimEvent::Killed {
                    victim: 0,
                    attacker: None,
                    cause: qf_sim::combat::DamageCause::Blast,
                }
            ))
            .count(),
        1
    );
}
#[test]
fn script_target_kill_without_activator_does_not_kill_slot_zero() {
    let kill = relay(&[("classname", "target_kill")]);
    let script = damage_script("if g.now() == 8 { g.use_entity(0); }");
    let mut host = model_host(&script, &[kill], Arc::new(Floor));
    host.add_player(Team::Alpha).unwrap();

    host.tick().unwrap();

    assert!(
        host.take_events()
            .iter()
            .all(|event| event.kind != "damage")
    );
    assert!(host.player(0).alive);
    assert!(host.take_sim_events().iter().all(|event| !matches!(
        event,
        qf_sim::sim::SimEvent::Damage(_) | qf_sim::sim::SimEvent::Killed { .. }
    )));
}
#[test]
fn script_killbox_kills_only_the_player_inside_its_volume() {
    let killbox = relay(&[("classname", "func_killbox"), ("model", "*1")]);
    let script = damage_script("if g.now() == 8 { g.use_entity(0); }");
    let mut host = model_host(&script, &[killbox], Arc::new(Floor));
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.set_player_motion(0, Vec3::new(-200.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
    host.set_player_motion(1, Vec3::new(0.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);

    host.tick().unwrap();

    let victims: Vec<_> = host
        .take_events()
        .into_iter()
        .filter(|event| event.kind == "damage")
        .map(|event| event.int("victim").unwrap())
        .collect();
    assert_eq!(
        victims,
        [1],
        "killbox selects the overlapping slot synchronously"
    );
    assert!(host.player(0).alive);
    assert!(!host.player(1).alive);
    let killed: Vec<_> = host
        .take_sim_events()
        .into_iter()
        .filter_map(|event| match event {
            qf_sim::sim::SimEvent::Killed {
                victim,
                cause: qf_sim::combat::DamageCause::Telefrag,
                ..
            } => Some(victim),
            _ => None,
        })
        .collect();
    assert_eq!(killed, [1]);
}

#[test]
fn stale_bomb_site_index_getter_returns_a_script_error() {
    let script = r#"
fn init(g) {
    g.add_bomb_site("A", [0.0, 0.0, 0.0], [], []);
    let site = g.bomb_sites()[0];
    g.clear_bomb_sites();
    let index = site.index;
}
fn tick(g) {}
"#;
    let error = match GameHost::new(script, Arc::new(Floor), &[], &[], None, 1) {
        Ok(_) => panic!("stale site handle unexpectedly remained valid"),
        Err(error) => error,
    };
    assert!(error.to_string().contains("no such bomb site 0"));
}
#[test]
fn entity_handles_use_catalog_order_and_typed_fields() {
    let entities = [
        relay(&[
            ("classname", "target_relay"),
            ("targetname", "Source"),
            ("target", "Destination"),
            ("origin", "1 2 3"),
            ("model", "*0"),
            ("custom", "value"),
        ]),
        relay(&[
            ("classname", "target_relay"),
            ("targetname", "Destination"),
            ("origin", "4 5 6"),
        ]),
        relay(&[("classname", "Other"), ("targetname", "Source")]),
    ];
    let models = [Model {
        mins: [-1.0, -2.0, -3.0],
        maxs: [4.0, 5.0, 6.0],
        first_face: 0,
        num_faces: 0,
        first_brush: 0,
        num_brushes: 0,
    }];
    let script = r#"
        fn init(g) {
            let class = g.entities_by_classname("TARGET_RELAY");
            let targets = g.entities_by_targetname("sOuRcE");
            let first = class[0];
            g.emit("catalog", #{
                count: class.len(), first: first.index, second: class[1].index,
                target0: targets[0].index, target1: targets[1].index,
                classname: first.classname, origin: first.origin,
                mins: first.bounds.mins, maxs: first.bounds.maxs,
                custom: first.prop("custom"), used: g.use_entity(targets[0])
            });
        }
        fn tick(g) {}
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &entities, &models, None, 1).unwrap();
    let events = host.take_events();
    let catalog = events.iter().find(|event| event.kind == "catalog").unwrap();
    assert_eq!(catalog.int("count"), Some(2));
    assert_eq!(catalog.int("first"), Some(0));
    assert_eq!(catalog.int("second"), Some(1));
    assert_eq!(catalog.int("target0"), Some(0));
    assert_eq!(catalog.int("target1"), Some(2));
    assert_eq!(catalog.text("classname"), Some("target_relay"));
    assert_eq!(catalog.vec3("origin"), Some(Vec3::new(1.0, 2.0, 3.0)));
    assert_eq!(catalog.vec3("mins"), Some(Vec3::new(-1.0, -2.0, -3.0)));
    assert_eq!(catalog.vec3("maxs"), Some(Vec3::new(4.0, 5.0, 6.0)));
    assert_eq!(catalog.text("custom"), Some("value"));
    assert_eq!(catalog.fields.get("used"), Some(&Value::Bool(true)));
    let use_event = events.iter().find(|event| event.kind == "use").unwrap();
    assert_eq!(use_event.int("source"), Some(0));
    assert_eq!(use_event.int("target"), Some(1));
}

#[test]
fn player_handles_validate_and_preserve_integer_compatibility() {
    let script = r#"
        fn init(g) {}
        fn on_player_joined(g, id) {
            let player = g.player(id);
            g.set_health(player, 77.0);
            g.emit("player", #{
                count: g.players().len(), id: player.id, same: player == 0,
                reverse: 0 == player, team: g.team(player), origin: g.origin(player)
            });
        }
        fn tick(g) { g.player(99); }
    "#;
    let mut host = GameHost::new(script, Arc::new(Floor), &[], &[], None, 2).unwrap();
    host.add_player(Team::Alpha).unwrap();
    assert_eq!(host.player(0).health, 77.0);
    let event = host
        .take_events()
        .into_iter()
        .find(|event| event.kind == "player")
        .unwrap();
    assert_eq!(event.int("count"), Some(1));
    assert_eq!(event.int("id"), Some(0));
    assert_eq!(event.fields.get("same"), Some(&Value::Bool(true)));
    assert_eq!(event.fields.get("reverse"), Some(&Value::Bool(true)));
    assert_eq!(event.vec3("origin"), Some(Vec3::ZERO));

    assert!(host.tick().is_err());
    assert_eq!(host.faults(), 1);
    let faults = host.take_events();
    assert!(faults.iter().any(|event| {
        event.kind == "script_fault"
            && event
                .text("message")
                .is_some_and(|m| m.contains("no such player 99"))
    }));
}

#[test]
fn host_scope_is_restored_after_fault_and_between_nested_hosts() {
    let faulty = r#"
        fn init(g) {}
        fn tick(g) { g.emit("before", #{}); throw "fault"; }
    "#;
    let healthy = r#"
        fn init(g) {}
        fn tick(g) { g.emit("healthy", #{ count: g.player_count() }); }
    "#;
    let mut first = GameHost::new(faulty, Arc::new(Floor), &[], &[], None, 3).unwrap();
    assert!(first.tick().is_err());
    let mut second = GameHost::new(healthy, Arc::new(Floor), &[], &[], None, 4).unwrap();
    second.tick().unwrap();
    assert_eq!(second.now_ms(), qf_game::TICK_MS);
    assert!(
        second
            .take_events()
            .iter()
            .any(|event| event.kind == "healthy" && event.int("count") == Some(0))
    );
    assert_eq!(first.now_ms(), qf_game::TICK_MS);
    assert!(first.tick().is_err());
    assert_eq!(first.faults(), 2);
}
