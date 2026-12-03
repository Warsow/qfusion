mod common;

use common::{Harness, bomb_map, entity, test_match, walk, world_models};
use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_protocol::GametypeHudWire;
use qf_server::ServerResult;
use qf_server::bot::{BotContext, BotDecision, BotProgram};
use qf_server::gametype::{BOMB_SCRIPT, FREEPLAY_SCRIPT, ScriptValue};
use qf_sim::combat::{PlayerInput, Team, WeaponId};
use qf_sim::movement::pmove::{PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP};
use std::sync::{Arc, Mutex};

fn point(x: f32, y: f32, z: f32) -> Vec3 {
    Vec3::new(x, y, z)
}

fn simple_map() -> Vec<Entity> {
    vec![
        entity(&[("classname", "worldspawn"), ("gravity", "850")]),
        entity(&[
            ("classname", "info_player_deathmatch"),
            ("origin", "0 0 24"),
        ]),
        entity(&[
            ("classname", "info_player_deathmatch"),
            ("origin", "128 0 24"),
        ]),
    ]
}

fn test_script() -> &'static str {
    r#"
        fn spawn_filter() { #{ mode_tag: "test", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { this.calls = 0; }
        fn tick(g) { }
        fn on_player_joined(g, id) { g.spawn_at(id, [id * 100.0, 0.0, 24.0], 0.0); g.set_health(id, 100.0); g.set_armor(id, 0.0); }
        fn on_command(g, id, name, args) {
            if name == "nested" { this.on_damage(g, 1, 0, 10.0, "weapon"); return true; }
            false
        }
        fn on_damage(g, victim, attacker, amount, cause) {
            this.calls += 1;
            g.apply_damage(victim, amount);
            g.emit("announcement", #{ text: "damage:" + victim.to_string() });
            if victim == 1 { this.on_damage(g, 0, attacker, amount, cause); }
        }
    "#
}

#[test]
fn freeplay_suicide_respawns_in_the_same_server_tick_with_full_infinite_loadout() {
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        FREEPLAY_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        21,
    ));
    h.add_human(0, "freeplay", Team::Alpha);
    h.tick();

    let before = h.local(0);
    let inventory = before.inventory.expect("freeplay inventory");
    assert!(before.alive);
    assert!(inventory.infinite_ammo());
    let expected = [
        WeaponId::Gunblade,
        WeaponId::Machinegun,
        WeaponId::Riotgun,
        WeaponId::GrenadeLauncher,
        WeaponId::RocketLauncher,
        WeaponId::Plasmagun,
        WeaponId::Lasergun,
        WeaponId::Electrobolt,
        WeaponId::Shockwave,
    ];
    for weapon in expected {
        assert!(
            inventory.owns(weapon),
            "freeplay must grant {}",
            weapon.def().name
        );
        let expected_ammo = if weapon == WeaponId::Gunblade { 0 } else { 100 };
        assert_eq!(
            inventory.ammo(weapon),
            expected_ammo,
            "{} starts with the complete freeplay allotment",
            weapon.def().name
        );
    }

    let tick_before = h.frame().server_tick;
    assert!(h.command(0, "suicide", ""));
    h.tick();
    assert_eq!(h.frame().server_tick, tick_before + 1);
    assert!(
        h.local(0).alive,
        "the freeplay suicide command immediately respawns its player"
    );
    assert_eq!(h.local(0).health, 100);
    assert!(h.local(0).inventory.unwrap().infinite_ammo());
}

#[test]
fn due_timer_payloads_are_delivered_once_in_stable_id_order() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "timer-test", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) {
            g.schedule_timer(0, 0, "test", 17);
            g.schedule_timer(0, 0, "test", 23);
        }
        fn tick(g) {
            for timer in g.take_due_timers() {
                g.emit("announcement", #{ text: timer.payload.to_string() });
            }
        }
    "#;
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        script,
        &map,
        &models,
        common::SyntheticWorld::default(),
        1,
    ));
    h.add_human(0, "timer", Team::Alpha);
    h.tick();
    assert!(
        h.events.is_empty(),
        "timers are not visible before the first Sim boundary"
    );
    h.tick();
    let payloads: Vec<_> = h
        .events
        .iter()
        .filter_map(common::announcement_text)
        .collect();
    assert_eq!(payloads, ["17", "23"]);
    h.ticks(2);
    assert_eq!(
        h.events
            .iter()
            .filter_map(common::announcement_text)
            .count(),
        2,
        "one-shot timers are drained exactly once"
    );
}

#[test]
fn damage_callbacks_may_nest_without_losing_outer_or_inner_effects() {
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        test_script(),
        &map,
        &models,
        common::SyntheticWorld::default(),
        4,
    ));
    h.add_human(0, "outer", Team::Alpha);
    h.add_human(1, "inner", Team::Beta);
    h.tick();
    assert!(h.command(0, "nested", ""));
    h.tick();

    assert_eq!(h.local(1).health, 90);
    assert_eq!(h.local(0).health, 90);
    let nested: Vec<_> = h
        .events
        .iter()
        .filter_map(common::announcement_text)
        .collect();
    assert_eq!(
        nested,
        ["damage:1", "damage:0"],
        "the nested callback completes in deterministic call order"
    );
}

#[test]
fn identical_server_runs_have_identical_hashes_and_input_changes_diverge() {
    fn replay(forward: f32) -> Vec<u64> {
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
            0xDE7,
        ));
        h.add_human(0, "alpha", Team::Alpha);
        h.add_human(1, "beta", Team::Beta);
        h.tick();
        h.start_match();
        h.run_until(1_400, |h| h.bomb_hud(0).round_state == "round");
        let mut hashes = Vec::new();
        for _ in 0..32 {
            h.tick_with(&[(0, walk(0.0, forward), PlayerInput::default())]);
            hashes.push(h.hash());
        }
        hashes
    }

    let first = replay(0.0);
    let second = replay(0.0);
    assert_eq!(
        first, second,
        "same seed and public input sequence reproduces every server hash"
    );
    assert_ne!(
        first,
        replay(1.0),
        "movement input must affect the canonical server hash"
    );
}

#[test]
fn gametype_observes_pre_step_time_but_publication_contains_post_sim_state() {
    let script = r#"
        fn spawn_filter() { #{ mode_tag: "publication-test", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { this.tick_seen = 0; }
        fn tick(g) {
            this.tick_seen = g.now();
            g.set_health(0, 37.0);
            g.emit("announcement", #{ text: g.now().to_string() });
        }
        fn on_player_joined(g, id) { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
    "#;
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        script,
        &map,
        &models,
        common::SyntheticWorld::default(),
        3,
    ));
    h.add_human(0, "publication", Team::Alpha);
    h.tick_with(&[(0, walk(0.0, 1.0), PlayerInput::default())]);

    let frame = h.frame();
    assert_eq!(frame.server_tick, 1);
    assert_eq!(frame.replication.server_tick, 1);
    assert_eq!(
        h.local(0).health,
        37,
        "pre-Sim gametype mutation is present in the committed publication"
    );
    assert_eq!(
        common::announcement_text(&h.events[0]),
        Some("0"),
        "the gametype tick sees the pre-step clock"
    );
    assert_eq!(h.local(0).pmove.origin[2], 24.0);
    assert!(matches!(h.hud(0), GametypeHudWire::Freeplay { .. }));
}

const HUD_DENY_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "deny", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) { g.set_movement_locked(false); }
fn tick(g) { }
fn on_player_joined(g, id) { g.give_weapon(id, "mg", 100); g.select_weapon(id, "mg"); }
fn hud(g, id) { #{ gametype: "freeplay", match_state: "playing", can_shoot: false } }
"#;

const ALTERNATING_PERMISSION_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "alternating", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) { this.phase = 0; g.set_movement_locked(false); }
fn tick(g) { this.phase += 1; }
fn on_player_joined(g, id) { g.give_weapon(id, "mg", 100); g.select_weapon(id, "mg"); }
fn hud(g, id) { #{ gametype: "freeplay", match_state: "playing", can_shoot: this.phase % 2 == 1 } }
"#;

const ORDER_INDEPENDENT_HUD_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "query-order", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) { this.calls = 0; g.set_movement_locked(false); }
fn tick(g) { }
fn hud(g, id) { this.calls += 1; #{ gametype: "freeplay", match_state: "playing", can_shoot: this.calls == 1 } }
"#;
const MOVEMENT_LOCK_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "lock-test", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) { this.ticks = 0; g.set_movement_locked(false); }
fn tick(g) {
    this.ticks += 1;
    if this.ticks == 2 { g.set_movement_locked(true); }
    if this.ticks == 4 { g.set_movement_locked(false); }
}
fn hud(g, id) { #{ gametype: "freeplay", can_shoot: false } }
"#;

struct FireProbeBot {
    observations: Arc<Mutex<Vec<bool>>>,
}

impl FireProbeBot {
    fn observe(&self, b: &mut BotContext<'_>) -> ServerResult<()> {
        let ScriptValue::Bool(can_shoot) = b.call("can_shoot", &[])? else {
            panic!("can_shoot observation must be boolean");
        };
        self.observations.lock().unwrap().push(can_shoot);
        Ok(())
    }
}

impl BotProgram for FireProbeBot {
    fn init_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<()> {
        self.observe(b)
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        self.observe(b)?;
        let mut decision = BotDecision::neutral();
        decision.weapon.fire = true;
        Ok(decision)
    }

    fn state_hash(&self) -> u64 {
        0
    }
}

fn fired_count(h: &Harness, slot: u8) -> usize {
    h.events
        .iter()
        .filter(|event| {
            matches!(event,
                qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player, .. })
                    if *player == usize::from(slot)
            )
        })
        .count()
}

#[test]
fn gametype_hud_can_shoot_gates_human_and_bot_fire_and_matches_wire_snapshot() {
    let models = world_models(false);
    let map = simple_map();
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        HUD_DENY_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0x51,
    ));
    h.add_human(0, "human", Team::Alpha);
    h.add_bot(
        1,
        "bot",
        Box::new(FireProbeBot {
            observations: observations.clone(),
        }),
    );
    h.tick();
    h.tick_with(&[(
        0,
        walk(0.0, 0.0),
        PlayerInput {
            select: Some(WeaponId::Machinegun),
            fire: true,
            ..PlayerInput::default()
        },
    )]);
    h.ticks(8);

    for slot in [0, 1] {
        assert!(!h.local(slot).can_shoot);
        assert!(matches!(
            h.hud(slot),
            GametypeHudWire::Freeplay { can_shoot: false }
        ));
        assert_eq!(fired_count(&h, slot), 0);
    }
    assert!(observations.lock().unwrap().contains(&false));
}

#[test]
fn alternating_rule_permission_uses_one_epoch_for_bots_inputs_and_publication() {
    let models = world_models(false);
    let map = simple_map();
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        ALTERNATING_PERMISSION_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0xA11,
    ));
    h.add_human(0, "human", Team::Alpha);
    h.add_bot(
        1,
        "bot",
        Box::new(FireProbeBot {
            observations: observations.clone(),
        }),
    );
    h.tick();
    for index in 0..8 {
        let before_human = fired_count(&h, 0);
        let before_bot = fired_count(&h, 1);
        h.tick_with(&[(
            0,
            walk(0.0, 0.0),
            PlayerInput {
                fire: true,
                ..PlayerInput::default()
            },
        )]);
        let allowed = index % 2 != 0;
        assert_eq!(h.local(0).can_shoot, allowed);
        assert_eq!(h.local(1).can_shoot, allowed);
        assert!(matches!(
            h.hud(0),
            GametypeHudWire::Freeplay { can_shoot } if can_shoot == allowed
        ));
        assert!(matches!(
            h.hud(1),
            GametypeHudWire::Freeplay { can_shoot } if can_shoot == allowed
        ));
        assert_eq!(observations.lock().unwrap().last(), Some(&allowed));
        if !allowed {
            assert_eq!(fired_count(&h, 0), before_human);
            assert_eq!(fired_count(&h, 1), before_bot);
        }
    }
}

#[test]
fn read_only_hud_mutation_is_order_independent_for_every_slot() {
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        ORDER_INDEPENDENT_HUD_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0xA12,
    ));
    h.add_human(1, "second", Team::Beta);
    h.add_human(0, "first", Team::Alpha);
    h.tick();
    for slot in [0, 1] {
        assert!(h.local(slot).can_shoot);
        assert!(matches!(
            h.hud(slot),
            GametypeHudWire::Freeplay { can_shoot: true }
        ));
    }
}
#[test]
fn human_held_fire_is_cleared_when_a_command_is_missing() {
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        FREEPLAY_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0x52,
    ));
    h.add_human(0, "human", Team::Alpha);
    h.tick();

    for tick in 0..80 {
        let weapon = PlayerInput {
            select: (tick == 0).then_some(WeaponId::Machinegun),
            fire: true,
            ..PlayerInput::default()
        };
        h.tick_with(&[(0, walk(0.0, 0.0), weapon)]);
        if fired_count(&h, 0) > 0 {
            break;
        }
    }
    let fired = fired_count(&h, 0);
    assert!(fired > 0, "the held fire command should produce a shot");
    h.ticks(80);
    assert_eq!(
        fired_count(&h, 0),
        fired,
        "idle ticks must release held fire"
    );
}

#[test]
fn movement_lock_uses_reversible_per_slot_stats_without_teleporting() {
    let models = world_models(false);
    let map = simple_map();
    let mut h = Harness::new(test_match(
        MOVEMENT_LOCK_SCRIPT,
        &map,
        &models,
        common::SyntheticWorld::default(),
        0x53,
    ));
    h.add_human(0, "first", Team::Alpha);
    h.tick();
    let unlocked = h.local(0);
    let original_stats = unlocked.pmove.stats;

    h.tick();
    let locked = h.local(0);
    assert_eq!(locked.teleport_seq, unlocked.teleport_seq);
    assert_eq!(locked.pmove.stats.max_speed, 100);
    assert_eq!(locked.pmove.stats.dash_speed, 0);
    assert_eq!(locked.pmove.stats.jump_speed, original_stats.jump_speed);
    assert_eq!(
        locked.pmove.stats.wall_jump_time,
        original_stats.wall_jump_time
    );
    assert_eq!(
        locked.pmove.stats.no_user_control,
        original_stats.no_user_control
    );
    assert_eq!(
        locked.pmove.stats.features & (PMFEAT_JUMP | PMFEAT_DASH | PMFEAT_WALLJUMP),
        0
    );

    h.add_human(1, "joining-while-locked", Team::Beta);
    h.tick();
    let late_locked = h.local(1);
    assert_eq!(late_locked.pmove.stats.max_speed, 100);
    assert_eq!(late_locked.pmove.stats.dash_speed, 0);
    assert_eq!(
        late_locked.pmove.stats.features & (PMFEAT_JUMP | PMFEAT_DASH | PMFEAT_WALLJUMP),
        0
    );

    h.tick();
    let restored = h.local(0);
    let late_restored = h.local(1);
    assert_eq!(restored.teleport_seq, unlocked.teleport_seq);
    assert_eq!(restored.pmove.stats, original_stats);
    assert_eq!(late_restored.pmove.stats.max_speed, 320);
    assert!(late_restored.pmove.stats.jump_speed > 0);
    assert!(late_restored.pmove.stats.dash_speed > 0);
}

const CARRIED_BOMB_HUD_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "bomb-hud-test", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) { g.set_movement_locked(false); }
fn tick(g) { }
fn on_player_joined(g, id) {
    if id == 0 { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
    else { g.spawn_at(id, [1_000.0, 0.0, 24.0], 180.0); }
}
fn hud(g, id) {
    #{
        gametype: "bomb",
        match_state: "playing",
        round_state: "round",
        bomb: "carried",
        bomb_carrier: 0,
        carrying: id == 0,
        bomb_origin: g.origin(0),
        tracking: g.origin(0),
        can_shoot: false,
    }
}
fn public_objectives(g, id) { [#{ kind: "tracker", label: "Tracking alias", origin: g.origin(0) }] }
"#;

struct BombHudProbeBot {
    origin_visible: Arc<Mutex<Vec<bool>>>,
    objectives_visible: Arc<Mutex<Vec<bool>>>,
    enemies_visible: Arc<Mutex<Vec<bool>>>,
}

impl BombHudProbeBot {
    fn observe(&self, b: &mut BotContext<'_>) -> ServerResult<()> {
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("HUD observation must be a map");
        };
        self.origin_visible
            .lock()
            .unwrap()
            .push(hud.contains_key("bomb_origin") || hud.contains_key("tracking"));
        let ScriptValue::Array(objectives) = b.call("objectives", &[])? else {
            panic!("objective observation must be an array");
        };
        self.objectives_visible
            .lock()
            .unwrap()
            .push(!objectives.is_empty());
        let ScriptValue::Array(enemies) = b.call("visible_enemies", &[])? else {
            panic!("enemy observation must be an array");
        };
        self.enemies_visible
            .lock()
            .unwrap()
            .push(!enemies.is_empty());
        Ok(())
    }
}

impl BotProgram for BombHudProbeBot {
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
fn recipient_roster_clears_and_restores_enemy_disclosure_on_los_transitions() {
    let models = world_models(false);
    let map = simple_map();
    let world = common::SyntheticWorld::with_wall(
        Vec3::new(400.0, -100.0, 0.0),
        Vec3::new(450.0, 100.0, 180.0),
    );
    let script = CARRIED_BOMB_HUD_SCRIPT
        .replace(
            "fn init(g) { g.set_movement_locked(false); }",
            "fn init(g) { this.phase = 0; g.set_movement_locked(false); }",
        )
        .replace(
            "fn tick(g) { }",
            r#"fn tick(g) {
    this.phase += 1;
    if this.phase == 2 { g.spawn_at(0, [800.0, 0.0, 24.0], 0.0); }
    if this.phase == 4 { g.spawn_at(0, [0.0, 0.0, 24.0], 0.0); }
}"#,
        );
    let mut h = Harness::new(test_match(&script, &map, &models, world, 0xA13));
    h.add_human(0, "carrier", Team::Alpha);
    h.add_bot(
        1,
        "defender",
        Box::new(FireProbeBot {
            observations: Arc::new(Mutex::new(Vec::new())),
        }),
    );
    h.tick();
    let hidden = h.frame();
    let hidden_carrier = hidden
        .roster_views
        .iter()
        .find(|(slot, _)| slot.as_u8() == 1)
        .unwrap()
        .1
        .iter()
        .find(|entry| entry.slot.as_u8() == 0)
        .unwrap();
    assert!(hidden_carrier.pose.is_none());
    assert!(!hidden_carrier.is_carrier);

    h.tick();
    let visible = h.frame();
    let visible_carrier = visible
        .roster_views
        .iter()
        .find(|(slot, _)| slot.as_u8() == 1)
        .unwrap()
        .1
        .iter()
        .find(|entry| entry.slot.as_u8() == 0)
        .unwrap();
    assert!(visible_carrier.pose.is_some());
    assert!(visible_carrier.is_carrier);
    assert!(matches!(
        visible_carrier.pose.as_ref().unwrap().inventory,
        qf_protocol::InventoryWire::Absent
    ));

    h.ticks(2);
    let hidden_again = h.frame();
    let hidden_again = hidden_again
        .roster_views
        .iter()
        .find(|(slot, _)| slot.as_u8() == 1)
        .unwrap()
        .1
        .iter()
        .find(|entry| entry.slot.as_u8() == 0)
        .unwrap();
    assert!(hidden_again.pose.is_none());
    assert!(!hidden_again.is_carrier);
}
#[test]
fn central_hud_boundary_hides_carried_bomb_origin_from_bot_observations() {
    let models = world_models(false);
    let map = simple_map();
    let world = common::SyntheticWorld::with_wall(
        Vec3::new(400.0, -100.0, 0.0),
        Vec3::new(450.0, 100.0, 180.0),
    );
    let origin_visible = Arc::new(Mutex::new(Vec::new()));
    let objectives_visible = Arc::new(Mutex::new(Vec::new()));
    let enemies_visible = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        CARRIED_BOMB_HUD_SCRIPT,
        &map,
        &models,
        world,
        0x54,
    ));
    h.add_human(0, "carrier", Team::Alpha);
    h.add_bot(
        1,
        "occluded-enemy",
        Box::new(BombHudProbeBot {
            origin_visible: origin_visible.clone(),
            objectives_visible: objectives_visible.clone(),
            enemies_visible: enemies_visible.clone(),
        }),
    );
    h.tick();
    h.tick();

    assert!(matches!(h.hud(0), GametypeHudWire::Bomb(hud) if hud.bomb_origin.is_some()));
    assert!(matches!(h.hud(1), GametypeHudWire::Bomb(hud) if hud.bomb_origin.is_none()));
    assert!(
        origin_visible
            .lock()
            .unwrap()
            .iter()
            .any(|visible| !visible),
        "bot HUD snapshots omit the hidden carried origin"
    );
    assert_eq!(objectives_visible.lock().unwrap().last(), Some(&false));
    assert_eq!(enemies_visible.lock().unwrap().last(), Some(&false));
    let frame = h.frame();
    let defender_roster = &frame
        .roster_views
        .iter()
        .find(|(slot, _)| slot.as_u8() == 1)
        .unwrap()
        .1;
    let hidden_carrier = defender_roster
        .iter()
        .find(|entry| entry.slot.as_u8() == 0)
        .unwrap();
    assert!(hidden_carrier.pose.is_none());
    assert!(!hidden_carrier.is_carrier);
    let carrier_roster = &frame
        .roster_views
        .iter()
        .find(|(slot, _)| slot.as_u8() == 0)
        .unwrap()
        .1;
    assert!(
        carrier_roster
            .iter()
            .find(|entry| entry.slot.as_u8() == 0)
            .unwrap()
            .pose
            .is_none()
    );
}
