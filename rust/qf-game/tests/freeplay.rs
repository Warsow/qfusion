mod common;

use std::sync::Arc;

use qf_content::bsp::entities::Entity;
use qf_game::{FREEPLAY_SCRIPT, GameHost};
use qf_math::{Bounds, Vec3};
use qf_sim::combat::Team;
use qf_sim::combat::firing::PlayerInput;
use qf_sim::combat::weapons::WeaponId;
use qf_sim::entities::Gametype;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::value::Value;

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
    GameHost::new_for_gametype(
        FREEPLAY_SCRIPT,
        Arc::new(Floor),
        entities,
        &[],
        None,
        &Gametype::freeplay(),
        5,
    )
    .unwrap()
}

fn host_with_bounds(entities: &[Entity], bounds: Bounds) -> GameHost {
    GameHost::new_for_gametype(
        FREEPLAY_SCRIPT,
        Arc::new(Floor),
        entities,
        &[],
        Some(bounds),
        &Gametype::freeplay(),
        5,
    )
    .unwrap()
}

fn team_map() -> Vec<Entity> {
    vec![
        entity(&[
            ("classname", "team_CTF_alphaspawn"),
            ("origin", "10 20 24"),
            ("angle", "45"),
        ]),
        entity(&[
            ("classname", "team_CTF_betaspawn"),
            ("origin", "200 20 24"),
            ("angle", "135"),
        ]),
    ]
}

#[test]
fn spawns_on_team_spawns_and_fallback_dm_spawns() {
    let mut h = host(&team_map());
    let alpha = h.add_player(Team::Alpha).unwrap();
    let beta = h.add_player(Team::Beta).unwrap();
    h.start_match().unwrap();

    assert_eq!(h.player(alpha).origin, Vec3::new(10.0, 20.0, 24.0));
    assert_eq!(h.player(beta).origin, Vec3::new(200.0, 20.0, 24.0));

    let fallback = vec![entity(&[
        ("classname", "info_player_start"),
        ("origin", "300 40 24"),
    ])];
    let mut fh = host(&fallback);
    let id = fh.add_player(Team::Alpha).unwrap();
    fh.start_match().unwrap();
    assert_eq!(fh.player(id).origin, Vec3::new(300.0, 40.0, 24.0));

    let mut empty = host(&[]);
    let id = empty.add_player(Team::Beta).unwrap();
    empty.start_match().unwrap();
    assert_eq!(empty.player(id).origin, Vec3::new(0.0, 0.0, 0.0));
}

#[test]
fn spectator_team_switching_is_authoritative_and_gives_full_inventory() {
    let mut h = host(&team_map());
    let id = h.add_player(Team::Spectator).unwrap();
    h.start_match().unwrap();

    let spec = h.player(id);
    assert!(!spec.alive);
    assert_eq!(spec.health, 0.0);
    assert_eq!(spec.armor, 0.0);
    assert!(h.noclip(id));

    h.change_team(id, Team::Alpha).unwrap();
    let alpha = h.player(id);
    assert!(alpha.alive);
    assert_eq!(alpha.health, 100.0);
    assert_eq!(alpha.armor, 100.0);
    assert!(!h.noclip(id));

    let inventory = h.inventory(id).unwrap();
    let names: Vec<&str> = inventory
        .owned()
        .map(|(weapon, _)| weapon.def().short_name)
        .collect();
    for expected in ["gb", "mg", "rg", "gl", "rl", "pg", "lg", "eb", "sw"] {
        assert!(names.contains(&expected), "missing {expected}: {names:?}");
    }

    h.change_team(id, Team::Beta).unwrap();
    assert!(h.player(id).alive);
    assert_eq!(h.player(id).team, Team::Beta);

    h.change_team(id, Team::Spectator).unwrap();
    assert!(!h.player(id).alive);
    assert_eq!(h.player(id).health, 0.0);
    assert_eq!(h.player(id).armor, 0.0);
    assert!(h.noclip(id));
}

#[test]
fn join_and_spectate_commands_balance_and_switch_teams() {
    let mut h = host(&team_map());
    let a = h.add_player(Team::Alpha).unwrap();
    let b = h.add_player(Team::Spectator).unwrap();

    assert!(h.command(b, "join", "beta").unwrap());
    assert_eq!(h.player(b).team, Team::Beta);

    assert!(h.command(a, "join", "any").unwrap());
    assert_eq!(h.player(a).team, Team::Alpha);

    assert!(h.command(a, "spectate", "").unwrap());
    assert_eq!(h.player(a).team, Team::Spectator);
    assert!(!h.player(a).alive);
    assert!(h.noclip(a));

    assert!(h.command(a, "spec", "").unwrap());
    assert_eq!(h.player(a).team, Team::Spectator);
}

#[test]
fn infinite_ammo_keeps_rocket_and_machinegun_ammunition() {
    let mut h = host(&team_map());
    let id = h.add_player(Team::Alpha).unwrap();

    assert_eq!(h.inventory(id).unwrap().ammo(WeaponId::RocketLauncher), 100);
    h.push_weapon_input(
        id,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    for _ in 0..20 {
        h.tick().unwrap();
    }
    assert_eq!(h.inventory(id).unwrap().ammo(WeaponId::RocketLauncher), 100);

    h.select_weapon(id, "mg").unwrap();
    h.push_weapon_input(
        id,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    for _ in 0..20 {
        h.tick().unwrap();
    }
    assert_eq!(h.inventory(id).unwrap().ammo(WeaponId::Machinegun), 100);
}

#[test]
fn self_damage_does_no_damage_but_friendly_fire_is_ignored() {
    let mut h = host(&team_map());
    let self_player = h.add_player(Team::Alpha).unwrap();
    let teammate = h.add_player(Team::Alpha).unwrap();

    h.damage(self_player, Some(self_player), 50.0).unwrap();
    assert_eq!(h.player(self_player).health, 100.0);

    h.damage(teammate, Some(self_player), 50.0).unwrap();
    assert_eq!(h.player(teammate).health, 100.0);
}

#[test]
fn enemy_kill_instantly_respawns_and_updates_stats() {
    let mut h = host(&team_map());
    let attacker = h.add_player(Team::Alpha).unwrap();
    let victim = h.add_player(Team::Beta).unwrap();

    h.damage(victim, Some(attacker), 1000.0).unwrap();

    let victim_player = h.player(victim);
    assert!(victim_player.alive);
    assert_eq!(victim_player.health, 100.0);
    assert_eq!(victim_player.armor, 100.0);
    assert_eq!(h.player(attacker).team, Team::Alpha);

    let events = h.take_events();
    let killed = events.iter().find(|e| e.kind == "killed").unwrap();
    assert_eq!(killed.int("victim"), Some(victim as i64));
    assert_eq!(killed.int("attacker"), Some(attacker as i64));

    let victim_hud = h.hud(victim).unwrap();
    assert_eq!(
        match victim_hud.get("deaths") {
            Some(Value::Int(v)) => Some(*v),
            _ => None,
        },
        Some(1)
    );
    let attacker_hud = h.hud(attacker).unwrap();
    assert_eq!(
        match attacker_hud.get("kills") {
            Some(Value::Int(v)) => Some(*v),
            _ => None,
        },
        Some(1)
    );
}

#[test]
fn suicide_and_void_deaths_instantly_respawn() {
    let mut h = host(&team_map());
    let id = h.add_player(Team::Alpha).unwrap();

    assert!(h.command(id, "suicide", "").unwrap());
    assert!(h.player(id).alive);
    assert_eq!(h.player(id).health, 100.0);
    assert_eq!(h.player(id).armor, 100.0);

    let suicide_events = h.take_events();
    let suicide = suicide_events.iter().find(|e| e.kind == "killed").unwrap();
    assert_eq!(suicide.int("victim"), Some(id as i64));
    assert_eq!(suicide.int("attacker"), Some(-1));

    let bounds = Bounds {
        mins: Vec3::new(-100.0, -100.0, -100.0),
        maxs: Vec3::new(100.0, 100.0, 100.0),
    };
    let mut vh = host_with_bounds(&team_map(), bounds);
    let vid = vh.add_player(Team::Alpha).unwrap();
    vh.set_player_motion(vid, Vec3::new(200.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
    vh.tick().unwrap();

    assert!(vh.player(vid).alive);
    assert_eq!(vh.player(vid).health, 100.0);
    assert_eq!(vh.player(vid).armor, 100.0);
    let void_events = vh.take_events();
    let void_kill = void_events.iter().find(|e| e.kind == "killed").unwrap();
    assert_eq!(void_kill.int("victim"), Some(vid as i64));
    assert_eq!(void_kill.int("attacker"), Some(-1));
}

#[test]
fn gametype_freeplay_spawns_map_pickups() {
    let entities = [entity(&[
        ("classname", "item_health_small"),
        ("origin", "0 0 24"),
    ])];
    let h = GameHost::new_for_gametype(
        FREEPLAY_SCRIPT,
        Arc::new(Floor),
        &entities,
        &[],
        None,
        &Gametype::freeplay(),
        1,
    )
    .unwrap();

    assert_eq!(h.entity_visibility(), vec![(0, true)]);
}
