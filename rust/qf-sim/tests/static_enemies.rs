use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_sim::combat::{PlayerInput, WeaponEvent, WeaponId};
use qf_sim::entities::{BrushModels, MapEntities};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld};
use qf_sim::movement::walk::WalkPlayer;
use qf_sim::sim::{Sim, SimEvent};

struct Models;

impl BrushModels for Models {
    fn model_bounds(&self, _: usize) -> Option<(Vec3, Vec3)> {
        None
    }

    fn box_touches_model(&self, _: usize, _: Vec3, _: Vec3, _: Vec3) -> bool {
        false
    }
}

struct Floor;

impl PmoveWorld for Floor {
    fn trace(&self, start: Vec3, mins: Vec3, _: Vec3, end: Vec3, _: u32) -> PmTrace {
        let from = start[2] + mins[2];
        let to = end[2] + mins[2];
        if from >= 0.0 && to < 0.0 {
            let fraction = from / (from - to);
            let mut trace = PmTrace::miss(end);
            trace.fraction = fraction;
            trace.end_position = start.lerp(end, fraction);
            trace.plane_normal = Vec3::Z;
            trace.contents = CONTENTS_SOLID;
            return trace;
        }
        PmTrace::miss(end)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        if point[2] < 0.0 { CONTENTS_SOLID } else { 0 }
    }
}

struct FloorAndWall;

impl PmoveWorld for FloorAndWall {
    fn trace(&self, start: Vec3, mins: Vec3, _: Vec3, end: Vec3, _: u32) -> PmTrace {
        let mut best = PmTrace::miss(end);
        let from_z = start[2] + mins[2];
        let to_z = end[2] + mins[2];
        if from_z >= 0.0 && to_z < 0.0 {
            let fraction = from_z / (from_z - to_z);
            best.fraction = fraction;
            best.end_position = start.lerp(end, fraction);
            best.plane_normal = Vec3::Z;
            best.contents = CONTENTS_SOLID;
        }
        if start[0] < 200.0 && end[0] >= 200.0 {
            let fraction = (200.0 - start[0]) / (end[0] - start[0]);
            if fraction < best.fraction {
                best.fraction = fraction;
                best.end_position = start.lerp(end, fraction);
                best.plane_normal = -Vec3::X;
                best.contents = CONTENTS_SOLID;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        if point[2] < 0.0 { CONTENTS_SOLID } else { 0 }
    }
}

fn map() -> MapEntities {
    let lump = [Entity {
        properties: [("classname".to_owned(), "worldspawn".to_owned())]
            .into_iter()
            .collect(),
    }];
    MapEntities::spawn(&lump, &Models)
}

fn sim(weapon: WeaponId) -> Sim {
    let mut sim = Sim::new(map(), 17);
    sim.add_player(
        0,
        WalkPlayer::from_noclip(&NoclipPlayer {
            position: Vec3::new(0.0, 0.0, 24.0),
            view_angles: qf_math::ViewAngles::ZERO,
        }),
    );
    sim.inventory_mut(0).unwrap().give_weapon(weapon, 20);
    sim
}

fn settle(sim: &mut Sim, world: &dyn PmoveWorld) {
    for _ in 0..10 {
        sim.tick(world, &Models).unwrap();
    }
    sim.drain_events();
}

fn fire(sim: &mut Sim, world: &dyn PmoveWorld) -> Vec<WeaponEvent> {
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(world, &Models).unwrap();
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            ..PlayerInput::default()
        },
    );
    sim.drain_events()
        .into_iter()
        .filter_map(|event| match event {
            SimEvent::Weapon(event) => Some(event),
            _ => None,
        })
        .collect()
}

#[test]
fn hitscan_damages_enemy_and_updates_view_hash_and_typed_event() {
    let mut sim = sim(WeaponId::Electrobolt);
    assert!(sim.set_enemy_at(7, Vec3::new(300.0, 0.0, 24.0), 45.0, 100.0));
    settle(&mut sim, &Floor);
    let events = fire(&mut sim, &Floor);

    assert_eq!(sim.enemy_health(7), Some(30.0));
    assert!(sim.enemy_alive(7));
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::EnemyDamage {
            victim: 7,
            attacker: 0,
            amount,
            ..
        } if *amount == 70.0
    )));
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::EnemyImpact {
            victim: 7,
            weapon: WeaponId::Electrobolt,
            ..
        }
    )));
    let enemy = sim
        .enemies()
        .into_iter()
        .find(|enemy| enemy.id == 7)
        .unwrap();
    assert_eq!(enemy.health, 30.0);
    assert_eq!(enemy.max_health, 100.0);
    assert_eq!(enemy.yaw_degrees, 45.0);
    assert!(enemy.visible);
}

#[test]
fn wall_occlusion_and_hidden_visibility_behavior_are_distinct() {
    let mut wall_sim = sim(WeaponId::Electrobolt);
    wall_sim.set_enemy_at(8, Vec3::new(300.0, 0.0, 24.0), 0.0, 100.0);
    wall_sim.set_enemy_visible(8, false);
    settle(&mut wall_sim, &FloorAndWall);
    let mut events = fire(&mut wall_sim, &FloorAndWall);
    assert!(
        !events
            .iter()
            .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 8, .. }))
    );

    let mut hidden = sim(WeaponId::Electrobolt);
    hidden.set_enemy_at(18, Vec3::new(300.0, 0.0, 24.0), 0.0, 100.0);
    hidden.set_enemy_visible(18, false);
    settle(&mut hidden, &Floor);
    events = fire(&mut hidden, &Floor);
    assert_eq!(hidden.enemy_health(18), Some(30.0));
    assert!(
        events
            .iter()
            .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 18, .. }))
    );
}

#[test]
fn dead_and_cleared_enemies_are_no_longer_targetable() {
    let mut sim = sim(WeaponId::Electrobolt);
    sim.set_enemy_at(9, Vec3::new(300.0, 0.0, 24.0), 0.0, 100.0);
    settle(&mut sim, &Floor);
    assert_eq!(sim.apply_enemy_damage(9, 100.0), Some(0.0));
    assert!(!sim.enemy_alive(9));
    let events = fire(&mut sim, &Floor);
    assert!(
        !events
            .iter()
            .any(|event| matches!(event, WeaponEvent::EnemyDamage { victim: 9, .. }))
    );
    let dead = sim
        .enemies()
        .into_iter()
        .find(|enemy| enemy.id == 9)
        .unwrap();
    assert!(!dead.alive);
    assert_eq!(dead.health, 0.0);

    assert!(sim.clear_enemy(9));
    assert_eq!(sim.enemy_health(9), None);
    assert!(!sim.enemy_alive(9));
    assert!(sim.enemies().is_empty());
}

#[test]
fn invalid_model_skin_pairs_are_rejected_before_becoming_targets() {
    let mut sim = sim(WeaponId::Electrobolt);
    let reference = |model: &str| qf_content::assets::EntityModelReference {
        model: model.to_owned(),
        attach_to_tag: None,
        animated: false,
    };

    assert!(!sim.set_enemy_with_model(
        1,
        Vec3::new(300.0, 0.0, 24.0),
        0.0,
        100.0,
        reference("models/enemy.bin"),
        None,
    ));
    assert!(!sim.set_enemy_with_model(
        2,
        Vec3::new(300.0, 0.0, 24.0),
        0.0,
        100.0,
        reference("models/enemy.md3"),
        Some("models/enemy.skin".to_owned()),
    ));
    assert!(sim.enemies().is_empty());
}

#[test]
fn rocket_projectile_and_splash_damage_enemy_targets() {
    let mut direct = sim(WeaponId::RocketLauncher);
    direct.set_enemy_at(10, Vec3::new(300.0, 0.0, 24.0), 0.0, 100.0);
    settle(&mut direct, &Floor);
    fire(&mut direct, &Floor);
    let mut all = Vec::new();
    for _ in 0..100 {
        direct.tick(&Floor, &Models).unwrap();
        all.extend(
            direct
                .drain_events()
                .into_iter()
                .filter_map(|event| match event {
                    SimEvent::Weapon(event) => Some(event),
                    _ => None,
                }),
        );
        if direct.enemy_health(10) == Some(10.0) {
            break;
        }
    }
    assert_eq!(direct.enemy_health(10), Some(10.0));
    assert!(all.iter().any(|event| matches!(
        event,
        WeaponEvent::EnemyDamage { victim: 10, amount, .. } if *amount == 90.0
    )));

    let mut splash = sim(WeaponId::RocketLauncher);
    splash.set_enemy_at(11, Vec3::new(150.0, 0.0, 24.0), 0.0, 100.0);
    settle(&mut splash, &FloorAndWall);
    let mut all = fire(&mut splash, &FloorAndWall);
    for _ in 0..100 {
        splash.tick(&FloorAndWall, &Models).unwrap();
        all.extend(
            splash
                .drain_events()
                .into_iter()
                .filter_map(|event| match event {
                    SimEvent::Weapon(event) => Some(event),
                    _ => None,
                }),
        );
        if splash.enemy_health(11).is_some_and(|health| health < 100.0) {
            break;
        }
    }
    assert!(all.iter().any(|event| matches!(
        event,
        WeaponEvent::EnemyDamage { victim: 11, amount, .. } if *amount > 0.0
    )));
    assert!(splash.enemy_health(11).is_some_and(|health| health < 100.0));
}

#[test]
fn enemy_state_changes_hash_and_replays_deterministically() {
    let mut enemy_sim = sim(WeaponId::Electrobolt);
    settle(&mut enemy_sim, &Floor);
    let initial = enemy_sim.state_hash();
    enemy_sim.start_log();
    assert!(enemy_sim.set_enemy_at(12, Vec3::new(300.0, 0.0, 24.0), 90.0, 100.0));
    let spawned = enemy_sim.state_hash();
    assert_ne!(spawned, initial);
    assert!(enemy_sim.set_enemy_visible(12, false));
    let hidden = enemy_sim.state_hash();
    assert_ne!(hidden, spawned);
    assert!(enemy_sim.set_enemy_visible(12, true));
    assert_eq!(enemy_sim.state_hash(), spawned);
    assert_eq!(enemy_sim.apply_enemy_damage(12, 25.0), Some(75.0));
    assert_ne!(enemy_sim.state_hash(), spawned);
    assert!(enemy_sim.clear_enemy(12));
    enemy_sim.tick(&Floor, &Models).unwrap();
    let log = enemy_sim.take_log().unwrap();

    let mut replay = sim(WeaponId::Electrobolt);
    settle(&mut replay, &Floor);
    log.replay(&mut replay, &Floor, &Models).unwrap();
}
