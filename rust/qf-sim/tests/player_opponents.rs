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
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let mut best = Floor.trace(start, mins, maxs, end, mask);
        if start[0] < 200.0 && end[0] >= 200.0 {
            let fraction = (200.0 - start[0]) / (end[0] - start[0]);
            if fraction < best.fraction {
                let mut trace = PmTrace::miss(end);
                trace.fraction = fraction;
                trace.end_position = start.lerp(end, fraction);
                trace.plane_normal = -Vec3::X;
                trace.contents = CONTENTS_SOLID;
                best = trace;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        Floor.point_contents(point)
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

fn walker(origin: Vec3) -> WalkPlayer {
    WalkPlayer::from_noclip(&NoclipPlayer {
        position: origin,
        view_angles: qf_math::ViewAngles::ZERO,
    })
}

fn sim(weapon: WeaponId, opponent: Vec3) -> Sim {
    let mut sim = Sim::new(map(), 17);
    sim.add_player(0, walker(Vec3::new(0.0, 0.0, 24.0)));
    sim.add_player(1, walker(opponent));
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
    sim.push_weapon_input(0, PlayerInput::default());
    sim.drain_events()
        .into_iter()
        .filter_map(|event| match event {
            SimEvent::Weapon(event) => Some(event),
            _ => None,
        })
        .collect()
}

fn damage_events(sim: &mut Sim, world: &dyn PmoveWorld, ticks: usize) -> Vec<WeaponEvent> {
    let mut events = fire(sim, world);
    for _ in 0..ticks {
        sim.tick(world, &Models).unwrap();
        events.extend(
            sim.drain_events()
                .into_iter()
                .filter_map(|event| match event {
                    SimEvent::Weapon(event) => Some(event),
                    _ => None,
                }),
        );
    }
    events
}

#[test]
fn hitscan_targets_the_player_slot_and_uses_player_knockback() {
    let mut sim = sim(WeaponId::Electrobolt, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut sim, &Floor);
    let events = fire(&mut sim, &Floor);

    let damage = events
        .iter()
        .find_map(|event| match event {
            WeaponEvent::Damage {
                victim: 1,
                attacker: 0,
                amount,
                ..
            } => Some(*amount),
            _ => None,
        })
        .expect("opponent slot should receive the normal damage event");
    assert_eq!(damage, 70.0);
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::Impact {
            victim: Some(1),
            weapon: WeaponId::Electrobolt,
            ..
        }
    )));

    let opponent = &sim.view().players[1];
    assert!(
        opponent.velocity.x > 0.0,
        "the ordinary player knockback path must push the target"
    );
    let start = opponent.origin;
    sim.tick(&Floor, &Models).unwrap();
    assert!(
        sim.view().players[1].origin.x > start.x,
        "knockback must move the opponent on the following physics tick"
    );

    assert!(sim.apply_player_damage(1, damage) == Some(false));
    assert_eq!(sim.player_health_armor(1), Some((30.0, 0.0)));
}

#[test]
fn wall_occlusion_and_dead_player_targeting_use_normal_player_bodies() {
    let mut wall_sim = sim(WeaponId::Electrobolt, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut wall_sim, &FloorAndWall);
    let events = fire(&mut wall_sim, &FloorAndWall);
    assert!(
        !events
            .iter()
            .any(|event| matches!(event, WeaponEvent::Damage { victim: 1, .. }))
    );

    let mut dead = sim(WeaponId::Electrobolt, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut dead, &Floor);
    dead.set_alive(1, false);
    let events = fire(&mut dead, &Floor);
    assert!(
        !events
            .iter()
            .any(|event| matches!(event, WeaponEvent::Damage { victim: 1, .. }))
    );
}

#[test]
fn opponent_player_without_input_stays_idle_and_does_not_fire() {
    let mut sim = sim(WeaponId::RocketLauncher, Vec3::new(300.0, 0.0, 24.0));
    sim.inventory_mut(1)
        .unwrap()
        .give_weapon(WeaponId::Electrobolt, 10);
    settle(&mut sim, &Floor);
    let start = sim.view().players[1].origin;

    for _ in 0..20 {
        sim.tick(&Floor, &Models).unwrap();
    }
    let events = sim.drain_events();

    assert_eq!(sim.view().players[1].origin, start);
    assert!(!events.iter().any(|event| matches!(
        event,
        SimEvent::Weapon(WeaponEvent::Fired { player: 1, .. })
    )));
}

#[test]
fn projectiles_damage_direct_and_splash_player_slots() {
    let mut direct = sim(WeaponId::RocketLauncher, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut direct, &Floor);
    let events = damage_events(&mut direct, &Floor, 100);
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::Damage {
            victim: 1,
            attacker: 0,
            amount: 90.0,
            ..
        }
    )));
    assert!(direct.view().players[1].velocity.x > 0.0);

    let mut splash = sim(WeaponId::RocketLauncher, Vec3::new(150.0, 60.0, 24.0));
    settle(&mut splash, &FloorAndWall);
    let events = damage_events(&mut splash, &FloorAndWall, 100);
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::Damage {
            victim: 1,
            attacker: 0,
            amount,
            ..
        } if *amount > 0.0
    )));
}

#[test]
fn player_opponent_firing_replays_deterministically() {
    let mut original = sim(WeaponId::Riotgun, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut original, &Floor);
    original.start_log();
    fire(&mut original, &Floor);
    original.tick(&Floor, &Models).unwrap();
    let log = original.take_log().unwrap();

    let mut replay = sim(WeaponId::Riotgun, Vec3::new(300.0, 0.0, 24.0));
    settle(&mut replay, &Floor);
    log.replay(&mut replay, &Floor, &Models).unwrap();
}
