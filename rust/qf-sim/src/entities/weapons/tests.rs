use qf_content::bsp::entities::Entity;
use qf_math::Vec3;

use crate::combat::{PlayerInput, WeaponEvent, WeaponId};
use crate::entities::{BrushModels, MapEntities};
use crate::movement::player::NoclipPlayer;
use crate::movement::pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld};
use crate::movement::walk::WalkPlayer;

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
        let (from, to) = (start[2] + mins[2], end[2] + mins[2]);
        if from < 0.0 || to >= 0.0 {
            return PmTrace::miss(end);
        }
        let fraction = from / (from - to);
        let mut hit = PmTrace::miss(end);
        hit.fraction = fraction;
        hit.end_position = start.lerp(end, fraction);
        hit.plane_normal = Vec3::Z;
        hit.contents = CONTENTS_SOLID;
        hit
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        if point[2] < 0.0 { CONTENTS_SOLID } else { 0 }
    }
}

struct Wall;

impl PmoveWorld for Wall {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let floor = Floor.trace(start, mins, maxs, end, mask);
        if start[0] < 1000.0 && end[0] >= 1000.0 {
            let fraction = (1000.0 - start[0]) / (end[0] - start[0]);
            if fraction < floor.fraction {
                let mut hit = PmTrace::miss(end);
                hit.fraction = fraction;
                hit.end_position = start.lerp(end, fraction);
                hit.plane_normal = -Vec3::X;
                hit.contents = CONTENTS_SOLID;
                return hit;
            }
        }
        floor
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

fn walker(x: f32) -> WalkPlayer {
    WalkPlayer::from_noclip(&NoclipPlayer {
        position: Vec3::new(x, 0.0, 24.0),
        view_angles: qf_math::ViewAngles::ZERO,
    })
}

fn armed(weapon: WeaponId) -> MapEntities {
    let mut map = map();
    map.set_player(0, walker(0.0));
    map.inventory_mut(0).unwrap().give_weapon(weapon, 100);
    for tick in 0..50 {
        map.tick_players(&Floor, &Models, (tick + 1) * 8).unwrap();
    }
    map.take_weapon_events();
    map
}

fn fire(map: &mut MapEntities, weapon: WeaponId) -> Vec<WeaponEvent> {
    assert_eq!(map.inventory(0).unwrap().selected(), Some(weapon));
    map.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..Default::default()
        },
    );
    map.tick_players(&Floor, &Models, 408).unwrap();
    map.take_weapon_events()
}

#[test]
fn penetrating_hit_order_uses_player_slots() {
    let mut map = armed(WeaponId::Electrobolt);
    map.set_player(2, walker(300.0));
    map.set_player(1, walker(300.0));
    map.set_player(4, walker(300.0));
    map.set_player(3, walker(300.0));
    let events = fire(&mut map, WeaponId::Electrobolt);
    let victims: Vec<_> = events
        .iter()
        .filter_map(|event| event.victim())
        .step_by(2)
        .collect();
    assert_eq!(
        victims,
        vec![
            crate::combat::CombatTarget::Player(1),
            crate::combat::CombatTarget::Player(2),
            crate::combat::CombatTarget::Player(3),
            crate::combat::CombatTarget::Player(4),
        ]
    );
}

#[test]
fn lasergun_reports_the_legacy_850_unit_terminal() {
    let mut map = armed(WeaponId::Lasergun);
    let events = fire(&mut map, WeaponId::Lasergun);
    let tracer = events
        .iter()
        .find_map(|event| match event {
            WeaponEvent::Tracer { to, .. } => Some(*to),
            _ => None,
        })
        .unwrap();
    assert!((tracer.x - 850.0).abs() < 1e-3, "{tracer:?}");
}

#[test]
fn projectile_prestep_survives_then_entities_keep_their_identity() {
    let mut map = armed(WeaponId::RocketLauncher);
    let events = fire(&mut map, WeaponId::RocketLauncher);
    let projectile = events
        .iter()
        .find_map(|event| match event {
            WeaponEvent::Projectile { origin, .. } => Some(*origin),
            _ => None,
        })
        .unwrap();
    assert_eq!(projectile.x, 72.0);
    let views = map.projectile_views();
    assert!((views[0].projectile.origin.x - 81.2).abs() < 0.01);
    assert_eq!(views.len(), 1);
    assert_eq!(views[0].projectile.age_ms, 8);
}

#[test]
fn plasma_and_shockwave_projectiles_use_asset_metadata() {
    for weapon in [WeaponId::Plasmagun, WeaponId::Shockwave] {
        let mut map = armed(weapon);
        let events = fire(&mut map, weapon);
        let origin = events
            .iter()
            .find_map(|event| match event {
                WeaponEvent::Projectile {
                    weapon: fired,
                    origin,
                    ..
                } if *fired == weapon => Some(*origin),
                _ => None,
            })
            .unwrap_or_else(|| panic!("{weapon:?}: {events:?}"));
        assert_eq!(origin.x, 72.0);
        assert_eq!(map.projectile_views().len(), 1);
    }
}

#[test]
fn firing_replays_identically_in_ecs_order() {
    let run = || {
        let mut map = armed(WeaponId::Riotgun);
        map.set_player(1, walker(500.0));
        fire(&mut map, WeaponId::Riotgun)
    };
    assert_eq!(run(), run());
}

#[test]
fn immediate_rocket_wall_impact_applies_self_damage_and_knockback() {
    let mut map = map();
    map.set_player(0, walker(950.0));
    map.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::RocketLauncher, 5);
    for tick in 0..50 {
        map.tick_players(&Wall, &Models, (tick + 1) * 8).unwrap();
    }
    map.take_weapon_events();
    map.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..Default::default()
        },
    );
    map.tick_players(&Wall, &Models, 408).unwrap();
    let events = map.take_weapon_events();
    assert!(events.iter().any(|event| matches!(
        event,
        WeaponEvent::Damage {
            victim: 0,
            attacker: 0,
            amount,
            ..
        } if *amount > 0.0
    )));
    assert!(map.player(0).unwrap().state.velocity.x < 0.0);
    assert!(map.projectiles().is_empty());
}

#[test]
fn laser_replication_tracks_actual_fire_and_release() {
    let mut map = armed(WeaponId::Lasergun);
    map.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..Default::default()
        },
    );
    map.tick_players(&Floor, &Models, 408).unwrap();
    let player = &map.collect_replication_baseline().players[0];
    assert!(player.firing_laser);
    assert_eq!(player.last_fired_weapon, Some(WeaponId::Lasergun));

    map.push_weapon_input(0, PlayerInput::default());
    assert!(map.collect_replication_baseline().players[0].firing_laser);
    map.tick_players(&Floor, &Models, 416).unwrap();
    assert!(!map.collect_replication_baseline().players[0].firing_laser);
    map.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..Default::default()
        },
    );
    map.set_alive(0, false);
    assert!(!map.collect_replication_baseline().players[0].firing_laser);
}
