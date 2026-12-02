use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_sim::combat::{PlayerInput, Team, WeaponId};
use qf_sim::entities::{BrushModels, MapEntities, MapSpawnFilter, ReplicationDelta};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld};
use qf_sim::movement::walk::WalkPlayer;
use qf_sim::sim::Sim;

struct Models;
impl BrushModels for Models {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        match index {
            0 => Some((Vec3::ZERO, Vec3::ZERO)),
            1 => Some((Vec3::new(-32.0, -32.0, -8.0), Vec3::new(32.0, 32.0, 8.0))),
            _ => None,
        }
    }
    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        let Some((lo, hi)) = self.model_bounds(index) else {
            return false;
        };
        (0..3).all(|axis| {
            mins[axis] <= hi[axis] + origin[axis] && maxs[axis] >= lo[axis] + origin[axis]
        })
    }
}

struct Floor;
impl PmoveWorld for Floor {
    fn trace(&self, start: Vec3, mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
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

fn ent(properties: &[(&str, &str)]) -> Entity {
    Entity {
        properties: properties
            .iter()
            .map(|(k, v)| ((*k).to_owned(), (*v).to_owned()))
            .collect(),
    }
}

fn synthetic_map() -> (Vec<Entity>, Models) {
    (
        vec![
            ent(&[("classname", "worldspawn"), ("gravity", "800")]),
            ent(&[("classname", "item_armor_ga"), ("origin", "100 0 24")]),
            ent(&[
                ("classname", "func_explosive"),
                ("model", "*1"),
                ("model2", "models/mover.md3"),
                ("origin", "300 0 24"),
                ("health", "100"),
            ]),
        ],
        Models,
    )
}

fn walking(origin: Vec3) -> WalkPlayer {
    WalkPlayer::from_noclip(&NoclipPlayer {
        position: origin,
        view_angles: qf_math::ViewAngles::ZERO,
    })
}

fn apply_delta(snapshot: &mut ReplicationDelta, delta: &ReplicationDelta) {
    snapshot.server_tick = delta.server_tick;
    snapshot.base_tick = delta.base_tick;
    snapshot
        .players
        .retain(|p| !delta.removed_players.contains(&p.slot));
    for p in &delta.players {
        if let Some(old) = snapshot.players.iter_mut().find(|old| old.slot == p.slot) {
            *old = p.clone();
        } else {
            snapshot.players.push(p.clone());
        }
    }
    snapshot
        .projectiles
        .retain(|p| !delta.removed_projectiles.contains(&p.id));
    for p in &delta.projectiles {
        if let Some(old) = snapshot.projectiles.iter_mut().find(|old| old.id == p.id) {
            *old = p.clone();
        } else {
            snapshot.projectiles.push(p.clone());
        }
    }
    snapshot.projectiles.sort_unstable_by_key(|p| p.id);
    for &(lump, visible) in &delta.lump_visibility {
        if !visible {
            snapshot
                .movers
                .retain(|mover| mover.entity != usize::from(lump));
        }
        if let Some(old) = snapshot
            .lump_visibility
            .iter_mut()
            .find(|(id, _)| *id == lump)
        {
            *old = (lump, visible);
        } else {
            snapshot.lump_visibility.push((lump, visible));
        }
    }
    snapshot
        .dynamic_models
        .retain(|m| !delta.removed_dynamic_models.contains(&m.id));
    for m in &delta.dynamic_models {
        if let Some(old) = snapshot
            .dynamic_models
            .iter_mut()
            .find(|old| old.id == m.id)
        {
            *old = m.clone();
        } else {
            snapshot.dynamic_models.push(m.clone());
        }
    }
    snapshot.movers = snapshot
        .movers
        .iter()
        .filter(|old| !delta.movers.iter().any(|new| new.entity == old.entity))
        .cloned()
        .collect();
    snapshot.movers.extend(delta.movers.iter().copied());
    snapshot.movers.sort_unstable_by_key(|m| m.entity);
}

#[test]
fn baseline_sorted_hidden_lumps_window_and_hash_purity() {
    let (entities, models) = synthetic_map();
    let mut map = MapEntities::spawn_with_filter(
        &entities,
        &models,
        &MapSpawnFilter::new("dm", false, false),
    );
    let baseline = map.collect_replication_baseline();
    assert_eq!(baseline.server_tick, 0);
    assert_eq!(baseline.base_tick, None);
    assert!(
        baseline
            .lump_visibility
            .iter()
            .any(|(_, visible)| !*visible)
    );
    let ids: Vec<u16> = baseline.lump_visibility.iter().map(|(id, _)| *id).collect();
    assert!(ids.windows(2).all(|pair| pair[0] <= pair[1]));

    let hash = map.state_hash();
    assert_eq!(map.collect_replication_baseline(), baseline);
    assert_eq!(
        map.collect_replication_delta(0),
        Some(ReplicationDelta {
            server_tick: 0,
            base_tick: Some(0),
            ..ReplicationDelta::default()
        })
    );
    assert_eq!(map.state_hash(), hash);

    map.think(2048);
    assert_eq!(map.tick(), 256);
    assert!(map.collect_replication_delta(0).is_some());
    map.think(2056);
    assert_eq!(map.tick(), 257);
    assert!(map.collect_replication_delta(258).is_none());
    assert!(map.collect_replication_delta(0).is_none());
    assert!(map.collect_replication_delta(257).is_some());
}

#[test]
fn player_facets_mutations_key_reuse_and_exactly_once_tombstones() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 11);
    sim.add_player(5, walking(Vec3::new(10.0, 20.0, 24.0)));
    sim.tick(&Floor, &models).unwrap();
    let baseline = sim.collect_replication_baseline();
    assert_eq!(baseline.players.len(), 1);

    sim.map_mut().set_player_motion(
        5,
        Vec3::new(100.0, 200.0, 24.0),
        Vec3::new(3.0, 4.0, 0.0),
        45.0,
        10.0,
    );
    sim.map_mut().with_player_mut(5, |player| {
        player.team = Team::Beta;
        player.health = 77.0;
        player.armor = 33.0;
        player.inventory.give_weapon(WeaponId::Electrobolt, 12);
    });
    sim.set_alive(5, true);
    sim.set_noclip(5, false);
    sim.tick(&Floor, &models).unwrap();

    let delta = sim.collect_replication_delta(0).unwrap();
    let player = delta.players.iter().find(|p| p.slot == 5).unwrap();
    assert_eq!(player.team, Team::Beta);
    assert_eq!(player.health, 77.0);
    assert_eq!(player.armor, 33.0);
    assert!(
        (player.pmove.origin[0] - 100.0).abs() < 1.0
            && (player.pmove.origin[1] - 200.0).abs() < 1.0
    );
    assert_eq!(player.inventory.ammo(WeaponId::Electrobolt), 12);
    assert_eq!(sim.player_teleport_seq(5), Some(1));

    let hash = sim.state_hash();
    if let Some(inv) = sim.inventory_mut(5) {
        inv.set_ammo(WeaponId::Electrobolt, inv.ammo(WeaponId::Electrobolt));
    }
    assert_eq!(sim.state_hash(), hash);

    sim.remove_player(5);
    sim.add_player(5, walking(Vec3::new(500.0, 600.0, 24.0)));
    sim.tick(&Floor, &models).unwrap();
    let reused = sim.collect_replication_delta(1).unwrap();
    assert!(reused.removed_players.is_empty());
    assert!(reused.players.iter().any(|p| p.slot == 5
        && (p.pmove.origin[0] - 500.0).abs() < 1.0
        && (p.pmove.origin[1] - 600.0).abs() < 1.0));

    sim.remove_player(5);
    sim.tick(&Floor, &models).unwrap();
    let removed_tick = sim.map().tick() as u32;
    let removal = sim.collect_replication_delta(removed_tick - 1).unwrap();
    assert_eq!(removal.removed_players, vec![5]);
    assert!(
        sim.collect_replication_delta(removed_tick)
            .unwrap()
            .removed_players
            .is_empty()
    );
}

#[test]
fn mover_lump_visibility_and_delta_reconstruction() {
    let (entities, models) = synthetic_map();
    let mut map = MapEntities::spawn(&entities, &models);
    let baseline = map.collect_replication_baseline();
    assert!(baseline.movers.iter().any(|pose| pose.entity == 2));
    assert!(
        baseline
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 2 && *visible)
    );

    let mut reconstructed = baseline.clone();
    assert!(map.destroy_explosive(2));
    map.think(8);
    let destroyed = map.collect_replication_delta(0).unwrap();
    assert!(destroyed.movers.iter().all(|pose| pose.entity != 2));
    assert!(
        destroyed
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 2 && !*visible)
    );
    apply_delta(&mut reconstructed, &destroyed);
    let full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, full.movers);
    assert_eq!(reconstructed.lump_visibility, full.lump_visibility);

    map.reset_explosives();
    map.think(16);
    let restored = map.collect_replication_delta(1).unwrap();
    assert!(restored.movers.iter().any(|pose| pose.entity == 2));
    assert!(
        restored
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 2 && *visible)
    );
}

#[test]
fn dynamic_model_skin_delta_and_remove_readd_key_reuse() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 23);
    sim.set_dynamic_model_with_skin(
        42,
        "models/test.md3",
        Some("red"),
        Vec3::new(1.0, 2.0, 3.0),
        90.0,
    );
    sim.tick(&Floor, &models).unwrap();
    let created = sim.collect_replication_delta(0).unwrap();
    let model = created.dynamic_models.iter().find(|m| m.id == 42).unwrap();
    assert_eq!(model.origin, Vec3::new(1.0, 2.0, 3.0));
    assert_eq!(model.skin.as_deref(), Some("red"));

    sim.set_dynamic_model_with_skin(
        42,
        "models/test.md3",
        Some("blue"),
        Vec3::new(4.0, 5.0, 6.0),
        180.0,
    );
    sim.tick(&Floor, &models).unwrap();
    let changed = sim
        .collect_replication_delta(1)
        .unwrap()
        .dynamic_models
        .iter()
        .find(|m| m.id == 42)
        .cloned()
        .unwrap();
    assert_eq!(changed.origin, Vec3::new(4.0, 5.0, 6.0));
    assert_eq!(changed.skin.as_deref(), Some("blue"));

    let hash = sim.state_hash();
    sim.set_dynamic_model_with_skin(
        42,
        "models/test.md3",
        Some("blue"),
        Vec3::new(4.0, 5.0, 6.0),
        180.0,
    );
    assert_eq!(sim.state_hash(), hash);

    sim.clear_dynamic_model(42);
    sim.set_dynamic_model_with_skin(42, "models/new.md3", None, Vec3::new(7.0, 8.0, 9.0), 270.0);
    sim.tick(&Floor, &models).unwrap();
    let reused = sim.collect_replication_delta(2).unwrap();
    assert!(reused.removed_dynamic_models.is_empty());
    assert!(
        reused
            .dynamic_models
            .iter()
            .any(|m| m.id == 42 && m.skin.is_none())
    );

    sim.clear_dynamic_model(42);
    let before = sim.map().tick() as u32;
    sim.tick(&Floor, &models).unwrap();
    let removed_tick = sim.map().tick() as u32;
    let removal = sim.collect_replication_delta(before).unwrap();
    assert_eq!(removal.removed_dynamic_models, vec![42]);
    assert!(
        sim.collect_replication_delta(removed_tick)
            .unwrap()
            .removed_dynamic_models
            .is_empty()
    );
}

#[test]
fn projectile_laser_and_full_family_reconstruction() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 37);
    sim.add_player(0, walking(Vec3::new(0.0, 0.0, 100.0)));
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::RocketLauncher, 20);
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            ..PlayerInput::default()
        },
    );

    let ack = sim.map().tick() as u32 - 1;
    let projectile_delta = sim.collect_replication_delta(ack).unwrap();
    assert!(!projectile_delta.projectiles.is_empty());

    let baseline = sim.collect_replication_baseline();
    let mut reconstructed = baseline.clone();
    let mut removed_once = false;
    for _ in 0..3000 {
        let ack = sim.map().tick() as u32;
        sim.tick(&Floor, &models).unwrap();
        if let Some(delta) = sim.collect_replication_delta(ack) {
            apply_delta(&mut reconstructed, &delta);
            if !delta.removed_projectiles.is_empty() {
                removed_once = true;
                break;
            }
        }
    }
    assert!(removed_once);

    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::Lasergun, 100);
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            select: Some(WeaponId::Lasergun),
            ..PlayerInput::default()
        },
    );
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    assert_eq!(sim.player_last_fired_weapon(0), Some(WeaponId::Lasergun));
    let ack = sim.map().tick() as u32 - 1;
    let laser_on = sim.collect_replication_delta(ack).unwrap();
    assert!(
        laser_on
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    let ack = sim.map().tick() as u32 - 1;
    let laser_off = sim.collect_replication_delta(ack).unwrap();
    assert!(
        laser_off
            .players
            .iter()
            .any(|p| p.slot == 0 && !p.firing_laser)
    );

    let full = sim.collect_replication_baseline();
    assert_eq!(reconstructed.projectiles, full.projectiles);
}

#[test]
fn no_op_mutations_do_not_dirty_replication() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 41);
    sim.add_player(5, walking(Vec3::new(10.0, 20.0, 24.0)));
    sim.set_noclip(5, true);
    sim.inventory_mut(5)
        .unwrap()
        .give_weapon(WeaponId::Electrobolt, 12);
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }

    let inventory_ack = sim.map().tick() as u32;
    let inventory = sim.inventory_mut(5).unwrap();
    inventory.set_ammo(WeaponId::Electrobolt, 12);
    sim.tick(&Floor, &models).unwrap();

    let inventory_delta = sim.collect_replication_delta(inventory_ack).unwrap();
    assert!(inventory_delta.players.is_empty());

    sim.set_dynamic_model_with_skin(
        42,
        "models/test.md3",
        Some("red"),
        Vec3::new(1.0, 2.0, 3.0),
        90.0,
    );
    sim.tick(&Floor, &models).unwrap();

    let dynamic_ack = sim.map().tick() as u32;
    sim.set_dynamic_model_with_skin(
        42,
        "models/test.md3",
        Some("red"),
        Vec3::new(1.0, 2.0, 3.0),
        90.0,
    );
    sim.tick(&Floor, &models).unwrap();

    let dynamic_delta = sim.collect_replication_delta(dynamic_ack).unwrap();
    assert!(dynamic_delta.dynamic_models.is_empty());
    assert!(dynamic_delta.removed_dynamic_models.is_empty());
}

#[test]
fn inline_func_explosive_lifecycle_reconstructs_without_model2() {
    let entities = vec![
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "func_explosive"),
            ("model", "*1"),
            ("origin", "300 0 24"),
            ("health", "100"),
        ]),
    ];
    let mut map = MapEntities::spawn(&entities, &Models);

    let baseline = map.collect_replication_baseline();
    assert_eq!(baseline.server_tick, 0);
    assert!(baseline.movers.iter().any(|pose| pose.entity == 1));
    assert!(
        baseline
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );

    let mut reconstructed = baseline.clone();
    assert!(map.destroy_explosive(1));
    map.think(8);
    let destroyed = map.collect_replication_delta(0).unwrap();
    assert!(destroyed.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        destroyed
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && !*visible)
    );
    apply_delta(&mut reconstructed, &destroyed);

    let destroyed_full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, destroyed_full.movers);
    assert_eq!(
        reconstructed.lump_visibility,
        destroyed_full.lump_visibility
    );

    map.reset_explosives();
    map.think(16);
    let restored = map.collect_replication_delta(1).unwrap();
    assert!(restored.movers.iter().any(|pose| pose.entity == 1));
    assert!(
        restored
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );
    apply_delta(&mut reconstructed, &restored);

    let restored_full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, restored_full.movers);
    assert_eq!(reconstructed.lump_visibility, restored_full.lump_visibility);
}

#[test]
fn spawned_inactive_toggled_wall_visibility_reconstructs() {
    let entities = vec![
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "func_wall"),
            ("model", "*1"),
            ("spawnflags", "2"),
            ("origin", "300 0 24"),
        ]),
    ];
    let mut map = MapEntities::spawn(&entities, &Models);

    let baseline = map.collect_replication_baseline();
    assert!(baseline.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        baseline
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && !*visible)
    );
    let mut reconstructed = baseline.clone();

    assert!(map.activate(1, 8));
    map.think(8);
    let enabled = map.collect_replication_delta(0).unwrap();
    assert!(enabled.movers.iter().any(|pose| pose.entity == 1));
    assert!(
        enabled
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );
    apply_delta(&mut reconstructed, &enabled);

    assert!(map.activate(1, 16));
    map.think(16);
    let disabled = map.collect_replication_delta(1).unwrap();
    assert!(disabled.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        disabled
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && !*visible)
    );
    apply_delta(&mut reconstructed, &disabled);

    assert!(map.activate(1, 24));
    map.think(24);
    let reenabled = map.collect_replication_delta(2).unwrap();
    apply_delta(&mut reconstructed, &reenabled);

    let full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, full.movers);
    assert_eq!(reconstructed.lump_visibility, full.lump_visibility);
    assert!(reenabled.movers.iter().any(|pose| pose.entity == 1));
    assert!(
        reenabled
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );
}

#[test]
fn held_lasergun_state_clears_on_release_death_switch_and_exhaustion() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 71);
    sim.add_player(0, walking(Vec3::new(0.0, 0.0, 100.0)));
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::Lasergun, 100);
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::RocketLauncher, 100);

    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            select: Some(WeaponId::Lasergun),
            ..PlayerInput::default()
        },
    );
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    assert_eq!(sim.player_last_fired_weapon(0), Some(WeaponId::Lasergun));

    let first_ack = sim.map().tick() as u32 - 1;
    let first = sim.collect_replication_delta(first_ack).unwrap();
    assert!(first.players.iter().any(|p| p.slot == 0 && p.firing_laser));

    for _ in 0..6 {
        sim.tick(&Floor, &models).unwrap();
        assert!(
            sim.collect_replication_baseline()
                .players
                .iter()
                .any(|p| p.slot == 0 && p.firing_laser)
        );
    }

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            ..PlayerInput::default()
        },
    );
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        !sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    sim.set_alive(0, false);
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        !sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );

    sim.set_alive(0, true);
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            ..PlayerInput::default()
        },
    );
    assert!(
        !sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            select: Some(WeaponId::Lasergun),
            ..PlayerInput::default()
        },
    );
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.inventory_mut(0)
        .unwrap()
        .set_ammo(WeaponId::Lasergun, 2);
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );

    sim.inventory_mut(0)
        .unwrap()
        .set_ammo(WeaponId::Lasergun, 0);
    sim.tick(&Floor, &models).unwrap();
    assert!(
        !sim.collect_replication_baseline()
            .players
            .iter()
            .any(|p| p.slot == 0 && p.firing_laser)
    );
}

#[test]
fn max_tick_tombstones_reuse_window_and_post_wrap_fallback() {
    let max_tick = u32::MAX;

    let mut removed = MapEntities::spawn(&[], &Models);
    removed.set_movement_locked(false);
    removed.set_player(2, walking(Vec3::new(10.0, 20.0, 24.0)));
    removed.set_dynamic_model_with_skin(
        7,
        "models/test.md3",
        Some("red"),
        Vec3::new(1.0, 2.0, 3.0),
        45.0,
    );
    removed.think(i64::from(max_tick - 1) * 8);

    assert!(removed.remove_player(2));
    removed.clear_dynamic_model(7);
    removed.think(i64::from(max_tick) * 8);

    let tombstones = removed.collect_replication_delta(max_tick - 1).unwrap();
    assert_eq!(tombstones.server_tick, max_tick);
    assert_eq!(tombstones.base_tick, Some(max_tick - 1));
    assert_eq!(tombstones.removed_players, vec![2]);
    assert_eq!(tombstones.removed_dynamic_models, vec![7]);

    assert_eq!(
        removed
            .collect_replication_delta(max_tick)
            .unwrap()
            .removed_players,
        Vec::<u8>::new()
    );
    assert_eq!(
        removed
            .collect_replication_delta(max_tick)
            .unwrap()
            .removed_dynamic_models,
        Vec::<u32>::new()
    );
    assert!(removed.collect_replication_delta(max_tick - 256).is_some());
    assert!(removed.collect_replication_delta(max_tick - 257).is_none());

    removed.think(i64::from(max_tick) * 8 + 8);
    assert!(removed.collect_replication_delta(max_tick).is_none());
    let post_wrap = removed.collect_replication_baseline();
    assert_eq!(post_wrap.server_tick, 0);

    let mut reused = MapEntities::spawn(&[], &Models);
    reused.set_movement_locked(false);
    reused.think(i64::from(max_tick - 1) * 8);

    reused.set_player(2, walking(Vec3::new(10.0, 20.0, 24.0)));
    reused.set_dynamic_model_with_skin(7, "models/old.md3", None, Vec3::new(1.0, 2.0, 3.0), 45.0);
    assert!(reused.remove_player(2));
    reused.set_player(2, walking(Vec3::new(50.0, 60.0, 24.0)));
    reused.clear_dynamic_model(7);
    reused.set_dynamic_model_with_skin(
        7,
        "models/new.md3",
        Some("blue"),
        Vec3::new(4.0, 5.0, 6.0),
        90.0,
    );
    reused.think(i64::from(max_tick) * 8);

    let reused_delta = reused.collect_replication_delta(max_tick - 1).unwrap();
    assert!(reused_delta.removed_players.is_empty());
    assert!(reused_delta.removed_dynamic_models.is_empty());
    assert!(reused_delta.players.iter().any(|p| p.slot == 2));
    assert!(
        reused_delta
            .dynamic_models
            .iter()
            .any(|model| model.id == 7 && model.skin.as_deref() == Some("blue"))
    );
}

#[test]
fn spawned_inactive_wall_activation_and_published_tick_reconstruction() {
    let entities = vec![
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "func_wall"),
            ("model", "*1"),
            ("spawnflags", "2"),
            ("origin", "300 0 24"),
        ]),
    ];
    let mut map = MapEntities::spawn(&entities, &Models);

    let baseline = map.collect_replication_baseline();
    assert_eq!(baseline.server_tick, 0);
    assert!(baseline.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        baseline
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && !*visible)
    );
    let mut reconstructed = baseline.clone();

    assert!(map.activate(1, 0));
    map.think(8);
    assert_eq!(map.tick(), 1);
    let enabled = map.collect_replication_delta(0).unwrap();
    assert_eq!(enabled.server_tick, 1);
    assert_eq!(enabled.base_tick, Some(0));
    assert!(
        enabled
            .movers
            .iter()
            .any(|pose| pose.entity == 1 && pose.model == 1)
    );
    assert!(
        enabled
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );
    apply_delta(&mut reconstructed, &enabled);

    let tick_one_full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, tick_one_full.movers);
    assert_eq!(reconstructed.lump_visibility, tick_one_full.lump_visibility);

    assert!(map.activate(1, 16));
    map.think(16);
    assert_eq!(map.tick(), 2);
    let disabled = map.collect_replication_delta(1).unwrap();
    assert_eq!(disabled.server_tick, 2);
    assert_eq!(disabled.base_tick, Some(1));
    assert!(disabled.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        disabled
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && !*visible)
    );
    apply_delta(&mut reconstructed, &disabled);

    let tick_two_full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, tick_two_full.movers);
    assert_eq!(reconstructed.lump_visibility, tick_two_full.lump_visibility);

    assert!(map.activate(1, 24));
    map.think(24);
    assert_eq!(map.tick(), 3);
    let restored = map.collect_replication_delta(2).unwrap();
    assert_eq!(restored.server_tick, 3);
    assert_eq!(restored.base_tick, Some(2));
    assert!(
        restored
            .movers
            .iter()
            .any(|pose| pose.entity == 1 && pose.model == 1)
    );
    assert!(
        restored
            .lump_visibility
            .iter()
            .any(|(index, visible)| *index == 1 && *visible)
    );
    apply_delta(&mut reconstructed, &restored);

    let tick_three_full = map.collect_replication_baseline();
    assert_eq!(reconstructed.movers, tick_three_full.movers);
    assert_eq!(
        reconstructed.lump_visibility,
        tick_three_full.lump_visibility
    );
}

#[test]
fn tick_one_dynamic_mutation_after_wall_activation_reconstructs_authoritative_baseline() {
    let entities = vec![
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "func_wall"),
            ("model", "*1"),
            ("spawnflags", "2"),
            ("origin", "300 0 24"),
        ]),
    ];
    let mut map = MapEntities::spawn(&entities, &Models);

    map.set_dynamic_model_with_skin(
        7,
        "models/old.md3",
        Some("red"),
        Vec3::new(1.0, 2.0, 3.0),
        45.0,
    );
    map.think(8);
    assert_eq!(map.tick(), 1);

    let published = map.collect_replication_baseline();
    assert_eq!(published.server_tick, 1);
    assert!(published.dynamic_models.iter().any(|model| {
        model.id == 7
            && model.origin == Vec3::new(1.0, 2.0, 3.0)
            && model.skin.as_deref() == Some("red")
            && model
                .models
                .iter()
                .any(|asset| asset.model == "models/old.md3")
    }));
    let mut reconstructed = published.clone();

    map.set_dynamic_model_with_skin(
        7,
        "models/new.md3",
        Some("blue"),
        Vec3::new(4.0, 5.0, 6.0),
        90.0,
    );
    assert!(map.activate(1, 16));
    map.think(16);
    assert_eq!(map.tick(), 2);

    let delta = map.collect_replication_delta(1).unwrap();
    assert_eq!(delta.server_tick, 2);
    assert_eq!(delta.base_tick, Some(1));
    assert!(delta.dynamic_models.iter().any(|model| {
        model.id == 7
            && model.origin == Vec3::new(4.0, 5.0, 6.0)
            && model.yaw_degrees == 90.0
            && model.skin.as_deref() == Some("blue")
            && model
                .models
                .iter()
                .any(|asset| asset.model == "models/new.md3")
    }));
    apply_delta(&mut reconstructed, &delta);

    let authoritative = map.collect_replication_baseline();
    assert_eq!(reconstructed.dynamic_models, authoritative.dynamic_models);
}

#[test]
fn lasergun_public_observation_reads_and_mutations_preserve_active_beam() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 93);
    sim.add_player(0, walking(Vec3::new(0.0, 0.0, 100.0)));
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::Lasergun, 100);
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::RocketLauncher, 100);

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            select: Some(WeaponId::Lasergun),
            ..PlayerInput::default()
        },
    );
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|player| player.slot == 0 && player.firing_laser)
    );

    let before_read = sim.state_hash();
    let post_fire_ammo = sim.inventory(0).unwrap().ammo(WeaponId::Lasergun);
    assert_eq!(post_fire_ammo, 99);
    let ammo = sim.inventory_mut(0).unwrap().ammo(WeaponId::Lasergun);
    assert_eq!(ammo, post_fire_ammo);
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|player| player.slot == 0 && player.firing_laser)
    );
    assert_eq!(sim.state_hash(), before_read);

    let before_unchanged_assignment = sim.state_hash();
    sim.inventory_mut(0)
        .unwrap()
        .set_ammo(WeaponId::Lasergun, ammo);
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|player| player.slot == 0 && player.firing_laser)
    );
    assert_eq!(sim.state_hash(), before_unchanged_assignment);

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            ..PlayerInput::default()
        },
    );
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|player| player.slot == 0 && player.firing_laser)
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .all(|player| player.slot != 0 || !player.firing_laser)
    );

    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: false,
            select: Some(WeaponId::Lasergun),
            ..PlayerInput::default()
        },
    );
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.inventory_mut(0)
        .unwrap()
        .set_ammo(WeaponId::Lasergun, 2);
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .any(|player| player.slot == 0 && player.firing_laser)
    );

    sim.inventory_mut(0)
        .unwrap()
        .set_ammo(WeaponId::Lasergun, 0);
    sim.tick(&Floor, &models).unwrap();
    assert!(
        sim.collect_replication_baseline()
            .players
            .iter()
            .all(|player| player.slot != 0 || !player.firing_laser)
    );
}

#[test]
fn multi_same_family_tombstones_reuse_and_dropped_ack_window() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_movement_locked(false);
    map.set_player(2, walking(Vec3::new(10.0, 20.0, 24.0)));
    map.set_player(3, walking(Vec3::new(30.0, 40.0, 24.0)));
    map.set_dynamic_model_with_skin(
        7,
        "models/old-seven.md3",
        None,
        Vec3::new(1.0, 2.0, 3.0),
        45.0,
    );
    map.set_dynamic_model_with_skin(
        8,
        "models/old-eight.md3",
        Some("red"),
        Vec3::new(4.0, 5.0, 6.0),
        90.0,
    );
    map.think(8);

    let published = map.collect_replication_baseline();
    let mut reconstructed = published.clone();

    assert!(map.remove_player(2));
    assert!(map.remove_player(3));
    map.clear_dynamic_model(7);
    map.clear_dynamic_model(8);
    map.think(16);

    let removed = map.collect_replication_delta(1).unwrap();
    assert_eq!(removed.server_tick, 2);
    assert_eq!(removed.base_tick, Some(1));
    assert_eq!(removed.removed_players, vec![2, 3]);
    assert_eq!(removed.removed_dynamic_models, vec![7, 8]);
    apply_delta(&mut reconstructed, &removed);
    assert_eq!(
        reconstructed.players,
        map.collect_replication_baseline().players
    );
    assert_eq!(
        reconstructed.dynamic_models,
        map.collect_replication_baseline().dynamic_models
    );

    map.set_player(2, walking(Vec3::new(50.0, 60.0, 24.0)));
    map.set_player(3, walking(Vec3::new(70.0, 80.0, 24.0)));
    map.set_dynamic_model_with_skin(
        7,
        "models/new-seven.md3",
        Some("blue"),
        Vec3::new(7.0, 8.0, 9.0),
        180.0,
    );
    map.set_dynamic_model_with_skin(
        8,
        "models/new-eight.md3",
        None,
        Vec3::new(10.0, 11.0, 12.0),
        270.0,
    );
    map.think(24);

    let reused = map.collect_replication_delta(2).unwrap();
    assert_eq!(reused.removed_players, Vec::<u8>::new());
    assert_eq!(reused.removed_dynamic_models, Vec::<u32>::new());
    assert!(reused.players.iter().any(|player| player.slot == 2));
    assert!(reused.players.iter().any(|player| player.slot == 3));
    assert!(
        reused
            .dynamic_models
            .iter()
            .any(|model| model.id == 7 && model.skin.as_deref() == Some("blue"))
    );
    assert!(reused.dynamic_models.iter().any(|model| model.id == 8));

    map.think(i64::from(257) * 8);
    assert_eq!(map.tick(), 257);
    assert!(map.collect_replication_delta(1).is_some());
    assert!(map.collect_replication_delta(0).is_none());
}

#[test]
fn same_tick_dynamic_model_reruns_preserve_published_value() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_dynamic_model_with_skin(7, "models/old.md3", None, Vec3::ZERO, 0.0);
    map.think(8);

    let tick_one = map.collect_replication_delta(0).unwrap();
    assert!(tick_one.dynamic_models.iter().any(|model| {
        model.id == 7
            && model
                .models
                .iter()
                .any(|asset| asset.model == "models/old.md3")
    }));

    map.set_dynamic_model_with_skin(7, "models/new.md3", None, Vec3::new(1.0, 2.0, 3.0), 45.0);
    let early = map.collect_replication_delta(0).unwrap();
    assert!(early.dynamic_models.iter().any(|model| {
        model.id == 7
            && model
                .models
                .iter()
                .any(|asset| asset.model == "models/old.md3")
    }));

    map.think(8);
    let rerun = map.collect_replication_delta(0).unwrap();
    assert_eq!(rerun.dynamic_models, tick_one.dynamic_models);
    assert!(
        map.collect_replication_baseline()
            .dynamic_models
            .iter()
            .any(|model| {
                model.id == 7
                    && model
                        .models
                        .iter()
                        .any(|asset| asset.model == "models/old.md3")
            })
    );

    map.think(16);
    let advanced = map.collect_replication_delta(1).unwrap();
    assert!(advanced.dynamic_models.iter().any(|model| {
        model.id == 7
            && model
                .models
                .iter()
                .any(|asset| asset.model == "models/new.md3")
    }));
}

#[test]
fn same_tick_player_reruns_preserve_published_value() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 101);
    sim.add_player(3, walking(Vec3::new(10.0, 20.0, 24.0)));
    sim.tick(&Floor, &models).unwrap();
    let old = sim.collect_replication_delta(0).unwrap().players[0]
        .pmove
        .origin;

    sim.map_mut()
        .set_player_motion(3, Vec3::new(100.0, 200.0, 24.0), Vec3::ZERO, 90.0, 0.0);
    assert_eq!(
        sim.collect_replication_delta(0).unwrap().players[0]
            .pmove
            .origin,
        old
    );

    sim.map_mut().tick_players(&Floor, &models, 8).unwrap();
    assert_eq!(
        sim.collect_replication_delta(0).unwrap().players[0]
            .pmove
            .origin,
        old
    );

    sim.tick(&Floor, &models).unwrap();
    let advanced = sim.collect_replication_delta(1).unwrap();
    let origin = advanced
        .players
        .iter()
        .find(|player| player.slot == 3)
        .unwrap()
        .pmove
        .origin;
    assert_ne!(origin, old);
}

#[test]
fn same_tick_mover_and_visibility_reruns_preserve_published_value() {
    let entities = vec![
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "func_wall"),
            ("model", "*1"),
            ("spawnflags", "2"),
            ("origin", "300 0 24"),
        ]),
    ];
    let mut map = MapEntities::spawn(&entities, &Models);
    assert!(map.activate(1, 8));
    map.think(8);
    let published = map.collect_replication_delta(0).unwrap();
    assert!(published.movers.iter().any(|pose| pose.entity == 1));
    assert!(
        published
            .lump_visibility
            .iter()
            .any(|&(id, visible)| id == 1 && visible)
    );

    assert!(map.activate(1, 8));
    let early = map.collect_replication_delta(0).unwrap();
    assert_eq!(early.movers, published.movers);
    assert_eq!(early.lump_visibility, published.lump_visibility);
    map.think(8);
    assert_eq!(
        map.collect_replication_delta(0).unwrap().movers,
        published.movers
    );
    assert_eq!(
        map.collect_replication_delta(0).unwrap().lump_visibility,
        published.lump_visibility
    );

    map.think(16);
    let advanced = map.collect_replication_delta(1).unwrap();
    assert!(advanced.movers.iter().all(|pose| pose.entity != 1));
    assert!(
        advanced
            .lump_visibility
            .iter()
            .any(|&(id, visible)| id == 1 && !visible)
    );
}

#[test]
fn same_tick_projectile_rerun_preserves_published_pose() {
    let (entities, models) = synthetic_map();
    let mut sim = Sim::new(MapEntities::spawn(&entities, &models), 103);
    sim.add_player(0, walking(Vec3::new(0.0, 0.0, 100.0)));
    sim.inventory_mut(0)
        .unwrap()
        .give_weapon(WeaponId::RocketLauncher, 20);
    for _ in 0..30 {
        sim.tick(&Floor, &models).unwrap();
    }
    sim.push_weapon_input(
        0,
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    sim.tick(&Floor, &models).unwrap();

    let published = sim.collect_replication_delta(30).unwrap();
    let old = published.projectiles[0].clone();
    sim.map_mut().tick_players(&Floor, &models, 31 * 8).unwrap();
    let rerun = sim.collect_replication_delta(30).unwrap();
    assert_eq!(rerun.projectiles, vec![old.clone()]);
    assert_eq!(
        sim.collect_replication_baseline().projectiles,
        vec![old.clone()]
    );

    sim.tick(&Floor, &models).unwrap();
    let advanced = sim.collect_replication_delta(31).unwrap();
    assert_eq!(advanced.projectiles.len(), 1);
    assert_ne!(advanced.projectiles[0].origin, old.origin);
}
