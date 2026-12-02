//! The ECS `Movement` system against the direct `pmove` + touch-hook path.

use super::*;
use crate::movement::pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld};

struct Models;

impl BrushModels for Models {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        match index {
            0 => Some((Vec3::ZERO, Vec3::ZERO)),
            1 => Some((Vec3::new(-32.0, -64.0, -8.0), Vec3::new(32.0, 64.0, 8.0))),
            2 => Some((Vec3::new(200.0, -64.0, 0.0), Vec3::new(232.0, 64.0, 128.0))),
            3 => Some((Vec3::new(-32.0, -64.0, -32.0), Vec3::new(32.0, 64.0, 32.0))),
            _ => None,
        }
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        let (lo, hi) = self.model_bounds(index).unwrap();
        (0..3).all(|axis| {
            mins[axis] <= hi[axis] + origin[axis] && maxs[axis] >= lo[axis] + origin[axis]
        })
    }
}

/// Flat floor at z = 0.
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

fn ent(properties: &[(&str, &str)]) -> Entity {
    Entity {
        properties: properties
            .iter()
            .map(|(k, v)| ((*k).to_owned(), (*v).to_owned()))
            .collect(),
    }
}

fn map() -> MapEntities {
    let lump = [
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "trigger_push"),
            ("model", "*1"),
            ("target", "t"),
        ]),
        ent(&[
            ("classname", "target_position"),
            ("targetname", "t"),
            ("origin", "150 0 96"),
        ]),
        ent(&[
            ("classname", "func_door"),
            ("model", "*2"),
            ("speed", "100"),
        ]),
    ];
    MapEntities::spawn(&lump, &Models)
}

fn command(tick: usize) -> WalkCommand {
    WalkCommand {
        forward: 1.0,
        right: if tick % 90 < 20 { 0.5 } else { 0.0 },
        up: if tick % 70 == 5 { 1.0 } else { 0.0 },
        special: tick % 110 == 40,
        zoom: false,
        view_angles: qf_math::ViewAngles::new(0.0, (tick as f32 * 0.7).sin() * 25.0, 0.0),
    }
}

fn walker() -> WalkPlayer {
    let mut player = WalkPlayer::from_noclip(&crate::movement::player::NoclipPlayer {
        position: Vec3::new(-140.0, 0.0, 0.0),
        view_angles: qf_math::ViewAngles::ZERO,
    });
    player.state.origin = Vec3::new(-140.0, 0.0, 24.0);
    player
}

#[test]
fn ecs_movement_is_bit_identical_to_the_direct_path() {
    let (mut direct, mut direct_map) = (walker(), map());
    let mut ecs = map();
    ecs.set_movement_locked(false);
    ecs.set_player(0, walker());
    let mut touched_a_trigger = false;

    for tick in 0..600 {
        let time = (tick as i64 + 1) * 8;
        let command = command(tick);

        let poses = direct_map.mover_poses().to_vec();
        let solid = MoverWorld::new(&Floor, &Models, &poses);
        let mut touch = direct_map.player_touch(&Models, time);
        let outcome = direct
            .step_with_outcome(&solid, command, Some(&mut touch))
            .unwrap();
        direct_map.player_touched(&direct.touched, time);
        direct_map.step_movers(
            &Models,
            &Floor,
            time,
            Some(PushedPlayer {
                slot: None,
                state: &mut direct.state,
                ground_entity: direct.ground_entity,
            }),
        );
        let direct_events = direct_map.drain_events();

        ecs.push_input(0, command);
        ecs.tick_players(&Floor, &Models, time).unwrap();
        let moved = ecs.player(0).unwrap().clone();
        let ecs_events = ecs.drain_events();

        assert_eq!(moved.state, direct.state, "state at tick {tick}");
        assert_eq!(moved.events, direct.events, "events at tick {tick}");
        assert_eq!(moved.ground_entity, direct.ground_entity);
        assert_eq!(moved.touched, direct.touched);
        assert_eq!(moved.view_angles, direct.view_angles);
        assert_eq!(
            ecs.last_outcome(0),
            Some(&outcome),
            "outcome at tick {tick}"
        );
        assert_eq!(ecs_events, direct_events, "trigger events at tick {tick}");
        assert_eq!(ecs.mover_poses(), direct_map.mover_poses());
        touched_a_trigger |= !moved.events.is_empty();
    }
    assert!(touched_a_trigger, "the scene must exercise the jump pad");
    assert_eq!(ecs.tick(), 600);
}

#[test]
fn players_are_visited_in_slot_order_and_hash_ignores_insertion_order() {
    let mut a = map();
    let mut other = walker();
    other.state.origin[0] = 140.0;
    a.set_player(2, walker());
    a.set_player(0, other.clone());
    let mut b = map();
    b.set_player(0, other);
    b.set_player(2, walker());
    for tick in 0..50 {
        for map in [&mut a, &mut b] {
            map.push_input(0, command(tick));
            map.push_input(2, command(tick + 3));
            map.tick_players(&Floor, &Models, (tick as i64 + 1) * 8)
                .unwrap();
        }
    }
    assert_eq!(a.state_hash(), b.state_hash());
    let (first, second) = (a.player(0).unwrap().state, a.player(2).unwrap().state);
    assert_ne!(first, second);
    assert!(a.remove_player(2));
    assert!(a.player(2).is_none());
}

#[test]
fn sparse_slot_index_does_not_fill_or_leave_dangling_slots() {
    let mut map = map();
    map.set_player(2, walker());
    assert!(map.get_player(0).is_none());
    assert!(map.get_player(1).is_none());
    assert!(map.get_player(2).is_some());
    assert_eq!(map.player_count(), 1);

    assert!(map.remove_player(2));
    assert!(!map.remove_player(2));
    assert_eq!(map.player_count(), 0);
    assert!(map.get_player(2).is_none());

    let slot = map.add_roster_player(crate::combat::Team::Beta);
    assert_eq!(slot, 0);
    assert!(map.get_player(0).is_some());
}

#[test]
fn slots_are_dense_and_stable() {
    let mut map = map();
    map.init_roster();
    assert_eq!(map.add_roster_player(crate::combat::Team::Alpha), 0);
    assert_eq!(map.add_roster_player(crate::combat::Team::Beta), 1);
    map.with_player_mut(0, |player| player.health = 42.0)
        .unwrap();
    assert_eq!(map.player_count(), 2);
    assert_eq!(map.get_player(0).unwrap().health, 42.0);
    assert_eq!(map.get_player(1).unwrap().team, crate::combat::Team::Beta);
    assert!(map.get_player(2).is_none());
}

#[test]
fn spectator_team_updates_noclip_and_alive() {
    let mut map = map();
    map.init_roster();
    assert_eq!(map.add_roster_player(crate::combat::Team::Spectator), 0);
    let spectator = map.get_player(0).unwrap();
    assert_eq!(spectator.team, crate::combat::Team::Spectator);
    assert!(!spectator.alive);

    map.with_player_mut(0, |player| player.team = crate::combat::Team::Alpha)
        .unwrap();
    assert_eq!(map.get_player(0).unwrap().team, crate::combat::Team::Alpha);

    map.with_player_mut(0, |player| {
        player.team = crate::combat::Team::Spectator;
        player.alive = true;
    })
    .unwrap();
    let spectator = map.get_player(0).unwrap();
    assert_eq!(spectator.team, crate::combat::Team::Spectator);
    assert!(!spectator.alive);
}

#[test]
fn movement_starts_locked() {
    let mut map = map();
    map.init_roster();
    assert!(map.movement_locked());
    map.set_movement_locked(false);
    assert!(!map.movement_locked());
}

#[test]
fn next_player_uses_refreshed_pose_cache_after_mover_toggle() {
    let lump = [
        ent(&[("classname", "worldspawn"), ("gravity", "800")]),
        ent(&[
            ("classname", "trigger_once"),
            ("model", "*1"),
            ("origin", "-64 0 24"),
            ("target", "wall"),
        ]),
        ent(&[
            ("classname", "func_wall"),
            ("model", "*3"),
            ("origin", "0 0 24"),
            ("targetname", "wall"),
            ("spawnflags", "4"),
        ]),
    ];
    let mut map = MapEntities::spawn(&lump, &Models);
    let mut player0 = walker();
    player0.state.origin = Vec3::new(-120.0, -48.0, 24.0);
    player0.state.velocity = Vec3::new(320.0, 0.0, 0.0);
    let mut player1 = walker();
    player1.state.origin = Vec3::new(-120.0, 48.0, 24.0);
    player1.state.velocity = Vec3::new(320.0, 0.0, 0.0);
    map.set_player(0, player0);
    map.set_player(1, player1);
    let command = WalkCommand {
        forward: 1.0,
        ..WalkCommand::default()
    };

    for tick in 0..160 {
        map.push_input(0, command);
        map.push_input(1, command);
        map.tick_players(&Floor, &Models, (tick as i64 + 1) * 8)
            .unwrap();
    }

    assert!(
        map.mover_poses().is_empty(),
        "the func_wall should be inactive after Player 0 triggers it"
    );
    assert!(
        map.player(1).unwrap().state.origin[0] > 64.0,
        "Player 1 collided with stale func_wall poses: x={}",
        map.player(1).unwrap().state.origin[0]
    );
}

#[test]
fn walking_players_collide_with_octagonal_bodies() {
    let mut map = map();
    let mut moving = walker();
    moving.state.origin = Vec3::new(-34.0, 0.0, 24.0);
    moving.state.velocity = Vec3::new(320.0, 0.0, 0.0);
    let mut blocking = walker();
    blocking.state.origin = Vec3::new(0.0, 0.0, 24.0);
    map.set_player(0, moving);
    map.set_player(1, blocking);

    map.push_input(0, WalkCommand::default());
    map.tick_players(&Floor, &Models, 8).unwrap();

    let moved = map.player(0).unwrap();
    assert!(
        moved.state.origin[0] <= -32.0,
        "player passed through body at x={}",
        moved.state.origin[0]
    );
    let blocker = map.player(1).unwrap();
    assert_eq!(blocker.state.origin[0], 0.0);
    assert_eq!(blocker.state.origin[1], 0.0);
    assert!((blocker.state.origin[2] - 24.0).abs() < 0.01);
}

#[test]
fn non_finite_input_is_reported_without_moving() {
    let mut map = map();
    map.set_player(0, walker());
    let before = map.player(0).unwrap().state;
    map.push_input(
        0,
        WalkCommand {
            forward: f32::NAN,
            ..WalkCommand::default()
        },
    );
    assert_eq!(
        map.tick_players(&Floor, &Models, 8),
        Err(StepError::NonFiniteInput)
    );
    assert_eq!(map.player(0).unwrap().state, before);
}

#[test]
fn roster_mutations_and_physics_share_one_player_state() {
    let mut map = map();
    map.init_roster();
    let slot = map.add_roster_player(crate::combat::Team::Beta);
    assert!(map.get_player(slot).unwrap().health == 0.0);
    map.with_player_mut(slot, |player| {
        player.alive = true;
        player.health = 75.0;
        player.origin = Vec3::new(12.0, 34.0, 56.0);
        player.yaw = 90.0;
        player
            .inventory
            .give_weapon(crate::combat::WeaponId::RocketLauncher, 7);
        player.stats.insert("rounds".to_owned(), 3);
    })
    .unwrap();
    map.set_noclip(0, true);
    map.push_input(
        0,
        WalkCommand {
            forward: 1.0,
            ..WalkCommand::default()
        },
    );

    map.tick_players(&Floor, &Models, 8).unwrap();

    let snapshot = map.get_player(slot).unwrap();
    let physics = map.player(0).unwrap();
    assert_eq!(snapshot.origin, physics.state.origin);
    assert_eq!(snapshot.velocity, physics.state.velocity);
    assert_eq!(snapshot.yaw, physics.view_angles.yaw);
    assert_eq!(snapshot.pitch, physics.view_angles.pitch);
    assert_eq!(snapshot.health, 75.0);
    assert_eq!(snapshot.stats.get("rounds"), Some(&3));
    assert_eq!(
        snapshot
            .inventory
            .ammo(crate::combat::WeaponId::RocketLauncher),
        map.inventory(0)
            .unwrap()
            .ammo(crate::combat::WeaponId::RocketLauncher)
    );
}

#[test]
fn surviving_projectiles_keep_their_ecs_entity_and_assets() {
    use qf_content::assets::paths::{models, sounds};

    use super::weapons::{Shot, ShotAssets};

    let mut map = map();
    map.set_player(0, walker());
    map.set_noclip(0, true);
    map.inventory_mut(0)
        .unwrap()
        .give_weapon(crate::combat::WeaponId::RocketLauncher, 3);
    for tick in 0..8 {
        map.tick_players(&Floor, &Models, (tick + 1) * 8).unwrap();
    }
    map.push_weapon_input(
        0,
        crate::combat::PlayerInput {
            fire: true,
            ..Default::default()
        },
    );
    map.tick_players(&Floor, &Models, 72).unwrap();

    let (entity, age, assets) = map
        .world
        .query::<(bevy_ecs::entity::Entity, &Shot, &ShotAssets)>()
        .iter(&map.world)
        .map(|(entity, shot, assets)| (entity, shot.0.age_ms, *assets))
        .next()
        .expect("rocket remains in flight");
    assert_eq!(assets.model, models::PROJECTILE_ROCKET);
    assert_eq!(assets.loop_sound, Some(sounds::ROCKET_FLY));
    assert!(!assets.optional_model);
    assert_eq!(age, 8);

    map.push_weapon_input(0, crate::combat::PlayerInput::default());
    map.tick_players(&Floor, &Models, 80).unwrap();

    let (survivor, age, survivor_assets) = map
        .world
        .query::<(bevy_ecs::entity::Entity, &Shot, &ShotAssets)>()
        .iter(&map.world)
        .map(|(entity, shot, assets)| (entity, shot.0.age_ms, *assets))
        .next()
        .expect("rocket survives the next tick");
    assert_eq!(survivor, entity);
    assert_eq!(age, 16);
    assert_eq!(survivor_assets, assets);
}

#[test]
fn generic_los_filters_and_sorts_players_in_three_dimensions() {
    struct Clear;
    impl PmoveWorld for Clear {
        fn trace(&self, _: Vec3, _: Vec3, _: Vec3, end: Vec3, _: u32) -> PmTrace {
            PmTrace::miss(end)
        }
        fn point_contents(&self, _: Vec3) -> u32 {
            0
        }
    }

    let mut map = MapEntities::spawn(&[], &Models);
    map.set_movement_locked(false);
    for slot in [5, 1, 3] {
        map.set_player(slot, walker());
    }
    map.set_player_motion(5, Vec3::new(6.0, 8.0, 0.0), Vec3::ZERO, 0.0, 0.0);
    map.set_player_motion(1, Vec3::ZERO, Vec3::ZERO, 0.0, 0.0);
    map.set_player_motion(3, Vec3::new(0.0, 0.0, 10.1), Vec3::ZERO, 0.0, 0.0);
    map.with_player_mut(usize::from(5_u8), |player| {
        player.team = crate::combat::player::Team::Beta
    });
    map.with_player_mut(usize::from(1_u8), |player| {
        player.team = crate::combat::player::Team::Alpha
    });
    map.set_alive(1, false);
    map.set_noclip(3, true);

    let clear = Clear;
    let all = map.players_in_los_radius(&clear, &Models, Vec3::ZERO, 10.0, None);
    assert_eq!(all, vec![5]);
    let beta = map.players_in_los_radius(
        &clear,
        &Models,
        Vec3::ZERO,
        10.0,
        Some(crate::combat::player::Team::Beta),
    );
    assert_eq!(beta, vec![5]);
    assert!(
        map.players_in_los_radius(&clear, &Models, Vec3::ZERO, -1.0, None)
            .is_empty()
    );
    assert!(
        map.players_in_los_radius(&clear, &Models, Vec3::ZERO, f32::NAN, None)
            .is_empty()
    );
}

#[test]
fn replication_baseline_delta_tombstones_and_queries_are_stable() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_movement_locked(false);
    map.set_player(2, walker());
    map.set_dynamic_model_with_skin(
        7,
        "models/test.md3",
        Some("skins/red.skin"),
        Vec3::ZERO,
        45.0,
    );
    map.think(8);
    let baseline = map.collect_replication_baseline();
    assert_eq!(baseline.base_tick, None);
    assert_eq!(
        baseline
            .players
            .iter()
            .map(|player| player.slot)
            .collect::<Vec<_>>(),
        vec![2]
    );
    assert_eq!(
        baseline.dynamic_models[0].skin.as_deref(),
        Some("skins/red.skin")
    );
    let hash = map.state_hash();
    assert_eq!(map.collect_replication_delta(1).unwrap().players.len(), 0);
    assert_eq!(map.state_hash(), hash);
    assert!(map.collect_replication_delta(2).is_none());

    map.set_dynamic_model_with_skin(
        7,
        "models/test.md3",
        Some("skins/red.skin"),
        Vec3::ZERO,
        45.0,
    );
    map.think(16);
    assert!(
        map.collect_replication_delta(1)
            .unwrap()
            .dynamic_models
            .is_empty()
    );
    map.set_dynamic_model_with_skin(
        7,
        "models/test.md3",
        Some("skins/blue.skin"),
        Vec3::ZERO,
        45.0,
    );
    map.set_player_motion(2, Vec3::new(10.0, 0.0, 24.0), Vec3::ZERO, 90.0, 0.0);
    map.think(24);
    let delta = map.collect_replication_delta(2).unwrap();
    assert_eq!(delta.players[0].teleport_seq, 1);
    assert_eq!(
        delta.dynamic_models[0].skin.as_deref(),
        Some("skins/blue.skin")
    );

    map.clear_dynamic_model(7);
    assert!(map.remove_player(2));
    map.think(32);
    let removed = map.collect_replication_delta(3).unwrap();
    assert_eq!(removed.removed_players, vec![2]);
    assert_eq!(removed.removed_dynamic_models, vec![7]);
    assert_eq!(map.state_hash(), map.state_hash());
}

#[test]
fn replication_acknowledgement_window_is_exactly_256_ticks() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.think(8 * 256);
    assert!(map.collect_replication_delta(0).is_some());
    map.think(8 * 257);
    assert!(map.collect_replication_delta(0).is_none());
    assert!(map.collect_replication_delta(258).is_none());
    assert_eq!(
        map.collect_replication_delta(257).unwrap().base_tick,
        Some(257)
    );
}

#[test]
fn movement_lock_restores_each_player_stats_and_handles_new_players() {
    let mut map = map();
    map.set_movement_locked(false);
    let mut first = walker();
    first.state.stats.max_speed = 411;
    first.state.stats.jump_speed = 301;
    first.state.stats.features = 0x1234;
    let first_stats = first.state.stats;
    map.set_player(0, first);

    map.set_movement_locked(true);
    let locked = map.player(0).unwrap().state.stats;
    assert_eq!(locked.features, 0);
    assert_eq!(locked.no_user_control, 1);
    assert_eq!(locked.max_speed, 0);
    map.set_movement_locked(true);
    assert_eq!(map.player(0).unwrap().state.stats, locked);

    let mut second = walker();
    second.state.stats.max_speed = 275;
    second.state.stats.features = 0x4321;
    let second_stats = second.state.stats;
    map.set_player(1, second);
    assert_eq!(map.player(1).unwrap().state.stats.features, 0);

    map.set_movement_locked(false);
    assert_eq!(map.player(0).unwrap().state.stats, first_stats);
    assert_eq!(map.player(1).unwrap().state.stats, second_stats);
}

#[test]
fn replication_defers_between_tick_despawns_until_next_publication() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_movement_locked(false);
    map.set_player(4, walker());
    map.think(8);
    assert!(map.remove_player(4));
    assert!(
        map.collect_replication_delta(0)
            .unwrap()
            .removed_players
            .is_empty()
    );
    map.think(16);
    assert_eq!(
        map.collect_replication_delta(1).unwrap().removed_players,
        vec![4]
    );
}

#[test]
fn replication_tracks_player_facets_without_dirtying_noops() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_movement_locked(false);
    map.set_player(0, walker());
    map.think(8);
    map.with_player_mut(0, |_| {});
    map.think(16);
    assert!(map.collect_replication_delta(1).unwrap().players.is_empty());

    map.with_player_mut(0, |player| {
        player.health = 73.0;
        player.armor = 12.0;
    });
    map.inventory_mut(0)
        .unwrap()
        .give_weapon(crate::combat::WeaponId::Riotgun, 7);
    map.think(24);
    let changed = map.collect_replication_delta(2).unwrap();
    assert_eq!(changed.players.len(), 1);
    assert_eq!(changed.players[0].health, 73.0);
    assert_eq!(changed.players[0].armor, 12.0);
    assert_eq!(
        changed.players[0]
            .inventory
            .ammo(crate::combat::WeaponId::Riotgun),
        7
    );
}

#[test]
fn replication_reconciles_reused_dynamic_model_keys() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_dynamic_model_with_skin(9, "models/old.md3", None, Vec3::ZERO, 0.0);
    map.think(8);
    map.clear_dynamic_model(9);
    map.set_dynamic_model_with_skin(9, "models/new.md3", Some("skins/new.skin"), Vec3::X, 90.0);
    map.think(16);
    let delta = map.collect_replication_delta(1).unwrap();
    assert!(delta.removed_dynamic_models.is_empty());
    assert_eq!(delta.dynamic_models.len(), 1);
    assert_eq!(delta.dynamic_models[0].models[0].model, "models/new.md3");
    assert_eq!(
        delta.dynamic_models[0].skin.as_deref(),
        Some("skins/new.skin")
    );
}
