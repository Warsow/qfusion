use qf_content::bsp::entities::Entity;
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::Team;
use qf_sim::entities::{BrushModels, MapEntities, MapSpawnFilter};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{CONTENTS_SOLID, PmTrace, PmoveWorld};
use qf_sim::movement::walk::WalkPlayer;
use qf_sim::sim::Sim;

struct Models;

impl BrushModels for Models {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        match index {
            0 => Some((Vec3::ZERO, Vec3::ZERO)),
            1 => Some((Vec3::new(-10.0, -10.0, -10.0), Vec3::new(10.0, 10.0, 10.0))),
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

struct Clear;

impl PmoveWorld for Clear {
    fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        PmTrace::miss(end)
    }

    fn point_contents(&self, _point: Vec3) -> u32 {
        0
    }
}

struct StaticWall;

impl PmoveWorld for StaticWall {
    fn trace(&self, start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        if mask & CONTENTS_SOLID == 0
            || (start.x <= 50.0 && end.x <= 50.0)
            || (start.x >= 50.0 && end.x >= 50.0)
        {
            return PmTrace::miss(end);
        }

        let mut trace = PmTrace::miss(end);
        trace.fraction = 0.5;
        trace.end_position = start.lerp(end, 0.5);
        trace.contents = CONTENTS_SOLID;
        trace.entity = 0;
        trace
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        if point.x == 50.0 { CONTENTS_SOLID } else { 0 }
    }
}

fn ent(properties: &[(&str, &str)]) -> Entity {
    Entity {
        properties: properties
            .iter()
            .map(|(key, value)| ((*key).to_owned(), (*value).to_owned()))
            .collect(),
    }
}

fn walking(origin: Vec3) -> WalkPlayer {
    WalkPlayer::from_noclip(&NoclipPlayer {
        position: origin,
        view_angles: ViewAngles::ZERO,
    })
}

#[test]
fn public_signatures_are_available_for_maps_filtering_and_los() {
    type MapLosFn =
        fn(&MapEntities, &dyn PmoveWorld, &dyn BrushModels, Vec3, f32, Option<Team>) -> Vec<u8>;
    type SimLosFn = fn(&Sim, &dyn PmoveWorld, &dyn BrushModels, Vec3, f32, Option<Team>) -> Vec<u8>;

    let _: MapSpawnFilter = MapSpawnFilter::new("dm", false, true);
    let _: fn(&[Entity], &dyn BrushModels, &MapSpawnFilter) -> MapEntities =
        MapEntities::spawn_with_filter;
    let _: MapLosFn = MapEntities::players_in_los_radius;
    let _: fn(&[Entity], &dyn BrushModels, &MapSpawnFilter, u64) -> Sim = Sim::new_with_filter;
    let _: fn(
        &qf_content::bsp::Bsp,
        &dyn BrushModels,
        &MapSpawnFilter,
        u64,
    ) -> Result<Sim, qf_content::bsp::entities::EntityParseError> = Sim::from_bsp_with_filter;
    let _: SimLosFn = Sim::players_in_los_radius;
}

#[test]
fn filter_defaults_worldspawn_mixed_lists_team_rules_and_pickups() {
    let ffa = MapSpawnFilter::free_for_all();
    assert_eq!(ffa.mode_tag, "dm");
    assert!(!ffa.team_based);
    assert_eq!(ffa.max_players_in_team, 0);
    assert!(ffa.spawn_pickups);

    let entities = vec![
        ent(&[("classname", "worldspawn"), ("notteam", "1")]),
        ent(&[("classname", "target_relay"), ("notteam", "1")]),
        ent(&[("classname", "target_relay"), ("notfree", "1")]),
        ent(&[("classname", "target_relay"), ("gametype", "BOMb, ctf")]),
        ent(&[("classname", "target_relay"), ("not_gametype", "bomb")]),
        ent(&[("classname", "item_health_small"), ("origin", "0 0 0")]),
    ];

    let mut bomb = MapSpawnFilter::new("bOmB", true, false);
    bomb.max_players_in_team = 5;
    let map = MapEntities::spawn_with_filter(&entities, &Models, &bomb);
    assert!(map.triggers_of("worldspawn").contains(&0));
    assert_eq!(map.triggers_of("target_relay"), vec![2, 3]);
    assert_eq!(map.entity_visibility(), vec![(5, false)]);
    assert_eq!(
        map.collect_replication_baseline().lump_visibility,
        vec![(5, false)]
    );

    let duel_entities = vec![
        ent(&[("classname", "worldspawn")]),
        ent(&[("classname", "target_relay"), ("notduel", "1")]),
        ent(&[("classname", "target_relay"), ("notfree", "1")]),
        ent(&[("classname", "target_relay"), ("gametype", "DUeL")]),
        ent(&[("classname", "target_relay"), ("not_gametype", "duel")]),
    ];
    let mut duel = MapSpawnFilter::new("DuEl", true, true);
    duel.max_players_in_team = 1;
    let duel_map = MapEntities::spawn_with_filter(&duel_entities, &Models, &duel);
    assert_eq!(duel_map.triggers_of("worldspawn"), vec![0]);
    assert_eq!(duel_map.triggers_of("target_relay"), vec![3]);

    let ffa_entities = vec![
        ent(&[("classname", "worldspawn")]),
        ent(&[("classname", "target_relay"), ("notfree", "1")]),
        ent(&[("classname", "target_relay"), ("gametype", "DM")]),
        ent(&[("classname", "item_health_small"), ("origin", "0 0 0")]),
    ];
    let ffa_map = MapEntities::spawn_with_filter(&ffa_entities, &Models, &ffa);
    assert_eq!(ffa_map.triggers_of("target_relay"), vec![2]);
    assert_eq!(ffa_map.entity_visibility(), vec![(3, true)]);
}

#[test]
fn los_radius_filters_three_dimensions_teams_and_invalid_radius() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_player(2, walking(Vec3::new(0.0, 0.0, 10.0)));
    map.set_player(9, walking(Vec3::new(6.0, 8.0, 0.0)));
    map.set_player(5, walking(Vec3::new(0.0, 0.0, 5.0)));
    map.set_player(7, walking(Vec3::new(0.0, 0.0, 5.0)));
    map.set_player(3, walking(Vec3::new(11.0, 0.0, 0.0)));

    map.with_player_mut(2, |player| player.team = Team::Alpha);
    map.with_player_mut(9, |player| player.team = Team::Beta);
    map.with_player_mut(5, |player| player.team = Team::Beta);
    map.with_player_mut(7, |player| player.team = Team::Beta);
    map.with_player_mut(3, |player| player.team = Team::Beta);
    map.set_noclip(5, true);
    map.set_alive(7, false);

    let all = map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, 10.0, None);
    assert_eq!(all, vec![2, 9]);

    let alpha = map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, 10.0, Some(Team::Alpha));
    assert_eq!(alpha, vec![2]);

    let beta = map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, 10.0, Some(Team::Beta));
    assert_eq!(beta, vec![9]);

    assert!(
        map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, -1.0, None)
            .is_empty()
    );
    assert!(
        map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, f32::INFINITY, None)
            .is_empty()
    );
    assert!(
        map.players_in_los_radius(&Clear, &Models, Vec3::ZERO, f32::NAN, None)
            .is_empty()
    );
}

#[test]
fn los_uses_static_solid_and_mover_occlusion() {
    let mut map = MapEntities::spawn(&[], &Models);
    map.set_player(4, walking(Vec3::new(100.0, 0.0, 0.0)));
    assert!(
        map.players_in_los_radius(&StaticWall, &Models, Vec3::ZERO, 100.0, None)
            .is_empty()
    );

    let mover_lump = vec![
        ent(&[("classname", "worldspawn")]),
        ent(&[
            ("classname", "func_door"),
            ("model", "*1"),
            ("origin", "50 0 0"),
        ]),
    ];
    let mover_map = MapEntities::spawn(&mover_lump, &Models);
    assert_eq!(mover_map.mover_poses().len(), 1);

    let mut mover_map = mover_map;
    mover_map.set_player(4, walking(Vec3::new(100.0, 0.0, 0.0)));
    assert!(
        mover_map
            .players_in_los_radius(&Clear, &Models, Vec3::ZERO, 100.0, None)
            .is_empty()
    );
}

#[test]
fn sim_filter_facade_and_los_signature_use_public_apis() {
    let lump = vec![
        ent(&[("classname", "worldspawn")]),
        ent(&[("classname", "item_health_small"), ("origin", "0 0 0")]),
    ];
    let filter = MapSpawnFilter::new("dm", false, false);
    let mut sim = Sim::new_with_filter(&lump, &Models, &filter, 1234);

    sim.add_player(8, walking(Vec3::new(6.0, 8.0, 0.0)));
    sim.map_mut()
        .with_player_mut(8, |player| player.team = Team::Beta);

    assert_eq!(sim.map_mut().entity_visibility(), vec![(1, false)]);
    assert_eq!(
        sim.players_in_los_radius(&Clear, &Models, Vec3::ZERO, 10.0, Some(Team::Beta),),
        vec![8]
    );
}
