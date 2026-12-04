mod common;

use common::{Harness, SyntheticModels, SyntheticWorld, bomb_map, test_match, world_models};
use qf_math::Vec3;
use qf_protocol::ServerFlags;
use qf_server::{
    GameModels, GameWorld, ServerConfig, ServerMatch, ServerResult,
    bot::{BotContext, BotDecision, BotProgram, PRACTICE_BOT_SCRIPT, RhaiBotHost},
    gametype::{BOMB_SCRIPT, RhaiGametypeHost, ScriptValue},
};
use qf_sim::{
    combat::Team,
    movement::pmove::{PmTrace, PmoveWorld},
};
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicBool, Ordering},
};

fn vector(value: &ScriptValue) -> [f32; 3] {
    let ScriptValue::Array(values) = value else {
        panic!("expected vector array");
    };
    assert_eq!(values.len(), 3);
    let mut result = [0.0; 3];
    for (index, value) in values.iter().enumerate() {
        result[index] = match value {
            ScriptValue::Float(value) => *value as f32,
            ScriptValue::Int(value) => *value as f32,
            _ => panic!("expected numeric vector component"),
        };
    }
    result
}

#[derive(Clone, Debug)]
struct BotObservation {
    slot: i64,
    visible_enemies: usize,
    can_ready: bool,
    objective_count: usize,
    objective_kinds: Vec<String>,
    origin: [f32; 3],
    objective_origin: [f32; 3],
    bomb_phase: String,
    attacker: bool,
    carrying: bool,
    plant_site: String,
    progress: f32,
    decision: BotDecision,
}

struct RecordingPracticeBot {
    script: RhaiBotHost,
    observations: Arc<Mutex<Vec<BotObservation>>>,
}

impl BotProgram for RecordingPracticeBot {
    fn init_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<()> {
        self.script.init_bot(b)
    }

    fn tick_bot(&mut self, b: &mut BotContext<'_>) -> ServerResult<BotDecision> {
        let slot = match b.call("slot", &[])? {
            ScriptValue::Int(slot) => slot,
            _ => panic!("expected bot slot"),
        };
        let visible_enemies = match b.call("visible_enemies", &[])? {
            ScriptValue::Array(enemies) => enemies.len(),
            _ => panic!("expected visible enemy array"),
        };
        let can_ready = matches!(b.call("can_ready", &[])?, ScriptValue::Bool(true));
        let origin = b.call("origin", &[])?;
        let origin = vector(&origin);
        let objectives = b.call("objectives", &[])?;
        let ScriptValue::Array(objectives) = objectives else {
            panic!("expected objective array");
        };
        let objective_count = objectives.len();
        let objective_kinds = objectives
            .iter()
            .map(|objective| {
                let ScriptValue::Map(objective) = objective else {
                    panic!("expected objective map");
                };
                match objective.get("kind").expect("objective kind") {
                    ScriptValue::String(kind) => kind.clone(),
                    _ => panic!("expected objective kind string"),
                }
            })
            .collect();
        let Some(ScriptValue::Map(objective)) = objectives.first() else {
            panic!("expected an objective map");
        };
        let objective_origin = vector(objective.get("origin").expect("objective origin"));
        let ScriptValue::Map(hud) = b.call("hud", &[])? else {
            panic!("expected HUD map");
        };
        let hud_string = |key| match hud.get(key).expect(key) {
            ScriptValue::String(value) => value.clone(),
            _ => panic!("expected {key} string"),
        };
        let hud_bool = |key| match hud.get(key).expect(key) {
            ScriptValue::Bool(value) => *value,
            _ => panic!("expected {key} boolean"),
        };
        let progress = match hud.get("progress").expect("progress") {
            ScriptValue::Float(value) => *value as f32,
            ScriptValue::Int(value) => *value as f32,
            _ => panic!("expected numeric progress"),
        };
        let decision = self.script.tick_bot(b)?;
        self.observations
            .lock()
            .expect("bot observation lock")
            .push(BotObservation {
                slot,
                visible_enemies,
                can_ready,
                objective_count,
                objective_kinds,
                origin,
                objective_origin,
                bomb_phase: hud_string("bomb"),
                attacker: hud_bool("attacker"),
                carrying: hud_bool("carrying"),
                plant_site: hud_string("plant_site"),
                progress,
                decision: decision.clone(),
            });
        Ok(decision)
    }

    fn state_hash(&self) -> u64 {
        self.script.state_hash()
    }
}

struct SightGateWorld {
    closed: Arc<AtomicBool>,
    blocked_world: SyntheticWorld,
    open_world: SyntheticWorld,
}

impl PmoveWorld for SightGateWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, contents_mask: u32) -> PmTrace {
        let world = if self.closed.load(Ordering::Relaxed) {
            &self.blocked_world
        } else {
            &self.open_world
        };
        world.trace(start, mins, maxs, end, contents_mask)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        let world = if self.closed.load(Ordering::Relaxed) {
            &self.blocked_world
        } else {
            &self.open_world
        };
        world.point_contents(point)
    }
}

fn sight_gated_match(
    observations_world: Arc<AtomicBool>,
    entities: &[qf_content::bsp::entities::Entity],
    models: &[qf_content::bsp::Model],
) -> ServerMatch {
    let gametype = RhaiGametypeHost::compile(BOMB_SCRIPT).expect("stock bomb script compiles");
    let collision_world: Arc<dyn GameWorld> = Arc::new(SightGateWorld {
        closed: observations_world,
        blocked_world: SyntheticWorld::with_wall(
            Vec3::new(-128.0, 400.0, 0.0),
            Vec3::new(128.0, 600.0, 180.0),
        ),
        open_world: SyntheticWorld::default(),
    });
    let brush_models: Arc<dyn GameModels> = Arc::new(SyntheticModels::from_models(models));
    ServerMatch::with_world(
        ServerConfig {
            seed: 44,
            max_clients: 8,
            flags: ServerFlags {
                pure: false,
                cheats: false,
                instagib: false,
            },
        },
        collision_world,
        brush_models,
        entities,
        models,
        Box::new(gametype),
    )
    .expect("synthetic map and stock Bomb gametype initialize")
}

#[test]
fn stock_practice_bot_waits_for_human_then_navigates_and_engages() {
    let _ = tracing_subscriber::fmt().with_test_writer().try_init();
    let map = bomb_map(
        &[Vec3::new(0.0, 0.0, 24.0)],
        &[Vec3::new(0.0, 1_000.0, 24.0)],
        Vec3::new(300.0, 1_750.0, 24.0),
        false,
    );
    let models = world_models(false);
    let sight_closed = Arc::new(AtomicBool::new(true));
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(sight_gated_match(sight_closed.clone(), &map, &models));
    let bot = RhaiBotHost::compile(PRACTICE_BOT_SCRIPT).expect("stock practice bot compiles");
    h.add_bot(
        0,
        "practice",
        Box::new(RecordingPracticeBot {
            script: bot,
            observations: observations.clone(),
        }),
    );
    h.add_human(1, "spectator", Team::Spectator);
    h.ticks(8);

    assert_eq!(h.bomb_hud(0).match_state, "warmup");
    assert_eq!(h.roster(1).team, Team::Spectator);
    assert!(
        !h.roster(0).ready,
        "bots cannot ready without an active human"
    );

    assert!(h.command(1, "join", "beta"));
    h.tick();
    assert_eq!(h.roster(1).team, Team::Beta);
    let latest = observations
        .lock()
        .unwrap()
        .last()
        .cloned()
        .expect("bot tick");
    h.run_until(4, |h| h.roster(0).ready);
    assert!(
        latest.can_ready && latest.objective_count > 0,
        "bot should see the warmup ready gate and objective"
    );
    assert!(!h.roster(1).ready);

    assert!(h.command(1, "ready", ""));
    h.tick();
    assert_eq!(h.bomb_hud(0).match_state, "countdown");
    assert!(h.roster(0).ready);
    assert!(h.roster(1).ready);

    h.run_until(3_000, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });
    let round_sample_start = observations.lock().expect("observations lock").len();
    h.ticks(2);
    let round_samples = observations.lock().expect("observations lock");
    let navigation = round_samples[round_sample_start..]
        .iter()
        .find(|sample| sample.visible_enemies == 0 && sample.decision.walk.forward > 0.0)
        .expect("bot should walk toward the unobstructed objective before sighting the enemy");
    let dx = navigation.objective_origin[0] - navigation.origin[0];
    let dy = navigation.objective_origin[1] - navigation.origin[1];
    let expected_yaw = dy.atan2(dx).to_degrees();
    let yaw_error =
        (navigation.decision.walk.view_angles.yaw - expected_yaw + 180.0).rem_euclid(360.0) - 180.0;
    assert!(
        yaw_error.abs() < 1.0,
        "objective direction yaw mismatch: expected {expected_yaw}, got {}",
        navigation.decision.walk.view_angles.yaw
    );
    drop(round_samples);

    sight_closed.store(false, Ordering::Relaxed);
    h.run_until(16, |_| {
        observations
            .lock()
            .expect("observations lock")
            .last()
            .is_some_and(|sample| sample.visible_enemies > 0 && sample.decision.weapon.fire)
    });
    assert!(
        observations
            .lock()
            .expect("observations lock")
            .last()
            .is_some_and(|sample| sample.visible_enemies > 0 && sample.decision.weapon.fire),
        "stock practice bot should fire at a visible enemy"
    );
}

fn point(x: f32, y: f32, z: f32) -> Vec3 {
    Vec3::new(x, y, z)
}

fn local_point(forward: f32, left: f32, yaw: f32) -> (f32, f32) {
    let yaw = yaw.to_radians();
    (
        forward * yaw.cos() - left * yaw.sin(),
        forward * yaw.sin() + left * yaw.cos(),
    )
}

fn local_box(forward: (f32, f32), left: (f32, f32), yaw: f32, z: (f32, f32)) -> common::Box3 {
    let corners = [
        local_point(forward.0, left.0, yaw),
        local_point(forward.0, left.1, yaw),
        local_point(forward.1, left.0, yaw),
        local_point(forward.1, left.1, yaw),
    ];
    let mins = Vec3::new(
        corners
            .iter()
            .map(|corner| corner.0)
            .fold(f32::INFINITY, f32::min),
        corners
            .iter()
            .map(|corner| corner.1)
            .fold(f32::INFINITY, f32::min),
        z.0,
    );
    let maxs = Vec3::new(
        corners
            .iter()
            .map(|corner| corner.0)
            .fold(f32::NEG_INFINITY, f32::max),
        corners
            .iter()
            .map(|corner| corner.1)
            .fold(f32::NEG_INFINITY, f32::max),
        z.1,
    );
    common::Box3 { mins, maxs }
}

fn bot_observations(observations: &Arc<Mutex<Vec<BotObservation>>>) -> Vec<BotObservation> {
    observations.lock().expect("observations lock").clone()
}

#[test]
fn stock_practice_bot_strafes_around_asymmetric_obstacles_for_all_cardinal_headings() {
    for yaw in [0.0, 90.0, 180.0, -90.0] {
        for open_left in [true, false] {
            let (goal_x, goal_y) = local_point(900.0, 0.0, yaw);
            let (far_x, far_y) = local_point(-3_000.0, 0.0, yaw);
            let blocked_side = if open_left {
                (-140.0, -60.0)
            } else {
                (60.0, 140.0)
            };
            let forward_blocked_side = if open_left {
                (-120.0, 0.0)
            } else {
                (0.0, 120.0)
            };
            let world = SyntheticWorld {
                walls: vec![
                    local_box((-120.0, -80.0), (-500.0, 500.0), yaw, (0.0, 180.0)),
                    local_box((80.0, 160.0), forward_blocked_side, yaw, (0.0, 180.0)),
                    local_box((-20.0, 20.0), blocked_side, yaw, (0.0, 180.0)),
                ],
            };
            let map = bomb_map(
                &[point(far_x, far_y, 24.0)],
                &[point(0.0, 0.0, 24.0)],
                point(goal_x, goal_y, 24.0),
                false,
            );
            let models = world_models(false);
            let observations = Arc::new(Mutex::new(Vec::new()));
            let mut h = Harness::new(test_match(
                BOMB_SCRIPT,
                &map,
                &models,
                world,
                40 + yaw as u64 + u64::from(open_left),
            ));
            h.add_bot(
                0,
                "practice-navigator",
                Box::new(RecordingPracticeBot {
                    script: RhaiBotHost::compile(PRACTICE_BOT_SCRIPT)
                        .expect("stock practice bot compiles"),
                    observations: observations.clone(),
                }),
            );
            h.add_human(1, "distant-attacker", Team::Alpha);
            h.tick();
            if h.roster(0).team != Team::Beta {
                assert!(h.command(0, "join", "beta"));
                h.tick();
            }
            assert_eq!(h.roster(0).team, Team::Beta);
            h.start_match();
            h.run_until(2_000, |h| {
                let hud = h.bomb_hud(0);
                hud.match_state == "playing" && hud.round_state == "round"
            });

            h.tick();
            let samples = bot_observations(&observations);
            let expected_right = if open_left { -1.0 } else { 1.0 };
            let lateral = if open_left {
                (-yaw.to_radians().sin(), yaw.to_radians().cos())
            } else {
                (yaw.to_radians().sin(), -yaw.to_radians().cos())
            };
            let steering_step = samples.windows(2).find(|pair| {
                let before = &pair[0];
                let after = &pair[1];
                if before.slot != 0
                    || after.slot != 0
                    || (before.decision.walk.forward - 0.35).abs() > 0.01
                    || before.decision.walk.right != expected_right
                {
                    return false;
                }
                let dx = after.origin[0] - before.origin[0];
                let dy = after.origin[1] - before.origin[1];
                dx * lateral.0 + dy * lateral.1 > 0.01
            });
            assert!(
                steering_step.is_some(),
                "heading {yaw}, open_left={open_left}: no authoritative tick steered toward the traced open side"
            );

            h.run_until(700, |h| {
                let origin = h.roster(0).pose.expect("bot pose").origin;
                let dx = goal_x - origin[0];
                let dy = goal_y - origin[1];
                (dx * dx + dy * dy).sqrt() < 96.0
            });
        }
    }
}

#[test]
fn stock_practice_bot_pickup_plant_and_arm_are_sustained_after_admin_start() {
    let mut map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(3_500.0, 1_000.0, 24.0)],
        point(3_000.0, 0.0, 24.0),
        false,
    );
    map.push(qf_content::bsp::entities::Entity {
        properties: vec![
            ("classname".to_owned(), "team_ctf_betaspawn".to_owned()),
            ("origin".to_owned(), "0 80 24".to_owned()),
        ],
    });
    let models = world_models(false);
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        SyntheticWorld::default(),
        0xB07,
    ));
    for slot in 0..2 {
        h.add_bot(
            slot,
            "practice-attacker",
            Box::new(RecordingPracticeBot {
                script: RhaiBotHost::compile(PRACTICE_BOT_SCRIPT)
                    .expect("stock practice bot compiles"),
                observations: observations.clone(),
            }),
        );
    }
    h.add_human(2, "spectator", Team::Spectator);
    h.tick();
    for slot in 0..2 {
        if h.roster(slot).team != Team::Alpha {
            assert!(h.command(slot, "join", "alpha"));
        }
    }
    h.tick();
    assert_eq!(h.roster(0).team, Team::Alpha);
    assert_eq!(h.roster(1).team, Team::Alpha);
    assert_eq!(h.bomb_hud(0).match_state, "warmup");
    h.start_match();
    h.run_until(2_000, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });

    let initial_carrier = [0, 1]
        .into_iter()
        .find(|&slot| h.roster(slot).is_carrier)
        .unwrap_or_else(|| {
            panic!(
                "expected bot carrier; rosters={:?}, hud={:?}",
                [h.roster(0), h.roster(1)],
                h.bomb_hud(0)
            )
        });
    h.run_until(1_500, |h| {
        let origin = h.roster(initial_carrier).pose.expect("carrier pose").origin;
        let dx = 3_000.0 - origin[0];
        let dy = -origin[1];
        let distance = (dx * dx + dy * dy).sqrt();
        distance <= 410.0 && distance > 400.0
    });
    let carrier_origin = h.roster(initial_carrier).pose.expect("carrier pose").origin;
    let distance = ((3_000.0 - carrier_origin[0]).powi(2) + carrier_origin[1].powi(2)).sqrt();
    assert!(
        distance > 400.0,
        "carrier reached the plant radius before drop: {distance}"
    );
    assert!(h.command(initial_carrier, "drop", ""));
    h.tick();
    let replacement_carrier = [0, 1].into_iter().find(|&slot| slot != initial_carrier);
    for _ in 0..800 {
        if replacement_carrier.is_some_and(|slot| h.roster(slot).is_carrier) {
            break;
        }
        h.tick();
    }
    assert!(
        replacement_carrier.is_some_and(|slot| h.roster(slot).is_carrier),
        "attacker teammate failed to collect dropped bomb: hud={:?}, bots={:?}, last observations={:?}",
        h.bomb_hud(0),
        [h.roster(0), h.roster(1)],
        bot_observations(&observations)
            .into_iter()
            .rev()
            .take(4)
            .collect::<Vec<_>>()
    );
    let replacement_carrier = replacement_carrier.expect("attacker teammate exists");
    assert!(h.command(initial_carrier, "suicide", ""));
    h.tick();

    for _ in 0..2_000 {
        if h.bomb_hud(0).bomb == "armed" {
            break;
        }
        h.tick();
    }
    assert_eq!(
        h.bomb_hud(0).bomb,
        "armed",
        "carrier failed to plant and arm: hud={:?}, bots={:?}, last observations={:?}",
        h.bomb_hud(0),
        [h.roster(0), h.roster(1)],
        bot_observations(&observations)
            .into_iter()
            .rev()
            .take(4)
            .collect::<Vec<_>>()
    );
    let samples = bot_observations(&observations);
    assert!(
        samples.iter().any(|sample| {
            sample.slot == i64::from(replacement_carrier)
                && sample.objective_kinds.iter().any(|kind| kind == "bomb")
                && matches!(
                    sample.bomb_phase.as_str(),
                    "dropped" | "planting" | "planted"
                )
        }),
        "attacker should inspect the public dropped/planted bomb objective"
    );

    assert!(
        samples.iter().any(|sample| {
            sample.slot == i64::from(replacement_carrier)
                && matches!(sample.bomb_phase.as_str(), "planting" | "planted")
                && sample.progress > 0.0
        }),
        "attacker should remain at the planted bomb while arming progresses"
    );
}

#[test]
fn stock_practice_bot_holds_at_a_reported_plant_site() {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(0.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        SyntheticWorld::default(),
        0xB01,
    ));
    for slot in 0..2 {
        h.add_bot(
            slot,
            "practice-carrier",
            Box::new(RecordingPracticeBot {
                script: RhaiBotHost::compile(PRACTICE_BOT_SCRIPT)
                    .expect("stock practice bot compiles"),
                observations: observations.clone(),
            }),
        );
    }
    h.add_human(2, "spectator", Team::Spectator);
    h.ticks(2);
    for slot in 0..2 {
        if h.roster(slot).team != Team::Alpha {
            assert!(h.command(slot, "join", "alpha"));
        }
    }
    h.tick();
    h.start_match();
    h.run_until(2_000, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });
    h.ticks(2);

    let samples = bot_observations(&observations);
    assert!(
        samples.iter().any(|sample| {
            sample.carrying
                && !sample.plant_site.is_empty()
                && sample.decision.walk.forward == 0.0
                && sample.decision.walk.right == 0.0
        }),
        "carrier should stop horizontally when Bomb HUD identifies a plant site"
    );
    h.run_until(700, |h| h.bomb_hud(0).bomb == "armed");
    assert_eq!(h.bomb_hud(0).bomb, "armed");
}
#[test]
fn stock_practice_bot_defender_reaches_armed_bomb_and_defuses() {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(4_000.0, 0.0, 24.0)],
        point(0.0, 0.0, 24.0),
        false,
    );
    let models = world_models(false);
    let observations = Arc::new(Mutex::new(Vec::new()));
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        SyntheticWorld::default(),
        0xDEF,
    ));
    h.add_bot(
        0,
        "practice-defender",
        Box::new(RecordingPracticeBot {
            script: RhaiBotHost::compile(PRACTICE_BOT_SCRIPT).expect("stock practice bot compiles"),
            observations: observations.clone(),
        }),
    );
    h.add_human(1, "attacker-carrier", Team::Alpha);
    h.tick();
    if h.roster(0).team != Team::Beta {
        assert!(h.command(0, "join", "beta"));
        h.tick();
    }
    assert_eq!(h.roster(0).team, Team::Beta);
    h.start_match();
    h.run_until(2_000, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });
    h.run_until(700, |h| h.bomb_hud(0).bomb == "armed");

    assert!(h.command(1, "suicide", ""));
    h.tick();
    h.run_until(2_500, |h| h.bomb_hud(0).bomb == "defused");
    let samples = bot_observations(&observations);
    assert!(
        samples.iter().any(|sample| {
            sample.slot == 0
                && !sample.attacker
                && sample.bomb_phase == "armed"
                && sample.objective_kinds.iter().any(|kind| kind == "bomb")
                && sample.progress > 0.0
                && sample.decision.walk.forward == 0.0
                && sample.decision.walk.right == 0.0
        }),
        "defender should hold within the bomb radius while defusing"
    );
    assert!(
        h.events.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::Announcement { text } if text == "bomb_defused"
        )),
        "authoritative Bomb script should announce defuse"
    );
}

#[test]
fn stock_practice_bot_admin_start_works_without_an_active_human() {
    let map = bomb_map(
        &[point(0.0, 0.0, 24.0)],
        &[point(1_000.0, 0.0, 24.0)],
        point(0.0, 500.0, 24.0),
        false,
    );
    let models = world_models(false);
    let mut h = Harness::new(test_match(
        BOMB_SCRIPT,
        &map,
        &models,
        SyntheticWorld::default(),
        0xA6,
    ));
    for slot in 0..2 {
        h.add_bot(
            slot,
            "practice-bot",
            Box::new(RecordingPracticeBot {
                script: RhaiBotHost::compile(PRACTICE_BOT_SCRIPT)
                    .expect("stock practice bot compiles"),
                observations: Arc::new(Mutex::new(Vec::new())),
            }),
        );
    }
    h.add_human(2, "spectator", Team::Spectator);
    h.ticks(4);
    if h.roster(1).team != Team::Beta {
        assert!(h.command(1, "join", "beta"));
        h.tick();
    }
    assert_eq!(h.bomb_hud(0).match_state, "warmup");
    assert_eq!(h.roster(2).team, Team::Spectator);
    assert!(!h.roster(0).ready);
    assert!(!h.roster(1).ready);

    h.start_match();
    h.run_until(2_000, |h| {
        let hud = h.bomb_hud(0);
        hud.match_state == "playing" && hud.round_state == "round"
    });
}
