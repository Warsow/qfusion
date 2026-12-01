#![allow(dead_code)]

use std::sync::Arc;
use std::time::{Duration, Instant};

use qf_content::bsp::entities::Entity;
use qf_content::bsp::{Bsp, read_pk3_entry};
use qf_game::{BOMB_SCRIPT, FREEPLAY_SCRIPT, GameEvent, GameHost};
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::Team;
use qf_sim::combat::firing::PlayerInput;
use qf_sim::combat::weapons::WeaponId;
use qf_sim::entities::{Gametype, MapEntities, MoverWorld};
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::pmove::{
    CONTENTS_SOLID, PLAYER_STAND_MAXS, PLAYER_STAND_MINS, PmTrace, PmoveWorld,
};
use qf_sim::movement::walk::WalkCommand;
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
            .map(|(key, value)| (key.to_string(), value.to_string()))
            .collect(),
    }
}

fn synthetic_map() -> Vec<Entity> {
    vec![
        entity(&[("classname", "team_CTF_betaspawn"), ("origin", "0 0 24")]),
        entity(&[
            ("classname", "team_CTF_alphaspawn"),
            ("origin", "1000 0 24"),
        ]),
        entity(&[
            ("classname", "misc_capture_area_indicator"),
            ("origin", "200 0 100"),
            ("target", "boom"),
        ]),
        entity(&[
            ("classname", "target_explosion"),
            ("targetname", "boom"),
            ("origin", "200 0 50"),
            ("radius", "300"),
            ("dmg", "150"),
            ("delay", "0.2"),
        ]),
    ]
}

fn synthetic_started(seed: u64) -> GameHost {
    let mut host = GameHost::new(
        BOMB_SCRIPT,
        Arc::new(Floor),
        &synthetic_map(),
        &[],
        None,
        seed,
    )
    .unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Beta).unwrap();
    host.start_match().unwrap();
    host
}

fn wbomb1_bsp() -> Option<Arc<Bsp>> {
    let default_base = r"C:\Program Files (x86)\Warsow 2.1\basewsw";
    let base = std::env::var("WARSOW_BASEWSW").unwrap_or_else(|_| default_base.to_string());
    let pk3 = std::path::Path::new(&base).join("map_wbomb1.pk3");
    read_pk3_entry(&pk3, "maps/wbomb1.bsp")
        .ok()
        .map(|data| Arc::new(Bsp::parse(&data).unwrap()))
}

fn plant_position(bsp: &Bsp) -> Vec3 {
    let trigger = bsp
        .parsed_entities
        .iter()
        .find(|entry| entry.get("classname") == Some("trigger_capture_area"))
        .unwrap();
    let model = &bsp.models[trigger.get("model").unwrap()[1..].parse::<usize>().unwrap()];
    let entities = MapEntities::spawn(&bsp.parsed_entities, bsp);
    let bsp_world = BspWorld::new(bsp);
    let world = MoverWorld::new(&bsp_world, bsp, entities.mover_poses());
    let y = (model.mins[1] + model.maxs[1]) / 2.0;
    for fraction in [0.5, 0.15, 0.85] {
        let x = model.mins[0] + (model.maxs[0] - model.mins[0]) * fraction;
        let start = Vec3::new(x, y, model.maxs[2]);
        let trace = world.trace(
            start,
            PLAYER_STAND_MINS,
            PLAYER_STAND_MAXS,
            Vec3::new(x, y, model.mins[2] - 64.0),
            CONTENTS_SOLID,
        );
        if !trace.start_solid && trace.fraction < 1.0 {
            return trace.end_position;
        }
    }
    panic!("no standable position in capture trigger")
}

fn hud_text(host: &mut GameHost, id: usize, key: &str) -> String {
    match host.hud(id).unwrap().get(key) {
        Some(Value::Str(value)) => value.clone(),
        other => panic!("HUD {key} is {other:?}"),
    }
}

fn push_bytes(bytes: &mut Vec<u8>, data: &[u8]) {
    bytes.extend_from_slice(&(data.len() as u64).to_le_bytes());
    bytes.extend_from_slice(data);
}

fn fnv1a(mut hash: u64, bytes: &[u8]) -> u64 {
    for byte in bytes {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x100000001b3);
    }
    hash
}

fn value_bytes(value: &Value) -> (u8, Vec<u8>) {
    match value {
        Value::Int(value) => (1, value.to_le_bytes().to_vec()),
        Value::Float(value) => (2, value.to_le_bytes().to_vec()),
        Value::Bool(value) => (3, vec![u8::from(*value)]),
        Value::Str(value) => {
            let mut bytes = Vec::new();
            push_bytes(&mut bytes, value.as_bytes());
            (4, bytes)
        }
        Value::Vec3(value) => {
            let mut bytes = Vec::new();
            for component in value.to_array() {
                bytes.extend_from_slice(&component.to_le_bytes());
            }
            (5, bytes)
        }
    }
}

fn fingerprint_events(events: &[(u64, Vec<GameEvent>)]) -> (usize, u64) {
    let mut count = 0usize;
    for (_, tick_events) in events {
        count += tick_events.len();
    }
    let mut canonical = Vec::new();
    canonical.extend_from_slice(&(count as u64).to_le_bytes());
    for (tick, tick_events) in events {
        for event in tick_events {
            canonical.extend_from_slice(&tick.to_le_bytes());
            push_bytes(&mut canonical, event.kind.as_bytes());
            canonical.extend_from_slice(&(event.fields.len() as u64).to_le_bytes());
            for (key, value) in &event.fields {
                push_bytes(&mut canonical, key.as_bytes());
                let (kind_tag, value_bytes) = value_bytes(value);
                canonical.push(kind_tag);
                canonical.extend_from_slice(&value_bytes);
            }
        }
    }
    (count, fnv1a(0xcbf29ce484222325, &canonical))
}

fn synthetic_fingerprint() -> (usize, u64) {
    let mut host = synthetic_started(7);
    let mut by_tick = Vec::new();
    let mut dropped_origin: Option<Vec3> = None;
    for tick in 0u64..6_000 {
        let alpha_origin = if tick < 2_600 {
            Vec3::new(0.0, 0.0, 24.0)
        } else if let Some(origin) = dropped_origin {
            origin
        } else {
            Vec3::new(300.0, 0.0, 24.0)
        };
        host.set_player_motion(0, alpha_origin, Vec3::ZERO, 0.0, 0.0);
        host.set_player_motion(1, Vec3::new(1000.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
        if tick == 2_700 {
            let _ = host.command(0, "drop", "");
        }
        host.tick().unwrap();
        let events = host.take_events();
        if dropped_origin.is_none() {
            dropped_origin = events
                .iter()
                .find(|event| event.kind == "bomb_dropped")
                .and_then(|event| event.vec3("origin"))
                .map(|origin| Vec3::new(origin[0] + 183.0, origin[1], 24.0));
        }
        by_tick.push((tick, events));
    }
    fingerprint_events(&by_tick)
}

fn wbomb1_fingerprint() -> Option<(usize, u64)> {
    let bsp = wbomb1_bsp()?;
    let mut host = GameHost::from_bsp(BOMB_SCRIPT, bsp.clone(), 7).unwrap();
    host.add_player(Team::Alpha).unwrap();
    host.add_player(Team::Beta).unwrap();
    host.start_match().unwrap();

    let position = plant_position(&bsp);
    let mut events_by_tick = Vec::new();
    let mut round_started = false;
    for tick in 0u64..60_000 {
        if hud_text(&mut host, 0, "round_state") == "round" {
            round_started = true;
        }
        if round_started {
            host.set_player_motion(0, position, Vec3::ZERO, 0.0, 0.0);
        } else {
            host.set_player_motion(0, host.player(0).origin, Vec3::ZERO, 0.0, 0.0);
        }
        host.set_player_motion(1, host.player(1).origin, Vec3::ZERO, 0.0, 0.0);
        host.tick().unwrap();
        let events = host.take_events();
        events_by_tick.push((tick, events));
        if hud_text(&mut host, 0, "bomb") == "exploded" {
            break;
        }
    }
    Some(fingerprint_events(&events_by_tick))
}

fn percentile(sorted: &[u64], numerator: usize, denominator: usize) -> u64 {
    if sorted.is_empty() {
        return 0;
    }
    let rank = (sorted.len() * numerator)
        .div_ceil(denominator)
        .min(sorted.len());
    sorted[rank - 1]
}

fn median(sorted: &[u64]) -> u64 {
    if sorted.is_empty() {
        return 0;
    }
    let middle = sorted.len() / 2;
    if sorted.len().is_multiple_of(2) {
        (sorted[middle - 1] + sorted[middle]) / 2
    } else {
        sorted[middle]
    }
}

fn mean(values: &[u64]) -> f64 {
    if values.is_empty() {
        0.0
    } else {
        values.iter().map(|value| *value as f64).sum::<f64>() / values.len() as f64
    }
}

fn duration_stats(values: &[Duration]) -> (f64, u64, u64, u64, u64) {
    let mut micros: Vec<u64> = values
        .iter()
        .map(|value| value.as_micros() as u64)
        .collect();
    micros.sort_unstable();
    (
        mean(&micros),
        median(&micros),
        percentile(&micros, 95, 100),
        percentile(&micros, 99, 100),
        micros.last().copied().unwrap_or(0),
    )
}

fn timestamp_stats(values: &[u64]) -> (f64, u64, u64) {
    let mut sorted = values.to_vec();
    sorted.sort_unstable();
    (mean(&sorted), median(&sorted), percentile(&sorted, 99, 100))
}

fn synthetic_iteration(seed: u64) -> (Duration, Vec<Duration>, GameHost) {
    let mut host = synthetic_started(seed);
    let mut durations = Vec::with_capacity(6_000);
    let total_start = Instant::now();
    for tick in 0u64..6_000 {
        let origin = if tick < 2_600 {
            Vec3::new(0.0, 0.0, 24.0)
        } else {
            Vec3::new(300.0, 0.0, 24.0)
        };
        host.set_player_motion(0, origin, Vec3::ZERO, 0.0, 0.0);
        host.set_player_motion(1, Vec3::new(1000.0, 0.0, 24.0), Vec3::ZERO, 0.0, 0.0);
        if tick == 2_700 {
            let _ = host.command(0, "drop", "");
        }
        let start = Instant::now();
        host.tick().unwrap();
        let _ = host.hud(0);
        durations.push(start.elapsed());
    }
    (total_start.elapsed(), durations, host)
}

fn wbomb1_freeplay_iteration(bsp: &Arc<Bsp>, seed: u64) -> (Duration, Vec<Duration>, GameHost) {
    let mut host =
        GameHost::from_bsp_for_gametype(FREEPLAY_SCRIPT, bsp.clone(), &Gametype::freeplay(), seed)
            .unwrap();
    for team in [Team::Alpha, Team::Beta, Team::Alpha, Team::Beta] {
        host.add_player(team).unwrap();
    }
    host.start_match().unwrap();

    let weapons = [
        WeaponId::RocketLauncher,
        WeaponId::GrenadeLauncher,
        WeaponId::Lasergun,
        WeaponId::Electrobolt,
    ];
    let mut durations = Vec::with_capacity(2_000);
    let total_start = Instant::now();
    for tick in 0u64..2_000 {
        for (id, weapon) in weapons.iter().enumerate() {
            let angle = tick as f32 * (0.017 + id as f32 * 0.003);
            let radius = 220.0 + id as f32 * 35.0;
            let origin = Vec3::new(angle.cos() * radius, angle.sin() * radius, 64.0);
            host.set_player_motion(
                id,
                origin,
                Vec3::new(angle.cos() * 150.0, angle.sin() * 150.0, 0.0),
                angle.to_degrees(),
                4.0,
            );
            host.push_input(
                id,
                WalkCommand {
                    forward: if (tick + id as u64).is_multiple_of(2) {
                        0.7
                    } else {
                        -0.4
                    },
                    right: if id % 2 == 0 { 0.35 } else { -0.35 },
                    up: if tick % 37 == 0 { 1.0 } else { 0.0 },
                    view_angles: ViewAngles {
                        pitch: 4.0,
                        yaw: angle.to_degrees(),
                        roll: 0.0,
                    },
                    ..WalkCommand::default()
                },
            );
            host.push_weapon_input(
                id,
                PlayerInput {
                    fire: true,
                    select: Some(*weapon),
                    ..PlayerInput::default()
                },
            );
        }
        let start = Instant::now();
        host.tick().unwrap();
        let _ = host.hud(0);
        let _ = host.view();
        durations.push(start.elapsed());
    }
    (total_start.elapsed(), durations, host)
}

fn hash_stats_json(times: &[u64]) -> String {
    let (mean_us, median_us, p99_us) = timestamp_stats(times);
    format!("{{\"mean_us\":{mean_us:.3},\"median_us\":{median_us},\"p99_us\":{p99_us}}}")
}

#[test]
#[ignore]
fn event_fingerprints() {
    let synthetic = synthetic_fingerprint();
    let wbomb1 = wbomb1_fingerprint();
    let wbomb1_json = match wbomb1 {
        Some((count, hash)) => format!(
            "{{\"available\":true,\"event_count\":{count},\"fnv1a_u64_hex\":\"{:016x}\"}}",
            hash
        ),
        None => "{\"available\":false,\"event_count\":0,\"fnv1a_u64_hex\":\"0000000000000000\"}"
            .to_string(),
    };
    println!(
        "QF_EVENT_JSON:{{\"synthetic_bomb\":{{\"event_count\":{},\"fnv1a_u64_hex\":\"{:016x}\"}},\"wbomb1_bomb\":{}}}",
        synthetic.0, synthetic.1, wbomb1_json
    );
}

fn median_duration_index(runs: &[(Duration, Vec<Duration>, GameHost)]) -> usize {
    let mut sorted: Vec<u64> = runs
        .iter()
        .map(|(total, _, _)| total.as_micros() as u64)
        .collect();
    sorted.sort_unstable();
    let target = median(&sorted);
    runs.iter()
        .position(|(total, _, _)| total.as_micros() as u64 == target)
        .unwrap_or(0)
}

#[test]
#[ignore]
fn perf_benchmark() {
    let _ = synthetic_iteration(7);

    let mut synthetic_runs = Vec::new();
    for iteration in 0u32..5 {
        synthetic_runs.push(synthetic_iteration(7 + iteration as u64));
    }
    let synthetic_index = median_duration_index(&synthetic_runs);
    let synthetic_stats = duration_stats(&synthetic_runs[synthetic_index].1);
    let mut synthetic_hash_times = Vec::with_capacity(200);
    for _ in 0..200 {
        let start = Instant::now();
        std::hint::black_box(synthetic_runs[synthetic_index].2.state_hash());
        synthetic_hash_times.push(start.elapsed().as_micros() as u64);
    }

    let wbomb1_json = if let Some(bsp) = wbomb1_bsp() {
        let _ = wbomb1_freeplay_iteration(&bsp, 11);
        let mut runs = Vec::new();
        for iteration in 0u32..5 {
            runs.push(wbomb1_freeplay_iteration(&bsp, 11 + iteration as u64));
        }
        let index = median_duration_index(&runs);
        let stats = duration_stats(&runs[index].1);
        let mut hash_times = Vec::with_capacity(100);
        for _ in 0..100 {
            let start = Instant::now();
            std::hint::black_box(runs[index].2.state_hash());
            hash_times.push(start.elapsed().as_micros() as u64);
        }
        format!(
            "{{\"available\":true,\"ticks\":2000,\"tick_host_tick_hud_view_us\":{{\"mean_us\":{:.3},\"median_us\":{},\"p95_us\":{},\"p99_us\":{},\"max_us\":{}}},\"state_hash_100_us\":{}}}",
            stats.0,
            stats.1,
            stats.2,
            stats.3,
            stats.4,
            hash_stats_json(&hash_times)
        )
    } else {
        "{\"available\":false,\"ticks\":2000,\"tick_host_tick_hud_view_us\":null,\"state_hash_100_us\":null}".to_string()
    };

    println!(
        "QF_PERF_JSON:{{\"synthetic_bomb_6000\":{{\"warmup_runs\":1,\"timed_iterations\":5,\"ticks\":6000,\"tick_host_tick_hud_us\":{{\"mean_us\":{:.3},\"median_us\":{},\"p95_us\":{},\"p99_us\":{},\"max_us\":{}}},\"state_hash_200_us\":{}}},\"wbomb1_freeplay_2000\":{}}}",
        synthetic_stats.0,
        synthetic_stats.1,
        synthetic_stats.2,
        synthetic_stats.3,
        synthetic_stats.4,
        hash_stats_json(&synthetic_hash_times),
        wbomb1_json,
    );
}
