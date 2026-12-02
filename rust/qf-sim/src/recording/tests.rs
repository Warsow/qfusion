use super::*;
use crate::movement::pmove::{PmTrace, PmoveCommand};
use crate::movement::pmove::{PmoveRules, PmoveWorld, pmove_with_touch};
use qf_math::Vec3;

/// Infinite floor at z = 0.
struct Floor;

impl PmoveWorld for Floor {
    fn trace(&self, start: Vec3, mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        let bottom_start = start[2] + mins[2];
        let bottom_end = end[2] + mins[2];
        if bottom_start >= 0.0 && bottom_end < 0.0 {
            let fraction = bottom_start / (bottom_start - bottom_end);
            let mut trace = PmTrace::miss(end);
            trace.fraction = fraction;
            trace.end_position = start.lerp(end, fraction);
            trace.plane_normal = Vec3::Z;
            trace.contents = 1;
            trace.entity = 0;
            trace
        } else {
            PmTrace::miss(end)
        }
    }

    fn point_contents(&self, _point: Vec3) -> u32 {
        0
    }
}

fn sample() -> Recording {
    let mut state = PmoveState::new(Vec3::new(10.0, -20.5, 60.25));
    state.stats.features = 0xffff;
    let mut recording = Recording {
        map: MapIdentity::of_bsp("floor", "maps/floor.bsp", b"bsp bytes"),
        tick_rate_hz: 125,
        touch_hook: true,
        generator: "test".into(),
        initial: InitialState { state },
        ticks: Vec::new(),
    };
    let mut live = state;
    for index in 0..120 {
        let command = PmoveCommand {
            msec: 8,
            buttons: 0,
            forward_move: if index > 40 { 127 } else { 0 },
            side_move: 0,
            up_move: if index == 60 { 127 } else { 0 },
            angles: [0, (index * 37) as i16, 0],
        };
        let result = pmove_with_touch(
            &Floor,
            &PmoveRules::default(),
            &mut live,
            &command,
            &mut NoTouch,
        );
        recording.ticks.push(TickRecord {
            command,
            result: TickResult::from_state(&live, &result, false),
        });
    }
    recording
}

#[test]
fn text_round_trips_exactly() {
    let recording = sample();
    let text = recording.to_text();
    let parsed = Recording::from_text(&text).unwrap();
    assert_eq!(parsed.map.sha256, [0; 32]);
    let mut legacy_expected = recording;
    legacy_expected.map.sha256 = [0; 32];
    assert_eq!(parsed, legacy_expected);
    assert_eq!(parsed.to_text().as_bytes(), text.as_bytes());
}

#[test]
fn replay_is_deterministic_and_matches_recorded_results() {
    let recording = sample();
    let first = replay(&Floor, &PmoveRules::default(), &recording);
    let second = replay(&Floor, &PmoveRules::default(), &recording);
    assert_eq!(first, second);
    let recorded: Vec<_> = recording.ticks.iter().map(|t| t.result.clone()).collect();
    assert_eq!(first, recorded);
    assert!(
        first.iter().any(|t| t.events.iter().any(|e| e.0 == 13)),
        "jump event recorded"
    );
}

#[test]
fn trigger_ticks_apply_the_recorded_state() {
    let mut recording = sample();
    recording.ticks[10].result.trigger = true;
    recording.ticks[10].result.velocity = Vec3::new(0.0, 0.0, 900.0);
    recording.ticks[10].result.flags |= crate::movement::pmove::PMF_JUMPPAD_TIME;
    let replayed = replay(&Floor, &PmoveRules::default(), &recording);
    assert_eq!(replayed[10].velocity, Vec3::new(0.0, 0.0, 900.0));
    assert!(replayed[11].origin[2] > replayed[10].origin[2]);
}

#[test]
fn rejects_bad_files() {
    assert!(Recording::from_text("").is_err());
    assert!(Recording::from_text("other 1\n").is_err());
    let future = sample().to_text().replacen(" 1\n", " 2\n", 1);
    let error = Recording::from_text(&future).unwrap_err();
    assert!(
        error.message.contains("unsupported format version"),
        "{error}"
    );
    let truncated = sample().to_text().replacen("ticks 120", "ticks 121", 1);
    assert!(Recording::from_text(&truncated).is_err());
}

#[test]
fn map_identity_detects_a_different_bsp() {
    let identity = MapIdentity::of_bsp("m", "maps/m.bsp", b"abc");
    assert_eq!(identity.sha256, qf_content::sha256::sha256_bytes(b"abc"));
    assert_eq!(
        qf_content::sha256::format_hex(&identity.sha256),
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
    assert!(identity.matches(b"abc"));
    assert!(!identity.matches(b"abd"));
}
