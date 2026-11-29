use crate::movement::pmove::PmTrace;

use super::*;

fn result(x: f32) -> TickResult {
    TickResult {
        origin: Vec3::new(x, 0.0, 24.0),
        velocity: Vec3::new(x, 0.0, 0.0),
        grounded: true,
        flags: 4,
        pm_time: 0,
        view_height: 22.0,
        maxs_z: 40.0,
        delta_angles: [0; 3],
        water_level: 0,
        ladder: false,
        step: 0.0,
        trigger: false,
        events: Vec::new(),
        touches: Vec::new(),
    }
}

#[test]
fn identical_traces_pass_and_small_errors_stay_in_tolerance() {
    let a: Vec<_> = (0..10).map(|i| result(i as f32)).collect();
    let mut b = a.clone();
    b[4].origin[0] += 0.03;
    let comparison = compare(&a, &b, &Tolerances::default());
    assert!(comparison.passed());
    assert!((comparison.max_position_error() - 0.03).abs() < 1e-4);
}

#[test]
fn reports_first_divergence_and_exact_field_mismatches() {
    let a: Vec<_> = (0..10).map(|i| result(i as f32)).collect();
    let mut b = a.clone();
    b[3].origin[0] += 1.0;
    b[6].events.push((13, 0));
    b[7].grounded = false;
    let comparison = compare(&a, &b, &Tolerances::default());
    assert!(!comparison.passed());
    let first = comparison.first_divergence().unwrap();
    assert_eq!(first.tick, 3);
    assert_eq!(first.fields, vec![Field::Position]);
    assert_eq!(comparison.diffs[6].fields, vec![Field::Events]);
    assert_eq!(comparison.diffs[7].fields, vec![Field::Grounded]);
    assert_eq!(comparison.diverged_ticks(), 3);
}

#[test]
fn length_mismatch_fails() {
    let a: Vec<_> = (0..5).map(|i| result(i as f32)).collect();
    let comparison = compare(&a, &a[..3], &Tolerances::default());
    assert!(!comparison.passed());
    assert_eq!(comparison.length_mismatch, Some((5, 3)));
}

fn call(fraction: f32, normal: Vec3) -> TraceCall {
    TraceCall::Box {
        start: Vec3::new(0.0, 0.0, 30.0),
        mins: Vec3::new(-16.0, -16.0, -24.0),
        maxs: Vec3::new(16.0, 16.0, 40.0),
        end: Vec3::new(0.0, 0.0, 20.0),
        mask: 3,
        result: PmTrace {
            fraction,
            end_position: Vec3::new(0.0, 0.0, 30.0 - 10.0 * fraction),
            plane_normal: normal,
            surface_flags: 0,
            contents: 1,
            entity: 0,
            start_solid: false,
            all_solid: false,
        },
    }
}

fn some_diff() -> TickDiff {
    TickDiff {
        tick: 5,
        position_error: 1.0,
        velocity_error: 0.0,
        fields: vec![Field::Position],
    }
}

#[test]
fn classifies_collision_control_flow_and_integration() {
    let tol = Tolerances::default();
    let up = Vec3::Z;
    let hit = vec![call(0.5, up)];
    assert_eq!(
        classify(&hit, &hit, &some_diff(), &tol),
        Cause::Integration {
            detail: "position".into()
        }
    );
    let other = vec![call(0.9, up)];
    assert!(matches!(
        classify(&hit, &other, &some_diff(), &tol),
        Cause::Collision { call: 0, .. }
    ));
    let extra = vec![call(0.5, up), call(1.0, up)];
    assert!(matches!(
        classify(&hit, &extra, &some_diff(), &tol),
        Cause::ControlFlow { call: 1, .. }
    ));
    assert_eq!(classify(&[], &[], &some_diff(), &tol), Cause::Unknown);
}

#[test]
fn trace_log_round_trips() {
    let log = vec![
        (3, call(0.25, Vec3::Z)),
        (
            3,
            TraceCall::Point {
                point: Vec3::new(1.0, 2.0, 3.5),
                contents: 8,
            },
        ),
    ];
    let parsed = parse_trace_log(&trace_log_to_text(&log)).unwrap();
    assert_eq!(parsed, log);
    assert!(parse_trace_log("X 1").is_err());
}
