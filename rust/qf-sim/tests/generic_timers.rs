use qf_math::Vec3;
use qf_sim::entities::{BrushModels, FiredSimTimer, MapEntities, SimTimerSpec, TimerId};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::movement::walk::WalkPlayer;
use qf_sim::sim::Sim;

struct Models;

impl BrushModels for Models {
    fn model_bounds(&self, _index: usize) -> Option<(Vec3, Vec3)> {
        None
    }

    fn box_touches_model(&self, _index: usize, _origin: Vec3, _mins: Vec3, _maxs: Vec3) -> bool {
        false
    }
}

struct EmptyWorld;

impl PmoveWorld for EmptyWorld {
    fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        PmTrace::miss(end)
    }

    fn point_contents(&self, _point: Vec3) -> u32 {
        0
    }
}

fn timer(delay_ms: i64, repeat_ms: Option<i64>, tag: &str, payload: i64) -> SimTimerSpec {
    SimTimerSpec {
        delay_ms,
        repeat_ms,
        tag: tag.into(),
        payload,
    }
}

fn single_map() -> MapEntities {
    MapEntities::spawn(&[], &Models)
}

#[test]
fn timers_fire_by_id_and_simultaneous_deadline() {
    let mut map = single_map();
    let first = map.schedule_sim_timer(timer(16, None, "first", 1));
    let second = map.schedule_sim_timer(timer(8, None, "second", 2));
    let third = map.schedule_sim_timer(timer(8, None, "third", 3));

    assert_eq!(first, TimerId(0));
    assert_eq!(second, TimerId(1));
    assert_eq!(third, TimerId(2));

    map.think(8);
    assert_eq!(
        map.drain_due_timers(),
        vec![
            FiredSimTimer {
                id: second,
                tag: "second".into(),
                payload: 2,
                due_ms: 8,
            },
            FiredSimTimer {
                id: third,
                tag: "third".into(),
                payload: 3,
                due_ms: 8,
            },
        ]
    );

    map.think(16);
    assert_eq!(
        map.drain_due_timers(),
        vec![FiredSimTimer {
            id: first,
            tag: "first".into(),
            payload: 1,
            due_ms: 16,
        }]
    );
}

#[test]
fn zero_and_negative_delays_normalize_to_current_time() {
    let mut map = single_map();
    let zero = map.schedule_sim_timer(timer(0, None, "zero", 10));
    let negative = map.schedule_sim_timer(timer(-50, None, "negative", 20));

    map.think(8);
    assert_eq!(
        map.drain_due_timers(),
        vec![
            FiredSimTimer {
                id: zero,
                tag: "zero".into(),
                payload: 10,
                due_ms: 0,
            },
            FiredSimTimer {
                id: negative,
                tag: "negative".into(),
                payload: 20,
                due_ms: 0,
            },
        ]
    );
}

#[test]
fn repeating_timer_catches_up_from_scheduled_due_times() {
    let mut map = single_map();
    let id = map.schedule_sim_timer(timer(16, Some(8), "repeat", 7));

    map.think(16);
    assert_eq!(map.drain_due_timers()[0].due_ms, 16);

    map.think(40);
    assert_eq!(
        map.drain_due_timers(),
        vec![
            FiredSimTimer {
                id,
                tag: "repeat".into(),
                payload: 7,
                due_ms: 24,
            },
            FiredSimTimer {
                id,
                tag: "repeat".into(),
                payload: 7,
                due_ms: 32,
            },
            FiredSimTimer {
                id,
                tag: "repeat".into(),
                payload: 7,
                due_ms: 40,
            },
        ]
    );

    map.think(40);
    assert!(map.drain_due_timers().is_empty());
}

#[test]
fn repeating_timer_catches_up_through_65537_events_and_remains_deterministic() {
    let mut map = single_map();
    let id = map.schedule_sim_timer(timer(0, Some(1), "catch-up", 16));

    map.think(65_536);
    let due = map.drain_due_timers();
    assert_eq!(due.len(), 65_537);
    assert_eq!(
        due,
        (0..=65_536)
            .map(|due_ms| FiredSimTimer {
                id,
                tag: "catch-up".into(),
                payload: 16,
                due_ms,
            })
            .collect::<Vec<_>>()
    );

    map.think(65_537);
    assert_eq!(
        map.drain_due_timers(),
        vec![FiredSimTimer {
            id,
            tag: "catch-up".into(),
            payload: 16,
            due_ms: 65_537,
        }]
    );
    assert!(map.drain_due_timers().is_empty());

    let run = || {
        let mut map = single_map();
        let id = map.schedule_sim_timer(timer(0, Some(1), "repeat-hash", 17));
        map.think(65_536);
        assert_eq!(map.drain_due_timers().len(), 65_537);
        map.think(65_537);
        assert_eq!(
            map.drain_due_timers(),
            vec![FiredSimTimer {
                id,
                tag: "repeat-hash".into(),
                payload: 17,
                due_ms: 65_537,
            }]
        );
        map.state_hash()
    };

    assert_eq!(run(), run());
}

#[test]
fn cancellation_before_and_after_due() {
    let mut map = single_map();

    let pending = map.schedule_sim_timer(timer(8, None, "pending", 1));
    assert!(map.cancel_sim_timer(pending));
    assert!(!map.cancel_sim_timer(pending));
    map.think(8);
    assert!(map.drain_due_timers().is_empty());

    let repeat = map.schedule_sim_timer(timer(8, Some(8), "repeat", 2));
    map.think(16);
    assert_eq!(map.drain_due_timers()[0].id, repeat);
    assert!(map.cancel_sim_timer(repeat));
    map.think(16);
    assert!(map.drain_due_timers().is_empty());
}

#[test]
fn clear_removes_pending_and_due_and_never_reuses_ids() {
    let mut map = single_map();
    let first = map.schedule_sim_timer(timer(0, None, "first", 1));
    map.think(8);
    assert_eq!(map.drain_due_timers()[0].id, first);

    let pending = map.schedule_sim_timer(timer(100, None, "pending", 2));
    assert_eq!(pending, TimerId(1));
    map.clear_sim_timers();

    let queued = map.schedule_sim_timer(timer(8, None, "queued", 3));
    assert_eq!(queued, TimerId(2));
    map.think(16);
    map.clear_sim_timers();
    assert!(map.drain_due_timers().is_empty());

    let next = map.schedule_sim_timer(timer(1, None, "next", 4));
    assert_eq!(next, TimerId(3));
}

#[test]
fn hidden_clear_timers_preserves_pending_and_queued_due_generic_timers_and_hash() {
    let mut map = single_map();
    let pending = map.schedule_sim_timer(timer(100, None, "legacy-pending", 18));
    let due = map.schedule_sim_timer(timer(8, None, "legacy-due", 19));

    map.think(16);
    let hash = map.state_hash();
    map.clear_timers();

    assert_eq!(map.state_hash(), hash);
    assert_eq!(
        map.drain_due_timers(),
        vec![FiredSimTimer {
            id: due,
            tag: "legacy-due".into(),
            payload: 19,
            due_ms: 8,
        }]
    );

    map.think(100);
    assert_eq!(
        map.drain_due_timers(),
        vec![FiredSimTimer {
            id: pending,
            tag: "legacy-pending".into(),
            payload: 18,
            due_ms: 100,
        }]
    );
    assert!(map.drain_due_timers().is_empty());
}

#[test]
fn clear_removes_queued_fired_events_and_drain_is_once_only() {
    let mut map = single_map();
    let _id = map.schedule_sim_timer(timer(0, None, "once", 5));

    map.think(8);
    assert_eq!(map.drain_due_timers().len(), 1);
    assert!(map.drain_due_timers().is_empty());

    let queued = map.schedule_sim_timer(timer(8, None, "clear-me", 6));
    map.think(16);
    assert_eq!(map.drain_due_timers()[0].id, queued);
    map.clear_sim_timers();
    assert!(map.drain_due_timers().is_empty());
}

#[test]
fn timer_hash_changes_for_pending_due_and_drained_states() {
    let mut map = single_map();
    let initial = map.state_hash();

    let id = map.schedule_sim_timer(timer(8, None, "hash", 9));
    let pending = map.state_hash();
    assert_ne!(initial, pending);

    map.think(8);
    let due = map.state_hash();
    assert_ne!(pending, due);

    assert_eq!(map.drain_due_timers()[0].id, id);
    let drained = map.state_hash();
    assert_ne!(due, drained);
}

#[test]
fn same_seed_sim_runs_have_equal_timer_hashes() {
    let run = || {
        let map = single_map();
        let mut sim = Sim::new(map, 1234);
        let id = sim.schedule_sim_timer(timer(8, Some(8), "deterministic", 11));
        assert_eq!(id, TimerId(0));
        sim.tick(&EmptyWorld, &Models).unwrap();
        let due = sim.drain_due_timers();
        assert_eq!(due.len(), 1);
        assert_eq!(due[0].due_ms, 8);
        sim.tick(&EmptyWorld, &Models).unwrap();
        sim.drain_due_timers();
        sim.state_hash()
    };

    assert_eq!(run(), run());
}

#[test]
fn explicit_eight_ms_ticks_and_thinks_do_not_fire_same_timer_twice() {
    let mut sim = Sim::new(single_map(), 42);
    sim.schedule_sim_timer(timer(8, None, "sim", 12));

    sim.tick(&EmptyWorld, &Models).unwrap();
    assert_eq!(sim.drain_due_timers()[0].due_ms, 8);
    assert!(sim.drain_due_timers().is_empty());
    sim.tick(&EmptyWorld, &Models).unwrap();
    assert!(sim.drain_due_timers().is_empty());

    let mut map = single_map();
    map.schedule_sim_timer(timer(8, None, "think", 13));
    map.think(8);
    assert_eq!(map.drain_due_timers()[0].due_ms, 8);
    map.think(8);
    assert!(map.drain_due_timers().is_empty());
}

#[test]
fn timer_runs_during_full_player_tick() {
    let mut sim = Sim::new(single_map(), 99);
    sim.add_player(
        0,
        WalkPlayer::from_noclip(&NoclipPlayer {
            position: Vec3::new(0.0, 0.0, 24.0),
            view_angles: qf_math::ViewAngles::ZERO,
        }),
    );
    sim.schedule_sim_timer(timer(8, None, "player-tick", 14));

    sim.tick(&EmptyWorld, &Models).unwrap();
    assert_eq!(sim.drain_due_timers()[0].due_ms, 8);
}

#[test]
#[should_panic(expected = "repeating timer interval must be positive")]
fn nonpositive_repeat_intervals_are_rejected() {
    let mut map = single_map();
    map.schedule_sim_timer(timer(0, Some(0), "invalid", 0));
}

#[test]
fn repeat_overflow_removes_timer_without_extra_fires() {
    let mut map = single_map();
    let id = map.schedule_sim_timer(timer(i64::MAX, Some(1), "overflow", 15));

    map.think(i64::MAX);
    assert_eq!(
        map.drain_due_timers(),
        vec![FiredSimTimer {
            id,
            tag: "overflow".into(),
            payload: 15,
            due_ms: i64::MAX,
        }]
    );

    map.think(i64::MAX);
    assert!(map.drain_due_timers().is_empty());
}
