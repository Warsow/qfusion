use std::sync::Arc;

use qf_math::Vec3;
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::value::Value;

use super::GameHost;

struct EmptyWorld;

impl PmoveWorld for EmptyWorld {
    fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        PmTrace::miss(end)
    }

    fn point_contents(&self, _point: Vec3) -> u32 {
        0
    }
}

#[test]
fn hud_is_lazy_and_cached_until_game_state_changes() {
    let script = r#"
            fn init(g) {
                this.ticks = 0;
                this.commands = 0;
                this.hud_calls = 0;
            }
            fn tick(g) { this.ticks += 1; }
            fn on_command(g, id, name, args) {
                this.commands += 1;
                true
            }
            fn hud(g, id) {
                this.hud_calls += 1;
                #{ calls: this.hud_calls, ticks: this.ticks, commands: this.commands }
            }
        "#;
    let mut host = GameHost::new(script, Arc::new(EmptyWorld), &[], &[], None, 1).unwrap();
    for _ in 0..5 {
        host.tick().unwrap();
    }

    let snapshot = |host: &mut GameHost| {
        host.with_hud(0, |values| {
            (
                values.get("calls").cloned(),
                values.get("ticks").cloned(),
                values.get("commands").cloned(),
            )
        })
        .unwrap()
    };
    let after_ticks = (
        Some(Value::Int(1)),
        Some(Value::Int(5)),
        Some(Value::Int(0)),
    );
    assert_eq!(snapshot(&mut host), after_ticks);
    assert_eq!(snapshot(&mut host), after_ticks);

    host.tick().unwrap();
    assert_eq!(
        snapshot(&mut host),
        (
            Some(Value::Int(2)),
            Some(Value::Int(6)),
            Some(Value::Int(0))
        )
    );

    assert!(host.command(0, "bump", "").unwrap());
    assert_eq!(
        snapshot(&mut host),
        (
            Some(Value::Int(3)),
            Some(Value::Int(6)),
            Some(Value::Int(1))
        )
    );
}
