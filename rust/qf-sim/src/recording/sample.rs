use crate::movement::player::{NoclipPlayer, StepError, TICK_DURATION};
use crate::movement::pmove::PmoveWorld;
use crate::movement::walk::{ModeSimulation, MovementMode, WalkCommand};

use super::{MapIdentity, Recorder, Recording};

/// One step of a scripted input sequence: hold `command` for `ticks` simulation ticks.
#[derive(Clone, Copy, Debug)]
pub struct ScriptStep {
    pub ticks: u32,
    pub command: WalkCommand,
}

/// The scripted session the sample recording is built from: settle, run, strafe-turn, jump,
/// crouch, dash, double jump and wall approach, with `yaw` as the initial heading.
pub fn sample_script(yaw: f32) -> Vec<ScriptStep> {
    let at = |yaw: f32| WalkCommand {
        view_angles: qf_math::ViewAngles::new(0.0, yaw, 0.0),
        ..WalkCommand::default()
    };
    let step = |ticks, command| ScriptStep { ticks, command };
    let run = WalkCommand {
        forward: 1.0,
        ..at(yaw)
    };
    vec![
        step(100, at(yaw)),
        step(125, run),
        step(60, WalkCommand { right: 1.0, ..run }),
        step(
            50,
            WalkCommand {
                view_angles: qf_math::ViewAngles::new(5.0, yaw + 30.0, 0.0),
                ..run
            },
        ),
        step(1, WalkCommand { up: 1.0, ..run }),
        step(
            80,
            WalkCommand {
                right: -1.0,
                view_angles: qf_math::ViewAngles::new(0.0, yaw + 45.0, 0.0),
                ..run
            },
        ),
        step(60, WalkCommand { up: -1.0, ..run }),
        step(
            40,
            WalkCommand {
                up: -1.0,
                ..at(yaw + 45.0)
            },
        ),
        step(40, at(yaw + 45.0)),
        step(
            2,
            WalkCommand {
                special: true,
                forward: 1.0,
                ..at(yaw + 45.0)
            },
        ),
        step(
            60,
            WalkCommand {
                forward: 1.0,
                ..at(yaw + 45.0)
            },
        ),
        step(
            1,
            WalkCommand {
                up: 1.0,
                forward: 1.0,
                ..at(yaw + 90.0)
            },
        ),
        step(
            10,
            WalkCommand {
                forward: 1.0,
                ..at(yaw + 90.0)
            },
        ),
        step(
            2,
            WalkCommand {
                special: true,
                up: 1.0,
                forward: 1.0,
                ..at(yaw + 90.0)
            },
        ),
        step(
            120,
            WalkCommand {
                forward: 1.0,
                right: 1.0,
                ..at(yaw + 120.0)
            },
        ),
        step(
            125,
            WalkCommand {
                forward: -1.0,
                ..at(yaw + 120.0)
            },
        ),
    ]
}

/// Records a scripted run headlessly: walking from `spawn` with the given inputs, exactly as
/// the client's simulation would (no map entities, so plain `pmove`).
pub fn record_script<W: PmoveWorld>(
    world: &W,
    spawn: NoclipPlayer,
    map: MapIdentity,
    generator: &str,
    script: &[ScriptStep],
) -> Result<Recording, StepError> {
    let mut sim = ModeSimulation::new(spawn);
    sim.toggle_mode();
    let MovementMode::Walk(player) = sim.mode() else {
        unreachable!("toggled into walk mode")
    };
    let mut recorder = Recorder::start(map, generator, 125, false, &player.state);
    sim.set_tick_logging(true);
    for step in script {
        let elapsed = TICK_DURATION * step.ticks;
        sim.advance_frame(world, elapsed, step.command)?;
        for entry in sim.take_tick_log() {
            recorder.push(&entry);
        }
    }
    Ok(recorder.finish())
}
