//! Scripted movement-recording helpers.
//!
//! [`crate::recording::sample_script`] is a fixed-tick input sequence used for headless movement recordings.
//! [`crate::recording::record_script`] converts that sequence into the versioned
//! [`crate::recording::Recording`] format,
//! using plain `pmove` rather than entity trigger hooks. Commands are held for whole 8 ms
//! ticks; elapsed time is never rendered or interpolated.

use crate::movement::player::{NoclipPlayer, StepError, TICK_DURATION};
use crate::movement::pmove::PmoveWorld;
use crate::movement::walk::{ModeSimulation, MovementMode, WalkCommand};

use super::{MapIdentity, Recorder, Recording};

/// One step of a scripted input sequence: hold `command` for `ticks` simulation ticks.
#[derive(Clone, Copy, Debug)]
pub struct ScriptStep {
    /// Number of fixed 8 ms ticks for which `command` is held.
    pub ticks: u32,
    /// Movement axes, buttons, and absolute view angles for the held ticks.
    pub command: WalkCommand,
}

/// The scripted session the sample recording is built from: settle, run, strafe-turn, jump,
/// crouch, dash, double jump and wall approach.
///
/// `yaw` is the initial heading in degrees and is also used as the basis for later turns.
/// Movement axes and `WalkCommand` buttons remain at their scripted values for the returned
/// step's full tick count. The sequence is deterministic for a fixed world and Pmove rules,
/// though it can legitimately produce different results for geometry with different BSP
/// identity or collision behavior.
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
///
/// The simulation toggles from noclip to walking and then supplies each
/// `ScriptStep::command` for `ScriptStep::ticks * 8` milliseconds. Tick logging is enabled
/// only during this call, `touch_hook` is false, and the nominal recording tick rate is 125 Hz.
/// The returned recording has the supplied `map` identity and `generator` metadata.
///
/// # Errors
///
/// Returns [`crate::movement::player::StepError`] if an elapsed duration overflows, contains non-finite movement input,
/// or exceeds the implementation's tick-count limit. The recorder is not returned when an
/// error occurs.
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
