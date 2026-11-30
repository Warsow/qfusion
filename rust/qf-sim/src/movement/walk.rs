use std::time::Duration;

use qf_math::{Angles, Vec3, ViewAngles, angle_to_short};

use super::player::{NoclipPlayer, PlayerCommand, StepError, TICK_DURATION};
use super::pmove::{
    BUTTON_SPECIAL, BUTTON_ZOOM, PmType, PmoveCommand, PmoveResult, PmoveRules, PmoveState,
    PmoveTouch, PmoveWorld, PredictedEvent, pmove, pmove_with_touch,
};
use crate::entities::{BrushModels, MapEntities, TriggerEvent};

pub const MOVE_AXIS: f32 = 127.0;
/// Slot of the local player in the entity world.
const LOCAL_SLOT: u8 = 0;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct WalkCommand {
    /// Movement axes in [-1, 1]; `up` jumps when positive and crouches when negative.
    pub forward: f32,
    pub right: f32,
    pub up: f32,
    /// Dash, wall jump and double jump button.
    pub special: bool,
    /// Zoom the view and reduce mouse sensitivity.
    pub zoom: bool,
    /// Pitch (positive looks up), yaw and roll in degrees.
    pub view_angles: ViewAngles,
}

/// Walking player driven by the shared `pmove` implementation at the fixed tick.
#[derive(Clone, Debug)]
pub struct WalkPlayer {
    pub state: PmoveState,
    pub view_angles: ViewAngles,
    pub rules: PmoveRules,
    /// Movement events produced by ticks since the last [`ModeSimulation::take_events`].
    pub events: Vec<PredictedEvent>,
    /// Entity stood on after the last command (0 is the world, other values
    /// are brush movers by lump index).
    pub ground_entity: Option<i32>,
    /// Entities touched by the last command.
    pub touched: Vec<i32>,
}

impl WalkPlayer {
    /// Starts walking at the pose of a noclip player, with its view angles.
    pub fn from_noclip(player: &NoclipPlayer) -> Self {
        Self {
            state: PmoveState::new(player.position),
            view_angles: player.view_angles,
            rules: PmoveRules::default(),
            events: Vec::new(),
            ground_entity: None,
            touched: Vec::new(),
        }
    }

    /// Noclip pose at this player's eye so the mode can be swapped in place.
    pub fn to_noclip(&self) -> NoclipPlayer {
        NoclipPlayer {
            position: self.state.origin,
            view_angles: self.view_angles,
        }
    }

    /// Adopt a server-written view as the client's new absolute angle baseline.
    pub fn adopt_view_angles(&mut self, view_angles: ViewAngles) {
        self.view_angles = view_angles;
        self.state.view_angles = Vec3::from_array(view_angles.to_entity().to_array());
        self.state.delta_angles = [0; 3];
    }

    pub fn eye_position(&self) -> Vec3 {
        let mut eye = self.state.origin;
        eye[2] += self.state.view_height;
        eye
    }

    pub fn step<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
    ) -> Result<(), StepError> {
        self.step_with_touch(world, command, None)
    }

    /// `step` that also lets map triggers act on the player during the move.
    pub fn step_with_touch<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
        touch: Option<&mut dyn PmoveTouch>,
    ) -> Result<(), StepError> {
        self.step_with_outcome(world, command, touch).map(drop)
    }

    /// `step_with_touch` that also returns the exact movement command and result of the tick.
    pub fn step_with_outcome<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
        touch: Option<&mut dyn PmoveTouch>,
    ) -> Result<TickOutcome, StepError> {
        let values = [command.forward, command.right, command.up]
            .into_iter()
            .chain(command.view_angles.to_array());
        if !values.into_iter().all(f32::is_finite) {
            return Err(StepError::NonFiniteInput);
        }
        let axis = |value: f32| (value.clamp(-1.0, 1.0) * MOVE_AXIS) as i8;

        // Legacy pitch is positive downward.
        let angles = command
            .view_angles
            .to_entity()
            .to_array()
            .map(|angle| angle_to_short(angle) as i16);
        let mut buttons = 0;
        if command.special {
            buttons |= BUTTON_SPECIAL;
        }
        if command.zoom {
            buttons |= BUTTON_ZOOM;
        }
        let pm_command = PmoveCommand {
            msec: TICK_DURATION.as_millis() as u8,
            buttons,
            forward_move: axis(command.forward),
            side_move: axis(command.right),
            up_move: axis(command.up),
            angles,
        };
        self.state.pm_type = PmType::Normal;
        let result = match touch {
            Some(touch) => {
                pmove_with_touch(world, &self.rules, &mut self.state, &pm_command, touch)
            }
            None => pmove(world, &self.rules, &mut self.state, &pm_command),
        };
        self.view_angles = command.view_angles;
        // A nonzero delta angle marks server-side rewrites such as teleports.
        let view_rewritten = self
            .state
            .view_angles
            .to_array()
            .into_iter()
            .zip(angles)
            .any(|(view, command_angle)| angle_to_short(view) as i16 != command_angle);
        if view_rewritten {
            self.view_angles = Angles::from_array(self.state.view_angles.to_array()).to_view();
        }
        self.events.extend(result.events.iter().cloned());
        self.ground_entity = result.ground_entity;
        self.touched = result.touch_entities.clone();
        Ok(TickOutcome {
            command: pm_command,
            result,
        })
    }
}

/// What one simulation tick fed to and got back from `pmove`.
#[derive(Clone, Debug, PartialEq)]
pub struct TickOutcome {
    pub command: PmoveCommand,
    pub result: PmoveResult,
}

/// One logged walking tick: the command, result and resulting state, plus how many
/// map trigger events fired during it.
#[derive(Clone, Debug, PartialEq)]
pub struct TickLogEntry {
    pub outcome: TickOutcome,
    pub state: PmoveState,
    pub trigger_events: usize,
}

/// Which movement implementation drives the local player.
#[derive(Clone, Debug)]
pub enum MovementMode {
    Noclip(NoclipPlayer),
    Walk(WalkPlayer),
}

impl MovementMode {
    pub fn is_walking(&self) -> bool {
        matches!(self, Self::Walk(_))
    }

    pub fn toggle(&mut self) {
        *self = match self {
            Self::Noclip(player) => Self::Walk(WalkPlayer::from_noclip(player)),
            Self::Walk(player) => Self::Noclip(player.to_noclip()),
        };
    }

    /// Velocity in units per second; noclip has none and reports zero.
    pub fn velocity(&self) -> Vec3 {
        match self {
            Self::Noclip(_) => Vec3::ZERO,
            Self::Walk(player) => player.state.velocity,
        }
    }

    /// Pose for rendering: eye position and view angles.
    pub fn view(&self) -> (Vec3, ViewAngles) {
        match self {
            Self::Noclip(player) => {
                let mut eye = player.position;
                eye[2] += NOCLIP_EYE_HEIGHT;
                (eye, player.view_angles)
            }
            Self::Walk(player) => (player.eye_position(), player.view_angles),
        }
    }

    fn step<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
        touch: Option<&mut dyn PmoveTouch>,
    ) -> Result<Option<TickOutcome>, StepError> {
        match self {
            Self::Noclip(player) => player
                .step(PlayerCommand {
                    forward: command.forward,
                    right: command.right,
                    up: command.up,
                    view_angles: command.view_angles,
                })
                .map(|()| None),
            Self::Walk(player) => player.step_with_outcome(world, command, touch).map(Some),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::movement::pmove::{PMF_CROUCH_SLIDING, PMFEAT_DEFAULT, PmTrace};

    struct OpenWorld;

    impl PmoveWorld for OpenWorld {
        fn trace(
            &self,
            _start: Vec3,
            _mins: Vec3,
            _maxs: Vec3,
            end: Vec3,
            _contents_mask: u32,
        ) -> PmTrace {
            PmTrace::miss(end)
        }

        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    #[test]
    fn crouching_does_not_enable_optional_slide_feature() {
        let noclip = NoclipPlayer {
            position: Vec3::new(0.0, 0.0, 100.0),
            view_angles: ViewAngles::ZERO,
        };
        let mut player = WalkPlayer::from_noclip(&noclip);
        player.state.velocity = Vec3::new(450.0, 0.0, 0.0);

        player
            .step(
                &OpenWorld,
                WalkCommand {
                    up: -1.0,
                    ..Default::default()
                },
            )
            .unwrap();

        assert_eq!(player.state.stats.features, PMFEAT_DEFAULT);
        assert_eq!(player.state.flags & PMF_CROUCH_SLIDING, 0);
    }
}

/// Fixed 125 Hz accumulator over either movement mode, with optional map entities.
#[derive(Debug)]
pub struct ModeSimulation {
    mode: MovementMode,
    remainder: Duration,
    entities: Option<MapEntities>,
    ticks: i64,
    trigger_events: Vec<TriggerEvent>,
    tick_log: Option<Vec<TickLogEntry>>,
}

impl ModeSimulation {
    pub fn new(player: NoclipPlayer) -> Self {
        Self {
            mode: MovementMode::Noclip(player),
            remainder: Duration::ZERO,
            entities: None,
            ticks: 0,
            trigger_events: Vec::new(),
            tick_log: None,
        }
    }

    /// Starts or stops logging walking ticks. Logging only copies tick results, so it
    /// never changes the simulation.
    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }

    /// Takes the walking ticks logged since the last call.
    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    /// Installs the map entities that act on the walking player.
    pub fn set_entities(&mut self, entities: MapEntities) {
        self.entities = Some(entities);
    }

    pub fn entities(&self) -> Option<&MapEntities> {
        self.entities.as_ref()
    }

    /// For supplying telefrag occupants or activating entities between ticks.
    pub fn entities_mut(&mut self) -> Option<&mut MapEntities> {
        self.entities.as_mut()
    }

    /// Takes the trigger events produced by walking ticks since the last call.
    pub fn drain_trigger_events(&mut self) -> Vec<TriggerEvent> {
        std::mem::take(&mut self.trigger_events)
    }

    pub fn mode(&self) -> &MovementMode {
        &self.mode
    }

    pub fn mode_mut(&mut self) -> &mut MovementMode {
        &mut self.mode
    }

    pub fn toggle_mode(&mut self) {
        self.mode.toggle();
    }

    /// Drains movement events emitted by walking ticks (none in noclip).
    pub fn take_events(&mut self) -> Vec<PredictedEvent> {
        match &mut self.mode {
            MovementMode::Walk(player) => std::mem::take(&mut player.events),
            MovementMode::Noclip(_) => Vec::new(),
        }
    }

    pub fn advance_frame<W: PmoveWorld>(
        &mut self,
        world: &W,
        elapsed: Duration,
        command: WalkCommand,
    ) -> Result<usize, StepError> {
        self.advance(world, None::<&NoModels>, elapsed, command)
    }

    /// `advance_frame` with map triggers evaluated against `models` each tick.
    pub fn advance_frame_with_entities<W: PmoveWorld, M: BrushModels>(
        &mut self,
        world: &W,
        models: &M,
        elapsed: Duration,
        command: WalkCommand,
    ) -> Result<usize, StepError> {
        self.advance(world, Some(models), elapsed, command)
    }

    fn log_tick(
        log: &mut Option<Vec<TickLogEntry>>,
        mode: &MovementMode,
        outcome: Option<TickOutcome>,
        trigger_events: usize,
    ) {
        if let (Some(log), Some(outcome), MovementMode::Walk(player)) = (log, outcome, mode) {
            log.push(TickLogEntry {
                outcome,
                state: player.state,
                trigger_events,
            });
        }
    }

    fn advance<W: PmoveWorld, M: BrushModels>(
        &mut self,
        world: &W,
        models: Option<&M>,
        elapsed: Duration,
        command: WalkCommand,
    ) -> Result<usize, StepError> {
        let accumulated = self
            .remainder
            .checked_add(elapsed)
            .ok_or(StepError::ElapsedTimeOverflow)?;
        let ticks = accumulated.as_nanos() / TICK_DURATION.as_nanos();
        let tick_count = usize::try_from(ticks).map_err(|_| StepError::TooManyTicks)?;
        for _ in 0..tick_count {
            self.ticks += 1;
            let time_ms = self.ticks * TICK_DURATION.as_millis() as i64;
            match (&mut self.entities, models) {
                (Some(entities), Some(models)) if self.mode.is_walking() => {
                    let MovementMode::Walk(player) = &mut self.mode else {
                        unreachable!("checked by is_walking");
                    };
                    // The local player is slot 0 of the entity world. The mode keeps
                    // the authoritative copy between ticks, so callers can edit it.
                    entities.set_player(LOCAL_SLOT, player.clone());
                    entities.push_input(LOCAL_SLOT, command);
                    entities.tick_players(world, models, time_ms)?;
                    if let Some(moved) = entities.player(LOCAL_SLOT) {
                        *player = moved.clone();
                    }
                    let outcome = entities.last_outcome(LOCAL_SLOT).cloned();
                    let events = entities.drain_events();
                    Self::log_tick(&mut self.tick_log, &self.mode, outcome, events.len());
                    if let MovementMode::Walk(player) = &mut self.mode
                        && events
                            .iter()
                            .any(|event| matches!(event, TriggerEvent::Teleport { .. }))
                    {
                        player.view_angles =
                            Angles::from_array(player.state.view_angles.to_array()).to_view();
                    }
                    self.trigger_events.extend(events);
                }
                _ => {
                    let outcome = self.mode.step(world, command, None)?;
                    let mut fired = 0;
                    if let Some(entities) = &mut self.entities {
                        entities.think(time_ms);
                        if let Some(models) = models {
                            entities.step_movers(models, world, time_ms, None);
                        }
                        let events = entities.drain_events();
                        fired = events.len();
                        self.trigger_events.extend(events);
                    }
                    Self::log_tick(&mut self.tick_log, &self.mode, outcome, fired);
                }
            }
        }
        self.remainder =
            Duration::from_nanos((accumulated.as_nanos() % TICK_DURATION.as_nanos()) as u64);
        Ok(tick_count)
    }
}

/// Placeholder `BrushModels` for ticks without entities.
struct NoModels;

impl BrushModels for NoModels {
    fn model_bounds(&self, _model: usize) -> Option<(Vec3, Vec3)> {
        None
    }
    fn box_touches_model(&self, _model: usize, _origin: Vec3, _mins: Vec3, _maxs: Vec3) -> bool {
        false
    }
}
