use std::time::Duration;

use qf_math::{Angles, Vec3, ViewAngles, angle_to_short};

use super::player::{NoclipPlayer, PlayerCommand, StepError, TICK_DURATION};
use super::pmove::{
    BUTTON_SPECIAL, BUTTON_ZOOM, PmType, PmoveCommand, PmoveResult, PmoveRules, PmoveState,
    PmoveTouch, PmoveWorld, PredictedEvent, pmove, pmove_with_touch,
};
use crate::entities::{BrushModels, MapEntities, TriggerEvent};

/// Maximum legacy movement axis value used to encode a clamped `[-1, 1]`
/// public command component as an 8-bit signed `PmoveCommand` move.
pub const MOVE_AXIS: f32 = 127.0;
/// Slot of the local player in the entity world.
const LOCAL_SLOT: u8 = 0;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;

/// One public walking/noclip command at fixed-tick boundaries.
///
/// `forward`, `right`, and `up` are normalized movement axes; implementations
/// clamp each to `[-1, 1]` before encoding. In walking mode, positive `up`
/// is the jump/special upward input and negative `up` crouches. `view_angles`
/// uses public view degrees; walking conversion to legacy short angles is
/// handled internally.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct WalkCommand {
    /// Forward movement axis in `[-1, 1]`.
    pub forward: f32,
    /// Right movement axis in `[-1, 1]`.
    pub right: f32,
    /// Upward axis in `[-1, 1]`; positive jumps and negative crouches.
    pub up: f32,
    /// Dash, wall-jump, or other special-movement button state.
    pub special: bool,
    /// Zoom button state; walking `pmove` uses it to update zoom timer state.
    pub zoom: bool,
    /// Pitch, yaw, and roll in public view degrees.
    pub view_angles: ViewAngles,
}

/// Walking player driven by the shared `pmove` implementation at the fixed tick.
#[derive(Clone, Debug)]
pub struct WalkPlayer {
    /// Authoritative legacy-compatible movement state, including origin, velocity,
    /// movement flags, angles, bounding box, and player statistics.
    pub state: PmoveState,
    /// Public view-angle representation retained alongside `state.view_angles`.
    pub view_angles: ViewAngles,
    /// Movement rules controlling damage, pause, initial snapping, and collision.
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
    /// Starts walking at `player.position` with `player.view_angles`.
    ///
    /// The returned player uses default movement rules and a fresh standing
    /// [`PmoveState`]. Event and entity-touch lists are initially empty.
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

    /// Converts this walking pose to a noclip pose.
    ///
    /// The noclip position is the player's movement origin, not its eye
    /// position. The public view angles come from [`Self::view_angles`].
    pub fn to_noclip(&self) -> NoclipPlayer {
        NoclipPlayer {
            position: self.state.origin,
            view_angles: self.view_angles,
        }
    }

    /// Adopts a server-written public view angle as the absolute angle baseline.
    ///
    /// The angle is converted to legacy entity-angle components and copied into
    /// `state.view_angles`; existing `delta_angles` are cleared so the next
    /// command is interpreted from this server baseline.
    pub fn adopt_view_angles(&mut self, view_angles: ViewAngles) {
        self.view_angles = view_angles;
        self.state.view_angles = Vec3::from_array(view_angles.to_entity().to_array());
        self.state.delta_angles = [0; 3];
    }

    /// Returns the rendering eye origin in world units.
    ///
    /// It is `state.origin + (0, 0, state.view_height)`. Eye height changes
    /// while crouching and can be zero for special movement types.
    pub fn eye_position(&self) -> Vec3 {
        let mut eye = self.state.origin;
        eye[2] += self.state.view_height;
        eye
    }

    /// Advances the player by one fixed 8 ms walking tick.
    ///
    /// `world` supplies box traces and point contents. `command` is validated
    /// before movement and public axes are converted to legacy 127-based
    /// integer moves. Returns [`StepError::NonFiniteInput`] and leaves state
    /// unchanged if a command axis or view angle is non-finite.
    pub fn step<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
    ) -> Result<(), StepError> {
        self.step_with_touch(world, command, None)
    }

    /// `step` that also lets map triggers act on the player during the move.
    ///
    /// When `touch` is `Some`, [`pmove_with_touch`] is used after the movement
    /// integration and before the result is finished. The hook receives the pose
    /// before the command and may rewrite position, velocity, flags, view angles,
    /// or append predicted events. The optional hook is absent for movement-only
    /// replays or worlds without map trigger support.
    pub fn step_with_touch<W: PmoveWorld>(
        &mut self,
        world: &W,
        command: WalkCommand,
        touch: Option<&mut dyn PmoveTouch>,
    ) -> Result<(), StepError> {
        self.step_with_outcome(world, command, touch).map(drop)
    }

    /// Executes one walking tick and returns the exact legacy command and `pmove` result.
    ///
    /// Public view angles are converted to legacy 16-bit shorts and movement axes
    /// are scaled to signed 127 units. The tick is always 8 ms (`msec = 8`).
    /// `result.events` is appended to `self.events`, while the grounding entity
    /// and touched entity list are copied to `self.ground_entity` and
    /// `self.touched`.
    ///
    /// A server/trigger rewrite of `state.view_angles` is converted back to
    /// public [`ViewAngles`] for the client-facing `self.view_angles`.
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
    /// Exact 8 ms legacy command sent to `pmove`.
    pub command: PmoveCommand,
    /// Predicted events, touched entities, ground, water, ladder, and step result.
    pub result: PmoveResult,
}

/// One logged walking tick: the command, result and resulting state, plus how many
/// map trigger events fired during it.
#[derive(Clone, Debug, PartialEq)]
pub struct TickLogEntry {
    /// Exact command/result pair for this tick.
    pub outcome: TickOutcome,
    /// Player movement state immediately after the tick.
    pub state: PmoveState,
    /// Number of map trigger events drained for this tick.
    pub trigger_events: usize,
}

/// Which movement implementation drives the local player.
///
/// Noclip advances collision-free at
/// [`crate::movement::player::NOCLIP_SPEED`]; walking delegates to the
/// legacy-compatible `pmove` state machine. Switching modes preserves the pose
/// as closely as the representations allow.
#[derive(Clone, Debug)]
pub enum MovementMode {
    /// Collision-free mode, with a noclip origin and public view angles.
    Noclip(NoclipPlayer),
    /// Walking mode, with full movement state and fixed-tick `pmove` behavior.
    Walk(WalkPlayer),
}

impl MovementMode {
    /// Returns `true` only when the local player is in [`Self::Walk`] mode.
    pub fn is_walking(&self) -> bool {
        matches!(self, Self::Walk(_))
    }

    /// Toggles between noclip and walking modes without changing the world.
    ///
    /// Noclip to walking initializes a fresh standing `PmoveState` at the noclip
    /// position. Walking to noclip copies the body origin and public view angles;
    /// walking movement flags and velocity are not part of noclip state.
    pub fn toggle(&mut self) {
        *self = match self {
            Self::Noclip(player) => Self::Walk(WalkPlayer::from_noclip(player)),
            Self::Walk(player) => Self::Noclip(player.to_noclip()),
        };
    }

    /// Returns current velocity in world units per second.
    ///
    /// Noclip mode is position-only and always returns [`Vec3::ZERO`]. Walking
    /// mode returns `player.state.velocity`, whose components include horizontal
    /// and vertical movement from the most recent `pmove` tick.
    pub fn velocity(&self) -> Vec3 {
        match self {
            Self::Noclip(_) => Vec3::ZERO,
            Self::Walk(player) => player.state.velocity,
        }
    }

    /// Returns the rendering eye position and public view angles.
    ///
    /// Noclip uses a fixed eye offset of 30 world units above its body position.
    /// Walking uses `state.view_height`, so crouch or special player bounds adjust
    /// the eye height. Neither mode performs interpolation here.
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

/// Fixed 125 Hz owner for a local player in noclip or walking mode.
///
/// [`ModeSimulation`] partitions elapsed frame time into 8 ms movement ticks,
/// retaining the remainder between calls. It can additionally own a
/// [`MapEntities`] collection and process player/map triggers for each tick.
/// The current mode, tick log, entity collection, and pending trigger events
/// are available through the methods below. It performs no wall-clock sleep;
/// elapsed duration and command values fully determine the requested ticks.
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
    /// Creates a noclip simulation with `player`, zero remainder, and no entities.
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

    /// Starts or stops logging walking ticks.
    ///
    /// Logging is inactive at construction. When enabled, each walking tick appends
    /// its exact command/result/state snapshot and trigger-event count. Logging
    /// copies values only and does not alter movement or entity behavior.
    /// Disabling or taking the log never rewinds the simulation.
    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }

    /// Takes and clears the walking tick log accumulated since the previous call.
    ///
    /// Returns an empty vector when logging is disabled. A log entry is present
    /// only for walking ticks; noclip ticks and disabled logging do not append.
    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    /// Installs or replaces the map entity collection used by subsequent ticks.
    ///
    /// The collection is optional. Installing it enables map `think` processing
    /// and, in [`Self::advance_frame_with_entities`], player and mover integration.
    pub fn set_entities(&mut self, entities: MapEntities) {
        self.entities = Some(entities);
    }

    /// Returns the installed map entity collection, or `None` if absent.
    pub fn entities(&self) -> Option<&MapEntities> {
        self.entities.as_ref()
    }

    /// Returns a mutable reference for telefrag occupants and entity updates.
    ///
    /// This is where callers supply or modify entity occupants and activation
    /// state between movement ticks. It returns `None` until [`Self::set_entities`]
    /// is called.
    pub fn entities_mut(&mut self) -> Option<&mut MapEntities> {
        self.entities.as_mut()
    }

    /// Takes and clears trigger events accumulated since the previous call.
    ///
    /// Events include jump pads, teleporters, hurt volumes, entity usage,
    /// messages, kill targets, telefrags, and mover crush damage as represented
    /// by [`TriggerEvent`].
    pub fn drain_trigger_events(&mut self) -> Vec<TriggerEvent> {
        std::mem::take(&mut self.trigger_events)
    }

    /// Returns the current noclip or walking implementation.
    pub fn mode(&self) -> &MovementMode {
        &self.mode
    }

    /// Mutably returns the current noclip or walking implementation.
    ///
    /// Callers may replace or inspect the pose and walking state directly, but
    /// entity bookkeeping and tick logging should remain consistent with calls
    /// made through this type.
    pub fn mode_mut(&mut self) -> &mut MovementMode {
        &mut self.mode
    }

    /// Toggles between noclip and walking while preserving the closest pose.
    pub fn toggle_mode(&mut self) {
        self.mode.toggle();
    }

    /// Takes and clears predicted movement events emitted by walking ticks.
    ///
    /// In noclip mode this always returns an empty vector. In walking mode it
    /// drains `WalkPlayer.events`, including jump, dash, wall-jump, jumppad,
    /// and fall events as applicable.
    pub fn take_events(&mut self) -> Vec<PredictedEvent> {
        match &mut self.mode {
            MovementMode::Walk(player) => std::mem::take(&mut player.events),
            MovementMode::Noclip(_) => Vec::new(),
        }
    }

    /// Accumulates elapsed time and advances complete 8 ms ticks.
    ///
    /// `world` supplies collision and contents queries. The same public command
    /// is applied to every complete tick; the remainder, in
    /// [`TICK_DURATION`]-sized units, is retained for later calls. Without a
    /// [`BrushModels`] provider, this path advances movement and entity thinking
    /// but does not run the full mover/player integration used by
    /// [`Self::advance_frame_with_entities`].
    ///
    /// # Errors
    ///
    /// Returns [`StepError::ElapsedTimeOverflow`] if elapsed cannot be added to
    /// the remainder, [`StepError::TooManyTicks`] if the tick count cannot fit
    /// in `usize`, or [`StepError::NonFiniteInput`] for a non-finite command.
    pub fn advance_frame<W: PmoveWorld>(
        &mut self,
        world: &W,
        elapsed: Duration,
        command: WalkCommand,
    ) -> Result<usize, StepError> {
        self.advance(world, None::<&NoModels>, elapsed, command)
    }

    /// Advances elapsed fixed ticks with map entities and brush movers integrated.
    ///
    /// This is the full entity-aware path: while walking, it copies the local
    /// player state into [`MapEntities`], pushes the command, advances entity
    /// players and movers against `world`/`models`, copies the authoritative
    /// player state back, and drains trigger events. Noclip ticks do not run
    /// entity player movement and use the collision-free step instead.
    /// The accumulated remainder and tick log follow the same rules as
    /// [`Self::advance_frame`].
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
