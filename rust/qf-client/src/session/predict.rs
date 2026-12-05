//! Fixed-tick client-side movement prediction and snapshot reconciliation.
//!
//! `ClientPrediction` owns the local movement state and the bounded command
//! history used for replay. Trigger effects remain authoritative because the client has no
//! validated deterministic trigger state. It deliberately contains no networking or wall-clock
//! state: all snapshots and commands are supplied explicitly by the network layer.

use std::collections::VecDeque;
use std::fmt;

use qf_math::{Angles, Vec3, ViewAngles, angle_to_short, short_to_angle};
use qf_protocol::{LocalPlayerSnap, UserCmd, UserCmdBatch, sequence_is_newer};
use qf_sim::combat::{Inventory, PlayerInput, WeaponId, firing::advance_shooter_weapon};
use qf_sim::movement::player::{NoclipPlayer, PlayerCommand, StepError};
use qf_sim::movement::pmove::{PMF_NO_PREDICTION, PmType, PmoveState, PmoveWorld};
use qf_sim::movement::walk::{TickLogEntry, WalkCommand, WalkPlayer};

use super::types::{RoleState, SpectatorMode};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum MovementPolicy {
    Walk,
    Noclip,
    NonPredicted,
}

#[derive(Clone, Copy, Debug)]
struct NonPredictedPlayer {
    state: PmoveState,
    view_angles: ViewAngles,
}

#[derive(Clone, Debug)]
enum PredictionMovement {
    Walk(WalkPlayer),
    Noclip(NoclipPlayer),
    NonPredicted(NonPredictedPlayer),
}
/// Maximum number of unacknowledged commands retained for replay.
pub const PREDICTION_HISTORY_LIMIT: usize = 128;

/// One complete fixed-tick prediction result.
#[derive(Clone, Debug)]
pub struct PredictionTick {
    /// Movement events emitted by this fresh tick.
    pub movement: Vec<qf_sim::movement::pmove::PredictedEvent>,
    /// Weapon fired by the shared inventory step, if this fresh tick started a shot.
    pub fired_weapon: Option<WeaponId>,
    /// A movement-recording entry, present only for a fresh walking tick.
    pub record: Option<TickLogEntry>,
}

/// Result of restoring an authoritative snapshot and replaying unacknowledged input.
#[derive(Clone, Copy, Debug, Default)]
pub struct ReconcileResult {
    /// Whether the public or replay view angle baseline was rewritten.
    pub view_rewritten: bool,
    /// Euclidean distance between the predicted pose before and after reconciliation.
    pub error_dist: f32,
}

/// Failure from command sequencing or movement stepping.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PredictionError {
    /// Legacy explicit history-full failure; bounded operation now evicts and marks a replay gap.
    HistoryFull,
    /// A command or acknowledgement sequence is inconsistent with the retained serial state.
    InvalidSequence,
    /// An acknowledgement is newer than the newest command this prediction instance sent.
    FutureAck,
    /// A movement step rejected the command or replay state.
    Step(StepError),
}

impl fmt::Display for PredictionError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::HistoryFull => write!(formatter, "prediction command history is full"),
            Self::InvalidSequence => write!(formatter, "prediction command sequence is invalid"),
            Self::FutureAck => write!(
                formatter,
                "acknowledgement is newer than the latest sent command"
            ),
            Self::Step(error) => write!(formatter, "prediction movement step failed: {error}"),
        }
    }
}

impl std::error::Error for PredictionError {}

impl From<StepError> for PredictionError {
    fn from(error: StepError) -> Self {
        Self::Step(error)
    }
}

/// Deterministic fixed-tick client movement prediction and snapshot reconciliation.
#[derive(Clone, Debug)]
pub struct ClientPrediction {
    movement: PredictionMovement,
    role: RoleState,
    history: VecDeque<UserCmd>,
    latest_sent: Option<u32>,
    last_acked: Option<u32>,
    teleport_seq: u8,
    baseline_pmove: PmoveState,
    authoritative_noclip: bool,
    authoritative_movement_locked: bool,
    authoritative_inventory: Option<Inventory>,
    inventory: Option<Inventory>,
    replay_gap: Option<u32>,
}

impl ClientPrediction {
    /// Constructs prediction from an authoritative local-player snapshot.
    pub fn new(initial: &LocalPlayerSnap, role: RoleState) -> Self {
        let view = snapshot_view(initial);
        let movement = movement_from_snapshot(initial, role, view);
        let baseline_pmove = initial.pmove;
        let authoritative_inventory = match &initial.inventory {
            qf_protocol::InventoryWire::Present(inventory) => Some(inventory.clone()),
            qf_protocol::InventoryWire::Absent | qf_protocol::InventoryWire::Unchanged => None,
        };
        Self {
            movement,
            role,
            history: VecDeque::new(),
            latest_sent: None,
            last_acked: None,
            teleport_seq: initial.teleport_seq,
            baseline_pmove,
            authoritative_noclip: initial.noclip,
            authoritative_movement_locked: initial.movement_locked,
            inventory: authoritative_inventory.clone(),
            authoritative_inventory,
            replay_gap: None,
        }
    }

    /// Executes one fresh 8 ms movement tick and records the original command.
    pub fn predict<W: PmoveWorld>(
        &mut self,
        world: &W,
        mut cmd: UserCmd,
    ) -> Result<PredictionTick, PredictionError> {
        if let Some(latest) = self.latest_sent
            && !sequence_is_newer(cmd.cmd_seq, latest)
        {
            return Err(PredictionError::InvalidSequence);
        }
        sanitize_walk_for_prediction(&mut cmd.walk, self.authoritative_movement_locked);
        let movement_tick = match &mut self.movement {
            PredictionMovement::Walk(player) => {
                let outcome = player
                    .step_with_outcome(world, cmd.walk, None)
                    .map_err(PredictionError::Step)?;
                let movement = outcome.result.events.clone();
                let state = player.state;
                player.events.clear();
                (
                    movement,
                    Some(TickLogEntry {
                        outcome,
                        state,
                        trigger_events: 0,
                    }),
                )
            }
            PredictionMovement::Noclip(player) => {
                player
                    .step(PlayerCommand {
                        forward: cmd.walk.forward,
                        right: cmd.walk.right,
                        up: cmd.walk.up,
                        view_angles: cmd.walk.view_angles,
                    })
                    .map_err(PredictionError::Step)?;
                (Vec::new(), None)
            }
            PredictionMovement::NonPredicted(player) => {
                player.view_angles = cmd.walk.view_angles.normalize();
                (Vec::new(), None)
            }
        };

        let fired_weapon = self.advance_inventory(cmd.weapon);
        if self.history.len() >= PREDICTION_HISTORY_LIMIT
            && let Some(discarded) = self.history.pop_front()
        {
            self.mark_replay_gap(discarded.cmd_seq);
        }
        self.latest_sent = Some(cmd.cmd_seq);
        self.history.push_back(cmd);

        Ok(PredictionTick {
            movement: movement_tick.0,
            fired_weapon,
            record: movement_tick.1,
        })
    }

    /// Restores a server snapshot, prunes acknowledged input, and replays remaining commands.
    pub fn reconcile<W: PmoveWorld>(
        &mut self,
        world: &W,
        snap: &LocalPlayerSnap,
        acked_cmd_seq: u32,
        role: RoleState,
    ) -> Result<ReconcileResult, PredictionError> {
        self.validate_ack(acked_cmd_seq)?;
        self.prune_ack(acked_cmd_seq);
        match &snap.inventory {
            qf_protocol::InventoryWire::Present(inventory) => {
                self.authoritative_inventory = Some(inventory.clone());
            }
            qf_protocol::InventoryWire::Absent => self.authoritative_inventory = None,
            qf_protocol::InventoryWire::Unchanged => {}
        }
        self.inventory = self.authoritative_inventory.clone();
        let replay_allowed = match self.replay_gap {
            Some(gap) if acked_cmd_seq == gap || sequence_is_newer(acked_cmd_seq, gap) => {
                self.replay_gap = None;
                true
            }
            Some(_) => false,
            None => true,
        };

        let old_origin = self.origin();
        let authoritative_view = snapshot_view(snap);
        let teleport = snap.teleport_seq != self.teleport_seq;
        let view_rewritten = teleport || chase_target_changed(self.role, role);

        self.role = role;
        self.teleport_seq = snap.teleport_seq;
        self.baseline_pmove = snap.pmove;
        self.authoritative_noclip = snap.noclip;
        self.authoritative_movement_locked = snap.movement_locked;

        match movement_policy(role, snap.noclip, &snap.pmove) {
            MovementPolicy::Walk => {
                self.restore_walk(snap.pmove, authoritative_view);
            }
            MovementPolicy::Noclip => {
                self.restore_noclip(snap.pmove.origin, authoritative_view);
            }
            MovementPolicy::NonPredicted => {
                self.restore_non_predicted(snap.pmove, authoritative_view);
            }
        }

        if teleport {
            match &mut self.movement {
                PredictionMovement::Walk(player) => {
                    player.view_angles = authoritative_view;
                    player.state.view_angles = snap.pmove.view_angles;
                    player.state.delta_angles = snap.pmove.delta_angles;
                }
                PredictionMovement::Noclip(player) => player.view_angles = authoritative_view,
                PredictionMovement::NonPredicted(player) => {
                    player.view_angles = authoritative_view;
                    player.state.view_angles = snap.pmove.view_angles;
                    player.state.delta_angles = snap.pmove.delta_angles;
                }
            }
        }

        if replay_allowed {
            let replay_commands: Vec<_> = self.history.iter().cloned().collect();
            for mut replay in replay_commands {
                sanitize_walk_for_prediction(&mut replay.walk, snap.movement_locked);
                if teleport {
                    replay.walk.view_angles = replay_view_baseline(snap);
                }
                match &mut self.movement {
                    PredictionMovement::Walk(player) => {
                        player.events.clear();
                        player
                            .step_with_outcome(world, replay.walk, None)
                            .map_err(PredictionError::Step)?;
                        player.events.clear();
                    }
                    PredictionMovement::Noclip(player) => {
                        player
                            .step(PlayerCommand {
                                forward: replay.walk.forward,
                                right: replay.walk.right,
                                up: replay.walk.up,
                                view_angles: replay.walk.view_angles,
                            })
                            .map_err(PredictionError::Step)?;
                    }
                    PredictionMovement::NonPredicted(player) => {
                        player.view_angles = replay.walk.view_angles.normalize();
                    }
                }
                self.advance_inventory(replay.weapon);
            }
        }

        if teleport {
            match &mut self.movement {
                PredictionMovement::Walk(player) => {
                    player.view_angles = authoritative_view;
                    player.state.view_angles = snap.pmove.view_angles;
                    player.state.delta_angles = snap.pmove.delta_angles;
                }
                PredictionMovement::Noclip(player) => player.view_angles = authoritative_view,
                PredictionMovement::NonPredicted(player) => {
                    player.view_angles = authoritative_view;
                    player.state.view_angles = snap.pmove.view_angles;
                    player.state.delta_angles = snap.pmove.delta_angles;
                }
            }
        }

        let new_origin = self.origin();
        Ok(ReconcileResult {
            view_rewritten,
            error_dist: old_origin.distance(new_origin),
        })
    }

    /// Returns the oldest-to-newest newest-four command batch, suitable for the wire codec.
    pub fn usercmd_batch(&self) -> Option<UserCmdBatch> {
        let count = self.history.len().min(4);
        if count == 0 {
            return None;
        }
        let start = self.history.len() - count;
        Some(UserCmdBatch {
            cmds: self.history.iter().skip(start).cloned().collect(),
        })
    }

    /// Returns each retained command newer than `after` as one fresh wire command.
    ///
    /// The network scheduler prepends preceding commands from recent datagrams, forming an
    /// overlapping window without delaying fresh input.
    pub(crate) fn usercmd_batches_after(&self, after: Option<u32>) -> Vec<UserCmdBatch> {
        self.history
            .iter()
            .filter(|cmd| after.is_none_or(|sequence| sequence_is_newer(cmd.cmd_seq, sequence)))
            .cloned()
            .map(|cmd| UserCmdBatch { cmds: vec![cmd] })
            .collect()
    }

    /// Returns the current pmove state when movement is backed by one.
    ///
    /// Walking and non-predicted movement retain a pmove state; noclip does not.
    pub fn pmove_state(&self) -> Option<&PmoveState> {
        match &self.movement {
            PredictionMovement::Walk(player) => Some(&player.state),
            PredictionMovement::NonPredicted(player) => Some(&player.state),
            PredictionMovement::Noclip(_) => None,
        }
    }

    /// Returns the predicted weapon inventory, if authoritative inventory is available.
    pub fn inventory(&self) -> Option<&Inventory> {
        self.inventory.as_ref()
    }

    /// Returns the most recent sequence discarded from an incomplete replay history.
    pub fn replay_gap(&self) -> Option<u32> {
        self.replay_gap
    }

    /// Marks outbound coalescing as a replay gap through `sequence`.
    pub(crate) fn mark_replay_gap(&mut self, sequence: u32) {
        self.replay_gap = Some(match self.replay_gap {
            Some(previous) if !sequence_is_newer(sequence, previous) => previous,
            _ => sequence,
        });
    }

    /// Returns the current walking movement state, if this prediction is walking.
    pub fn walk_state(&self) -> Option<PmoveState> {
        match &self.movement {
            PredictionMovement::Walk(player) => Some(player.state),
            PredictionMovement::Noclip(_) | PredictionMovement::NonPredicted(_) => None,
        }
    }

    /// Reports whether the current movement implementation is walking.
    pub fn is_walking(&self) -> bool {
        matches!(self.movement, PredictionMovement::Walk(_))
    }

    /// Returns the current walking zoom timer, or zero outside walking movement.
    pub fn zoom_time(&self) -> i32 {
        match &self.movement {
            PredictionMovement::Walk(player) => player.state.stats.zoom_time,
            PredictionMovement::Noclip(_) | PredictionMovement::NonPredicted(_) => 0,
        }
    }

    /// Returns the predicted eye origin and public view angles.
    pub fn view(&self) -> ([f32; 3], [f32; 3]) {
        match &self.movement {
            PredictionMovement::Walk(player) => (
                player.eye_position().to_array(),
                player.view_angles.to_array(),
            ),
            PredictionMovement::Noclip(player) => {
                let mut eye = player.position;
                eye[2] += 30.0;
                (eye.to_array(), player.view_angles.to_array())
            }
            PredictionMovement::NonPredicted(player) => {
                let mut eye = player.state.origin;
                eye[2] += player.state.view_height;
                (eye.to_array(), player.view_angles.to_array())
            }
        }
    }

    /// Returns the predicted world-space velocity.
    pub fn velocity(&self) -> Vec3 {
        match &self.movement {
            PredictionMovement::Walk(player) => player.state.velocity,
            PredictionMovement::Noclip(_) => Vec3::ZERO,
            PredictionMovement::NonPredicted(player) => player.state.velocity,
        }
    }

    /// Returns the network-replicated role state.
    pub fn role(&self) -> RoleState {
        self.role
    }

    /// Returns the last authoritative teleport sequence used for reconciliation.
    pub(crate) fn teleport_seq(&self) -> u8 {
        self.teleport_seq
    }

    /// Applies a replicated role transition while preserving the current pose.
    pub fn set_role(&mut self, role: RoleState) {
        let _ = self.set_role_and_report_view_rewrite(role);
    }

    pub(crate) fn set_role_and_report_view_rewrite(&mut self, role: RoleState) -> bool {
        let view_rewritten = chase_target_changed(self.role, role);
        self.role = role;
        let policy = movement_policy(role, self.authoritative_noclip, &self.baseline_pmove);

        match policy {
            MovementPolicy::Walk => match &self.movement {
                PredictionMovement::Walk(_) => {}
                PredictionMovement::Noclip(noclip) => {
                    let position = noclip.position;
                    let view = noclip.view_angles;
                    let mut state = self.baseline_pmove;
                    state.origin = position;
                    state.view_angles = Vec3::from_array(view.to_entity().to_array());
                    self.movement = PredictionMovement::Walk(WalkPlayer {
                        state,
                        view_angles: view,
                        rules: qf_sim::movement::pmove::PmoveRules::default(),
                        events: Vec::new(),
                        ground_entity: None,
                        touched: Vec::new(),
                    });
                }
                PredictionMovement::NonPredicted(player) => {
                    let mut state = self.baseline_pmove;
                    state.origin = player.state.origin;
                    state.velocity = player.state.velocity;
                    state.view_height = player.state.view_height;
                    state.view_angles = player.state.view_angles;
                    state.delta_angles = player.state.delta_angles;
                    let view = player.view_angles;
                    self.movement = PredictionMovement::Walk(WalkPlayer {
                        state,
                        view_angles: view,
                        rules: qf_sim::movement::pmove::PmoveRules::default(),
                        events: Vec::new(),
                        ground_entity: None,
                        touched: Vec::new(),
                    });
                }
            },
            MovementPolicy::Noclip => match &self.movement {
                PredictionMovement::Noclip(_) => {}
                PredictionMovement::Walk(player) => {
                    self.movement = PredictionMovement::Noclip(NoclipPlayer {
                        position: player.state.origin,
                        view_angles: player.view_angles,
                    });
                }
                PredictionMovement::NonPredicted(player) => {
                    self.movement = PredictionMovement::Noclip(NoclipPlayer {
                        position: player.state.origin,
                        view_angles: player.view_angles,
                    });
                }
            },
            MovementPolicy::NonPredicted => match &self.movement {
                PredictionMovement::NonPredicted(_) => {}
                PredictionMovement::Walk(player) => {
                    let mut state = self.baseline_pmove;
                    state.origin = player.state.origin;
                    state.velocity = player.state.velocity;
                    state.view_height = player.state.view_height;
                    state.view_angles = player.state.view_angles;
                    state.delta_angles = player.state.delta_angles;
                    self.movement = PredictionMovement::NonPredicted(NonPredictedPlayer {
                        state,
                        view_angles: player.view_angles,
                    });
                }
                PredictionMovement::Noclip(noclip) => {
                    let mut state = self.baseline_pmove;
                    state.origin = noclip.position;
                    self.movement = PredictionMovement::NonPredicted(NonPredictedPlayer {
                        state,
                        view_angles: noclip.view_angles,
                    });
                }
            },
        }
        view_rewritten
    }

    /// Reports whether the current movement implementation is noclip/free-fly style.
    pub fn noclip(&self) -> bool {
        matches!(self.movement, PredictionMovement::Noclip(_))
    }

    /// Returns the predicted or authoritative world-space player origin.
    pub fn origin(&self) -> Vec3 {
        match &self.movement {
            PredictionMovement::Walk(player) => player.state.origin,
            PredictionMovement::Noclip(player) => player.position,
            PredictionMovement::NonPredicted(player) => player.state.origin,
        }
    }

    fn restore_noclip(&mut self, origin: Vec3, view: ViewAngles) {
        self.movement = PredictionMovement::Noclip(NoclipPlayer {
            position: origin,
            view_angles: view,
        });
    }

    fn restore_non_predicted(&mut self, state: PmoveState, view: ViewAngles) {
        self.movement = PredictionMovement::NonPredicted(NonPredictedPlayer {
            state,
            view_angles: view,
        });
    }

    fn restore_walk(&mut self, state: PmoveState, view: ViewAngles) {
        let (ground_entity, touched, rules) = match &self.movement {
            PredictionMovement::Walk(player) => {
                (player.ground_entity, player.touched.clone(), player.rules)
            }
            PredictionMovement::Noclip(_) | PredictionMovement::NonPredicted(_) => (
                None,
                Vec::new(),
                qf_sim::movement::pmove::PmoveRules::default(),
            ),
        };
        self.movement = PredictionMovement::Walk(WalkPlayer {
            state,
            view_angles: view,
            rules,
            events: Vec::new(),
            ground_entity,
            touched,
        });
    }

    fn advance_inventory(&mut self, mut input: PlayerInput) -> Option<WeaponId> {
        let RoleState::Playing {
            alive: true,
            can_shoot,
        } = self.role
        else {
            return None;
        };
        let inventory = self.inventory.as_mut()?;
        if !can_shoot {
            input.fire = false;
        }
        advance_shooter_weapon(
            inventory,
            &mut input,
            qf_sim::movement::player::TICK_DURATION.as_millis() as u32,
        )
    }

    fn validate_ack(&self, acked: u32) -> Result<(), PredictionError> {
        if let Some(latest) = self.latest_sent {
            if acked == latest {
                return Ok(());
            }
            if sequence_is_newer(acked, latest) {
                return Err(PredictionError::FutureAck);
            }
            if !sequence_is_newer(latest, acked) {
                // The 32-bit serial space is ambiguous only at the exact half-range boundary.
                return Err(PredictionError::InvalidSequence);
            }
        } else if acked != 0 {
            return Err(PredictionError::FutureAck);
        }

        if let Some(last) = self.last_acked
            && acked != last
            && !sequence_is_newer(last, acked)
            && !sequence_is_newer(acked, last)
        {
            return Err(PredictionError::InvalidSequence);
        }
        Ok(())
    }

    fn prune_ack(&mut self, acked: u32) {
        let effective = match self.last_acked {
            None => acked,
            Some(last) => {
                if acked == last {
                    last
                } else if sequence_is_newer(acked, last) {
                    acked
                } else {
                    last
                }
            }
        };
        self.last_acked = Some(effective);
        self.history
            .retain(|cmd| cmd.cmd_seq != effective && sequence_is_newer(cmd.cmd_seq, effective));
    }
}

fn replay_view_baseline(snap: &LocalPlayerSnap) -> ViewAngles {
    let authority_entity = snap.pmove.view_angles.to_array();
    let mut replay_entity = [0.0; 3];
    for index in 0..3 {
        let authority_short = angle_to_short(authority_entity[index]) as i16;
        let replay_short = authority_short.wrapping_sub(snap.pmove.delta_angles[index]);
        replay_entity[index] = short_to_angle(replay_short);
    }
    Angles::from_array(replay_entity).to_view()
}

fn snapshot_view(snap: &LocalPlayerSnap) -> ViewAngles {
    Angles::from_array(snap.pmove.view_angles.to_array()).to_view()
}

fn sanitize_walk_for_prediction(walk: &mut WalkCommand, movement_locked: bool) {
    if movement_locked {
        walk.up = walk.up.min(0.0);
        walk.special = false;
    }
}
fn movement_from_snapshot(
    snap: &LocalPlayerSnap,
    role: RoleState,
    view: ViewAngles,
) -> PredictionMovement {
    match movement_policy(role, snap.noclip, &snap.pmove) {
        MovementPolicy::Walk => PredictionMovement::Walk(WalkPlayer {
            state: snap.pmove,
            view_angles: view,
            rules: qf_sim::movement::pmove::PmoveRules::default(),
            events: Vec::new(),
            ground_entity: None,
            touched: Vec::new(),
        }),
        MovementPolicy::Noclip => PredictionMovement::Noclip(NoclipPlayer {
            position: snap.pmove.origin,
            view_angles: view,
        }),
        MovementPolicy::NonPredicted => PredictionMovement::NonPredicted(NonPredictedPlayer {
            state: snap.pmove,
            view_angles: view,
        }),
    }
}

fn movement_policy(role: RoleState, noclip: bool, pmove: &PmoveState) -> MovementPolicy {
    if matches!(role, RoleState::Playing { alive: false, .. })
        || matches!(
            pmove.pm_type,
            PmType::Freeze | PmType::Chasecam | PmType::Gib
        )
        || pmove.flags & PMF_NO_PREDICTION != 0
    {
        return MovementPolicy::NonPredicted;
    }

    if noclip
        || matches!(role, RoleState::Spectating(SpectatorMode::FreeFly))
        || (pmove.pm_type == PmType::Spectator
            && !matches!(role, RoleState::Spectating(SpectatorMode::Chase { .. })))
    {
        return MovementPolicy::Noclip;
    }

    if matches!(role, RoleState::Playing { alive: true, .. }) && pmove.pm_type == PmType::Normal {
        MovementPolicy::Walk
    } else {
        MovementPolicy::NonPredicted
    }
}

fn chase_target_changed(previous: RoleState, next: RoleState) -> bool {
    let RoleState::Spectating(SpectatorMode::Chase { target }) = next else {
        return false;
    };
    !matches!(
        previous,
        RoleState::Spectating(SpectatorMode::Chase {
            target: previous_target
        }) if previous_target == target
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::ViewAngles;
    use qf_sim::combat::{PlayerInput, Team};
    use qf_sim::movement::pmove::{PmTrace, PmoveStats};
    use qf_sim::movement::walk::WalkCommand;

    #[derive(Clone, Copy)]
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

    fn snap(origin: Vec3) -> LocalPlayerSnap {
        let mut pmove = PmoveState::new(origin);
        pmove.stats = PmoveStats {
            features: 0x1234,
            max_speed: 777,
            jump_speed: 444,
            dash_speed: 333,
            ..PmoveStats::default()
        };
        LocalPlayerSnap {
            pmove,
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 25,
            can_shoot: true,
            movement_locked: false,
            is_ready: false,
            can_ready: false,
            teleport_seq: 0,
            inventory: qf_protocol::InventoryWire::Absent,
        }
    }

    fn cmd(seq: u32, walk: WalkCommand) -> UserCmd {
        UserCmd {
            cmd_seq: seq,
            client_tick: seq,
            walk,
            weapon: PlayerInput::default(),
        }
    }

    fn close(a: f32, b: f32) -> bool {
        (a - b).abs() < 0.001
    }

    #[test]
    fn identical_server_client_walk_and_jump_converge() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(0.0, 0.0, 100.0));
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let mut server = WalkPlayer {
            state: initial.pmove,
            view_angles: ViewAngles::ZERO,
            rules: qf_sim::movement::pmove::PmoveRules::default(),
            events: Vec::new(),
            ground_entity: None,
            touched: Vec::new(),
        };

        for seq in 1..=25 {
            let walk = WalkCommand {
                forward: 1.0,
                up: if seq == 1 { 1.0 } else { 0.0 },
                view_angles: ViewAngles::ZERO,
                ..WalkCommand::default()
            };
            let tick = client.predict(&world, cmd(seq, walk)).unwrap();
            assert!(tick.record.is_some());
            server.step_with_outcome(&world, walk, None).unwrap();
            let predicted = client.walk_state().unwrap();
            assert_eq!(predicted.origin, server.state.origin);
            assert_eq!(predicted.velocity, server.state.velocity);
        }
    }

    #[test]
    fn mover_collision_world_matches_walk() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(0.0, 0.0, 100.0));
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let result = client.predict(
            &world,
            cmd(
                1,
                WalkCommand {
                    forward: 1.0,
                    ..WalkCommand::default()
                },
            ),
        );
        assert!(result.is_ok());
        assert!(client.walk_state().is_some());
    }

    #[test]
    fn replay_after_200ms_converges_and_has_no_replay_record() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(0.0, 0.0, 100.0));
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let mut server_state = initial.pmove;
        for seq in 1..=25 {
            let walk = WalkCommand {
                forward: 1.0,
                ..WalkCommand::default()
            };
            client.predict(&world, cmd(seq, walk)).unwrap();
            let mut server = WalkPlayer {
                state: server_state,
                view_angles: ViewAngles::ZERO,
                rules: qf_sim::movement::pmove::PmoveRules::default(),
                events: Vec::new(),
                ground_entity: None,
                touched: Vec::new(),
            };
            server.step_with_outcome(&world, walk, None).unwrap();
            server_state = server.state;
        }
        let mut authority = initial;
        authority.pmove = server_state;
        authority.teleport_seq = 0;
        let result = client
            .reconcile(
                &world,
                &authority,
                25,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(close(result.error_dist, 0.0));
        assert_eq!(client.history.len(), 0);
        let batch = client.usercmd_batch();
        assert!(batch.is_none());
    }

    #[test]
    fn reconcile_error_measures_head_divergence_not_expected_unacked_progress() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(0.0, 0.0, 100.0));
        let role = RoleState::Playing {
            alive: true,
            can_shoot: true,
        };
        let mut client = ClientPrediction::new(&initial, role);
        let first = WalkCommand {
            forward: 1.0,
            ..WalkCommand::default()
        };
        let second = WalkCommand {
            forward: 0.5,
            right: -0.25,
            ..WalkCommand::default()
        };
        client.predict(&world, cmd(1, first)).unwrap();
        client.predict(&world, cmd(2, second)).unwrap();
        let predicted_head = client.walk_state().unwrap();

        let mut server = WalkPlayer {
            state: initial.pmove,
            view_angles: ViewAngles::ZERO,
            rules: qf_sim::movement::pmove::PmoveRules::default(),
            events: Vec::new(),
            ground_entity: None,
            touched: Vec::new(),
        };
        server.step_with_outcome(&world, first, None).unwrap();
        let mut authoritative = initial.clone();
        authoritative.pmove = server.state;

        let result = client.reconcile(&world, &authoritative, 1, role).unwrap();
        assert_eq!(result.error_dist, 0.0);
        assert_eq!(client.walk_state(), Some(predicted_head));

        authoritative.pmove.origin.x += 1.0;
        let corrected = client.reconcile(&world, &authoritative, 1, role).unwrap();
        assert!(corrected.error_dist > 0.99);
    }
    #[test]
    fn serial_wrap_ack_and_old_duplicate_do_not_break_replay() {
        let world = OpenWorld;
        let initial = snap(Vec3::ZERO);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        client
            .predict(&world, cmd(u32::MAX - 1, WalkCommand::default()))
            .unwrap();
        client
            .predict(&world, cmd(u32::MAX, WalkCommand::default()))
            .unwrap();
        client
            .predict(&world, cmd(0, WalkCommand::default()))
            .unwrap();
        let batch = client.usercmd_batch().unwrap();
        assert_eq!(batch.cmds.len(), 3);
        assert_eq!(batch.cmds[0].cmd_seq, u32::MAX - 1);
        assert_eq!(batch.cmds[2].cmd_seq, 0);

        let mut authority = initial;
        authority.pmove.origin = client.origin();
        assert!(
            client
                .reconcile(
                    &world,
                    &authority,
                    u32::MAX - 1,
                    RoleState::Playing {
                        alive: true,
                        can_shoot: true
                    }
                )
                .is_ok()
        );
        assert!(
            client
                .reconcile(
                    &world,
                    &authority,
                    u32::MAX - 2,
                    RoleState::Playing {
                        alive: true,
                        can_shoot: true
                    }
                )
                .is_ok()
        );
        assert_eq!(client.history.len(), 2);
    }

    #[test]
    fn catch_up_batches_preserve_every_fresh_command_and_wrap_sequences() {
        let world = OpenWorld;
        let initial = snap(Vec3::ZERO);
        for (count, first_seq) in [(5_usize, 10_u32), (64, 100), (5, u32::MAX - 2)] {
            let mut client = ClientPrediction::new(
                &initial,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            );
            for index in 0..count {
                client
                    .predict(
                        &world,
                        cmd(first_seq.wrapping_add(index as u32), WalkCommand::default()),
                    )
                    .unwrap();
            }

            let batches = client.usercmd_batches_after(None);
            assert_eq!(
                batches.iter().map(|batch| batch.cmds.len()).sum::<usize>(),
                count
            );
            assert!(
                batches
                    .iter()
                    .all(|batch| (1..=4).contains(&batch.cmds.len()))
            );
            let actual: Vec<_> = batches
                .iter()
                .flat_map(|batch| batch.cmds.iter().map(|command| command.cmd_seq))
                .collect();
            let expected: Vec<_> = (0..count)
                .map(|index| first_seq.wrapping_add(index as u32))
                .collect();
            assert_eq!(actual, expected);

            let after = first_seq.wrapping_add(2);
            let remaining: Vec<_> = client
                .usercmd_batches_after(Some(after))
                .iter()
                .flat_map(|batch| batch.cmds.iter().map(|command| command.cmd_seq))
                .collect();
            assert_eq!(remaining, expected.into_iter().skip(3).collect::<Vec<_>>());
        }
    }

    #[test]
    fn history_overflow_is_bounded_and_marks_a_replay_gap() {
        let world = OpenWorld;
        let initial = snap(Vec3::ZERO);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        for seq in 0..PREDICTION_HISTORY_LIMIT as u32 {
            assert!(
                client
                    .predict(&world, cmd(seq + 1, WalkCommand::default()))
                    .is_ok()
            );
        }
        assert!(
            client
                .predict(
                    &world,
                    cmd(PREDICTION_HISTORY_LIMIT as u32 + 1, WalkCommand::default()),
                )
                .is_ok()
        );
        assert_eq!(client.history.len(), PREDICTION_HISTORY_LIMIT);
        assert_eq!(client.replay_gap(), Some(1));
    }

    #[test]
    fn shared_inventory_helper_matches_fresh_prediction_and_replay() {
        let world = OpenWorld;
        let mut inventory = Inventory::default();
        inventory.give_weapon(WeaponId::Gunblade, 0);
        inventory.give_weapon(WeaponId::Machinegun, 7);
        inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        let role = RoleState::Playing {
            alive: true,
            can_shoot: true,
        };
        let mut client = ClientPrediction::new(&initial, role);
        let command = cmd(1, WalkCommand::default());
        let mut expected = inventory.clone();
        let mut expected_input = PlayerInput {
            fire: false,
            select: Some(WeaponId::Machinegun),
            cycle: 0,
        };
        advance_shooter_weapon(&mut expected, &mut expected_input, 8);
        let mut command = command;
        command.weapon = PlayerInput {
            fire: false,
            select: Some(WeaponId::Machinegun),
            cycle: 0,
        };
        client.predict(&world, command).unwrap();
        assert_eq!(client.inventory(), Some(&expected));

        client.reconcile(&world, &initial, 0, role).unwrap();
        assert_eq!(client.inventory(), Some(&expected));
    }

    #[test]
    fn forbidden_fire_still_selects_and_absent_inventory_stays_absent() {
        let world = OpenWorld;
        let mut inventory = Inventory::default();
        inventory.give_weapon(WeaponId::Gunblade, 0);
        inventory.give_weapon(WeaponId::Machinegun, 3);
        inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        let role = RoleState::Playing {
            alive: true,
            can_shoot: false,
        };
        let mut client = ClientPrediction::new(&initial, role);
        let mut expected = inventory;
        let mut expected_input = PlayerInput {
            fire: false,
            select: Some(WeaponId::Machinegun),
            cycle: 0,
        };
        advance_shooter_weapon(&mut expected, &mut expected_input, 8);
        client
            .predict(
                &world,
                UserCmd {
                    cmd_seq: 1,
                    client_tick: 1,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput {
                        fire: true,
                        select: Some(WeaponId::Machinegun),
                        cycle: 0,
                    },
                },
            )
            .unwrap();
        assert_eq!(client.inventory(), Some(&expected));
        let absent = ClientPrediction::new(&snap(Vec3::ZERO), role);
        assert!(absent.inventory().is_none());
    }

    #[test]
    fn a_fresh_shot_uses_the_shared_helper_once() {
        let world = OpenWorld;
        let mut inventory = Inventory::default();
        inventory.give_weapon(WeaponId::Gunblade, 0);
        inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.inventory = qf_protocol::InventoryWire::Present(inventory);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let result = client
            .predict(
                &world,
                UserCmd {
                    cmd_seq: 1,
                    client_tick: 1,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput {
                        fire: true,
                        ..PlayerInput::default()
                    },
                },
            )
            .unwrap();
        assert_eq!(result.fired_weapon, Some(WeaponId::Gunblade));
        assert_eq!(
            client.inventory().unwrap().state(),
            qf_sim::combat::WeaponState::Firing
        );
    }

    #[test]
    fn dead_players_do_not_advance_or_fire_the_inventory() {
        let world = OpenWorld;
        let mut inventory = Inventory::default();
        inventory.give_weapon(WeaponId::Gunblade, 0);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.alive = false;
        initial.inventory = qf_protocol::InventoryWire::Present(inventory.clone());
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: false,
                can_shoot: false,
            },
        );
        let tick = client
            .predict(
                &world,
                UserCmd {
                    cmd_seq: 1,
                    client_tick: 1,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput {
                        fire: true,
                        ..PlayerInput::default()
                    },
                },
            )
            .unwrap();
        assert_eq!(tick.fired_weapon, None);
        assert_eq!(client.inventory(), Some(&inventory));
    }

    #[test]
    fn infinite_ammo_and_dry_fire_follow_shared_helper_semantics() {
        let world = OpenWorld;
        let mut free = Inventory::default();
        free.give_weapon(WeaponId::Machinegun, 0);
        free.set_infinite_ammo(true);
        free.tick(WeaponId::Machinegun.def().switch_up_ms);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.inventory = qf_protocol::InventoryWire::Present(free.clone());
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let tick = client
            .predict(
                &world,
                UserCmd {
                    cmd_seq: 1,
                    client_tick: 1,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput {
                        fire: true,
                        ..PlayerInput::default()
                    },
                },
            )
            .unwrap();
        assert_eq!(tick.fired_weapon, Some(WeaponId::Machinegun));
        assert_eq!(client.inventory().unwrap().ammo(WeaponId::Machinegun), 0);

        let mut dry = Inventory::default();
        dry.give_weapon(WeaponId::Gunblade, 0);
        dry.give_weapon(WeaponId::Machinegun, 0);
        dry.request_select(WeaponId::Machinegun);
        dry.tick(WeaponId::Gunblade.def().switch_down_ms + WeaponId::Machinegun.def().switch_up_ms);
        let mut initial = snap(Vec3::new(0.0, 0.0, 100.0));
        initial.inventory = qf_protocol::InventoryWire::Present(dry.clone());
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let mut expected = dry.clone();
        let mut expected_input = PlayerInput {
            fire: true,
            ..PlayerInput::default()
        };
        let expected_fired = advance_shooter_weapon(&mut expected, &mut expected_input, 8);
        let tick = client
            .predict(
                &world,
                UserCmd {
                    cmd_seq: 1,
                    client_tick: 1,
                    walk: WalkCommand::default(),
                    weapon: PlayerInput {
                        fire: true,
                        ..PlayerInput::default()
                    },
                },
            )
            .unwrap();
        assert_eq!(tick.fired_weapon, expected_fired);
        assert_eq!(client.inventory(), Some(&expected));
    }

    #[test]
    fn replay_gap_rebases_until_the_discarded_sequence_is_acknowledged() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(0.0, 0.0, 100.0));
        let role = RoleState::Playing {
            alive: true,
            can_shoot: true,
        };
        let mut client = ClientPrediction::new(&initial, role);
        for seq in 1..=PREDICTION_HISTORY_LIMIT as u32 + 1 {
            client
                .predict(&world, cmd(seq, WalkCommand::default()))
                .unwrap();
        }
        assert_eq!(client.replay_gap(), Some(1));
        client.reconcile(&world, &initial, 0, role).unwrap();
        assert_eq!(client.replay_gap(), Some(1));
        client.reconcile(&world, &initial, 1, role).unwrap();
        assert_eq!(client.replay_gap(), None);
    }

    #[test]
    fn future_ack_and_repeated_old_ack_are_distinct() {
        let world = OpenWorld;
        let initial = snap(Vec3::ZERO);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        client
            .predict(&world, cmd(10, WalkCommand::default()))
            .unwrap();
        let authority = initial;
        assert!(matches!(
            client.reconcile(
                &world,
                &authority,
                11,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true
                }
            ),
            Err(PredictionError::FutureAck)
        ));
        assert!(
            client
                .reconcile(
                    &world,
                    &authority,
                    10,
                    RoleState::Playing {
                        alive: true,
                        can_shoot: true
                    }
                )
                .is_ok()
        );
        assert!(
            client
                .reconcile(
                    &world,
                    &authority,
                    9,
                    RoleState::Playing {
                        alive: true,
                        can_shoot: true
                    }
                )
                .is_ok()
        );
    }

    #[test]
    fn spectate_dead_and_noclip_mode_transitions() {
        let world = OpenWorld;
        let initial = snap(Vec3::new(1.0, 2.0, 3.0));
        let mut client =
            ClientPrediction::new(&initial, RoleState::Spectating(SpectatorMode::FreeFly));
        assert!(client.noclip());

        let origin = client.origin();
        client
            .predict(
                &world,
                cmd(
                    1,
                    WalkCommand {
                        forward: 1.0,
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert!(client.noclip());
        assert_ne!(client.origin(), origin);

        client.set_role(RoleState::Playing {
            alive: true,
            can_shoot: true,
        });
        assert!(!client.noclip());
        let normal_origin = client.origin();
        client
            .predict(
                &world,
                cmd(
                    2,
                    WalkCommand {
                        forward: 1.0,
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert!(client.walk_state().is_some());
        assert_ne!(client.origin(), normal_origin);

        client.set_role(RoleState::Playing {
            alive: false,
            can_shoot: false,
        });
        assert!(!client.noclip());
        let dead_origin = client.origin();
        let dead_velocity = client.velocity();
        client
            .predict(
                &world,
                cmd(
                    3,
                    WalkCommand {
                        forward: 1.0,
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert_eq!(client.origin(), dead_origin);
        assert_eq!(client.velocity(), dead_velocity);

        let mut noclip_snap = initial.clone();
        noclip_snap.noclip = true;
        client
            .reconcile(
                &world,
                &noclip_snap,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(client.noclip());

        for seq in 4..7 {
            client.set_role(RoleState::Playing {
                alive: true,
                can_shoot: true,
            });
            assert!(client.noclip());
            client
                .predict(
                    &world,
                    cmd(
                        seq,
                        WalkCommand {
                            forward: 1.0,
                            up: 1.0,
                            ..WalkCommand::default()
                        },
                    ),
                )
                .unwrap();
            assert!(client.noclip());
        }

        let mut frozen_snap = initial.clone();
        frozen_snap.pmove.pm_type = PmType::Freeze;
        client
            .reconcile(
                &world,
                &frozen_snap,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(!client.noclip());
        let frozen_origin = client.origin();
        client
            .predict(
                &world,
                cmd(
                    7,
                    WalkCommand {
                        forward: 1.0,
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert_eq!(client.origin(), frozen_origin);

        let mut spectator_snap = initial;
        spectator_snap.pmove.pm_type = PmType::Spectator;
        client
            .reconcile(
                &world,
                &spectator_snap,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(client.noclip());

        client.set_role(RoleState::Spectating(SpectatorMode::Chase { target: 7 }));
        assert!(!client.noclip());

        client.set_role(RoleState::Spectating(SpectatorMode::FreeFly));
        assert!(client.noclip());

        let mut normal_snap = spectator_snap;
        normal_snap.noclip = false;
        normal_snap.pmove.pm_type = PmType::Normal;
        client
            .reconcile(
                &world,
                &normal_snap,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(!client.noclip());
        assert!(client.walk_state().is_some());
        let walking_again_origin = client.origin();
        client
            .predict(
                &world,
                cmd(
                    8,
                    WalkCommand {
                        forward: 1.0,
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert!(client.walk_state().is_some());
        assert_ne!(client.origin(), walking_again_origin);
    }

    #[test]
    fn authoritative_nonpredicted_states_do_not_move_or_replay() {
        let world = OpenWorld;

        for pm_type in [
            PmType::Freeze,
            PmType::Chasecam,
            PmType::Gib,
            PmType::Normal,
        ] {
            let mut initial = snap(Vec3::new(10.0, 20.0, 30.0));
            initial.pmove.pm_type = pm_type;
            initial.pmove.velocity = Vec3::new(11.0, 12.0, 13.0);
            initial.pmove.view_height = 17.0;
            if pm_type == PmType::Normal {
                initial.pmove.flags = PMF_NO_PREDICTION;
            } else {
                initial.pmove.flags = 0;
            }

            let role = RoleState::Playing {
                alive: true,
                can_shoot: true,
            };
            let mut client = ClientPrediction::new(&initial, role);
            assert!(!client.noclip());
            assert!(client.walk_state().is_none());
            assert_eq!(client.origin(), initial.pmove.origin);
            assert_eq!(client.velocity(), initial.pmove.velocity);

            let result = client
                .predict(
                    &world,
                    cmd(
                        1,
                        WalkCommand {
                            forward: 1.0,
                            up: 1.0,
                            ..WalkCommand::default()
                        },
                    ),
                )
                .unwrap();
            assert!(result.movement.is_empty());
            assert!(result.record.is_none());
            assert_eq!(client.origin(), initial.pmove.origin);
            assert_eq!(client.velocity(), initial.pmove.velocity);

            let mut authority = initial;
            authority.pmove.origin = Vec3::new(100.0, -200.0, 300.0);
            authority.pmove.velocity = Vec3::new(-7.0, -8.0, -9.0);
            authority.pmove.view_height = 23.0;
            authority.pmove.view_angles = Vec3::new(5.0, 6.0, 7.0);
            authority.pmove.delta_angles = [11, -12, 13];
            authority.pmove.stats.features = 0x5a5a;
            authority.teleport_seq = 1;

            client.reconcile(&world, &authority, 0, role).unwrap();

            assert!(!client.noclip());
            assert!(client.walk_state().is_none());
            assert_eq!(client.origin(), authority.pmove.origin);
            assert_eq!(client.velocity(), authority.pmove.velocity);
            assert_eq!(
                client.view().0,
                (authority.pmove.origin + Vec3::new(0.0, 0.0, authority.pmove.view_height))
                    .to_array()
            );

            match &client.movement {
                PredictionMovement::NonPredicted(player) => {
                    assert_eq!(player.state.origin, authority.pmove.origin);
                    assert_eq!(player.state.velocity, authority.pmove.velocity);
                    assert_eq!(player.state.view_height, authority.pmove.view_height);
                    assert_eq!(player.state.pm_type, authority.pmove.pm_type);
                    assert_eq!(player.state.flags, authority.pmove.flags);
                    assert_eq!(player.state.stats, authority.pmove.stats);
                }
                _ => panic!("expected non-predicted movement policy"),
            }
        }
    }
    #[test]
    fn chase_target_switch_is_the_only_role_change_that_rewrites_view() {
        let initial = snap(Vec3::ZERO);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        let first = RoleState::Spectating(SpectatorMode::Chase { target: 2 });
        assert!(client.set_role_and_report_view_rewrite(first));
        assert!(!client.set_role_and_report_view_rewrite(first));
        assert!(
            client.set_role_and_report_view_rewrite(RoleState::Spectating(SpectatorMode::Chase {
                target: 3
            }))
        );
        assert!(
            !client.set_role_and_report_view_rewrite(RoleState::Spectating(SpectatorMode::FreeFly))
        );
    }

    #[test]
    fn delayed_authoritative_angles_do_not_rewrite_view_and_fresh_input_applies() {
        let world = OpenWorld;
        let mut initial = snap(Vec3::ZERO);
        initial.pmove.view_angles = Vec3::ZERO;
        let role = RoleState::Playing {
            alive: true,
            can_shoot: true,
        };
        let mut client = ClientPrediction::new(&initial, role);
        let mut authority = initial;
        authority.pmove.view_angles = Vec3::new(0.0, 90.0, 0.0);
        let result = client.reconcile(&world, &authority, 0, role).unwrap();
        assert!(!result.view_rewritten);
        assert_eq!(client.view().1, snapshot_view(&authority).to_array());

        let fresh_mouse = ViewAngles::new(5.0, 45.0, 0.0);
        client
            .predict(
                &world,
                cmd(
                    1,
                    WalkCommand {
                        view_angles: fresh_mouse,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert_eq!(client.view().1, fresh_mouse.to_array());
    }

    #[test]
    fn teleport_adopts_authoritative_view_and_rewrites_replay() {
        let world = OpenWorld;
        let mut initial = snap(Vec3::ZERO);
        initial.pmove.view_angles = Vec3::new(-10.0, 0.0, 0.0);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        client
            .predict(
                &world,
                cmd(
                    1,
                    WalkCommand {
                        view_angles: ViewAngles::new(10.0, 90.0, 0.0),
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();

        let mut authority = initial;
        authority.pmove.origin = Vec3::new(100.0, 0.0, 100.0);
        authority.pmove.view_angles = Vec3::new(20.0, 0.0, 0.0);
        authority.pmove.delta_angles = [123, -456, 789];
        authority.teleport_seq = 1;

        let result = client
            .reconcile(
                &world,
                &authority,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert!(result.view_rewritten);
        assert_eq!(client.view().1, ViewAngles::new(-20.0, 0.0, 0.0).to_array());
        assert_eq!(
            client.walk_state().unwrap().delta_angles,
            authority.pmove.delta_angles
        );
    }

    #[test]
    fn movement_lock_sanitizes_fresh_and_replayed_noclip_commands() {
        let world = OpenWorld;
        let mut locked = snap(Vec3::ZERO);
        locked.noclip = true;
        locked.movement_locked = true;
        let mut client = ClientPrediction::new(
            &locked,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        client
            .predict(
                &world,
                cmd(
                    1,
                    WalkCommand {
                        up: 1.0,
                        special: true,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        assert_eq!(client.origin(), Vec3::ZERO);
        let retained = client.usercmd_batch().unwrap();
        assert_eq!(retained.cmds[0].walk.up, 0.0);
        assert!(!retained.cmds[0].walk.special);

        let mut unlocked = snap(Vec3::ZERO);
        unlocked.noclip = true;
        let mut replay = ClientPrediction::new(
            &unlocked,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        replay
            .predict(
                &world,
                cmd(
                    1,
                    WalkCommand {
                        up: 1.0,
                        ..WalkCommand::default()
                    },
                ),
            )
            .unwrap();
        locked.teleport_seq = unlocked.teleport_seq;
        replay
            .reconcile(
                &world,
                &locked,
                0,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert_eq!(replay.origin(), Vec3::ZERO);
    }
    #[test]
    fn locked_stats_survive_reconciliation_and_ticks() {
        let world = OpenWorld;
        let initial = snap(Vec3::ZERO);
        let mut client = ClientPrediction::new(
            &initial,
            RoleState::Playing {
                alive: true,
                can_shoot: true,
            },
        );
        client
            .predict(&world, cmd(1, WalkCommand::default()))
            .unwrap();
        let authority = initial;
        client
            .reconcile(
                &world,
                &authority,
                1,
                RoleState::Playing {
                    alive: true,
                    can_shoot: true,
                },
            )
            .unwrap();
        assert_eq!(
            client.walk_state().unwrap().stats.features,
            authority.pmove.stats.features
        );
        assert_eq!(
            client.walk_state().unwrap().stats.max_speed,
            authority.pmove.stats.max_speed
        );
    }
}
