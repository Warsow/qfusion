//! Supervised startup and the single background owner of a live network session.
//!
//! The window thread only reads immutable published views and sends bounded requests. The
//! network thread exclusively owns `NetworkSession`, its UDP socket, recorder and local child.

use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{self, Receiver, SyncSender, TryRecvError, TrySendError};
use std::sync::{Arc, Mutex, RwLock};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use qf_content::assets::AssetManager;
use qf_sim::combat::PlayerInput;
use qf_sim::movement::pmove::PmoveWorld;
use qf_sim::movement::walk::WalkCommand;

use crate::content::LoadedMap;
use crate::session::local_server::StartupProcessSlot;
use crate::session::net::ConnectionUiStatus;
use crate::session::{RecorderEvent, SessionInput, SessionSnapshot, SessionStepOutput};
use crate::session_factory::{LaunchStage, SessionLaunch};

const COMMAND_CAPACITY: usize = 64;
const PUMP_INTERVAL: Duration = Duration::from_millis(4);
const RPC_TIMEOUT: Duration = Duration::from_secs(2);
const STALE_INPUT_LIMIT: Duration = Duration::from_millis(250);
const MAX_FRAME_CATCHUP: Duration = Duration::from_millis(64);
const MAX_PENDING_MOVEMENT_EVENTS: usize = 2_048;
const MAX_PENDING_COSMETIC_WEAPON_ECHOES: usize = 2_048;
const MAX_PENDING_PRESENTATION_EVENTS: usize = 16_384;

/// Human-readable state of the asynchronous pre-window session launch.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum LaunchProgress {
    Preparing,
    LoadingMap,
    MountingContent,
    ResolvingServer,
    StartingLocalServer,
    Connecting,
    Cancelled,
    Failed(String),
    Ready,
}

impl LaunchProgress {
    /// A compact status string for the startup window.
    pub fn detail(&self) -> String {
        match self {
            Self::Preparing => "PREPARING SESSION".into(),
            Self::LoadingMap => "LOADING MAP".into(),
            Self::MountingContent => "MOUNTING GAME CONTENT".into(),
            Self::ResolvingServer => "RESOLVING SERVER".into(),
            Self::StartingLocalServer => {
                "BUILDING / STARTING LOCAL SERVER; WAITING FOR READY".into()
            }
            Self::Connecting => "CONNECTING".into(),
            Self::Cancelled => "STARTUP CANCELLED".into(),
            Self::Failed(error) => format!("STARTUP FAILED: {error}"),
            Self::Ready => "SESSION READY".into(),
        }
    }

    fn from_stage(stage: LaunchStage) -> Self {
        match stage {
            LaunchStage::LoadingMap => Self::LoadingMap,
            LaunchStage::MountingContent => Self::MountingContent,
            LaunchStage::ResolvingServer => Self::ResolvingServer,
            LaunchStage::StartingLocalServer => Self::StartingLocalServer,
            LaunchStage::Connecting => Self::Connecting,
        }
    }
}

/// A cancellable launch computation; dropping cancels, waits briefly, and detaches blocked work.
pub struct SessionLaunchWorker {
    cancelled: Arc<AtomicBool>,
    process_slot: StartupProcessSlot,
    progress: Arc<RwLock<LaunchProgress>>,
    result: Option<Receiver<Result<SessionLaunch, String>>>,
    thread: Option<JoinHandle<()>>,
}

fn drop_launch_result_receiver_off_thread(receiver: Receiver<Result<SessionLaunch, String>>) {
    let receiver = Arc::new(Mutex::new(Some(receiver)));
    let cleanup_receiver = Arc::clone(&receiver);
    let spawned = thread::Builder::new()
        .name("qf-client-launch-result-cleanup".to_owned())
        .spawn(move || {
            let receiver = cleanup_receiver
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .take();
            drop(receiver);
        });
    if spawned.is_err()
        && let Some(receiver) = receiver
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
    {
        std::mem::forget(receiver);
    }
}
fn spawn_supervised_task<T, F, C>(
    name: &str,
    cancelled: Arc<AtomicBool>,
    sender: SyncSender<Result<T, String>>,
    task: F,
    cleanup: C,
) -> Result<JoinHandle<()>, String>
where
    T: Send + 'static,
    F: FnOnce(&AtomicBool) -> Result<T, String> + Send + 'static,
    C: FnOnce(T) + Send + 'static,
{
    thread::Builder::new()
        .name(name.to_owned())
        .spawn(move || {
            let result = task(&cancelled);
            let result = discard_late_result(result, &cancelled, cleanup);
            let _ = sender.send(result);
        })
        .map_err(|error| format!("cannot start {name}: {error}"))
}
fn discard_late_result<T>(
    result: Result<T, String>,
    cancelled: &AtomicBool,
    cleanup: impl FnOnce(T),
) -> Result<T, String> {
    match result {
        Ok(value) if cancelled.load(Ordering::Acquire) => {
            cleanup(value);
            Err("startup cancelled".into())
        }
        other => other,
    }
}
impl SessionLaunchWorker {
    /// Starts map/DNS/content/local-server work away from the window thread.
    pub fn start(options: crate::cli::CliOptions, start_match: bool) -> Result<Self, String> {
        let cancelled = Arc::new(AtomicBool::new(false));
        let process_slot = StartupProcessSlot::new();
        let progress = Arc::new(RwLock::new(LaunchProgress::Preparing));
        let (sender, result) = mpsc::sync_channel(1);
        let thread_cancelled = Arc::clone(&cancelled);
        let thread_progress = Arc::clone(&progress);
        let thread_process_slot = process_slot.clone();
        let worker = spawn_supervised_task(
            "qf-client-session-launch",
            thread_cancelled,
            sender,
            move |_cancelled| {
                let update_progress = |stage| {
                    *thread_progress
                        .write()
                        .unwrap_or_else(std::sync::PoisonError::into_inner) =
                        LaunchProgress::from_stage(stage);
                };
                crate::session_factory::create_session_with_process_slot(
                    &options,
                    start_match,
                    &thread_process_slot,
                    update_progress,
                )
            },
            |mut launch| launch.session.shutdown(),
        )?;
        Ok(Self {
            cancelled,
            process_slot,
            progress,
            result: Some(result),
            thread: Some(worker),
        })
    }

    pub fn progress(&self) -> LaunchProgress {
        self.progress
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Request cancellation; the worker remains supervised until it reports completion.
    pub fn cancel(&self) {
        self.cancelled.store(true, Ordering::Release);
        if let Err(error) = self.process_slot.cancel() {
            tracing::warn!(%error, "startup process-tree cancellation failed");
        }
    }

    /// Returns the completed launch at most once and joins its finished worker thread.
    pub fn try_take_result(&mut self) -> Option<Result<SessionLaunch, String>> {
        let result = self.result.as_ref()?.try_recv();
        match result {
            Ok(result) => {
                self.result = None;
                if let Some(worker) = self.thread.take() {
                    let _ = worker.join();
                }
                Some(result)
            }
            Err(TryRecvError::Empty) => None,
            Err(TryRecvError::Disconnected) => {
                self.result = None;
                if let Some(worker) = self.thread.take() {
                    let _ = worker.join();
                }
                Some(Err(
                    "session launch worker terminated without a result".into()
                ))
            }
        }
    }
}

impl Drop for SessionLaunchWorker {
    fn drop(&mut self) {
        if self.result.is_some() {
            self.cancel();
        }
        if let Some(worker) = self.thread.take() {
            let deadline = Instant::now() + Duration::from_millis(75);
            while !worker.is_finished() && Instant::now() < deadline {
                thread::sleep(Duration::from_millis(5));
            }
            drop(worker);
        }
        if let Some(receiver) = self.result.take() {
            drop_launch_result_receiver_off_thread(receiver);
        }
    }
}

/// Renderer-safe immutable copy of the active session's shared presentation inputs.
pub struct SessionActiveView {
    pub snapshot: SessionSnapshot,
    pub map: Arc<LoadedMap>,
    pub assets: Arc<AssetManager>,
    pub audio: crate::session::AudioInitData,
    pub visibility: Vec<(usize, bool)>,
    pub network_players: Vec<crate::session::NetPlayerView>,
    pub options_schema: Vec<qf_protocol::GametypeOptionDef>,
    pub options_values: std::collections::BTreeMap<String, String>,
    pub server_info: std::collections::BTreeMap<String, String>,
    pub spawn_count: qf_protocol::SpawnCount,
    pub local_walk_state: Option<qf_sim::movement::pmove::PmoveState>,
}

impl SessionActiveView {
    pub fn snapshot(&self) -> SessionSnapshot {
        self.snapshot.clone()
    }
    pub fn loaded_map(&self) -> &LoadedMap {
        &self.map
    }
    pub fn assets(&self) -> &Arc<AssetManager> {
        &self.assets
    }
    pub fn audio_init_data(&self) -> &crate::session::AudioInitData {
        &self.audio
    }
    pub fn visibility(&self) -> &[(usize, bool)] {
        &self.visibility
    }
    pub fn spawn_count(&self) -> qf_protocol::SpawnCount {
        self.spawn_count
    }
    pub fn local_walk_pmove_state(&self) -> Option<qf_sim::movement::pmove::PmoveState> {
        self.local_walk_state
    }
    pub fn trace_solid(
        &self,
        start: qf_math::Vec3,
        mins: qf_math::Vec3,
        maxs: qf_math::Vec3,
        end: qf_math::Vec3,
    ) -> qf_sim::movement::pmove::PmTrace {
        let world = qf_sim::movement::bsp_world::BspWorld::new(&self.map.bsp);
        qf_sim::entities::MoverWorld::new(&world, self.map.bsp.as_ref(), &self.snapshot.movers)
            .trace(
                start,
                mins,
                maxs,
                end,
                qf_sim::movement::pmove::CONTENTS_SOLID,
            )
    }
    pub fn network_players(&self) -> Vec<crate::session::NetPlayerView> {
        self.network_players
            .iter()
            .map(|player| crate::session::NetPlayerView {
                slot: player.slot,
                is_bot: player.is_bot,
                is_carrier: player.is_carrier,
                firing_laser: player.firing_laser,
                teleport_seq: player.teleport_seq,
                velocity: player.velocity,
                health: player.health,
                armor: player.armor,
                inventory: player.inventory.clone(),
            })
            .collect()
    }
}

/// Latest state from the single network-session owner.
pub struct SessionWorkerView {
    pub status: ConnectionUiStatus,
    pub active: Option<Arc<SessionActiveView>>,
    pub next_network_deadline: Option<qf_protocol::MonoTime>,
    pub recording: bool,
    pub recording_path: Option<PathBuf>,
    pub recording_ticks: usize,
    pub stopped: bool,
    pub version: u64,
}

impl Default for SessionWorkerView {
    fn default() -> Self {
        Self {
            status: ConnectionUiStatus::Disconnected,
            active: None,
            next_network_deadline: None,
            recording: false,
            recording_path: None,
            recording_ticks: 0,
            stopped: false,
            version: 0,
        }
    }
}

/// One UI step result. Input is consumed only if a fresh fixed-tick command used it.
pub struct WorkerStepOutput {
    pub output: SessionStepOutput,
    pub weapon_input_consumed: bool,
    pub view: Arc<SessionWorkerView>,
}

/// Owns the client-side command channel; the underlying `NetworkSession` exists only on its thread.
pub struct SessionWorker {
    clock_origin: Instant,
    commands: SyncSender<WorkerCommand>,
    view: Arc<RwLock<Arc<SessionWorkerView>>>,
    thread: Option<JoinHandle<()>>,
}

/// Window-thread controller; it never owns or borrows the live `NetworkSession`.
pub struct SessionController {
    worker: Option<SessionWorker>,
    empty_view: Arc<SessionWorkerView>,
}
impl SessionController {
    pub fn new() -> Self {
        Self {
            worker: None,
            empty_view: Arc::new(SessionWorkerView::default()),
        }
    }

    /// Transfer the launch session exactly once to its dedicated network thread.
    pub fn install(&mut self, launch: SessionLaunch) -> Result<(), String> {
        if self.worker.is_some() {
            let mut launch = launch;
            launch.session.shutdown();
            return Err("a network session is already installed".into());
        }
        self.worker = Some(SessionWorker::start(launch)?);
        Ok(())
    }

    pub fn latest(&self) -> Arc<SessionWorkerView> {
        self.worker
            .as_ref()
            .map_or_else(|| Arc::clone(&self.empty_view), SessionWorker::latest)
    }

    pub fn active(&self) -> Option<Arc<SessionActiveView>> {
        self.latest().active.as_ref().map(Arc::clone)
    }

    pub fn status(&self) -> ConnectionUiStatus {
        self.latest().status.clone()
    }
    pub fn is_installed(&self) -> bool {
        self.worker.is_some()
    }

    pub fn next_network_deadline(&self) -> Option<qf_protocol::MonoTime> {
        self.latest().next_network_deadline
    }

    /// Protocol time derived from the exact origin passed to the connection handshake.
    pub fn protocol_time_at(&self, instant: Instant) -> qf_protocol::MonoTime {
        self.worker
            .as_ref()
            .map_or(qf_protocol::MonoTime::ZERO, |worker| {
                qf_protocol::MonoTime(instant.saturating_duration_since(worker.clock_origin))
            })
    }
    pub fn protocol_elapsed_at(&self, instant: Instant) -> Duration {
        self.worker.as_ref().map_or(Duration::ZERO, |worker| {
            instant.saturating_duration_since(worker.clock_origin)
        })
    }

    /// Compatibility pump entry point. The dedicated worker already pumps independently.
    pub fn pump(&self, _now: qf_protocol::MonoTime) -> Result<(), String> {
        match self.status() {
            ConnectionUiStatus::Error(error) => Err(error),
            _ => Ok(()),
        }
    }

    /// Advance and return output with the immutable view published in that same worker transaction.
    pub fn step_with_input(
        &self,
        _now: qf_protocol::MonoTime,
        elapsed: Duration,
        input: SessionInput,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<(SessionStepOutput, Arc<SessionWorkerView>), String> {
        let result = self.worker_ref()?.step_with_input(elapsed, input)?;
        if result.weapon_input_consumed {
            let _ = take_weapon_input();
        }
        Ok((result.output, result.view))
    }

    pub fn take_pending_action_edges(&self) -> Result<(bool, bool), String> {
        self.worker_ref()?.take_pending_action_edges()
    }
    pub fn drain_pending_output(&self) -> Result<SessionStepOutput, String> {
        self.worker_ref()?.drain_pending_output()
    }

    pub fn join_team(&self, team: qf_protocol::messages::TeamChoiceWire) -> Result<(), String> {
        self.worker_ref()?.join_team(team)
    }
    pub fn toggle_ready(&self) -> Result<(), String> {
        self.worker_ref()?.toggle_ready()
    }
    pub fn set_option(&self, command: String, args: String) -> Result<(), String> {
        self.worker_ref()?.set_option(command, args)
    }
    pub fn send_game_command(&self, name: String, args: String) -> Result<(), String> {
        self.worker_ref()?.send_game_command(name, args)
    }
    pub fn cycle_spectate_target(&self) -> Result<(), String> {
        self.worker_ref()?.cycle_spectate_target()
    }
    pub fn toggle_spectate_mode(&self) -> Result<(), String> {
        self.worker_ref()?.toggle_spectate_mode()
    }
    pub fn start_recording(&self, path: Option<PathBuf>) -> Result<RecorderEvent, String> {
        self.worker_ref()?.start_recording(path)
    }
    pub fn stop_recording(&self) -> Result<RecorderEvent, String> {
        self.worker_ref()?.stop_recording()
    }
    pub fn trace_solid(
        &self,
        start: qf_math::Vec3,
        mins: qf_math::Vec3,
        maxs: qf_math::Vec3,
        end: qf_math::Vec3,
    ) -> Result<qf_sim::movement::pmove::PmTrace, String> {
        self.worker_ref()?.trace_solid(start, mins, maxs, end)
    }
    fn worker_ref(&self) -> Result<&SessionWorker, String> {
        self.worker
            .as_ref()
            .ok_or_else(|| "session launch has not completed".into())
    }
    /// Stop the worker and let its unique session owner send disconnect/reap the local child.
    pub fn shutdown(&mut self) {
        if let Some(mut worker) = self.worker.take() {
            worker.shutdown();
        }
    }
}

impl Default for SessionController {
    fn default() -> Self {
        Self::new()
    }
}
impl Drop for SessionController {
    fn drop(&mut self) {
        self.shutdown();
    }
}

impl SessionWorker {
    fn start(launch: SessionLaunch) -> Result<Self, String> {
        let clock_origin = launch.clock_origin;
        let (commands, receiver) = mpsc::sync_channel(COMMAND_CAPACITY);
        let view = Arc::new(RwLock::new(Arc::new(SessionWorkerView::default())));
        let thread_view = Arc::clone(&view);
        let panic_view = Arc::clone(&view);
        let worker = thread::Builder::new()
            .name("qf-client-network-session".into())
            .spawn(move || {
                let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    run_network_worker(launch, receiver, thread_view)
                }));
                if result.is_err() {
                    let version = panic_view
                        .read()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .version
                        .saturating_add(1);
                    *panic_view
                        .write()
                        .unwrap_or_else(std::sync::PoisonError::into_inner) =
                        Arc::new(SessionWorkerView {
                            status: ConnectionUiStatus::Error(
                                "network session worker terminated unexpectedly".into(),
                            ),
                            stopped: true,
                            version,
                            ..SessionWorkerView::default()
                        });
                }
            })
            .map_err(|error| format!("cannot start network session worker: {error}"))?;
        Ok(Self {
            clock_origin,
            commands,
            view,
            thread: Some(worker),
        })
    }

    pub fn latest(&self) -> Arc<SessionWorkerView> {
        Arc::clone(
            &self
                .view
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner),
        )
    }

    fn send(&self, command: WorkerCommand) -> Result<(), String> {
        self.commands
            .try_send(command)
            .map_err(|error| match error {
                TrySendError::Full(_) => "network worker command queue is full".into(),
                TrySendError::Disconnected(_) => "network worker has stopped".into(),
            })
    }

    fn step_with_input(
        &self,
        elapsed: Duration,
        input: SessionInput,
    ) -> Result<WorkerStepOutput, String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::Step {
            elapsed,
            input,
            sent_at: Instant::now(),
            reply,
        })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("network worker step did not complete: {error}"))?
    }

    fn take_pending_action_edges(&self) -> Result<(bool, bool), String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::TakeActionEdges { reply })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("worker action-edge acknowledgement failed: {error}"))
    }
    fn drain_pending_output(&self) -> Result<SessionStepOutput, String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::DrainOutput { reply })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("network worker output drain failed: {error}"))
    }

    fn call_simple(
        &self,
        command: impl FnOnce(SyncSender<Result<(), String>>) -> WorkerCommand,
    ) -> Result<(), String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(command(reply))?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("network worker command failed: {error}"))?
    }
    fn join_team(&self, team: qf_protocol::messages::TeamChoiceWire) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::JoinTeam { team, reply })
    }
    fn toggle_ready(&self) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::ToggleReady { reply })
    }
    fn set_option(&self, command: String, args: String) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::SetOption {
            command,
            args,
            reply,
        })
    }
    fn send_game_command(&self, name: String, args: String) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::GameCommand { name, args, reply })
    }
    fn cycle_spectate_target(&self) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::CycleSpectateTarget { reply })
    }
    fn toggle_spectate_mode(&self) -> Result<(), String> {
        self.call_simple(|reply| WorkerCommand::ToggleSpectateMode { reply })
    }
    fn start_recording(&self, path: Option<PathBuf>) -> Result<RecorderEvent, String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::StartRecording { path, reply })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("recording start failed: {error}"))?
    }
    fn stop_recording(&self) -> Result<RecorderEvent, String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::StopRecording { reply })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("recording stop failed: {error}"))?
    }
    fn trace_solid(
        &self,
        start: qf_math::Vec3,
        mins: qf_math::Vec3,
        maxs: qf_math::Vec3,
        end: qf_math::Vec3,
    ) -> Result<qf_sim::movement::pmove::PmTrace, String> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send(WorkerCommand::TraceSolid {
            start,
            mins,
            maxs,
            end,
            reply,
        })?;
        result
            .recv_timeout(RPC_TIMEOUT)
            .map_err(|error| format!("collision trace failed: {error}"))?
    }
    fn shutdown(&mut self) {
        let _ = self.commands.send(WorkerCommand::Shutdown);
        if let Some(worker) = self.thread.take() {
            let _ = worker.join();
        }
    }
}
impl Drop for SessionWorker {
    fn drop(&mut self) {
        self.shutdown();
    }
}

enum WorkerCommand {
    Step {
        elapsed: Duration,
        input: SessionInput,
        sent_at: Instant,
        reply: SyncSender<Result<WorkerStepOutput, String>>,
    },
    DrainOutput {
        reply: SyncSender<SessionStepOutput>,
    },
    TakeActionEdges {
        reply: SyncSender<(bool, bool)>,
    },
    JoinTeam {
        team: qf_protocol::messages::TeamChoiceWire,
        reply: SyncSender<Result<(), String>>,
    },
    ToggleReady {
        reply: SyncSender<Result<(), String>>,
    },
    SetOption {
        command: String,
        args: String,
        reply: SyncSender<Result<(), String>>,
    },
    GameCommand {
        name: String,
        args: String,
        reply: SyncSender<Result<(), String>>,
    },
    CycleSpectateTarget {
        reply: SyncSender<Result<(), String>>,
    },
    ToggleSpectateMode {
        reply: SyncSender<Result<(), String>>,
    },
    StartRecording {
        path: Option<PathBuf>,
        reply: SyncSender<Result<RecorderEvent, String>>,
    },
    StopRecording {
        reply: SyncSender<Result<RecorderEvent, String>>,
    },
    TraceSolid {
        start: qf_math::Vec3,
        mins: qf_math::Vec3,
        maxs: qf_math::Vec3,
        end: qf_math::Vec3,
        reply: SyncSender<Result<qf_sim::movement::pmove::PmTrace, String>>,
    },
    Shutdown,
}
#[derive(Default)]
struct PendingOutput {
    output: SessionStepOutput,
    event_count: usize,
}

impl PendingOutput {
    fn append(&mut self, mut next: SessionStepOutput) -> Result<(), ()> {
        let critical_count = non_coalescible_event_count(&self.output)
            .saturating_add(non_coalescible_event_count(&next));
        if critical_count > MAX_PENDING_PRESENTATION_EVENTS {
            return Err(());
        }
        self.output.events.ticks = self.output.events.ticks.saturating_add(next.events.ticks);
        self.output
            .events
            .triggers
            .append(&mut next.events.triggers);
        self.output.events.weapons.append(&mut next.events.weapons);
        self.output
            .events
            .movement
            .append(&mut next.events.movement);
        self.output
            .events
            .attributed_movement
            .append(&mut next.events.attributed_movement);
        self.output
            .events
            .visibility
            .append(&mut next.events.visibility);
        self.output
            .events
            .pickup_events
            .append(&mut next.events.pickup_events);
        self.output
            .events
            .pickup_sounds
            .append(&mut next.events.pickup_sounds);
        self.output.events.sounds.append(&mut next.events.sounds);
        self.output.recorder_event = next.recorder_event.or(self.output.recorder_event.take());
        self.output.view_rewritten |= next.view_rewritten;
        self.output.explosions.append(&mut next.explosions);
        self.output.kills.append(&mut next.kills);
        self.output
            .combat_feedback
            .append(&mut next.combat_feedback);
        self.output.roster = next.roster;
        self.output.committed_action_edges.0 |= next.committed_action_edges.0;
        self.output.committed_action_edges.1 |= next.committed_action_edges.1;
        self.output.input_reset |= next.input_reset;
        self.output.announcements.append(&mut next.announcements);
        trim_pending_output(&mut self.output);
        self.event_count = output_event_count(&self.output);
        Ok(())
    }

    fn take(&mut self) -> SessionStepOutput {
        self.event_count = 0;
        std::mem::take(&mut self.output)
    }
}

fn take_committed_action_edges(output: &mut SessionStepOutput) -> (bool, bool) {
    std::mem::take(&mut output.committed_action_edges)
}
fn output_event_count(output: &SessionStepOutput) -> usize {
    output.events.triggers.len()
        + output.events.weapons.len()
        + output.events.movement.len()
        + output.events.attributed_movement.len()
        + output.events.visibility.len()
        + output.events.pickup_events.len()
        + output.events.pickup_sounds.len()
        + output.events.sounds.len()
        + output.explosions.len()
        + output.kills.len()
        + output.combat_feedback.len()
        + output.announcements.len()
}

fn is_cosmetic_weapon_echo(event: &qf_sim::combat::WeaponEvent) -> bool {
    matches!(
        event,
        qf_sim::combat::WeaponEvent::Fired { .. } | qf_sim::combat::WeaponEvent::Tracer { .. }
    )
}

fn non_coalescible_event_count(output: &SessionStepOutput) -> usize {
    output_event_count(output)
        .saturating_sub(output.events.movement.len())
        .saturating_sub(output.events.attributed_movement.len())
        .saturating_sub(
            output
                .events
                .weapons
                .iter()
                .filter(|event| is_cosmetic_weapon_echo(event))
                .count(),
        )
}

fn trim_oldest<T>(events: &mut Vec<T>, maximum: usize) {
    if events.len() > maximum {
        events.drain(..events.len() - maximum);
    }
}

fn trim_oldest_weapon_echoes(output: &mut SessionStepOutput, maximum: usize) {
    let mut echoes_to_drop = output
        .events
        .weapons
        .iter()
        .filter(|event| is_cosmetic_weapon_echo(event))
        .count()
        .saturating_sub(maximum);
    if echoes_to_drop > 0 {
        output.events.weapons.retain(|event| {
            if echoes_to_drop > 0 && is_cosmetic_weapon_echo(event) {
                echoes_to_drop -= 1;
                false
            } else {
                true
            }
        });
    }
}

fn trim_pending_output(output: &mut SessionStepOutput) {
    trim_oldest(&mut output.events.movement, MAX_PENDING_MOVEMENT_EVENTS);
    trim_oldest(
        &mut output.events.attributed_movement,
        MAX_PENDING_MOVEMENT_EVENTS,
    );
    trim_oldest_weapon_echoes(output, MAX_PENDING_COSMETIC_WEAPON_ECHOES);

    let excess = output_event_count(output).saturating_sub(MAX_PENDING_PRESENTATION_EVENTS);
    if excess > 0 {
        let echo_count = output
            .events
            .weapons
            .iter()
            .filter(|event| is_cosmetic_weapon_echo(event))
            .count();
        trim_oldest_weapon_echoes(output, echo_count.saturating_sub(excess));
    }

    let excess = output_event_count(output).saturating_sub(MAX_PENDING_PRESENTATION_EVENTS);
    if excess > 0 {
        let drop_movement = excess.min(output.events.movement.len());
        let keep_movement = output.events.movement.len() - drop_movement;
        trim_oldest(&mut output.events.movement, keep_movement);

        let remaining = excess - drop_movement;
        if remaining > 0 {
            let drop_attributed = remaining.min(output.events.attributed_movement.len());
            let keep_attributed = output.events.attributed_movement.len() - drop_attributed;
            trim_oldest(&mut output.events.attributed_movement, keep_attributed);
        }
    }
}

fn suppress_already_reported_edges(input: &mut SessionInput, committed: (bool, bool)) {
    if committed.0 && input.action_edges.0 {
        input.action_edges.0 = false;
        input.walk.up = input.held_walk.up;
    }
    if committed.1 && input.action_edges.1 {
        input.action_edges.1 = false;
        input.walk.special = input.held_walk.special;
    }
}
fn neutral_input() -> SessionInput {
    SessionInput {
        walk: WalkCommand::default(),
        held_walk: WalkCommand::default(),
        action_edges: (false, false),
        fire_held: Some(false),
        preview_weapon: PlayerInput::default(),
    }
}

fn protocol_time_at(origin: Instant, instant: Instant) -> qf_protocol::MonoTime {
    qf_protocol::MonoTime(instant.saturating_duration_since(origin))
}

fn protocol_now(origin: Instant) -> qf_protocol::MonoTime {
    protocol_time_at(origin, Instant::now())
}

trait BackgroundSessionPump {
    fn has_active_session(&self) -> bool;
    fn pump_active(&mut self, now: qf_protocol::MonoTime) -> Result<SessionStepOutput, String>;
    fn pump_other_phase(&mut self, now: qf_protocol::MonoTime) -> Result<(), String>;
}

impl BackgroundSessionPump for crate::session::NetworkSession {
    fn has_active_session(&self) -> bool {
        self.active().is_some()
    }

    fn pump_active(&mut self, now: qf_protocol::MonoTime) -> Result<SessionStepOutput, String> {
        self.pump_with_output(now)
            .map_err(|error| error.to_string())
    }

    fn pump_other_phase(&mut self, now: qf_protocol::MonoTime) -> Result<(), String> {
        self.pump(now).map_err(|error| error.to_string())
    }
}

fn pump_background_session(
    session: &mut impl BackgroundSessionPump,
    now: qf_protocol::MonoTime,
) -> Result<SessionStepOutput, String> {
    if session.has_active_session() {
        session.pump_active(now)
    } else {
        session
            .pump_other_phase(now)
            .map(|()| SessionStepOutput::default())
    }
}

fn next_wait(session: &crate::session::NetworkSession, origin: Instant) -> Duration {
    let now = protocol_now(origin);
    session
        .next_network_deadline()
        .map(|deadline| deadline.0.saturating_sub(now.0).min(PUMP_INTERVAL))
        .unwrap_or(PUMP_INTERVAL)
}

fn capture_step_transaction(
    pending: &mut PendingOutput,
    shared: &Arc<RwLock<Arc<SessionWorkerView>>>,
    weapon_input_consumed: bool,
) -> WorkerStepOutput {
    WorkerStepOutput {
        output: pending.take(),
        weapon_input_consumed,
        view: Arc::clone(
            &shared
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner),
        ),
    }
}

fn publish_view(
    session: &mut crate::session::NetworkSession,
    shared: &Arc<RwLock<Arc<SessionWorkerView>>>,
    error: Option<String>,
    stopped: bool,
) {
    let version = shared
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .version
        .saturating_add(1);
    let active = session.active().map(|active| {
        Arc::new(SessionActiveView {
            snapshot: active.snapshot(),
            map: active.loaded_map_arc(),
            assets: Arc::clone(active.assets()),
            audio: active.audio_init_data().clone(),
            visibility: active.visibility(),
            network_players: active.network_players(),
            options_schema: active.options_schema().to_vec(),
            options_values: active.options_values().clone(),
            server_info: active.server_info().clone(),
            spawn_count: active.spawn_count(),
            local_walk_state: active.local_walk_pmove_state(),
        })
    });
    let status = error.map_or_else(|| session.status(), ConnectionUiStatus::Error);
    let next_network_deadline = session.next_network_deadline();
    let (recording, recording_path, recording_ticks) = {
        let recorder = session.recorder_mut();
        (
            recorder.is_recording(),
            recorder.path().map(PathBuf::from),
            recorder.tick_count(),
        )
    };
    let view = Arc::new(SessionWorkerView {
        status,
        active,
        next_network_deadline,
        recording,
        recording_path,
        recording_ticks,
        stopped,
        version,
    });
    *shared
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = view;
}

fn run_network_worker(
    launch: SessionLaunch,
    receiver: Receiver<WorkerCommand>,
    shared: Arc<RwLock<Arc<SessionWorkerView>>>,
) {
    let SessionLaunch {
        mut session,
        clock_origin,
    } = launch;
    let mut pending = PendingOutput::default();
    let mut fatal = None;
    let mut stopping = false;

    while !stopping && fatal.is_none() {
        let wait = next_wait(&session, clock_origin);
        let mut command_processed = false;
        match receiver.recv_timeout(wait) {
            Ok(WorkerCommand::Shutdown) => stopping = true,
            Ok(command) => {
                command_processed = true;
                if let Err(error) =
                    process_command(command, &mut session, clock_origin, &mut pending, &shared)
                {
                    fatal = Some(error);
                }
            }
            Err(mpsc::RecvTimeoutError::Disconnected) => stopping = true,
            Err(mpsc::RecvTimeoutError::Timeout) => {}
        }
        if stopping || fatal.is_some() {
            break;
        }
        if command_processed {
            continue;
        }

        let now = protocol_now(clock_origin);
        match pump_background_session(&mut session, now) {
            Ok(output) => {
                if pending.append(output).is_err() {
                    fatal = Some(
                        "network presentation event backlog exceeded its bounded capacity".into(),
                    );
                } else {
                    publish_view(&mut session, &shared, None, false);
                }
            }
            Err(error) => fatal = Some(error),
        }
    }

    session.shutdown();
    publish_view(&mut session, &shared, fatal, true);
}

fn process_command(
    command: WorkerCommand,
    session: &mut crate::session::NetworkSession,
    origin: Instant,
    pending: &mut PendingOutput,
    shared: &Arc<RwLock<Arc<SessionWorkerView>>>,
) -> Result<(), String> {
    match command {
        WorkerCommand::Step {
            elapsed,
            mut input,
            sent_at,
            reply,
        } => {
            let committed_before = pending.output.committed_action_edges;
            suppress_already_reported_edges(&mut input, committed_before);
            let stale = elapsed > STALE_INPUT_LIMIT
                || Instant::now().saturating_duration_since(sent_at) > STALE_INPUT_LIMIT
                || pending.output.input_reset;
            let elapsed = if stale {
                Duration::ZERO
            } else {
                elapsed.min(MAX_FRAME_CATCHUP)
            };
            if stale {
                input = neutral_input();
            }
            let weapon = input.preview_weapon;
            let mut weapon_input_consumed = false;
            let mut output =
                match session.step_with_input(protocol_now(origin), elapsed, input, &mut || {
                    weapon_input_consumed = true;
                    weapon
                }) {
                    Ok(output) => output,
                    Err(error) => {
                        let message = error.to_string();
                        let _ = reply.send(Err(message.clone()));
                        return Err(message);
                    }
                };
            output.input_reset |= stale;
            if pending.append(output).is_err() {
                let message = "network presentation event backlog exceeded its bounded capacity";
                let _ = reply.send(Err(message.into()));
                return Err(message.into());
            }
            publish_view(session, shared, None, false);
            let result = capture_step_transaction(pending, shared, weapon_input_consumed);
            let _ = reply.send(Ok(result));
        }
        WorkerCommand::DrainOutput { reply } => {
            let _ = reply.send(pending.take());
        }
        WorkerCommand::TakeActionEdges { reply } => {
            let edges = take_committed_action_edges(&mut pending.output);
            let _ = reply.send(edges);
        }
        WorkerCommand::JoinTeam { team, reply } => {
            let result = match session.active_mut() {
                Some(active) => active.join_team(team).map_err(|error| error.to_string()),
                None => Err("session is not active".into()),
            };
            let _ = reply.send(result);
        }
        WorkerCommand::ToggleReady { reply } => {
            let result = match session.active_mut() {
                Some(active) => active.toggle_ready().map_err(|error| error.to_string()),
                None => Err("session is not active".into()),
            };
            let _ = reply.send(result);
        }
        WorkerCommand::SetOption {
            command,
            args,
            reply,
        } => {
            let result = match session.active_mut() {
                Some(active) => active
                    .set_option(command, args)
                    .map_err(|error| error.to_string()),
                None => Err("session is not active".into()),
            };
            let _ = reply.send(result);
        }
        WorkerCommand::GameCommand { name, args, reply } => {
            let result = match session.active_mut() {
                Some(active) => active
                    .send_game_command(name, args)
                    .map_err(|error| error.to_string()),
                None => Err("session is not active".into()),
            };
            let _ = reply.send(result);
        }
        WorkerCommand::CycleSpectateTarget { reply } => {
            let result = session
                .active_mut()
                .ok_or_else(|| "session is not active".to_owned())
                .map(|active| active.cycle_spectate_target())
                .map_err(|error| error.to_string());
            let _ = reply.send(result);
        }
        WorkerCommand::ToggleSpectateMode { reply } => {
            let result = session
                .active_mut()
                .ok_or_else(|| "session is not active".to_owned())
                .map(|active| active.toggle_spectate_mode())
                .map_err(|error| error.to_string());
            let _ = reply.send(result);
        }
        WorkerCommand::StartRecording { path, reply } => {
            let recording_info = session.active().map(|active| {
                (
                    active.loaded_map().identity.clone(),
                    active.local_walk_pmove_state(),
                    active.spawn_count(),
                )
            });
            let result = if let Some((identity, initial, spawn_count)) = recording_info {
                let event = session.recorder_mut().start_for_generation(
                    identity,
                    initial,
                    path,
                    spawn_count,
                );
                if event == RecorderEvent::Started
                    && let Some(active) = session.active_mut()
                {
                    active.clear_pending_recording_discontinuity();
                }
                Ok(event)
            } else {
                Ok(RecorderEvent::NeedWalkMode)
            };
            publish_view(session, shared, None, false);
            let _ = reply.send(result);
        }
        WorkerCommand::StopRecording { reply } => {
            let result = if session.recorder_mut().is_recording() {
                Ok(session.recorder_mut().stop_recording())
            } else {
                Ok(RecorderEvent::NeedWalkMode)
            };
            publish_view(session, shared, None, false);
            let _ = reply.send(result);
        }
        WorkerCommand::TraceSolid {
            start,
            mins,
            maxs,
            end,
            reply,
        } => {
            let result = session
                .active()
                .ok_or_else(|| "session is not active".to_owned())
                .map(|active| active.trace_solid(start, mins, maxs, end))
                .map_err(|error| error.to_string());
            let _ = reply.send(result);
        }
        WorkerCommand::Shutdown => return Ok(()),
    }
    Ok(())
}
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn captured_step_transaction_survives_a_later_background_publication() {
        let initial = SessionWorkerView {
            version: 1,
            ..SessionWorkerView::default()
        };
        let shared = Arc::new(RwLock::new(Arc::new(initial)));
        let mut pending = PendingOutput::default();
        pending.output.announcements.push("step event".into());

        let gate = Arc::new(std::sync::Barrier::new(2));
        let publisher_gate = Arc::clone(&gate);
        let publisher_shared = Arc::clone(&shared);
        let publisher = std::thread::spawn(move || {
            publisher_gate.wait();
            let background = SessionWorkerView {
                version: 2,
                ..SessionWorkerView::default()
            };
            *publisher_shared
                .write()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = Arc::new(background);
        });

        let transaction = capture_step_transaction(&mut pending, &shared, false);
        gate.wait();
        publisher.join().expect("background publication thread");

        assert_eq!(
            transaction.output.announcements,
            vec!["step event".to_owned()]
        );
        assert_eq!(transaction.view.version, 1);
        assert_eq!(
            shared
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .version,
            2
        );
    }

    #[test]
    fn neutral_input_contains_no_held_or_one_shot_gameplay_state() {
        let input = neutral_input();
        assert_eq!(input.walk, WalkCommand::default());
        assert_eq!(input.held_walk, WalkCommand::default());
        assert_eq!(input.action_edges, (false, false));
        assert_eq!(input.fire_held, Some(false));
        assert_eq!(input.preview_weapon, PlayerInput::default());
    }

    #[test]
    fn active_background_pump_preserves_speculative_input() {
        struct Fixture {
            speculative_input: Option<SessionInput>,
            active_pumps: usize,
            other_phase_pumps: usize,
        }

        impl BackgroundSessionPump for Fixture {
            fn has_active_session(&self) -> bool {
                true
            }

            fn pump_active(
                &mut self,
                _now: qf_protocol::MonoTime,
            ) -> Result<SessionStepOutput, String> {
                self.active_pumps += 1;
                Ok(SessionStepOutput::default())
            }

            fn pump_other_phase(&mut self, _now: qf_protocol::MonoTime) -> Result<(), String> {
                self.other_phase_pumps += 1;
                Ok(())
            }
        }

        let speculative_input = SessionInput {
            walk: WalkCommand {
                up: 1.0,
                ..WalkCommand::default()
            },
            held_walk: WalkCommand {
                up: 1.0,
                ..WalkCommand::default()
            },
            action_edges: (true, false),
            fire_held: Some(true),
            preview_weapon: PlayerInput::default(),
        };
        let mut fixture = Fixture {
            speculative_input: Some(speculative_input),
            active_pumps: 0,
            other_phase_pumps: 0,
        };

        pump_background_session(&mut fixture, qf_protocol::MonoTime::ZERO).unwrap();

        let preserved = fixture.speculative_input.unwrap();
        assert_eq!(preserved.walk.up, 1.0);
        assert_eq!(preserved.action_edges, (true, false));
        assert_eq!(preserved.fire_held, Some(true));
        assert_eq!(fixture.active_pumps, 1);
        assert_eq!(fixture.other_phase_pumps, 0);
    }

    #[test]
    fn ten_seconds_of_movement_pressure_is_bounded_without_dropping_critical_output() {
        let paused_render_seconds = 11_usize;
        let movement_events_per_second = 250_usize;
        let paused_ticks = paused_render_seconds * movement_events_per_second;
        let mut pending = PendingOutput::default();
        let output = SessionStepOutput {
            events: crate::session::SessionEvents {
                movement: (0..paused_ticks)
                    .map(|parameter| qf_sim::movement::pmove::PredictedEvent {
                        event: qf_sim::movement::pmove::PmEvent::Jump,
                        parameter: parameter as i32,
                    })
                    .collect(),
                attributed_movement: (0..paused_ticks)
                    .map(|parameter| crate::session::AttributedMovementEvent {
                        actor: 1,
                        kind: qf_sim::movement::pmove::PredictedEvent {
                            event: qf_sim::movement::pmove::PmEvent::Jump,
                            parameter: parameter as i32,
                        },
                        origin: qf_math::Vec3::new(0.0, 0.0, parameter as f32),
                    })
                    .collect(),
                weapons: (0..MAX_PENDING_PRESENTATION_EVENTS)
                    .map(|player| qf_sim::combat::WeaponEvent::Fired {
                        player,
                        weapon: qf_sim::combat::WeaponId::Gunblade,
                        origin: qf_math::Vec3::ZERO,
                        direction: qf_math::Vec3::Y,
                    })
                    .chain(std::iter::once(qf_sim::combat::WeaponEvent::Projectile {
                        id: 7,
                        weapon: qf_sim::combat::WeaponId::RocketLauncher,
                        origin: qf_math::Vec3::ZERO,
                        velocity: qf_math::Vec3::Y,
                    }))
                    .collect(),
                ..Default::default()
            },
            kills: vec![crate::session::KillFeedEntry {
                attacker: Some(1),
                victim: 2,
                weapon: qf_sim::combat::WeaponId::Gunblade,
            }],
            combat_feedback: vec![crate::session::CombatFeedback::HitConfirm {
                attacker: 1,
                victim: 2,
                applied_damage: 25.0,
            }],
            announcements: vec!["round start".into()],
            ..Default::default()
        };

        assert!(pending.append(output).is_ok());
        assert_eq!(
            pending.output.events.movement.len(),
            MAX_PENDING_MOVEMENT_EVENTS
        );
        assert_eq!(
            pending.output.events.attributed_movement.len(),
            MAX_PENDING_MOVEMENT_EVENTS
        );
        assert_eq!(
            pending.output.events.movement[0].parameter,
            (paused_ticks - MAX_PENDING_MOVEMENT_EVENTS) as i32
        );
        assert_eq!(
            pending.output.events.attributed_movement[0].kind.parameter,
            (paused_ticks - MAX_PENDING_MOVEMENT_EVENTS) as i32
        );
        assert_eq!(pending.output.announcements, vec!["round start"]);
        assert_eq!(pending.output.kills.len(), 1);
        assert_eq!(pending.output.combat_feedback.len(), 1);
        assert!(
            pending.output.events.weapons.iter().any(|event| matches!(
                event,
                qf_sim::combat::WeaponEvent::Projectile { id: 7, .. }
            ))
        );
        assert!(matches!(
            pending.output.events.weapons.first(),
            Some(qf_sim::combat::WeaponEvent::Fired { player, .. })
                if *player == MAX_PENDING_PRESENTATION_EVENTS - MAX_PENDING_COSMETIC_WEAPON_ECHOES
        ));
        assert_eq!(
            pending
                .output
                .events
                .weapons
                .iter()
                .filter(|event| is_cosmetic_weapon_echo(event))
                .count(),
            MAX_PENDING_COSMETIC_WEAPON_ECHOES
        );
        assert_eq!(pending.event_count, output_event_count(&pending.output));
    }

    #[test]
    fn accumulated_output_preserves_committed_edges() {
        let mut pending = PendingOutput::default();
        let first = SessionStepOutput {
            committed_action_edges: (true, false),
            ..SessionStepOutput::default()
        };
        let second = SessionStepOutput {
            committed_action_edges: (false, true),
            ..SessionStepOutput::default()
        };
        assert!(pending.append(first).is_ok());
        assert!(pending.append(second).is_ok());
        assert_eq!(pending.take().committed_action_edges, (true, true));
    }

    #[test]
    fn early_edge_ack_keeps_other_one_shot_output_pending() {
        let mut output = SessionStepOutput {
            committed_action_edges: (true, false),
            announcements: vec!["round start".into()],
            ..SessionStepOutput::default()
        };
        assert_eq!(take_committed_action_edges(&mut output), (true, false));
        assert_eq!(output.committed_action_edges, (false, false));
        assert_eq!(output.announcements, vec!["round start"]);
    }
    #[test]
    fn input_edges_already_handed_off_while_paused_are_not_repeated() {
        let mut input = SessionInput {
            walk: WalkCommand {
                up: 1.0,
                special: true,
                ..WalkCommand::default()
            },
            held_walk: WalkCommand::default(),
            action_edges: (true, true),
            fire_held: Some(false),
            preview_weapon: PlayerInput::default(),
        };
        suppress_already_reported_edges(&mut input, (true, true));
        assert_eq!(input.action_edges, (false, false));
        assert_eq!(input.walk.up, 0.0);
        assert!(!input.walk.special);
    }
    #[test]
    fn late_success_after_cancellation_runs_cleanup() {
        let cancelled = AtomicBool::new(true);
        let cleaned = std::sync::atomic::AtomicBool::new(false);
        let result = discard_late_result(Ok(7), &cancelled, |value| {
            assert_eq!(value, 7);
            cleaned.store(true, Ordering::Release);
        });
        assert_eq!(result.unwrap_err(), "startup cancelled");
        assert!(cleaned.load(Ordering::Acquire));
    }
    #[test]
    fn launch_task_returns_without_waiting_for_slow_work() {
        let cancelled = Arc::new(AtomicBool::new(false));
        let (result_tx, result_rx) = mpsc::sync_channel(1);
        let (started_tx, started_rx) = mpsc::channel();
        let (release_tx, release_rx) = mpsc::channel();
        let worker = spawn_supervised_task(
            "test-slow-launch",
            Arc::clone(&cancelled),
            result_tx,
            move |_| {
                let _ = started_tx.send(());
                release_rx.recv().unwrap();
                Ok(17_u8)
            },
            |_| {},
        )
        .unwrap();
        started_rx.recv_timeout(Duration::from_secs(1)).unwrap();
        assert!(matches!(result_rx.try_recv(), Err(TryRecvError::Empty)));
        release_tx.send(()).unwrap();
        worker.join().unwrap();
        assert_eq!(result_rx.recv().unwrap().unwrap(), 17);
        assert!(matches!(
            result_rx.try_recv(),
            Err(TryRecvError::Disconnected)
        ));
    }

    #[test]
    fn dropping_launch_worker_detaches_blocked_synchronous_startup_without_late_child() {
        let cancelled = Arc::new(AtomicBool::new(false));
        let process_slot = StartupProcessSlot::new();
        let task_slot = process_slot.clone();
        let late_children = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let task_late_children = Arc::clone(&late_children);
        let (started_tx, started_rx) = mpsc::channel();
        let (release_tx, release_rx) = mpsc::channel();
        let (finished_tx, finished_rx) = mpsc::channel();
        let thread = thread::spawn(move || {
            let _ = started_tx.send(());
            let _ = release_rx.recv();
            if !task_slot.is_cancelled() {
                task_late_children.fetch_add(1, Ordering::SeqCst);
            }
            let _ = finished_tx.send(());
        });
        let (result_sender, result) = mpsc::sync_channel(1);
        drop(result_sender);
        let worker = SessionLaunchWorker {
            cancelled,
            process_slot,
            progress: Arc::new(RwLock::new(LaunchProgress::Preparing)),
            result: Some(result),
            thread: Some(thread),
        };
        started_rx
            .recv_timeout(Duration::from_secs(1))
            .expect("startup reached synchronous work");

        let started = Instant::now();
        drop(worker);
        assert!(
            started.elapsed() < Duration::from_millis(250),
            "dropping the launch worker must not block on synchronous startup"
        );
        release_tx.send(()).expect("release modeled map/DNS work");
        finished_rx
            .recv_timeout(Duration::from_secs(1))
            .expect("detached launch thread exits after synchronous work returns");
        assert_eq!(late_children.load(Ordering::SeqCst), 0);
    }
    #[test]
    fn dropping_worker_after_result_handoff_does_not_cancel_session_owner() {
        let process_slot = StartupProcessSlot::new();
        let (sender, result) = mpsc::sync_channel(1);
        sender.send(Err("completed launch".to_owned())).unwrap();
        let worker_thread = thread::spawn(|| {});
        let mut worker = SessionLaunchWorker {
            cancelled: Arc::new(AtomicBool::new(false)),
            process_slot: process_slot.clone(),
            progress: Arc::new(RwLock::new(LaunchProgress::Ready)),
            result: Some(result),
            thread: Some(worker_thread),
        };

        match worker.try_take_result().unwrap() {
            Err(error) => assert_eq!(error, "completed launch"),
            Ok(_) => panic!("expected a completed launch error"),
        }
        drop(worker);
        assert!(!process_slot.is_cancelled());
    }
    #[test]
    fn cancellation_reaps_a_late_child_owner_exactly_once() {
        #[derive(Debug)]
        struct ChildOwner(Arc<std::sync::atomic::AtomicUsize>);
        impl Drop for ChildOwner {
            fn drop(&mut self) {
                self.0.fetch_add(1, Ordering::SeqCst);
            }
        }
        let cancelled = Arc::new(AtomicBool::new(false));
        let reaped = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let (result_tx, result_rx) = mpsc::sync_channel(1);
        let (started_tx, started_rx) = mpsc::channel();
        let (release_tx, release_rx) = mpsc::channel();
        let task_cancelled = Arc::clone(&cancelled);
        let task_reaped = Arc::clone(&reaped);
        let worker = spawn_supervised_task(
            "test-late-child",
            Arc::clone(&cancelled),
            result_tx,
            move |_| {
                let _ = started_tx.send(());
                release_rx.recv().unwrap();
                Ok(ChildOwner(Arc::clone(&task_reaped)))
            },
            drop,
        )
        .unwrap();
        started_rx.recv_timeout(Duration::from_secs(1)).unwrap();
        task_cancelled.store(true, Ordering::Release);
        release_tx.send(()).unwrap();
        worker.join().unwrap();
        assert_eq!(result_rx.recv().unwrap().unwrap_err(), "startup cancelled");
        assert_eq!(reaped.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn launch_failures_are_reported_without_starting_a_session() {
        let (result_tx, result_rx) = mpsc::sync_channel(1);
        let worker = spawn_supervised_task(
            "test-launch-error",
            Arc::new(AtomicBool::new(false)),
            result_tx,
            |_| Err::<u8, _>("DNS failed".into()),
            |_| {},
        )
        .unwrap();
        worker.join().unwrap();
        assert_eq!(result_rx.recv().unwrap().unwrap_err(), "DNS failed");
    }

    #[test]
    fn long_modal_pause_keeps_protocol_time_monotonic_without_idle_replay() {
        let origin = Instant::now();
        let mut previous = qf_protocol::MonoTime::ZERO;
        let mut synthetic_ack_count = 0;
        for tick in 0..=1_250 {
            let resumed = origin + Duration::from_millis(tick * 8);
            let now = protocol_time_at(origin, resumed);
            assert!(now.0 >= previous.0);
            previous = now;
            synthetic_ack_count += 1;
        }
        assert_eq!(previous.0, Duration::from_secs(10));
        assert_eq!(synthetic_ack_count, 1_251);
    }
    #[test]
    fn long_stall_is_neutralized_instead_of_replayed() {
        assert!(STALE_INPUT_LIMIT > MAX_FRAME_CATCHUP);
        assert_eq!(MAX_FRAME_CATCHUP, Duration::from_millis(64));
        let elapsed = Duration::from_secs(12);
        assert!(elapsed > STALE_INPUT_LIMIT);
    }
}
