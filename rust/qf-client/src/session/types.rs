//! Shared values used by local and active client sessions.
//!
//! Sessions run in 8 ms simulation ticks (125 Hz).
//! [`crate::session::FixedTickAccumulator`] converts elapsed wall time into
//! complete ticks and retains the sub-tick remainder.
//! [`crate::session::SessionEvents`] and [`crate::session::SessionStepOutput`]
//! describe one or more ticks since the previous call, while
//! [`crate::session::SessionSnapshot`] is a complete
//! point-in-time view for UI and rendering.
//!
//! The [`crate::session::types::ClientSession`] trait is implemented by [`crate::session::LocalGameSession`]
//! and [`crate::session::ActiveSession`]. Bomb loadouts and HUD state are
//! synchronized through the game-host script, and movement recording is handled
//! separately from these in-memory session values.

use std::collections::BTreeMap;
use std::fmt;
use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_game::GameError;
use qf_math::Vec3;
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{DynamicModelView, EntityAssetRequirements, MoverPose, TriggerEvent};
use qf_sim::movement::player::StepError;
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};
use qf_sim::sim::SimEvent;
use qf_sim::sound::{MoverSound, SoundEvent, SpeakerWarning};
use qf_sim::value::Value;

use crate::command::TeamChoice;
use crate::content::LoadedMap;

pub use crate::session::loadout::Loadout;

/// The local match rules implemented by the session.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GametypeKind {
    /// Objective bomb match using the bomb gametype script.
    Bomb,
    /// Local free-movement or practice match using the freeplay script.
    Freeplay,
}

/// The local camera behavior used by a spectator.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SpectatorMode {
    /// Free-fly camera movement without following another player.
    FreeFly,
    /// Camera view configured for the player at the given host slot.
    Chase {
        /// Zero-based host slot of the player being followed.
        target: usize,
    },
}

/// The network-authoritative role state used by client prediction.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RoleState {
    /// The player is spectating with the given local camera mode.
    Spectating(SpectatorMode),
    /// The player is participating in the match.
    Playing { alive: bool, can_shoot: bool },
}

/// Network-only player metadata accompanying the unchanged session snapshot players.
pub struct NetPlayerView {
    /// Stable network slot for this player.
    pub slot: u8,
    /// Whether this player is controlled by the server as a bot.
    pub is_bot: bool,
    /// Whether this player carries the objective.
    pub is_carrier: bool,
    /// Whether this player is firing a laser weapon.
    pub firing_laser: bool,
    /// Replicated teleport sequence used to detect positional discontinuities.
    pub teleport_seq: u8,
    /// Replicated world-space velocity.
    pub velocity: qf_math::Vec3,
    /// Replicated health value.
    pub health: i16,
    /// Replicated armor value.
    pub armor: i16,
    /// Replicated weapon inventory, when available.
    pub inventory: Option<qf_sim::combat::Inventory>,
}

/// Fully materialized network-authoritative state for one server tick.
#[derive(Clone, Debug)]
pub struct AuthoritativeWorldState {
    /// Server spawn/session generation.
    pub spawn_count: qf_protocol::SpawnCount,
    /// Authoritative server simulation tick.
    pub server_tick: u32,
    /// Latest acknowledged local user-command sequence.
    pub acked_cmd_seq: u32,
    /// Authoritative local-player snapshot.
    pub local_player: qf_protocol::LocalPlayerSnap,
    /// Player roster entries keyed by stable network slot.
    pub players: std::collections::BTreeMap<u8, qf_protocol::PlayerRosterEntry>,
    /// Current mover poses keyed by simulation mover index.
    pub movers: std::collections::BTreeMap<usize, qf_sim::entities::MoverPose>,
    /// Current projectiles keyed by network entity id.
    pub projectiles: std::collections::BTreeMap<u32, qf_sim::combat::Projectile>,
    /// Complete current visibility state keyed by lump index.
    pub visibility: std::collections::BTreeMap<u16, bool>,
    /// Dynamic model snapshots keyed by network entity id.
    pub dynamic_models: std::collections::BTreeMap<u32, qf_protocol::DynamicModelSnap>,
    /// Optional gametype-specific HUD state.
    pub gametype_hud: Option<qf_protocol::GametypeHudWire>,
}

/// Client-side correction and snapshot-baseline fallback counters.
#[derive(Clone, Copy, Debug, Default)]
pub struct ClientNetMetrics {
    /// Number of authoritative corrections applied to local prediction.
    pub correction_count: u64,
    /// Greatest observed prediction error distance.
    pub max_error_dist: f32,
    /// Number of times a missing baseline required a full snapshot.
    pub baseline_fallback_count: u64,
}

/// Synchronized bomb-match HUD values, parsed from the GameHost script dictionary.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct BombHud {
    /// Script match phase, such as `"warmup"`, `"countdown"`, `"playing"`, or `"postmatch"`.
    pub match_state: String,
    /// Script round phase, such as `"pre"`, `"round"`, `"finished"`, or `"post"`.
    pub round_state: String,
    /// Current round number reported by the script.
    pub round: i64,
    /// Remaining or displayed clock value in milliseconds.
    pub clock_ms: i64,
    /// Bomb match scores as `[Alpha, Beta]`.
    pub score: [i64; 2],
    /// Raw numeric team identifier from the script HUD.
    pub team: i64,
    /// Whether this player belongs to the attacking role.
    pub attacker: bool,
    /// Whether this player is alive according to the script.
    pub alive: bool,
    /// Script-reported player health, rounded to an integer when parsed.
    pub health: i64,
    /// Script-reported armor value, rounded to an integer when parsed.
    pub armor: i64,
    /// Whether this player is currently carrying the bomb.
    pub carrying: bool,
    /// Bomb state string, including carried, dropped, planted, armed, defused, and exploded states.
    pub bomb: String,
    /// World-space position of the bomb when the script provides one.
    pub bomb_origin: Option<Vec3>,
    /// Name or identifier of the bomb site currently associated with the bomb.
    pub site: String,
    /// Name or identifier of the plant site this carrier is standing in.
    pub plant_site: String,
    /// Script-reported planting or arming progress; it is not clamped here.
    pub progress: f32,
    /// Script-reported winning team value, or `-1` when no winner is present.
    pub winner: i64,
    /// Whether the script allows the player to fire.
    pub can_shoot: bool,
    /// Whether the player has declared ready in the lobby.
    pub ready: bool,
    /// Whether the player prefers to carry the bomb.
    pub carrier_pref: bool,
    /// Whether the script reports the local player as spectating.
    pub spectating: bool,
}

impl BombHud {
    /// Parses script HUD values into a normalized, display-friendly structure.
    ///
    /// Numeric keys handled through the integer converter accept integer values
    /// and rounded floating-point values. Text keys accept strings and flags
    /// accept only `Value::Bool(true)`. Missing or mismatched values use zero,
    /// an empty string, `false`, or `None` as appropriate. `"winner"` accepts
    /// only an integer and otherwise defaults to `-1`; `"progress"` accepts only
    /// a floating-point value and otherwise defaults to `0.0`.
    pub fn from_values(values: &BTreeMap<String, Value>) -> Self {
        let int = |key: &str| match values.get(key) {
            Some(Value::Int(value)) => *value,
            Some(Value::Float(value)) => value.round() as i64,
            _ => 0,
        };
        let text = |key: &str| match values.get(key) {
            Some(Value::Str(value)) => value.clone(),
            _ => String::new(),
        };
        let flag = |key: &str| matches!(values.get(key), Some(Value::Bool(true)));
        Self {
            match_state: text("match_state"),
            round_state: text("round_state"),
            round: int("round"),
            clock_ms: int("clock_ms"),
            score: [int("score_alpha"), int("score_beta")],
            team: int("team"),
            attacker: flag("attacker"),
            alive: flag("alive"),
            health: int("health"),
            armor: int("armor"),
            carrying: flag("carrying"),
            bomb: text("bomb"),
            bomb_origin: match values.get("bomb_origin") {
                Some(Value::Vec3(value)) => Some(*value),
                _ => None,
            },
            site: text("bomb_site"),
            plant_site: text("plant_site"),
            progress: match values.get("progress") {
                Some(Value::Float(value)) => *value as f32,
                _ => 0.0,
            },
            winner: match values.get("winner") {
                Some(Value::Int(value)) => *value,
                _ => -1,
            },
            can_shoot: flag("can_shoot"),
            ready: flag("ready"),
            carrier_pref: flag("carrier_pref"),
            spectating: flag("spectating"),
        }
    }

    /// Formats the HUD clock as `M:SS`, rounding up to the next second.
    ///
    /// Negative or missing clock values are displayed as `0:00`.
    ///
    /// # Panics
    ///
    /// With overflow checks enabled, a value within 998 of `i64::MAX` can
    /// overflow when rounding up.
    pub fn clock_text(&self) -> String {
        let seconds = (self.clock_ms.max(0) + 999) / 1000;
        format!("{}:{:02}", seconds / 60, seconds % 60)
    }

    /// Returns the human-readable current match or round phase.
    ///
    /// Warmup, countdown, and post-match states take precedence. Otherwise
    /// `"pre"` and `"round"` include the round number, while finished round
    /// states return `"ROUND OVER"`, regardless of the match-state string.
    /// Unknown combinations return an empty string.
    pub fn state_text(&self) -> String {
        match (self.match_state.as_str(), self.round_state.as_str()) {
            ("warmup", _) => "WARMUP".into(),
            ("countdown", _) => "MATCH STARTING".into(),
            ("postmatch", _) => "MATCH OVER".into(),
            (_, "pre") => format!("ROUND {} - GET READY", self.round),
            (_, "round") => format!("ROUND {}", self.round),
            (_, "finished" | "post") => "ROUND OVER".into(),
            _ => String::new(),
        }
    }

    /// Returns `"ATTACK"` for an attacking player and `"DEFEND"` otherwise.
    pub fn role_text(&self) -> &'static str {
        if self.attacker { "ATTACK" } else { "DEFEND" }
    }

    /// Returns a short bomb-state message suitable for a HUD.
    ///
    /// The exact text includes carrier, drop, plant, arm, defuse, and explosion
    /// states. Unknown or empty bomb strings return [`None`].
    pub fn bomb_text(&self) -> Option<String> {
        match self.bomb.as_str() {
            "carried" if self.carrying && !self.plant_site.is_empty() => Some(format!(
                "IN SITE {} - STAND STILL ON THE GROUND TO PLANT",
                self.plant_site
            )),
            "carried" if self.carrying => Some("YOU HAVE THE BOMB - G TO DROP".into()),
            "carried" => Some("BOMB CARRIED".into()),
            "dropping" | "dropped" => Some("BOMB DROPPED".into()),
            "planting" | "planted" => Some(format!("ARMING SITE {}", self.site)),
            "armed" => Some(format!("BOMB ARMED SITE {}", self.site)),
            "defused" => Some("BOMB DEFUSED".into()),
            "exploded" => Some("BOMB EXPLODED".into()),
            _ => None,
        }
    }
}

/// Fixed 8 ms tick accumulator for elapsed-session frame time.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct FixedTickAccumulator {
    /// Accumulated elapsed time, including complete ticks until they are committed.
    ///
    /// [`Self::commit_remainder`] retains only the portion of this duration below
    /// the simulation tick length.
    pub remainder: Duration,
}

impl FixedTickAccumulator {
    /// Adds elapsed time and reports how many complete 8 ms ticks are available.
    ///
    /// Returns [`crate::session::SessionError::Step`] if adding the duration
    /// overflows or the tick count cannot fit in `usize`. Addition overflow
    /// leaves the remainder unchanged; a tick-count conversion failure leaves
    /// the newly added duration in the remainder.
    ///
    /// # Example
    ///
    /// ```rust
    /// use qf_client::session::FixedTickAccumulator;
    /// use std::time::Duration;
    ///
    /// let mut accumulator = FixedTickAccumulator::default();
    /// assert_eq!(
    ///     accumulator.advance_ticks(Duration::from_millis(18)).unwrap(),
    ///     2
    /// );
    ///
    /// accumulator.commit_remainder();
    /// assert_eq!(accumulator.remainder, Duration::from_millis(2));
    /// ```
    pub fn advance_ticks(&mut self, elapsed: Duration) -> Result<usize, SessionError> {
        self.remainder = self
            .remainder
            .checked_add(elapsed)
            .ok_or(SessionError::Step(StepError::ElapsedTimeOverflow))?;
        usize::try_from(
            self.remainder.as_nanos() / qf_sim::movement::player::TICK_DURATION.as_nanos(),
        )
        .map_err(|_| SessionError::Step(StepError::TooManyTicks))
    }

    /// Discards complete 8 ms ticks, retaining only sub-tick elapsed time.
    ///
    /// Call this after the tick loop has consumed the count returned by
    /// [`Self::advance_ticks`]. This method is intentionally separate from
    /// tick counting so a caller can first perform simulation work.
    pub fn commit_remainder(&mut self) {
        let tick = qf_sim::movement::player::TICK_DURATION.as_nanos();
        self.remainder = Duration::from_nanos((self.remainder.as_nanos() % tick) as u64);
    }
}

/// Event collections produced while advancing a session step.
#[derive(Debug, Default)]
pub struct SessionEvents {
    /// Number of fixed simulation ticks represented by this step.
    pub ticks: usize,
    /// Trigger events encountered during the represented ticks.
    pub triggers: Vec<TriggerEvent>,
    /// Weapon simulation events encountered during the represented ticks.
    pub weapons: Vec<WeaponEvent>,
    /// Predicted-movement events for the local player.
    pub movement: Vec<qf_sim::movement::pmove::PredictedEvent>,
    /// Pickup visibility changes as `(pickup slot, visible)` pairs.
    pub visibility: Vec<(usize, bool)>,
    /// Detailed pickup state changes, such as pick-up or respawn.
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    /// Locally synthesized sounds associated with pickup changes.
    pub pickup_sounds: Vec<SoundEvent>,
    /// General simulation sound events.
    pub sounds: Vec<SoundEvent>,
}

impl SessionEvents {
    /// Records one simulation event and reports whether it is a teleport trigger.
    ///
    /// Local-player movement events are appended to [`Self::movement`]; trigger,
    /// weapon, pickup, and general sound events are also collected in their
    /// matching fields. Movement events for other slots and damage/kill events
    /// are ignored. For pickup events, visibility and a local pickup sound are
    /// synthesized. When `last_fired` is supplied, `"Fired"` weapon events update
    /// the map from attacker slot to most recently fired weapon.
    ///
    /// The return value is `true` only for a trigger whose variant is
    /// [`qf_sim::entities::TriggerEvent::Teleport`].
    pub fn record_sim_event(
        &mut self,
        event: SimEvent,
        local_slot: usize,
        last_fired: Option<&mut BTreeMap<usize, WeaponId>>,
    ) -> bool {
        match event {
            SimEvent::Pmove { slot, event } if slot as usize == local_slot => {
                self.movement.push(event)
            }
            SimEvent::Pmove { .. } => {}
            SimEvent::Trigger(trigger) => {
                let teleported = matches!(trigger, TriggerEvent::Teleport { .. });
                self.triggers.push(trigger);
                return teleported;
            }
            SimEvent::Weapon(event) => {
                if let (WeaponEvent::Fired { player, weapon, .. }, Some(last_fired)) =
                    (&event, last_fired)
                {
                    last_fired.insert(*player, *weapon);
                }
                self.weapons.push(event);
            }
            SimEvent::Pickup { event, origin } => {
                self.pickup_events.push(event);
                let (pickup, visible) = match event {
                    qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, .. } => {
                        (pickup, false)
                    }
                    qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => {
                        (pickup, true)
                    }
                };
                self.visibility.push((pickup, visible));
                self.pickup_sounds
                    .push(qf_sim::sound::sound_for_pickup_event(
                        &event, origin, local_slot,
                    ));
            }
            SimEvent::Sound(sound) => self.sounds.push(sound),
            SimEvent::Damage(_) | SimEvent::Killed { .. } => {}
        }
        false
    }
}

/// One kill-feed entry with attacker, victim, and weapon information.
#[derive(Clone, Debug, PartialEq)]
pub struct KillFeedEntry {
    /// Attacker host slot, or [`None`] if the script did not report one.
    pub attacker: Option<usize>,
    /// Victim host slot.
    pub victim: usize,
    /// Weapon associated with the attacker, falling back to gunblade when no recorded firing weapon is available.
    pub weapon: WeaponId,
}

/// Events and queued presentation effects produced by one session step.
#[derive(Debug, Default)]
pub struct SessionStepOutput {
    /// Simulation and movement events collected while advancing fixed ticks.
    pub events: SessionEvents,
    /// Whether rendering should rewrite the camera or player view.
    ///
    /// This is set for respawns, teleport triggers, and chase-spectator state.
    pub view_rewritten: bool,
    /// World-space origins of explosions produced during the step.
    pub explosions: Vec<Vec3>,
    /// Kill-feed entries produced during the step.
    pub kills: Vec<KillFeedEntry>,
    /// Script announcement strings produced during the step.
    pub announcements: Vec<String>,
}

/// Complete content and sound initialization values for an active session.
#[derive(Clone)]
pub struct AudioInitData {
    /// Asset manager used to resolve the session's audio and content assets.
    pub assets: Arc<AssetManager>,
    /// Static asset references associated with the loaded map.
    pub static_assets: Arc<[AssetReference]>,
    /// Named speaker sounds available to the audio system.
    pub speaker_sounds: Vec<String>,
    /// Initial speaker sound events queued by the game-host script.
    pub initial_speaker_events: Vec<SoundEvent>,
    /// Speaker warnings discovered while loading the session.
    pub speaker_warnings: Vec<SpeakerWarning>,
    /// Mover sound specifications for animated map entities.
    pub mover_specs: Vec<MoverSound>,
}

/// Lightweight player description included in a [`crate::session::SessionSnapshot`].
#[derive(Clone, Debug, PartialEq)]
pub struct SessionPlayer {
    /// Zero-based GameHost player slot.
    pub slot: usize,
    /// Display name; local enemy slots are `"ENEMY"` and others are `"PLAYER N"`.
    pub name: String,
    /// Current Alpha, Beta, or Spectator team.
    pub team: Team,
    /// Player/world origin in simulation units.
    pub origin: Vec3,
    /// Host-player yaw in engine angle units.
    pub yaw: f32,
    /// Host-player pitch in engine angle units.
    pub pitch: f32,
    /// Whether the player is alive in the host.
    pub alive: bool,
    /// Whether this slot is the local player represented by the session.
    pub is_local: bool,
}

/// Complete point-in-time state returned by [`crate::session::types::ClientSession::snapshot`].
#[derive(Clone, Debug)]
pub struct SessionSnapshot {
    /// Active Bomb or Freeplay gametype.
    pub gametype: GametypeKind,
    /// Match state; `"playing"` is synthesized for Freeplay.
    pub match_state: String,
    /// Whether the local player has declared ready.
    pub is_ready: bool,
    /// Whether ready toggle is currently valid (Bomb, warmup/countdown, non-spectating).
    pub can_ready: bool,
    /// Spectator mode for a spectating local player, otherwise [`None`].
    pub spectator_mode: Option<SpectatorMode>,
    /// Living chase-target host slot, if chase mode currently has a valid target.
    pub chase_target: Option<usize>,
    /// Chase target label, currently formatted as `"PLAYER N"`, or [`None`] in free-fly mode.
    pub chase_target_name: Option<String>,
    /// Team of the current chase target.
    pub chase_team: Option<Team>,
    /// Player counts as `(Alpha, Beta)`, excluding spectators.
    pub team_counts: (usize, usize),
    /// Zero-based host slot of the local player.
    pub local_slot: usize,
    /// Team of the local player.
    pub local_team: Team,
    /// Camera eye position in world/simulation coordinates as `[x, y, z]`.
    pub eye: [f32; 3],
    /// Camera pitch, yaw, and roll in degrees as `[pitch, yaw, roll]`.
    pub sim_view_angles: [f32; 3],
    /// Camera/subject velocity in simulation units per second: local Pmove
    /// velocity, valid chase-target velocity, or zero in free-fly mode.
    pub velocity: Vec3,
    /// Pmove zoom timer in milliseconds, or `0` outside walking movement.
    pub zoom_time: i32,
    /// Local or chased-target health; rounded for snapshot display, or `0` in free-fly spectator mode.
    pub health: i32,
    /// Local or chased-target armor; rounded for snapshot display, or `0` in free-fly spectator mode.
    pub armor: i32,
    /// Whether the local or chased player is alive; `false` in free-fly spectator mode.
    pub alive: bool,
    /// Whether the local player is in walking (not spectator/noclip) movement.
    pub is_walking: bool,
    /// Whether the local player is currently spectating.
    pub is_spectating: bool,
    /// Whether firing is allowed by the gametype and current host state.
    pub can_shoot: bool,
    /// Local inventory, or the inventory of a valid chase target.
    pub inventory: Option<Inventory>,
    /// Active projectile views in the session.
    pub projectiles: Vec<Projectile>,
    /// Current animated or moving map entity poses.
    pub movers: Vec<MoverPose>,
    /// Dynamic model views for entities in the session.
    pub dynamic_models: Vec<DynamicModelView>,
    /// Entity asset requirements needed to render dynamic/session entities.
    pub entity_assets: Vec<EntityAssetRequirements>,
    /// Descriptions of all host players.
    pub players: Vec<SessionPlayer>,
    /// Alive player counts as `(Alpha, Beta)`.
    pub team_alive_counts: (i32, i32),
    /// Local player's team choice representation.
    pub team_choice: TeamChoice,
    /// Bomb HUD state, present only for Bomb sessions.
    pub bomb_hud: Option<BombHud>,
    /// Local Bomb loadout, present only for Bomb sessions.
    pub loadout: Option<Loadout>,
}

/// A movement and weapon-input bundle associated with a session step.
#[derive(Clone, Copy, Debug)]
pub struct SessionInput {
    /// Movement, button, and view-angle command for the step.
    pub walk: WalkCommand,
    /// Weapon input intended for the first fixed tick.
    pub weapon_first_tick: PlayerInput,
    /// Firing permission associated with the input state.
    pub can_shoot: bool,
}

/// An error produced while advancing or configuring a client session.
#[derive(Debug)]
pub enum SessionError {
    /// A fixed-movement or elapsed-time error from the simulation step.
    Step(StepError),
    /// A gametype script or GameHost command error.
    Game(GameError),
}
impl fmt::Display for SessionError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Step(error) => error.fmt(formatter),
            Self::Game(error) => error.fmt(formatter),
        }
    }
}
impl std::error::Error for SessionError {}
impl From<StepError> for SessionError {
    fn from(error: StepError) -> Self {
        Self::Step(error)
    }
}
impl From<GameError> for SessionError {
    fn from(error: GameError) -> Self {
        Self::Game(error)
    }
}

/// Abstraction for stepping and configuring an embedded client game session.
///
/// Implementations advance complete fixed simulation ticks, expose a
/// point-in-time snapshot, synchronize team/loadout state, and optionally
/// provide tick logs for movement recording. [`crate::session::LocalGameSession`] and
/// [`crate::session::ActiveSession`] provide concrete implementations. World positions and
/// movement speeds use the simulation's world units; view angles are returned
/// in degrees.
pub trait ClientSession {
    /// Installs the asset manager used for content and audio initialization.
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>);
    /// Returns the currently installed asset manager.
    fn asset_manager(&self) -> Option<Arc<AssetManager>>;
    /// Returns static asset references associated with the loaded map, if available.
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>>;
    /// Returns asset requirements for entities created by the session.
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements>;
    /// Returns the complete audio initialization bundle if assets and static references are available.
    fn audio_init_data(&self) -> Option<AudioInitData>;
    /// Returns current map-mover poses.
    fn movers(&self) -> Vec<MoverPose>;
    /// Advances the session by elapsed wall time and collects one step of events.
    ///
    /// Complete 8 ms simulation ticks are run; after a successful step,
    /// sub-tick time remains for the next call. Movement input is reused for every tick, while the weapon
    /// callback supplies input for the first tick only. The callback is not
    /// called when no complete tick fits in `elapsed`.
    fn step(
        &mut self,
        map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError>;
    /// Refreshes and returns a complete snapshot of session, player, world, and HUD state.
    fn snapshot(&mut self) -> SessionSnapshot;
    /// Returns the local player's predicted movement state only when walking.
    fn walk_state(&mut self) -> Option<PmoveState>;
    /// Reports whether the local player is in walking movement rather than noclip/spectator mode.
    fn is_walking(&mut self) -> bool;
    /// Reports whether the gametype and player state currently allow firing.
    fn can_shoot(&self) -> bool;
    /// Returns the current weapon zoom timer in milliseconds, or `0` outside walking movement.
    fn zoom_time(&mut self) -> i32;
    /// Returns the camera eye position and view angles.
    ///
    /// The eye is `[x, y, z]` in world units and the angles are
    /// `[pitch, yaw, roll]` in degrees.
    fn view(&mut self) -> ([f32; 3], [f32; 3]);
    /// Changes the local player's team or spectator choice.
    ///
    /// `"AnyTeam"` is implementation-defined balance selection. Script or host
    /// failures are returned as [`crate::session::SessionError::Game`].
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError>;
    /// Returns the session's active gametype.
    fn gametype(&self) -> GametypeKind;
    /// Sets the player's bomb-carrier preference.
    ///
    /// This is a no-op in Freeplay sessions.
    fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError>;
    /// Toggles ready state while the local player is eligible in the lobby.
    ///
    /// Bomb warmup/countdown states are the relevant ready phases. Spectators
    /// and other gametypes do not change ready state.
    fn toggle_ready(&mut self) -> Result<(), SessionError>;
    /// Cycles to the next living valid chase target, or to free-fly when none exist.
    ///
    /// This has no effect unless the local player is spectating.
    fn cycle_chase_target(&mut self);
    /// Toggles between free-fly spectator mode and a living chase target.
    ///
    /// This has no effect for a non-spectating player.
    fn toggle_spectator_mode(&mut self);
    /// Returns the current spectator mode for a spectating player.
    fn spectator_mode(&self) -> Option<SpectatorMode>;
    /// Sets one of the valid two-primary weapon pairs for a Bomb session.
    ///
    /// Invalid pairs are not sent to the script. Freeplay sessions ignore the
    /// request and return `Ok(())`.
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError>;
    /// Sets a valid secondary weapon for a Bomb session.
    ///
    /// Invalid names are not sent to the script. Freeplay sessions ignore the
    /// request and return `Ok(())`.
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError>;
    /// Sends a named script command with argument text.
    ///
    /// The exact command names and argument grammar are script-defined.
    /// The local implementation swallows host/script command failures: it
    /// prints errors and always returns `Ok(())` after attempting the command.
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError>;
    /// Returns the current Bomb loadout, or [`None`] in Freeplay.
    fn loadout(&self) -> Option<Loadout>;
    /// Returns the local player's team choice representation.
    fn team_choice(&self) -> TeamChoice;
    /// Reports whether the local player's team is Spectator.
    fn is_spectating(&self) -> bool;
    /// Enables or disables collection of fixed-tick movement log entries.
    fn set_tick_logging(&mut self, enabled: bool);
    /// Drains and returns collected movement log entries.
    ///
    /// Disabling or already draining logging leaves no entries until logging is
    /// enabled again.
    fn take_tick_log(&mut self) -> Vec<TickLogEntry>;
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_sim::movement::player::TICK_DURATION;

    #[test]
    fn bomb_hud_formats_values() {
        let values = BTreeMap::from([
            ("round_state".into(), Value::Str("round".into())),
            ("clock_ms".into(), Value::Int(59_001)),
            ("health".into(), Value::Float(99.6)),
        ]);
        let hud = BombHud::from_values(&values);
        assert_eq!(hud.clock_text(), "1:00");
        assert_eq!(hud.health, 100);
        assert_eq!(hud.state_text(), "ROUND 0");
    }

    #[test]
    fn bomb_hud_parses_lobby_and_phase_fields() {
        let values = BTreeMap::from([
            ("match_state".into(), Value::Str("warmup".into())),
            ("round_state".into(), Value::Str("pre".into())),
            ("round".into(), Value::Int(1)),
            ("can_shoot".into(), Value::Bool(false)),
            ("ready".into(), Value::Bool(true)),
            ("carrier_pref".into(), Value::Bool(false)),
            ("spectating".into(), Value::Bool(true)),
        ]);
        let hud = BombHud::from_values(&values);
        assert_eq!(hud.state_text(), "WARMUP");
        assert_eq!(hud.round, 1);
        assert!(!hud.can_shoot);
        assert!(hud.ready);
        assert!(!hud.carrier_pref);
        assert!(hud.spectating);

        let mut hud = hud;
        hud.match_state = "playing".into();
        assert_eq!(hud.state_text(), "ROUND 1 - GET READY");
    }
    #[test]
    fn fixed_ticks_wait_until_commit() {
        let mut accumulator = FixedTickAccumulator::default();
        assert_eq!(
            accumulator
                .advance_ticks(TICK_DURATION * 2 + Duration::from_millis(2))
                .unwrap(),
            2
        );
        assert_eq!(
            accumulator.remainder,
            TICK_DURATION * 2 + Duration::from_millis(2)
        );
        accumulator.commit_remainder();
        assert_eq!(accumulator.remainder, Duration::from_millis(2));
    }
}
