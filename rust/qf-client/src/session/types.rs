//! Shared values used by active network client sessions.
//!
//! [`crate::session::FixedTickAccumulator`] converts elapsed wall time into complete 8 ms ticks.
//! [`crate::session::SessionEvents`] and [`crate::session::SessionStepOutput`] describe the latest
//! network-authoritative update, while [`crate::session::SessionSnapshot`] is the point-in-time
//! presentation state consumed by the application.

use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_math::Vec3;
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{DynamicModelView, EntityAssetRequirements, MoverPose, TriggerEvent};
use qf_sim::movement::player::StepError;
use qf_sim::movement::walk::WalkCommand;
use qf_sim::sound::{MoverSound, SoundEvent, SpeakerWarning};

use crate::command::TeamChoice;
pub use crate::session::loadout::Loadout;

/// The server-authoritative gametype carried by snapshots and content metadata.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum GametypeKind {
    /// Objective bomb match.
    Bomb,
    /// Free-movement or practice match.
    Freeplay,
    /// A server-defined gametype whose script-specific behavior remains server-authoritative.
    Custom(String),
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

/// Synchronized built-in Bomb HUD values parsed from an authoritative network payload.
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
    /// Returns [`qf_sim::movement::player::StepError`] if adding the duration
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
    pub fn advance_ticks(&mut self, elapsed: Duration) -> Result<usize, StepError> {
        self.remainder = self
            .remainder
            .checked_add(elapsed)
            .ok_or(StepError::ElapsedTimeOverflow)?;
        usize::try_from(
            self.remainder.as_nanos() / qf_sim::movement::player::TICK_DURATION.as_nanos(),
        )
        .map_err(|_| StepError::TooManyTicks)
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
    /// Recipient-filtered authoritative trigger events with their authorized actor origins.
    pub triggers: Vec<TriggerEvent>,
    /// Weapon simulation events encountered during the represented ticks.
    pub weapons: Vec<WeaponEvent>,
    /// Predicted-movement events for the local player.
    pub movement: Vec<qf_sim::movement::pmove::PredictedEvent>,
    /// Authorized authoritative movement events attributed to remote or local actors.
    pub attributed_movement: Vec<AttributedMovementEvent>,
    /// Pickup visibility changes as `(pickup slot, visible)` pairs.
    pub visibility: Vec<(usize, bool)>,
    /// Detailed pickup state changes, such as pick-up or respawn.
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    /// Locally synthesized sounds associated with pickup changes.
    pub pickup_sounds: Vec<SoundEvent>,
    /// General simulation sound events.
    pub sounds: Vec<SoundEvent>,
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

/// One nonspatial roster record. It carries no pose, inventory, or other spatial authorization.
#[derive(Clone, Debug, PartialEq)]
pub struct SessionRosterEntry {
    /// Zero-based server player slot.
    pub slot: usize,
    /// Replicated display name, or a stable slot label when the server omitted it.
    pub name: String,
    /// Authoritative team.
    pub team: Team,
    /// Whether the player is alive.
    pub alive: bool,
    /// Whether the player is ready in the lobby.
    pub ready: bool,
    /// Whether the slot is controlled by a bot.
    pub is_bot: bool,
    /// Whether the player carries the objective.
    pub is_carrier: bool,
    /// Whether this entry represents the local player.
    pub is_local: bool,
}

/// Actor-attributed movement presentation with an authorized source position.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct AttributedMovementEvent {
    /// Zero-based host slot of the actor.
    pub actor: usize,
    /// Authoritative movement event.
    pub kind: qf_sim::movement::pmove::PredictedEvent,
    /// Actor origin supplied by the authorized wire event.
    pub origin: Vec3,
}

/// Recipient-filtered actual damage feedback from the authority.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum CombatFeedback {
    /// Damage applied to the local recipient.
    VictimDamage { victim: usize, applied_damage: f32 },
    /// Damage applied to a victim by the local recipient.
    HitConfirm {
        attacker: usize,
        victim: usize,
        applied_damage: f32,
    },
}

/// Events and queued presentation effects produced by one session step.
#[derive(Debug, Default)]
pub struct SessionStepOutput {
    /// Simulation and movement events collected while advancing fixed ticks.
    pub events: SessionEvents,
    /// Recording lifecycle event raised during this step, if any.
    pub recorder_event: Option<crate::session::RecorderEvent>,
    /// Whether rendering should rewrite the camera or player view.
    ///
    /// This is set for respawns, teleport triggers, and chase-spectator state.
    pub view_rewritten: bool,
    /// World-space origins of explosions produced during the step.
    pub explosions: Vec<Vec3>,
    /// Kill-feed entries produced during the step.
    pub kills: Vec<KillFeedEntry>,
    /// Recipient-filtered actual damage/hit feedback.
    pub combat_feedback: Vec<CombatFeedback>,
    /// Latest authoritative nonspatial roster metadata, including pose-redacted players.
    pub roster: Vec<SessionRosterEntry>,
    /// One-shot movement edges whose command reached the UDP socket.
    pub committed_action_edges: (bool, bool),
    /// Whether a role/team/alive transition requires neutralizing pending UI input.
    pub input_reset: bool,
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
    /// Initial map-speaker loops confirmed for this built-in content setup.
    pub initial_speaker_events: Vec<SoundEvent>,
    /// Speaker warnings discovered while loading the session.
    pub speaker_warnings: Vec<SpeakerWarning>,
    /// Mover sound specifications for animated map entities.
    pub mover_specs: Vec<MoverSound>,
}

/// Lightweight player description included in a [`crate::session::SessionSnapshot`].
#[derive(Clone, Debug, PartialEq)]
pub struct SessionPlayer {
    /// Zero-based server player slot.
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

/// Complete point-in-time state returned by the active network session snapshot.
#[derive(Clone, Debug)]
pub struct SessionSnapshot {
    /// Active built-in or custom server gametype.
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
    /// Descriptions of players with a non-redacted authoritative pose.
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

/// Frame input projected into fresh and catch-up fixed ticks.
#[derive(Clone, Copy, Debug)]
pub struct SessionInput {
    /// First-tick movement, including any pending jump/dash tap.
    pub walk: WalkCommand,
    /// Physical held movement used by later catch-up ticks.
    pub held_walk: WalkCommand,
    /// Pending F3 jump and dash edges, committed only after socket handoff.
    pub action_edges: (bool, bool),
    /// Actual physical fire-button level, excluding a released tap latch.
    pub fire_held: Option<bool>,
    /// Non-consuming weapon input used only for zero-tick presentation preview.
    pub preview_weapon: PlayerInput,
}

impl SessionInput {
    /// Adapts a legacy combined walk command with no explicit tap metadata.
    pub fn from_walk(walk: WalkCommand) -> Self {
        Self {
            walk,
            held_walk: walk,
            action_edges: (false, false),
            fire_held: None,
            preview_weapon: PlayerInput::default(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_sim::movement::player::TICK_DURATION;

    #[test]
    fn custom_gametype_keeps_its_server_name() {
        let gametype = GametypeKind::Custom("arena_script".into());
        assert_eq!(gametype, GametypeKind::Custom("arena_script".into()));
        assert_ne!(gametype, GametypeKind::Bomb);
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
