//! Unified GameHost-backed sessions for Bomb and Freeplay.
//!
//! [`crate::session::LocalGameSession`] owns the local player, optional practice enemy, fixed
//! tick accumulator, movement state, HUD state, and loadout. Creation selects
//! the Bomb or Freeplay script and can start the local player as an active team
//! player or as a spectator.
//!
//! Tick advancement runs 8 ms fixed simulation steps. Movement input is supplied
//! as [`qf_sim::movement::walk::WalkCommand`], weapon input is sampled once for
//! the first complete tick, and sub-tick elapsed time is retained until the next
//! step. The [`crate::session::types::ClientSession`] adapter exposes snapshots
//! and step events while this type also provides direct team, spectator,
//! loadout, trace, and tick-log operations.

use std::collections::BTreeMap;
use std::sync::Arc;

use qf_content::assets::{AssetManager, AssetReference};
use qf_game::{BOMB_SCRIPT, FREEPLAY_SCRIPT, GameError, GameHost};
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{
    DynamicModelView, EntityAssetRequirements, Gametype, MoverPose, TriggerEvent,
};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP, PredictedEvent};
use qf_sim::movement::walk::{TickLogEntry, WalkCommand, WalkPlayer};

use crate::command::TeamChoice;
use crate::session::types::{
    BombHud, FixedTickAccumulator, GametypeKind, Loadout, SessionError, SpectatorMode,
};

const LOCKED_SPEED: i32 = 100;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;

fn opponent_idle_command(walk: &WalkPlayer) -> WalkCommand {
    WalkCommand {
        view_angles: walk.view_angles,
        ..WalkCommand::default()
    }
}

/// An embedded local player and match state backed by [`qf_game::GameHost`].
///
/// The same implementation drives Bomb and Freeplay sessions. Public event
/// fields accumulate presentation state until the
/// [`crate::session::types::ClientSession::step`] adapter drains them.
pub struct LocalGameSession {
    pub(crate) host: GameHost,
    pub(crate) gametype: GametypeKind,
    pub(crate) player: usize,
    pub(crate) opponent_slot: Option<usize>,
    pub(crate) spectator_mode: SpectatorMode,
    pub(crate) accumulator: FixedTickAccumulator,
    pub(crate) walk: WalkPlayer,
    pub(crate) unlocked_stats: Option<qf_sim::movement::pmove::PmoveStats>,
    pub(crate) tick_log: Option<Vec<TickLogEntry>>,
    /// Bomb primary, secondary, and carrier preference.
    pub loadout: Loadout,
    /// Latest parsed Bomb HUD dictionary.
    pub hud: BombHud,
    pub(crate) freeplay_can_shoot: bool,
    /// World-space explosion origins accumulated by tick/script events.
    pub explosions: Vec<Vec3>,
    /// Kills accumulated as `(attacker slot, victim slot, weapon)`.
    pub hud_kills: Vec<(Option<usize>, usize, WeaponId)>,
    /// Script announcements accumulated from round, match, and bomb events.
    pub hud_announcements: Vec<String>,
    pub(crate) last_fired_weapon: BTreeMap<usize, WeaponId>,
}

/// Per-frame events collected internally before conversion to [`crate::session::types::SessionEvents`].
#[derive(Debug, Default)]
pub struct BombFrameEvents {
    /// Number of fixed ticks executed for this frame.
    pub ticks: usize,
    /// Map-trigger events encountered by those ticks.
    pub triggers: Vec<TriggerEvent>,
    /// Weapon simulation events encountered by those ticks.
    pub weapons: Vec<WeaponEvent>,
    /// Predicted-movement events for the local player.
    pub movement: Vec<PredictedEvent>,
    /// Pickup visibility changes as `(pickup slot, visible)`.
    pub visibility: Vec<(usize, bool)>,
    /// Picked-up and respawned pickup events.
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    /// Sounds synthesized for pickup events.
    pub pickup_sounds: Vec<qf_sim::sound::SoundEvent>,
    /// General sound events emitted by the simulation.
    pub sounds: Vec<qf_sim::sound::SoundEvent>,
}

impl LocalGameSession {
    /// Creates a local session from a BSP and initial spawn configuration.
    ///
    /// `gametype` selects the Bomb or Freeplay host script. `initial_team`
    /// defaults to Spectator when [`None`]; spectator creation enables noclip,
    /// sets the local player non-alive, and initializes movement at
    /// `initial_spawn`. `seed` initializes host simulation randomness.
    ///
    /// When `enemy` is true, a second player is added on the opposite team
    /// (Beta for a spectator or Alpha local, Alpha for a Beta local). Bomb
    /// enemies also receive a ready command for lobby setup.
    ///
    /// Returns [`qf_game::GameError`] if script-host creation or player setup
    /// fails.
    pub fn new(
        gametype: GametypeKind,
        bsp: Arc<qf_content::bsp::Bsp>,
        initial_spawn: &NoclipPlayer,
        initial_team: Option<Team>,
        seed: u64,
        enemy: bool,
    ) -> Result<Self, GameError> {
        let (script, gametype_rule) = match gametype {
            GametypeKind::Bomb => (BOMB_SCRIPT, Gametype::bomb()),
            GametypeKind::Freeplay => (FREEPLAY_SCRIPT, Gametype::freeplay()),
        };
        let mut host = GameHost::from_bsp_for_gametype(script, bsp, &gametype_rule, seed)?;
        let local_team = initial_team.unwrap_or(Team::Spectator);
        let player = host.add_player(local_team)?;
        if local_team.is_spectator() {
            host.set_noclip(player, true);
            host.set_alive(player, false);
            host.edit_walk(player, |walk| {
                walk.state.origin = initial_spawn.position;
                walk.state.velocity = Vec3::ZERO;
                walk.adopt_view_angles(initial_spawn.view_angles);
                true
            });
            host.set_player_motion(
                player,
                initial_spawn.position,
                Vec3::ZERO,
                initial_spawn.view_angles.yaw,
                initial_spawn.view_angles.pitch,
            );
        }
        let enemy_team = match local_team {
            Team::Alpha => Team::Beta,
            Team::Beta => Team::Alpha,
            Team::Spectator => Team::Beta,
        };
        let opponent_slot = if enemy {
            let slot = host.add_player(enemy_team)?;
            if gametype == GametypeKind::Bomb {
                let _ = host.command(slot, "ready", "");
            }
            Some(slot)
        } else {
            None
        };
        let walk = host
            .walk(player)
            .unwrap_or_else(|| WalkPlayer::from_noclip(initial_spawn));
        let mut session = Self {
            host,
            gametype,
            player,
            opponent_slot,
            spectator_mode: SpectatorMode::FreeFly,
            accumulator: FixedTickAccumulator::default(),
            walk,
            unlocked_stats: None,
            tick_log: None,
            loadout: Loadout::default(),
            hud: BombHud::default(),
            freeplay_can_shoot: false,
            explosions: Vec::new(),
            hud_kills: Vec::new(),
            hud_announcements: Vec::new(),
            last_fired_weapon: BTreeMap::new(),
        };
        session.refresh_hud();
        Ok(session)
    }

    /// Creates a Bomb session at the origin with optional enemy setup.
    ///
    /// This convenience constructor is equivalent to [`Self::new`] with
    /// [`crate::session::GametypeKind::Bomb`], a zero-position noclip spawn, and `Some(team)`.
    /// The enemy is omitted when `enemy` is false.
    pub fn new_with_enemy(
        bsp: Arc<qf_content::bsp::Bsp>,
        team: Team,
        seed: u64,
        enemy: bool,
    ) -> Result<Self, GameError> {
        let spawn = NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: ViewAngles::ZERO,
        };
        Self::new(GametypeKind::Bomb, bsp, &spawn, Some(team), seed, enemy)
    }

    /// Creates a Bomb session for `team` without adding a practice enemy.
    pub fn new_bomb(
        bsp: Arc<qf_content::bsp::Bsp>,
        team: Team,
        seed: u64,
    ) -> Result<Self, GameError> {
        Self::new_with_enemy(bsp, team, seed, false)
    }

    /// Starts the Bomb match immediately, if this is a Bomb session.
    ///
    /// Freeplay sessions return `Ok(())` without invoking the host. Bomb script
    /// failures are returned as [`qf_game::GameError`], and successful starts refresh HUD
    /// state.
    pub fn force_start_match(&mut self) -> Result<(), GameError> {
        if self.gametype == GametypeKind::Bomb {
            self.host.start_match()?;
            self.refresh_hud();
        }
        Ok(())
    }

    pub(crate) fn refresh_hud(&mut self) {
        if self.gametype == GametypeKind::Bomb {
            if let Some((hud, carrier_pref)) =
                super::hud_sync::refresh_bomb_hud(&mut self.host, self.player)
            {
                self.loadout.carrier_pref = carrier_pref != 0;
                self.hud = hud;
            }
        } else if let Some(can_shoot) =
            super::hud_sync::refresh_freeplay_hud(&mut self.host, self.player)
        {
            self.freeplay_can_shoot = can_shoot;
        }
    }
    pub(crate) fn push_opponent_idle_input(&mut self) {
        let Some(slot) = self.opponent_slot else {
            return;
        };
        if let Some(command) = self
            .host
            .walk(slot)
            .map(|walk| opponent_idle_command(&walk))
        {
            self.host.push_input(slot, command);
        }
        self.host.push_weapon_input(slot, PlayerInput::default());
    }
    /// Returns the local match rules selected at construction.
    pub fn gametype(&self) -> GametypeKind {
        self.gametype
    }
    /// Installs an asset manager used by the GameHost.
    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.host.set_asset_manager(assets);
    }
    /// Returns the asset manager currently installed on the host.
    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.host.asset_manager()
    }
    /// Returns static references for assets used by the loaded map.
    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.host.static_asset_references()
    }
    /// Returns asset requirements for entities owned by this session.
    pub fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        self.host.entity_asset_requirements()
    }
    /// Returns current dynamic-model views.
    pub fn dynamic_models(&self) -> Vec<DynamicModelView> {
        self.host.dynamic_models()
    }
    /// Returns speaker sound names available from the loaded host content.
    pub fn speaker_sounds(&self) -> Vec<String> {
        self.host.speaker_sounds()
    }
    /// Returns initial speaker events queued by the host at session creation.
    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.host.initial_speaker_events()
    }
    /// Returns speaker warnings reported by host content loading.
    pub fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        self.host.speaker_warnings()
    }
    /// Returns mover sound specifications for animated map entities.
    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.host.mover_sound_specs()
    }
    /// Reports whether the local player's team is Spectator.
    pub fn is_spectating(&self) -> bool {
        self.host.player(self.player).team.is_spectator()
    }
    /// Returns the zero-based host slot assigned to the local player.
    pub fn player_id(&self) -> usize {
        self.player
    }
    /// Reports whether the local player is walking rather than spectating or noclipping.
    ///
    /// This is false for a spectator team and when noclip was enabled directly
    /// on the local host slot.
    pub fn is_walking(&self) -> bool {
        !self.is_spectating() && !self.host.noclip(self.player)
    }
    /// Returns the local walk state when this player is walking.
    ///
    /// Spectators and explicitly noclipped players return [`None`].
    pub fn walk(&self) -> Option<&WalkPlayer> {
        self.is_walking().then_some(&self.walk)
    }

    /// Returns the camera eye position and view angles.
    ///
    /// Walking players use their eye position and camera angles. Spectators
    /// follow a living chase target when that mode is active; free-fly
    /// spectators use the local origin plus 30 world units of eye height.
    /// The returned arrays are `[x, y, z]` in world units and
    /// `[pitch, yaw, roll]` in degrees.
    pub fn view(&self) -> ([f32; 3], [f32; 3]) {
        if self.is_spectating() {
            if let SpectatorMode::Chase { target } = self.spectator_mode
                && let Some(walk) = self.host.walk(target)
                && self.living_chase_targets().contains(&target)
            {
                return (walk.eye_position().to_array(), walk.view_angles.to_array());
            }
            let mut eye = self.walk.state.origin;
            eye[2] += NOCLIP_EYE_HEIGHT;
            return (eye.to_array(), self.walk.view_angles.to_array());
        }
        (
            self.walk.eye_position().to_array(),
            self.walk.view_angles.to_array(),
        )
    }

    /// Returns the current camera subject velocity in simulation units per second.
    ///
    /// Walking players return their movement velocity. Spectator chase mode
    /// returns the chased player's velocity; free-fly spectator velocity is
    /// [`qf_math::Vec3::ZERO`].
    pub fn velocity(&self) -> Vec3 {
        if self.is_spectating() {
            if let SpectatorMode::Chase { target } = self.spectator_mode
                && let Some(walk) = self.host.walk(target)
            {
                return walk.state.velocity;
            }
            return Vec3::ZERO;
        }
        self.walk.state.velocity
    }

    /// Returns the current zoom timer in milliseconds.
    ///
    /// It is `0` unless the local player is in walking movement.
    pub fn zoom_time(&self) -> i32 {
        if self.is_walking() {
            self.walk.state.stats.zoom_time
        } else {
            0
        }
    }
    /// Returns the local inventory, or the inventory of a valid chase target.
    ///
    /// Free-fly spectators and other spectators without a living target return
    /// [`None`].
    pub fn inventory(&self) -> Option<Inventory> {
        if self.is_spectating() {
            if let SpectatorMode::Chase { target } = self.spectator_mode
                && self.living_chase_targets().contains(&target)
            {
                return self.host.inventory(target);
            }
            return None;
        }
        self.host.inventory(self.player)
    }
    /// Returns current projectile views for the host simulation.
    pub fn projectiles(&self) -> Vec<Projectile> {
        self.host.projectiles()
    }
    /// Returns current poses for moving map entities.
    pub fn movers(&self) -> Vec<MoverPose> {
        self.host.movers()
    }
    /// Enables or disables noclip for the local host player.
    pub fn set_noclip(&mut self, noclip: bool) {
        self.host.set_noclip(self.player, noclip);
    }
    /// Sets the alive state of the local host player.
    pub fn set_alive(&mut self, alive: bool) {
        self.host.set_alive(self.player, alive);
    }
    /// Enables or disables fixed-tick movement logging.
    ///
    /// Enabling replaces the log with a new empty vector. Disabling removes it;
    /// subsequent calls to [`Self::take_tick_log`] return an empty vector.
    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }
    /// Drains currently collected fixed-tick movement entries.
    ///
    /// Entries are recorded only while the local player is neither spectating
    /// nor noclipping and the host has a last simulation outcome. Draining
    /// returns the entries and resets the internal buffer to empty.
    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    /// Lists living, team-playing players other than the local host slot.
    pub fn living_chase_targets(&self) -> Vec<usize> {
        (0..self.host.player_count())
            .filter(|&id| id != self.player)
            .filter(|&id| {
                let player = self.host.player(id);
                player.team.is_playing() && player.alive
            })
            .collect()
    }

    /// Cycles to the next living chase target.
    ///
    /// Non-spectators are ignored. With no living target, spectator mode becomes
    /// [`crate::session::SpectatorMode::FreeFly`]. Otherwise, target slots wrap through the
    /// [`Self::living_chase_targets`] list.
    pub fn cycle_chase_target(&mut self) {
        if !self.is_spectating() {
            return;
        }
        let targets = self.living_chase_targets();
        if targets.is_empty() {
            self.spectator_mode = SpectatorMode::FreeFly;
            return;
        }
        let next = match self.spectator_mode {
            SpectatorMode::Chase { target } => {
                let index = targets.iter().position(|&id| id == target).unwrap_or(0);
                targets[(index + 1) % targets.len()]
            }
            SpectatorMode::FreeFly => targets[0],
        };
        self.spectator_mode = SpectatorMode::Chase { target: next };
    }

    /// Toggles between free-fly spectator view and the first living chase target.
    ///
    /// Switching from chase to free-fly copies the target origin and angles into
    /// the local noclip pose when that target walk exists. Switching from free-fly enters chase mode only
    /// when at least one living target is available. Non-spectators are ignored.
    pub fn toggle_spectator_mode(&mut self) {
        if !self.is_spectating() {
            return;
        }
        match self.spectator_mode {
            SpectatorMode::Chase { target } => {
                if let Some(walk) = self.host.walk(target) {
                    let origin = walk.state.origin;
                    let yaw = walk.view_angles.yaw;
                    let pitch = walk.view_angles.pitch;
                    self.host.edit_walk(self.player, |local| {
                        local.state.origin = origin;
                        local.state.velocity = Vec3::ZERO;
                        local.adopt_view_angles(ViewAngles::new(pitch, yaw, 0.0));
                        true
                    });
                    self.host
                        .set_player_motion(self.player, origin, Vec3::ZERO, yaw, pitch);
                }
                self.spectator_mode = SpectatorMode::FreeFly;
            }
            SpectatorMode::FreeFly => {
                if let Some(&target) = self.living_chase_targets().first() {
                    self.spectator_mode = SpectatorMode::Chase { target };
                }
            }
        }
    }

    pub(crate) fn advance_chase_target(&mut self) {
        if !self.is_spectating() {
            return;
        }
        if let SpectatorMode::Chase { target } = self.spectator_mode {
            let targets = self.living_chase_targets();
            if targets.contains(&target) {
                return;
            }
            self.spectator_mode = targets
                .first()
                .copied()
                .map(|target| SpectatorMode::Chase { target })
                .unwrap_or(SpectatorMode::FreeFly);
        }
    }

    /// Returns the local host player's team as a client team choice.
    pub fn team_choice(&self) -> TeamChoice {
        match self.host.player(self.player).team {
            Team::Alpha => TeamChoice::Alpha,
            Team::Beta => TeamChoice::Beta,
            Team::Spectator => TeamChoice::Spectator,
        }
    }

    /// Changes the local player's team or spectator state.
    ///
    /// [`crate::command::TeamChoice::AnyTeam`] chooses Alpha if it currently has no more
    /// players than Beta, otherwise Beta. Spectator choice enables noclip and
    /// disables local alive state. Team choices disable noclip and, if a practice
    /// enemy exists, move that enemy to the opposite team. Bomb lobby enemy
    /// readiness is refreshed as needed.
    ///
    /// Returns [`crate::session::SessionError::Game`] if a team or enemy change fails.
    pub fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError> {
        let target = match choice {
            TeamChoice::Alpha => Team::Alpha,
            TeamChoice::Beta => Team::Beta,
            TeamChoice::AnyTeam => {
                let mut alpha = 0;
                let mut beta = 0;
                for id in 0..self.host.player_count() {
                    if id == self.player {
                        continue;
                    }
                    match self.host.player(id).team {
                        Team::Alpha => alpha += 1,
                        Team::Beta => beta += 1,
                        Team::Spectator => {}
                    }
                }
                if alpha <= beta {
                    Team::Alpha
                } else {
                    Team::Beta
                }
            }
            TeamChoice::Spectator => Team::Spectator,
        };
        self.host.change_team(self.player, target)?;
        if target.is_spectator() {
            self.spectator_mode = SpectatorMode::FreeFly;
            self.host.set_noclip(self.player, true);
            self.host.set_alive(self.player, false);
        } else {
            self.spectator_mode = SpectatorMode::FreeFly;
            self.host.set_noclip(self.player, false);
            if let Some(opponent) = self.opponent_slot {
                self.host.change_team(opponent, target.other())?;
                if self.gametype == GametypeKind::Bomb
                    && matches!(self.hud.match_state.as_str(), "warmup" | "countdown")
                {
                    let _ = self.host.command(opponent, "ready", "");
                }
            }
        }
        self.refresh_hud();
        Ok(())
    }

    /// Sends a valid Bomb primary-weapon pair to the script.
    ///
    /// Invalid or repeated weapons and Freeplay sessions leave the local
    /// loadout unchanged. Script failures are returned as
    /// [`crate::session::SessionError::Game`]; successful script commands update the in-memory
    /// pair.
    pub fn set_primary(&mut self, pair: [&'static str; 2]) -> Result<(), SessionError> {
        if self.gametype == GametypeKind::Bomb
            && let Some(args) = Loadout::primary_args(pair)
            && self.host.command(self.player, "primary", &args)?
        {
            self.loadout.primary = pair;
        }
        self.refresh_hud();
        Ok(())
    }

    /// Sends a valid Bomb secondary weapon to the script.
    ///
    /// Unsupported names and Freeplay sessions leave the local loadout
    /// unchanged. Script failures are returned as [`crate::session::SessionError::Game`].
    pub fn set_secondary(&mut self, weapon: &'static str) -> Result<(), SessionError> {
        if self.gametype == GametypeKind::Bomb
            && Loadout::is_valid_secondary(weapon)
            && self.host.command(self.player, "secondary", weapon)?
        {
            self.loadout.secondary = weapon;
        }
        self.refresh_hud();
        Ok(())
    }

    /// Sets whether this Bomb player prefers to carry the bomb.
    ///
    /// Freeplay sessions ignore the request. Bomb script command errors are
    /// returned as [`crate::session::SessionError::Game`]. After the host command
    /// returns without an error, the local preference and HUD are refreshed,
    /// including when the script reports `Ok(false)`.
    pub fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError> {
        if self.gametype == GametypeKind::Bomb {
            self.host
                .command(self.player, "carrier", if enabled { "on" } else { "off" })?;
            self.loadout.carrier_pref = enabled;
            self.refresh_hud();
        }
        Ok(())
    }

    /// Toggles ready state during Bomb warmup or countdown.
    ///
    /// Spectators and Bomb phases outside warmup/countdown ignore the request.
    pub fn toggle_ready(&mut self) -> Result<(), SessionError> {
        if self.gametype == GametypeKind::Bomb
            && !self.is_spectating()
            && matches!(self.hud.match_state.as_str(), "warmup" | "countdown")
        {
            self.host.command(self.player, "toggleready", "")?;
            self.refresh_hud();
        }
        Ok(())
    }

    /// Sends a named GameHost command and reports whether the script accepted it.
    ///
    /// Script rejection (`Ok(false)`) and GameHost script errors both produce
    /// `false`; errors are printed to stderr rather than returned. Accepted
    /// commands refresh HUD state before returning `true`.
    pub fn command(&mut self, name: &str, args: &str) -> bool {
        match self.host.command(self.player, name, args) {
            Ok(true) => {
                self.refresh_hud();
                true
            }
            Ok(false) => false,
            Err(error) => {
                eprintln!("{name}: {error}");
                false
            }
        }
    }

    /// Applies or restores movement restrictions from match or player state.
    ///
    /// If the host has movement locked or the local player is dead, walking
    /// movement is reduced to speed `100`, dash speed is removed, and jump,
    /// dash, and wall-jump features are disabled. The original `PmoveStats` are
    /// saved and restored when restrictions end. Spectators are not locked.
    pub fn apply_movement_lock(&mut self) {
        let locked = !self.is_spectating()
            && (self.host.movement_locked() || !self.host.player(self.player).alive);
        self.host.edit_walk(self.player, |walk| {
            let stats = &mut walk.state.stats;
            match (locked, self.unlocked_stats) {
                (true, None) => {
                    self.unlocked_stats = Some(*stats);
                    stats.max_speed = LOCKED_SPEED;
                    stats.dash_speed = 0;
                    stats.features &= !(PMFEAT_JUMP | PMFEAT_DASH | PMFEAT_WALLJUMP);
                    true
                }
                (false, Some(saved)) => {
                    *stats = saved;
                    self.unlocked_stats = None;
                    true
                }
                _ => false,
            }
        });
        if let Some(walk) = self.host.walk(self.player) {
            self.walk = walk;
        }
    }

    /// Reports whether the local player is allowed to fire.
    ///
    /// Spectators never return `true`. Freeplay requires both the Freeplay HUD
    /// shooting flag and an alive host player; Bomb requires the synchronized
    /// Bomb HUD shooting flag and an alive host player.
    pub fn can_shoot(&self) -> bool {
        if self.is_spectating() {
            return false;
        }
        match self.gametype {
            GametypeKind::Freeplay => {
                self.freeplay_can_shoot && self.host.player(self.player).alive
            }
            GametypeKind::Bomb => self.hud.can_shoot && self.host.player(self.player).alive,
        }
    }

    /// Traces a collision box through the local host world.
    ///
    /// `start`, `mins`, `maxs`, and `end` use the simulation's world coordinates.
    /// The result reports the first solid contact or the end position for an
    /// unobstructed sweep.
    pub fn trace_solid(
        &self,
        start: Vec3,
        mins: Vec3,
        maxs: Vec3,
        end: Vec3,
    ) -> qf_sim::movement::pmove::PmTrace {
        self.host.trace_solid(start, mins, maxs, end)
    }

    /// Returns alive host-player counts as `(Alpha, Beta)`.
    ///
    /// Spectator players are excluded.
    pub fn team_alive_counts(&self) -> (i32, i32) {
        let mut counts = (0, 0);
        for id in 0..self.host.player_count() {
            let player = self.host.player(id);
            if player.alive {
                match player.team {
                    Team::Alpha => counts.0 += 1,
                    Team::Beta => counts.1 += 1,
                    Team::Spectator => {}
                }
            }
        }
        counts
    }

    /// Returns all host-player counts as `(Alpha, Beta)`.
    ///
    /// Spectator players are excluded.
    pub fn team_counts(&self) -> (usize, usize) {
        let mut counts = (0, 0);
        for id in 0..self.host.player_count() {
            match self.host.player(id).team {
                Team::Alpha => counts.0 += 1,
                Team::Beta => counts.1 += 1,
                Team::Spectator => {}
            }
        }
        counts
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn opponent_idle_command_keeps_its_view_without_moving_or_acting() {
        let walk = WalkPlayer::from_noclip(&NoclipPlayer {
            position: Vec3::new(10.0, 20.0, 24.0),
            view_angles: ViewAngles::new(15.0, 235.0, 0.0),
        });
        assert_eq!(
            opponent_idle_command(&walk),
            WalkCommand {
                view_angles: walk.view_angles,
                ..WalkCommand::default()
            }
        );
    }
}
