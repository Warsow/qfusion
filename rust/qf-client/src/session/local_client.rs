//! [`crate::session::types::ClientSession`] implementation for local game sessions.
//!
//! This adapter converts the GameHost-backed [`crate::session::LocalGameSession`] into
//! public step output and snapshots. A successful step drains frame-local
//! explosion, kill, and announcement queues; a snapshot refreshes HUD state,
//! resolves chase/spectator state, and collects world and player information.

use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::PlayerInput;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};

use crate::command::TeamChoice;
use crate::content::LoadedMap;
use crate::session::types::{
    AudioInitData, ClientSession, GametypeKind, Loadout, SessionError, SessionEvents,
    SessionPlayer, SessionSnapshot, SessionStepOutput, SpectatorMode,
};

use super::LocalGameSession;
impl ClientSession for LocalGameSession {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        LocalGameSession::set_asset_manager(self, assets);
    }
    fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        LocalGameSession::asset_manager(self)
    }
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        LocalGameSession::static_asset_references(self)
    }
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        LocalGameSession::entity_asset_requirements(self)
    }
    fn audio_init_data(&self) -> Option<AudioInitData> {
        Some(AudioInitData {
            assets: self.asset_manager()?,
            static_assets: self.static_asset_references()?,
            speaker_sounds: self.speaker_sounds(),
            initial_speaker_events: self.initial_speaker_events(),
            speaker_warnings: self.speaker_warnings(),
            mover_specs: self.mover_sound_specs(),
        })
    }
    fn movers(&self) -> Vec<MoverPose> {
        LocalGameSession::movers(self)
    }
    fn step(
        &mut self,
        _map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError> {
        let (frame, respawned, teleported) = self.advance_core(elapsed, walk, take_weapon_input)?;
        let events = SessionEvents {
            ticks: frame.ticks,
            triggers: frame.triggers,
            weapons: frame.weapons,
            movement: frame.movement,
            visibility: frame.visibility,
            pickup_events: frame.pickup_events,
            pickup_sounds: frame.pickup_sounds,
            sounds: frame.sounds,
        };
        let kills = std::mem::take(&mut self.hud_kills)
            .into_iter()
            .map(
                |(attacker, victim, weapon)| crate::session::types::KillFeedEntry {
                    attacker,
                    victim,
                    weapon,
                },
            )
            .collect();
        let announcements = std::mem::take(&mut self.hud_announcements);
        let explosions = std::mem::take(&mut self.explosions);
        let chasing = matches!(self.spectator_mode(), Some(SpectatorMode::Chase { .. }));
        Ok(SessionStepOutput {
            events,
            view_rewritten: teleported || respawned || chasing,
            explosions,
            kills,
            announcements,
        })
    }
    fn snapshot(&mut self) -> SessionSnapshot {
        self.refresh_hud();
        self.advance_chase_target();
        let spectating = self.is_spectating();
        let mut chase_target = None;
        let mut chase_target_name = None;
        let mut chase_team = None;
        let (eye, sim_angles) = self.view();
        let (health, armor, alive, inventory) = if spectating {
            match self.spectator_mode {
                SpectatorMode::Chase { target }
                    if self.living_chase_targets().contains(&target) =>
                {
                    let player = self.host.player(target);
                    chase_target = Some(target);
                    chase_target_name = Some(format!("PLAYER {}", target + 1));
                    chase_team = Some(player.team);
                    (
                        player.health.round() as i32,
                        player.armor.round() as i32,
                        player.alive,
                        self.host.inventory(target),
                    )
                }
                _ => (0, 0, false, None),
            }
        } else {
            let player = self.host.player(self.player);
            (
                player.health.round() as i32,
                player.armor.round() as i32,
                player.alive,
                self.host.inventory(self.player),
            )
        };

        let mut players = Vec::new();
        for id in 0..self.host.player_count() {
            let player = self.host.player(id);
            players.push(SessionPlayer {
                slot: id,
                name: if self.opponent_slot == Some(id) {
                    "ENEMY".to_owned()
                } else {
                    format!("PLAYER {}", id + 1)
                },
                team: player.team,
                origin: player.origin,
                yaw: player.yaw,
                pitch: player.pitch,
                alive: player.alive,
                is_local: id == self.player,
            });
        }

        let spectator_mode = if spectating {
            Some(self.spectator_mode)
        } else {
            None
        };
        let match_state = if self.gametype == GametypeKind::Bomb {
            self.hud.match_state.clone()
        } else {
            "playing".to_owned()
        };
        let is_ready = self.gametype == GametypeKind::Bomb && self.hud.ready;
        let can_ready = self.gametype == GametypeKind::Bomb
            && !spectating
            && matches!(match_state.as_str(), "warmup" | "countdown");

        SessionSnapshot {
            gametype: self.gametype,
            match_state,
            is_ready,
            can_ready,
            spectator_mode,
            chase_target,
            chase_target_name,
            chase_team,
            team_counts: self.team_counts(),
            local_slot: self.player,
            local_team: self.host.player(self.player).team,
            eye,
            sim_view_angles: sim_angles,
            velocity: self.velocity(),
            zoom_time: self.zoom_time(),
            health,
            armor,
            alive,
            is_walking: self.is_walking(),
            is_spectating: spectating,
            can_shoot: self.can_shoot(),
            inventory,
            projectiles: self.projectiles(),
            movers: self.movers(),
            dynamic_models: self.dynamic_models(),
            entity_assets: self.entity_asset_requirements(),
            players,
            team_alive_counts: self.team_alive_counts(),
            team_choice: self.team_choice(),
            bomb_hud: (self.gametype == GametypeKind::Bomb).then(|| self.hud.clone()),
            loadout: (self.gametype == GametypeKind::Bomb).then(|| self.loadout.clone()),
        }
    }
    fn walk_state(&mut self) -> Option<PmoveState> {
        if self.is_walking() {
            Some(self.walk.state)
        } else {
            None
        }
    }
    fn is_walking(&mut self) -> bool {
        LocalGameSession::is_walking(self)
    }
    fn can_shoot(&self) -> bool {
        LocalGameSession::can_shoot(self)
    }
    fn zoom_time(&mut self) -> i32 {
        LocalGameSession::zoom_time(self)
    }
    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        LocalGameSession::view(self)
    }
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError> {
        LocalGameSession::set_team(self, choice)
    }
    fn gametype(&self) -> GametypeKind {
        LocalGameSession::gametype(self)
    }
    fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError> {
        LocalGameSession::set_carrier_pref(self, enabled)
    }
    fn toggle_ready(&mut self) -> Result<(), SessionError> {
        LocalGameSession::toggle_ready(self)
    }
    fn cycle_chase_target(&mut self) {
        LocalGameSession::cycle_chase_target(self)
    }
    fn toggle_spectator_mode(&mut self) {
        LocalGameSession::toggle_spectator_mode(self)
    }
    fn spectator_mode(&self) -> Option<SpectatorMode> {
        if self.is_spectating() {
            Some(self.spectator_mode)
        } else {
            None
        }
    }
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError> {
        LocalGameSession::set_primary(self, primary)
    }
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError> {
        LocalGameSession::set_secondary(self, secondary)
    }
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError> {
        self.command(name, args);
        Ok(())
    }
    fn loadout(&self) -> Option<Loadout> {
        (self.gametype == GametypeKind::Bomb).then(|| self.loadout.clone())
    }
    fn team_choice(&self) -> TeamChoice {
        LocalGameSession::team_choice(self)
    }
    fn is_spectating(&self) -> bool {
        LocalGameSession::is_spectating(self)
    }
    fn set_tick_logging(&mut self, enabled: bool) {
        LocalGameSession::set_tick_logging(self, enabled)
    }
    fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        LocalGameSession::take_tick_log(self)
    }
}
