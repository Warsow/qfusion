//! Local Bomb and Defuse session runner.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_game::{BOMB_SCRIPT, GameError, GameHost};
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::{PlayerInput, Projectile, Team, WeaponEvent};
use qf_sim::entities::{
    DynamicModelView, EnemyView, EntityAssetRequirements, MoverPose, TriggerEvent,
};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{
    PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP, PmoveState, PredictedEvent,
};
use qf_sim::movement::walk::{TickLogEntry, WalkCommand, WalkPlayer};

use crate::command::TeamChoice;
use crate::content::LoadedMap;
use crate::input::weapon::WeaponInput;
use crate::session::types::{
    AudioInitData, BombHud, ClientSession, FixedTickAccumulator, Loadout, SessionError,
    SessionEvents, SessionPlayer, SessionSnapshot, SessionStepOutput,
};

pub use crate::session::types::BombHud as Hud;

const LOCKED_SPEED: i32 = 100;

pub struct BombSession {
    host: GameHost,
    player: usize,
    unlocked_stats: Option<qf_sim::movement::pmove::PmoveStats>,
    spectating: bool,
    accumulator: FixedTickAccumulator,
    walk: WalkPlayer,
    pub loadout: Loadout,
    pub hud: BombHud,
    pub explosions: Vec<Vec3>,
    pub hud_kills: Vec<(Option<usize>, usize, qf_sim::combat::WeaponId)>,
    pub hud_announcements: Vec<String>,
    last_fired_weapon: BTreeMap<usize, qf_sim::combat::WeaponId>,
}

#[derive(Debug, Default)]
pub struct BombFrameEvents {
    pub ticks: usize,
    pub triggers: Vec<TriggerEvent>,
    pub weapons: Vec<WeaponEvent>,
    pub movement: Vec<PredictedEvent>,
    pub visibility: Vec<(usize, bool)>,
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    pub pickup_sounds: Vec<qf_sim::sound::SoundEvent>,
    pub sounds: Vec<qf_sim::sound::SoundEvent>,
}

impl BombSession {
    pub fn new(bsp: Arc<qf_content::bsp::Bsp>, team: Team, seed: u64) -> Result<Self, GameError> {
        let mut host = GameHost::from_bsp(BOMB_SCRIPT, bsp, seed)?;
        let player = host.add_player(team)?;
        host.start_match()?;
        let hud = host.with_hud(player, BombHud::from_values)?;
        let walk = host.walk(player).unwrap_or_else(|| {
            WalkPlayer::from_noclip(&NoclipPlayer {
                position: Vec3::ZERO,
                view_angles: ViewAngles::ZERO,
            })
        });
        Ok(Self {
            host,
            player,
            unlocked_stats: None,
            spectating: false,
            accumulator: FixedTickAccumulator::default(),
            walk,
            loadout: Loadout::default(),
            hud,
            explosions: Vec::new(),
            hud_kills: Vec::new(),
            hud_announcements: Vec::new(),
            last_fired_weapon: BTreeMap::new(),
        })
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.host.set_asset_manager(assets);
    }
    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.host.asset_manager()
    }
    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.host.static_asset_references()
    }
    pub fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        self.host.entity_asset_requirements()
    }
    pub fn dynamic_models(&self) -> Vec<DynamicModelView> {
        self.host.dynamic_models()
    }
    pub fn enemy_views(&self) -> Vec<EnemyView> {
        self.host.enemy_views()
    }
    pub fn speaker_sounds(&self) -> Vec<String> {
        self.host.speaker_sounds()
    }
    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.host.initial_speaker_events()
    }
    pub fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        self.host.speaker_warnings()
    }
    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.host.mover_sound_specs()
    }

    pub fn team_alive_counts(&self) -> (i32, i32) {
        let mut counts = (0, 0);
        for id in 0..self.host.player_count() {
            let player = self.host.player(id);
            if player.alive {
                match player.team {
                    Team::Alpha => counts.0 += 1,
                    Team::Beta => counts.1 += 1,
                }
            }
        }
        counts
    }

    pub fn is_spectating(&self) -> bool {
        self.spectating
    }
    pub fn player_id(&self) -> usize {
        self.player
    }
    pub fn walk(&self) -> Option<&WalkPlayer> {
        self.is_walking().then_some(&self.walk)
    }

    pub fn view(&self) -> ([f32; 3], [f32; 3]) {
        if self.is_walking() {
            (
                self.walk.eye_position().to_array(),
                self.walk.view_angles.to_array(),
            )
        } else {
            let mut eye = self.walk.state.origin;
            eye[2] += 30.0;
            (eye.to_array(), self.walk.view_angles.to_array())
        }
    }

    pub fn velocity(&self) -> Vec3 {
        if self.is_walking() {
            self.walk.state.velocity
        } else {
            Vec3::ZERO
        }
    }
    pub fn zoom_time(&self) -> i32 {
        if self.is_walking() {
            self.walk.state.stats.zoom_time
        } else {
            0
        }
    }
    pub fn inventory(&self) -> Option<qf_sim::combat::Inventory> {
        self.host.inventory(self.player)
    }
    pub fn projectiles(&self) -> Vec<Projectile> {
        self.host.projectiles()
    }
    pub fn movers(&self) -> Vec<MoverPose> {
        self.host.movers()
    }
    pub fn set_noclip(&mut self, noclip: bool) {
        self.host.set_noclip(self.player, noclip);
    }
    pub fn set_alive(&mut self, alive: bool) {
        self.host.set_alive(self.player, alive);
    }

    pub fn is_walking(&self) -> bool {
        !self.host.noclip(self.player)
    }

    pub fn edit_walk(&mut self, edit: impl FnOnce(&mut WalkPlayer) -> bool) {
        if !self.is_walking() {
            return;
        }
        let mut walk = self.walk.clone();
        if edit(&mut walk) {
            let replacement = walk.clone();
            self.host.edit_walk(self.player, |host_walk| {
                *host_walk = replacement;
                true
            });
            self.walk = walk;
        }
    }

    fn advance_core(
        &mut self,
        elapsed: Duration,
        command: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<(BombFrameEvents, bool, bool), SessionError> {
        let ticks = self.accumulator.advance_ticks(elapsed)?;
        self.host.push_input(self.player, command);
        let weapon_input = if ticks > 0 {
            take_weapon_input()
        } else {
            PlayerInput::default()
        };
        let mut frame = BombFrameEvents {
            ticks,
            ..BombFrameEvents::default()
        };
        let mut respawned = false;
        let mut teleported = false;
        for tick in 0..ticks {
            let input = if tick == 0 {
                weapon_input
            } else {
                PlayerInput {
                    select: None,
                    cycle: 0,
                    ..weapon_input
                }
            };
            self.host.push_weapon_input(self.player, input);
            self.host.tick()?;

            for event in self.host.take_sim_events() {
                match event {
                    qf_sim::sim::SimEvent::Pmove { slot, event }
                        if slot as usize == self.player =>
                    {
                        frame.movement.push(event)
                    }
                    qf_sim::sim::SimEvent::Trigger(trigger) => {
                        teleported |= matches!(trigger, TriggerEvent::Teleport { .. });
                        frame.triggers.push(trigger);
                    }
                    qf_sim::sim::SimEvent::Weapon(event) => {
                        if let WeaponEvent::Fired { player, weapon, .. } = &event {
                            self.last_fired_weapon.insert(*player, *weapon);
                        }
                        frame.weapons.push(event);
                    }
                    qf_sim::sim::SimEvent::Pickup { event, origin } => {
                        frame.pickup_events.push(event);
                        let (pickup, visible) = match event {
                            qf_sim::combat::pickups::PickupEvent::PickedUp { pickup, .. } => {
                                (pickup, false)
                            }
                            qf_sim::combat::pickups::PickupEvent::Respawned { pickup, .. } => {
                                (pickup, true)
                            }
                        };
                        frame.visibility.push((pickup, visible));
                        frame
                            .pickup_sounds
                            .push(qf_sim::sound::sound_for_pickup_event(
                                &event,
                                origin,
                                self.player,
                            ));
                    }
                    qf_sim::sim::SimEvent::Sound(sound) => frame.sounds.push(sound),
                    qf_sim::sim::SimEvent::Pmove { .. } => {}
                }
            }

            for event in self.host.take_events() {
                match event.kind.as_str() {
                    "spawn" if event.int("player") == Some(self.player as i64) => {
                        if let Some(origin) = event.vec3("origin") {
                            let yaw = event.float("yaw").unwrap_or(0.0) as f32;
                            self.edit_walk(|walk| {
                                walk.state.origin = origin;
                                walk.state.velocity = Vec3::ZERO;
                                walk.adopt_view_angles(ViewAngles::new(0.0, yaw, 0.0));
                                respawned = true;
                                true
                            });
                        }
                    }
                    "explosion" => {
                        if let Some(origin) = event.vec3("origin") {
                            self.explosions.push(origin);
                        }
                    }
                    "killed" => {
                        if let Some(victim) =
                            event.int("victim").and_then(|id| usize::try_from(id).ok())
                        {
                            let attacker = event
                                .int("attacker")
                                .and_then(|id| usize::try_from(id).ok());
                            let weapon = attacker
                                .and_then(|id| self.last_fired_weapon.get(&id).copied())
                                .unwrap_or(qf_sim::combat::WeaponId::Gunblade);
                            self.hud_kills.push((attacker, victim, weapon));
                        }
                    }
                    "round_won" | "match_won" | "bomb_planted" | "bomb_armed" | "bomb_defused"
                    | "bomb_exploded" => {
                        let text = match event.kind.as_str() {
                            "round_won" => "ROUND WON",
                            "match_won" => "MATCH WON",
                            "bomb_planted" => "BOMB PLANTED",
                            "bomb_armed" => "BOMB ARMED",
                            "bomb_defused" => "BOMB DEFUSED",
                            "bomb_exploded" => "BOMB EXPLODED",
                            _ => "",
                        };
                        self.hud_announcements.push(text.to_owned());
                    }
                    _ => {}
                }
            }

            if let Some(walk) = self.host.walk(self.player) {
                self.walk = walk.clone();
            }
        }
        if teleported {
            let view_angles = self.walk.view_angles;
            self.edit_walk(|walk| {
                walk.adopt_view_angles(view_angles);
                true
            });
        }
        self.accumulator.commit_remainder();
        if ticks > 0 {
            self.hud = self.host.with_hud(self.player, BombHud::from_values)?;
        }
        if self.spectating && self.hud.alive {
            self.command("suicide", "");
        }
        Ok((frame, respawned, teleported))
    }

    pub fn advance_frame(
        &mut self,
        elapsed: Duration,
        command: WalkCommand,
        weapons: &mut WeaponInput,
    ) -> Result<(BombFrameEvents, bool), GameError> {
        let mut take_weapon_input = || weapons.take();
        match self.advance_core(elapsed, command, &mut take_weapon_input) {
            Ok((frame, respawned, _)) => Ok((frame, respawned)),
            Err(SessionError::Game(error)) => Err(error),
            Err(SessionError::Step(error)) => Err(GameError::Script(error.to_string())),
        }
    }

    pub fn apply_movement_lock(&mut self) {
        let locked = self.host.movement_locked() || !self.hud.alive;
        let unlocked_stats = &mut self.unlocked_stats;
        self.host.edit_walk(self.player, |walk| {
            let stats = &mut walk.state.stats;
            match (locked, *unlocked_stats) {
                (true, None) => {
                    *unlocked_stats = Some(*stats);
                    stats.max_speed = LOCKED_SPEED;
                    stats.dash_speed = 0;
                    stats.features &= !(PMFEAT_JUMP | PMFEAT_DASH | PMFEAT_WALLJUMP);
                    true
                }
                (false, Some(saved)) => {
                    *stats = saved;
                    *unlocked_stats = None;
                    true
                }
                _ => false,
            }
        });
        if let Some(walk) = self.host.walk(self.player) {
            self.walk = walk.clone();
        }
    }

    pub fn can_shoot(&self) -> bool {
        self.hud.alive && !self.spectating
    }

    pub fn command(&mut self, name: &str, args: &str) -> bool {
        match self.host.command(self.player, name, args) {
            Ok(true) => {
                if let Ok(hud) = self.host.with_hud(self.player, BombHud::from_values) {
                    self.hud = hud;
                }
                true
            }
            Ok(false) => {
                println!("{name}: not allowed right now");
                false
            }
            Err(error) => {
                eprintln!("{name}: {error}");
                false
            }
        }
    }

    pub fn set_primary(&mut self, pair: [&'static str; 2]) {
        if let Some(args) = Loadout::primary_args(pair)
            && self.command("primary", &args)
        {
            self.loadout.primary = pair;
        }
    }

    pub fn set_secondary(&mut self, weapon: &'static str) {
        if Loadout::is_valid_secondary(weapon) && self.command("secondary", weapon) {
            self.loadout.secondary = weapon;
        }
    }

    pub fn team_choice(&self) -> TeamChoice {
        if self.spectating {
            return TeamChoice::Spectator;
        }
        match self.host.player(self.player).team {
            Team::Alpha => TeamChoice::Alpha,
            Team::Beta => TeamChoice::Beta,
        }
    }

    pub fn set_team(&mut self, choice: TeamChoice) {
        if choice == self.team_choice() {
            return;
        }
        let team = match choice {
            TeamChoice::Alpha => Team::Alpha,
            TeamChoice::Beta => Team::Beta,
            TeamChoice::Spectator => {
                self.spectating = true;
                self.set_noclip(true);
                return;
            }
        };
        self.spectating = false;
        self.set_noclip(false);
        if let Err(error) = self.host.change_team(self.player, team) {
            eprintln!("team change: {error}");
        }
        if let Ok(hud) = self.host.with_hud(self.player, BombHud::from_values) {
            self.hud = hud;
        }
    }
}

impl ClientSession for BombSession {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        BombSession::set_asset_manager(self, assets);
    }
    fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        BombSession::asset_manager(self)
    }
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        BombSession::static_asset_references(self)
    }
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        BombSession::entity_asset_requirements(self)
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
        BombSession::movers(self)
    }
    fn step(
        &mut self,
        _map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError> {
        self.set_alive(self.can_shoot());
        self.apply_movement_lock();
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
        Ok(SessionStepOutput {
            events,
            view_rewritten: teleported || respawned,
            explosions,
            kills,
            announcements,
        })
    }
    fn snapshot(&mut self) -> SessionSnapshot {
        let (eye, sim_angles) = self.view();
        let mut players = Vec::new();
        for id in 0..self.host.player_count() {
            let player = self.host.player(id);
            players.push(SessionPlayer {
                slot: id,
                name: format!("PLAYER {}", id + 1),
                team: player.team,
                origin: player.origin,
                alive: player.alive,
                is_local: id == self.player,
            });
        }
        let health = self.hud.health as i32;
        let armor = self.hud.armor as i32;
        SessionSnapshot {
            local_slot: self.player,
            local_team: self.host.player(self.player).team,
            eye,
            sim_view_angles: sim_angles,
            velocity: self.velocity(),
            zoom_time: self.zoom_time(),
            health,
            armor,
            alive: self.hud.alive,
            is_walking: self.is_walking(),
            is_spectating: self.spectating,
            can_shoot: self.can_shoot(),
            inventory: self.inventory(),
            projectiles: self.projectiles(),
            movers: self.movers(),
            dynamic_models: self.dynamic_models(),
            enemies: self.enemy_views(),
            entity_assets: self.entity_asset_requirements(),
            players,
            team_alive_counts: self.team_alive_counts(),
            team_choice: self.team_choice(),
            bomb_hud: Some(self.hud.clone()),
            loadout: Some(self.loadout.clone()),
        }
    }
    fn walk_state(&mut self) -> Option<PmoveState> {
        self.walk().map(|walk| walk.state)
    }
    fn is_walking(&mut self) -> bool {
        BombSession::is_walking(self)
    }
    fn can_shoot(&self) -> bool {
        BombSession::can_shoot(self)
    }
    fn zoom_time(&mut self) -> i32 {
        BombSession::zoom_time(self)
    }
    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        BombSession::view(self)
    }
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError> {
        self.set_team(choice);
        Ok(())
    }
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError> {
        self.set_primary(primary);
        Ok(())
    }
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError> {
        self.set_secondary(secondary);
        Ok(())
    }
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError> {
        self.command(name, args);
        Ok(())
    }
    fn loadout(&self) -> Option<Loadout> {
        Some(self.loadout.clone())
    }
    fn team_choice(&self) -> TeamChoice {
        BombSession::team_choice(self)
    }
    fn is_spectating(&self) -> bool {
        BombSession::is_spectating(self)
    }
    fn set_tick_logging(&mut self, _enabled: bool) {}
    fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        Vec::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_sim::value::Value;
    use std::collections::BTreeMap;

    fn values(pairs: &[(&str, Value)]) -> BTreeMap<String, Value> {
        pairs
            .iter()
            .map(|(key, value)| (key.to_string(), value.clone()))
            .collect()
    }

    #[test]
    fn parses_script_values() {
        let hud = BombHud::from_values(&values(&[
            ("round_state", Value::Str("round".into())),
            ("clock_ms", Value::Int(59001)),
            ("health", Value::Float(99.6)),
            ("alive", Value::Bool(true)),
            ("progress", Value::Float(0.5)),
        ]));
        assert_eq!(hud.clock_text(), "1:00");
        assert_eq!(hud.health, 100);
        assert!(hud.alive);
        assert_eq!(hud.progress, 0.5);
    }

    #[test]
    fn bomb_status_text() {
        let mut hud = BombHud::default();
        assert_eq!(hud.bomb_text(), None);
        hud.bomb = "carried".into();
        hud.carrying = true;
        assert_eq!(hud.bomb_text().unwrap(), "YOU HAVE THE BOMB - G TO DROP");
        hud.plant_site = "B".into();
        assert!(hud.bomb_text().unwrap().starts_with("IN SITE B"));
        hud.bomb = "armed".into();
        hud.site = "A".into();
        assert_eq!(hud.bomb_text().unwrap(), "BOMB ARMED SITE A");
    }
}
