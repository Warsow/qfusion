//! Unified local GameHost-backed session for Bomb and Freeplay.

use std::collections::BTreeMap;
use std::sync::Arc;

use qf_content::assets::{AssetManager, AssetReference};
use qf_game::{BOMB_SCRIPT, FREEPLAY_SCRIPT, GameError, GameHost};
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::{Inventory, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{
    DynamicModelView, EnemyView, EntityAssetRequirements, Gametype, MoverPose, TriggerEvent,
};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP, PredictedEvent};
use qf_sim::movement::walk::{TickLogEntry, WalkPlayer};

use crate::command::TeamChoice;
use crate::session::types::{
    BombHud, FixedTickAccumulator, GametypeKind, Loadout, SessionError, SpectatorMode,
};

const LOCKED_SPEED: i32 = 100;
const NOCLIP_EYE_HEIGHT: f32 = 30.0;

pub struct LocalGameSession {
    pub(crate) host: GameHost,
    pub(crate) gametype: GametypeKind,
    pub(crate) player: usize,
    pub(crate) enemy_slot: Option<usize>,
    pub(crate) spectator_mode: SpectatorMode,
    pub(crate) accumulator: FixedTickAccumulator,
    pub(crate) walk: WalkPlayer,
    pub(crate) unlocked_stats: Option<qf_sim::movement::pmove::PmoveStats>,
    pub(crate) tick_log: Option<Vec<TickLogEntry>>,
    pub loadout: Loadout,
    pub hud: BombHud,
    pub(crate) freeplay_can_shoot: bool,
    pub explosions: Vec<Vec3>,
    pub hud_kills: Vec<(Option<usize>, usize, WeaponId)>,
    pub hud_announcements: Vec<String>,
    pub(crate) last_fired_weapon: BTreeMap<usize, WeaponId>,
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

impl LocalGameSession {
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
        let enemy_slot = if enemy {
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
            enemy_slot,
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

    pub fn new_bomb(
        bsp: Arc<qf_content::bsp::Bsp>,
        team: Team,
        seed: u64,
    ) -> Result<Self, GameError> {
        Self::new_with_enemy(bsp, team, seed, false)
    }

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
    pub fn gametype(&self) -> GametypeKind {
        self.gametype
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
    pub fn is_spectating(&self) -> bool {
        self.host.player(self.player).team.is_spectator()
    }
    pub fn player_id(&self) -> usize {
        self.player
    }
    pub fn is_walking(&self) -> bool {
        !self.is_spectating() && !self.host.noclip(self.player)
    }
    pub fn walk(&self) -> Option<&WalkPlayer> {
        self.is_walking().then_some(&self.walk)
    }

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

    pub fn zoom_time(&self) -> i32 {
        if self.is_walking() {
            self.walk.state.stats.zoom_time
        } else {
            0
        }
    }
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
    pub fn set_tick_logging(&mut self, enabled: bool) {
        self.tick_log = enabled.then(Vec::new);
    }
    pub fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.tick_log
            .as_mut()
            .map(std::mem::take)
            .unwrap_or_default()
    }

    pub fn living_chase_targets(&self) -> Vec<usize> {
        (0..self.host.player_count())
            .filter(|&id| id != self.player)
            .filter(|&id| {
                let player = self.host.player(id);
                player.team.is_playing() && player.alive
            })
            .collect()
    }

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

    pub fn team_choice(&self) -> TeamChoice {
        match self.host.player(self.player).team {
            Team::Alpha => TeamChoice::Alpha,
            Team::Beta => TeamChoice::Beta,
            Team::Spectator => TeamChoice::Spectator,
        }
    }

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
            if let Some(enemy) = self.enemy_slot {
                self.host.change_team(enemy, target.other())?;
                if self.gametype == GametypeKind::Bomb
                    && matches!(self.hud.match_state.as_str(), "warmup" | "countdown")
                {
                    let _ = self.host.command(enemy, "ready", "");
                }
            }
        }
        self.refresh_hud();
        Ok(())
    }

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

    pub fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError> {
        if self.gametype == GametypeKind::Bomb {
            self.host
                .command(self.player, "carrier", if enabled { "on" } else { "off" })?;
            self.loadout.carrier_pref = enabled;
            self.refresh_hud();
        }
        Ok(())
    }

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

    pub fn trace_solid(
        &self,
        start: Vec3,
        mins: Vec3,
        maxs: Vec3,
        end: Vec3,
    ) -> qf_sim::movement::pmove::PmTrace {
        self.host.trace_solid(start, mins, maxs, end)
    }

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
