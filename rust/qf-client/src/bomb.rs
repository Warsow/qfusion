//! Local single-player Bomb and Defuse session: runs the engine's gametype host next to the
//! client's movement simulation and draws its HUD values. No window or GPU types here.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use qf_content::bsp::Bsp;
use qf_game::{BOMB_SCRIPT, GameError, GameHost};
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::{PlayerInput, Projectile, Team, WeaponEvent};
use qf_sim::entities::{MoverPose, TriggerEvent};
use qf_sim::movement::player::{NoclipPlayer, TICK_DURATION};
use qf_sim::movement::pmove::{
    PMFEAT_DASH, PMFEAT_JUMP, PMFEAT_WALLJUMP, PmoveStats, PredictedEvent,
};
use qf_sim::movement::walk::{WalkCommand, WalkPlayer};
use qf_sim::sim::SimEvent;
use qf_sim::value::Value;

use crate::hud::{Anchor, Canvas, HAnchor, Rect, Screen, VAnchor, text_size};
use crate::loadout::Loadout;
use crate::menu::TeamChoice;
use crate::weapon_input::WeaponInput;

const LOCKED_SPEED: i32 = 100;

pub struct BombSession {
    host: GameHost,
    player: usize,
    unlocked_stats: Option<PmoveStats>,
    spectating: bool,
    remainder: Duration,
    walk: WalkPlayer,
    /// Last accepted loadout choices (the script is authoritative).
    pub loadout: Loadout,
    pub hud: BombHud,
    /// Origins of explosions since the last drain, for client-only sound and light effects.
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
    pub fn new(bsp: Arc<Bsp>, team: Team, seed: u64) -> Result<Self, GameError> {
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
            remainder: Duration::ZERO,
            walk,
            loadout: Loadout::default(),
            hud,
            explosions: Vec::new(),
            hud_kills: Vec::new(),
            hud_announcements: Vec::new(),
            last_fired_weapon: BTreeMap::new(),
        })
    }

    pub fn set_asset_manager(&mut self, assets: Arc<qf_content::assets::AssetManager>) {
        self.host.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Option<Arc<qf_content::assets::AssetManager>> {
        self.host.asset_manager()
    }

    pub fn static_asset_references(&self) -> Option<Arc<[qf_content::assets::AssetReference]>> {
        self.host.static_asset_references()
    }

    pub fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        self.host.entity_asset_requirements()
    }

    pub fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        self.host.dynamic_models()
    }

    pub fn enemy_views(&self) -> Vec<qf_sim::entities::EnemyView> {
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

    pub fn hud_players(&self) -> Vec<crate::hud_runtime::HudPlayer> {
        use qf_content::hud::constants::{TEAM_ALPHA, TEAM_BETA};
        (0..self.host.player_count())
            .map(|id| {
                let player = self.host.player(id);
                crate::hud_runtime::HudPlayer {
                    id: id as i32 + 1,
                    name: format!("PLAYER {}", id + 1),
                    team: match player.team {
                        Team::Alpha => TEAM_ALPHA,
                        Team::Beta => TEAM_BETA,
                    },
                    origin: player.origin,
                    alive: player.alive,
                    is_self: id == self.player,
                }
            })
            .collect()
    }

    pub fn teammate_markers(
        &self,
        world: &qf_sim::movement::bsp_world::BspWorld<'_>,
        eye: Vec3,
    ) -> Vec<crate::hud_world_overlays::TeammateMarker> {
        use qf_sim::movement::pmove::{CONTENTS_SOLID, PmoveWorld};
        let own_team = self.host.player(self.player).team;
        (0..self.host.player_count())
            .filter_map(|id| {
                if id == self.player {
                    return None;
                }
                let player = self.host.player(id);
                if !player.alive || player.team != own_team {
                    return None;
                }
                let target = player.origin + Vec3::new(0.0, 0.0, 56.0);
                let trace = world.trace(eye, Vec3::ZERO, Vec3::ZERO, target, CONTENTS_SOLID);
                Some(crate::hud_world_overlays::TeammateMarker {
                    origin: player.origin,
                    is_carrier: false,
                    occluded: trace.fraction < 1.0,
                })
            })
            .collect()
    }
    pub fn is_walking(&self) -> bool {
        !self.host.noclip(self.player)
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

    pub fn advance_frame(
        &mut self,
        elapsed: Duration,
        command: WalkCommand,
        weapons: &mut WeaponInput,
    ) -> Result<(BombFrameEvents, bool), GameError> {
        profiling::scope!("client::bomb_advance_frame");
        let accumulated = self
            .remainder
            .checked_add(elapsed)
            .ok_or_else(|| GameError::Script("elapsed time overflow".into()))?;
        let ticks = accumulated.as_nanos() / TICK_DURATION.as_nanos();
        let ticks = usize::try_from(ticks)
            .map_err(|_| GameError::Script("too many fixed ticks in one frame".into()))?;

        self.host.push_input(self.player, command);
        let weapon_input = if ticks > 0 {
            weapons.take()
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
                    SimEvent::Pmove { slot, event } if slot as usize == self.player => {
                        frame.movement.push(event);
                    }
                    SimEvent::Trigger(trigger) => {
                        teleported |= matches!(trigger, TriggerEvent::Teleport { .. });
                        frame.triggers.push(trigger);
                    }
                    SimEvent::Weapon(event) => {
                        if let WeaponEvent::Fired { player, weapon, .. } = &event {
                            self.last_fired_weapon.insert(*player, *weapon);
                        }
                        frame.weapons.push(event);
                    }
                    SimEvent::Pickup { event, origin } => {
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
                    SimEvent::Sound(sound) => frame.sounds.push(sound),
                    SimEvent::Pmove { .. } => {}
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
                            _ => unreachable!(),
                        };
                        self.hud_announcements.push(text.to_owned());
                    }
                    _ => {}
                }
            }

            if let Some(walk) = self.host.walk(self.player) {
                self.walk = walk;
            }
        }
        if teleported {
            let view_angles = self.walk.view_angles;
            self.edit_walk(|walk| {
                walk.adopt_view_angles(view_angles);
                true
            });
        }

        self.remainder =
            Duration::from_nanos((accumulated.as_nanos() % TICK_DURATION.as_nanos()) as u64);
        if ticks > 0 {
            self.hud = self.host.with_hud(self.player, BombHud::from_values)?;
        }
        if self.spectating && self.hud.alive {
            self.command("suicide", "");
        }
        Ok((frame, respawned))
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
            self.walk = walk;
        }
    }

    /// Whether the gametype lets the local player shoot (alive, not spectating).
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
        match self.host.change_team(self.player, team) {
            Ok(()) => {
                if let Ok(hud) = self.host.with_hud(self.player, BombHud::from_values) {
                    self.hud = hud;
                }
            }
            Err(error) => eprintln!("team change: {error}"),
        }
    }
}

/// Snapshot of the gametype's HUD values for the local player.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct BombHud {
    pub match_state: String,
    pub round_state: String,
    pub round: i64,
    pub clock_ms: i64,
    pub score: [i64; 2],
    pub team: i64,
    pub attacker: bool,
    pub alive: bool,
    pub health: i64,
    pub armor: i64,
    pub carrying: bool,
    pub bomb: String,
    pub bomb_origin: Option<Vec3>,
    pub site: String,
    /// Letter of the bomb site the carrier currently stands in, empty otherwise.
    pub plant_site: String,
    pub progress: f32,
    pub winner: i64,
}

impl BombHud {
    pub fn from_values(values: &BTreeMap<String, Value>) -> Self {
        let int = |key: &str| match values.get(key) {
            Some(Value::Int(v)) => *v,
            Some(Value::Float(v)) => v.round() as i64,
            _ => 0,
        };
        let text = |key: &str| match values.get(key) {
            Some(Value::Str(v)) => v.clone(),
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
                Some(Value::Vec3(v)) => Some(*v),
                _ => None,
            },
            site: text("bomb_site"),
            plant_site: text("plant_site"),
            progress: match values.get("progress") {
                Some(Value::Float(v)) => *v as f32,
                _ => 0.0,
            },
            winner: match values.get("winner") {
                Some(Value::Int(v)) => *v,
                _ => -1,
            },
        }
    }

    pub fn clock_text(&self) -> String {
        let seconds = (self.clock_ms.max(0) + 999) / 1000;
        format!("{}:{:02}", seconds / 60, seconds % 60)
    }

    pub fn state_text(&self) -> String {
        match (self.match_state.as_str(), self.round_state.as_str()) {
            ("countdown", _) => "MATCH STARTING".into(),
            ("postmatch", _) => "MATCH OVER".into(),
            (_, "pre") => format!("ROUND {} - GET READY", self.round + 1),
            (_, "round") => format!("ROUND {}", self.round),
            (_, "finished" | "post") => "ROUND OVER".into(),
            _ => String::new(),
        }
    }

    pub fn role_text(&self) -> &'static str {
        if self.attacker { "ATTACK" } else { "DEFEND" }
    }

    pub fn bomb_text(&self) -> Option<String> {
        let site = &self.site;
        match self.bomb.as_str() {
            "carried" if self.carrying && !self.plant_site.is_empty() => Some(format!(
                "IN SITE {} - STAND STILL ON THE GROUND TO PLANT",
                self.plant_site
            )),
            "carried" if self.carrying => Some("YOU HAVE THE BOMB - G TO DROP".into()),
            "carried" => Some("BOMB CARRIED".into()),
            "dropping" | "dropped" => Some("BOMB DROPPED".into()),
            "planting" | "planted" => Some(format!("ARMING SITE {site}")),
            "armed" => Some(format!("BOMB ARMED SITE {site}")),
            "defused" => Some("BOMB DEFUSED".into()),
            "exploded" => Some("BOMB EXPLODED".into()),
            _ => None,
        }
    }

    pub fn draw(&self, screen: &Screen, canvas: &mut Canvas) {
        let pixel = 2.0 * screen.scale;
        let white = [1.0, 1.0, 1.0, 1.0];
        let centered = |canvas: &mut Canvas, text: &str, y: f32, scale: f32, color| {
            let anchor = Anchor {
                horizontal: HAnchor::Center,
                vertical: VAnchor::Top,
                margin: [0.0, 0.0],
            };
            let size = text_size(text.chars().count(), pixel * scale);
            let [x, _] = anchor.place(screen, size);
            canvas.shadowed_text(text, [x, y * screen.scale], pixel * scale, color);
        };
        let score = format!("ALPHA {} - {} BETA", self.score[0], self.score[1]);
        centered(canvas, &score, 8.0, 1.0, white);
        centered(canvas, &self.state_text(), 28.0, 1.0, white);
        centered(canvas, &self.clock_text(), 48.0, 2.0, white);
        centered(canvas, self.role_text(), 80.0, 1.0, [0.8, 0.8, 0.8, 1.0]);
        if let Some(text) = self.bomb_text() {
            let color = match self.bomb.as_str() {
                "armed" | "exploded" => [1.0, 0.3, 0.2, 1.0],
                "defused" => [0.3, 1.0, 0.4, 1.0],
                _ => [1.0, 0.9, 0.3, 1.0],
            };
            centered(canvas, &text, 100.0, 1.0, color);
        }
        if self.progress > 0.0 {
            let width = 200.0 * screen.scale;
            let height = 8.0 * screen.scale;
            let x = (screen.width - width) * 0.5;
            let y = 124.0 * screen.scale;
            canvas.rects.push(Rect {
                x,
                y,
                w: width,
                h: height,
                color: [0.0, 0.0, 0.0, 0.6],
            });
            canvas.rects.push(Rect {
                x,
                y,
                w: width * self.progress.clamp(0.0, 1.0),
                h: height,
                color: [1.0, 0.9, 0.3, 0.9],
            });
        }
        if self.winner >= 0 && self.match_state == "postmatch" {
            let name = if self.winner == 0 { "ALPHA" } else { "BETA" };
            centered(canvas, &format!("{name} WINS"), 150.0, 2.0, white);
        }
        let status = if self.alive {
            format!("HP {}  AR {}", self.health, self.armor)
        } else {
            "DEAD".into()
        };
        let anchor = Anchor {
            horizontal: HAnchor::Left,
            vertical: VAnchor::Bottom,
            margin: [16.0, 16.0],
        };
        let size = text_size(status.chars().count(), pixel * 2.0);
        let health_color = if self.health <= 25 {
            [1.0, 0.3, 0.2, 1.0]
        } else {
            white
        };
        canvas.shadowed_text(
            &status,
            anchor.place(screen, size),
            pixel * 2.0,
            health_color,
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn values(pairs: &[(&str, Value)]) -> BTreeMap<String, Value> {
        pairs
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect()
    }

    const SCREEN: Screen = Screen {
        width: 1280.0,
        height: 720.0,
        scale: 1.0,
    };

    #[test]
    fn parses_script_values() {
        let hud = BombHud::from_values(&values(&[
            ("round_state", Value::Str("round".into())),
            ("clock_ms", Value::Int(59_001)),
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

    #[test]
    fn draws_inside_the_screen() {
        let hud = BombHud {
            match_state: "playing".into(),
            round_state: "round".into(),
            round: 3,
            clock_ms: 30_000,
            alive: true,
            health: 100,
            armor: 100,
            bomb: "planting".into(),
            site: "B".into(),
            progress: 0.4,
            ..BombHud::default()
        };
        let mut canvas = Canvas::default();
        hud.draw(&SCREEN, &mut canvas);
        assert!(canvas.rects.len() > 100);
        for r in &canvas.rects {
            assert!(r.x >= 0.0 && r.y >= 0.0);
            assert!(r.x + r.w <= SCREEN.width && r.y + r.h <= SCREEN.height);
        }
    }
}
