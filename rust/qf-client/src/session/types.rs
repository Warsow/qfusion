use std::collections::BTreeMap;
use std::fmt;
use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_game::GameError;
use qf_math::Vec3;
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId};
use qf_sim::entities::{
    DynamicModelView, EnemyView, EntityAssetRequirements, MoverPose, TriggerEvent,
};
use qf_sim::movement::player::StepError;
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};
use qf_sim::sim::SimEvent;
use qf_sim::sound::{MoverSound, SoundEvent, SpeakerWarning};
use qf_sim::value::Value;

use crate::command::TeamChoice;
use crate::content::LoadedMap;

pub use crate::session::loadout::Loadout;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GametypeKind {
    Bomb,
    Freeplay,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SpectatorMode {
    FreeFly,
    Chase { target: usize },
}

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
    pub plant_site: String,
    pub progress: f32,
    pub winner: i64,
    pub can_shoot: bool,
    pub ready: bool,
    pub carrier_pref: bool,
    pub spectating: bool,
}

impl BombHud {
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

    pub fn clock_text(&self) -> String {
        let seconds = (self.clock_ms.max(0) + 999) / 1000;
        format!("{}:{:02}", seconds / 60, seconds % 60)
    }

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

    pub fn role_text(&self) -> &'static str {
        if self.attacker { "ATTACK" } else { "DEFEND" }
    }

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

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct FixedTickAccumulator {
    pub remainder: Duration,
}

impl FixedTickAccumulator {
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

    pub fn commit_remainder(&mut self) {
        let tick = qf_sim::movement::player::TICK_DURATION.as_nanos();
        self.remainder = Duration::from_nanos((self.remainder.as_nanos() % tick) as u64);
    }
}

#[derive(Debug, Default)]
pub struct SessionEvents {
    pub ticks: usize,
    pub triggers: Vec<TriggerEvent>,
    pub weapons: Vec<WeaponEvent>,
    pub movement: Vec<qf_sim::movement::pmove::PredictedEvent>,
    pub visibility: Vec<(usize, bool)>,
    pub pickup_events: Vec<qf_sim::combat::pickups::PickupEvent>,
    pub pickup_sounds: Vec<SoundEvent>,
    pub sounds: Vec<SoundEvent>,
}

impl SessionEvents {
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

#[derive(Clone, Debug, PartialEq)]
pub struct KillFeedEntry {
    pub attacker: Option<usize>,
    pub victim: usize,
    pub weapon: WeaponId,
}

#[derive(Debug, Default)]
pub struct SessionStepOutput {
    pub events: SessionEvents,
    pub view_rewritten: bool,
    pub explosions: Vec<Vec3>,
    pub kills: Vec<KillFeedEntry>,
    pub announcements: Vec<String>,
}

#[derive(Clone)]
pub struct AudioInitData {
    pub assets: Arc<AssetManager>,
    pub static_assets: Arc<[AssetReference]>,
    pub speaker_sounds: Vec<String>,
    pub initial_speaker_events: Vec<SoundEvent>,
    pub speaker_warnings: Vec<SpeakerWarning>,
    pub mover_specs: Vec<MoverSound>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SessionPlayer {
    pub slot: usize,
    pub name: String,
    pub team: Team,
    pub origin: Vec3,
    pub yaw: f32,
    pub pitch: f32,
    pub alive: bool,
    pub is_local: bool,
}

#[derive(Clone, Debug)]
pub struct SessionSnapshot {
    pub gametype: GametypeKind,
    pub match_state: String,
    pub is_ready: bool,
    pub can_ready: bool,
    pub spectator_mode: Option<SpectatorMode>,
    pub chase_target: Option<usize>,
    pub chase_target_name: Option<String>,
    pub chase_team: Option<Team>,
    pub team_counts: (usize, usize),
    pub local_slot: usize,
    pub local_team: Team,
    pub eye: [f32; 3],
    pub sim_view_angles: [f32; 3],
    pub velocity: Vec3,
    pub zoom_time: i32,
    pub health: i32,
    pub armor: i32,
    pub alive: bool,
    pub is_walking: bool,
    pub is_spectating: bool,
    pub can_shoot: bool,
    pub inventory: Option<Inventory>,
    pub projectiles: Vec<Projectile>,
    pub movers: Vec<MoverPose>,
    pub dynamic_models: Vec<DynamicModelView>,
    pub enemies: Vec<EnemyView>,
    pub entity_assets: Vec<EntityAssetRequirements>,
    pub players: Vec<SessionPlayer>,
    pub team_alive_counts: (i32, i32),
    pub team_choice: TeamChoice,
    pub bomb_hud: Option<BombHud>,
    pub loadout: Option<Loadout>,
}

#[derive(Clone, Copy, Debug)]
pub struct SessionInput {
    pub walk: WalkCommand,
    pub weapon_first_tick: PlayerInput,
    pub can_shoot: bool,
}

#[derive(Debug)]
pub enum SessionError {
    Step(StepError),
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

pub trait ClientSession {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>);
    fn asset_manager(&self) -> Option<Arc<AssetManager>>;
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>>;
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements>;
    fn audio_init_data(&self) -> Option<AudioInitData>;
    fn movers(&self) -> Vec<MoverPose>;
    fn step(
        &mut self,
        map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError>;
    fn snapshot(&mut self) -> SessionSnapshot;
    fn walk_state(&mut self) -> Option<PmoveState>;
    fn is_walking(&mut self) -> bool;
    fn can_shoot(&self) -> bool;
    fn zoom_time(&mut self) -> i32;
    fn view(&mut self) -> ([f32; 3], [f32; 3]);
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError>;
    fn gametype(&self) -> GametypeKind;
    fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError>;
    fn toggle_ready(&mut self) -> Result<(), SessionError>;
    fn cycle_chase_target(&mut self);
    fn toggle_spectator_mode(&mut self);
    fn spectator_mode(&self) -> Option<SpectatorMode>;
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError>;
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError>;
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError>;
    fn loadout(&self) -> Option<Loadout>;
    fn team_choice(&self) -> TeamChoice;
    fn is_spectating(&self) -> bool;
    fn set_tick_logging(&mut self, enabled: bool);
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
