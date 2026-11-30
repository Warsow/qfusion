//! Unified active session variants.

use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::PlayerInput;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};

use super::{BombSession, FreeplaySession};
use crate::command::TeamChoice;
use crate::content::LoadedMap;
use crate::session::types::{
    AudioInitData, ClientSession, Loadout, SessionError, SessionSnapshot, SessionStepOutput,
};

pub enum ActiveSession {
    Bomb(Box<BombSession>),
    Freeplay(Box<FreeplaySession>),
    // Network(Box<NetworkSession>) can be added here without changing the existing interface.
}

impl ClientSession for ActiveSession {
    fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        match self {
            Self::Bomb(session) => session.set_asset_manager(assets),
            Self::Freeplay(session) => session.set_asset_manager(assets),
        }
    }
    fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        match self {
            Self::Bomb(session) => session.asset_manager(),
            Self::Freeplay(session) => session.asset_manager(),
        }
    }
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        match self {
            Self::Bomb(session) => session.static_asset_references(),
            Self::Freeplay(session) => session.static_asset_references(),
        }
    }
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        match self {
            Self::Bomb(session) => session.entity_asset_requirements(),
            Self::Freeplay(session) => session.entity_asset_requirements(),
        }
    }
    fn audio_init_data(&self) -> Option<AudioInitData> {
        match self {
            Self::Bomb(session) => session.audio_init_data(),
            Self::Freeplay(session) => session.audio_init_data(),
        }
    }
    fn movers(&self) -> Vec<MoverPose> {
        match self {
            Self::Bomb(session) => session.movers(),
            Self::Freeplay(session) => session.movers(),
        }
    }
    fn step(
        &mut self,
        map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take_weapon_input: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError> {
        match self {
            Self::Bomb(session) => session.step(map, elapsed, walk, take_weapon_input),
            Self::Freeplay(session) => session.step(map, elapsed, walk, take_weapon_input),
        }
    }
    fn snapshot(&mut self) -> SessionSnapshot {
        match self {
            Self::Bomb(session) => session.snapshot(),
            Self::Freeplay(session) => session.snapshot(),
        }
    }
    fn walk_state(&mut self) -> Option<PmoveState> {
        match self {
            Self::Bomb(session) => session.walk_state(),
            Self::Freeplay(session) => session.walk_state(),
        }
    }
    fn is_walking(&mut self) -> bool {
        match self {
            Self::Bomb(session) => session.is_walking(),
            Self::Freeplay(session) => session.is_walking(),
        }
    }
    fn can_shoot(&self) -> bool {
        match self {
            Self::Bomb(session) => session.can_shoot(),
            Self::Freeplay(session) => session.can_shoot(),
        }
    }
    fn zoom_time(&mut self) -> i32 {
        match self {
            Self::Bomb(session) => session.zoom_time(),
            Self::Freeplay(session) => session.zoom_time(),
        }
    }
    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        match self {
            Self::Bomb(session) => session.view(),
            Self::Freeplay(session) => session.view(),
        }
    }
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError> {
        match self {
            Self::Bomb(session) => {
                session.set_team(choice);
                Ok(())
            }
            Self::Freeplay(session) => session.set_team(choice),
        }
    }
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError> {
        match self {
            Self::Bomb(session) => {
                session.set_primary(primary);
                Ok(())
            }
            Self::Freeplay(session) => session.set_primary(primary),
        }
    }
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError> {
        match self {
            Self::Bomb(session) => {
                session.set_secondary(secondary);
                Ok(())
            }
            Self::Freeplay(session) => session.set_secondary(secondary),
        }
    }
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError> {
        match self {
            Self::Bomb(session) => session.game_command(name, args),
            Self::Freeplay(session) => session.game_command(name, args),
        }
    }
    fn loadout(&self) -> Option<Loadout> {
        match self {
            Self::Bomb(session) => session.loadout(),
            Self::Freeplay(session) => session.loadout(),
        }
    }
    fn team_choice(&self) -> TeamChoice {
        match self {
            Self::Bomb(session) => session.team_choice(),
            Self::Freeplay(session) => session.team_choice(),
        }
    }
    fn is_spectating(&self) -> bool {
        match self {
            Self::Bomb(session) => session.is_spectating(),
            Self::Freeplay(session) => session.is_spectating(),
        }
    }
    fn set_tick_logging(&mut self, enabled: bool) {
        match self {
            Self::Bomb(session) => session.set_tick_logging(enabled),
            Self::Freeplay(session) => session.set_tick_logging(enabled),
        }
    }
    fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        match self {
            Self::Bomb(session) => session.take_tick_log(),
            Self::Freeplay(session) => session.take_tick_log(),
        }
    }
}
