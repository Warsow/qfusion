//! Unified active-session variants.
//!
//! [`crate::session::ActiveSession`] is the enum used to wrap the local session implementation
//! behind one client-session type. It currently has a [`crate::session::ActiveSession::Local`]
//! variant and delegates the [`ClientSession`]
//! operations and solid traces to that contained session.

use std::sync::Arc;
use std::time::Duration;

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::PlayerInput;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};
use qf_sim::movement::pmove::PmoveState;
use qf_sim::movement::walk::{TickLogEntry, WalkCommand};

use super::LocalGameSession;
use crate::command::TeamChoice;
use crate::content::LoadedMap;
use crate::session::types::{
    AudioInitData, ClientSession, GametypeKind, Loadout, SessionError, SessionSnapshot,
    SessionStepOutput, SpectatorMode,
};

/// Wrapper for the currently supported active client session implementations.
pub enum ActiveSession {
    /// A session backed by an embedded [`crate::session::LocalGameSession`].
    Local(Box<LocalGameSession>),
}

impl ActiveSession {
    fn session(&self) -> &LocalGameSession {
        match self {
            Self::Local(session) => session,
        }
    }

    fn session_mut(&mut self) -> &mut LocalGameSession {
        match self {
            Self::Local(session) => session,
        }
    }

    /// Traces a box from `start` to `end` against the contained local session.
    ///
    /// `mins` and `maxs` are the collision box bounds and are expressed in the
    /// same simulation coordinate system as the trace positions. The returned
    /// [`qf_sim::movement::pmove::PmTrace`] describes the first solid hit (or
    /// the end position if nothing blocks the sweep).
    pub fn trace_solid(
        &self,
        start: qf_math::Vec3,
        mins: qf_math::Vec3,
        maxs: qf_math::Vec3,
        end: qf_math::Vec3,
    ) -> qf_sim::movement::pmove::PmTrace {
        self.session().trace_solid(start, mins, maxs, end)
    }
}

impl ClientSession for ActiveSession {
    fn set_asset_manager(&mut self, a: Arc<AssetManager>) {
        self.session_mut().set_asset_manager(a)
    }
    fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.session().asset_manager()
    }
    fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.session().static_asset_references()
    }
    fn entity_asset_requirements(&self) -> Vec<EntityAssetRequirements> {
        self.session().entity_asset_requirements()
    }
    fn audio_init_data(&self) -> Option<AudioInitData> {
        self.session().audio_init_data()
    }
    fn movers(&self) -> Vec<MoverPose> {
        self.session().movers()
    }
    fn step(
        &mut self,
        map: &LoadedMap,
        elapsed: Duration,
        walk: WalkCommand,
        take: &mut dyn FnMut() -> PlayerInput,
    ) -> Result<SessionStepOutput, SessionError> {
        self.session_mut().step(map, elapsed, walk, take)
    }
    fn snapshot(&mut self) -> SessionSnapshot {
        self.session_mut().snapshot()
    }
    fn walk_state(&mut self) -> Option<PmoveState> {
        self.session_mut().walk_state()
    }
    fn is_walking(&mut self) -> bool {
        self.session().is_walking()
    }
    fn can_shoot(&self) -> bool {
        self.session().can_shoot()
    }
    fn zoom_time(&mut self) -> i32 {
        self.session_mut().zoom_time()
    }
    fn view(&mut self) -> ([f32; 3], [f32; 3]) {
        self.session_mut().view()
    }
    fn set_team(&mut self, choice: TeamChoice) -> Result<(), SessionError> {
        self.session_mut().set_team(choice)
    }
    fn gametype(&self) -> GametypeKind {
        self.session().gametype()
    }
    fn set_carrier_pref(&mut self, enabled: bool) -> Result<(), SessionError> {
        self.session_mut().set_carrier_pref(enabled)
    }
    fn toggle_ready(&mut self) -> Result<(), SessionError> {
        self.session_mut().toggle_ready()
    }
    fn cycle_chase_target(&mut self) {
        self.session_mut().cycle_chase_target()
    }
    fn toggle_spectator_mode(&mut self) {
        self.session_mut().toggle_spectator_mode()
    }
    fn spectator_mode(&self) -> Option<SpectatorMode> {
        self.session().spectator_mode()
    }
    fn set_primary(&mut self, primary: [&'static str; 2]) -> Result<(), SessionError> {
        self.session_mut().set_primary(primary)
    }
    fn set_secondary(&mut self, secondary: &'static str) -> Result<(), SessionError> {
        self.session_mut().set_secondary(secondary)
    }
    fn game_command(&mut self, name: &str, args: &str) -> Result<(), SessionError> {
        self.session_mut().game_command(name, args)
    }
    fn loadout(&self) -> Option<Loadout> {
        self.session().loadout()
    }
    fn team_choice(&self) -> TeamChoice {
        self.session().team_choice()
    }
    fn is_spectating(&self) -> bool {
        self.session().is_spectating()
    }
    fn set_tick_logging(&mut self, enabled: bool) {
        self.session_mut().set_tick_logging(enabled)
    }
    fn take_tick_log(&mut self) -> Vec<TickLogEntry> {
        self.session_mut().take_tick_log()
    }
}
