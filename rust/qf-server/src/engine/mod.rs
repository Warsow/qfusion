mod context;
mod facade;

use std::sync::Arc;

use qf_content::bsp::{Bsp, Model, entities::Entity};
use qf_protocol::{
    GametypeHudWire, GametypeOptionDef, LocalPlayerSnap, PlayerRosterEntry, ServerFlags, SlotId,
};
use qf_sim::{
    combat::{PlayerInput, Team},
    entities::ReplicationDelta,
    movement::walk::WalkCommand,
};

use crate::{bot::BotProgram, gametype::GametypeProgram};

#[derive(Debug)]
pub struct ServerError(String);

impl ServerError {
    pub(crate) fn new(message: impl Into<String>) -> Self {
        Self(message.into())
    }
}

impl std::fmt::Display for ServerError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl std::error::Error for ServerError {}

pub type ServerResult<T> = Result<T, ServerError>;

pub struct ServerConfig {
    pub seed: u64,
    pub max_clients: u8,
    pub flags: ServerFlags,
}

pub struct MatchInput {
    pub slot: SlotId,
    pub walk: WalkCommand,
    pub weapon: PlayerInput,
    pub cmd_seq: u32,
}

pub struct MatchCommand {
    pub slot: SlotId,
    pub name: String,
    pub args: String,
}

pub struct PublishedFrame {
    pub server_tick: u32,
    pub replication: ReplicationDelta,
    pub locals: Vec<(SlotId, LocalPlayerSnap)>,
    pub roster: Vec<PlayerRosterEntry>,
    pub roster_views: Arc<Vec<(SlotId, Vec<PlayerRosterEntry>)>>,
    pub hud: Vec<(SlotId, GametypeHudWire)>,
    pub projectile_views: Arc<Vec<(SlotId, Vec<qf_sim::combat::Projectile>)>>,
}

pub struct ServerMatch {
    inner: facade::Impl,
}

impl ServerMatch {
    pub fn from_bsp(
        config: ServerConfig,
        bsp: Arc<Bsp>,
        gametype: Box<dyn GametypeProgram>,
    ) -> ServerResult<Self> {
        facade::Impl::from_bsp(config, bsp, gametype).map(|inner| Self { inner })
    }

    pub fn with_world(
        config: ServerConfig,
        world: Arc<dyn GameWorld>,
        models: Arc<dyn GameModels>,
        entities: &[Entity],
        catalog_models: &[Model],
        gametype: Box<dyn GametypeProgram>,
    ) -> ServerResult<Self> {
        facade::Impl::with_world(config, world, models, entities, catalog_models, gametype)
            .map(|inner| Self { inner })
    }

    pub fn add_human(&mut self, slot: SlotId, name: String, team: Team) -> ServerResult<()> {
        self.inner.add_human(slot, name, team)
    }

    pub fn add_bot(
        &mut self,
        slot: SlotId,
        name: String,
        bot: Box<dyn BotProgram>,
    ) -> ServerResult<()> {
        self.inner.add_bot(slot, name, bot)
    }

    pub fn remove(&mut self, slot: SlotId) -> ServerResult<()> {
        self.inner.remove(slot)
    }

    pub(crate) fn rename_player(&mut self, slot: SlotId, name: String) -> ServerResult<()> {
        self.inner.rename_player(slot, name)
    }

    pub fn command(&mut self, command: MatchCommand) -> ServerResult<bool> {
        self.inner.command(command)
    }

    pub(crate) fn command_with_result_id(
        &mut self,
        command: MatchCommand,
        result_id: u64,
    ) -> ServerResult<bool> {
        self.inner.command_with_result_id(command, result_id)
    }

    pub(crate) fn drain_command_results(&mut self) -> Vec<(u64, bool)> {
        self.inner.drain_command_results()
    }

    pub(crate) fn toggle_noclip_with_result_id(
        &mut self,
        slot: SlotId,
        result_id: u64,
    ) -> ServerResult<bool> {
        self.inner.toggle_noclip_with_result_id(slot, result_id)
    }

    pub fn start_match(&mut self) -> ServerResult<()> {
        self.inner.start_match()
    }

    pub fn tick(&mut self, inputs: &[MatchInput]) -> ServerResult<()> {
        self.inner.tick(inputs)
    }

    pub fn frame(&self, base_tick: Option<u32>) -> ServerResult<PublishedFrame> {
        self.inner.frame(base_tick)
    }

    pub fn options_schema(&mut self) -> ServerResult<Vec<GametypeOptionDef>> {
        self.inner.options_schema()
    }

    pub fn option_values(&mut self, slot: SlotId) -> ServerResult<Vec<(String, String)>> {
        self.inner.option_values(slot)
    }

    pub fn drain_events(&mut self) -> Vec<qf_protocol::NetGameEvent> {
        self.inner.drain_events()
    }

    pub(crate) fn filter_events_for_recipient(
        &self,
        slot: SlotId,
        events: &[qf_protocol::NetGameEvent],
    ) -> Vec<qf_protocol::NetGameEvent> {
        self.inner.filter_events_for_recipient(slot, events)
    }

    pub fn state_hash(&self) -> u64 {
        self.inner.state_hash()
    }

    pub fn slot_kind(&self, slot: SlotId) -> SlotKind {
        self.inner.slot_kind(slot)
    }

    pub fn published_tick(&self) -> u32 {
        self.inner.published_tick()
    }
}

pub trait GameWorld: qf_sim::movement::pmove::PmoveWorld + Send + Sync {}
impl<T> GameWorld for T where T: qf_sim::movement::pmove::PmoveWorld + Send + Sync {}

pub trait GameModels: qf_sim::entities::BrushModels + Send + Sync {}
impl<T> GameModels for T where T: qf_sim::entities::BrushModels + Send + Sync {}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SlotKind {
    Empty,
    Human,
    Bot,
}
