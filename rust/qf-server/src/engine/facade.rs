use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet, VecDeque},
    sync::Arc,
};

use qf_content::bsp::{
    Bsp, Model, ModelPose,
    entities::{Entity, parse_entities},
};
use qf_math::{Angles, Vec3, ViewAngles, angle_to_short, short_to_angle};
use qf_protocol::{
    BombHudWire, GametypeHudWire, GametypeOptionDef, InventoryWire, LocalPlayerSnap, NetGameEvent,
    OptionKind, PlayerRosterEntry, PlayerRosterPose, S2CReliable, SlotId,
};
use qf_sim::{
    combat::{PlayerInput, Team, WeaponEvent, WeaponId},
    entities::{FiredSimTimer, MapSpawnFilter, ReplicationDelta},
    movement::{
        pmove::{CONTENTS_SOLID, PmoveStats},
        walk::{WalkCommand, WalkPlayer},
    },
    rng::Rng,
    sim::{Sim, SimEvent},
    value::Value,
};

use super::context::{
    BotAdapter, BotSnapshot, DamageAttribution, GameAccess, set_player_movement_locked,
    validate_bot_command,
};
use super::{
    GameModels, GameWorld, MatchCommand, MatchInput, PublishedFrame, ServerConfig, ServerError,
    ServerResult, SlotKind,
};
use crate::{
    bot::{BotDecision, BotProgram},
    gametype::{
        EntityCatalog, GametypeContext, GametypeProgram, HudValues, ObjectiveMarker, ScriptValue,
    },
};

const METADATA_HISTORY: usize = 257;
const PLAYER_LOS_CELLS: usize =
    qf_protocol::types::MAX_SLOTS as usize * qf_protocol::types::MAX_SLOTS as usize;
const ROSTER_VISIBLE_HOLD_TICKS: u32 = 32;
const WIRE_LOOKAHEAD_SECONDS: f32 = 0.08;
const WIRE_LOOKAHEAD_MAX_DISTANCE: f32 = 64.0;
const BOT_RNG_PURPOSE: u32 = 0xB07;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct VisibilityIdentity {
    revision: u64,
    team: Team,
    kind: SlotKind,
    alive: bool,
    noclip: bool,
    teleport_seq: u8,
}

#[derive(Clone, Copy, Debug)]
struct VisibilityRecord {
    last_visible_tick: u32,
    viewer: VisibilityIdentity,
    target: VisibilityIdentity,
}

struct SlotRecord {
    name: String,
    kind: SlotKind,
    bot: Option<Box<dyn BotProgram>>,
    bot_rng: Option<Rng>,
    last_cmd_seq: Option<u32>,
}

enum QueuedOperation {
    AddHuman {
        slot: u8,
        name: String,
        team: Team,
    },
    AddBot {
        slot: u8,
        name: String,
        bot: Box<dyn BotProgram>,
    },
    Remove {
        slot: u8,
    },
    Rename {
        slot: u8,
        name: String,
    },
    Command {
        command: MatchCommand,
        result_id: Option<u64>,
    },
    ToggleNoclip {
        slot: u8,
        result_id: u64,
    },
    StartMatch,
}

#[derive(Clone)]
struct PlayerProjection {
    player: qf_sim::combat::player::Player,
    walk: WalkPlayer,
    noclip: bool,
}

struct BotSnapshotProjection<'a> {
    slot: u8,
    owner: &'a PlayerProjection,
    players: &'a BTreeMap<u8, PlayerProjection>,
    hud: &'a HudValues,
    objectives: &'a [ObjectiveMarker],
    projectiles: &'a [qf_sim::combat::Projectile],
    movers: &'a [qf_sim::entities::MoverPose],
}

struct RosterProjectionContext<'a> {
    slots: &'a [u8],
    roster: &'a [PlayerRosterEntry],
    players: &'a BTreeMap<u8, PlayerProjection>,
    strict_player_los: &'a [bool; PLAYER_LOS_CELLS],
    wire_visibility: &'a [bool; PLAYER_LOS_CELLS],
    wire_lookahead: &'a [bool; PLAYER_LOS_CELLS],
    holds: &'a mut [Option<VisibilityRecord>],
    tick: u32,
}

#[derive(Clone)]
struct MetadataFrame {
    tick: u32,
    replication: Arc<ReplicationDelta>,
    locals: Vec<(SlotId, LocalPlayerSnap)>,
    roster: Vec<PlayerRosterEntry>,
    roster_views: Arc<Vec<(SlotId, Vec<PlayerRosterEntry>)>>,
    hud: Vec<(SlotId, GametypeHudWire)>,
    bots: BTreeMap<u8, BotSnapshot>,
    projectile_views: Arc<Vec<(SlotId, Vec<qf_sim::combat::Projectile>)>>,
}

fn bomb_round_identity(frame: &MetadataFrame) -> Option<(i32, &str)> {
    frame.hud.iter().find_map(|(_, hud)| match hud {
        GametypeHudWire::Bomb(bomb) => Some((bomb.round, bomb.round_state.as_str())),
        GametypeHudWire::Freeplay { .. } => None,
    })
}

fn bomb_round_reset(previous: &MetadataFrame, current: &MetadataFrame) -> bool {
    match (bomb_round_identity(previous), bomb_round_identity(current)) {
        (Some((previous_round, previous_state)), Some((round, state))) => {
            previous_round != round || (previous_state != "pre" && state == "pre")
        }
        _ => false,
    }
}
pub(crate) struct Impl {
    sim: Sim,
    movement_locked: bool,
    unlocked_stats: BTreeMap<u8, PmoveStats>,
    command_results: VecDeque<(u64, bool)>,
    world: Arc<dyn GameWorld>,
    models: Arc<dyn GameModels>,
    catalog: EntityCatalog,
    filter: MapSpawnFilter,
    config: ServerConfig,
    gametype: Box<dyn GametypeProgram>,
    gametype_rng: Rng,
    cvars: BTreeMap<String, String>,
    slots: BTreeMap<u8, SlotRecord>,
    queued: VecDeque<QueuedOperation>,
    pending_sim_events: Vec<SimEvent>,
    pending_timers: Vec<FiredSimTimer>,
    pending_bot_events: Vec<NetGameEvent>,
    events: Vec<NetGameEvent>,
    kill_candidates: Vec<(u8, Option<u8>, WeaponId)>,
    history: VecDeque<MetadataFrame>,
    fatal_error: Option<String>,
    frozen_options_schema: Vec<GametypeOptionDef>,
    in_init: bool,
    objective_sites: Vec<(String, Vec3)>,
    // Presentation identity epochs; neither this nor the roster cache is authoritative state.
    slot_revisions: [u64; qf_protocol::types::MAX_SLOTS as usize],
    // Committed-frame-only geometric visibility, deliberately excluded from state_hash.
    visibility_holds: Vec<Option<VisibilityRecord>>,
    // Audio projection state is presentation-only and excluded from state_hash.
    active_world_loops: RefCell<BTreeMap<u32, qf_sim::sound::SoundEvent>>,
    authorized_active_loops: RefCell<BTreeMap<u8, BTreeMap<u32, qf_sim::sound::SoundEvent>>>,
}

impl Impl {
    pub(crate) fn from_bsp(
        config: ServerConfig,
        bsp: Arc<Bsp>,
        gametype: Box<dyn GametypeProgram>,
    ) -> ServerResult<Self> {
        let entities = parse_entities(&bsp.entities)
            .map_err(|error| ServerError::new(format!("BSP entity parse failed: {error:?}")))?;
        let world: Arc<dyn GameWorld> = Arc::new(super::context::BspWorldAdapter(bsp.clone()));
        let models: Arc<dyn GameModels> = bsp.clone();
        Self::build(config, world, models, &entities, &bsp.models, gametype)
    }

    pub(crate) fn with_world(
        config: ServerConfig,
        world: Arc<dyn GameWorld>,
        models: Arc<dyn GameModels>,
        entities: &[Entity],
        catalog_models: &[Model],
        gametype: Box<dyn GametypeProgram>,
    ) -> ServerResult<Self> {
        Self::build(config, world, models, entities, catalog_models, gametype)
    }

    fn build(
        config: ServerConfig,
        world: Arc<dyn GameWorld>,
        models: Arc<dyn GameModels>,
        entities: &[Entity],
        catalog_models: &[Model],
        mut gametype: Box<dyn GametypeProgram>,
    ) -> ServerResult<Self> {
        if config.max_clients == 0 || config.max_clients > qf_protocol::types::MAX_SLOTS {
            return Err(ServerError::new("max_clients must be in 1..=64"));
        }
        let filter = gametype.spawn_filter()?;
        if filter.max_players_in_team < 0 {
            return Err(ServerError::new("max_players_in_team cannot be negative"));
        }
        let sim = Sim::new_with_filter(entities, models.as_ref(), &filter, config.seed);
        let active_world_loops = sim
            .initial_speaker_events()
            .into_iter()
            .filter_map(|event| match &event {
                qf_sim::sound::SoundEvent::LoopStart {
                    key,
                    position: qf_sim::sound::SoundPosition::World { .. },
                    ..
                } => Some((*key, event)),
                _ => None,
            })
            .collect();

        let mut this = Self {
            sim,
            movement_locked: false,
            unlocked_stats: BTreeMap::new(),
            command_results: VecDeque::new(),
            world,
            models,
            catalog: EntityCatalog::new(entities, catalog_models),
            filter,
            gametype,
            gametype_rng: Rng::substream(config.seed, 0, 0x4754),
            cvars: default_cvars(),
            slots: BTreeMap::new(),
            queued: VecDeque::new(),
            pending_sim_events: Vec::new(),
            pending_timers: Vec::new(),
            pending_bot_events: Vec::new(),
            events: Vec::new(),
            kill_candidates: Vec::new(),
            history: VecDeque::new(),
            fatal_error: None,
            frozen_options_schema: Vec::new(),
            in_init: false,
            objective_sites: Vec::new(),
            slot_revisions: [0; qf_protocol::types::MAX_SLOTS as usize],
            visibility_holds: vec![None; PLAYER_LOS_CELLS],
            active_world_loops: RefCell::new(active_world_loops),
            authorized_active_loops: RefCell::new(BTreeMap::new()),
            config,
        };
        this.in_init = true;
        let init_result =
            this.with_gametype_access(None, false, |program, context| program.init(context));
        this.in_init = false;
        init_result?;
        this.frozen_options_schema =
            this.with_gametype_access_for(None, None, true, true, |program, context| {
                program.options_schema(context)
            })?;
        let initial = this.freeze_metadata(None, None, None)?;
        this.history.push_back(initial);
        Ok(this)
    }

    pub(crate) fn add_human(&mut self, slot: SlotId, name: String, team: Team) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        validate_name(&name)?;
        if self.effective_slot_kind(id) != SlotKind::Empty {
            return Err(ServerError::new("slot is already occupied"));
        }
        self.queued.push_back(QueuedOperation::AddHuman {
            slot: id,
            name,
            team,
        });
        Ok(())
    }

    pub(crate) fn add_bot(
        &mut self,
        slot: SlotId,
        name: String,
        bot: Box<dyn BotProgram>,
    ) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        validate_name(&name)?;
        if self.effective_slot_kind(id) != SlotKind::Empty {
            return Err(ServerError::new("slot is already occupied"));
        }
        self.queued.push_back(QueuedOperation::AddBot {
            slot: id,
            name,
            bot,
        });
        Ok(())
    }

    pub(crate) fn remove(&mut self, slot: SlotId) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        if self.effective_slot_kind(id) == SlotKind::Empty {
            return Err(ServerError::new("slot is empty"));
        }
        self.queued.push_back(QueuedOperation::Remove { slot: id });
        Ok(())
    }

    pub(crate) fn rename_player(&mut self, slot: SlotId, name: String) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        validate_name(&name)?;
        if self.effective_slot_kind(id) == SlotKind::Empty {
            return Err(ServerError::new("slot is empty"));
        }
        self.queued
            .push_back(QueuedOperation::Rename { slot: id, name });
        Ok(())
    }

    pub(crate) fn command(&mut self, command: MatchCommand) -> ServerResult<bool> {
        self.queue_command(command, None)
    }

    pub(crate) fn command_with_result_id(
        &mut self,
        command: MatchCommand,
        result_id: u64,
    ) -> ServerResult<bool> {
        self.queue_command(command, Some(result_id))
    }

    fn queue_command(
        &mut self,
        command: MatchCommand,
        result_id: Option<u64>,
    ) -> ServerResult<bool> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let slot = self.validate_slot(command.slot)?;
        if self.effective_slot_kind(slot) == SlotKind::Empty {
            return Ok(false);
        }
        if command.name.is_empty()
            || command.name.len() > 64
            || command.args.len() > 256
            || command.name.chars().any(char::is_control)
            || command.args.chars().any(char::is_control)
        {
            return Err(ServerError::new("invalid game command"));
        }
        self.queued
            .push_back(QueuedOperation::Command { command, result_id });
        Ok(true)
    }

    pub(crate) fn drain_command_results(&mut self) -> Vec<(u64, bool)> {
        self.command_results.drain(..).collect()
    }

    pub(crate) fn toggle_noclip_with_result_id(
        &mut self,
        slot: SlotId,
        result_id: u64,
    ) -> ServerResult<bool> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        if self.effective_slot_kind(id) == SlotKind::Empty {
            return Ok(false);
        }
        self.queued.push_back(QueuedOperation::ToggleNoclip {
            slot: id,
            result_id,
        });
        Ok(true)
    }

    pub(crate) fn start_match(&mut self) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        self.queued.push_back(QueuedOperation::StartMatch);
        Ok(())
    }

    pub(crate) fn tick(&mut self, inputs: &[MatchInput]) -> ServerResult<()> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }

        let first_event = self.events.len();
        let publication = match (|| {
            self.apply_queued_operations()?;
            self.apply_pending_damage()?;
            self.with_gametype_access(None, false, |program, context| program.tick(context))?;
            self.apply_movement_locks();
            let (fire_permissions, prestep_huds) = self.collect_fire_permissions()?;
            let verified_carrier_slot = self.run_bots(&fire_permissions, &prestep_huds)?;
            self.apply_inputs(inputs, &fire_permissions)?;
            self.sim
                .tick(self.world.as_ref(), self.models.as_ref())
                .map_err(|error| ServerError::new(format!("simulation tick failed: {error:?}")))?;
            self.freeze_metadata(
                Some(&prestep_huds),
                Some(&fire_permissions),
                verified_carrier_slot,
            )
        })() {
            Ok(publication) => publication,
            Err(error) => return Err(self.poison(error)),
        };

        if self
            .history
            .back()
            .is_some_and(|previous| bomb_round_reset(previous, &publication))
        {
            let reset_stops = self.clear_active_world_loops();
            self.events.splice(first_event..first_event, reset_stops);
        }
        let produced = self.sim.drain_events();
        self.publish_sim_events(&produced);
        for event in &self.events[first_event..] {
            self.update_active_world_loop(event);
        }
        self.pending_sim_events = produced;
        self.pending_timers.extend(self.sim.drain_due_timers());
        self.pending_timers
            .sort_by_key(|timer| (timer.id, timer.due_ms));
        self.pending_bot_events
            .extend(self.events[first_event..].iter().cloned());
        self.history.push_back(publication);
        while self.history.len() > METADATA_HISTORY {
            self.history.pop_front();
        }
        Ok(())
    }

    pub(crate) fn frame(&self, base_tick: Option<u32>) -> ServerResult<PublishedFrame> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let current = self
            .history
            .back()
            .ok_or_else(|| ServerError::new("no published frame"))?;
        let replication = base_tick
            .filter(|tick| self.has_metadata_base(*tick, current.tick))
            .and_then(|tick| {
                self.sim.collect_replication_delta(tick).map(|mut frame| {
                    frame.base_tick = Some(tick);
                    frame
                })
            })
            .unwrap_or_else(|| (*current.replication).clone());
        Ok(PublishedFrame {
            server_tick: current.tick,
            replication,
            locals: current.locals.clone(),
            roster: current.roster.clone(),
            roster_views: current.roster_views.clone(),
            hud: current.hud.clone(),
            projectile_views: current.projectile_views.clone(),
        })
    }

    pub(crate) fn options_schema(&mut self) -> ServerResult<Vec<GametypeOptionDef>> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        Ok(self.frozen_options_schema.clone())
    }

    pub(crate) fn option_values(&mut self, slot: SlotId) -> ServerResult<Vec<(String, String)>> {
        if let Some(error) = self.fatal_error() {
            return Err(error);
        }
        let id = self.validate_slot(slot)?;
        let values =
            self.with_gametype_access_for(Some(id), None, true, false, move |program, context| {
                program.option_values(context, id)
            })?;
        Ok(values
            .into_iter()
            .filter(|(id, value)| {
                self.frozen_options_schema
                    .iter()
                    .find(|definition| definition.id == *id)
                    .is_some_and(|definition| option_value_is_valid(definition, value))
            })
            .collect())
    }

    pub(crate) fn drain_events(&mut self) -> Vec<NetGameEvent> {
        if self.fatal_error.is_some() {
            self.events.clear();
            return Vec::new();
        }
        let mut events = std::mem::take(&mut self.events);
        // Reconcile active loops when the core would otherwise discard damage-only events.
        if events
            .iter()
            .all(|event| matches!(event, NetGameEvent::Weapon(WeaponEvent::Damage { .. })))
        {
            events.extend(
                self.active_world_loops
                    .borrow()
                    .values()
                    .cloned()
                    .map(NetGameEvent::Sound),
            );
        }
        events
    }

    pub(crate) fn state_hash(&self) -> u64 {
        let mut hash = StateHasher::new();
        hash.u64(1);
        hash.u64(self.sim.state_hash());
        hash.u64(self.gametype.state_hash());
        hash.u64(self.gametype_rng.state());
        hash.u64(self.config.seed);
        hash.u8(self.config.max_clients);
        hash.bool(self.config.flags.pure);
        hash.bool(self.config.flags.cheats);
        hash.bool(self.config.flags.instagib);
        hash_filter(&mut hash, &self.filter);
        hash.bool(self.movement_locked);
        hash.u64(self.unlocked_stats.len() as u64);
        for (&slot, stats) in &self.unlocked_stats {
            hash.u8(slot);
            hash_pmove_stats(&mut hash, stats);
        }
        hash.u64(self.cvars.len() as u64);
        for (key, value) in &self.cvars {
            hash.str(key);
            hash.str(value);
        }
        hash.u64(self.slots.len() as u64);
        for (&slot, record) in &self.slots {
            hash.u8(slot);
            hash.str(&record.name);
            hash.u8(slot_kind_tag(record.kind));
            hash.bool(record.last_cmd_seq.is_some());
            if let Some(seq) = record.last_cmd_seq {
                hash.u32(seq);
            }
            hash.bool(record.bot.is_some());
            if let Some(bot) = &record.bot {
                hash.u64(bot.state_hash());
            }
            hash.bool(record.bot_rng.is_some());
            if let Some(rng) = &record.bot_rng {
                hash.u64(rng.state());
            }
        }
        hash.u64(self.queued.len() as u64);
        for operation in &self.queued {
            hash_operation(&mut hash, operation);
        }
        let damage_events = self
            .pending_sim_events
            .iter()
            .filter(|event| matches!(event, SimEvent::Damage(_)))
            .count();
        hash.u64(damage_events as u64);
        for event in &self.pending_sim_events {
            if let SimEvent::Damage(request) = event {
                hash.u64(request.victim as u64);
                hash.bool(request.attacker.is_some());
                if let Some(attacker) = request.attacker {
                    hash.u64(attacker as u64);
                }
                hash.f32(request.amount);
                hash.u8(match request.cause {
                    qf_sim::combat::DamageCause::Weapon => 0,
                    qf_sim::combat::DamageCause::Blast => 1,
                    qf_sim::combat::DamageCause::Trigger => 2,
                    qf_sim::combat::DamageCause::Crush => 3,
                    qf_sim::combat::DamageCause::Telefrag => 4,
                    qf_sim::combat::DamageCause::World => 5,
                });
            }
        }
        hash.u64(self.pending_timers.len() as u64);
        for timer in &self.pending_timers {
            hash.u32(timer.id.0);
            hash.str(&timer.tag);
            hash.i64(timer.payload);
            hash.i64(timer.due_ms);
        }
        hash.u64(self.pending_bot_events.len() as u64);
        for event in &self.pending_bot_events {
            hash_net_event(&mut hash, event);
        }
        hash.finish()
    }
    pub(crate) fn slot_kind(&self, slot: SlotId) -> SlotKind {
        self.slots
            .get(&slot.as_u8())
            .map_or(SlotKind::Empty, |record| record.kind)
    }

    pub(crate) fn published_tick(&self) -> u32 {
        self.history.back().map_or(0, |frame| frame.tick)
    }

    fn fatal_error(&self) -> Option<ServerError> {
        self.fatal_error
            .as_ref()
            .map(|message| ServerError::new(message.clone()))
    }

    fn poison(&mut self, error: ServerError) -> ServerError {
        let message = error.to_string();
        self.fatal_error = Some(message.clone());
        self.queued.clear();
        self.pending_sim_events.clear();
        self.pending_timers.clear();
        self.pending_bot_events.clear();
        self.events.clear();
        self.kill_candidates.clear();
        ServerError::new(message)
    }

    fn bump_slot_revision(&mut self, slot: u8) {
        let revision = &mut self.slot_revisions[usize::from(slot)];
        *revision = revision.wrapping_add(1);
    }

    fn validate_slot(&self, slot: SlotId) -> ServerResult<u8> {
        let id = slot.as_u8();
        if id >= self.config.max_clients {
            Err(ServerError::new("slot exceeds max_clients"))
        } else {
            Ok(id)
        }
    }

    fn effective_slot_kind(&self, slot: u8) -> SlotKind {
        let mut kind = self
            .slots
            .get(&slot)
            .map_or(SlotKind::Empty, |record| record.kind);
        for operation in &self.queued {
            match operation {
                QueuedOperation::AddHuman {
                    slot: candidate, ..
                } if *candidate == slot => kind = SlotKind::Human,
                QueuedOperation::AddBot {
                    slot: candidate, ..
                } if *candidate == slot => kind = SlotKind::Bot,
                QueuedOperation::Remove { slot: candidate } if *candidate == slot => {
                    kind = SlotKind::Empty
                }
                _ => {}
            }
        }
        kind
    }

    fn has_metadata_base(&self, base: u32, current: u32) -> bool {
        current >= base
            && current - base <= 256
            && self.history.iter().any(|frame| frame.tick == base)
    }

    fn are_teammates(&self, left: Team, right: Team) -> bool {
        self.filter.team_based && left == right && left.is_playing()
    }

    pub(crate) fn filter_events_for_recipient(
        &self,
        slot: SlotId,
        events: &[NetGameEvent],
    ) -> Vec<NetGameEvent> {
        let recipient_slot = slot.as_u8();
        let Some(recipient) = self.sim.map().get_player(usize::from(recipient_slot)) else {
            self.authorized_active_loops
                .borrow_mut()
                .remove(&recipient_slot);
            return Vec::new();
        };
        let Some(recipient_walk) = self.sim.map().player(recipient_slot) else {
            self.authorized_active_loops
                .borrow_mut()
                .remove(&recipient_slot);
            return Vec::new();
        };
        let movers = self.sim.map().mover_poses().to_vec();
        for event in events {
            self.update_active_world_loop(event);
        }

        let mut explicit_stops = BTreeSet::new();
        let mut local_loop_starts = BTreeSet::new();
        let mut projected = Vec::new();

        for (event_index, event) in events.iter().enumerate() {
            match event {
                NetGameEvent::Sound(
                    sound_event @ qf_sim::sound::SoundEvent::LoopStart {
                        key,
                        position: qf_sim::sound::SoundPosition::World { .. },
                        ..
                    },
                ) => {
                    let mut stopped_before_restart = false;
                    for following in events.iter().skip(event_index + 1) {
                        match following {
                            NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                                key: next_key,
                                ..
                            }) if next_key == key => break,
                            NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop {
                                key: stopped_key,
                            }) if stopped_key == key => {
                                stopped_before_restart = true;
                                break;
                            }
                            _ => {}
                        }
                    }
                    if stopped_before_restart
                        && self.sound_event_visible(
                            &recipient,
                            recipient_walk,
                            sound_event,
                            &movers,
                        )
                    {
                        projected.push(event.clone());
                    }
                    continue;
                }
                NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                    key,
                    position: qf_sim::sound::SoundPosition::Local,
                    ..
                }) => {
                    local_loop_starts.insert(*key);
                }
                NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key }) => {
                    explicit_stops.insert(*key);
                    projected.push(event.clone());
                    continue;
                }
                _ => {}
            }
            let visible = match event {
                NetGameEvent::Pmove { actor, origin, .. } => self.actor_spatial_origin_visible(
                    recipient_slot,
                    &recipient,
                    recipient_walk,
                    actor.as_u8(),
                    *origin,
                    &movers,
                ),
                NetGameEvent::Trigger(event) => self.trigger_event_visible(
                    recipient_slot,
                    &recipient,
                    recipient_walk,
                    event,
                    &movers,
                ),
                NetGameEvent::VictimDamage { victim, .. } => recipient_slot == victim.as_u8(),
                NetGameEvent::HitConfirm { attacker, .. } => recipient_slot == attacker.as_u8(),
                NetGameEvent::Weapon(WeaponEvent::Damage { .. }) => false,
                NetGameEvent::Weapon(WeaponEvent::Fired { player, origin, .. }) => self
                    .weapon_event_visible(
                        recipient_slot,
                        &recipient,
                        recipient_walk,
                        &movers,
                        *player,
                        *origin,
                    ),
                NetGameEvent::Weapon(
                    WeaponEvent::Projectile { origin, .. } | WeaponEvent::Impact { origin, .. },
                ) => self.world_origin_visible(&recipient, recipient_walk, *origin, &movers),
                NetGameEvent::Weapon(WeaponEvent::Tracer { player, from, .. }) => self
                    .weapon_event_visible(
                        recipient_slot,
                        &recipient,
                        recipient_walk,
                        &movers,
                        *player,
                        *from,
                    ),
                NetGameEvent::Explosion { origin } => {
                    self.world_origin_visible(&recipient, recipient_walk, *origin, &movers)
                }
                NetGameEvent::Sound(event) => {
                    self.sound_event_visible(&recipient, recipient_walk, event, &movers)
                }
                NetGameEvent::Pickup { event, origin } => self.pickup_event_visible(
                    recipient_slot,
                    &recipient,
                    recipient_walk,
                    event,
                    *origin,
                    &movers,
                ),
                NetGameEvent::KillFeed { .. } | NetGameEvent::Announcement { .. } => true,
            };
            if visible {
                projected.push(event.clone());
            }
        }

        projected.extend(self.project_active_world_loops(
            recipient_slot,
            &recipient,
            recipient_walk,
            &movers,
            &explicit_stops,
            &local_loop_starts,
        ));
        projected
    }

    fn update_active_world_loop(&self, event: &NetGameEvent) {
        let NetGameEvent::Sound(sound) = event else {
            return;
        };
        let mut active = self.active_world_loops.borrow_mut();
        match sound {
            qf_sim::sound::SoundEvent::LoopStart {
                key,
                position: qf_sim::sound::SoundPosition::World { .. },
                ..
            } => {
                active.insert(*key, sound.clone());
            }
            qf_sim::sound::SoundEvent::LoopStart { key, .. }
            | qf_sim::sound::SoundEvent::LoopStop { key } => {
                active.remove(key);
            }
            qf_sim::sound::SoundEvent::Play { .. } => {}
        }
    }

    fn project_active_world_loops(
        &self,
        recipient_slot: u8,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        movers: &[qf_sim::entities::MoverPose],
        explicit_stops: &BTreeSet<u32>,
        local_loop_starts: &BTreeSet<u32>,
    ) -> Vec<NetGameEvent> {
        let active = self.active_world_loops.borrow().clone();
        let visibility = active
            .iter()
            .filter_map(|(&key, event)| {
                let qf_sim::sound::SoundEvent::LoopStart {
                    position: qf_sim::sound::SoundPosition::World { origin, .. },
                    ..
                } = event
                else {
                    return None;
                };
                Some((
                    key,
                    event.clone(),
                    self.world_origin_visible(recipient, recipient_walk, *origin, movers),
                ))
            })
            .collect::<Vec<_>>();

        let replaced_keys = explicit_stops
            .union(local_loop_starts)
            .copied()
            .collect::<BTreeSet<_>>();
        let mut authorized_by_recipient = self.authorized_active_loops.borrow_mut();
        let previous = authorized_by_recipient
            .remove(&recipient_slot)
            .unwrap_or_default();
        let mut current = BTreeMap::new();
        let mut transitions = Vec::new();
        for (key, event, visible) in visibility {
            if visible {
                if previous.get(&key) != Some(&event) || replaced_keys.contains(&key) {
                    transitions.push(NetGameEvent::Sound(event.clone()));
                }
                current.insert(key, event);
            } else if previous.contains_key(&key) && !replaced_keys.contains(&key) {
                transitions.push(NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop {
                    key,
                }));
            }
        }
        for key in previous.keys() {
            if !active.contains_key(key) && !replaced_keys.contains(key) {
                transitions.push(NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop {
                    key: *key,
                }));
            }
        }
        if !current.is_empty() {
            authorized_by_recipient.insert(recipient_slot, current);
        }
        transitions
    }

    fn clear_active_world_loops(&self) -> Vec<NetGameEvent> {
        let mut keys = self
            .active_world_loops
            .borrow()
            .keys()
            .copied()
            .collect::<BTreeSet<_>>();
        {
            let authorized = self.authorized_active_loops.borrow();
            keys.extend(authorized.values().flat_map(|loops| loops.keys().copied()));
        }
        self.active_world_loops.borrow_mut().clear();
        self.authorized_active_loops.borrow_mut().clear();
        keys.into_iter()
            .map(|key| NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key }))
            .collect()
    }

    fn actor_spatial_origin_visible(
        &self,
        recipient_slot: u8,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        actor_slot: u8,
        origin: Vec3,
        movers: &[qf_sim::entities::MoverPose],
    ) -> bool {
        recipient_slot == actor_slot
            || recipient.team.is_spectator()
            || self.trace_los(recipient_walk.eye_position(), origin, movers)
    }

    fn world_origin_visible(
        &self,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        origin: Vec3,
        movers: &[qf_sim::entities::MoverPose],
    ) -> bool {
        recipient.team.is_spectator()
            || self.trace_los(recipient_walk.eye_position(), origin, movers)
    }

    fn sound_event_visible(
        &self,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        event: &qf_sim::sound::SoundEvent,
        movers: &[qf_sim::entities::MoverPose],
    ) -> bool {
        match event {
            qf_sim::sound::SoundEvent::LoopStop { .. } => true,
            qf_sim::sound::SoundEvent::Play { position, .. }
            | qf_sim::sound::SoundEvent::LoopStart { position, .. } => match position {
                qf_sim::sound::SoundPosition::Local => true,
                qf_sim::sound::SoundPosition::World { origin, .. } => {
                    self.world_origin_visible(recipient, recipient_walk, *origin, movers)
                }
            },
        }
    }

    /// Snapshot lump visibility still carries pickup state; this gates event presentation only.
    fn pickup_event_visible(
        &self,
        recipient_slot: u8,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        event: &qf_sim::combat::pickups::PickupEvent,
        origin: Vec3,
        movers: &[qf_sim::entities::MoverPose],
    ) -> bool {
        match event {
            qf_sim::combat::pickups::PickupEvent::PickedUp { player, .. } => {
                let Ok(actor_slot) = u8::try_from(*player) else {
                    return false;
                };
                if actor_slot >= qf_protocol::types::MAX_SLOTS {
                    return false;
                }
                let Some(actor) = self.sim.map().get_player(usize::from(actor_slot)) else {
                    return false;
                };
                recipient_slot == actor_slot
                    || recipient.team.is_spectator()
                    || (self.trace_los(recipient_walk.eye_position(), actor.origin, movers)
                        && self.trace_los(recipient_walk.eye_position(), origin, movers))
            }
            qf_sim::combat::pickups::PickupEvent::Respawned { .. } => {
                self.world_origin_visible(recipient, recipient_walk, origin, movers)
            }
        }
    }

    fn trigger_event_visible(
        &self,
        recipient_slot: u8,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        event: &qf_sim::entities::TriggerEvent,
        movers: &[qf_sim::entities::MoverPose],
    ) -> bool {
        let (actor, origin) = match event {
            qf_sim::entities::TriggerEvent::JumpPad { actor, origin, .. }
            | qf_sim::entities::TriggerEvent::Teleport { actor, origin, .. } => {
                let Some(actor) = *actor else {
                    return false;
                };
                (actor, *origin)
            }
            qf_sim::entities::TriggerEvent::Hurt {
                victim: Some(actor),
                ..
            }
            | qf_sim::entities::TriggerEvent::Kill {
                victim: Some(actor),
                ..
            }
            | qf_sim::entities::TriggerEvent::Crush {
                victim: Some(actor),
                ..
            } => {
                let Some(player) = self.sim.map().get_player(usize::from(*actor)) else {
                    return false;
                };
                (*actor, player.origin)
            }
            qf_sim::entities::TriggerEvent::Telefrag {
                victim: qf_sim::entities::Victim::Slot(actor),
                ..
            } => {
                let actor = *actor;
                let Some(player) = self.sim.map().get_player(usize::from(actor)) else {
                    return false;
                };
                (actor, player.origin)
            }
            _ => return true,
        };
        let actor_visible = self.actor_spatial_origin_visible(
            recipient_slot,
            recipient,
            recipient_walk,
            actor,
            origin,
            movers,
        );
        if !actor_visible {
            return false;
        }
        let Some(NetGameEvent::Trigger(_)) =
            NetGameEvent::trigger_for_recipient(event.clone(), actor_visible)
        else {
            return false;
        };
        match event {
            qf_sim::entities::TriggerEvent::Teleport { destination, .. } => self
                .actor_spatial_origin_visible(
                    recipient_slot,
                    recipient,
                    recipient_walk,
                    actor,
                    destination.origin,
                    movers,
                ),
            _ => true,
        }
    }

    fn weapon_event_visible(
        &self,
        recipient_slot: u8,
        recipient: &qf_sim::combat::player::Player,
        recipient_walk: &WalkPlayer,
        movers: &[qf_sim::entities::MoverPose],
        shooter: usize,
        origin: Vec3,
    ) -> bool {
        if recipient.team.is_spectator() || shooter == usize::from(recipient_slot) {
            return true;
        }
        let Some(shooter_player) = self.sim.map().get_player(shooter) else {
            return false;
        };
        if self.are_teammates(recipient.team, shooter_player.team) {
            return true;
        }
        self.trace_los(recipient_walk.eye_position(), origin, movers)
    }
    fn with_gametype_access<R>(
        &mut self,
        attribution: Option<DamageAttribution>,
        read_only: bool,
        call: impl for<'a> FnOnce(&mut dyn GametypeProgram, &mut GametypeContext<'a>) -> ServerResult<R>,
    ) -> ServerResult<R> {
        self.with_gametype_access_for(None, attribution, read_only, false, call)
    }

    fn with_gametype_access_for<R>(
        &mut self,
        viewer_slot: Option<u8>,
        attribution: Option<DamageAttribution>,
        read_only: bool,
        disallow_player_spatial: bool,
        call: impl for<'a> FnOnce(&mut dyn GametypeProgram, &mut GametypeContext<'a>) -> ServerResult<R>,
    ) -> ServerResult<R> {
        let result = {
            let Self {
                sim,
                world,
                models,
                catalog,
                gametype_rng,
                cvars,
                pending_timers,
                events,
                slot_revisions,
                kill_candidates,
                movement_locked,
                gametype,
                filter,
                in_init,
                objective_sites,
                ..
            } = self;
            let mut access = GameAccess::new(
                sim,
                world.as_ref(),
                models.as_ref(),
                catalog,
                gametype_rng,
                cvars,
                pending_timers,
                events,
                slot_revisions,
                kill_candidates,
                attribution,
                movement_locked,
                read_only,
                viewer_slot,
                disallow_player_spatial,
                filter.team_based,
                *in_init,
                objective_sites,
            );
            let mut context = access.context();
            call(gametype.as_mut(), &mut context)
        };
        self.flush_kill_candidates();
        result
    }
    fn flush_kill_candidates(&mut self) {
        for (victim, attacker, weapon) in std::mem::take(&mut self.kill_candidates) {
            let event = NetGameEvent::KillFeed {
                attacker: attacker.and_then(|slot| SlotId::new(slot).ok()),
                victim: SlotId::new(victim).expect("validated kill victim slot"),
                weapon,
            };
            self.events.push(event);
        }
    }

    fn apply_queued_operations(&mut self) -> ServerResult<()> {
        while let Some(operation) = self.queued.pop_front() {
            match operation {
                QueuedOperation::AddHuman { slot, name, team } => {
                    self.apply_add(slot, name, team, None)?
                }
                QueuedOperation::AddBot { slot, name, bot } => {
                    let team = self.choose_any_team(slot).unwrap_or(Team::Spectator);
                    self.apply_add(slot, name, team, Some(bot))?
                }
                QueuedOperation::Remove { slot } => self.apply_remove(slot)?,
                QueuedOperation::Rename { slot, name } => {
                    let Some(record) = self.slots.get_mut(&slot) else {
                        return Err(ServerError::new("slot is empty"));
                    };
                    record.name = name;
                }
                QueuedOperation::Command { command, result_id } => {
                    let accepted = self.apply_command(command)?;
                    if let Some(result_id) = result_id {
                        self.command_results.push_back((result_id, accepted));
                    }
                }
                QueuedOperation::ToggleNoclip { slot, result_id } => {
                    let accepted = self.slots.contains_key(&slot);
                    if accepted {
                        let noclip = !self.sim.noclip(slot);
                        self.sim.set_noclip(slot, noclip);
                        self.bump_slot_revision(slot);
                    }
                    self.command_results.push_back((result_id, accepted));
                }
                QueuedOperation::StartMatch => {
                    self.with_gametype_access(None, false, |program, context| {
                        program.start_match(context)
                    })?
                }
            }
        }
        Ok(())
    }

    fn apply_add(
        &mut self,
        slot: u8,
        name: String,
        team: Team,
        bot: Option<Box<dyn BotProgram>>,
    ) -> ServerResult<()> {
        if self.slots.contains_key(&slot) {
            return Err(ServerError::new("slot is already occupied"));
        }
        self.bump_slot_revision(slot);
        let _ = self.authorized_active_loops.get_mut().remove(&slot);
        let player = WalkPlayer::from_noclip(&qf_sim::movement::player::NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: ViewAngles::ZERO,
        });
        self.sim.add_player(slot, player);
        if self.movement_locked {
            set_player_movement_locked(&mut self.sim, &mut self.unlocked_stats, slot, true);
        }
        let _ = self
            .sim
            .map_mut()
            .with_player_mut(usize::from(slot), |player| player.team = team);
        let is_bot = bot.is_some();
        let bot_rng = bot
            .as_ref()
            .map(|_| Rng::substream(self.config.seed, u64::from(slot), BOT_RNG_PURPOSE));
        self.slots.insert(
            slot,
            SlotRecord {
                name,
                kind: if is_bot {
                    SlotKind::Bot
                } else {
                    SlotKind::Human
                },
                bot,
                bot_rng,
                last_cmd_seq: None,
            },
        );
        self.with_gametype_access(None, false, |program, context| {
            program.on_player_joined(context, slot)
        })?;
        if is_bot {
            let hud_values = self.with_gametype_access_for(
                Some(slot),
                None,
                true,
                false,
                |program, context| program.hud(context, slot),
            )?;
            let can_shoot = self
                .sim
                .map()
                .get_player(usize::from(slot))
                .is_some_and(|player| {
                    hud_bool(&hud_values, "can_shoot")
                        && authoritative_can_shoot(&player, self.sim.noclip(slot))
                });
            let fallback = self.bot_init_snapshot(slot, can_shoot);
            let record = self.slots.get_mut(&slot).expect("inserted slot");
            let mut adapter = BotAdapter::new(
                &fallback,
                self.world.as_ref(),
                self.models.as_ref(),
                record.bot_rng.as_mut().expect("bot RNG"),
            );
            let mut context = adapter.context();
            record
                .bot
                .as_mut()
                .expect("bot program")
                .init_bot(&mut context)?;
        }
        Ok(())
    }

    fn apply_remove(&mut self, slot: u8) -> ServerResult<()> {
        if !self.slots.contains_key(&slot) {
            return Err(ServerError::new("slot is empty"));
        }
        self.with_gametype_access(None, false, |program, context| {
            program.on_player_left(context, slot)
        })?;
        self.bump_slot_revision(slot);
        let _ = self.authorized_active_loops.get_mut().remove(&slot);
        self.sim.remove_player(slot);
        self.unlocked_stats.remove(&slot);
        self.slots.remove(&slot);
        self.unready_bots_without_active_human()?;
        Ok(())
    }

    fn apply_command(&mut self, command: MatchCommand) -> ServerResult<bool> {
        let slot = command.slot.as_u8();
        if !self.slots.contains_key(&slot) {
            return Ok(false);
        }
        let name = command.name;
        let mut args = command.args;
        let is_bot = self
            .slots
            .get(&slot)
            .is_some_and(|record| record.kind == SlotKind::Bot);
        if is_bot
            && (name.eq_ignore_ascii_case("ready") || name.eq_ignore_ascii_case("toggleready"))
        {
            let has_active_human = self.slots.iter().any(|(&human_slot, record)| {
                record.kind == SlotKind::Human
                    && self
                        .sim
                        .map()
                        .get_player(usize::from(human_slot))
                        .is_some_and(|player| matches!(player.team, Team::Alpha | Team::Beta))
            });
            if !has_active_human {
                return Ok(false);
            }
        }
        if name == "join" && args.trim().eq_ignore_ascii_case("any") {
            let Some(team) = self.choose_any_team(slot) else {
                return Ok(false);
            };
            args = if team == Team::Alpha { "alpha" } else { "beta" }.to_owned();
        }
        let accepted = self.with_gametype_access(None, false, move |program, context| {
            program.on_command(context, slot, &name, &args)
        })?;
        if accepted && !is_bot {
            self.unready_bots_without_active_human()?;
        }
        Ok(accepted)
    }

    fn unready_bots_without_active_human(&mut self) -> ServerResult<()> {
        let has_active_human = self.slots.iter().any(|(&slot, record)| {
            record.kind == SlotKind::Human
                && self
                    .sim
                    .map()
                    .get_player(usize::from(slot))
                    .is_some_and(|player| matches!(player.team, Team::Alpha | Team::Beta))
        });
        if has_active_human {
            return Ok(());
        }

        let bot_slots = self
            .slots
            .iter()
            .filter_map(|(&slot, record)| (record.kind == SlotKind::Bot).then_some(slot))
            .collect::<Vec<_>>();
        for slot in bot_slots {
            let hud = self.with_gametype_access_for(
                Some(slot),
                None,
                true,
                false,
                |program, context| program.hud(context, slot),
            )?;
            if !hud_bool(&hud, "ready")
                || !matches!(hud_string(&hud, "match_state"), "warmup" | "countdown")
            {
                continue;
            }
            let _ = self.with_gametype_access(None, false, |program, context| {
                program.on_command(context, slot, "notready", "")
            })?;
        }
        Ok(())
    }

    fn choose_any_team(&self, joining: u8) -> Option<Team> {
        let mut counts = [0_usize; 2];
        for &slot in self.slots.keys() {
            let Some(player) = self.sim.map().get_player(usize::from(slot)) else {
                continue;
            };
            if slot == joining {
                continue;
            }
            match player.team {
                Team::Alpha => counts[0] += 1,
                Team::Beta => counts[1] += 1,
                Team::Spectator => {}
            }
        }
        let cap = self.filter.max_players_in_team as usize;
        let available = [cap == 0 || counts[0] < cap, cap == 0 || counts[1] < cap];
        match available {
            [false, false] => None,
            [true, false] => Some(Team::Alpha),
            [false, true] => Some(Team::Beta),
            [true, true] => Some(if counts[1] < counts[0] {
                Team::Beta
            } else {
                Team::Alpha
            }),
        }
    }

    fn apply_pending_damage(&mut self) -> ServerResult<()> {
        let events = std::mem::take(&mut self.pending_sim_events);
        for event in &events {
            let SimEvent::Damage(request) = event else {
                continue;
            };
            let Ok(victim) = u8::try_from(request.victim) else {
                continue;
            };
            if victim >= 64 {
                continue;
            }
            let attacker = request
                .attacker
                .and_then(|slot| u8::try_from(slot).ok())
                .filter(|slot| *slot < 64);
            let weapon = events
                .iter()
                .find_map(|event| match event {
                    SimEvent::Weapon(WeaponEvent::Damage {
                        victim: source_victim,
                        attacker: source_attacker,
                        amount,
                        weapon,
                        ..
                    }) if *source_victim == request.victim
                        && Some(*source_attacker) == request.attacker
                        && amount.to_bits() == request.amount.to_bits() =>
                    {
                        Some(*weapon)
                    }
                    _ => None,
                })
                .unwrap_or_else(|| {
                    attacker
                        .and_then(|slot| {
                            self.sim
                                .map()
                                .inventory(slot)
                                .and_then(|inventory| inventory.selected())
                        })
                        .unwrap_or(WeaponId::Gunblade)
                });
            let attribution = DamageAttribution { attacker, weapon };
            self.with_gametype_access(Some(attribution), false, |program, context| {
                program.on_damage(context, victim, attacker, request.amount, request.cause)
            })?;
        }
        Ok(())
    }

    fn apply_movement_locks(&mut self) {
        let slots = self.slots.keys().copied().collect::<Vec<_>>();
        for slot in slots {
            let locked = self
                .sim
                .map()
                .get_player(usize::from(slot))
                .is_some_and(|player| {
                    !player.team.is_spectator() && (self.movement_locked || !player.alive)
                });
            set_player_movement_locked(&mut self.sim, &mut self.unlocked_stats, slot, locked);
        }
    }

    fn collect_fire_permissions(
        &mut self,
    ) -> ServerResult<(BTreeMap<u8, bool>, BTreeMap<u8, HudValues>)> {
        self.gametype.begin_read_batch();
        let result = self.collect_fire_permissions_in_batch();
        self.gametype.end_read_batch();
        result
    }

    fn collect_fire_permissions_in_batch(
        &mut self,
    ) -> ServerResult<(BTreeMap<u8, bool>, BTreeMap<u8, HudValues>)> {
        let slots = self.slots.keys().copied().collect::<Vec<_>>();
        let mut permissions = BTreeMap::new();
        let mut huds = BTreeMap::new();
        for slot in slots {
            let hud = self.with_gametype_access_for(
                Some(slot),
                None,
                true,
                false,
                |program, context| program.hud(context, slot),
            )?;
            let allowed = self
                .sim
                .map()
                .get_player(usize::from(slot))
                .is_some_and(|player| {
                    hud_bool(&hud, "can_shoot")
                        && authoritative_can_shoot(&player, self.sim.noclip(slot))
                });
            permissions.insert(slot, allowed);
            huds.insert(slot, hud);
        }
        Ok((permissions, huds))
    }

    fn run_bots(
        &mut self,
        fire_permissions: &BTreeMap<u8, bool>,
        huds: &BTreeMap<u8, HudValues>,
    ) -> ServerResult<Option<u8>> {
        let queued_events = std::mem::take(&mut self.pending_bot_events);
        let mut observations = self
            .history
            .back()
            .map(|frame| frame.bots.clone())
            .unwrap_or_default();
        let movers = self.sim.map().mover_poses().to_vec();
        let dynamic_models = self.sim.dynamic_models();
        let mut projections = BTreeMap::new();
        for &slot in self.slots.keys() {
            let Some(player) = self.sim.map().get_player(usize::from(slot)) else {
                continue;
            };
            let Some(walk) = self.sim.map().player(slot).cloned() else {
                continue;
            };
            projections.insert(
                slot,
                PlayerProjection {
                    player,
                    walk,
                    noclip: self.sim.noclip(slot),
                },
            );
        }
        let verified_carrier_slot = find_verified_carrier_slot(huds, &projections);
        let strict_player_los = self.strict_player_los_matrix(&projections, &movers);
        for (&slot, snapshot) in &mut observations {
            let Some(recipient) = projections.get(&slot) else {
                continue;
            };
            let can_shoot = fire_permissions.get(&slot).copied().unwrap_or(false);
            let mut values = huds.get(&slot).cloned().unwrap_or_default();
            let mut objectives = self.with_gametype_access_for(
                Some(slot),
                None,
                true,
                false,
                |program, context| program.public_objectives(context, slot),
            )?;
            self.sanitize_bomb_observations(
                slot,
                recipient,
                &projections,
                &movers,
                &dynamic_models,
                verified_carrier_slot,
                &strict_player_los,
                &mut values,
                &mut objectives,
            );
            values.insert("can_shoot".into(), Value::Bool(can_shoot));
            snapshot
                .values
                .insert("can_shoot".into(), ScriptValue::Bool(can_shoot));
            snapshot.values.insert(
                "is_ready".into(),
                ScriptValue::Bool(hud_bool(&values, "ready")),
            );
            snapshot.values.insert(
                "can_ready".into(),
                ScriptValue::Bool(
                    !recipient.player.team.is_spectator()
                        && matches!(hud_string(&values, "match_state"), "warmup" | "countdown"),
                ),
            );
            snapshot
                .values
                .insert("hud".into(), ScriptValue::Map(bot_hud_map(&values)));
            snapshot.values.insert(
                "objectives".into(),
                ScriptValue::Array(objectives.iter().map(objective_script).collect()),
            );
        }
        let bot_slots = self
            .slots
            .iter()
            .filter(|(_, record)| record.kind == SlotKind::Bot)
            .map(|(&slot, _)| slot)
            .collect::<Vec<_>>();
        for &slot in &bot_slots {
            let Ok(recipient) = SlotId::new(slot) else {
                continue;
            };
            if !observations.contains_key(&slot) {
                continue;
            }
            let visible = self.filter_events_for_recipient(recipient, &queued_events);
            for event in &visible {
                let Some(snapshot) = observations.get(&slot) else {
                    continue;
                };
                let Some(record) = self.slots.get_mut(&slot) else {
                    continue;
                };
                let mut adapter = BotAdapter::new(
                    snapshot,
                    self.world.as_ref(),
                    self.models.as_ref(),
                    record.bot_rng.as_mut().expect("bot RNG"),
                );
                let mut context = adapter.context();
                record
                    .bot
                    .as_mut()
                    .expect("bot program")
                    .on_bot_event(&mut context, event)?;
                context.access.discard_decision();
            }
        }
        for slot in bot_slots {
            let Some(snapshot) = observations.get(&slot) else {
                continue;
            };
            let decision = {
                let Some(record) = self.slots.get_mut(&slot) else {
                    continue;
                };
                let mut adapter = BotAdapter::new(
                    snapshot,
                    self.world.as_ref(),
                    self.models.as_ref(),
                    record.bot_rng.as_mut().expect("bot RNG"),
                );
                let mut context = adapter.context();
                record
                    .bot
                    .as_mut()
                    .expect("bot program")
                    .tick_bot(&mut context)?
            };
            let decision = sanitize_decision(decision);
            for (name, args) in &decision.commands {
                if validate_bot_command(name, args).is_ok() {
                    self.queued.push_back(QueuedOperation::Command {
                        command: MatchCommand {
                            slot: SlotId::new(slot).expect("valid bot slot"),
                            name: name.clone(),
                            args: args.clone(),
                        },
                        result_id: None,
                    });
                }
            }
            self.submit_sanitized(
                slot,
                decision.walk,
                decision.weapon,
                fire_permissions.get(&slot).copied().unwrap_or(false),
            );
        }
        Ok(verified_carrier_slot)
    }
    fn apply_inputs(
        &mut self,
        inputs: &[MatchInput],
        fire_permissions: &BTreeMap<u8, bool>,
    ) -> ServerResult<()> {
        let mut selected: BTreeMap<u8, (u32, WalkCommand, PlayerInput)> = BTreeMap::new();
        for input in inputs {
            let slot = input.slot.as_u8();
            let Some(record) = self.slots.get(&slot) else {
                continue;
            };
            if record.kind != SlotKind::Human {
                continue;
            }
            let accepted = record
                .last_cmd_seq
                .is_none_or(|last| sequence_newer(input.cmd_seq, last));
            if !accepted {
                continue;
            }
            let replace = selected
                .get(&slot)
                .is_none_or(|(last, _, _)| sequence_newer(input.cmd_seq, *last));
            if replace {
                selected.insert(slot, (input.cmd_seq, input.walk, input.weapon));
            }
        }
        let selected_slots = selected
            .keys()
            .copied()
            .collect::<std::collections::BTreeSet<_>>();
        for (slot, (sequence, walk, weapon)) in selected {
            if let Some(record) = self.slots.get_mut(&slot) {
                record.last_cmd_seq = Some(sequence);
            }
            self.submit_sanitized(
                slot,
                walk,
                weapon,
                fire_permissions.get(&slot).copied().unwrap_or(false),
            );
        }
        for (&slot, record) in &self.slots {
            if record.kind == SlotKind::Human && !selected_slots.contains(&slot) {
                let command = {
                    let player = self.sim.map().player(slot);
                    missing_walk_command(player, self.sim.noclip(slot))
                };
                self.sim.push_input(slot, command);
                self.sim.push_weapon_input(slot, PlayerInput::default());
            }
        }
        Ok(())
    }

    fn submit_sanitized(
        &mut self,
        slot: u8,
        walk: WalkCommand,
        weapon: PlayerInput,
        can_shoot: bool,
    ) {
        if !self.slots.contains_key(&slot) {
            return;
        }
        let prior_angles = self
            .sim
            .map()
            .player(slot)
            .map_or(ViewAngles::ZERO, |player| player.view_angles);
        let movement_locked = self
            .sim
            .map()
            .get_player(usize::from(slot))
            .is_some_and(|player| {
                !player.team.is_spectator() && (self.movement_locked || !player.alive)
            });
        let sanitized_walk = sanitize_walk(walk, prior_angles, movement_locked);
        let mut sanitized_weapon = weapon;
        sanitized_weapon.cycle = sanitized_weapon.cycle.clamp(-10, 10);
        if let Some(selected) = sanitized_weapon.select {
            let owned = self
                .sim
                .map()
                .inventory(slot)
                .is_some_and(|inventory| inventory.owns(selected));
            if !owned {
                sanitized_weapon.select = None;
            }
        }
        let allowed_to_fire = can_shoot
            && self
                .sim
                .map()
                .get_player(usize::from(slot))
                .is_some_and(|player| authoritative_can_shoot(&player, self.sim.noclip(slot)));
        if !allowed_to_fire {
            sanitized_weapon.fire = false;
        }
        self.sim.push_input(slot, sanitized_walk);
        self.sim.push_weapon_input(slot, sanitized_weapon);
    }

    fn publish_sim_events(&mut self, produced: &[SimEvent]) {
        for event in produced {
            match event {
                SimEvent::Weapon(event) => self.events.push(NetGameEvent::Weapon(event.clone())),
                SimEvent::Trigger(event) => self.events.push(NetGameEvent::Trigger(event.clone())),
                SimEvent::Pmove { slot, event } => {
                    let Some(walk) = self.sim.map().player(*slot) else {
                        continue;
                    };
                    let Ok(actor) = SlotId::new(*slot) else {
                        continue;
                    };
                    self.events.push(NetGameEvent::attributed_pmove(
                        actor,
                        *event,
                        walk.state.origin,
                    ));
                }
                SimEvent::Pickup { event, origin } => self.events.push(NetGameEvent::Pickup {
                    event: *event,
                    origin: *origin,
                }),
                SimEvent::Sound(event) => self.events.push(NetGameEvent::Sound(event.clone())),
                SimEvent::Killed {
                    victim, attacker, ..
                } => {
                    let Ok(victim) = u8::try_from(*victim) else {
                        continue;
                    };
                    if victim >= 64 {
                        continue;
                    }
                    let attacker = attacker
                        .and_then(|slot| u8::try_from(slot).ok())
                        .filter(|slot| *slot < 64);
                    let weapon = attacker
                        .and_then(|slot| {
                            self.sim
                                .map()
                                .inventory(slot)
                                .and_then(|inventory| inventory.selected())
                        })
                        .unwrap_or(WeaponId::Gunblade);
                    self.events.push(NetGameEvent::KillFeed {
                        attacker: attacker.and_then(|slot| SlotId::new(slot).ok()),
                        victim: SlotId::new(victim).expect("slot range checked"),
                        weapon,
                    });
                }
                SimEvent::Damage(_) => {}
            }
        }
    }

    fn freeze_metadata(
        &mut self,
        prestep_huds: Option<&BTreeMap<u8, HudValues>>,
        fire_permissions: Option<&BTreeMap<u8, bool>>,
        verified_carrier_slot: Option<u8>,
    ) -> ServerResult<MetadataFrame> {
        if prestep_huds.is_some() {
            return self.freeze_metadata_in_batch(
                prestep_huds,
                fire_permissions,
                verified_carrier_slot,
            );
        }
        self.gametype.begin_read_batch();
        let result = self.freeze_metadata_in_batch(None, None, None);
        self.gametype.end_read_batch();
        result
    }

    fn freeze_metadata_in_batch(
        &mut self,
        prestep_huds: Option<&BTreeMap<u8, HudValues>>,
        fire_permissions: Option<&BTreeMap<u8, bool>>,
        verified_carrier_slot: Option<u8>,
    ) -> ServerResult<MetadataFrame> {
        let slot_ids = self.slots.keys().copied().collect::<Vec<_>>();
        let missing_hud_slots = slot_ids
            .iter()
            .copied()
            .filter(|slot| prestep_huds.is_none_or(|huds| !huds.contains_key(slot)))
            .collect::<Vec<_>>();
        let mut queried_huds = BTreeMap::new();
        for slot in missing_hud_slots {
            let values = self.with_gametype_access_for(
                Some(slot),
                None,
                true,
                false,
                |program, context| program.hud(context, slot),
            )?;
            queried_huds.insert(slot, values);
        }
        let mut projections = BTreeMap::new();
        for &slot in &slot_ids {
            let Some(player) = self.sim.map().get_player(usize::from(slot)) else {
                continue;
            };
            let Some(walk) = self.sim.map().player(slot).cloned() else {
                continue;
            };
            projections.insert(
                slot,
                PlayerProjection {
                    player,
                    walk,
                    noclip: self.sim.noclip(slot),
                },
            );
        }
        let replication = self.sim.collect_replication_baseline();
        let movers = self.sim.map().mover_poses().to_vec();
        let strict_player_los = self.strict_player_los_matrix(&projections, &movers);
        let (wire_visibility, wire_lookahead) = self.wire_visibility_matrix(&projections, &movers);
        let mut next_visibility_holds = self.visibility_holds.clone();
        let verified_carrier_slot = if prestep_huds.is_some() {
            verified_carrier_slot
        } else {
            find_verified_carrier_slot(&queried_huds, &projections)
        };
        let sim_view = self.sim.view();
        let mut locals = Vec::new();
        let mut roster = Vec::new();
        let mut hud = Vec::new();
        let mut bot_snapshots = BTreeMap::new();

        for &slot in &slot_ids {
            let Some(projection) = projections.get(&slot) else {
                continue;
            };
            let is_bot = self
                .slots
                .get(&slot)
                .is_some_and(|record| record.kind == SlotKind::Bot);
            let mut hud_values = prestep_huds
                .and_then(|huds| huds.get(&slot))
                .cloned()
                .or_else(|| queried_huds.remove(&slot))
                .unwrap_or_default();
            let can_shoot = fire_permissions
                .and_then(|permissions| permissions.get(&slot).copied())
                .unwrap_or_else(|| {
                    hud_bool(&hud_values, "can_shoot")
                        && authoritative_can_shoot(&projection.player, projection.noclip)
                });
            hud_values.insert("can_shoot".into(), Value::Bool(can_shoot));
            let mut objectives = if is_bot {
                self.with_gametype_access_for(Some(slot), None, true, false, |program, context| {
                    program.public_objectives(context, slot)
                })?
            } else {
                Vec::new()
            };
            self.sanitize_bomb_observations(
                slot,
                projection,
                &projections,
                &movers,
                &replication.dynamic_models,
                verified_carrier_slot,
                &strict_player_los,
                &mut hud_values,
                &mut objectives,
            );
            let ready = hud_bool(&hud_values, "ready");
            let can_ready = !projection.player.team.is_spectator()
                && matches!(
                    hud_string(&hud_values, "match_state"),
                    "warmup" | "countdown"
                );
            let slot_id =
                SlotId::new(slot).map_err(|_| ServerError::new("invalid published slot"))?;
            let health = wire_stat(projection.player.health);
            let armor = wire_stat(projection.player.armor);
            let inventory = InventoryWire::Present(projection.player.inventory.clone());
            locals.push((
                slot_id,
                LocalPlayerSnap {
                    pmove: projection.walk.state,
                    noclip: projection.noclip,
                    alive: projection.player.alive,
                    team: projection.player.team,
                    health,
                    armor,
                    can_shoot,
                    movement_locked: !projection.player.team.is_spectator()
                        && (self.movement_locked || !projection.player.alive),
                    is_ready: ready,
                    can_ready,
                    teleport_seq: self.sim.player_teleport_seq(slot).unwrap_or(0),
                    inventory: inventory.clone(),
                },
            ));
            let firing_laser = replication
                .players
                .iter()
                .find(|player| player.slot == slot)
                .is_some_and(|player| player.firing_laser);
            roster.push(PlayerRosterEntry {
                slot: slot_id,
                name: Some(
                    self.slots
                        .get(&slot)
                        .map_or_else(String::new, |record| record.name.clone()),
                ),
                is_bot,
                team: projection.player.team,
                alive: projection.player.alive,
                ready,
                is_carrier: hud_bool(&hud_values, "carrying"),
                teleport_seq: self.sim.player_teleport_seq(slot).unwrap_or(0),
                pose: Some(PlayerRosterPose {
                    origin: projection.player.origin,
                    velocity: projection.player.velocity,
                    yaw: projection.walk.view_angles.yaw,
                    pitch: projection.walk.view_angles.pitch,
                    firing_laser,
                    health,
                    armor,
                    inventory,
                }),
            });
            hud.push((slot_id, wire_hud(&hud_values, can_shoot)));
            if is_bot {
                let snapshot = self.make_bot_snapshot(BotSnapshotProjection {
                    slot,
                    owner: projection,
                    players: &projections,
                    hud: &hud_values,
                    objectives: &objectives,
                    projectiles: &sim_view.projectiles,
                    movers: &movers,
                });
                bot_snapshots.insert(slot, snapshot);
            }
        }
        let roster_views = Arc::new(self.project_roster_views(RosterProjectionContext {
            slots: &slot_ids,
            roster: &roster,
            players: &projections,
            strict_player_los: &strict_player_los,
            wire_visibility: &wire_visibility,
            wire_lookahead: &wire_lookahead,
            holds: &mut next_visibility_holds,
            tick: replication.server_tick,
        }));
        let projectile_views = Arc::new(self.project_projectile_views(
            &slot_ids,
            &projections,
            &sim_view.projectiles,
            &movers,
        ));
        let frame = MetadataFrame {
            tick: replication.server_tick,
            replication: Arc::new(replication),
            locals,
            roster,
            roster_views,
            hud,
            bots: bot_snapshots,
            projectile_views,
        };
        self.visibility_holds = next_visibility_holds;
        Ok(frame)
    }

    fn visibility_identity(
        &self,
        slot: u8,
        projection: &PlayerProjection,
    ) -> Option<VisibilityIdentity> {
        Some(VisibilityIdentity {
            revision: self.slot_revisions[usize::from(slot)],
            team: projection.player.team,
            kind: self.slots.get(&slot)?.kind,
            alive: projection.player.alive,
            noclip: projection.noclip,
            teleport_seq: self.sim.player_teleport_seq(slot).unwrap_or(0),
        })
    }

    fn project_roster_views(
        &self,
        mut context: RosterProjectionContext<'_>,
    ) -> Vec<(SlotId, Vec<PlayerRosterEntry>)> {
        let slots = context.slots;
        let identities = context
            .players
            .iter()
            .filter_map(|(&slot, projection)| {
                self.visibility_identity(slot, projection)
                    .map(|identity| (slot, identity))
            })
            .collect::<BTreeMap<_, _>>();
        slots
            .iter()
            .filter_map(|&recipient_slot| {
                let slot = SlotId::new(recipient_slot).ok()?;
                Some((
                    slot,
                    self.project_roster_for_recipient(recipient_slot, &mut context, &identities)?,
                ))
            })
            .collect()
    }

    fn project_roster_for_recipient(
        &self,
        recipient_slot: u8,
        context: &mut RosterProjectionContext<'_>,
        identities: &BTreeMap<u8, VisibilityIdentity>,
    ) -> Option<Vec<PlayerRosterEntry>> {
        let roster = context.roster;
        let players = context.players;
        let strict_player_los = context.strict_player_los;
        let wire_visibility = context.wire_visibility;
        let wire_lookahead = context.wire_lookahead;
        let holds = &mut *context.holds;
        let tick = context.tick;
        let recipient = players.get(&recipient_slot)?;
        let recipient_identity = identities.get(&recipient_slot).copied();
        Some(
            roster
                .iter()
                .map(|entry| {
                    let mut projected = entry.clone();
                    let target_slot = entry.slot.as_u8();
                    let target = players.get(&target_slot);
                    let same_slot = target_slot == recipient_slot;
                    let same_team = target.is_some_and(|target| {
                        self.are_teammates(recipient.player.team, target.player.team)
                    });
                    let key = usize::from(recipient_slot) * qf_protocol::types::MAX_SLOTS as usize
                        + usize::from(target_slot);
                    let enemy_pair = !same_slot
                        && entry.alive
                        && recipient.player.alive
                        && !recipient.player.team.is_spectator()
                        && !same_team;
                    let visible_enemy = if enemy_pair {
                        match (recipient_identity, identities.get(&target_slot).copied()) {
                            (Some(viewer), Some(target_identity)) if wire_visibility[key] => {
                                holds[key] = Some(VisibilityRecord {
                                    last_visible_tick: tick,
                                    viewer,
                                    target: target_identity,
                                });
                                true
                            }
                            (Some(viewer), Some(target_identity)) => {
                                let held = holds[key].is_some_and(|record| {
                                    record.viewer == viewer
                                        && record.target == target_identity
                                        && visibility_hold_is_recent(tick, record.last_visible_tick)
                                });
                                if !held {
                                    holds[key] = None;
                                }
                                held || wire_lookahead[key]
                            }
                            _ => {
                                holds[key] = None;
                                false
                            }
                        }
                    } else {
                        holds[key] = None;
                        false
                    };
                    let authorized = !same_slot
                        && entry.alive
                        && (recipient.player.team.is_spectator() || same_team);
                    let strict_visible_enemy = enemy_pair && strict_player_los[key];
                    if authorized || visible_enemy {
                        if !recipient.player.team.is_spectator()
                            && !same_team
                            && let Some(pose) = &mut projected.pose
                        {
                            pose.inventory = InventoryWire::Absent;
                        }
                    } else {
                        projected.pose = None;
                    }
                    if !authorized
                        && !strict_visible_enemy
                        && !same_slot
                        && !same_team
                        && !recipient.player.team.is_spectator()
                    {
                        projected.is_carrier = false;
                    }
                    projected
                })
                .collect(),
        )
    }

    fn strict_player_los_matrix(
        &self,
        players: &BTreeMap<u8, PlayerProjection>,
        movers: &[qf_sim::entities::MoverPose],
    ) -> [bool; PLAYER_LOS_CELLS] {
        let mut result = [false; PLAYER_LOS_CELLS];
        let slots = players.keys().copied().collect::<Vec<_>>();
        let width = qf_protocol::types::MAX_SLOTS as usize;
        for (index, &left_slot) in slots.iter().enumerate() {
            result[usize::from(left_slot) * width + usize::from(left_slot)] = true;
            let left = &players[&left_slot];
            for &right_slot in slots.iter().skip(index + 1) {
                let right = &players[&right_slot];
                let visible = left.player.team.is_spectator()
                    || right.player.team.is_spectator()
                    || self.are_teammates(left.player.team, right.player.team)
                    || self.trace_los(left.walk.eye_position(), right.walk.eye_position(), movers);
                result[usize::from(left_slot) * width + usize::from(right_slot)] = visible;
                result[usize::from(right_slot) * width + usize::from(left_slot)] = visible;
            }
        }
        result
    }

    fn wire_visibility_matrix(
        &self,
        players: &BTreeMap<u8, PlayerProjection>,
        movers: &[qf_sim::entities::MoverPose],
    ) -> ([bool; PLAYER_LOS_CELLS], [bool; PLAYER_LOS_CELLS]) {
        let mut current = [false; PLAYER_LOS_CELLS];
        let mut lookahead = [false; PLAYER_LOS_CELLS];
        let width = qf_protocol::types::MAX_SLOTS as usize;
        for (&viewer_slot, viewer) in players {
            if !viewer.player.alive || viewer.player.team.is_spectator() {
                continue;
            }
            for (&target_slot, target) in players {
                if viewer_slot == target_slot
                    || !target.player.alive
                    || self.are_teammates(viewer.player.team, target.player.team)
                {
                    continue;
                }
                let key = usize::from(viewer_slot) * width + usize::from(target_slot);
                (current[key], lookahead[key]) = self.wire_pair_visibility(viewer, target, movers);
            }
        }
        (current, lookahead)
    }

    fn wire_pair_visibility(
        &self,
        viewer: &PlayerProjection,
        target: &PlayerProjection,
        movers: &[qf_sim::entities::MoverPose],
    ) -> (bool, bool) {
        let viewer_eye = viewer.walk.eye_position();
        let target_eye = target.walk.eye_position();
        if self.trace_los(viewer_eye, target_eye, movers) {
            return (true, false);
        }
        if !self.valid_trace_origin(viewer_eye, movers)
            || !self.valid_trace_origin(target_eye, movers)
        {
            return (false, false);
        }

        // The slow path is capped at seven hull traces and five lookahead rays.
        let target_samples = Self::wire_hull_sample_points(&target.walk);
        for point in target_samples {
            if self.trace_los(viewer_eye, point, movers) {
                return (true, false);
            }
        }

        let viewer_future = self.clamped_lookahead(viewer_eye, viewer.walk.state.velocity, movers);
        let target_future = self.clamped_lookahead(target_eye, target.walk.state.velocity, movers);
        let viewer_offset = viewer_future - viewer_eye;
        let target_offset = target_future - target_eye;
        if viewer_offset.length_squared() <= f32::EPSILON
            && target_offset.length_squared() <= f32::EPSILON
        {
            return (false, false);
        }
        if self.trace_los(viewer_future, target_future, movers) {
            return (false, true);
        }
        let lookahead_visible = target_samples[3..]
            .iter()
            .any(|point| self.trace_los(viewer_future, *point + target_offset, movers));
        (false, lookahead_visible)
    }

    fn wire_hull_sample_points(walk: &WalkPlayer) -> [Vec3; 7] {
        let origin = walk.state.origin;
        let mins = walk.state.mins;
        let maxs = walk.state.maxs;
        let mid_z = (mins[2] + maxs[2]) * 0.5;
        [
            origin + Vec3::new(0.0, 0.0, mins[2] + 2.0),
            origin + Vec3::new(0.0, 0.0, mid_z),
            origin + Vec3::new(0.0, 0.0, maxs[2] - 2.0),
            origin + Vec3::new(mins[0] + 2.0, 0.0, mid_z),
            origin + Vec3::new(maxs[0] - 2.0, 0.0, mid_z),
            origin + Vec3::new(0.0, mins[1] + 2.0, mid_z),
            origin + Vec3::new(0.0, maxs[1] - 2.0, mid_z),
        ]
    }

    fn valid_trace_origin(&self, point: Vec3, movers: &[qf_sim::entities::MoverPose]) -> bool {
        point
            .to_array()
            .iter()
            .all(|coordinate| coordinate.is_finite())
            && self.trace_fraction(point, point, movers) >= 1.0
    }

    fn clamped_lookahead(
        &self,
        origin: Vec3,
        velocity: Vec3,
        movers: &[qf_sim::entities::MoverPose],
    ) -> Vec3 {
        if !velocity
            .to_array()
            .iter()
            .all(|coordinate| coordinate.is_finite())
        {
            return origin;
        }
        let mut offset = velocity * WIRE_LOOKAHEAD_SECONDS;
        let distance = offset.length();
        if !distance.is_finite() {
            return origin;
        }
        if distance > WIRE_LOOKAHEAD_MAX_DISTANCE {
            offset *= WIRE_LOOKAHEAD_MAX_DISTANCE / distance;
        }
        let distance = offset.length();
        if distance <= f32::EPSILON {
            return origin;
        }
        let fraction = self.trace_fraction(origin, origin + offset, movers);
        let safe_fraction = if fraction >= 1.0 {
            1.0
        } else {
            (fraction - 0.25 / distance).max(0.0)
        };
        origin + offset * safe_fraction
    }

    fn trace_fraction(
        &self,
        start: Vec3,
        end: Vec3,
        movers: &[qf_sim::entities::MoverPose],
    ) -> f32 {
        if !start
            .to_array()
            .iter()
            .all(|coordinate| coordinate.is_finite())
            || !end
                .to_array()
                .iter()
                .all(|coordinate| coordinate.is_finite())
        {
            return 0.0;
        }
        let world_trace = self
            .world
            .trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_SOLID);
        if world_trace.start_solid || !world_trace.fraction.is_finite() {
            return 0.0;
        }
        let mut fraction = world_trace.fraction.clamp(0.0, 1.0);
        for mover in movers {
            let angles = Angles::from_array(mover.angles.to_array());
            let pose = ModelPose {
                origin: mover.origin,
                axis: (!angles.is_zero()).then(|| angles.to_axis()),
            };
            if let Some((mins, maxs)) = self.models.model_bounds(mover.model) {
                let local_center = (mins + maxs) * 0.5;
                let center = pose.local_to_world_point(local_center);
                let radius = (maxs - local_center).length();
                if segment_distance_squared(start, end, center) > radius * radius {
                    continue;
                }
            }
            if let Some(trace) = self.models.trace_model(
                mover.model,
                &pose,
                (start, end, Vec3::ZERO, Vec3::ZERO),
                CONTENTS_SOLID,
            ) {
                if trace.start_solid || !trace.fraction.is_finite() {
                    return 0.0;
                }
                fraction = fraction.min(trace.fraction.clamp(0.0, 1.0));
            }
        }
        fraction
    }

    fn project_projectile_views(
        &self,
        slots: &[u8],
        players: &BTreeMap<u8, PlayerProjection>,
        projectiles: &[qf_sim::combat::Projectile],
        movers: &[qf_sim::entities::MoverPose],
    ) -> Vec<(SlotId, Vec<qf_sim::combat::Projectile>)> {
        slots
            .iter()
            .filter_map(|&recipient_slot| {
                let slot = SlotId::new(recipient_slot).ok()?;
                let recipient = players.get(&recipient_slot)?;
                let visible = projectiles
                    .iter()
                    .filter(|projectile| {
                        if recipient.player.team.is_spectator()
                            || projectile.owner == usize::from(recipient_slot)
                        {
                            return true;
                        }
                        self.trace_los(recipient.walk.eye_position(), projectile.origin, movers)
                    })
                    .cloned()
                    .collect();
                Some((slot, visible))
            })
            .collect()
    }
    fn bot_init_snapshot(&self, slot: u8, can_shoot: bool) -> BotSnapshot {
        let mut values = BTreeMap::new();
        let mut team_counts = BTreeMap::new();
        let slots = self.sim.map().player_slots();
        for (team, key) in [
            (Team::Alpha, "alpha"),
            (Team::Beta, "beta"),
            (Team::Spectator, "spectator"),
        ] {
            let count = slots
                .iter()
                .filter(|&&id| {
                    self.sim
                        .map()
                        .get_player(usize::from(id))
                        .is_some_and(|player| player.team == team)
                })
                .count();
            team_counts.insert(key.to_owned(), ScriptValue::Int(count as i64));
        }
        if let Some(player) = self.sim.map().get_player(usize::from(slot)) {
            let walk = self.sim.map().player(slot);
            values.insert("slot".into(), ScriptValue::Int(i64::from(slot)));
            values.insert("team".into(), ScriptValue::Int(player.team.index() as i64));
            values.insert("alive".into(), ScriptValue::Bool(player.alive));
            values.insert("origin".into(), vec3_script(player.origin));
            values.insert("velocity".into(), vec3_script(player.velocity));
            values.insert(
                "view_angles".into(),
                ScriptValue::Array(vec![
                    ScriptValue::Float(f64::from(walk.map_or(0.0, |walk| walk.view_angles.pitch))),
                    ScriptValue::Float(f64::from(walk.map_or(0.0, |walk| walk.view_angles.yaw))),
                    ScriptValue::Float(f64::from(walk.map_or(0.0, |walk| walk.view_angles.roll))),
                ]),
            );
            values.insert(
                "health".into(),
                ScriptValue::Float(f64::from(player.health)),
            );
            values.insert("armor".into(), ScriptValue::Float(f64::from(player.armor)));
            values.insert("can_shoot".into(), ScriptValue::Bool(can_shoot));
            values.insert(
                "inventory".into(),
                ScriptValue::Array(
                    player
                        .inventory
                        .owned()
                        .map(|(weapon, ammo)| {
                            let mut fields = BTreeMap::new();
                            fields.insert(
                                "name".into(),
                                ScriptValue::String(weapon.def().short_name.into()),
                            );
                            fields.insert("ammo".into(), ScriptValue::Int(i64::from(ammo)));
                            ScriptValue::Map(fields)
                        })
                        .collect(),
                ),
            );
        }
        values.insert(
            "now".into(),
            ScriptValue::Int(
                i64::try_from(self.sim.map().tick().saturating_mul(8)).unwrap_or(i64::MAX),
            ),
        );
        values.insert("is_ready".into(), ScriptValue::Bool(false));
        values.insert("can_ready".into(), ScriptValue::Bool(false));
        values.insert("team_counts".into(), ScriptValue::Map(team_counts));
        for (key, value) in [
            ("teammates", ScriptValue::Array(Vec::new())),
            ("visible_enemies", ScriptValue::Array(Vec::new())),
            ("visible_pickups", ScriptValue::Array(Vec::new())),
            ("visible_projectiles", ScriptValue::Array(Vec::new())),
            (
                "hud",
                ScriptValue::Map(BTreeMap::from([(
                    "can_shoot".into(),
                    ScriptValue::Bool(can_shoot),
                )])),
            ),
            ("objectives", ScriptValue::Array(Vec::new())),
        ] {
            values.insert(key.into(), value);
        }
        BotSnapshot {
            values,
            movers: self.sim.map().mover_poses().to_vec(),
        }
    }
    fn make_bot_snapshot(&self, projection: BotSnapshotProjection<'_>) -> BotSnapshot {
        let BotSnapshotProjection {
            slot,
            owner,
            players,
            hud,
            objectives,
            projectiles,
            movers,
        } = projection;
        let mut values = BTreeMap::new();
        let team = owner.player.team;
        let visible_slots = self
            .sim
            .players_in_los_radius(
                self.world.as_ref(),
                self.models.as_ref(),
                owner.walk.eye_position(),
                1_000_000_000.0,
                None,
            )
            .into_iter()
            .collect::<std::collections::BTreeSet<_>>();
        let observed_player = |id: u8, value: &PlayerProjection| {
            let mut fields = BTreeMap::new();
            fields.insert("id".into(), ScriptValue::Int(i64::from(id)));
            fields.insert(
                "team".into(),
                ScriptValue::Int(value.player.team.index() as i64),
            );
            fields.insert("alive".into(), ScriptValue::Bool(value.player.alive));
            fields.insert("origin".into(), vec3_script(value.player.origin));
            fields.insert("velocity".into(), vec3_script(value.player.velocity));
            ScriptValue::Map(fields)
        };
        let teammates = players
            .iter()
            .filter(|(id, player)| **id != slot && self.are_teammates(player.player.team, team))
            .map(|(&id, player)| observed_player(id, player))
            .collect::<Vec<_>>();
        let visible_enemies = players
            .iter()
            .filter(|(id, player)| {
                let id = **id;
                let enemy = id != slot
                    && player.player.alive
                    && !player.noclip
                    && !player.player.team.is_spectator()
                    && !self.are_teammates(player.player.team, team);
                enemy && visible_slots.contains(&id)
            })
            .map(|(&id, player)| observed_player(id, player))
            .collect::<Vec<_>>();
        let mut counts = BTreeMap::new();
        counts.insert(
            "alpha".into(),
            ScriptValue::Int(
                players
                    .values()
                    .filter(|p| p.player.team == Team::Alpha)
                    .count() as i64,
            ),
        );
        counts.insert(
            "beta".into(),
            ScriptValue::Int(
                players
                    .values()
                    .filter(|p| p.player.team == Team::Beta)
                    .count() as i64,
            ),
        );
        counts.insert(
            "spectator".into(),
            ScriptValue::Int(
                players
                    .values()
                    .filter(|p| p.player.team == Team::Spectator)
                    .count() as i64,
            ),
        );

        let inventory = owner
            .player
            .inventory
            .owned()
            .map(|(weapon, ammo)| {
                let mut item = BTreeMap::new();
                item.insert(
                    "name".into(),
                    ScriptValue::String(weapon.def().short_name.into()),
                );
                item.insert("ammo".into(), ScriptValue::Int(i64::from(ammo)));
                ScriptValue::Map(item)
            })
            .collect();
        let objectives = objectives.iter().map(objective_script).collect();
        let visible_pickups = self
            .catalog
            .entries()
            .iter()
            .filter_map(|entry| {
                let classname = entry.classname()?;
                if !(classname.starts_with("item_")
                    || classname.starts_with("weapon_")
                    || classname.starts_with("ammo_"))
                {
                    return None;
                }
                let origin = entry
                    .origin
                    .or_else(|| entry.world_bounds.map(|bounds| bounds.center()))?;
                if !self.trace_los(owner.walk.eye_position(), origin, movers) {
                    return None;
                }
                let mut marker = BTreeMap::new();
                marker.insert("kind".into(), ScriptValue::String(classname.to_owned()));
                marker.insert("label".into(), ScriptValue::String(classname.to_owned()));
                marker.insert("origin".into(), vec3_script(origin));
                Some(ScriptValue::Map(marker))
            })
            .collect();
        let visible_projectiles = projectiles
            .iter()
            .filter_map(|projectile| {
                let authorized = projectile.owner == usize::from(slot)
                    || self.trace_los(owner.walk.eye_position(), projectile.origin, movers);
                if !authorized {
                    return None;
                }
                let mut marker = BTreeMap::new();
                marker.insert(
                    "kind".into(),
                    ScriptValue::String(projectile.weapon.def().short_name.into()),
                );
                marker.insert("origin".into(), vec3_script(projectile.origin));
                marker.insert("velocity".into(), vec3_script(projectile.velocity));
                Some(ScriptValue::Map(marker))
            })
            .collect();
        let hud_map = bot_hud_map(hud);

        values.insert("slot".into(), ScriptValue::Int(i64::from(slot)));
        values.insert("team".into(), ScriptValue::Int(team.index() as i64));
        values.insert("alive".into(), ScriptValue::Bool(owner.player.alive));
        values.insert("origin".into(), vec3_script(owner.player.origin));
        values.insert("velocity".into(), vec3_script(owner.player.velocity));
        values.insert(
            "view_angles".into(),
            ScriptValue::Array(vec![
                ScriptValue::Float(f64::from(owner.walk.view_angles.pitch)),
                ScriptValue::Float(f64::from(owner.walk.view_angles.yaw)),
                ScriptValue::Float(f64::from(owner.walk.view_angles.roll)),
            ]),
        );
        values.insert(
            "health".into(),
            ScriptValue::Float(f64::from(owner.player.health)),
        );
        values.insert(
            "armor".into(),
            ScriptValue::Float(f64::from(owner.player.armor)),
        );
        values.insert(
            "can_shoot".into(),
            ScriptValue::Bool(
                hud_bool(hud, "can_shoot") && authoritative_can_shoot(&owner.player, owner.noclip),
            ),
        );
        values.insert("is_ready".into(), ScriptValue::Bool(hud_bool(hud, "ready")));
        values.insert(
            "can_ready".into(),
            ScriptValue::Bool(
                !team.is_spectator()
                    && matches!(hud_string(hud, "match_state"), "warmup" | "countdown"),
            ),
        );
        values.insert("inventory".into(), ScriptValue::Array(inventory));
        values.insert(
            "now".into(),
            ScriptValue::Int(
                i64::try_from(self.sim.map().tick().saturating_mul(8)).unwrap_or(i64::MAX),
            ),
        );
        values.insert("team_counts".into(), ScriptValue::Map(counts));
        values.insert("teammates".into(), ScriptValue::Array(teammates));
        values.insert(
            "visible_enemies".into(),
            ScriptValue::Array(visible_enemies),
        );
        values.insert(
            "visible_pickups".into(),
            ScriptValue::Array(visible_pickups),
        );
        values.insert(
            "visible_projectiles".into(),
            ScriptValue::Array(visible_projectiles),
        );
        values.insert("hud".into(), ScriptValue::Map(hud_map));
        values.insert("objectives".into(), ScriptValue::Array(objectives));
        BotSnapshot {
            values,
            movers: movers.to_vec(),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn sanitize_bomb_observations(
        &self,
        recipient_slot: u8,
        recipient: &PlayerProjection,
        players: &BTreeMap<u8, PlayerProjection>,
        movers: &[qf_sim::entities::MoverPose],
        dynamic_models: &[qf_sim::entities::DynamicModelView],
        verified_carrier_slot: Option<u8>,
        strict_player_los: &[bool; PLAYER_LOS_CELLS],
        hud: &mut HudValues,
        objectives: &mut Vec<ObjectiveMarker>,
    ) {
        sanitize_hud_string(hud, "gametype", |value| {
            matches!(value, "bomb" | "freeplay")
        });
        sanitize_hud_string(hud, "match_state", |value| {
            matches!(value, "warmup" | "countdown" | "playing" | "postmatch")
        });
        sanitize_hud_string(hud, "round_state", |value| {
            matches!(value, "pre" | "round" | "finished" | "post" | "")
        });
        sanitize_hud_string(hud, "bomb", |value| {
            matches!(
                value,
                "idle"
                    | "carried"
                    | "dropping"
                    | "dropped"
                    | "planting"
                    | "planted"
                    | "armed"
                    | "defused"
                    | "exploded"
                    | ""
            )
        });
        for key in ["site", "bomb_site", "plant_site"] {
            sanitize_hud_string(hud, key, |value| {
                value.is_empty() || self.objective_sites.iter().any(|(label, _)| label == value)
            });
            hud.entry(key.to_owned())
                .or_insert_with(|| Value::Str(String::new()));
        }
        objectives.retain_mut(|marker| {
            if marker.kind == "bomb_site" {
                marker.kind = "site".to_owned();
            }
            if !matches!(
                marker.kind.as_str(),
                "site" | "bomb" | "objective" | "capture" | "point"
            ) {
                return false;
            }
            if !marker.label.is_empty()
                && marker.label != "BOMB"
                && !self
                    .objective_sites
                    .iter()
                    .any(|(label, _)| label == &marker.label)
            {
                marker.label = if marker.kind == "bomb" {
                    "BOMB".to_owned()
                } else {
                    String::new()
                };
            }
            true
        });

        if hud_string(hud, "bomb") == "carried" {
            let carried_origin = verified_carrier_slot.and_then(|carrier_slot| {
                let carrier = players.get(&carrier_slot)?;
                let authorized = recipient_slot == carrier_slot
                    || recipient.player.team.is_spectator()
                    || self.are_teammates(recipient.player.team, carrier.player.team)
                    || (recipient.player.alive
                        && carrier.player.alive
                        && strict_player_los[usize::from(recipient_slot)
                            * qf_protocol::types::MAX_SLOTS as usize
                            + usize::from(carrier_slot)]);
                authorized.then_some(carrier.player.origin)
            });
            if let Some(origin) = carried_origin {
                hud.insert("bomb_origin".into(), Value::Vec3(origin));
            } else {
                hud.remove("bomb_origin");
            }
        } else {
            let carrier_slot = match hud.get("bomb_carrier") {
                Some(Value::Int(slot)) => u8::try_from(*slot).ok(),
                _ => None,
            };
            let carrier_visible = carrier_slot
                .and_then(|slot| players.get(&slot).map(|carrier| (slot, carrier)))
                .is_some_and(|(slot, carrier)| {
                    recipient.player.team.is_spectator()
                        || slot == recipient_slot
                        || self.are_teammates(recipient.player.team, carrier.player.team)
                        || (recipient.player.alive
                            && self.trace_los(
                                recipient.walk.eye_position(),
                                carrier.walk.eye_position(),
                                movers,
                            ))
                });
            let public_bomb_origin = matches!(
                hud_string(hud, "bomb"),
                "dropped" | "planting" | "planted" | "armed" | "defused"
            );
            let bomb_origin_has_provenance = match hud.get("bomb_origin") {
                Some(Value::Vec3(origin)) => {
                    let within_one_unit =
                        |candidate: Vec3| (candidate - *origin).length_squared() <= 1.0;
                    dynamic_models
                        .iter()
                        .any(|model| within_one_unit(model.origin))
                        || self
                            .objective_sites
                            .iter()
                            .any(|(_, site)| within_one_unit(*site))
                        || players.iter().any(|(&slot, player)| {
                            within_one_unit(player.player.origin)
                                && (slot == recipient_slot
                                    || self
                                        .are_teammates(recipient.player.team, player.player.team)
                                    || (recipient.player.alive
                                        && self.trace_los(
                                            recipient.walk.eye_position(),
                                            player.walk.eye_position(),
                                            movers,
                                        )))
                        })
                }
                _ => false,
            };
            if !recipient.player.team.is_spectator()
                && (!(public_bomb_origin || carrier_visible) || !bomb_origin_has_provenance)
            {
                hud.remove("bomb_origin");
            }
        }
        objectives.retain(|marker| {
            if recipient.player.team.is_spectator() {
                return true;
            }
            let marker_matches = |origin: Vec3| (origin - marker.origin).length_squared() <= 1.0;
            let registered_site = self
                .objective_sites
                .iter()
                .any(|(_, origin)| marker_matches(*origin));
            let static_capture_indicator = self.catalog.entries().iter().any(|entry| {
                entry.classname() == Some("misc_capture_area_indicator")
                    && entry.origin.is_some_and(marker_matches)
            });
            let dynamic_model = dynamic_models
                .iter()
                .any(|model| marker_matches(model.origin));
            let visible_player = players.iter().any(|(&slot, player)| {
                marker_matches(player.player.origin)
                    && (slot == recipient_slot
                        || self.are_teammates(recipient.player.team, player.player.team)
                        || (recipient.player.alive
                            && self.trace_los(
                                recipient.walk.eye_position(),
                                player.walk.eye_position(),
                                movers,
                            )))
            });
            registered_site || static_capture_indicator || dynamic_model || visible_player
        });
        hud.remove("bomb_carrier");
    }
    fn trace_los(&self, start: Vec3, end: Vec3, movers: &[qf_sim::entities::MoverPose]) -> bool {
        self.trace_fraction(start, end, movers) >= 1.0
    }
}

fn visibility_hold_is_recent(tick: u32, last_visible_tick: u32) -> bool {
    tick.wrapping_sub(last_visible_tick) <= ROSTER_VISIBLE_HOLD_TICKS
}

fn find_verified_carrier_slot(
    huds: &BTreeMap<u8, HudValues>,
    players: &BTreeMap<u8, PlayerProjection>,
) -> Option<u8> {
    let mut carrying = players.iter().filter_map(|(&slot, projection)| {
        (projection.player.alive && huds.get(&slot).is_some_and(|hud| hud_bool(hud, "carrying")))
            .then_some(slot)
    });
    let slot = carrying.next()?;
    if carrying.next().is_some() {
        return None;
    }
    let projection = players.get(&slot)?;
    let hud = huds.get(&slot)?;
    matches!(hud.get("bomb_origin"), Some(Value::Vec3(origin)) if *origin == projection.player.origin)
        .then_some(slot)
}

fn segment_distance_squared(start: Vec3, end: Vec3, point: Vec3) -> f32 {
    let segment = end - start;
    let length_squared = segment.length_squared();
    let scale = if length_squared > 0.0 {
        ((point - start).dot(segment) / length_squared).clamp(0.0, 1.0)
    } else {
        0.0
    };
    (start + segment * scale - point).length_squared()
}
fn sanitize_hud_string(values: &mut HudValues, key: &str, is_allowed: impl FnOnce(&str) -> bool) {
    let Some(value) = values.get(key) else {
        return;
    };
    let allowed = matches!(value, Value::Str(value) if is_allowed(value));
    if !allowed {
        values.insert(key.to_owned(), Value::Str(String::new()));
    }
}
fn option_value_is_valid(definition: &GametypeOptionDef, value: &str) -> bool {
    match definition.kind {
        OptionKind::Toggle => {
            matches!(value, "on" | "off")
                || definition
                    .choices
                    .iter()
                    .any(|choice| choice.value == value)
        }
        OptionKind::SingleSelect => definition
            .choices
            .iter()
            .any(|choice| choice.value == value),
        OptionKind::MultiSelect { count } => {
            let tokens = value.split_ascii_whitespace().collect::<Vec<_>>();
            tokens.len() == usize::from(count)
                && tokens
                    .iter()
                    .copied()
                    .collect::<std::collections::BTreeSet<_>>()
                    .len()
                    == tokens.len()
                && tokens.iter().all(|token| {
                    definition
                        .choices
                        .iter()
                        .any(|choice| choice.value == *token)
                })
        }
    }
}
fn authoritative_can_shoot(player: &qf_sim::combat::player::Player, noclip: bool) -> bool {
    player.alive && player.team.is_playing() && !noclip
}

fn wire_stat(value: f32) -> i16 {
    if value.is_finite() {
        value.round().clamp(i16::MIN as f32, i16::MAX as f32) as i16
    } else {
        0
    }
}

fn wire_hud(values: &HudValues, can_shoot: bool) -> GametypeHudWire {
    if hud_string(values, "gametype") != "bomb" {
        return GametypeHudWire::Freeplay { can_shoot };
    }
    GametypeHudWire::Bomb(BombHudWire {
        match_state: hud_string(values, "match_state").to_owned(),
        round_state: hud_string(values, "round_state").to_owned(),
        round: hud_i32(values, "round"),
        clock_ms: hud_i32(values, "clock_ms"),
        score: [
            hud_i32(values, "score_alpha"),
            hud_i32(values, "score_beta"),
        ],
        attacker: hud_bool(values, "attacker"),
        carrying: hud_bool(values, "carrying"),
        bomb: hud_string(values, "bomb").to_owned(),
        bomb_origin: match values.get("bomb_origin") {
            Some(Value::Vec3(value)) => Some(*value),
            _ => None,
        },
        site: hud_string(values, "site").to_owned(),
        plant_site: hud_string(values, "plant_site").to_owned(),
        progress: hud_f32(values, "progress").clamp(0.0, 1.0),
        winner: hud_i32(values, "winner").clamp(i8::MIN as i32, i8::MAX as i32) as i8,
        can_shoot,
        ready: hud_bool(values, "ready"),
        carrier_pref: hud_bool(values, "carrier_pref"),
        spectating: hud_bool(values, "spectating"),
    })
}

fn bot_hud_map(values: &HudValues) -> BTreeMap<String, ScriptValue> {
    const SCALAR_KEYS: &[&str] = &[
        "gametype",
        "match_state",
        "round_state",
        "round",
        "clock_ms",
        "score_alpha",
        "score_beta",
        "team",
        "attacker",
        "alive",
        "health",
        "armor",
        "carrying",
        "bomb",
        "site",
        "bomb_site",
        "plant_site",
        "progress",
        "winner",
        "can_shoot",
        "ready",
        "can_ready",
        "carrier_pref",
        "spectating",
        "kills",
        "deaths",
    ];
    values
        .iter()
        .filter(|(key, value)| {
            (SCALAR_KEYS.contains(&key.as_str()) && !matches!(value, Value::Vec3(_)))
                || (*key == "bomb_origin" && matches!(value, Value::Vec3(_)))
        })
        .map(|(key, value)| (key.clone(), value_script(value)))
        .collect()
}
fn hud_string<'a>(values: &'a HudValues, key: &str) -> &'a str {
    match values.get(key) {
        Some(Value::Str(value)) => value,
        _ => "",
    }
}
fn hud_bool(values: &HudValues, key: &str) -> bool {
    matches!(values.get(key), Some(Value::Bool(true)))
}
fn hud_i32(values: &HudValues, key: &str) -> i32 {
    match values.get(key) {
        Some(Value::Int(value)) => (*value).clamp(i64::from(i32::MIN), i64::from(i32::MAX)) as i32,
        Some(Value::Float(value)) if value.is_finite() => value
            .round()
            .clamp(f64::from(i32::MIN), f64::from(i32::MAX))
            as i32,
        _ => 0,
    }
}
fn hud_f32(values: &HudValues, key: &str) -> f32 {
    match values.get(key) {
        Some(Value::Float(value)) => *value as f32,
        Some(Value::Int(value)) => *value as f32,
        _ => 0.0,
    }
}
fn value_script(value: &Value) -> ScriptValue {
    match value {
        Value::Int(value) => ScriptValue::Int(*value),
        Value::Float(value) => ScriptValue::Float(*value),
        Value::Bool(value) => ScriptValue::Bool(*value),
        Value::Str(value) => ScriptValue::String(value.clone()),
        Value::Vec3(value) => vec3_script(*value),
    }
}
fn vec3_script(value: Vec3) -> ScriptValue {
    ScriptValue::Array(
        value
            .to_array()
            .into_iter()
            .map(|v| ScriptValue::Float(f64::from(v)))
            .collect(),
    )
}
fn objective_script(value: &ObjectiveMarker) -> ScriptValue {
    let mut fields = BTreeMap::new();
    fields.insert("kind".into(), ScriptValue::String(value.kind.clone()));
    fields.insert("label".into(), ScriptValue::String(value.label.clone()));
    fields.insert("origin".into(), vec3_script(value.origin));
    ScriptValue::Map(fields)
}

fn sequence_newer(candidate: u32, previous: u32) -> bool {
    candidate != previous && candidate.wrapping_sub(previous) < (1_u32 << 31)
}

fn neutral_missing_walk_view_angles(player: &WalkPlayer) -> ViewAngles {
    let replay_entity = std::array::from_fn(|index| {
        let authority_short = angle_to_short(player.state.view_angles[index]) as i16;
        let replay_short = authority_short.wrapping_sub(player.state.delta_angles[index]);
        short_to_angle(replay_short)
    });
    Angles::from_array(replay_entity).to_view()
}

fn missing_walk_command(player: Option<&WalkPlayer>, noclip: bool) -> WalkCommand {
    let view_angles = if noclip {
        player.map_or(ViewAngles::ZERO, |player| player.view_angles)
    } else {
        player.map_or(ViewAngles::ZERO, neutral_missing_walk_view_angles)
    };
    WalkCommand {
        forward: 0.0,
        right: 0.0,
        up: 0.0,
        special: false,
        zoom: false,
        view_angles,
    }
}

fn sanitize_walk(mut command: WalkCommand, fallback: ViewAngles, locked: bool) -> WalkCommand {
    if ![
        command.forward,
        command.right,
        command.up,
        command.view_angles.pitch,
        command.view_angles.yaw,
        command.view_angles.roll,
    ]
    .into_iter()
    .all(f32::is_finite)
    {
        command = WalkCommand {
            view_angles: fallback,
            ..WalkCommand::default()
        };
    }
    command.forward = command.forward.clamp(-1.0, 1.0);
    command.right = command.right.clamp(-1.0, 1.0);
    command.up = command.up.clamp(-1.0, 1.0);
    command.view_angles.pitch = command.view_angles.pitch.clamp(-90.0, 90.0);
    command.view_angles.yaw = command.view_angles.yaw.clamp(-36_000.0, 36_000.0);
    command.view_angles.roll = command.view_angles.roll.clamp(-360.0, 360.0);
    if locked {
        command.up = command.up.min(0.0);
        command.special = false;
    }
    command
}

fn sanitize_decision(decision: BotDecision) -> BotDecision {
    let walk = &decision.walk;
    let valid = [
        walk.forward,
        walk.right,
        walk.up,
        walk.view_angles.pitch,
        walk.view_angles.yaw,
        walk.view_angles.roll,
    ]
    .into_iter()
    .all(f32::is_finite)
        && (-1.0..=1.0).contains(&walk.forward)
        && (-1.0..=1.0).contains(&walk.right)
        && (-1.0..=1.0).contains(&walk.up)
        && (-90.0..=90.0).contains(&walk.view_angles.pitch)
        && f64::from(walk.view_angles.yaw).abs() <= 36_000.0
        && walk.view_angles.roll.abs() <= 360.0
        && decision.weapon.cycle.unsigned_abs() <= 10
        && decision.commands.len() <= 8;
    if !valid {
        return BotDecision::neutral();
    }
    decision
}

fn validate_name(name: &str) -> ServerResult<()> {
    if name.is_empty() || name.len() > 64 || name.chars().any(char::is_control) {
        Err(ServerError::new(
            "player name must contain 1..=64 non-control bytes",
        ))
    } else {
        Ok(())
    }
}

fn default_cvars() -> BTreeMap<String, String> {
    [
        ("g_bomb_roundtime", "60"),
        ("g_bomb_bombtimer", "30"),
        ("g_bomb_armtime", "4"),
        ("g_bomb_defusetime", "7"),
        ("g_bomb_carriers", "1"),
        ("g_bomb_spawnprotection", "3"),
        ("g_scorelimit", "16"),
        ("g_timelimit", "0"),
    ]
    .into_iter()
    .map(|(key, value)| (key.to_owned(), value.to_owned()))
    .collect()
}

fn slot_kind_tag(kind: SlotKind) -> u8 {
    match kind {
        SlotKind::Empty => 0,
        SlotKind::Human => 1,
        SlotKind::Bot => 2,
    }
}

fn hash_operation(hash: &mut StateHasher, operation: &QueuedOperation) {
    match operation {
        QueuedOperation::AddHuman { slot, name, team } => {
            hash.u8(1);
            hash.u8(*slot);
            hash.str(name);
            hash.u8(team.index() as u8);
        }
        QueuedOperation::AddBot { slot, name, bot } => {
            hash.u8(2);
            hash.u8(*slot);
            hash.str(name);
            hash.u64(bot.state_hash());
        }
        QueuedOperation::Remove { slot } => {
            hash.u8(3);
            hash.u8(*slot);
        }
        QueuedOperation::Rename { slot, name } => {
            hash.u8(6);
            hash.u8(*slot);
            hash.str(name);
        }
        QueuedOperation::Command { command, .. } => {
            hash.u8(4);
            hash.u8(command.slot.as_u8());
            hash.str(&command.name);
            hash.str(&command.args);
        }
        QueuedOperation::ToggleNoclip { slot, .. } => {
            hash.u8(7);
            hash.u8(*slot);
        }
        QueuedOperation::StartMatch => hash.u8(5),
    }
}

fn hash_filter(hash: &mut StateHasher, filter: &MapSpawnFilter) {
    hash.str(&filter.mode_tag);
    hash.bool(filter.team_based);
    hash.bool(filter.spawn_pickups);
    hash.i64(i64::from(filter.max_players_in_team));
}

fn hash_pmove_stats(hash: &mut StateHasher, stats: &PmoveStats) {
    hash.u32(stats.features);
    hash.i64(i64::from(stats.no_user_control));
    hash.i64(i64::from(stats.knockback));
    hash.i64(i64::from(stats.crouch_time));
    hash.i64(i64::from(stats.zoom_time));
    hash.i64(i64::from(stats.dash_time));
    hash.i64(i64::from(stats.wall_jump_time));
    hash.i64(i64::from(stats.no_auto_attack));
    hash.i64(i64::from(stats.stun));
    hash.i64(i64::from(stats.max_speed));
    hash.i64(i64::from(stats.jump_speed));
    hash.i64(i64::from(stats.dash_speed));
    hash.i64(i64::from(stats.forward_time));
    hash.i64(i64::from(stats.crouch_slide_time));
}

fn hash_net_event(hash: &mut StateHasher, event: &NetGameEvent) {
    let message = S2CReliable::Events {
        server_tick: 0,
        events: vec![event.clone()],
    };
    let mut encoded = [0_u8; qf_protocol::types::MAX_RELIABLE_MESSAGE];
    let length = <S2CReliable as qf_protocol::driver::ReliableWire>::encode(&message, &mut encoded)
        .expect("one authoritative event must fit the reliable wire format");
    hash.u64(length as u64);
    hash.bytes(&encoded[..length]);
}
struct StateHasher(u64);
impl StateHasher {
    fn new() -> Self {
        Self(0xCBF2_9CE4_8422_2325)
    }
    fn bytes(&mut self, values: &[u8]) {
        for byte in values {
            self.0 = (self.0 ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01B3);
        }
    }
    fn u8(&mut self, value: u8) {
        self.bytes(&[value]);
    }
    fn bool(&mut self, value: bool) {
        self.u8(u8::from(value));
    }
    fn u32(&mut self, value: u32) {
        self.bytes(&value.to_le_bytes());
    }
    fn u64(&mut self, value: u64) {
        self.bytes(&value.to_le_bytes());
    }
    fn i64(&mut self, value: i64) {
        self.bytes(&value.to_le_bytes());
    }
    fn f32(&mut self, value: f32) {
        self.u32(value.to_bits());
    }
    fn str(&mut self, value: &str) {
        self.u64(value.len() as u64);
        self.bytes(value.as_bytes());
    }
    fn finish(self) -> u64 {
        self.0
    }
}

#[cfg(test)]
mod tests {
    use super::{
        BotSnapshotProjection, PlayerProjection, SimEvent, missing_walk_command, sanitize_decision,
        sanitize_walk,
    };
    use crate::bot::{BotContext, BotDecision, BotProgram, RhaiBotHost};
    use crate::gametype::{HudValues, RhaiGametypeHost, ScriptValue};
    use crate::{ServerConfig, ServerMatch, ServerResult};
    use qf_content::bsp::entities::Entity;
    use qf_math::{Angles, Vec3, ViewAngles};
    use qf_protocol::{NetGameEvent, ServerFlags, SlotId};
    use qf_sim::combat::{Projectile, Team, WeaponId};
    use qf_sim::entities::BrushModels;
    use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
    use qf_sim::movement::walk::{WalkCommand, WalkPlayer};
    use std::collections::BTreeMap;
    use std::sync::{Arc, Mutex};

    #[derive(Default)]
    struct VisibilityWorld {
        blocked: Arc<std::sync::atomic::AtomicBool>,
    }

    impl PmoveWorld for VisibilityWorld {
        fn trace(
            &self,
            start: Vec3,
            mins: Vec3,
            maxs: Vec3,
            end: Vec3,
            _contents_mask: u32,
        ) -> PmTrace {
            if !self.blocked.load(std::sync::atomic::Ordering::Relaxed)
                || mins != Vec3::ZERO
                || maxs != Vec3::ZERO
            {
                return PmTrace::miss(end);
            }
            let in_wall = |point: Vec3| {
                (400.0..=450.0).contains(&point[0])
                    && (-128.0..=128.0).contains(&point[1])
                    && (0.0..=180.0).contains(&point[2])
            };
            if in_wall(start) {
                let mut trace = PmTrace::miss(start);
                trace.fraction = 0.0;
                trace.start_solid = true;
                trace.contents = qf_sim::movement::pmove::CONTENTS_SOLID;
                return trace;
            }
            let dx = end[0] - start[0];
            if dx == 0.0 {
                return PmTrace::miss(end);
            }
            let fraction = (400.0 - start[0]) / dx;
            if !(0.0..=1.0).contains(&fraction) {
                return PmTrace::miss(end);
            }
            let point = start.lerp(end, fraction);
            if !in_wall(point) {
                return PmTrace::miss(end);
            }
            let mut trace = PmTrace::miss(point);
            trace.fraction = fraction;
            trace.contents = qf_sim::movement::pmove::CONTENTS_SOLID;
            trace
        }

        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    impl BrushModels for VisibilityWorld {
        fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
            (index == 9).then_some((Vec3::new(0.0, -24.0, 0.0), Vec3::new(50.0, 24.0, 128.0)))
        }

        fn box_touches_model(
            &self,
            _index: usize,
            _origin: Vec3,
            _mins: Vec3,
            _maxs: Vec3,
        ) -> bool {
            false
        }
    }
    #[derive(Default)]
    struct EmptyWorld;

    impl PmoveWorld for EmptyWorld {
        fn trace(
            &self,
            _start: Vec3,
            _mins: Vec3,
            _maxs: Vec3,
            end: Vec3,
            _contents_mask: u32,
        ) -> PmTrace {
            PmTrace::miss(end)
        }
        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    impl BrushModels for EmptyWorld {
        fn model_bounds(&self, _index: usize) -> Option<(Vec3, Vec3)> {
            None
        }
        fn box_touches_model(
            &self,
            _index: usize,
            _origin: Vec3,
            _mins: Vec3,
            _maxs: Vec3,
        ) -> bool {
            false
        }
    }

    const SPATIAL_PRIVACY_SCRIPT: &str = r#"
        fn spawn_filter() { #{ mode_tag: "spatial-privacy", team_based: true, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { }
        fn on_player_joined(g, id) {
            if id == 1 { g.spawn_at(id, [800.0, 0.0, 24.0], 180.0); }
            else { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
            g.set_health(id, 100.0);
        }
        fn hud(g, id) { #{ can_shoot: false } }
    "#;

    fn spatial_privacy_match(world: Arc<VisibilityWorld>) -> ServerMatch {
        let game_type = RhaiGametypeHost::compile(SPATIAL_PRIVACY_SCRIPT).unwrap();
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 0xD_01,
                max_clients: 4,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        game.add_bot(
            SlotId::new(2).unwrap(),
            "bot-viewer".into(),
            Box::new(RhaiBotHost::compile("fn init_bot(b) { } fn tick_bot(b) { }").unwrap()),
        )
        .unwrap();
        game.add_human(SlotId::new(0).unwrap(), "human-viewer".into(), Team::Alpha)
            .unwrap();
        game.add_human(SlotId::new(1).unwrap(), "source".into(), Team::Alpha)
            .unwrap();
        game.add_human(SlotId::new(3).unwrap(), "spectator".into(), Team::Spectator)
            .unwrap();
        game.tick(&[]).unwrap();
        game
    }

    fn spatial_test_players(game: &ServerMatch) -> BTreeMap<u8, PlayerProjection> {
        (0_u8..4)
            .map(|slot| {
                (
                    slot,
                    PlayerProjection {
                        player: game
                            .inner
                            .sim
                            .map()
                            .get_player(usize::from(slot))
                            .expect("test player"),
                        walk: game
                            .inner
                            .sim
                            .map()
                            .player(slot)
                            .expect("test walk player")
                            .clone(),
                        noclip: game.inner.sim.noclip(slot),
                    },
                )
            })
            .collect()
    }

    fn spatial_event(origin: Vec3) -> Vec<NetGameEvent> {
        vec![
            NetGameEvent::Explosion { origin },
            NetGameEvent::Sound(qf_sim::sound::SoundEvent::Play {
                sound: qf_sim::sound::SoundName::Path("sounds/world/test".into()),
                position: qf_sim::sound::SoundPosition::World {
                    origin,
                    attenuation: 1.0,
                },
                volume: 1.0,
                channel: qf_sim::sound::SoundChannel::Auto,
            }),
            NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                key: 77,
                sound: qf_sim::sound::SoundName::Path("sounds/world/loop".into()),
                position: qf_sim::sound::SoundPosition::World {
                    origin,
                    attenuation: 1.0,
                },
                volume: 1.0,
            }),
            NetGameEvent::Pickup {
                event: qf_sim::combat::pickups::PickupEvent::PickedUp {
                    pickup: 11,
                    item: qf_sim::combat::items::ItemId(0),
                    player: 1,
                },
                origin,
            },
            NetGameEvent::Pickup {
                event: qf_sim::combat::pickups::PickupEvent::Respawned {
                    pickup: 11,
                    item: qf_sim::combat::items::ItemId(0),
                },
                origin,
            },
            NetGameEvent::Announcement {
                text: "public state".into(),
            },
            NetGameEvent::Sound(qf_sim::sound::SoundEvent::Play {
                sound: qf_sim::sound::SoundName::Path("sounds/world/local".into()),
                position: qf_sim::sound::SoundPosition::Local,
                volume: 1.0,
                channel: qf_sim::sound::SoundChannel::Auto,
            }),
            NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                key: 88,
                sound: qf_sim::sound::SoundName::Path("sounds/world/local-loop".into()),
                position: qf_sim::sound::SoundPosition::Local,
                volume: 1.0,
            }),
            NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key: 77 }),
        ]
    }

    fn world_loop_start(origin: Vec3) -> NetGameEvent {
        NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
            key: 77,
            sound: qf_sim::sound::SoundName::Path("sounds/world/loop".into()),
            position: qf_sim::sound::SoundPosition::World {
                origin,
                attenuation: 1.0,
            },
            volume: 1.0,
        })
    }

    fn loop_start_count(events: &[NetGameEvent], key: u32) -> usize {
        events
            .iter()
            .filter(|event| {
                matches!(
                    event,
                    NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                        key: found,
                        position: qf_sim::sound::SoundPosition::World { .. },
                        ..
                    }) if *found == key
                )
            })
            .count()
    }

    fn loop_stop_count(events: &[NetGameEvent], key: u32) -> usize {
        events
            .iter()
            .filter(|event| {
                matches!(
                    event,
                    NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key: found })
                        if *found == key
                )
            })
            .count()
    }

    const LOOP_TEST_SCRIPT: &str = r#"
        fn spawn_filter() { #{ mode_tag: "loop-test", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
        fn init(g) { }
        fn tick(g) { }
        fn on_player_joined(g, id) { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
        fn hud(g, id) { #{ can_shoot: false } }
    "#;

    fn loop_test_entity(properties: &[(&str, &str)]) -> Entity {
        Entity {
            properties: properties
                .iter()
                .map(|(key, value)| ((*key).to_owned(), (*value).to_owned()))
                .collect(),
        }
    }

    fn loop_test_match(world: Arc<VisibilityWorld>, entities: &[Entity]) -> ServerMatch {
        let game_type = RhaiGametypeHost::compile(LOOP_TEST_SCRIPT).unwrap();
        ServerMatch::with_world(
            ServerConfig {
                seed: 0xD_77,
                max_clients: 4,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            entities,
            &[],
            Box::new(game_type),
        )
        .unwrap()
    }

    #[derive(Clone)]
    struct LoopEventRecorder(Arc<Mutex<Vec<NetGameEvent>>>);

    impl BotProgram for LoopEventRecorder {
        fn init_bot(&mut self, _bot: &mut BotContext<'_>) -> ServerResult<()> {
            Ok(())
        }

        fn tick_bot(&mut self, _bot: &mut BotContext<'_>) -> ServerResult<BotDecision> {
            Ok(BotDecision::neutral())
        }

        fn on_bot_event(
            &mut self,
            _bot: &mut BotContext<'_>,
            event: &NetGameEvent,
        ) -> ServerResult<()> {
            if matches!(
                event,
                NetGameEvent::Sound(
                    qf_sim::sound::SoundEvent::LoopStart { .. }
                        | qf_sim::sound::SoundEvent::LoopStop { .. }
                )
            ) {
                self.0.lock().unwrap().push(event.clone());
            }
            Ok(())
        }

        fn state_hash(&self) -> u64 {
            0
        }
    }
    fn spatial_event_count(events: &[NetGameEvent]) -> usize {
        events
            .iter()
            .filter(|event| {
                matches!(
                    event,
                    NetGameEvent::Explosion { .. }
                        | NetGameEvent::Pickup { .. }
                        | NetGameEvent::Sound(
                            qf_sim::sound::SoundEvent::Play {
                                position: qf_sim::sound::SoundPosition::World { .. },
                                ..
                            } | qf_sim::sound::SoundEvent::LoopStart {
                                position: qf_sim::sound::SoundPosition::World { .. },
                                ..
                            }
                        )
                )
            })
            .count()
    }

    fn bot_projectile_count(snapshot: &super::BotSnapshot) -> usize {
        match snapshot.values.get("visible_projectiles") {
            Some(ScriptValue::Array(projectiles)) => projectiles.len(),
            _ => panic!("bot snapshot contains visible_projectiles"),
        }
    }

    #[test]
    fn spatial_events_require_recipient_visibility_but_keep_public_state_and_loop_stops() {
        let world = Arc::new(VisibilityWorld::default());
        let game = spatial_privacy_match(world.clone());
        let hidden_origin = Vec3::new(800.0, 0.0, 24.0);
        let events = spatial_event(hidden_origin);
        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);

        for (slot, kind) in [(0, "human"), (2, "bot")] {
            let recipient = SlotId::new(slot).unwrap();
            let filtered = game.inner.filter_events_for_recipient(recipient, &events);
            assert!(
                spatial_event_count(&filtered) == 0,
                "hidden world coordinates and pickup identity are withheld from {kind} recipients"
            );
            assert!(filtered.iter().any(|event| matches!(
                event,
                NetGameEvent::Announcement { text } if text == "public state"
            )));
            assert!(filtered.iter().any(|event| matches!(
                event,
                NetGameEvent::Sound(qf_sim::sound::SoundEvent::Play {
                    position: qf_sim::sound::SoundPosition::Local,
                    ..
                })
            )));
            assert!(filtered.iter().any(|event| matches!(
                event,
                NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key: 77 })
            )));
            assert!(filtered.iter().any(|event| matches!(
                event,
                NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStart {
                    key: 88,
                    position: qf_sim::sound::SoundPosition::Local,
                    ..
                })
            )));
        }

        let actor_events = game
            .inner
            .filter_events_for_recipient(SlotId::new(1).unwrap(), &events);
        assert!(
            spatial_event_count(&actor_events) == 5,
            "the source retains local events"
        );
        let spectator_events = game
            .inner
            .filter_events_for_recipient(SlotId::new(3).unwrap(), &events);
        assert!(
            spatial_event_count(&spectator_events) == 5,
            "spectators retain world events"
        );

        let identity_only = NetGameEvent::Pickup {
            event: qf_sim::combat::pickups::PickupEvent::PickedUp {
                pickup: 12,
                item: qf_sim::combat::items::ItemId(0),
                player: 1,
            },
            origin: Vec3::new(100.0, 0.0, 24.0),
        };
        for slot in [0, 2] {
            assert!(
                game.inner
                    .filter_events_for_recipient(
                        SlotId::new(slot).unwrap(),
                        std::slice::from_ref(&identity_only)
                    )
                    .is_empty(),
                "a visible pickup origin does not authorize a hidden picker identity"
            );
        }

        world
            .blocked
            .store(false, std::sync::atomic::Ordering::Relaxed);
        for slot in [0, 2] {
            let filtered = game
                .inner
                .filter_events_for_recipient(SlotId::new(slot).unwrap(), &events);
            assert!(
                spatial_event_count(&filtered) == 5,
                "clear LOS exposes spatial events"
            );
        }
    }

    #[test]
    fn active_world_loops_resynchronize_across_visibility_for_humans_and_bots() {
        let world = Arc::new(VisibilityWorld::default());
        let mut game = spatial_privacy_match(world.clone());
        let _ = game.inner.drain_events();
        let start = world_loop_start(Vec3::new(800.0, 0.0, 24.0));
        let recipients = [SlotId::new(0).unwrap(), SlotId::new(2).unwrap()];
        let initial_hash = game.inner.state_hash();
        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);

        for recipient in recipients {
            let hidden = game
                .inner
                .filter_events_for_recipient(recipient, std::slice::from_ref(&start));
            assert_eq!(loop_start_count(&hidden, 77), 0);
        }
        assert_eq!(game.inner.state_hash(), initial_hash);

        let authoritative_snapshot = game.inner.drain_events();
        assert_eq!(loop_start_count(&authoritative_snapshot, 77), 1);
        world
            .blocked
            .store(false, std::sync::atomic::Ordering::Relaxed);
        for recipient in recipients {
            let visible = game
                .inner
                .filter_events_for_recipient(recipient, &authoritative_snapshot);
            assert_eq!(loop_start_count(&visible, 77), 1);
            let duplicate = game
                .inner
                .filter_events_for_recipient(recipient, &authoritative_snapshot);
            assert_eq!(loop_start_count(&duplicate, 77), 0);
            assert_eq!(loop_stop_count(&duplicate, 77), 0);
        }
        assert_eq!(game.inner.state_hash(), initial_hash);

        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);
        let still_active = game.inner.drain_events();
        for recipient in recipients {
            let hidden_again = game
                .inner
                .filter_events_for_recipient(recipient, &still_active);
            assert_eq!(loop_start_count(&hidden_again, 77), 0);
            assert_eq!(loop_stop_count(&hidden_again, 77), 1);
        }

        let stop = NetGameEvent::Sound(qf_sim::sound::SoundEvent::LoopStop { key: 77 });
        for recipient in recipients {
            let stopped = game
                .inner
                .filter_events_for_recipient(recipient, std::slice::from_ref(&stop));
            assert_eq!(loop_stop_count(&stopped, 77), 1);
        }
        assert_eq!(game.inner.state_hash(), initial_hash);
    }

    #[test]
    fn late_join_receives_an_already_active_visible_world_loop() {
        let world = Arc::new(VisibilityWorld::default());
        let mut game = spatial_privacy_match(world.clone());
        let start = world_loop_start(Vec3::new(800.0, 0.0, 24.0));
        let viewer = SlotId::new(0).unwrap();
        let first = game
            .inner
            .filter_events_for_recipient(viewer, std::slice::from_ref(&start));
        assert_eq!(loop_start_count(&first, 77), 1);

        game.remove(viewer).unwrap();
        game.tick(&[]).unwrap();
        game.add_human(viewer, "late-viewer".into(), Team::Alpha)
            .unwrap();
        game.tick(&[]).unwrap();
        let joined = game.inner.filter_events_for_recipient(viewer, &[]);
        assert_eq!(loop_start_count(&joined, 77), 1);
    }

    #[test]
    fn active_world_loop_tracks_mover_door_open_and_close_for_human_and_bot() {
        let world = Arc::new(VisibilityWorld::default());
        let entities = [
            loop_test_entity(&[("classname", "worldspawn")]),
            loop_test_entity(&[
                ("classname", "func_door"),
                ("model", "*9"),
                ("targetname", "loop-door"),
                ("origin", "400 0 0"),
                ("angle", "90"),
                ("speed", "1000"),
                ("wait", "0.08"),
                ("lip", "-100"),
            ]),
        ];
        let mut game = loop_test_match(world.clone(), &entities);
        game.add_human(SlotId::new(0).unwrap(), "human-viewer".into(), Team::Alpha)
            .unwrap();
        game.add_bot(
            SlotId::new(2).unwrap(),
            "bot-viewer".into(),
            Box::new(RhaiBotHost::compile("fn init_bot(b) { } fn tick_bot(b) { }").unwrap()),
        )
        .unwrap();
        game.tick(&[]).unwrap();

        let start = world_loop_start(Vec3::new(800.0, 0.0, 24.0));
        let recipients = [SlotId::new(0).unwrap(), SlotId::new(2).unwrap()];
        for recipient in recipients {
            let hidden = game
                .inner
                .filter_events_for_recipient(recipient, std::slice::from_ref(&start));
            assert_eq!(loop_start_count(&hidden, 77), 0);
        }

        let mut time_ms = i64::try_from(game.inner.sim.map().tick())
            .expect("test tick fits i64")
            .saturating_mul(8);
        assert!(game.inner.sim.map_mut().activate(1, time_ms));
        let mut starts = [0; 2];
        let mut stops = [0; 2];
        for _ in 1..=80 {
            time_ms += 8;
            game.inner
                .sim
                .map_mut()
                .step_movers(world.as_ref(), world.as_ref(), time_ms, None);
            for (index, recipient) in recipients.into_iter().enumerate() {
                let projected = game.inner.filter_events_for_recipient(recipient, &[]);
                starts[index] += loop_start_count(&projected, 77);
                stops[index] += loop_stop_count(&projected, 77);
            }
            if starts == [1, 1] && stops == [1, 1] {
                break;
            }
        }
        assert_eq!(
            starts,
            [1, 1],
            "opening the mover authorizes both recipients"
        );
        assert_eq!(stops, [1, 1], "closing the mover revokes both recipients");
    }

    #[test]
    fn bot_receives_visibility_resync_without_a_new_loop_event() {
        let world = Arc::new(VisibilityWorld::default());
        let mut game = loop_test_match(world.clone(), &[]);
        let received = Arc::new(Mutex::new(Vec::new()));
        game.add_human(SlotId::new(0).unwrap(), "human".into(), Team::Alpha)
            .unwrap();
        game.add_bot(
            SlotId::new(2).unwrap(),
            "recorder".into(),
            Box::new(LoopEventRecorder(received.clone())),
        )
        .unwrap();
        game.tick(&[]).unwrap();
        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);
        game.inner
            .pending_bot_events
            .push(world_loop_start(Vec3::new(800.0, 0.0, 24.0)));
        game.tick(&[]).unwrap();
        assert!(received.lock().unwrap().is_empty());

        world
            .blocked
            .store(false, std::sync::atomic::Ordering::Relaxed);
        game.tick(&[]).unwrap();
        assert_eq!(loop_start_count(&received.lock().unwrap(), 77), 1);
        game.tick(&[]).unwrap();
        assert_eq!(loop_start_count(&received.lock().unwrap(), 77), 1);
    }

    #[test]
    fn bomb_round_reset_clears_active_and_recipient_loop_state() {
        let world = Arc::new(VisibilityWorld::default());
        let game = spatial_privacy_match(world);
        let mut previous = game.inner.history.back().unwrap().clone();
        let mut current = previous.clone();
        previous.hud = vec![(
            SlotId::new(0).unwrap(),
            qf_protocol::GametypeHudWire::Bomb(qf_protocol::BombHudWire {
                match_state: "playing".into(),
                round_state: "round".into(),
                round: 4,
                clock_ms: 0,
                score: [0, 0],
                attacker: false,
                carrying: false,
                bomb: "idle".into(),
                bomb_origin: None,
                site: String::new(),
                plant_site: String::new(),
                progress: 0.0,
                winner: -1,
                can_shoot: false,
                ready: false,
                carrier_pref: false,
                spectating: false,
            }),
        )];
        current.hud = vec![(
            SlotId::new(0).unwrap(),
            qf_protocol::GametypeHudWire::Bomb(qf_protocol::BombHudWire {
                match_state: "playing".into(),
                round_state: "pre".into(),
                round: 5,
                clock_ms: 0,
                score: [0, 0],
                attacker: false,
                carrying: false,
                bomb: "idle".into(),
                bomb_origin: None,
                site: String::new(),
                plant_site: String::new(),
                progress: 0.0,
                winner: -1,
                can_shoot: false,
                ready: false,
                carrier_pref: false,
                spectating: false,
            }),
        )];
        assert!(super::bomb_round_reset(&previous, &current));
        current.hud = vec![(
            SlotId::new(0).unwrap(),
            qf_protocol::GametypeHudWire::Freeplay { can_shoot: false },
        )];
        assert!(!super::bomb_round_reset(&previous, &current));

        let NetGameEvent::Sound(loop_event) = world_loop_start(Vec3::new(800.0, 0.0, 24.0)) else {
            unreachable!()
        };
        game.inner
            .active_world_loops
            .borrow_mut()
            .insert(77, loop_event.clone());
        game.inner
            .authorized_active_loops
            .borrow_mut()
            .insert(0, BTreeMap::from([(77, loop_event)]));
        let stops = game.inner.clear_active_world_loops();
        assert_eq!(loop_stop_count(&stops, 77), 1);
        assert!(game.inner.active_world_loops.borrow().is_empty());
        assert!(game.inner.authorized_active_loops.borrow().is_empty());
    }

    #[test]
    fn projectile_snapshots_require_strict_los_for_humans_and_bots() {
        let world = Arc::new(VisibilityWorld::default());
        let game = spatial_privacy_match(world.clone());
        let players = spatial_test_players(&game);
        let projectile = Projectile {
            id: 901,
            owner: 1,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(800.0, 0.0, 24.0),
            velocity: Vec3::new(100.0, 0.0, 0.0),
            age_ms: 0,
        };
        let projectiles = [projectile.clone()];
        let slots = [0, 1, 2, 3];
        let hud = HudValues::default();
        let bot_count = |movers: &[qf_sim::entities::MoverPose]| {
            let snapshot = game.inner.make_bot_snapshot(BotSnapshotProjection {
                slot: 2,
                owner: &players[&2],
                players: &players,
                hud: &hud,
                objectives: &[],
                projectiles: &projectiles,
                movers,
            });
            bot_projectile_count(&snapshot)
        };
        let recipient_has_projectile = |views: &[(SlotId, Vec<Projectile>)], slot: u8| {
            views.iter().any(|(recipient, visible)| {
                recipient.as_u8() == slot && visible.iter().any(|value| value.id == projectile.id)
            })
        };

        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);
        let hidden = game
            .inner
            .project_projectile_views(&slots, &players, &projectiles, &[]);
        assert!(
            !recipient_has_projectile(&hidden, 0),
            "wall hides it from a human teammate"
        );
        assert!(
            !recipient_has_projectile(&hidden, 2),
            "wall hides it from a bot teammate"
        );
        assert!(
            recipient_has_projectile(&hidden, 1),
            "the owner retains its projectile"
        );
        assert!(
            recipient_has_projectile(&hidden, 3),
            "spectators retain projectile views"
        );
        assert_eq!(
            bot_count(&[]),
            0,
            "bot snapshots use the same strict wall LOS"
        );

        world
            .blocked
            .store(false, std::sync::atomic::Ordering::Relaxed);
        let exposed = game
            .inner
            .project_projectile_views(&slots, &players, &projectiles, &[]);
        assert!(recipient_has_projectile(&exposed, 0));
        assert!(recipient_has_projectile(&exposed, 2));
        assert_eq!(bot_count(&[]), 1);

        let mover = [qf_sim::entities::MoverPose {
            entity: 1,
            model: 9,
            origin: Vec3::new(400.0, 0.0, 0.0),
            angles: Vec3::ZERO,
        }];
        let mover_hidden =
            game.inner
                .project_projectile_views(&slots, &players, &projectiles, &mover);
        assert!(
            !recipient_has_projectile(&mover_hidden, 0),
            "mover occludes human view"
        );
        assert!(
            !recipient_has_projectile(&mover_hidden, 2),
            "mover occludes bot view"
        );
        assert_eq!(bot_count(&mover), 0, "bot snapshots honor mover occlusion");
    }

    #[test]
    fn current_mover_pose_blocks_center_and_wire_trace() {
        let world = Arc::new(VisibilityWorld::default());
        let game_type = RhaiGametypeHost::compile(
            "fn spawn_filter() { #{mode_tag: \"mover-los\", team_based: false, spawn_pickups: false, max_players_in_team: 0} } fn init(g) { } fn tick(g) { }",
        )
        .unwrap();
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 8,
                max_clients: 1,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        let start = Vec3::new(0.0, 0.0, 64.0);
        let end = Vec3::new(800.0, 0.0, 64.0);
        let closed = [qf_sim::entities::MoverPose {
            entity: 1,
            model: 9,
            origin: Vec3::new(400.0, 0.0, 0.0),
            angles: Vec3::ZERO,
        }];
        let open = [qf_sim::entities::MoverPose {
            origin: Vec3::new(400.0, 0.0, 200.0),
            ..closed[0]
        }];
        assert!(!game.inner.trace_los(start, end, &closed));
        assert!(game.inner.trace_los(start, end, &open));
        game.tick(&[]).unwrap();
    }
    #[test]
    fn held_roster_pose_never_authorizes_hidden_actor_events() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "event-privacy", team_based: true, spawn_pickups: false, max_players_in_team: 0} }
            fn init(g) { }
            fn tick(g) { }
            fn on_player_joined(g, id) {
                if id == 0 { g.spawn_at(id, [0.0, 0.0, 24.0], 0.0); }
                else { g.spawn_at(id, [800.0, 0.0, 24.0], 0.0); }
                g.set_health(id, 100.0);
                g.set_armor(id, 0.0);
            }
            fn hud(g, id) { #{ can_shoot: false } }
        "#;
        let world = Arc::new(VisibilityWorld::default());
        let game_type = RhaiGametypeHost::compile(source).unwrap();
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 9,
                max_clients: 2,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world.clone(),
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        game.add_human(SlotId::new(0).unwrap(), "viewer".into(), Team::Alpha)
            .unwrap();
        game.add_human(SlotId::new(1).unwrap(), "actor".into(), Team::Beta)
            .unwrap();
        game.tick(&[]).unwrap();
        assert!(
            game.frame(None).unwrap().roster_views[0].1[1]
                .pose
                .is_some()
        );

        world
            .blocked
            .store(true, std::sync::atomic::Ordering::Relaxed);
        game.tick(&[]).unwrap();
        assert!(
            game.frame(None).unwrap().roster_views[0].1[1]
                .pose
                .is_some()
        );

        let actor = SlotId::new(1).unwrap();
        let viewer = SlotId::new(0).unwrap();
        let events = vec![
            qf_protocol::NetGameEvent::attributed_pmove(
                actor,
                qf_sim::movement::pmove::PredictedEvent {
                    event: qf_sim::movement::pmove::PmEvent::Jump,
                    parameter: 0,
                },
                Vec3::new(800.0, 0.0, 24.0),
            ),
            qf_protocol::NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::JumpPad {
                entity: 0,
                actor: Some(1),
                origin: Vec3::new(800.0, 0.0, 24.0),
                velocity: Vec3::new(0.0, 0.0, 400.0),
            }),
            qf_protocol::NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::Hurt {
                entity: 2,
                victim: Some(1),
                damage: 10,
                kill: false,
                no_protection: false,
            }),
            qf_protocol::NetGameEvent::Trigger(qf_sim::entities::TriggerEvent::Teleport {
                entity: 1,
                actor: Some(1),
                origin: Vec3::new(300.0, 0.0, 24.0),
                destination: qf_sim::entities::Destination {
                    origin: Vec3::new(800.0, 0.0, 24.0),
                    angles: Vec3::ZERO,
                },
                velocity: Vec3::ZERO,
            }),
        ];
        assert!(
            game.inner
                .filter_events_for_recipient(viewer, &events)
                .is_empty()
        );
        let self_events = game.inner.filter_events_for_recipient(actor, &events);
        assert_eq!(self_events.len(), events.len());
    }

    #[test]
    fn damage_feedback_uses_applied_outcome_and_is_recipient_targeted() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "feedback", team_based: false, spawn_pickups: false, max_players_in_team: 0} }
            fn init(g) { this.deny = false; }
            fn tick(g) { }
            fn on_player_joined(g, id) {
                g.spawn_at(id, [id * 100.0, 0.0, 24.0], 0.0);
                g.set_health(id, 100.0);
                g.set_armor(id, 0.0);
            }
            fn on_command(g, id, name, args) {
                if name == "deny" { this.deny = true; return true; }
                false
            }
            fn on_damage(g, victim, attacker, amount, cause) {
                if this.deny { return; }
                g.apply_damage(victim, amount / 2.0);
            }
            fn hud(g, id) { #{ can_shoot: false } }
        "#;
        let game_type = RhaiGametypeHost::compile(source).unwrap();
        let world = Arc::new(EmptyWorld);
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 10,
                max_clients: 3,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        for (slot, team) in [(0, Team::Alpha), (1, Team::Beta), (2, Team::Alpha)] {
            game.add_human(SlotId::new(slot).unwrap(), format!("p{slot}"), team)
                .unwrap();
        }
        game.tick(&[]).unwrap();
        game.inner.pending_sim_events.extend([
            SimEvent::Damage(qf_sim::combat::DamageRequest {
                victim: 1,
                attacker: Some(0),
                amount: 20.0,
                cause: qf_sim::combat::DamageCause::Weapon,
            }),
            SimEvent::Damage(qf_sim::combat::DamageRequest {
                victim: 0,
                attacker: Some(2),
                amount: 12.0,
                cause: qf_sim::combat::DamageCause::Blast,
            }),
            SimEvent::Damage(qf_sim::combat::DamageRequest {
                victim: 1,
                attacker: None,
                amount: 6.0,
                cause: qf_sim::combat::DamageCause::World,
            }),
        ]);
        game.tick(&[]).unwrap();
        let events = game.drain_events();
        let victim_one_damage: Vec<_> = events
            .iter()
            .filter_map(|event| match event {
                qf_protocol::NetGameEvent::VictimDamage {
                    victim,
                    applied_damage,
                } if victim.as_u8() == 1 => Some(*applied_damage),
                _ => None,
            })
            .collect();
        assert_eq!(victim_one_damage, vec![10.0, 3.0]);
        assert!(events.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::HitConfirm { attacker, victim, applied_damage }
                if attacker.as_u8() == 0 && victim.as_u8() == 1 && *applied_damage == 10.0
        )));
        assert!(events.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::HitConfirm { attacker, victim, applied_damage }
                if attacker.as_u8() == 2 && victim.as_u8() == 0 && *applied_damage == 6.0
        )));
        assert_eq!(
            events
                .iter()
                .filter(|event| matches!(event, qf_protocol::NetGameEvent::HitConfirm { .. }))
                .count(),
            2,
        );

        let for_zero = game
            .inner
            .filter_events_for_recipient(SlotId::new(0).unwrap(), &events);
        assert!(for_zero.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::HitConfirm { attacker, victim, applied_damage }
                if attacker.as_u8() == 0 && victim.as_u8() == 1 && *applied_damage == 10.0
        )));
        assert!(for_zero.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::VictimDamage { victim, applied_damage }
                if victim.as_u8() == 0 && *applied_damage == 6.0
        )));
        assert!(!for_zero.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::VictimDamage { victim, .. } if victim.as_u8() == 1
        )));
        let for_two = game
            .inner
            .filter_events_for_recipient(SlotId::new(2).unwrap(), &events);
        assert!(for_two.iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::HitConfirm { attacker, .. } if attacker.as_u8() == 2
        )));
        assert!(
            !for_two
                .iter()
                .any(|event| matches!(event, qf_protocol::NetGameEvent::VictimDamage { .. }))
        );

        game.command(super::super::MatchCommand {
            slot: SlotId::new(0).unwrap(),
            name: "deny".into(),
            args: String::new(),
        })
        .unwrap();
        game.inner
            .pending_sim_events
            .push(SimEvent::Damage(qf_sim::combat::DamageRequest {
                victim: 1,
                attacker: Some(0),
                amount: 99.0,
                cause: qf_sim::combat::DamageCause::Weapon,
            }));
        game.tick(&[]).unwrap();
        assert!(!game.drain_events().iter().any(|event| matches!(
            event,
            qf_protocol::NetGameEvent::VictimDamage { .. }
                | qf_protocol::NetGameEvent::HitConfirm { .. }
        )));
    }
    #[test]
    fn roster_hold_tick_age_handles_wrapping_and_the_32_tick_boundary() {
        assert!(super::visibility_hold_is_recent(0, u32::MAX));
        assert!(super::visibility_hold_is_recent(31, u32::MAX));
        assert!(!super::visibility_hold_is_recent(32, u32::MAX));
        assert!(super::visibility_hold_is_recent(132, 100));
        assert!(!super::visibility_hold_is_recent(133, 100));
    }

    #[test]
    fn published_human_metadata_skips_bot_objective_hook() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "test", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { }
            fn tick(g) { }
            fn public_objectives(g, id) {
                if id == 0 { throw "human objective query"; }
                []
            }
        "#;
        let game_type = RhaiGametypeHost::compile(source).unwrap();
        let world = Arc::new(EmptyWorld);
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 1,
                max_clients: 2,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        game.add_human(SlotId::new(0).unwrap(), "human".into(), Team::Alpha)
            .unwrap();
        game.add_bot(
            SlotId::new(1).unwrap(),
            "bot".into(),
            Box::new(RhaiBotHost::compile("fn init_bot(b) { } fn tick_bot(b) { }").unwrap()),
        )
        .unwrap();
        game.tick(&[]).unwrap();
    }

    #[test]
    fn draining_outgoing_events_does_not_change_state_hash() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "hash-test", team_based: false, spawn_pickups: false, max_players_in_team: 0} }
            fn init(g) { }
            fn tick(g) { g.emit("announcement", #{ text: "outbound" }); }
        "#;
        let game_type = RhaiGametypeHost::compile(source).unwrap();
        let world = Arc::new(EmptyWorld);
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 1,
                max_clients: 1,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            world.clone(),
            world,
            &[],
            &[],
            Box::new(game_type),
        )
        .unwrap();
        game.tick(&[]).unwrap();
        let before = game.state_hash();
        assert!(!game.drain_events().is_empty());
        assert_eq!(game.state_hash(), before);
    }
    #[test]
    fn missing_walking_commands_preserve_neutral_view_across_multiple_ticks() {
        let raw_entity = [-15.0, 30.0, -5.0];
        let authority_entity = [10.0, 120.0, 5.0];
        let mut walker = WalkPlayer::from_noclip(&qf_sim::movement::player::NoclipPlayer {
            position: Vec3::ZERO,
            view_angles: ViewAngles::ZERO,
        });
        walker.state.view_angles = Vec3::from_array(authority_entity);
        walker.view_angles = Angles::from_array(authority_entity).to_view();
        walker.state.delta_angles = std::array::from_fn(|index| {
            let authority_short = qf_math::angle_to_short(authority_entity[index]) as i16;
            let raw_short = qf_math::angle_to_short(raw_entity[index]) as i16;
            authority_short.wrapping_sub(raw_short)
        });

        let expected = Angles::from_array(raw_entity).to_view();
        let mut first_view_angles = None;
        for _ in 0..3 {
            let command = missing_walk_command(Some(&walker), false);
            assert_eq!(
                (command.forward, command.right, command.up),
                (0.0, 0.0, 0.0)
            );
            assert!(!command.special);
            assert!(!command.zoom);
            let actual_angles = command.view_angles.to_array();
            if let Some(first) = first_view_angles {
                assert_eq!(actual_angles, first);
            } else {
                first_view_angles = Some(actual_angles);
            }
            for (actual, wanted) in actual_angles.into_iter().zip(expected.to_array()) {
                assert!((actual - wanted).abs() < 0.01, "{actual} != {wanted}");
            }
        }
    }

    #[test]
    fn missing_noclip_commands_keep_walk_view_angles_across_multiple_ticks() {
        let view_angles = ViewAngles::new(12.0, 315.0, 7.0);
        let mut walker = WalkPlayer::from_noclip(&qf_sim::movement::player::NoclipPlayer {
            position: Vec3::ZERO,
            view_angles,
        });
        walker.state.delta_angles = [1234, -2345, 3456];

        for _ in 0..3 {
            let command = missing_walk_command(Some(&walker), true);
            assert_eq!(
                (command.forward, command.right, command.up),
                (0.0, 0.0, 0.0)
            );
            assert_eq!(command.view_angles, view_angles);
        }
    }

    #[test]
    fn movement_sanitizers_preserve_special_button_state() {
        let walk = WalkCommand {
            forward: 0.5,
            right: -0.25,
            up: 0.75,
            special: true,
            ..WalkCommand::default()
        };
        assert!(sanitize_walk(walk, ViewAngles::ZERO, false).special);

        let locked = sanitize_walk(walk, ViewAngles::ZERO, true);
        assert!(!locked.special);
        assert_eq!((locked.forward, locked.right, locked.up), (0.5, -0.25, 0.0));

        let mut decision = BotDecision::neutral();
        decision.walk.special = true;
        assert!(sanitize_decision(decision).walk.special);
    }
}
