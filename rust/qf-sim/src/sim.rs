//! The engine-owned simulation interface.
//!
//! [`Sim`] is the one object a server, a client or a test drives: push usercmds, run
//! fixed 8 ms ticks, drain [`SimEvent`]s and read a [`SimView`]. It wraps the private
//! entity world, so callers never see a Bevy type or entity id (players are addressed
//! by slot, map entities by lump index). It owns no wall clock: the caller decides how
//! many ticks to run, as [`ModeSimulation`](super::movement::walk::ModeSimulation) does with its
//! accumulator. It is GPU- and window-free.

use std::sync::Arc;

use qf_content::assets::AssetManager;
use qf_content::assets::AssetReference;
use qf_math::Vec3;
use qf_math::ViewAngles;

use super::entities::{
    BrushModels, EnemySpec, EnemyView, MapEntities, MoverPose, MoverWorld, ProjectileView,
    TriggerEvent,
};
use super::movement::player::{StepError, TICK_DURATION};
use super::movement::pmove::{PmoveWorld, PredictedEvent};
use super::movement::walk::{WalkCommand, WalkPlayer};
use crate::combat::firing::eval_radius_damage_player;
use crate::combat::{DamageCause, DamageRequest, PlayerInput, Projectile, WeaponEvent, WeaponId};

/// Everything the simulation reports, in the order it happened within a tick.
#[derive(Clone, Debug, PartialEq)]
pub enum SimEvent {
    /// A movement event predicted by `pmove` for the player of `slot`.
    Pmove {
        slot: u8,
        event: PredictedEvent,
    },
    /// A normalized request to apply player damage.
    Damage(DamageRequest),
    /// A player transitioned from alive to dead after applying damage.
    Killed {
        victim: usize,
        attacker: Option<usize>,
        cause: DamageCause,
    },
    /// A map entity fired.
    Trigger(TriggerEvent),
    /// A shot, projectile, impact or damage from the weapon system.
    Weapon(WeaponEvent),
    Pickup {
        event: crate::combat::pickups::PickupEvent,
        origin: Vec3,
    },
    Sound(crate::sound::SoundEvent),
}

impl From<WeaponEvent> for SimEvent {
    fn from(event: WeaponEvent) -> Self {
        Self::Weapon(event)
    }
}

impl From<TriggerEvent> for SimEvent {
    fn from(event: TriggerEvent) -> Self {
        Self::Trigger(event)
    }
}

impl From<(u8, PredictedEvent)> for SimEvent {
    fn from((slot, event): (u8, PredictedEvent)) -> Self {
        Self::Pmove { slot, event }
    }
}

/// Read-only pose of a player, for rendering and audio.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PlayerView {
    pub slot: u8,
    pub eye: Vec3,
    pub view_angles: ViewAngles,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub ground_entity: Option<i32>,
    /// Selected weapon and its ammo, for the HUD.
    pub weapon: Option<WeaponId>,
    pub ammo: u32,
    pub noclip: bool,
}

/// Read-only snapshot of what a renderer needs.
#[derive(Clone, Debug, PartialEq)]
pub struct SimView {
    pub tick: u64,
    pub players: Vec<PlayerView>,
    pub enemies: Vec<EnemyView>,
    pub movers: Vec<MoverPose>,
    pub projectiles: Vec<Projectile>,
    pub projectile_views: Vec<ProjectileView>,
}

/// One logged input or tick of a [`Sim`].
#[derive(Clone, Debug, PartialEq)]
pub enum LogOp {
    Add {
        slot: u8,
        origin: Vec3,
        view_angles: ViewAngles,
    },
    Remove(u8),
    Input(u8, WalkCommand),
    Weapon(u8, PlayerInput),
    Alive(u8, bool),
    Noclip(u8, bool),
    SetEnemy {
        id: u32,
        spec: EnemySpec,
    },
    ClearEnemy(u32),
    SetEnemyVisible {
        id: u32,
        visible: bool,
    },
    ApplyEnemyDamage {
        id: u32,
        amount: f32,
    },
    /// A tick ran; the state hash after it.
    Tick(u64),
}

/// Inputs and per-tick state hashes of a run, for replay and regression checks.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct SimLog {
    pub ops: Vec<LogOp>,
}

/// Where a replay stopped matching its log.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SimReplayError {
    /// The tick of this index (counting from zero) produced another state hash.
    Diverged {
        tick: usize,
    },
    Step(StepError),
}

impl SimLog {
    /// Number of logged ticks.
    pub fn ticks(&self) -> usize {
        self.ops
            .iter()
            .filter(|op| matches!(op, LogOp::Tick(_)))
            .count()
    }

    /// Applies the log to `sim` (a fresh simulation of the same map and seed) and
    /// checks the state hash after every tick.
    pub fn replay(
        &self,
        sim: &mut Sim,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
    ) -> Result<(), SimReplayError> {
        let mut tick = 0;
        for op in &self.ops {
            match op {
                LogOp::Add {
                    slot,
                    origin,
                    view_angles,
                } => sim.add_player(
                    *slot,
                    WalkPlayer::from_noclip(&crate::movement::player::NoclipPlayer {
                        position: *origin,
                        view_angles: *view_angles,
                    }),
                ),
                LogOp::Remove(slot) => {
                    sim.remove_player(*slot);
                }
                LogOp::Input(slot, command) => sim.push_input(*slot, *command),
                LogOp::Weapon(slot, input) => sim.push_weapon_input(*slot, *input),
                LogOp::Alive(slot, alive) => sim.set_alive(*slot, *alive),
                LogOp::Noclip(slot, noclip) => sim.set_noclip(*slot, *noclip),
                LogOp::SetEnemy { id, spec } => {
                    sim.set_enemy(*id, spec.clone());
                }
                LogOp::ClearEnemy(id) => {
                    sim.clear_enemy(*id);
                }
                LogOp::SetEnemyVisible { id, visible } => {
                    sim.set_enemy_visible(*id, *visible);
                }
                LogOp::ApplyEnemyDamage { id, amount } => {
                    sim.apply_enemy_damage(*id, *amount);
                }
                LogOp::Tick(expected) => {
                    sim.tick(collision, models).map_err(SimReplayError::Step)?;
                    if sim.state_hash() != *expected {
                        return Err(SimReplayError::Diverged { tick });
                    }
                    tick += 1;
                }
            }
        }
        Ok(())
    }
}

/// Fixed-tick simulation over a map and its players.
#[derive(Debug)]
pub struct Sim {
    map: MapEntities,
    events: Vec<SimEvent>,
    weapon_events: Vec<WeaponEvent>,
    trigger_events: Vec<crate::entities::TriggerEvent>,
    pickup_events: Vec<(crate::combat::pickups::PickupEvent, Vec3)>,
    sound_events: Vec<crate::sound::SoundEvent>,
    log: Option<SimLog>,
}

impl Sim {
    /// Starts a simulation of `map`; `seed` feeds the deterministic random streams.
    pub fn new(mut map: MapEntities, seed: u64) -> Self {
        map.set_seed(seed);
        Self {
            map,
            events: Vec::new(),
            weapon_events: Vec::new(),
            trigger_events: Vec::new(),
            pickup_events: Vec::new(),
            sound_events: Vec::new(),
            log: None,
        }
    }

    pub fn add_player(&mut self, slot: u8, player: WalkPlayer) {
        self.record(LogOp::Add {
            slot,
            origin: player.state.origin,
            view_angles: player.view_angles,
        });
        self.map.set_player(slot, player);
    }

    pub fn remove_player(&mut self, slot: u8) -> bool {
        self.record(LogOp::Remove(slot));
        self.map.remove_player(slot)
    }

    /// The usercmd the player of `slot` applies on every following tick until replaced.
    pub fn push_input(&mut self, slot: u8, command: WalkCommand) {
        self.record(LogOp::Input(slot, command));
        self.map.push_input(slot, command);
    }

    /// Runs one 8 ms tick; the level clock advances by exactly one tick.
    pub fn tick(
        &mut self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
    ) -> Result<(), StepError> {
        profiling::scope!("qf-sim::Sim::tick");
        let result = self.tick_inner(collision, models);
        if self.log.is_some() {
            let hash = self.state_hash();
            self.record(LogOp::Tick(hash));
        }
        result
    }

    fn tick_inner(
        &mut self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
    ) -> Result<(), StepError> {
        let time_ms = (self.map.tick() as i64 + 1) * TICK_DURATION.as_millis() as i64;
        let result = self.map.tick_players(collision, models, time_ms);
        self.events.extend(
            self.map
                .take_player_events()
                .into_iter()
                .map(SimEvent::from),
        );
        self.map.take_weapon_events_into(&mut self.weapon_events);
        for event in self.weapon_events.drain(..) {
            let request = match event {
                WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => self.map.player_damage_request(
                    victim,
                    Some(attacker),
                    amount,
                    DamageCause::Weapon,
                ),
                _ => None,
            };
            self.events.push(SimEvent::Weapon(event));
            self.events.extend(request.map(SimEvent::Damage));
        }
        self.map.drain_events_into(&mut self.trigger_events);
        for event in self.trigger_events.drain(..) {
            let requests = self.map.damage_requests(&event);
            self.events.push(SimEvent::Trigger(event));
            self.events
                .extend(requests.into_iter().map(SimEvent::Damage));
        }
        self.map.drain_pickup_events_into(&mut self.pickup_events);
        self.events.extend(
            self.pickup_events
                .drain(..)
                .map(|(event, origin)| SimEvent::Pickup { event, origin }),
        );
        self.map.drain_sound_events_into(&mut self.sound_events);
        self.events
            .extend(self.sound_events.drain(..).map(SimEvent::Sound));
        result
    }

    pub fn radius_damage(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        origin: Vec3,
        radius: f64,
        damage: f64,
        falloff: bool,
    ) -> Vec<(usize, f64)> {
        let world = MoverWorld::new(collision, models, self.map.mover_poses());
        self.map
            .player_slots()
            .into_iter()
            .filter_map(|slot| {
                let player = self.map.get_player(usize::from(slot))?;
                if !player.alive || !player.team.is_playing() {
                    return None;
                }
                let target = player.origin + Vec3::new(0.0, 0.0, 8.0);
                eval_radius_damage_player(origin, target, radius, damage, falloff, &world)
                    .map(|amount| (usize::from(slot), amount))
            })
            .collect()
    }

    pub fn find_plant_site(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        player_origin: Vec3,
    ) -> Option<usize> {
        self.map.find_plant_site(collision, models, player_origin)
    }

    pub fn players_near_bomb(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        team: i64,
        radius: f32,
    ) -> Vec<u8> {
        self.map.players_near_bomb(collision, models, team, radius)
    }

    pub fn apply_player_damage(&mut self, slot: usize, amount: f32) -> Option<bool> {
        self.map.apply_player_damage(slot, amount)
    }
    /// The weapon buttons the player of `slot` applies on every following tick (the
    /// attack button stays held until replaced; select and cycle apply once).
    pub fn push_weapon_input(&mut self, slot: u8, input: PlayerInput) {
        self.record(LogOp::Weapon(slot, input));
        self.map.push_weapon_input(slot, input);
    }

    pub fn inventory(&self, slot: u8) -> Option<&crate::combat::Inventory> {
        self.map.inventory(slot)
    }

    pub fn player_health_armor(&self, slot: u8) -> Option<(f32, f32)> {
        self.map.player_health_armor(slot)
    }

    pub fn inventory_mut(&mut self, slot: u8) -> Option<&mut crate::combat::Inventory> {
        self.map.inventory_mut(slot)
    }

    /// Dead players neither fire nor can be hit.
    pub fn set_alive(&mut self, slot: u8, alive: bool) {
        self.record(LogOp::Alive(slot, alive));
        self.map.set_alive(slot, alive);
    }

    /// Spawns or replaces a fixed-position enemy with a stable script-facing ID.
    pub fn set_enemy(&mut self, id: u32, spec: impl Into<EnemySpec>) -> bool {
        let spec = spec.into();
        self.record(LogOp::SetEnemy {
            id,
            spec: spec.clone(),
        });
        self.map.set_enemy(id, spec)
    }

    pub fn set_enemy_at(&mut self, id: u32, origin: Vec3, yaw_degrees: f32, health: f32) -> bool {
        self.set_enemy(id, EnemySpec::player(origin, yaw_degrees, health))
    }

    pub fn set_enemy_with_model(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw_degrees: f32,
        health: f32,
        model: qf_content::assets::EntityModelReference,
        skin: Option<String>,
    ) -> bool {
        self.set_enemy(
            id,
            EnemySpec::with_model(origin, yaw_degrees, health, model, skin),
        )
    }

    pub fn clear_enemy(&mut self, id: u32) -> bool {
        self.record(LogOp::ClearEnemy(id));
        self.map.clear_enemy(id)
    }

    pub fn set_enemy_visible(&mut self, id: u32, visible: bool) -> bool {
        self.record(LogOp::SetEnemyVisible { id, visible });
        self.map.set_enemy_visible(id, visible)
    }

    pub fn enemy_health(&self, id: u32) -> Option<f32> {
        self.map.enemy_health(id)
    }

    pub fn enemy_alive(&self, id: u32) -> bool {
        self.map.enemy_alive(id)
    }

    pub fn apply_enemy_damage(&mut self, id: u32, amount: f32) -> Option<f32> {
        self.record(LogOp::ApplyEnemyDamage { id, amount });
        self.map.apply_enemy_damage(id, amount)
    }

    pub fn enemies(&self) -> Vec<EnemyView> {
        self.map.enemies()
    }

    pub fn set_noclip(&mut self, slot: u8, noclip: bool) {
        self.record(LogOp::Noclip(slot, noclip));
        self.map.set_noclip(slot, noclip);
    }

    pub fn noclip(&self, slot: u8) -> bool {
        self.map.noclip(slot)
    }

    /// Starts logging every input and the state hash after every tick. The log is
    /// replayable on a fresh `Sim` of the same map and seed (see [`SimLog::replay`]).
    pub fn start_log(&mut self) {
        self.log = Some(SimLog::default());
    }

    /// Stops logging and returns what was recorded.
    pub fn take_log(&mut self) -> Option<SimLog> {
        self.log.take()
    }

    fn record(&mut self, op: LogOp) {
        if let Some(log) = &mut self.log {
            log.ops.push(op);
        }
    }

    /// Takes the events produced since the last call.
    pub fn drain_events(&mut self) -> Vec<SimEvent> {
        std::mem::take(&mut self.events)
    }

    pub fn view(&self) -> SimView {
        let players = self
            .map
            .player_slots()
            .into_iter()
            .filter_map(|slot| {
                let player = self.map.player(slot)?;
                let (eye, view_angles, origin, velocity, ground_entity) = (
                    player.eye_position(),
                    player.view_angles,
                    player.state.origin,
                    player.state.velocity,
                    player.ground_entity,
                );
                let noclip = self.map.noclip(slot);
                let inventory = self.map.inventory(slot);
                let weapon = inventory.and_then(|i| i.selected());
                let ammo = inventory
                    .and_then(|i| i.selected().map(|w| i.ammo(w)))
                    .unwrap_or(0);
                Some(PlayerView {
                    slot,
                    eye,
                    view_angles,
                    origin,
                    velocity,
                    ground_entity,
                    weapon,
                    ammo,
                    noclip,
                })
            })
            .collect();
        let projectile_views = self.map.projectile_views();
        SimView {
            tick: self.map.tick(),
            players,
            enemies: self.map.enemies(),
            movers: self.map.mover_poses().to_vec(),
            projectiles: projectile_views
                .iter()
                .map(|view| view.projectile.clone())
                .collect(),
            projectile_views,
        }
    }

    /// Hash of all simulated state; equal hashes mean equal simulations.
    pub fn state_hash(&self) -> u64 {
        profiling::scope!("qf-sim::Sim::state_hash");
        self.map.state_hash()
    }

    /// The wrapped entity world, while callers still use its direct API.
    pub fn map(&self) -> &MapEntities {
        &self.map
    }

    pub fn map_mut(&mut self) -> &mut MapEntities {
        &mut self.map
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.map.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.map.asset_manager()
    }

    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.map.static_asset_references()
    }

    pub fn entity_asset_requirements(&self) -> Vec<super::entities::EntityAssetRequirements> {
        self.map.entity_asset_requirements()
    }

    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.map.entity_visibility()
    }

    pub fn set_dynamic_model(
        &mut self,
        id: u32,
        spec: Option<(Vec3, f32, Vec<qf_content::assets::EntityModelReference>)>,
    ) {
        self.map.set_dynamic_model(id, spec);
    }

    pub fn dynamic_models(&self) -> Vec<super::entities::DynamicModelView> {
        self.map.dynamic_models()
    }

    pub fn speaker_sounds(&self) -> Vec<String> {
        self.map.speaker_sounds()
    }

    pub fn initial_speaker_events(&self) -> Vec<crate::sound::SoundEvent> {
        self.map.initial_speaker_events()
    }

    pub fn speaker_warnings(&self) -> &[crate::sound::SpeakerWarning] {
        self.map.speaker_warnings()
    }

    pub fn mover_sound_specs(&self) -> Vec<crate::sound::MoverSound> {
        self.map.mover_sound_specs()
    }
}
