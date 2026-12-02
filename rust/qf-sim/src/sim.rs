//! The engine-owned simulation interface.
//!
//! [`crate::sim::Sim`] is the one object a server, a client or a test drives: push usercmds, run
//! fixed 8 ms ticks, drain [`crate::sim::SimEvent`]s and read a [`crate::sim::SimView`]. It wraps the private
//! entity world, so callers never see a Bevy type or entity id (players are addressed
//! by slot, map entities by lump index). It owns no wall clock: the caller decides how
//! many ticks to run, as [`ModeSimulation`](crate::movement::walk::ModeSimulation) does with its
//! accumulator. It is GPU- and window-free.
//!
//! Each [`crate::sim::Sim::tick`] is a fixed 8 ms step. The level clock is set to `(tick + 1) * 8`
//! milliseconds when the tick is run, and elapsed wall time is never interpolated. Coordinates
//! and velocities use the movement API's engine units: `qf_math::Vec3` world units and
//! engine units per second. Viewer angles use `qf_math::ViewAngles` degrees at the public
//! [`crate::sim::PlayerView`] surface.
//!
//! [`crate::sim::Sim::new`] seeds deterministic random streams and the entity world. [`crate::sim::Sim::start_log`],
//! [`crate::sim::SimLog::replay`], and [`crate::sim::Sim::state_hash`] provide separate replay and regression tools:
//! a replay applies the recorded operations to a fresh simulation and compares state hashes
//! after ticks. A hash mismatch is [`crate::sim::SimReplayError::Diverged`], not a statement that floating
//! point values differ at one exact bit.

use std::sync::Arc;

use qf_content::assets::AssetManager;
use qf_content::assets::AssetReference;
use qf_math::Vec3;
use qf_math::ViewAngles;

use super::entities::{
    BrushModels, FiredSimTimer, MapEntities, MapSpawnFilter, MoverPose, MoverWorld, ProjectileView,
    ReplicationDelta, SimTimerSpec, TimerId, TriggerEvent,
};
use super::movement::player::{StepError, TICK_DURATION};
use super::movement::pmove::{PmoveWorld, PredictedEvent};
use super::movement::walk::{WalkCommand, WalkPlayer};
use crate::combat::firing::eval_radius_damage_player;
use crate::combat::{DamageCause, DamageRequest, PlayerInput, Projectile, WeaponEvent, WeaponId};

/// Everything the simulation reports, in the order it happened within a tick.
#[derive(Clone, Debug, PartialEq)]
pub enum SimEvent {
    /// A movement event predicted by `pmove` for one player.
    Pmove {
        /// Player slot that produced the event.
        slot: u8,
        /// Predicted movement event and its legacy parameter.
        event: PredictedEvent,
    },
    /// A normalized request to apply player damage.
    Damage(DamageRequest),
    /// A player transitioned from alive to dead after applying damage.
    Killed {
        /// Entity-slot index of the victim.
        victim: usize,
        /// Entity-slot index of the attacker, or `None` for an environmental source.
        attacker: Option<usize>,
        /// Cause category for the damage transition.
        cause: DamageCause,
    },
    /// A map entity fired.
    Trigger(TriggerEvent),
    /// A shot, projectile, impact or damage from the weapon system.
    Weapon(WeaponEvent),
    /// A pickup was collected at the supplied world position.
    Pickup {
        /// Type and identity details of the pickup event.
        event: crate::combat::pickups::PickupEvent,
        /// Engine-space origin of the pickup at collection.
        origin: Vec3,
    },
    /// A generated spatial or UI sound event.
    Sound(crate::sound::SoundEvent),
}

impl From<WeaponEvent> for SimEvent {
    /// Wraps a weapon event as [`crate::sim::SimEvent::Weapon`] without changing the event payload.
    fn from(event: WeaponEvent) -> Self {
        Self::Weapon(event)
    }
}

impl From<TriggerEvent> for SimEvent {
    /// Wraps a map-trigger event as [`crate::sim::SimEvent::Trigger`] without changing the payload.
    fn from(event: TriggerEvent) -> Self {
        Self::Trigger(event)
    }
}

impl From<(u8, PredictedEvent)> for SimEvent {
    /// Associates a predicted movement event with its player slot.
    fn from((slot, event): (u8, PredictedEvent)) -> Self {
        Self::Pmove { slot, event }
    }
}

/// Read-only pose of a player, for rendering and audio.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PlayerView {
    /// Player slot represented by this snapshot.
    pub slot: u8,
    /// Eye position: player movement origin plus `PmoveState.view_height`.
    pub eye: Vec3,
    /// Viewer pitch, yaw, and roll in degrees.
    pub view_angles: ViewAngles,
    /// Movement origin in engine world units.
    pub origin: Vec3,
    /// Movement velocity in engine units per second.
    pub velocity: Vec3,
    /// Ground entity: `0` is the world, positive values identify entities or
    /// brush movers, and `None` means no ground entity is recorded.
    pub ground_entity: Option<i32>,
    /// Selected weapon and its ammo, for the HUD.
    pub weapon: Option<WeaponId>,
    /// Ammunition count for the selected weapon.
    pub ammo: u32,
    /// Whether the player currently has noclip movement enabled.
    pub noclip: bool,
}

/// Read-only snapshot of what a renderer needs.
#[derive(Clone, Debug, PartialEq)]
pub struct SimView {
    /// Entity-world fixed-tick index.
    ///
    /// It is derived by dividing level time in milliseconds by the 8 ms tick duration rather
    /// than by render-frame interpolation.
    pub tick: u64,
    /// Player poses in ascending slot order.
    pub players: Vec<PlayerView>,
    /// Current poses of all brush movers.
    pub movers: Vec<MoverPose>,
    /// Projectiles in flight, in ascending projectile-ID order.
    pub projectiles: Vec<Projectile>,
    /// Projectile snapshots including asset metadata, in ascending projectile-ID order.
    pub projectile_views: Vec<ProjectileView>,
}

/// One logged input or tick of a [`crate::sim::Sim`].
#[derive(Clone, Debug, PartialEq)]
pub enum LogOp {
    /// Added a player at the supplied origin and view angles.
    Add {
        /// Player slot added to the simulation.
        slot: u8,
        /// Initial movement origin.
        origin: Vec3,
        /// Initial view pitch, yaw, and roll.
        view_angles: ViewAngles,
    },
    /// Removed a player by slot.
    Remove(u8),
    /// Replaced the held movement command for a player.
    Input(u8, WalkCommand),
    /// Replaced the held weapon input for a player.
    Weapon(u8, PlayerInput),
    /// Changed whether a player is alive.
    Alive(u8, bool),
    /// Changed whether a player uses noclip movement.
    Noclip(u8, bool),
    /// A fixed tick ran; the payload is the state hash after that tick.
    Tick(u64),
}

/// Inputs and per-tick state hashes of a run, for replay and regression checks.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct SimLog {
    /// Ordered setup operations, input replacements, and tick/hash observations.
    pub ops: Vec<LogOp>,
}

/// Where a replay stopped matching its log.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SimReplayError {
    /// The tick of this index, counting from zero, produced another state hash.
    Diverged {
        /// Zero-based replay tick where the observed hash differed.
        tick: usize,
    },
    /// Movement failed during replay while advancing a tick.
    Step(StepError),
}

impl SimLog {
    /// Returns the number of [`crate::sim::LogOp::Tick`] observations in this log.
    ///
    /// Setup or input operations do not contribute to the result.
    pub fn ticks(&self) -> usize {
        self.ops
            .iter()
            .filter(|op| matches!(op, LogOp::Tick(_)))
            .count()
    }

    /// Applies this log to `sim`, stopping at the first replay failure.
    ///
    /// `sim` should be a fresh simulation of the same map and seed as the one that produced
    /// this log. The supplied collision world and brush-model provider must also describe the
    /// same geometry. Setup operations are replayed as written, and after each
    /// [`crate::sim::LogOp::Tick`] this function runs one fixed tick and compares the resulting
    /// [`crate::sim::Sim::state_hash`] with the recorded hash.
    ///
    /// `LogOp::Add` records only origin and view angles. Replay reconstructs it through
    /// `WalkPlayer::from_noclip`, which gives the player a fresh standing `PmoveState` with
    /// zero velocity and does not restore inventory, team, health, armor, or other ECS state
    /// that existed outside the original `Sim::add_player` call. Direct mutations made through
    /// [`crate::sim::Sim::map_mut`] are likewise not represented unless they also appear in
    /// supported `LogOp` operations.
    ///
    /// # Errors
    ///
    /// Returns [`crate::sim::SimReplayError::Step`] if tick movement reports
    /// [`crate::movement::player::StepError`]. Returns [`crate::sim::SimReplayError::Diverged`]
    /// with the zero-based tick index if a state hash differs.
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
    log: Option<SimLog>,
}

impl Sim {
    /// Creates a fixed-tick simulation over `map`.
    ///
    /// `seed` is written into the entity world's deterministic random resources. It also
    /// retains no script RNG in the ECS; legacy script state is non-ECS scratch
    /// and the simulation tick without sharing consumption state.
    pub fn new(mut map: MapEntities, seed: u64) -> Self {
        map.set_seed(seed);
        Self {
            map,
            events: Vec::new(),
            log: None,
        }
    }

    /// Constructs a simulation from entities and a transient, mode-blind spawn filter.
    pub fn new_with_filter(
        entities: &[qf_content::bsp::entities::Entity],
        models: &dyn BrushModels,
        filter: &MapSpawnFilter,
        seed: u64,
    ) -> Self {
        Self::new(
            MapEntities::spawn_with_filter(entities, models, filter),
            seed,
        )
    }

    /// Parses BSP entities and constructs a simulation using a transient spawn filter.
    pub fn from_bsp_with_filter(
        bsp: &qf_content::bsp::Bsp,
        models: &dyn BrushModels,
        filter: &MapSpawnFilter,
        seed: u64,
    ) -> Result<Self, qf_content::bsp::entities::EntityParseError> {
        let entities = qf_content::bsp::entities::parse_entities(&bsp.entities)?;
        Ok(Self::new_with_filter(&entities, models, filter, seed))
    }
    /// Adds or replaces the player at `slot` and records the operation if logging.
    ///
    /// `player` supplies the initial movement state and view angles. The slot is the public
    /// identifier used by this API; it is not a Bevy entity ID.
    ///
    /// Slots are represented by the entity world in indices `0..64`. Passing a slot outside
    /// that range panics because `MapEntities::set_player` owns a fixed-size 64-slot roster.
    pub fn add_player(&mut self, slot: u8, player: WalkPlayer) {
        self.record(LogOp::Add {
            slot,
            origin: player.state.origin,
            view_angles: player.view_angles,
        });
        self.map.set_player(slot, player);
    }

    /// Removes the player at `slot` and records the operation if logging.
    ///
    /// Returns `true` only when a player existed and was removed.
    pub fn remove_player(&mut self, slot: u8) -> bool {
        self.record(LogOp::Remove(slot));
        self.map.remove_player(slot)
    }

    /// Replaces the movement command held by the player at `slot`.
    ///
    /// The command is applied on subsequent fixed ticks until another call replaces it.
    /// Unknown or removed slots are ignored by the entity world. The operation is appended to
    /// an active [`crate::sim::SimLog`].
    pub fn push_input(&mut self, slot: u8, command: WalkCommand) {
        self.record(LogOp::Input(slot, command));
        self.map.push_input(slot, command);
    }

    /// Runs one fixed 8 ms tick.
    ///
    /// The level clock advances exactly once and is set to `(old tick + 1) * 8` milliseconds.
    /// `collision` supplies movement traces and `models` supplies brush-mover geometry. Events
    /// produced by entity and player systems are drained into the event queue; retrieve them
    /// with [`crate::sim::Sim::drain_events`]. If logging is active, a
    /// [`crate::sim::LogOp::Tick`] containing the post-attempt state hash is appended even
    /// when movement itself returns [`crate::movement::player::StepError`].
    ///
    /// # Errors
    ///
    /// Returns [`crate::movement::player::StepError`] if tick movement receives invalid or impossible elapsed/input
    /// state. Rendering frames and wall-clock elapsed time do not affect this method.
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
        self.map.drain_tick_events(&mut self.events);
        result
    }

    /// Applies radial damage evaluation without mutating the simulation.
    ///
    /// Players eligible for the query must be alive and on a playing team. `origin` is the
    /// explosion or effect origin, `radius` and `damage` use engine damage/query units,
    /// and `falloff` enables distance-based damage reduction in
    /// [`crate::combat::firing::eval_radius_damage_player`].
    /// The target point is the player's origin plus 8 engine units on Z.
    /// The returned pairs contain player slot indices and their damage amounts.
    /// Negative or non-finite `radius`/`damage`, distances at or beyond `radius`, and blocked
    /// origin-to-player traces omit that player.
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

    /// Finds the first bomb-plant site overlapped or visible from `player_origin`.
    ///
    /// The result is the bomb-site lump index understood by the objective system. Returns
    /// `None` when no sites exist or none satisfy the trigger and line-of-sight rules.
    #[doc(hidden)]
    #[doc(hidden)]
    pub fn find_plant_site(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        player_origin: Vec3,
    ) -> Option<usize> {
        self.map.find_plant_site(collision, models, player_origin)
    }

    /// Returns player slots near the bomb in one team and collision-radius selection.
    ///
    /// `team` is the exact engine team index (`0` Alpha, `1` Beta, `2` Spectator), and
    /// `radius` is in engine world units. Only alive registered players whose team index
    /// matches `team` and are within `radius` of the bomb center are included. The result
    /// is ordered by ascending slot. An empty vector is returned if the bomb or slot resources
    /// do not exist.
    #[doc(hidden)]
    #[doc(hidden)]
    pub fn players_near_bomb(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        team: i64,
        radius: f32,
    ) -> Vec<u8> {
        self.map.players_near_bomb(collision, models, team, radius)
    }

    /// Applies `amount` of combat damage to the player at `slot`.
    ///
    /// Returns `None` if the slot has no player. The returned `Some(true)` means this call
    /// transitioned the player from alive to dead; `Some(false)` means no death occurred,
    /// including damage to an already-dead player.
    pub fn apply_player_damage(&mut self, slot: usize, amount: f32) -> Option<bool> {
        self.map.apply_player_damage(slot, amount)
    }
    /// The weapon buttons the player of `slot` applies on every following tick (the
    /// attack button stays held until replaced; select and cycle apply once).
    ///
    /// `input` is an engine weapon request, not a movement command. Held attack state and
    /// one-shot select/cycle requests are kept by the entity combat systems according to
    /// [`crate::combat::PlayerInput`] semantics. The operation is appended to an active log.
    pub fn push_weapon_input(&mut self, slot: u8, input: PlayerInput) {
        self.record(LogOp::Weapon(slot, input));
        self.map.push_weapon_input(slot, input);
    }

    /// Returns the immutable combat inventory for `slot`, or `None` if absent.
    ///
    /// The inventory contains owned weapons, ammo, powerups, selection state, and timed
    /// switch/reload state maintained by the entity world.
    pub fn inventory(&self, slot: u8) -> Option<&crate::combat::Inventory> {
        self.map.inventory(slot)
    }

    /// Returns `(health, armor)` for `slot`, or `None` if the player or component is absent.
    ///
    /// Both values are combat `f32` game units.
    pub fn player_health_armor(&self, slot: u8) -> Option<(f32, f32)> {
        self.map.player_health_armor(slot)
    }

    /// Returns the mutable combat inventory for `slot`, or `None` if absent.
    ///
    /// Mutations bypass the normal held weapon-input path, so callers should use this only
    /// for game-owned setup or explicit state replacement.
    pub fn inventory_mut(&mut self, slot: u8) -> Option<&mut crate::combat::Inventory> {
        self.map.inventory_mut(slot)
    }

    /// Sets whether the player at `slot` is alive.
    ///
    /// The operation is recorded when logging is active. Dead players neither fire nor can
    /// be hit; if `alive` is false, movement and damageability are updated by the entity
    /// world. Unknown slots are ignored.
    pub fn set_alive(&mut self, slot: u8, alive: bool) {
        self.record(LogOp::Alive(slot, alive));
        self.map.set_alive(slot, alive);
    }

    /// Sets noclip movement for the player at `slot`.
    ///
    /// Noclip also removes the player from normal damageability through the entity system.
    /// Unknown slots are ignored.
    pub fn set_noclip(&mut self, slot: u8, noclip: bool) {
        self.record(LogOp::Noclip(slot, noclip));
        self.map.set_noclip(slot, noclip);
    }

    /// Reports whether the player at `slot` has noclip movement enabled.
    ///
    /// Unknown or removed slots return `false`.
    pub fn noclip(&self, slot: u8) -> bool {
        self.map.noclip(slot)
    }

    /// Starts logging every input and the state hash after every tick. The log is
    /// replayable on a fresh `Sim` of the same map and seed
    /// (see [`crate::sim::SimLog::replay`]).
    /// Replacing an active log discards the previously accumulated operations.
    pub fn start_log(&mut self) {
        self.log = Some(SimLog::default());
    }

    /// Stops logging and returns the accumulated replay log.
    ///
    /// Returns `None` if logging was not active or was already stopped. Stopping a log does
    /// not rewind or change the simulation state.
    pub fn take_log(&mut self) -> Option<SimLog> {
        self.log.take()
    }

    fn record(&mut self, op: LogOp) {
        if let Some(log) = &mut self.log {
            log.ops.push(op);
        }
    }

    /// Removes and returns all [`crate::sim::SimEvent`] values produced since the previous call.
    ///
    /// Events are reported in tick/event order. Calling this again without a subsequent tick
    /// or event-producing operation returns an empty vector.
    pub fn drain_events(&mut self) -> Vec<SimEvent> {
        std::mem::take(&mut self.events)
    }

    /// Builds a renderer-facing snapshot of the current simulation.
    ///
    /// The snapshot includes the fixed tick index, player poses, mover poses, projectiles,
    /// and projectile asset views. It does not expose Bevy entities or private ECS types.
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
            movers: self.map.mover_poses().to_vec(),
            projectiles: projectile_views
                .iter()
                .map(|view| view.projectile.clone())
                .collect(),
            projectile_views,
        }
    }

    /// Returns a 64-bit hash of the full simulated entity state.
    ///
    /// The hash includes deterministic seed state and is intended to compare identical or
    /// divergent runs independent of entity spawn/query layout. Equal hashes indicate an
    /// expected match in the same build; because 64-bit hashes can collide, this digest is
    /// a regression aid, not a cryptographic identity or proof of full equality.
    pub fn state_hash(&self) -> u64 {
        profiling::scope!("qf-sim::Sim::state_hash");
        self.map.state_hash()
    }

    /// Returns an immutable view of the wrapped [`crate::entities::MapEntities`] world.
    ///
    /// This escape hatch exposes the engine entity API for clients that need direct map-state
    /// operations beyond the `Sim` convenience methods.
    pub fn map(&self) -> &MapEntities {
        &self.map
    }

    /// Returns a mutable view of the wrapped [`crate::entities::MapEntities`] world.
    ///
    /// Direct mutations are not automatically translated into [`crate::sim::LogOp`] operations. A
    /// caller building a replay log should use the `Sim` methods that record actions rather
    /// than mutating the map through this reference.
    pub fn map_mut(&mut self) -> &mut MapEntities {
        &mut self.map
    }

    /// Installs the asset manager used to resolve entity, texture, model, and sound metadata.
    ///
    /// Static stock asset references are retained independently of this manager.
    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.map.set_asset_manager(assets);
    }

    /// Returns the installed asset manager, or `None` if none was set.
    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.map.asset_manager()
    }

    /// Returns the static stock asset references known by the entity world.
    ///
    /// The result is `None` only if no asset registry is present.
    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.map.static_asset_references()
    }

    /// Lists asset requirements needed by the map entities.
    ///
    /// Each entry identifies a map lump and the origin, angles, and model references associated
    /// with that entity. Models and assets that do not belong to an entity are excluded.
    pub fn entity_asset_requirements(&self) -> Vec<super::entities::EntityAssetRequirements> {
        self.map.entity_asset_requirements()
    }

    /// Returns `(lump index, visible)` pairs for entities that have asset metadata.
    ///
    /// Visibility is the effective entity-visible flag, with an unspecified component treated
    /// as visible.
    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.map.entity_visibility()
    }

    /// Adds or replaces a dynamic model entity identified by `id`.
    ///
    /// `spec` contains the engine-space origin, yaw in degrees, and one or more entity model
    /// references. Passing `None`, or a spec with an empty model list, removes an existing
    /// dynamic model with `id`.
    pub fn set_dynamic_model(
        &mut self,
        id: u32,
        spec: Option<(Vec3, f32, Vec<qf_content::assets::EntityModelReference>)>,
    ) {
        self.map.set_dynamic_model(id, spec);
    }

    /// Schedules a generic simulation timer.
    pub fn schedule_sim_timer(&mut self, spec: SimTimerSpec) -> TimerId {
        self.map.schedule_sim_timer(spec)
    }
    pub fn cancel_sim_timer(&mut self, id: TimerId) -> bool {
        self.map.cancel_sim_timer(id)
    }
    pub fn clear_sim_timers(&mut self) {
        self.map.clear_sim_timers();
    }
    pub fn drain_due_timers(&mut self) -> Vec<FiredSimTimer> {
        self.map.drain_due_timers()
    }
    /// Returns the complete committed replication state at the latest published tick boundary.
    ///
    /// Pending live mutations remain hidden until the level tick advances and the projection
    /// commits atomically. `server_tick` is that boundary. `lump_visibility=false` removes mover
    /// appearance; a later `true` restores it. After `u32::MAX`, deltas are permanently unavailable
    /// and this baseline alone uses a live snapshot with a wrapped wire tick to establish a new epoch.
    pub fn collect_replication_baseline(&self) -> ReplicationDelta {
        self.map.collect_replication_baseline()
    }
    /// Returns changes from the coherent committed projection, or `None` for an invalid ACK.
    ///
    /// The accepted ACK window is inclusive: `ack_tick <= published_tick` and at most 256 ticks
    /// behind it. Future, stale, and permanently exhausted epochs return `None`; an equal ACK
    /// returns an empty delta. Pending live mutations and same-tick schedule reruns cannot alter
    /// this result. Current upserts suppress stale tombstones for keys that were removed and
    /// re-added, and `lump_visibility=false` removes a mover appearance until a later `true`.
    pub fn collect_replication_delta(&self, ack_tick: u32) -> Option<ReplicationDelta> {
        self.map.collect_replication_delta(ack_tick)
    }
    pub fn bump_player_teleport_seq(&mut self, slot: u8) {
        self.map.bump_player_teleport_seq(slot);
    }
    pub fn player_teleport_seq(&self, slot: u8) -> Option<u8> {
        self.map.player_teleport_seq(slot)
    }
    pub fn player_last_fired_weapon(&self, slot: u8) -> Option<WeaponId> {
        self.map.player_last_fired_weapon(slot)
    }
    pub fn players_in_los_radius(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        origin: Vec3,
        radius: f32,
        team: Option<crate::combat::player::Team>,
    ) -> Vec<u8> {
        self.map
            .players_in_los_radius(collision, models, origin, radius, team)
    }
    /// Sets one dynamic model with explicit model and optional skin paths.
    pub fn set_dynamic_model_with_skin(
        &mut self,
        id: u32,
        model: &str,
        skin: Option<&str>,
        origin: Vec3,
        yaw_degrees: f32,
    ) {
        self.map
            .set_dynamic_model_with_skin(id, model, skin, origin, yaw_degrees);
    }
    pub fn clear_dynamic_model(&mut self, id: u32) {
        self.map.clear_dynamic_model(id);
    }
    /// Returns the currently visible dynamic model views.
    ///
    /// Views contain stable script-facing IDs, origins, yaw angles, and resolved model assets.
    pub fn dynamic_models(&self) -> Vec<super::entities::DynamicModelView> {
        self.map.dynamic_models()
    }

    /// Returns the configured noise resource names for all map speakers.
    ///
    /// Names are returned in map/lump registry order and are not guaranteed to be unique.
    pub fn speaker_sounds(&self) -> Vec<String> {
        self.map.speaker_sounds()
    }

    /// Builds sound events for looping speakers that start with the current simulation.
    ///
    /// Speakers whose `looping_on` state is disabled are omitted.
    pub fn initial_speaker_events(&self) -> Vec<crate::sound::SoundEvent> {
        self.map.initial_speaker_events()
    }

    /// Returns speaker parse/resolution warnings collected for the map.
    pub fn speaker_warnings(&self) -> &[crate::sound::SpeakerWarning] {
        self.map.speaker_warnings()
    }

    /// Returns moving-mapper sound specifications known to the entity world.
    pub fn mover_sound_specs(&self) -> Vec<crate::sound::MoverSound> {
        self.map.mover_sound_specs()
    }
}
