use std::collections::BTreeMap;
use std::fmt;

use bevy_ecs::prelude::World;
use qf_content::bsp::entities::Entity;
use qf_math::Vec3;

use super::components::{self, Classname, Level, LumpIndex, Occupants, Registry, TouchKind};
use super::hash;
use super::logic;
use super::schedule;
use super::{
    BrushModels, Gametype, MapSpawnFilter, MoverPose, Occupant, PushedPlayer, SpawnWarning,
    TriggerEvent, Victim, movers, players, spawn,
};
use crate::combat::{DamageCause, DamageRequest};
use crate::movement::pmove::PmoveWorld;

mod assets_audio;
mod objectives_api;
mod players_api;
mod replication_api;
mod timers_api;

/// Device-free, mode-blind simulation world for map entities, movers, players and generic timers.
///
/// Construction parses and instantiates supported lump entities into a private
/// `bevy_ecs` world. The public API exposes only simulation values and events;
/// it does not expose ECS entities or require a rendering or windowing system.
/// Use [`Self::spawn`] for the default policy or [`Self::spawn_with_filter`] to apply a transient [`MapSpawnFilter`].
pub struct MapEntities {
    pub(super) world: World,
    #[doc(hidden)]
    pub(super) bomb_objective: Option<super::BombObjectiveState>,
    #[doc(hidden)]
    pub(super) bomb_sites: BTreeMap<u8, super::BombSiteSpec>,
    #[doc(hidden)]
    pub(super) script_rng: crate::rng::Rng,
    #[doc(hidden)]
    pub(super) hud_state: BTreeMap<usize, BTreeMap<String, crate::value::Value>>,
    #[doc(hidden)]
    pub(super) legacy_timer_id: u32,
    pub(super) warnings: Vec<SpawnWarning>,
    pub(super) unsupported: BTreeMap<String, usize>,
    pub(super) speaker_warnings: Vec<crate::sound::SpeakerWarning>,
}

impl fmt::Debug for MapEntities {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("MapEntities")
            .field("triggers", &self.trigger_count())
            .field("warnings", &self.warnings)
            .field("unsupported", &self.unsupported)
            .finish()
    }
}

impl MapEntities {
    /// Spawns supported map entities using the default free-for-all spawn policy.
    ///
    /// `models` supplies inline-BSP model bounds, touch volumes and traces. Lump
    /// positions become stable IDs in the returned simulation. Unsupported
    /// classnames are counted in [`Self::unsupported_classnames`].
    pub fn spawn<M: BrushModels + ?Sized>(entities: &[Entity], models: &M) -> Self {
        let filter = MapSpawnFilter::free_for_all();
        Self::from_spawned(spawn::spawn_all(entities, models, &filter))
    }

    /// Constructs the mode-blind ECS from a transient map-spawn policy.
    pub fn spawn_with_filter(
        entities: &[Entity],
        models: &dyn BrushModels,
        filter: &MapSpawnFilter,
    ) -> Self {
        Self::from_spawned(spawn::spawn_all(entities, models, filter))
    }

    /// Temporary game compatibility bridge; it retains no mode state in ECS.
    #[doc(hidden)]
    pub fn spawn_for_gametype<M: BrushModels + ?Sized>(
        entities: &[Entity],
        models: &M,
        gametype: &Gametype,
    ) -> Self {
        let filter = MapSpawnFilter::from(gametype);
        Self::from_spawned(spawn::spawn_all(entities, models, &filter))
    }

    fn from_spawned(spawned: spawn::Spawned) -> Self {
        Self {
            world: spawned.world,
            warnings: spawned.warnings,
            unsupported: spawned.unsupported,
            speaker_warnings: spawned.speaker_warnings,
            bomb_objective: None,
            bomb_sites: BTreeMap::new(),
            script_rng: crate::rng::Rng::new(0),
            hud_state: BTreeMap::new(),
            legacy_timer_id: 0,
        }
    }
    /// Returns the current level gravity in legacy world units per second squared.
    ///
    /// This value is initialized from the lump's `worldspawn` entity or
    /// [`crate::entities::DEFAULT_LEVEL_GRAVITY`] and is not a wall-clock setting.
    pub fn level_gravity(&self) -> f32 {
        self.world.resource::<Level>().gravity
    }

    /// Returns fixed-tick index derived from level time.
    ///
    /// Each 8 ms fixed tick increments the index once. Negative level times
    /// are clamped to tick zero by the ECS level resource.
    pub fn tick(&self) -> u64 {
        self.world.resource::<Level>().tick
    }

    /// Sets the match seed used by tick/purpose streams and the hidden script compatibility bridge.
    ///
    /// [`Self::rng_stream`] derives a substream from this seed; changing the seed
    /// therefore affects subsequent draws from the stream API and legacy script bridge.
    pub fn set_seed(&mut self, seed: u64) {
        self.world.resource_mut::<components::SimRng>().seed = seed;
        self.script_rng = crate::rng::Rng::new(seed);
    }

    /// Advances the scripted gametype RNG and returns an integer in `0..count`.
    ///
    /// # Panics
    ///
    /// Panics if `count` is zero.
    #[doc(hidden)]
    pub fn script_rng_below(&mut self, count: usize) -> usize {
        self.script_rng.below(count)
    }

    /// Deterministic generator for `(current tick, purpose)`; independent of any
    /// other consumer's draws.
    pub fn rng_stream(&self, purpose: u32) -> crate::rng::Rng {
        let tick = self.tick();
        self.world
            .resource::<components::SimRng>()
            .stream(tick, purpose)
    }

    /// Hash of all simulated entity state, independent of spawn layout and query order.
    pub fn state_hash(&self) -> u64 {
        hash::state_hash(&self.world)
    }

    /// Counts unsupported or uninstantiated classnames found while spawning.
    ///
    /// Keys are classname strings and values count matching lump entries that
    /// were not instantiated.
    /// The map is keyed lexicographically and does not affect replay state.
    pub fn unsupported_classnames(&self) -> &BTreeMap<String, usize> {
        &self.unsupported
    }

    /// Number of live entities with a touchable volume.
    pub fn trigger_count(&self) -> usize {
        self.live()
            .filter(|&entity| self.world.get::<TouchKind>(entity).is_some())
            .count()
    }

    /// Jump pad launch velocity of lump entity `entity`, when it is a live pad.
    pub fn push_velocity(&self, entity: usize) -> Option<Vec3> {
        let entity = self
            .world
            .resource::<Registry>()
            .by_lump
            .get(entity)?
            .as_ref()?;
        match self.world.get::<TouchKind>(*entity)? {
            TouchKind::Push { velocity, .. } => Some(*velocity),
            _ => None,
        }
    }

    /// Lump positions of live entities with the given classname.
    pub fn triggers_of(&self, classname: &str) -> Vec<usize> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .enumerate()
            .filter_map(|(index, entity)| Some((index, (*entity)?)))
            .filter(|&(_, entity)| {
                self.world
                    .get::<Classname>(entity)
                    .is_some_and(|name| name.0 == classname)
            })
            .map(|(index, _)| index)
            .collect()
    }

    fn live(&self) -> impl Iterator<Item = bevy_ecs::entity::Entity> + '_ {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .flatten()
            .copied()
            .filter(|&entity| self.world.get::<LumpIndex>(entity).is_some())
    }

    /// Builds a finite, positive damage request for a live, playing player.
    ///
    /// Spectators and missing, dead or non-finite-damage targets are rejected.
    /// This only validates and describes the request; it does not mutate health.
    pub fn player_damage_request(
        &self,
        victim: usize,
        attacker: Option<usize>,
        amount: f32,
        cause: DamageCause,
    ) -> Option<DamageRequest> {
        let player = players::get_player(&self.world, victim)?;
        (player.alive && player.team.is_playing() && amount.is_finite() && amount > 0.0).then_some(
            DamageRequest {
                victim,
                attacker,
                amount,
                cause,
            },
        )
    }

    /// Converts entity trigger events that imply damage into player damage requests.
    ///
    /// Lethal trigger and telefrag events calculate an amount sufficient to
    /// overcome the victim's current health and armor. Mover crush events use
    /// the reported integer damage and are not lethal unless the caller applies
    /// separate rules. Non-damage events and unknown occupants return no requests.
    pub fn damage_requests(&self, event: &TriggerEvent) -> Vec<DamageRequest> {
        let (victim, amount, cause, lethal) = match event {
            TriggerEvent::Hurt {
                victim,
                damage,
                kill,
                ..
            } => {
                let Some(victim) = *victim else {
                    return Vec::new();
                };
                (
                    usize::from(victim),
                    *damage as f32,
                    DamageCause::Trigger,
                    *kill,
                )
            }
            TriggerEvent::Kill { victim, .. } => {
                let Some(victim) = *victim else {
                    return Vec::new();
                };
                (usize::from(victim), 1.0, DamageCause::World, true)
            }
            TriggerEvent::Crush { victim, damage, .. } => {
                let Some(victim) = *victim else {
                    return Vec::new();
                };
                (
                    usize::from(victim),
                    *damage as f32,
                    DamageCause::Crush,
                    false,
                )
            }
            TriggerEvent::Telefrag { victim, .. } => {
                let victim = match victim {
                    Victim::Slot(slot) => usize::from(*slot),
                    Victim::Occupant(id) => {
                        let Ok(slot) = u8::try_from(*id) else {
                            return Vec::new();
                        };
                        let victim = usize::from(slot);
                        if players::get_player(&self.world, victim).is_none() {
                            return Vec::new();
                        }
                        victim
                    }
                    Victim::Player => return Vec::new(),
                };
                (victim, 1.0, DamageCause::Telefrag, true)
            }
            _ => return Vec::new(),
        };
        let amount = if lethal {
            players::get_player(&self.world, victim)
                .map_or(1.0, |player| player.health + player.armor + 1.0)
        } else {
            amount
        };
        self.player_damage_request(victim, None, amount, cause)
            .into_iter()
            .collect()
    }

    pub(crate) fn drain_tick_events(&mut self, out: &mut Vec<crate::sim::SimEvent>) {
        out.extend(
            self.take_player_events()
                .into_iter()
                .map(crate::sim::SimEvent::from),
        );
        let (weapons, events, pickups, sounds) = {
            let mut outbox = self.world.resource_mut::<components::Outbox>();
            (
                std::mem::take(&mut outbox.weapons),
                std::mem::take(&mut outbox.events),
                std::mem::take(&mut outbox.pickups),
                std::mem::take(&mut outbox.sounds),
            )
        };
        for event in weapons {
            let request = match event {
                crate::combat::WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => {
                    self.player_damage_request(victim, Some(attacker), amount, DamageCause::Weapon)
                }
                _ => None,
            };
            out.push(crate::sim::SimEvent::Weapon(event));
            out.extend(request.map(crate::sim::SimEvent::Damage));
        }
        for event in events {
            let requests = self.damage_requests(&event);
            out.push(crate::sim::SimEvent::Trigger(event));
            out.extend(requests.into_iter().map(crate::sim::SimEvent::Damage));
        }
        out.extend(
            pickups
                .into_iter()
                .map(|(event, origin)| crate::sim::SimEvent::Pickup { event, origin }),
        );
        out.extend(sounds.into_iter().map(crate::sim::SimEvent::Sound));
    }

    /// Removes and returns map-trigger events accumulated since the prior drain.
    ///
    /// Returned events retain their lump entity IDs and deterministic payloads.
    /// Calling again before another simulation pass returns an empty vector.
    pub fn drain_events(&mut self) -> Vec<TriggerEvent> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().events)
    }

    /// Removes and returns pickup events and their world-space origins.
    ///
    /// Pickup event payloads are simulator-owned; the presentation origin is
    /// copied so callers can create device-facing effects without ECS access.
    pub fn drain_pickup_events(&mut self) -> Vec<(crate::combat::pickups::PickupEvent, Vec3)> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().pickups)
    }

    /// Removes and returns deterministic sound events accumulated by this world.
    ///
    /// Draining prevents the same event from being emitted twice.
    pub fn drain_sound_events(&mut self) -> Vec<crate::sound::SoundEvent> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().sounds)
    }

    /// Replaces the other solid players that telefrags can hit.
    pub fn set_occupants(&mut self, occupants: Vec<Occupant>) {
        self.world.resource_mut::<Occupants>().0 = occupants;
    }

    /// Runs due thinks (`trigger_always`, `target_delay`, delayed uses) for a
    /// tick without a moving player.
    pub fn think(&mut self, time_ms: i64) {
        self.world.resource_mut::<Level>().set_time(time_ms);
        super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<components::Player>().0 = None;
        self.world.resource_mut::<schedule::Run>().thinks = true;
        self.world.resource_mut::<schedule::Run>().timers = true;
        self.world.resource_mut::<schedule::Run>().replication = true;
        schedule::run(&mut self.world, None, None);
    }

    /// Fires lump entity `entity` as if another entity had targeted it.
    /// Returns whether it has a use function.
    pub fn activate(&mut self, entity: usize, time_ms: i64) -> bool {
        let Some(Some(target)) = self
            .world
            .resource::<Registry>()
            .by_lump
            .get(entity)
            .copied()
        else {
            return false;
        };
        if self.world.get::<components::UseKind>(target).is_none() {
            return false;
        }
        self.world.resource_mut::<Level>().set_time(time_ms);
        super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<components::Player>().0 = None;
        logic::use_entity(&mut self.world, target);
        true
    }

    /// `G_UseTargets` for lump entity `entity`: fires everything it targets (and its
    /// `killtarget`/`message`). Returns whether the entity exists.
    pub fn use_targets_of(&mut self, entity: usize, time_ms: i64) -> bool {
        let Some(Some(source)) = self
            .world
            .resource::<Registry>()
            .by_lump
            .get(entity)
            .copied()
        else {
            return false;
        };
        self.world.resource_mut::<Level>().set_time(time_ms);
        super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<components::Player>().0 = None;
        logic::use_targets(&mut self.world, source);
        true
    }

    /// Current pose of every brush mover, in lump order.
    pub fn mover_poses(&self) -> &[MoverPose] {
        &self.world.resource::<movers::MoverPoseCache>().poses
    }

    /// Destroys/hides a `func_explosive` brush model by lump index.
    pub fn destroy_explosive(&mut self, entity: usize) -> bool {
        movers::destroy_explosive(&mut self.world, entity)
    }

    /// Restores `func_explosive` brush models to their initial spawn state.
    pub fn reset_explosives(&mut self) {
        movers::reset_explosives(&mut self.world);
    }

    /// Runs the movers for one tick, after the player's movement: thinks and
    /// pushers in legacy order. `player` is carried, pushed or crushed.
    pub fn step_movers(
        &mut self,
        models: &dyn BrushModels,
        world: &dyn PmoveWorld,
        time_ms: i64,
        player: Option<PushedPlayer<'_>>,
    ) {
        self.world.resource_mut::<components::Player>().0 = None;
        self.world.resource_mut::<Level>().set_time(time_ms);
        super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<schedule::Run>().movers = true;
        self.world.resource_mut::<schedule::Run>().replication = true;
        let input = player.as_ref().map(|p| (*p.state, p.ground_entity));
        self.world.resource_mut::<schedule::MoverFrame>().player = input;
        schedule::run(&mut self.world, Some(models), Some(world));
        let output = self
            .world
            .resource_mut::<schedule::MoverFrame>()
            .player
            .take();
        if let (Some(player), Some((state, _))) = (player, output) {
            *player.state = state;
        }
    }
}
