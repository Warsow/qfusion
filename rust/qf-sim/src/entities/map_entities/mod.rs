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
    BrushModels, Gametype, MoverPose, Occupant, PushedPlayer, SpawnWarning, TriggerEvent, Victim,
    movers, players, spawn,
};
use crate::combat::{DamageCause, DamageRequest};
use crate::movement::pmove::PmoveWorld;

mod assets_audio;
mod enemies_api;
mod objectives_api;
mod players_api;

pub struct MapEntities {
    pub(super) world: World,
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
    pub fn spawn<M: BrushModels + ?Sized>(entities: &[Entity], models: &M) -> Self {
        Self::spawn_for_gametype(entities, models, &Gametype::free_for_all())
    }

    /// Like [`Self::spawn`] with `G_CanSpawnEntity` filtering for `gametype`.
    pub fn spawn_for_gametype<M: BrushModels + ?Sized>(
        entities: &[Entity],
        models: &M,
        gametype: &Gametype,
    ) -> Self {
        profiling::scope!("qf-sim::MapEntities::spawn_for_gametype");
        let spawned = spawn::spawn_all(entities, models, gametype);
        Self {
            world: spawned.world,
            warnings: spawned.warnings,
            unsupported: spawned.unsupported,
            speaker_warnings: spawned.speaker_warnings,
        }
    }

    pub fn level_gravity(&self) -> f32 {
        self.world.resource::<Level>().gravity
    }

    /// Fixed ticks of level time seen by the entities so far.
    pub fn tick(&self) -> u64 {
        self.world.resource::<Level>().tick
    }

    /// Sets the match seed that [`Self::rng_stream`] derives from.
    pub fn set_seed(&mut self, seed: u64) {
        self.world.resource_mut::<components::SimRng>().seed = seed;
        self.world.insert_resource(components::ScriptRng::new(seed));
    }

    /// Advances the scripted gametype RNG held in the ECS world.
    pub fn script_rng_below(&mut self, count: usize) -> usize {
        self.world
            .resource_mut::<components::ScriptRng>()
            .rng
            .below(count)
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

    pub fn drain_events(&mut self) -> Vec<TriggerEvent> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().events)
    }

    pub fn drain_pickup_events(&mut self) -> Vec<(crate::combat::pickups::PickupEvent, Vec3)> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().pickups)
    }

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
        self.world.resource_mut::<components::Player>().0 = None;
        self.world.resource_mut::<schedule::Run>().thinks = true;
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
        self.world.resource_mut::<schedule::Run>().movers = true;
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
