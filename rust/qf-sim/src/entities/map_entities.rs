use std::collections::BTreeMap;
use std::fmt;

use bevy_ecs::prelude::World;
use qf_math::{Vec3, ViewAngles};

use qf_content::bsp::entities::Entity;

use super::components::{self, Classname, Level, LumpIndex, Occupants, Registry, TouchKind};
use super::hash;
use super::logic;
use super::players;
use super::roster::{GamePlayer, Roster};
use super::schedule;
use super::weapons;
use super::{
    BrushModels, Gametype, MoverPose, Occupant, PlayerTouch, PushedPlayer, SpawnWarning,
    TriggerEvent, movers, spawn,
};
use crate::combat::{Inventory, PlayerInput, Projectile, WeaponEvent};
use crate::movement::player::StepError;
use crate::movement::pmove::{PmoveState, PmoveWorld, PredictedEvent, TouchContext};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};

pub struct MapEntities {
    pub(super) world: World,
    pub(super) warnings: Vec<SpawnWarning>,
    pub(super) unsupported: BTreeMap<String, usize>,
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
    /// Instantiates supported entities from a parsed entity lump for a
    /// free-for-all game (`notfree` entities are dropped).
    pub fn spawn<M: BrushModels + ?Sized>(entities: &[Entity], models: &M) -> Self {
        Self::spawn_for_gametype(entities, models, &Gametype::free_for_all())
    }

    /// Like [`Self::spawn`] with `G_CanSpawnEntity` filtering for `gametype`.
    pub fn spawn_for_gametype<M: BrushModels + ?Sized>(
        entities: &[Entity],
        models: &M,
        gametype: &Gametype,
    ) -> Self {
        let spawned = spawn::spawn_all(entities, models, gametype);
        Self {
            world: spawned.world,
            warnings: spawned.warnings,
            unsupported: spawned.unsupported,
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

    /// Copies gametype-owned player fields into the physics/weapon components
    /// immediately before a tick. It does not create a second player entity.
    pub(crate) fn sync_gametype_to_physics(&mut self) {
        let players = players::in_slot_order(&mut self.world);
        for (_, entity) in players {
            let Some(game) = self.world.get::<GamePlayer>(entity) else {
                continue;
            };
            let inventory = game.0.inventory.clone();
            let alive = game.0.alive;
            self.world
                .entity_mut(entity)
                .insert((inventory, weapons::Alive(alive)));
        }
    }

    /// Writes physics, inventory and alive results back to the gametype view
    /// component on the same ECS entity after a tick.
    pub(crate) fn sync_physics_to_gametype(&mut self) {
        let players = players::in_slot_order(&mut self.world);
        for (_, entity) in players {
            let Some(walker) = self.world.get::<players::Walker>(entity) else {
                continue;
            };
            let origin = walker.0.state.origin;
            let velocity = walker.0.state.velocity;
            let view_angles = walker.0.view_angles;
            let inventory = self
                .world
                .get::<Inventory>(entity)
                .cloned()
                .unwrap_or_default();
            let alive = self
                .world
                .get::<weapons::Alive>(entity)
                .is_none_or(|alive| alive.0);
            let Some(mut game) = self.world.get_mut::<GamePlayer>(entity) else {
                continue;
            };
            game.0.origin = origin;
            game.0.velocity = velocity;
            game.0.pitch = view_angles.pitch;
            game.0.yaw = view_angles.yaw;
            game.0.inventory = inventory;
            game.0.alive = alive;
        }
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

    /// Registers the gametype roster resources in the entity world.
    pub fn init_roster(&mut self) {
        Roster::init(&mut self.world);
    }

    /// The gametype's view of the players stored in the entity world.
    pub fn roster(&mut self) -> Roster<'_> {
        Roster::new(&mut self.world)
    }

    /// Entities with a supported classname that could not be created.
    pub fn warnings(&self) -> &[SpawnWarning] {
        &self.warnings
    }

    /// Classnames present in the map that are not simulated, with counts.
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

    /// Takes the events produced since the last call.
    pub fn drain_events(&mut self) -> Vec<TriggerEvent> {
        std::mem::take(&mut self.world.resource_mut::<components::Outbox>().events)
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
    pub fn mover_poses(&self) -> Vec<MoverPose> {
        movers::poses(&self.world)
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

    /// Adds the player of `slot`, or replaces its movement state and rules.
    pub fn set_player(&mut self, slot: u8, player: WalkPlayer) {
        players::spawn(&mut self.world, slot, player);
    }

    /// Removes the player of `slot`; returns whether there was one.
    pub fn remove_player(&mut self, slot: u8) -> bool {
        players::despawn(&mut self.world, slot)
    }

    /// Queues the usercmd the player of `slot` applies on the next tick.
    pub fn push_input(&mut self, slot: u8, command: WalkCommand) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            self.world.entity_mut(entity).insert(players::Cmd(command));
        }
    }

    /// Movement events of every player since the last call, in slot order.
    pub fn take_player_events(&mut self) -> Vec<(u8, PredictedEvent)> {
        let mut out = Vec::new();
        for (slot, entity) in players::in_slot_order(&mut self.world) {
            if let Some(mut walker) = self.world.get_mut::<players::Walker>(entity) {
                out.extend(walker.0.events.drain(..).map(|event| (slot, event)));
            }
        }
        out
    }

    /// Queues the weapon buttons the player of `slot` applies on the next tick. The
    /// attack button is level-triggered; select and cycle are consumed once.
    pub fn push_weapon_input(&mut self, slot: u8, input: PlayerInput) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            self.world
                .entity_mut(entity)
                .insert(weapons::WeaponCmd(input));
        }
    }

    /// Weapon inventory of the player of `slot`.
    pub fn inventory_mut(&mut self, slot: u8) -> Option<&mut Inventory> {
        let entity = players::entity_of(&mut self.world, slot)?;
        self.world
            .get_mut::<Inventory>(entity)
            .map(|inventory| inventory.into_inner())
    }

    pub fn inventory(&mut self, slot: u8) -> Option<&Inventory> {
        let entity = players::entity_of(&mut self.world, slot)?;
        self.world.get::<Inventory>(entity)
    }

    /// Dead players neither fire nor can be hit.
    pub fn set_alive(&mut self, slot: u8, alive: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            self.world.entity_mut(entity).insert(weapons::Alive(alive));
        }
    }

    /// Switches the player of `slot` between `pmove` walking and collision-free flight.
    pub fn set_noclip(&mut self, slot: u8, noclip: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            self.world
                .entity_mut(entity)
                .insert(players::Noclip(noclip));
        }
    }

    /// Replaces the authoritative ECS player pose, used by the legacy adapter and
    /// spawn/teleport APIs until the client stops copying host motion.
    pub fn set_player_motion(
        &mut self,
        slot: u8,
        origin: Vec3,
        velocity: Vec3,
        yaw: f32,
        pitch: f32,
    ) {
        if let Some(entity) = players::entity_of(&mut self.world, slot)
            && let Some(mut walker) = self.world.get_mut::<players::Walker>(entity)
        {
            walker.0.state.origin = origin;
            walker.0.state.velocity = velocity;
            walker.0.view_angles = ViewAngles::new(pitch, yaw, 0.0);
        }
    }

    pub fn noclip(&mut self, slot: u8) -> bool {
        players::entity_of(&mut self.world, slot)
            .and_then(|entity| self.world.get::<players::Noclip>(entity))
            .is_some_and(|n| n.0)
    }

    /// Weapon events (shots, impacts, damage) since the last call.
    pub fn take_weapon_events(&mut self) -> Vec<WeaponEvent> {
        weapons::take_events(&mut self.world)
    }

    /// Projectiles in flight, in spawn order.
    pub fn projectiles(&self) -> Vec<Projectile> {
        weapons::shots(&self.world)
    }

    /// Slots of all players, ascending.
    pub fn player_slots(&mut self) -> Vec<u8> {
        players::in_slot_order(&mut self.world)
            .into_iter()
            .map(|(slot, _)| slot)
            .collect()
    }

    /// Movement state of the player of `slot`.
    pub fn player(&mut self, slot: u8) -> Option<&WalkPlayer> {
        let entity = players::entity_of(&mut self.world, slot)?;
        self.world.get::<players::Walker>(entity).map(|w| &w.0)
    }

    /// What the last tick fed to and got back from `pmove` for `slot`.
    pub fn last_outcome(&mut self, slot: u8) -> Option<&TickOutcome> {
        let entity = players::entity_of(&mut self.world, slot)?;
        self.world.get::<players::LastTick>(entity)?.0.as_ref()
    }

    /// One fixed tick of the schedule for every player entity: usercmd movement with
    /// trigger touching in slot order, then the movers (carrying the lowest slot).
    pub fn tick_players(
        &mut self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        time_ms: i64,
    ) -> Result<(), StepError> {
        self.world.resource_mut::<Level>().set_time(time_ms);
        self.world.resource_mut::<components::Player>().0 = None;
        self.world.resource_mut::<players::Fault>().0 = None;
        {
            let mut run = self.world.resource_mut::<schedule::Run>();
            run.players = true;
            run.thinks = true;
            run.movers = true;
        }
        schedule::run(&mut self.world, Some(models), Some(collision));
        match self.world.resource_mut::<players::Fault>().0.take() {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// of the pmove result): walking into a solid button presses it.
    pub fn player_touched(&mut self, entities: &[i32], time_ms: i64) {
        for &entity in entities {
            if let Ok(lump) = usize::try_from(entity) {
                movers::touched_by_player(&mut self.world, lump, time_ms);
            }
        }
    }

    /// Damages a shootable door or button (`health` key). Returns whether the
    /// entity is a shootable mover. Weapons are not simulated, so callers
    /// provide the damage.
    pub fn damage_mover(&mut self, entity: usize, damage: i32, time_ms: i64) -> bool {
        movers::shoot(&mut self.world, entity, damage, time_ms)
    }

    /// Binds the entities to a world and a level time for one movement tick.
    pub fn player_touch<'a, M: BrushModels>(
        &'a mut self,
        models: &'a M,
        time_ms: i64,
    ) -> PlayerTouch<'a, M> {
        PlayerTouch {
            entities: self,
            models,
            time_ms,
        }
    }

    pub(super) fn touch(
        &mut self,
        models: &dyn BrushModels,
        time_ms: i64,
        state: &mut PmoveState,
        context: &TouchContext,
        predicted: &mut Vec<PredictedEvent>,
    ) {
        self.world.resource_mut::<Level>().set_time(time_ms);
        self.world.resource_mut::<components::Player>().0 = Some(components::PlayerPresence {
            state: *state,
            context: *context,
        });
        self.world.resource_mut::<schedule::TouchFrame>().swept =
            logic::swept_bounds(state, context.previous_origin);
        self.world.resource_mut::<schedule::Run>().touch = true;
        schedule::run(&mut self.world, Some(models), None);
        if let Some(player) = schedule::take_player(&mut self.world) {
            *state = player.state;
        }
        schedule::take_predicted(&mut self.world, predicted);
    }
}
