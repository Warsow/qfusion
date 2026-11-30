use std::collections::BTreeMap;
use std::fmt;
use std::sync::Arc;

use bevy_ecs::prelude::World;
use qf_content::assets::{
    AssetManager, AssetReference, EntityModelReference, stock_asset_references,
};
use qf_math::{Vec3, ViewAngles};

use qf_content::bsp::entities::Entity;

use super::components::{
    self, Classname, DynamicModelId, EnemyAssets, EnemyCombat, EnemyHitbox, EnemyId,
    EnemyPlacement, EnemyVisible, EntityAssets, EntityVisible, Level, LumpIndex, MoverSoundComp,
    Occupants, Placement, Registry, SpeakerComp, TouchKind,
};
use super::hash;
use super::logic;
use super::players;
use super::roster::Roster;
use super::schedule;
use super::weapons;
use super::{
    BrushModels, Gametype, MoverPose, Occupant, PlayerTouch, PushedPlayer, SpawnWarning,
    TriggerEvent, movers, spawn,
};
use crate::combat::{Inventory, PlayerInput, Projectile, WeaponEvent};
use crate::movement::player::StepError;
use crate::movement::pmove::{
    PLAYER_STAND_MAXS, PLAYER_STAND_MINS, PmoveState, PmoveWorld, PredictedEvent, TouchContext,
};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};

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
    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.world.insert_resource(components::AssetRegistry {
            manager: Some(assets),
            references: Arc::from(stock_asset_references()),
        });
    }

    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.world
            .get_resource::<components::AssetRegistry>()
            .and_then(|registry| registry.manager.clone())
    }

    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.world
            .get_resource::<components::AssetRegistry>()
            .map(|registry| registry.references.clone())
    }

    pub fn entity_asset_requirements(&self) -> Vec<super::EntityAssetRequirements> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|entity| entity.as_ref())
            .filter_map(|&entity| {
                let lump = self.world.get::<LumpIndex>(entity)?;
                let placement = self.world.get::<Placement>(entity)?;
                let assets = self.world.get::<EntityAssets>(entity)?;
                Some(super::EntityAssetRequirements {
                    lump_index: lump.0,
                    origin: assets.has_origin.then_some(placement.origin),
                    angles: placement.angles,
                    models: assets.models.clone(),
                    visible: self.world.get::<EntityVisible>(entity).is_none_or(|v| v.0),
                })
            })
            .collect()
    }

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

    pub fn speaker_warnings(&self) -> &[crate::sound::SpeakerWarning] {
        &self.speaker_warnings
    }

    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| {
                let lump = self.world.get::<LumpIndex>(entity)?.0;
                self.world.get::<EntityAssets>(entity)?;
                Some((
                    lump,
                    self.world
                        .get::<EntityVisible>(entity)
                        .is_none_or(|visible| visible.0),
                ))
            })
            .collect()
    }

    pub fn speaker_sounds(&self) -> Vec<String> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<SpeakerComp>(entity))
            .map(|speaker| speaker.0.noise.clone())
            .collect()
    }

    pub fn initial_speaker_events(&self) -> Vec<crate::sound::SoundEvent> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<SpeakerComp>(entity))
            .filter(|speaker| speaker.0.looping_on)
            .map(|speaker| speaker.0.loop_start())
            .collect()
    }

    pub fn mover_sound_specs(&self) -> Vec<crate::sound::MoverSound> {
        self.world
            .resource::<Registry>()
            .by_lump
            .iter()
            .filter_map(|slot| slot.as_ref().copied())
            .filter_map(|entity| self.world.get::<MoverSoundComp>(entity))
            .map(|sound| sound.0.clone())
            .collect()
    }

    pub fn set_dynamic_model(
        &mut self,
        id: u32,
        spec: Option<(Vec3, f32, Vec<EntityModelReference>)>,
    ) {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &DynamicModelId)>()
            .iter(&self.world)
            .find_map(|(entity, dynamic)| (dynamic.0 == id).then_some(entity));
        let Some((origin, yaw, models)) = spec.filter(|(_, _, models)| !models.is_empty()) else {
            if let Some(entity) = existing {
                self.world.despawn(entity);
            }
            return;
        };
        let bundle = (
            DynamicModelId(id),
            Placement {
                origin,
                angles: Vec3::new(0.0, yaw, 0.0),
            },
            EntityAssets {
                models,
                has_origin: true,
            },
            EntityVisible(true),
        );
        match existing {
            Some(entity) => {
                self.world.entity_mut(entity).insert(bundle);
            }
            None => {
                self.world.spawn(bundle);
            }
        }
    }

    pub fn dynamic_models(&self) -> Vec<super::DynamicModelView> {
        let Some(mut query) =
            self.world
                .try_query::<(&DynamicModelId, &Placement, &EntityAssets, &EntityVisible)>()
        else {
            return Vec::new();
        };
        let mut models: Vec<_> = query
            .iter(&self.world)
            .filter(|(_, _, _, visible)| visible.0)
            .map(|(id, placement, assets, _)| super::DynamicModelView {
                id: id.0,
                origin: placement.origin,
                yaw_degrees: placement.angles[1],
                models: assets.models.clone(),
            })
            .collect();
        models.sort_unstable_by_key(|model| model.id);
        models
    }

    /// Spawns or replaces a fixed-position enemy under a stable script-facing ID.
    pub fn set_enemy(&mut self, id: u32, spec: impl Into<super::EnemySpec>) -> bool {
        let mut spec = spec.into();
        spec.model.model = spec.model.model.trim().to_owned();
        spec.skin = spec
            .skin
            .map(|skin| skin.trim().to_owned())
            .filter(|skin| !skin.is_empty());
        let model_path = spec.model.model.to_ascii_lowercase();
        let iqm = model_path.ends_with(".iqm");
        let md3 = model_path.ends_with(".md3");
        if !spec.origin[0].is_finite()
            || !spec.origin[1].is_finite()
            || !spec.origin[2].is_finite()
            || !spec.yaw_degrees.is_finite()
            || !spec.health.is_finite()
            || (!iqm && !md3)
            || (md3 && spec.skin.is_some())
            || spec
                .skin
                .as_deref()
                .is_some_and(|skin| !skin.to_ascii_lowercase().ends_with(".skin"))
        {
            return false;
        }

        let health = spec.health.max(0.0);
        let alive = health > 0.0;
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let bundle = (
            EnemyId(id),
            EnemyPlacement {
                origin: spec.origin,
                yaw_degrees: spec.yaw_degrees,
            },
            EnemyHitbox {
                mins: PLAYER_STAND_MINS,
                maxs: PLAYER_STAND_MAXS,
            },
            EnemyCombat {
                health,
                max_health: health,
                alive,
                damage_active: alive,
            },
            EnemyVisible(true),
            EnemyAssets {
                model: spec.model,
                skin: spec.skin,
            },
        );
        match existing {
            Some(entity) => {
                self.world.entity_mut(entity).insert(bundle);
            }
            None => {
                self.world.spawn(bundle);
            }
        }
        true
    }

    /// Convenience for the default Viciious model and skin.
    pub fn set_enemy_at(&mut self, id: u32, origin: Vec3, yaw_degrees: f32, health: f32) -> bool {
        self.set_enemy(id, super::EnemySpec::player(origin, yaw_degrees, health))
    }

    /// Convenience for an explicit model and optional skin.
    pub fn set_enemy_with_model(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw_degrees: f32,
        health: f32,
        model: EntityModelReference,
        skin: Option<String>,
    ) -> bool {
        self.set_enemy(
            id,
            super::EnemySpec::with_model(origin, yaw_degrees, health, model, skin),
        )
    }

    /// Removes an enemy by stable ID.
    pub fn clear_enemy(&mut self, id: u32) -> bool {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        match existing {
            Some(entity) => {
                self.world.despawn(entity);
                true
            }
            None => false,
        }
    }

    /// Changes presentation visibility without changing combat damageability.
    pub fn set_enemy_visible(&mut self, id: u32, visible: bool) -> bool {
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let Some(entity) = existing else {
            return false;
        };
        self.world.entity_mut(entity).insert(EnemyVisible(visible));
        true
    }

    pub fn enemy_health(&self, id: u32) -> Option<f32> {
        let mut query = self.world.try_query::<(&EnemyId, &EnemyCombat)>()?;
        query
            .iter(&self.world)
            .find_map(|(enemy, combat)| (enemy.0 == id).then_some(combat.health))
    }

    pub fn enemy_alive(&self, id: u32) -> bool {
        let Some(mut query) = self.world.try_query::<(&EnemyId, &EnemyCombat)>() else {
            return false;
        };
        query
            .iter(&self.world)
            .find_map(|(enemy, combat)| (enemy.0 == id).then_some(combat.alive))
            .unwrap_or(false)
    }

    /// Applies script-originated damage; unknown, dead, or inactive enemies are unchanged.
    pub fn apply_enemy_damage(&mut self, id: u32, amount: f32) -> Option<f32> {
        if !amount.is_finite() {
            return self.enemy_health(id);
        }
        let existing = self
            .world
            .query::<(bevy_ecs::entity::Entity, &EnemyId)>()
            .iter(&self.world)
            .find_map(|(entity, enemy)| (enemy.0 == id).then_some(entity));
        let entity = existing?;
        let mut combat = self.world.get_mut::<EnemyCombat>(entity)?;
        if !combat.damage_active || !combat.alive || combat.health <= 0.0 || amount <= 0.0 {
            return Some(combat.health);
        }
        combat.health = (combat.health - amount).max(0.0);
        if combat.health <= 0.0 {
            combat.health = 0.0;
            combat.alive = false;
            combat.damage_active = false;
        }
        Some(combat.health)
    }

    /// All static enemies in deterministic stable-ID order, including hidden/dead enemies.
    pub fn enemies(&self) -> Vec<super::EnemyView> {
        let Some(mut query) = self.world.try_query::<(
            &EnemyId,
            &EnemyPlacement,
            &EnemyCombat,
            &EnemyVisible,
            &EnemyAssets,
        )>() else {
            return Vec::new();
        };
        let mut enemies: Vec<_> = query
            .iter(&self.world)
            .map(
                |(id, placement, combat, visible, assets)| super::EnemyView {
                    id: id.0,
                    origin: placement.origin,
                    yaw_degrees: placement.yaw_degrees,
                    health: combat.health,
                    max_health: combat.max_health,
                    alive: combat.alive,
                    visible: visible.0,
                    model: assets.model.clone(),
                    skin: assets.skin.clone(),
                },
            )
            .collect();
        enemies.sort_unstable_by_key(|enemy| enemy.id);
        enemies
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
    pub fn mover_poses(&self) -> Vec<MoverPose> {
        movers::poses(&self.world)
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

    pub fn player_health_armor(&mut self, slot: u8) -> Option<(f32, f32)> {
        let entity = players::entity_of(&mut self.world, slot)?;
        let health = self.world.get::<players::Health>(entity)?.0;
        let armor = self.world.get::<players::Armor>(entity)?.0;
        Some((health, armor))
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
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            let alive = self
                .world
                .get::<weapons::Alive>(entity)
                .is_some_and(|alive| alive.0);
            if let Some(mut walker) = self.world.get_mut::<players::Walker>(entity) {
                walker.0.view_angles = ViewAngles::new(pitch, yaw, 0.0);
                if alive {
                    walker.0.state.origin = origin;
                    walker.0.state.velocity = velocity;
                }
            }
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

    /// Projectiles in flight together with their asset metadata, in id order.
    pub fn projectile_views(&self) -> Vec<super::ProjectileView> {
        weapons::projectile_views(&self.world)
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
