use std::collections::BTreeMap;

use qf_math::{Vec3, ViewAngles};

use super::MapEntities;
use crate::combat::{
    Inventory, PlayerInput, Projectile, WeaponEvent, player::Player as PlayerView,
};
use crate::entities::components::{
    Alive, Damageable, Health, Hitbox, Level, Player as TickPlayer, PlayerPresence, Slot,
};
use crate::entities::{BrushModels, PlayerTouch, logic, movers, players, schedule, weapons};
use crate::movement::player::StepError;
use crate::movement::pmove::{PmoveState, PmoveWorld, PredictedEvent, TouchContext};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};
use crate::value::Value;

impl MapEntities {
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
        for (slot, entity) in players::slot_order(&self.world)
            .into_iter()
            .enumerate()
            .filter_map(|(slot, entity)| entity.map(|entity| (slot as u8, entity)))
        {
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

    pub fn inventory(&self, slot: u8) -> Option<&Inventory> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<Inventory>(entity)
    }

    pub fn player_health_armor(&self, slot: u8) -> Option<(f32, f32)> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        let health = self.world.get::<Health>(entity)?.0;
        let armor = self.world.get::<players::Armor>(entity)?.0;
        Some((health, armor))
    }

    /// Dead players neither fire nor can be hit.
    pub fn set_alive(&mut self, slot: u8, alive: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            let noclip = self
                .world
                .get::<players::Noclip>(entity)
                .is_some_and(|value| value.0);
            let spectator = self
                .world
                .get::<players::TeamC>(entity)
                .is_some_and(|team| team.0.is_spectator());
            self.world
                .entity_mut(entity)
                .insert((Alive(alive), Damageable(alive && !noclip && !spectator)));
        }
    }

    /// Switches the player of `slot` between `pmove` walking and collision-free flight.
    pub fn set_noclip(&mut self, slot: u8, noclip: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            let alive = self.world.get::<Alive>(entity).is_some_and(|value| value.0);
            let spectator = self
                .world
                .get::<players::TeamC>(entity)
                .is_some_and(|team| team.0.is_spectator());
            self.world.entity_mut(entity).insert((
                players::Noclip(noclip),
                Damageable(alive && !noclip && !spectator),
            ));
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
            let alive = self.world.get::<Alive>(entity).is_some_and(|alive| alive.0);
            if let Some(mut walker) = self.world.get_mut::<players::Walker>(entity) {
                walker.0.view_angles = ViewAngles::new(pitch, yaw, 0.0);
                if alive {
                    walker.0.state.origin = origin;
                    walker.0.state.velocity = velocity;
                }
            }
            let hitbox = self
                .world
                .get::<players::Walker>(entity)
                .map(|walker| Hitbox {
                    origin: walker.0.state.origin,
                    mins: walker.0.state.mins,
                    maxs: walker.0.state.maxs,
                });
            if let Some(hitbox) = hitbox {
                if let Some(mut existing_hitbox) = self.world.get_mut::<Hitbox>(entity) {
                    *existing_hitbox = hitbox;
                } else {
                    self.world.entity_mut(entity).insert(hitbox);
                }
            }
        }
    }

    pub fn noclip(&self, slot: u8) -> bool {
        players::roster_entity(&self.world, usize::from(slot))
            .and_then(|entity| self.world.get::<players::Noclip>(entity))
            .is_some_and(|n| n.0)
    }

    /// Weapon events (shots, impacts, damage) since the last call.
    pub(crate) fn take_weapon_events_into(&mut self, out: &mut Vec<WeaponEvent>) {
        weapons::take_events_into(&mut self.world, out);
    }

    pub fn take_weapon_events(&mut self) -> Vec<WeaponEvent> {
        weapons::take_events(&mut self.world)
    }

    /// Projectiles in flight, in spawn order.
    pub fn projectiles(&self) -> Vec<Projectile> {
        weapons::shots(&self.world)
    }

    /// Projectiles in flight together with their asset metadata, in id order.
    pub fn projectile_views(&self) -> Vec<crate::entities::ProjectileView> {
        weapons::projectile_views(&self.world)
    }

    /// Slots of all players, ascending.
    pub fn player_slots(&self) -> Vec<u8> {
        players::in_slot_order_ro(&self.world)
            .into_iter()
            .map(|(slot, _)| slot)
            .collect()
    }

    /// Movement state of the player of `slot`.
    pub fn player(&self, slot: u8) -> Option<&WalkPlayer> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<players::Walker>(entity).map(|w| &w.0)
    }

    /// What the last tick fed to and got back from `pmove` for `slot`.
    pub fn last_outcome(&self, slot: u8) -> Option<&TickOutcome> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<players::LastTick>(entity)?.0.as_ref()
    }

    /// One fixed tick of the schedule for every player entity: usercmd movement with
    /// trigger touching in slot order, then the movers (carrying every walking player).
    pub fn tick_players(
        &mut self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        time_ms: i64,
    ) -> Result<(), StepError> {
        self.world.resource_mut::<Level>().set_time(time_ms);
        self.world.resource_mut::<TickPlayer>().0 = None;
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

    /// Applies player damage through the authoritative ECS health and armor state.
    pub fn apply_player_damage(&mut self, slot: usize, amount: f32) -> Option<bool> {
        players::with_player_mut(&mut self.world, slot, |player| player.take_damage(amount))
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

    pub(crate) fn touch(
        &mut self,
        models: &dyn BrushModels,
        time_ms: i64,
        state: &mut PmoveState,
        context: &TouchContext,
        predicted: &mut Vec<PredictedEvent>,
    ) {
        self.world.resource_mut::<Level>().set_time(time_ms);
        self.world.resource_mut::<TickPlayer>().0 = Some(PlayerPresence {
            state: *state,
            context: *context,
            slot: None,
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

    pub fn init_roster(&mut self) {
        players::init_resources(&mut self.world);
    }

    pub fn players_near_bomb(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        team: i64,
        radius: f32,
    ) -> Vec<u8> {
        let Some(bomb) = self.bomb_objective() else {
            return Vec::new();
        };
        let Some(slots) = self.world.get_resource::<players::SlotIndex>() else {
            return Vec::new();
        };
        let poses = &self.world.resource::<movers::MoverPoseCache>().0;
        let world = movers::MoverWorld::new(collision, models, poses);
        let center = bomb.origin + Vec3::new(0.0, 0.0, 8.0);
        slots
            .0
            .iter()
            .copied()
            .enumerate()
            .filter_map(|(slot, entity)| {
                let entity = entity?;
                if !self
                    .world
                    .get::<Slot>(entity)
                    .is_some_and(|indexed| usize::from(indexed.0) == slot)
                    || !self.world.get::<Alive>(entity).is_some_and(|alive| alive.0)
                    || !self
                        .world
                        .get::<players::TeamC>(entity)
                        .is_some_and(|player_team| player_team.0.index() as i64 == team)
                {
                    return None;
                }
                let origin = self.world.get::<players::Walker>(entity)?.0.state.origin;
                (center.distance(origin) <= radius
                    && world
                        .trace(
                            center,
                            Vec3::ZERO,
                            Vec3::ZERO,
                            origin,
                            crate::movement::pmove::CONTENTS_SOLID,
                        )
                        .fraction
                        >= 1.0)
                    .then_some(slot as u8)
            })
            .collect()
    }

    pub fn player_count(&self) -> usize {
        players::player_count(&self.world)
    }

    pub fn add_roster_player(&mut self, team: crate::combat::player::Team) -> usize {
        players::add_roster_player(&mut self.world, team)
    }

    pub fn get_player(&self, slot: usize) -> Option<PlayerView> {
        players::get_player(&self.world, slot)
    }

    pub fn with_player_mut<R>(
        &mut self,
        slot: usize,
        f: impl FnOnce(&mut PlayerView) -> R,
    ) -> Option<R> {
        players::with_player_mut(&mut self.world, slot, f)
    }

    pub fn movement_locked(&self) -> bool {
        players::movement_locked(&self.world).unwrap_or(false)
    }

    pub fn set_movement_locked(&mut self, locked: bool) {
        if !self.world.contains_resource::<players::MovementLock>() {
            self.init_roster();
        }
        self.world.resource_mut::<players::MovementLock>().0 = locked;
    }

    pub fn publish_hud(&mut self, slot: usize, values: BTreeMap<String, Value>) {
        if !self.world.contains_resource::<players::HudState>() {
            self.init_roster();
        }
        self.world
            .resource_mut::<players::HudState>()
            .0
            .insert(slot, values);
    }

    pub fn clear_hud(&mut self) {
        if let Some(mut hud) = self.world.get_resource_mut::<players::HudState>() {
            hud.0.clear();
        }
    }

    pub fn hud(&self, slot: usize) -> Option<&BTreeMap<String, Value>> {
        self.world.get_resource::<players::HudState>()?.0.get(&slot)
    }
}
