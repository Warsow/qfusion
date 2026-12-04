use std::collections::BTreeMap;

use qf_math::{Vec3, ViewAngles};

use super::MapEntities;
use crate::combat::{
    Inventory, PlayerInput, Projectile, WeaponEvent, player::Player as PlayerView,
};
use crate::entities::components::{
    Alive, Damageable, Health, Hitbox, Level, Player as TickPlayer, PlayerPresence,
};
use crate::entities::{
    BrushModels, MoverWorld, PlayerTouch, logic, movers, players, schedule, weapons,
};
use crate::movement::player::StepError;
use crate::movement::pmove::{PmoveState, PmoveWorld, PredictedEvent, TouchContext};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};
use crate::value::Value;

impl MapEntities {
    /// Inserts or replaces the walking state for `slot`.
    ///
    /// Slot numbers are 0 through 63; assigning an existing slot replaces its
    /// ECS player components while preserving components that already exist.
    /// The schedule is warmed after insertion so later passes need no lazy setup.
    ///
    /// # Panics
    ///
    /// Panics if `slot` is greater than or equal to 64.
    pub fn set_player(&mut self, slot: u8, player: WalkPlayer) {
        players::spawn(&mut self.world, slot, player);
        schedule::warmup(&mut self.world);
    }

    /// Replaces the walking state without treating the update as a teleport.
    ///
    /// This is intended for server-owned changes to movement statistics while
    /// preserving the current pose and replication teleport sequence.
    pub fn set_player_preserving_teleport(&mut self, slot: u8, player: WalkPlayer) {
        players::spawn_preserving_teleport(&mut self.world, slot, player);
        schedule::warmup(&mut self.world);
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
    #[allow(clippy::collapsible_if)]
    pub fn push_weapon_input(&mut self, slot: u8, input: PlayerInput) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            let released = !input.fire
                || input
                    .select
                    .is_some_and(|weapon| weapon != crate::combat::WeaponId::Lasergun)
                || input.cycle != 0;
            self.world
                .entity_mut(entity)
                .insert(weapons::WeaponCmd(input));
            if released {
                if let Some(mut laser) = self
                    .world
                    .get_mut::<super::super::replication::FiringLaser>(entity)
                {
                    laser.0 = false;
                }
            }
        }
    }

    /// Returns the weapon inventory of `slot` mutably.
    ///
    /// `None` means no player is registered for the slot.
    pub fn inventory_mut(&mut self, slot: u8) -> Option<&mut Inventory> {
        let entity = players::entity_of(&mut self.world, slot)?;
        self.world
            .get_mut::<Inventory>(entity)
            .map(|inventory| inventory.into_inner())
    }

    /// Returns the weapon inventory of `slot`, or `None` if the slot is empty.
    pub fn inventory(&self, slot: u8) -> Option<&Inventory> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<Inventory>(entity)
    }

    /// Returns the authoritative health and armor of `slot`.
    ///
    /// Armor is a separate float and is not derived from health.
    pub fn player_health_armor(&self, slot: u8) -> Option<(f32, f32)> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        let health = self.world.get::<Health>(entity)?.0;
        let armor = self.world.get::<players::Armor>(entity)?.0;
        Some((health, armor))
    }

    /// Dead players neither fire nor can be hit.
    #[allow(clippy::collapsible_if)]
    pub fn set_alive(&mut self, slot: u8, alive: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            if self.world.get::<Alive>(entity).is_some_and(|value| value.0) == alive {
                if !alive {
                    if let Some(mut laser) = self
                        .world
                        .get_mut::<super::super::replication::FiringLaser>(entity)
                    {
                        laser.0 = false;
                    }
                }
                return;
            }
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
            if !alive {
                if let Some(mut laser) = self
                    .world
                    .get_mut::<super::super::replication::FiringLaser>(entity)
                {
                    laser.0 = false;
                }
            }
        }
    }
    /// Switches the player of `slot` between `pmove` walking and collision-free flight.
    pub fn set_noclip(&mut self, slot: u8, noclip: bool) {
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            if self
                .world
                .get::<players::Noclip>(entity)
                .is_some_and(|value| value.0)
                == noclip
            {
                if noclip
                    && let Some(mut laser) = self
                        .world
                        .get_mut::<super::super::replication::FiringLaser>(entity)
                {
                    laser.0 = false;
                }
                return;
            }
            let alive = self.world.get::<Alive>(entity).is_some_and(|value| value.0);
            let spectator = self
                .world
                .get::<players::TeamC>(entity)
                .is_some_and(|team| team.0.is_spectator());
            self.world.entity_mut(entity).insert((
                players::Noclip(noclip),
                Damageable(alive && !noclip && !spectator),
            ));
            players::refresh_noclip_players(&mut self.world);
            if noclip
                && let Some(mut laser) = self
                    .world
                    .get_mut::<super::super::replication::FiringLaser>(entity)
            {
                laser.0 = false;
            }
        }
    }
    /// Replaces the authoritative player pose and view angles for `slot`.
    ///
    /// Origin and velocity are written only for alive players. View angles are
    /// always updated, and the ECS hitbox is synchronized immediately for
    /// subsequent collision and teleport logic.
    pub fn set_player_motion(
        &mut self,
        slot: u8,
        origin: Vec3,
        velocity: Vec3,
        yaw: f32,
        pitch: f32,
    ) {
        self.bump_player_teleport_seq(slot);
        if let Some(entity) = players::entity_of(&mut self.world, slot) {
            let alive = self.world.get::<Alive>(entity).is_some_and(|alive| alive.0);
            if let Some(mut walker) = self.world.get_mut::<players::Walker>(entity) {
                walker.0.adopt_view_angles(ViewAngles::new(pitch, yaw, 0.0));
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

    /// Reports whether `slot` is configured for noclip free flight.
    pub fn noclip(&self, slot: u8) -> bool {
        players::roster_entity(&self.world, usize::from(slot))
            .and_then(|entity| self.world.get::<players::Noclip>(entity))
            .is_some_and(|n| n.0)
    }

    /// Removes and returns weapon events accumulated since the prior call.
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

    /// Slots of all registered players, in ascending engine-slot order.
    pub fn player_slots(&self) -> Vec<u8> {
        players::in_slot_order_ro(&self.world)
            .into_iter()
            .map(|(slot, _)| slot)
            .collect()
    }

    /// Returns the movement state and view of `slot`.
    ///
    /// The returned value is the authoritative `pmove` state held in the ECS
    /// player entity, including ground and touched entity information.
    pub fn player(&self, slot: u8) -> Option<&WalkPlayer> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<players::Walker>(entity).map(|w| &w.0)
    }

    /// What the last tick fed to and got back from `pmove` for `slot`.
    pub fn last_outcome(&self, slot: u8) -> Option<&TickOutcome> {
        let entity = players::roster_entity(&self.world, usize::from(slot))?;
        self.world.get::<players::LastTick>(entity)?.0.as_ref()
    }

    /// Runs one fixed tick of player movement, weapons, touches and movers.
    ///
    /// Walking players are processed in ascending slot order. Trigger touches
    /// happen during `pmove`, while the scheduled mover pass carries or crushes
    /// walking players afterward. The result is the first movement
    /// [`StepError`]; successful completion means no player step failed.
    pub fn tick_players(
        &mut self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        time_ms: i64,
    ) -> Result<(), StepError> {
        self.world.resource_mut::<Level>().set_time(time_ms);
        super::super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<TickPlayer>().0 = None;
        self.world.resource_mut::<players::Fault>().0 = None;
        {
            let mut run = self.world.resource_mut::<schedule::Run>();
            run.players = true;
            run.thinks = true;
            run.movers = true;
            run.timers = true;
            run.replication = true;
        }
        schedule::run(&mut self.world, Some(models), Some(collision));
        match self.world.resource_mut::<players::Fault>().0.take() {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// Reports player-touched entity IDs from an external `pmove` adapter.
    ///
    /// Negative IDs and IDs outside the lump range are ignored. Non-negative
    /// IDs identify stable mover lump numbers; walking into a solid button
    /// therefore invokes mover touch logic for that lump.
    pub fn player_touched(&mut self, entities: &[i32], time_ms: i64) {
        for &entity in entities {
            if let Ok(lump) = usize::try_from(entity) {
                movers::touched_by_player(&mut self.world, lump, time_ms);
            }
        }
    }

    /// Applies positive damage to `slot` through health and armor state.
    ///
    /// Returns `Some(true)` when the damage kills the player, `Some(false)`
    /// when it leaves the player alive or does no damage, and `None` when the
    /// slot is absent.
    pub fn apply_player_damage(&mut self, slot: usize, amount: f32) -> Option<bool> {
        let result =
            players::with_player_mut(&mut self.world, slot, |player| player.take_damage(amount));
        if result == Some(true)
            && let Some(entity) = players::roster_entity(&self.world, slot)
            && let Some(mut laser) = self
                .world
                .get_mut::<super::super::replication::FiringLaser>(entity)
        {
            laser.0 = false;
        }
        result
    }

    /// Applies caller-provided damage to a shootable mover with a `health` key.
    ///
    /// Returns whether the lump entity identifies a shootable door or button.
    /// Weapon simulation is separate; this method does not select a weapon or
    /// calculate splash, and `damage` is an integer for the mover API.
    pub fn damage_mover(&mut self, entity: usize, damage: i32, time_ms: i64) -> bool {
        movers::shoot(&mut self.world, entity, damage, time_ms)
    }

    /// Creates a standalone [`crate::movement::pmove::PmoveTouch`] adapter for the legacy movement loop.
    ///
    /// The returned adapter lets `pmove` touch this entity world at the same
    /// point as the scheduled player pass. It updates the supplied
    /// [`PmoveState`] and appends trigger/predicted events to the caller's
    /// event vector.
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
        super::super::replication::latch_epoch(&mut self.world);
        self.world.resource_mut::<TickPlayer>().0 = Some(PlayerPresence {
            state: *state,
            context: *context,
            slot: None,
        });
        self.world.resource_mut::<schedule::TouchFrame>().swept =
            logic::swept_bounds(state, context.previous_origin);
        self.world.resource_mut::<schedule::Run>().touch = true;
        self.world.resource_mut::<schedule::Run>().replication = true;
        schedule::run(&mut self.world, Some(models), None);
        if let Some(player) = schedule::take_player(&mut self.world) {
            *state = player.state;
        }
        schedule::take_predicted(&mut self.world, predicted);
    }

    /// Initializes sparse roster resources for callers that add players directly.
    ///
    /// This is also called as needed by `add_roster_player` and is retained as
    /// an explicit setup method for engine adapters.
    pub fn init_roster(&mut self) {
        players::init_resources(&mut self.world);
    }

    /// Returns living, non-noclip players in range with unobstructed solid line of sight.
    pub fn players_in_los_radius(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        origin: Vec3,
        radius: f32,
        team: Option<crate::combat::player::Team>,
    ) -> Vec<u8> {
        if !radius.is_finite() || radius < 0.0 {
            return Vec::new();
        }
        let spatial = MoverWorld::new(
            collision,
            models,
            &self.world.resource::<movers::MoverPoseCache>().poses,
        );
        players::slot_order(&self.world)
            .into_iter()
            .enumerate()
            .filter_map(|(slot, entity)| {
                let entity = entity?;
                if !self.world.get::<Alive>(entity).is_some_and(|alive| alive.0)
                    || self
                        .world
                        .get::<players::Noclip>(entity)
                        .is_some_and(|noclip| noclip.0)
                {
                    return None;
                }
                if team.is_some_and(|team| {
                    self.world
                        .get::<players::TeamC>(entity)
                        .is_none_or(|value| value.0 != team)
                }) {
                    return None;
                }
                let target = self.world.get::<players::Walker>(entity)?.0.state.origin;
                (origin.distance(target) <= radius
                    && spatial
                        .trace(
                            origin,
                            Vec3::ZERO,
                            Vec3::ZERO,
                            target,
                            crate::movement::pmove::CONTENTS_SOLID,
                        )
                        .fraction
                        >= 1.0)
                    .then_some(slot as u8)
            })
            .collect()
    }

    /// Temporary bomb compatibility wrapper over the generic spatial LOS query.
    #[doc(hidden)]
    pub fn players_near_bomb(
        &self,
        collision: &dyn PmoveWorld,
        models: &dyn BrushModels,
        team: i64,
        radius: f32,
    ) -> Vec<u8> {
        let Some(bomb) = self.bomb_objective.as_ref() else {
            return Vec::new();
        };
        let team = match team {
            0 => Some(crate::combat::player::Team::Alpha),
            1 => Some(crate::combat::player::Team::Beta),
            2 => Some(crate::combat::player::Team::Spectator),
            _ => return Vec::new(),
        };
        self.players_in_los_radius(
            collision,
            models,
            bomb.origin + Vec3::new(0.0, 0.0, 8.0),
            radius,
            team,
        )
    }
    /// Counts registered roster slots; sparse gaps are not counted.
    pub fn player_count(&self) -> usize {
        players::player_count(&self.world)
    }

    /// Adds a roster-only player on `team` and returns its stable slot.
    ///
    /// Roster insertion chooses the lowest unoccupied slot from 0 through 63.
    /// The new entry is alive only if the caller later updates its gametype
    /// state; Alpha and Beta entries created here start dead.
    ///
    /// # Panics
    ///
    /// Panics if all 64 player slots are occupied.
    pub fn add_roster_player(&mut self, team: crate::combat::player::Team) -> usize {
        let slot = players::add_roster_player(&mut self.world, team);
        schedule::warmup(&mut self.world);
        slot
    }

    /// Returns a copy of the public player view for `slot`.
    ///
    /// The inventory and stats are cloned, so presentation changes do not mutate
    /// ECS state. `None` means the slot has no registered player.
    pub fn get_player(&self, slot: usize) -> Option<PlayerView> {
        players::get_player(&self.world, slot)
    }

    /// Provides temporary mutable access to the public view of `slot`.
    ///
    /// The closure may update team, health, armor, pose, inventory or stats.
    /// Changes are written back to ECS components, including noclip and
    /// damageability derived from team and alive state. `None` means no slot.
    pub fn with_player_mut<R>(
        &mut self,
        slot: usize,
        f: impl FnOnce(&mut PlayerView) -> R,
    ) -> Option<R> {
        let entity = players::roster_entity(&self.world, slot);
        let result = players::with_player_mut(&mut self.world, slot, f);
        if let Some(entity) = entity {
            let alive = self.world.get::<Alive>(entity).is_some_and(|value| value.0);
            let noclip = self
                .world
                .get::<players::Noclip>(entity)
                .is_some_and(|value| value.0);
            let laser = crate::combat::WeaponId::Lasergun;
            let eligible = self
                .world
                .get::<weapons::WeaponCmd>(entity)
                .is_some_and(|command| command.0.fire)
                && self
                    .world
                    .get::<Inventory>(entity)
                    .is_some_and(|inventory| {
                        inventory.selected() == Some(laser)
                            && inventory.pending().is_none()
                            && matches!(
                                inventory.state(),
                                crate::combat::inventory::WeaponState::Ready
                                    | crate::combat::inventory::WeaponState::Firing
                            )
                            && inventory.has_ammo(laser)
                    });
            if (!alive || noclip || !eligible)
                && let Some(mut firing_laser) = self
                    .world
                    .get_mut::<super::super::replication::FiringLaser>(entity)
            {
                firing_laser.0 = false;
            }
        }
        result
    }

    /// Reports whether movement input is locked by the gametype.
    ///
    /// If roster resources are absent, this reports `false`.
    pub fn movement_locked(&self) -> bool {
        players::movement_locked(&self.world).unwrap_or(false)
    }

    /// Locks or unlocks player movement input for the ECS schedule.
    ///
    /// This changes the gametype-facing movement resource without changing
    /// player positions or noclip state.
    pub fn set_movement_locked(&mut self, locked: bool) {
        if !self.world.contains_resource::<players::MovementLock>() {
            self.init_roster();
        }
        players::set_movement_lock(&mut self.world, locked);
    }
    /// Publishes a complete set of free-form HUD values for `slot`.
    ///
    /// Values replace the slot's previous map; gametype code owns the key names.
    #[doc(hidden)]
    pub fn publish_hud(&mut self, slot: usize, values: BTreeMap<String, Value>) {
        self.hud_state.insert(slot, values);
    }

    /// Removes HUD values for every player slot.
    #[doc(hidden)]
    pub fn clear_hud(&mut self) {
        self.hud_state.clear();
    }

    /// Returns the HUD value map for `slot`, or `None` if it has no published values.
    #[doc(hidden)]
    pub fn hud(&self, slot: usize) -> Option<&BTreeMap<String, Value>> {
        self.hud_state.get(&slot)
    }
}
