//! Gametype player roster stored in a `bevy_ecs` world.
//!
//! One entity per player slot owns the player's authoritative state. Scripts and the
//! host reach it only through [`Roster`], so no Bevy type or query order is observable.

use std::collections::BTreeMap;

use bevy_ecs::prelude::*;
use qf_math::{Vec3, ViewAngles};

use super::components::Slot;
use super::players::{Armor, Cmd, Health, LastTick, Noclip, PlayerStats, TeamC, Walker};
use super::weapons::{Alive, WeaponCmd};
use crate::combat::inventory::Inventory;
use crate::combat::player::{Player, Team};
use crate::movement::player::NoclipPlayer;
use crate::movement::walk::WalkPlayer;
use crate::value::Value;

/// `set_movement_locked`: whether player movement input is frozen by the gametype.
#[derive(Resource, Debug)]
struct MovementLock(bool);

/// Per-tick published HUD values, by slot.
#[derive(Resource, Debug, Default)]
struct HudState(BTreeMap<usize, BTreeMap<String, Value>>);

/// Slot -> entity, dense and stable.
#[derive(Resource, Debug, Default)]
struct SlotIndex(Vec<Entity>);

/// The gametype's component-backed view of the players in the shared entity world.
#[derive(Debug)]
pub struct Roster<'w> {
    world: &'w mut World,
}

fn default_walker() -> Walker {
    Walker(WalkPlayer::from_noclip(&NoclipPlayer {
        position: Vec3::ZERO,
        view_angles: ViewAngles::ZERO,
    }))
}

impl<'w> Roster<'w> {
    /// Registers the roster resources in `world` once. Movement starts locked until the
    /// script opens the round.
    pub(crate) fn init(world: &mut World) {
        world.insert_resource(MovementLock(true));
        world.insert_resource(HudState::default());
        world.insert_resource(SlotIndex::default());
    }

    pub(crate) fn new(world: &'w mut World) -> Self {
        Self { world }
    }

    pub fn len(&self) -> usize {
        self.world.resource::<SlotIndex>().0.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Adds a player and returns its slot.
    pub fn add(&mut self, team: Team) -> usize {
        let slot = u8::try_from(self.len()).expect("maximum player slot count exceeded");
        let existing = self
            .world
            .query::<(Entity, &Slot)>()
            .iter(self.world)
            .find_map(|(entity, value)| (value.0 == slot).then_some(entity));
        let entity = match existing {
            Some(entity) => {
                let mut player = self.world.entity_mut(entity);
                let missing_walker = !player.contains::<Walker>();
                player.insert((
                    TeamC(team),
                    Alive(false),
                    Health(0.0),
                    Armor(0.0),
                    Inventory::default(),
                    PlayerStats::default(),
                ));
                if missing_walker {
                    player.insert(default_walker());
                }
                if !player.contains::<Cmd>() {
                    player.insert(Cmd::default());
                }
                if team.is_spectator() {
                    player.insert(Noclip(true));
                } else if !player.contains::<Noclip>() {
                    player.insert(Noclip::default());
                }
                if !player.contains::<LastTick>() {
                    player.insert(LastTick::default());
                }
                if !player.contains::<WeaponCmd>() {
                    player.insert(WeaponCmd::default());
                }
                entity
            }
            None => self
                .world
                .spawn((
                    Slot(slot),
                    TeamC(team),
                    Alive(false),
                    Health(0.0),
                    Armor(0.0),
                    default_walker(),
                    Cmd::default(),
                    Noclip(team.is_spectator()),
                    LastTick::default(),
                    Inventory::default(),
                    PlayerStats::default(),
                    WeaponCmd::default(),
                ))
                .id(),
        };
        self.world.resource_mut::<SlotIndex>().0.push(entity);
        usize::from(slot)
    }

    fn entity(&self, slot: usize) -> Option<Entity> {
        self.world.resource::<SlotIndex>().0.get(slot).copied()
    }

    fn snapshot(&self, slot: usize) -> Option<Player> {
        let entity = self.entity(slot)?;
        let walker = &self.world.get::<Walker>(entity)?.0;
        Some(Player {
            team: self.world.get::<TeamC>(entity)?.0,
            alive: self.world.get::<Alive>(entity)?.0,
            health: self.world.get::<Health>(entity)?.0,
            armor: self.world.get::<Armor>(entity)?.0,
            origin: walker.state.origin,
            velocity: walker.state.velocity,
            yaw: walker.view_angles.yaw,
            pitch: walker.view_angles.pitch,
            inventory: self.world.get::<Inventory>(entity)?.clone(),
            stats: self.world.get::<PlayerStats>(entity)?.0.clone(),
        })
    }

    /// Reconstructs the public player snapshot from its authoritative components.
    pub fn get(self, slot: usize) -> Option<Player> {
        self.snapshot(slot)
    }

    /// Mutates a temporary public value, then writes every field back to ECS together.
    pub fn with_player_mut<R>(self, slot: usize, f: impl FnOnce(&mut Player) -> R) -> Option<R> {
        let entity = self.entity(slot)?;
        let mut player = self.snapshot(slot)?;
        let previous_team = player.team;
        let result = f(&mut player);
        if player.team.is_spectator() {
            player.alive = false;
        }
        let mut entity = self.world.entity_mut(entity);
        if player.team.is_spectator() {
            entity.insert(Noclip(true));
        } else if previous_team.is_spectator() {
            entity.insert(Noclip(false));
        }
        entity.insert((
            TeamC(player.team),
            Alive(player.alive),
            Health(player.health),
            Armor(player.armor),
            player.inventory,
            PlayerStats(player.stats),
        ));
        if let Some(mut walker) = entity.get_mut::<Walker>() {
            walker.0.state.origin = player.origin;
            walker.0.state.velocity = player.velocity;
            walker.0.view_angles = ViewAngles::new(player.pitch, player.yaw, 0.0);
        }
        Some(result)
    }

    pub fn movement_locked(&self) -> bool {
        self.world.resource::<MovementLock>().0
    }

    pub fn publish_hud(&mut self, slot: usize, values: BTreeMap<String, Value>) {
        self.world.resource_mut::<HudState>().0.insert(slot, values);
    }

    pub fn clear_hud(&mut self) {
        self.world.resource_mut::<HudState>().0.clear();
    }

    pub fn hud(self, slot: usize) -> Option<&'w BTreeMap<String, Value>> {
        let world: &'w World = self.world;
        world.resource::<HudState>().0.get(&slot)
    }

    pub fn set_movement_locked(&mut self, locked: bool) {
        self.world.resource_mut::<MovementLock>().0 = locked;
    }
}

pub(super) fn movement_locked(world: &World) -> Option<bool> {
    world.get_resource::<MovementLock>().map(|lock| lock.0)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn world() -> World {
        let mut world = World::new();
        Roster::init(&mut world);
        world
    }

    #[test]
    fn slots_are_dense_and_stable() {
        let mut world = world();
        assert!(Roster::new(&mut world).is_empty());
        assert_eq!(Roster::new(&mut world).add(Team::Alpha), 0);
        assert_eq!(Roster::new(&mut world).add(Team::Beta), 1);
        Roster::new(&mut world)
            .with_player_mut(0, |player| player.health = 42.0)
            .unwrap();
        assert_eq!(Roster::new(&mut world).len(), 2);
        assert_eq!(Roster::new(&mut world).get(0).unwrap().health, 42.0);
        assert_eq!(Roster::new(&mut world).get(1).unwrap().team, Team::Beta);
        assert!(Roster::new(&mut world).get(2).is_none());
    }

    #[test]
    fn spectator_team_updates_noclip_and_alive() {
        let mut world = world();
        assert_eq!(Roster::new(&mut world).add(Team::Spectator), 0);
        let mut query = world.query::<(&TeamC, &Noclip, &Alive)>();
        let (team, noclip, alive) = query.iter(&world).next().unwrap();
        assert_eq!(team.0, Team::Spectator);
        assert!(noclip.0);
        assert!(!alive.0);
        Roster::new(&mut world)
            .with_player_mut(0, |player| player.team = Team::Alpha)
            .unwrap();
        let mut query = world.query::<(&TeamC, &Noclip)>();
        let (team, noclip) = query.iter(&world).next().unwrap();
        assert_eq!(team.0, Team::Alpha);
        assert!(!noclip.0);
        let entity = world.resource::<SlotIndex>().0[0];
        world.entity_mut(entity).insert(Noclip(true));
        Roster::new(&mut world)
            .with_player_mut(0, |player| player.team = Team::Beta)
            .unwrap();
        assert!(world.get::<Noclip>(entity).unwrap().0);
        Roster::new(&mut world)
            .with_player_mut(0, |player| {
                player.team = Team::Spectator;
                player.alive = true;
            })
            .unwrap();
        assert!(world.get::<Noclip>(entity).unwrap().0);
        assert!(!world.get::<Alive>(entity).unwrap().0);
        Roster::new(&mut world)
            .with_player_mut(0, |player| player.team = Team::Beta)
            .unwrap();
        assert!(!world.get::<Noclip>(entity).unwrap().0);
    }

    #[test]
    fn movement_starts_locked() {
        let mut world = world();
        assert!(Roster::new(&mut world).movement_locked());
        Roster::new(&mut world).set_movement_locked(false);
        assert!(!Roster::new(&mut world).movement_locked());
    }
}
