//! Player damage, teams, and engine-owned state.
//!
//! The types here perform only the combat portions of a player record.  Round
//! roles, scoring, respawn policy, and gametype-specific rules remain outside
//! this module.  Armor and health are f32 values in game units; all player
//! positions and velocities use [`qf_math::Vec3`] game coordinates.

use std::collections::BTreeMap;

use qf_math::{Angles, Vec3};

use super::inventory::Inventory;

/// Armor absorbs this fraction of incoming damage and degrades by the same amount
/// (`ARMOR_PROTECTION`/`ARMOR_DEGRADATION` in gs_public.h).
pub const ARMOR_FRACTION: f32 = 0.66;

/// Health assigned by [`Player::give_inventory`] for a freshly supplied loadout.
pub const START_HEALTH: f32 = 100.0;

/// Armor assigned by [`Player::give_inventory`] for a freshly supplied loadout.
pub const START_ARMOR: f32 = 100.0;

/// Classification supplied with an engine damage request.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DamageCause {
    /// Direct or instant weapon damage.
    Weapon,
    /// Blast, splash, or impact damage.
    Blast,
    /// Damage initiated by a map trigger or scripted trigger system.
    Trigger,
    /// Damage from being crushed or caught by moving geometry.
    Crush,
    /// Telefrag or equivalent occupant collision.
    Telefrag,
    /// Falling, world hazards, or another non-player source.
    World,
}

/// A complete description of damage to apply to one player.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DamageRequest {
    /// Entity-slot index of the victim.
    pub victim: usize,
    /// Entity-slot index of the attacker, if the damage has a player or entity source.
    pub attacker: Option<usize>,
    /// Requested damage amount before armor reduction.
    pub amount: f32,
    /// The kind of source that generated the damage.
    pub cause: DamageCause,
}

/// Result of the pure armor and health calculation.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DamageOutcome {
    /// Remaining health after clamping to zero.
    pub health: f32,
    /// Remaining armor after the armor-save reduction.
    pub armor: f32,
    /// Whether the target remains alive.
    pub alive: bool,
    /// Whether this particular call changed the target from alive to dead.
    pub died: bool,
}

/// Applies armor and health damage without mutating a player or any ECS state.
///
/// Positive damage consumes armor at 66% of the incoming amount, and armor
/// degrades at the same 66% fraction.  Remaining damage reaches health.
/// Armor save cannot exceed the armor available or the incoming damage.
/// Dead targets and non-positive damage are unchanged.
///
/// Health and armor are clamped to zero.  The result reports `died` only when
/// an alive target reaches zero health in this call.
pub fn apply_damage_amount(alive: bool, health: f32, armor: f32, damage: f32) -> DamageOutcome {
    if !alive || damage <= 0.0 {
        return DamageOutcome {
            health,
            armor,
            alive,
            died: false,
        };
    }
    let max_save = damage.min(armor / ARMOR_FRACTION);
    let save = max_save * ARMOR_FRACTION;
    let armor = (armor - save).max(0.0);
    let health = (health - (damage - save)).max(0.0);
    let died = health <= 0.0;
    DamageOutcome {
        health,
        armor,
        alive: !died,
        died,
    }
}

/// The two combat teams and the spectator pseudo-team.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Team {
    /// The first combat team.
    Alpha,
    /// The opposing combat team.
    Beta,
    /// A non-playing spectator team.
    Spectator,
}

impl Team {
    /// Returns the opposing combat team.
    ///
    /// [`Team::Spectator`] has no opponent and therefore remains unchanged.
    pub fn other(self) -> Self {
        match self {
            Self::Alpha => Self::Beta,
            Self::Beta => Self::Alpha,
            Self::Spectator => Self::Spectator,
        }
    }

    /// Returns the stable team index: Alpha is 0, Beta is 1, and Spectator is 2.
    pub fn index(self) -> usize {
        match self {
            Self::Alpha => 0,
            Self::Beta => 1,
            Self::Spectator => 2,
        }
    }

    /// Converts a team index back to a team.
    ///
    /// Only indices 0, 1, and 2 are recognized.
    pub fn from_index(index: i64) -> Option<Self> {
        match index {
            0 => Some(Self::Alpha),
            1 => Some(Self::Beta),
            2 => Some(Self::Spectator),
            _ => None,
        }
    }

    /// Returns whether this team represents a spectator rather than a combatant.
    pub fn is_spectator(self) -> bool {
        matches!(self, Self::Spectator)
    }

    /// Returns whether this team is eligible to participate in combat.
    pub fn is_playing(self) -> bool {
        !self.is_spectator()
    }
}

/// Engine-owned player state. Which rules apply to it (rounds, roles, scoring) is up
/// to the gametype script; the weapon inventory is state only, firing is not simulated
/// by this struct.
#[derive(Clone, Debug)]
pub struct Player {
    /// Current team; spectator is a distinct non-playing team.
    pub team: Team,
    /// Whether the player is currently alive.
    pub alive: bool,
    /// Remaining health.  `0.0` is dead, and positive values are possible above normal limits for ignore-max items.
    pub health: f32,
    /// Remaining armor.  Armor is consumed by [`apply_damage_amount`].
    pub armor: f32,
    /// Current world origin in game units.
    pub origin: Vec3,
    /// Current world velocity in game units per second.
    pub velocity: Vec3,
    /// Horizontal view angle held in engine angle units.
    pub yaw: f32,
    /// Vertical view angle held in engine angle units.
    pub pitch: f32,
    /// Weapon, ammo, switching, and powerup state.
    pub inventory: Inventory,
    /// Free-form per-player counters and flags owned by the gametype script.
    pub stats: BTreeMap<String, i64>,
}

impl Player {
    /// Creates a player with the spectator-independent defaults.
    ///
    /// New players start at the origin with zero health and armor and are dead;
    /// [`Player::give_inventory`] supplies the standard starting health and armor.
    pub fn new(team: Team) -> Self {
        Self {
            team,
            alive: false,
            health: 0.0,
            armor: 0.0,
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            yaw: 0.0,
            pitch: 0.0,
            inventory: Inventory::default(),
            stats: BTreeMap::new(),
        }
    }

    /// Resets health and armor to [`START_HEALTH`] and [`START_ARMOR`].
    ///
    /// This does not change `alive`, clear the inventory, move the player, or
    /// touch the gametype-owned [`Player::stats`] map.
    pub fn give_inventory(&mut self) {
        self.health = START_HEALTH;
        self.armor = START_ARMOR;
    }

    /// Returns the normalized forward view vector derived from `pitch` and `yaw`.
    pub fn forward(&self) -> Vec3 {
        Angles::new(self.pitch, self.yaw, 0.0).to_vectors().forward
    }

    /// Applies damage through armor and returns `true` if the player died.
    pub fn take_damage(&mut self, damage: f32) -> bool {
        let outcome = apply_damage_amount(self.alive, self.health, self.armor, damage);
        self.health = outcome.health;
        self.armor = outcome.armor;
        self.alive = outcome.alive;
        outcome.died
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn armor_absorbs_two_thirds_and_degrades() {
        let mut player = Player::new(Team::Alpha);
        player.alive = true;
        player.give_inventory();
        assert!(!player.take_damage(30.0));
        assert!((player.health - (100.0 - 30.0 * 0.34)).abs() < 1e-3);
        assert!((player.armor - (100.0 - 30.0 * 0.66)).abs() < 1e-3);
    }

    #[test]
    fn empty_armor_passes_damage_through() {
        let mut player = Player::new(Team::Beta);
        player.alive = true;
        player.health = 50.0;
        assert!(player.take_damage(50.0));
        assert!(!player.alive);
        assert_eq!(player.health, 0.0);
    }

    #[test]
    fn dead_players_take_no_damage() {
        let mut player = Player::new(Team::Beta);
        assert!(!player.take_damage(500.0));
    }

    #[test]
    fn spectator_team_metadata() {
        assert_eq!(Team::Alpha.index(), 0);
        assert_eq!(Team::Beta.index(), 1);
        assert_eq!(Team::Spectator.index(), 2);
        assert_eq!(Team::from_index(0), Some(Team::Alpha));
        assert_eq!(Team::from_index(1), Some(Team::Beta));
        assert_eq!(Team::from_index(2), Some(Team::Spectator));
        assert_eq!(Team::from_index(3), None);
        assert!(Team::Spectator.is_spectator());
        assert!(!Team::Spectator.is_playing());
        assert!(Team::Alpha.is_playing());
        assert_eq!(Team::Spectator.other(), Team::Spectator);
    }
    #[test]
    fn forward_follows_yaw_and_pitch() {
        let mut player = Player::new(Team::Alpha);
        player.yaw = 90.0;
        let forward = player.forward();
        assert!(forward[0].abs() < 1e-5 && (forward[1] - 1.0).abs() < 1e-5);
        player.pitch = 90.0;
        assert!((player.forward()[2] + 1.0).abs() < 1e-5);
    }
}
