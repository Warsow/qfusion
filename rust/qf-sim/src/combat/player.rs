use std::collections::BTreeMap;

use qf_math::{Angles, Vec3};

use super::inventory::Inventory;

/// Armor absorbs this fraction of incoming damage and degrades by the same amount
/// (`ARMOR_PROTECTION`/`ARMOR_DEGRADATION` in gs_public.h).
pub const ARMOR_FRACTION: f32 = 0.66;
pub const START_HEALTH: f32 = 100.0;
pub const START_ARMOR: f32 = 100.0;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DamageCause {
    Weapon,
    Blast,
    Trigger,
    Crush,
    Telefrag,
    World,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DamageRequest {
    pub victim: usize,
    pub attacker: Option<usize>,
    pub amount: f32,
    pub cause: DamageCause,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DamageOutcome {
    pub health: f32,
    pub armor: f32,
    pub alive: bool,
    pub died: bool,
}

/// Pure armor/health damage math. ECS owns the values; this function never
/// mutates ECS or calls a rules script.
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

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Team {
    Alpha,
    Beta,
    Spectator,
}

impl Team {
    pub fn other(self) -> Self {
        match self {
            Self::Alpha => Self::Beta,
            Self::Beta => Self::Alpha,
            Self::Spectator => Self::Spectator,
        }
    }

    pub fn index(self) -> usize {
        match self {
            Self::Alpha => 0,
            Self::Beta => 1,
            Self::Spectator => 2,
        }
    }

    pub fn from_index(index: i64) -> Option<Self> {
        match index {
            0 => Some(Self::Alpha),
            1 => Some(Self::Beta),
            2 => Some(Self::Spectator),
            _ => None,
        }
    }
    pub fn is_spectator(self) -> bool {
        matches!(self, Self::Spectator)
    }

    pub fn is_playing(self) -> bool {
        !self.is_spectator()
    }
}

/// Engine-owned player state. Which rules apply to it (rounds, roles, scoring) is up
/// to the gametype script; the weapon inventory is state only, firing is not simulated
/// by this struct.
#[derive(Clone, Debug)]
pub struct Player {
    pub team: Team,
    pub alive: bool,
    pub health: f32,
    pub armor: f32,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub yaw: f32,
    pub pitch: f32,
    pub inventory: Inventory,
    /// Free-form per-player counters and flags owned by the gametype script.
    pub stats: BTreeMap<String, i64>,
}

impl Player {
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

    pub fn give_inventory(&mut self) {
        self.health = START_HEALTH;
        self.armor = START_ARMOR;
    }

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
