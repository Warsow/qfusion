//! Item pickups placed in the world: touch, apply to the player, respawn.
//!
//! Pure state advanced by the caller with a level time in milliseconds, so it
//! stays deterministic at the fixed tick and can be turned into ECS components
//! (`Pickup`, `PickupState`) without changing the rules, which live in
//! [`apply_item`].
//!
//! Known differences from the legacy game: items are not dropped to the floor,
//! mega health respawns on a fixed timer instead of waiting for the owner's health
//! to decay, and dropped items, ammo packs and `_weak` ammo are not supported.

use std::collections::BTreeMap;

use qf_math::{Bounds, Vec3};

use qf_content::bsp::entities::Entity;

use super::inventory::Inventory;
use super::items::{ARMOR_GA_MAX, ARMOR_YA_MAX, ItemDef, ItemId, ItemKind, item_by_classname};
use super::player::{Player, START_HEALTH};

pub const ITEM_MINS: Vec3 = Vec3::new(-15.0, -15.0, -15.0);
pub const ITEM_MAXS: Vec3 = Vec3::new(15.0, 15.0, 31.0);
const PLAYER_MINS: Vec3 = Vec3::new(-16.0, -16.0, -24.0);
const PLAYER_MAXS: Vec3 = Vec3::new(16.0, 16.0, 40.0);
const MAX_HEALTH_IGNORING_LIMIT: f32 = 200.0;

pub fn item_bounds(origin: Vec3) -> Bounds {
    Bounds::at(origin, ITEM_MINS, ITEM_MAXS)
}

pub fn player_touch_bounds(origin: Vec3) -> Bounds {
    Bounds::at(origin, PLAYER_MINS, PLAYER_MAXS)
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PickupState {
    Available,
    RespawnAt(u64),
    Disabled,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Pickup {
    pub item: ItemId,
    pub origin: Vec3,
    /// Position of the entity in the map's entity lump.
    pub entity: usize,
    pub state: PickupState,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PickupEvent {
    PickedUp {
        /// Standalone [Pickups] uses a slice index; ECS uses a map lump index.
        pickup: usize,
        item: ItemId,
        player: usize,
    },
    Respawned {
        /// Standalone [Pickups] uses a slice index; ECS uses a map lump index.
        pickup: usize,
        item: ItemId,
    },
}

#[derive(Clone, Debug, Default)]
pub struct Pickups {
    items: Vec<Pickup>,
}

impl Pickups {
    /// Instantiates the item entities of a map entity lump. Returns the number of
    /// item-like classnames that are not supported, by classname.
    pub fn from_entities(lump: &[Entity]) -> (Self, BTreeMap<String, usize>) {
        let mut items = Vec::new();
        let mut unsupported = BTreeMap::new();
        for (entity, ent) in lump.iter().enumerate() {
            let Some(classname) = ent.get("classname") else {
                continue;
            };
            let lower = classname.to_ascii_lowercase();
            match item_by_classname(&lower) {
                Some(item) => items.push(Pickup {
                    item,
                    origin: ent
                        .get("origin")
                        .and_then(Vec3::parse)
                        .unwrap_or(Vec3::ZERO),
                    entity,
                    state: PickupState::Available,
                }),
                None if is_item_classname(&lower) => *unsupported.entry(lower).or_default() += 1,
                None => {}
            }
        }
        (Self { items }, unsupported)
    }

    pub fn all(&self) -> &[Pickup] {
        &self.items
    }

    pub fn get(&self, index: usize) -> Option<&Pickup> {
        self.items.get(index)
    }

    /// Makes pickups whose respawn time has come available again.
    pub fn update(&mut self, now_ms: u64) -> Vec<PickupEvent> {
        self.items
            .iter_mut()
            .enumerate()
            .filter_map(|(index, pickup)| {
                respawn_if_due(&mut pickup.state, index, pickup.item, now_ms)
            })
            .collect()
    }
    /// Touch pass for one player: every available item overlapping the player is
    /// applied and, when taken, starts its respawn timer. Items are visited in
    /// lump order.
    pub fn touch(
        &mut self,
        now_ms: u64,
        player_id: usize,
        player: &mut Player,
    ) -> Vec<PickupEvent> {
        let mut events = Vec::new();
        if !player.alive {
            return events;
        }
        let player_bounds = player_touch_bounds(player.origin);
        for (index, pickup) in self.items.iter_mut().enumerate() {
            if pickup.state != PickupState::Available {
                continue;
            }
            let item_bounds = item_bounds(pickup.origin);
            if !player_bounds.intersects(&item_bounds) {
                continue;
            }
            let def = pickup.item.def();
            if apply_item(player, def) {
                pickup.state = PickupState::RespawnAt(now_ms + u64::from(def.respawn_ms));
                events.push(PickupEvent::PickedUp {
                    pickup: index,
                    item: pickup.item,
                    player: player_id,
                });
            }
        }
        events
    }
}

pub fn is_item_classname(classname: &str) -> bool {
    ["weapon_", "ammo_", "item_"]
        .iter()
        .any(|prefix| classname.starts_with(prefix))
}

/// Armor tier ceiling for the current armor (`GS_Armor_TagForCount`).
fn armor_tier_max(armor: f32) -> f32 {
    let count = armor.floor();
    if count > ARMOR_YA_MAX as f32 {
        150.0
    } else if count > ARMOR_GA_MAX as f32 {
        ARMOR_YA_MAX as f32
    } else if count > 0.0 {
        ARMOR_GA_MAX as f32
    } else {
        0.0
    }
}

/// Advances one pickup state and reports a respawn when its timer has elapsed.
///
/// The event's `pickup` field is a caller-defined entity index: standalone
/// [`Pickups`] uses its pickup slice index, while ECS callers use the map entity
/// lump index.
pub fn respawn_if_due(
    state: &mut PickupState,
    entity: usize,
    item: ItemId,
    now_ms: u64,
) -> Option<PickupEvent> {
    let PickupState::RespawnAt(at) = *state else {
        return None;
    };
    if now_ms < at {
        return None;
    }
    *state = PickupState::Available;
    Some(PickupEvent::Respawned {
        pickup: entity,
        item,
    })
}

/// Applies an item to individual player components; returns false when the
/// player gains nothing, in which case the item stays in the world.
pub fn apply_item_parts(
    health: &mut f32,
    armor: &mut f32,
    inventory: &mut Inventory,
    stats: &mut BTreeMap<String, i64>,
    def: &ItemDef,
) -> bool {
    let _ = stats;
    match def.kind {
        ItemKind::Weapon(weapon) => inventory.pickup_weapon(weapon),
        ItemKind::Ammo(weapon) => inventory.add_ammo(weapon, weapon.def().ammo_pickup),
        ItemKind::Armor => {
            let pickup_max = def.max as f32;
            if *armor >= pickup_max {
                return false;
            }
            let tier_max = armor_tier_max(*armor);
            let ceiling = if tier_max == 0.0 {
                pickup_max
            } else {
                tier_max.max(pickup_max)
            };
            let new = (*armor + def.quantity as f32).min(ceiling);
            if new <= *armor {
                return false;
            }
            *armor = new;
            true
        }
        ItemKind::Health { ignore_max } => {
            if !ignore_max && *health >= START_HEALTH {
                return false;
            }
            let limit = if ignore_max {
                MAX_HEALTH_IGNORING_LIMIT
            } else {
                START_HEALTH
            };
            *health = (*health + def.quantity as f32).min(limit);
            true
        }
        ItemKind::Powerup(powerup) => {
            inventory.add_powerup(powerup, def.quantity + 1);
            true
        }
    }
}

/// Applies an item to the player; returns false when the player gains nothing,
/// in which case the item stays in the world (`G_PickupItem`).
pub fn apply_item(player: &mut Player, def: &ItemDef) -> bool {
    apply_item_parts(
        &mut player.health,
        &mut player.armor,
        &mut player.inventory,
        &mut player.stats,
        def,
    )
}
#[cfg(test)]
mod tests {
    use super::*;
    use crate::combat::player::Team;
    use crate::combat::weapons::WeaponId;

    fn ent(pairs: &[(&str, &str)]) -> Entity {
        Entity {
            properties: pairs
                .iter()
                .map(|(k, v)| ((*k).to_owned(), (*v).to_owned()))
                .collect(),
        }
    }

    fn player_at(origin: Vec3) -> Player {
        let mut player = Player::new(Team::Alpha);
        player.alive = true;
        player.health = 100.0;
        player.origin = origin;
        player
    }

    fn lump() -> Vec<Entity> {
        vec![
            ent(&[("classname", "worldspawn")]),
            ent(&[("classname", "weapon_rocketlauncher"), ("origin", "0 0 0")]),
            ent(&[("classname", "item_armor_ya"), ("origin", "500 0 0")]),
            ent(&[
                ("classname", "ammo_rocketlauncher_weak"),
                ("origin", "0 0 0"),
            ]),
            ent(&[("classname", "item_ammopack")]),
        ]
    }

    #[test]
    fn spawns_items_and_reports_unsupported() {
        let (pickups, unsupported) = Pickups::from_entities(&lump());
        assert_eq!(pickups.all().len(), 2);
        assert_eq!(pickups.all()[0].entity, 1);
        assert_eq!(unsupported.len(), 2);
        assert_eq!(unsupported["item_ammopack"], 1);
    }

    #[test]
    fn touch_collects_and_respawns() {
        let (mut pickups, _) = Pickups::from_entities(&lump());
        let mut player = player_at(Vec3::new(10.0, 0.0, 24.0));
        let events = pickups.touch(1_000, 0, &mut player);
        assert_eq!(events.len(), 1);
        assert!(player.inventory.owns(WeaponId::RocketLauncher));
        assert_eq!(player.inventory.ammo(WeaponId::RocketLauncher), 10);
        assert_eq!(pickups.all()[0].state, PickupState::RespawnAt(6_000));

        assert!(pickups.touch(1_008, 0, &mut player).is_empty(), "taken");
        assert!(pickups.update(5_999).is_empty());
        let events = pickups.update(6_000);
        assert!(matches!(
            events[..],
            [PickupEvent::Respawned { pickup: 0, .. }]
        ));
        assert_eq!(pickups.all()[0].state, PickupState::Available);
    }

    #[test]
    fn far_or_dead_players_collect_nothing() {
        let (mut pickups, _) = Pickups::from_entities(&lump());
        let mut far = player_at(Vec3::new(100.0, 0.0, 24.0));
        assert!(pickups.touch(0, 0, &mut far).is_empty());
        let mut dead = player_at(Vec3::new(0.0, 0.0, 24.0));
        dead.alive = false;
        assert!(pickups.touch(0, 0, &mut dead).is_empty());
    }

    #[test]
    fn full_players_leave_items_in_the_world() {
        let (mut pickups, _) = Pickups::from_entities(&lump());
        let mut player = player_at(Vec3::new(0.0, 0.0, 24.0));
        player.inventory.give_weapon(WeaponId::RocketLauncher, 10);
        assert!(pickups.touch(0, 0, &mut player).is_empty());
        assert_eq!(pickups.all()[0].state, PickupState::Available);
    }

    #[test]
    fn armor_follows_legacy_tiers() {
        let ya = item_by_classname("item_armor_ya").unwrap().def();
        let ga = item_by_classname("item_armor_ga").unwrap().def();
        let shard = item_by_classname("item_armor_shard").unwrap().def();
        let mut player = player_at(Vec3::ZERO);
        assert!(apply_item(&mut player, ya));
        assert_eq!(player.armor, 75.0);
        assert!(apply_item(&mut player, ya));
        assert_eq!(player.armor, 125.0, "capped at the yellow ceiling");
        assert!(!apply_item(&mut player, ya));
        assert!(!apply_item(&mut player, ga), "green is capped at 100");
        assert!(apply_item(&mut player, shard));
        assert_eq!(player.armor, 130.0);
    }

    #[test]
    fn health_respects_limits() {
        let medium = item_by_classname("item_health_medium").unwrap().def();
        let small = item_by_classname("item_health_small").unwrap().def();
        let mega = item_by_classname("item_health_mega").unwrap().def();
        let mut player = player_at(Vec3::ZERO);
        player.health = 90.0;
        assert!(apply_item(&mut player, medium));
        assert_eq!(player.health, 100.0);
        assert!(!apply_item(&mut player, medium));
        assert!(apply_item(&mut player, small));
        assert_eq!(player.health, 105.0);
        assert!(apply_item(&mut player, mega));
        assert_eq!(player.health, 200.0);
    }

    #[test]
    fn powerups_add_seconds() {
        let quad = item_by_classname("item_quad").unwrap().def();
        let mut player = player_at(Vec3::ZERO);
        assert!(apply_item(&mut player, quad));
        assert_eq!(
            player
                .inventory
                .powerup_seconds(crate::combat::items::Powerup::Quad),
            31
        );
    }
    #[test]
    fn touch_bounds_cover_item_and_player_origins() {
        let item = item_bounds(Vec3::new(10.0, 20.0, 30.0));
        assert!(item.intersects(&player_touch_bounds(Vec3::new(10.0, 20.0, 30.0))));
        assert!(!item.intersects(&player_touch_bounds(Vec3::new(100.0, 20.0, 30.0))));
    }

    #[test]
    fn apply_item_parts_updates_individual_components() {
        let mut health = 90.0;
        let mut armor = 0.0;
        let mut inventory = Inventory::default();
        let mut stats = BTreeMap::from([("score".to_owned(), 7)]);

        assert!(apply_item_parts(
            &mut health,
            &mut armor,
            &mut inventory,
            &mut stats,
            item_by_classname("item_health_medium").unwrap().def(),
        ));
        assert_eq!(health, 100.0);

        assert!(apply_item_parts(
            &mut health,
            &mut armor,
            &mut inventory,
            &mut stats,
            item_by_classname("item_armor_ya").unwrap().def(),
        ));
        assert_eq!(armor, 75.0);

        assert!(apply_item_parts(
            &mut health,
            &mut armor,
            &mut inventory,
            &mut stats,
            item_by_classname("weapon_rocketlauncher").unwrap().def(),
        ));
        assert!(inventory.owns(WeaponId::RocketLauncher));
        assert_eq!(stats["score"], 7);
    }

    #[test]
    fn respawn_state_transitions_at_the_due_time() {
        let item = item_by_classname("weapon_rocketlauncher").unwrap();
        let mut state = PickupState::RespawnAt(100);
        assert_eq!(respawn_if_due(&mut state, 7, item, 99), None);
        assert_eq!(state, PickupState::RespawnAt(100));
        assert_eq!(
            respawn_if_due(&mut state, 7, item, 100),
            Some(PickupEvent::Respawned { pickup: 7, item })
        );
        assert_eq!(state, PickupState::Available);
        assert_eq!(respawn_if_due(&mut state, 7, item, 100), None);
    }
}
