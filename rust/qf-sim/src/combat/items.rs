//! Item definitions: pure data, no state and no logic.
//!
//! Values follow `source/common/facilities/gs_items.cpp` and the default respawn
//! times of `g_gametypes.cpp`. Weapons have a single ammo type, so ammo items map
//! one to one onto weapons and the legacy `_weak` ammo and ammo packs are not ported.
//!
//! # Runnable example
//!
//! ```
//! use qf_sim::combat::items::item_by_classname;
//!
//! let rocket = item_by_classname("weapon_RocketLauncher").unwrap();
//! assert_eq!(rocket.def().name, "Rocket Launcher");
//! assert_eq!(rocket.def().amount(), 10);
//! assert_eq!(rocket.def().respawn_ms, 5_000);
//! ```

use super::weapons::WeaponId;

/// Timed powerup types tracked in a player's inventory.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Powerup {
    /// Legacy quad-damage powerup.
    Quad,
    /// Legacy WarShell defense powerup.
    Warshell,
    /// Legacy regeneration powerup.
    Regen,
}

/// Number of powerup slots in [`crate::combat::inventory::Inventory`].
pub const POWERUP_COUNT: usize = 3;

impl Powerup {
    /// Returns this powerup's fixed-array index.
    pub fn index(self) -> usize {
        self as usize
    }
}

/// Effect category and associated weapon or timed powerup for an item.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ItemKind {
    /// Gives ownership of the associated weapon.
    Weapon(
        /// Weapon granted or represented by this item.
        WeaponId,
    ),
    /// Gives the associated weapon's normal pickup ammunition amount.
    Ammo(
        /// Weapon for which ammunition is granted.
        WeaponId,
    ),
    /// Adds armor subject to the armor-tier ceilings.
    Armor,
    /// Adds health.
    Health {
        /// Whether health may rise above the normal 100-health ceiling.
        ignore_max: bool,
    },
    /// Adds seconds to the associated timed powerup.
    Powerup(
        /// Timed powerup granted by this item.
        Powerup,
    ),
}

/// Zero-based index into [`ITEM_DEFS`].
///
/// Constructed indices are expected to come from [`item_by_classname`] or the
/// table itself; [`ItemId::def`] indexes the table directly.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct ItemId(
    /// The fixed item-table index.
    pub usize,
);

impl ItemId {
    /// Returns the immutable definition for this item index.
    ///
    /// An out-of-range value is not validated and can panic while indexing
    /// [`ITEM_DEFS`].
    pub fn def(self) -> &'static ItemDef {
        &ITEM_DEFS[self.0]
    }
}

/// Immutable description of one map item.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct ItemDef {
    /// Entity classname used for map lookup, such as `item_quad`.
    pub classname: &'static str,
    /// Human-readable display name.
    pub name: &'static str,
    /// Item effect category.
    pub kind: ItemKind,
    /// Nominal health, armor, or powerup quantity from the item table.
    ///
    /// Weapon and ammo items instead derive their amount from the associated
    /// weapon definition's ammo-pickup value.
    pub quantity: u32,
    /// Armor item ceiling (`inventory_max`); zero for non-armor items.
    pub max: u32,
    /// Respawn delay in milliseconds after a successful pickup.
    pub respawn_ms: u32,
}

impl ItemDef {
    /// Returns the item's nominal pickup amount.
    ///
    /// Weapons and ammo return the associated weapon's `ammo_pickup`; armor,
    /// health, and powerups return `quantity`. Actual gains may be limited by
    /// inventory caps; powerup pickups add an extra second.
    pub fn amount(&self) -> u32 {
        match self.kind {
            ItemKind::Weapon(weapon) | ItemKind::Ammo(weapon) => weapon.def().ammo_pickup,
            _ => self.quantity,
        }
    }
}

/// Default weapon respawn delay in milliseconds.
pub const WEAPON_RESPAWN_MS: u32 = 5_000;
/// Default ammunition respawn delay in milliseconds.
pub const AMMO_RESPAWN_MS: u32 = 20_000;
/// Default armor respawn delay in milliseconds.
pub const ARMOR_RESPAWN_MS: u32 = 25_000;
/// Default small, medium, and large health respawn delay in milliseconds.
pub const HEALTH_RESPAWN_MS: u32 = 15_000;
/// Default mega-health respawn delay in milliseconds.
pub const MEGAHEALTH_RESPAWN_MS: u32 = 20_000;
/// Default ultra-health respawn delay in milliseconds.
pub const ULTRAHEALTH_RESPAWN_MS: u32 = 40_000;
/// Default powerup respawn delay in milliseconds.
pub const POWERUP_RESPAWN_MS: u32 = 90_000;

/// Green armor item's effective armor ceiling.
pub const ARMOR_GA_MAX: u32 = 100;
/// Yellow armor item's effective armor ceiling.
pub const ARMOR_YA_MAX: u32 = 125;
/// Red armor item's effective armor ceiling.
pub const ARMOR_RA_MAX: u32 = 150;
/// Maximum armor held by armor-shard pickups.
pub const ARMOR_SHARD_MAX: u32 = 200;
/// Base duration, in seconds, granted by a 30-second powerup plus pickup code's +1.
pub const POWERUP_SECONDS: u32 = 30;

const fn weapon(id: WeaponId, classname: &'static str, name: &'static str) -> ItemDef {
    ItemDef {
        classname,
        name,
        kind: ItemKind::Weapon(id),
        quantity: 0,
        max: 0,
        respawn_ms: WEAPON_RESPAWN_MS,
    }
}

const fn ammo(id: WeaponId, classname: &'static str, name: &'static str) -> ItemDef {
    ItemDef {
        classname,
        name,
        kind: ItemKind::Ammo(id),
        quantity: 0,
        max: 0,
        respawn_ms: AMMO_RESPAWN_MS,
    }
}

const fn armor(classname: &'static str, name: &'static str, quantity: u32, max: u32) -> ItemDef {
    ItemDef {
        classname,
        name,
        kind: ItemKind::Armor,
        quantity,
        max,
        respawn_ms: ARMOR_RESPAWN_MS,
    }
}

const fn health(
    classname: &'static str,
    name: &'static str,
    quantity: u32,
    ignore_max: bool,
    respawn_ms: u32,
) -> ItemDef {
    ItemDef {
        classname,
        name,
        kind: ItemKind::Health { ignore_max },
        quantity,
        max: 0,
        respawn_ms,
    }
}

const fn powerup(classname: &'static str, name: &'static str, kind: Powerup) -> ItemDef {
    ItemDef {
        classname,
        name,
        kind: ItemKind::Powerup(kind),
        quantity: POWERUP_SECONDS,
        max: 0,
        respawn_ms: POWERUP_RESPAWN_MS,
    }
}

use WeaponId::*;

/// Every item that can be placed in a map. The gunblade is always owned and never
/// in the world, so it has no item.
pub static ITEM_DEFS: [ItemDef; 30] = [
    weapon(Machinegun, "weapon_machinegun", "Machinegun"),
    weapon(Riotgun, "weapon_riotgun", "Riotgun"),
    weapon(
        GrenadeLauncher,
        "weapon_grenadelauncher",
        "Grenade Launcher",
    ),
    weapon(RocketLauncher, "weapon_rocketlauncher", "Rocket Launcher"),
    weapon(Plasmagun, "weapon_plasmagun", "Plasmagun"),
    weapon(Lasergun, "weapon_lasergun", "Lasergun"),
    weapon(Electrobolt, "weapon_electrobolt", "Electrobolt"),
    weapon(Shockwave, "weapon_shockwave", "Shockwave"),
    weapon(Instagun, "weapon_instagun", "Instagun"),
    ammo(Machinegun, "ammo_machinegun", "Bullets"),
    ammo(Riotgun, "ammo_riotgun", "Shells"),
    ammo(GrenadeLauncher, "ammo_grenadelauncher", "Grenades"),
    ammo(RocketLauncher, "ammo_rocketlauncher", "Rockets"),
    ammo(Plasmagun, "ammo_plasmagun", "Plasma"),
    ammo(Lasergun, "ammo_lasergun", "Lasers"),
    ammo(Electrobolt, "ammo_electrobolt", "Bolts"),
    ammo(Shockwave, "ammo_shockwave", "Waves"),
    ammo(Instagun, "ammo_instagun", "Instas"),
    armor("item_armor_ga", "Green Armor", 50, ARMOR_GA_MAX),
    armor("item_armor_ya", "Yellow Armor", 75, ARMOR_YA_MAX),
    armor("item_armor_ra", "Red Armor", 100, ARMOR_RA_MAX),
    armor("item_armor_shard", "Armor Shard", 5, ARMOR_SHARD_MAX),
    health("item_health_small", "5 Health", 5, true, HEALTH_RESPAWN_MS),
    health(
        "item_health_medium",
        "25 Health",
        25,
        false,
        HEALTH_RESPAWN_MS,
    ),
    health(
        "item_health_large",
        "50 Health",
        50,
        false,
        HEALTH_RESPAWN_MS,
    ),
    health(
        "item_health_mega",
        "Mega Health",
        100,
        true,
        MEGAHEALTH_RESPAWN_MS,
    ),
    health(
        "item_health_ultra",
        "Ultra Health",
        100,
        true,
        ULTRAHEALTH_RESPAWN_MS,
    ),
    powerup("item_quad", "Quad Damage", Powerup::Quad),
    powerup("item_warshell", "WarShell", Powerup::Warshell),
    powerup("item_regen", "Regeneration", Powerup::Regen),
];

/// Looks up an item definition by map classname.
///
/// Matching is ASCII case-insensitive.  Weak ammo classnames, gunblade
/// classnames, ammo packs, and unknown classnames do not have entries in
/// [`ITEM_DEFS`] and return `None`.
pub fn item_by_classname(classname: &str) -> Option<ItemId> {
    ITEM_DEFS
        .iter()
        .position(|def| def.classname.eq_ignore_ascii_case(classname))
        .map(ItemId)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classnames_are_unique_and_resolve() {
        for (index, def) in ITEM_DEFS.iter().enumerate() {
            assert_eq!(item_by_classname(def.classname), Some(ItemId(index)));
        }
        assert_eq!(
            item_by_classname("ITEM_QUAD").map(|i| i.def().name),
            Some("Quad Damage")
        );
        assert_eq!(item_by_classname("ammo_rocketlauncher_weak"), None);
        assert_eq!(item_by_classname("weapon_gunblade"), None);
    }

    #[test]
    fn legacy_quantities_and_respawns() {
        let ga = item_by_classname("item_armor_ga").unwrap().def();
        assert_eq!((ga.quantity, ga.max, ga.respawn_ms), (50, 100, 25_000));
        let rl = item_by_classname("weapon_rocketlauncher").unwrap().def();
        assert_eq!((rl.amount(), rl.respawn_ms), (10, 5_000));
        let mg = item_by_classname("ammo_machinegun").unwrap().def();
        assert_eq!((mg.amount(), mg.respawn_ms), (100, 20_000));
        let mega = item_by_classname("item_health_mega").unwrap().def();
        assert_eq!(mega.respawn_ms, 20_000);
        assert_eq!(
            item_by_classname("item_quad").unwrap().def().respawn_ms,
            90_000
        );
    }
}
