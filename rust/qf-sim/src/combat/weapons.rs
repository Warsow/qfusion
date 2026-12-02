//! Weapon identifiers and immutable strong-mode weapon definitions.
//!
//! Values are transcribed from the default (non-race) table of
//! `source/common/facilities/gs_weapondefs.cpp`.  Each weapon has one
//! implemented fire mode: the legacy strong mode.  The legacy weak mode,
//! weak ammunition, and weak ammo pickups are not modeled here.
//!
//! Times are milliseconds, distances and splash radii are game units, and
//! projectile speeds are game units per second.  The table is indexable with
//! [`WeaponId::index`], and [`WeaponDef`] is a description only; ownership,
//! ammunition, refire state, and firing decisions live in [`crate::combat::inventory::Inventory`].

/// Stable identifiers for all ten implemented weapons.
///
/// The declaration order is the fixed table order and is used by
/// [`crate::combat::inventory::Inventory`] arrays.  It is not the
/// [`crate::combat::inventory::BEST_WEAPON_ORDER`] priority order.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum WeaponId {
    /// Free gunblade fire mode with no ammunition cost.
    Gunblade,
    /// Hitscan machinegun.
    Machinegun,
    /// Riotgun that emits 20 spread pellets.
    Riotgun,
    /// Gravity-affected grenade projectile.
    GrenadeLauncher,
    /// Fast direct or splash-damage rocket projectile.
    RocketLauncher,
    /// Fast projectile with splash damage.
    Plasmagun,
    /// Smooth-refire hitscan lasergun beam.
    Lasergun,
    /// Penetrating instant electrobolt beam.
    Electrobolt,
    /// Fast shockwave projectile with splash damage.
    Shockwave,
    /// High-damage hitscan instagun beam.
    Instagun,
}

/// Number of entries in [`WEAPON_DEFS`] and fixed weapon arrays.
pub const WEAPON_COUNT: usize = 10;

impl WeaponId {
    /// All weapon identifiers in fixed-array order.
    pub const ALL: [WeaponId; WEAPON_COUNT] = [
        Self::Gunblade,
        Self::Machinegun,
        Self::Riotgun,
        Self::GrenadeLauncher,
        Self::RocketLauncher,
        Self::Plasmagun,
        Self::Lasergun,
        Self::Electrobolt,
        Self::Shockwave,
        Self::Instagun,
    ];

    /// Returns this identifier's fixed-array index.
    pub fn index(self) -> usize {
        self as usize
    }

    /// Returns the immutable strong-mode [`WeaponDef`] for this weapon.
    pub fn def(self) -> &'static WeaponDef {
        &WEAPON_DEFS[self.index()]
    }

    /// Resolves a weapon from its short name, full name, or item classname.
    ///
    /// Matching is case-insensitive.  Examples include `rl`,
    /// `rocketlauncher`, and `weapon_rocketlauncher`.  Unsupported weak names
    /// and unknown names return `None`.
    pub fn from_name(name: &str) -> Option<Self> {
        let name = name.to_ascii_lowercase();
        let name = name.strip_prefix("weapon_").unwrap_or(&name);
        Self::ALL
            .into_iter()
            .find(|id| id.def().short_name == name || id.def().name == name)
    }
}

/// Immutable definition of one weapon. Times are in milliseconds, distances in
/// game units, speeds in units per second.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct WeaponDef {
    /// Weapon identifier corresponding to this table entry.
    pub id: WeaponId,
    /// Lower-case identifier, also the item classname suffix (`weapon_<name>`).
    pub name: &'static str,
    /// Short two-letter legacy identifier, such as `rl` or `lg`.
    pub short_name: &'static str,
    /// Ammunition consumed by one shot; zero weapons cost no ammo.
    pub ammo_per_shot: u32,
    /// Number of ray or projectile instances emitted per shot.
    pub projectiles_per_shot: u32,
    /// Milliseconds spent raising this weapon before it becomes ready.
    pub switch_up_ms: u32,
    /// Milliseconds spent lowering this weapon before a switch completes.
    pub switch_down_ms: u32,
    /// Milliseconds from one shot to the next (legacy `reload_time`).
    pub refire_ms: u32,
    /// Projectile lifetime in milliseconds, or a mode-specific instant-weapon timing value.
    pub timeout: u32,
    /// Authoritative ray range in game units for instant weapons.
    pub ray_range: f32,
    /// Whether this weapon's firing state is treated as a smooth continuous refire.
    pub smooth_refire: bool,
    /// Direct damage or the base damage of a blast before falloff.
    pub damage: f32,
    /// Multiplier applied to splash damage dealt to the firing owner.
    pub self_damage_ratio: f32,
    /// Direct or base knockback in legacy knockback units.
    pub knockback: f32,
    /// Direct stun value used by mode-specific combat code.
    pub stun: f32,
    /// Splash radius in game units; zero means no radial splash.
    pub splash_radius: f32,
    /// Minimum splash damage when falloff alone would produce less damage.
    pub splash_min_damage: f32,
    /// Minimum splash knockback when falloff alone would produce less knockback.
    pub splash_min_knockback: f32,
    /// Projectile speed in game units per second; zero identifies instant weapons.
    pub speed: f32,
    /// Horizontal spread amount used for random or pellet offsets.
    pub spread: f32,
    /// Vertical spread amount used for random or pellet offsets.
    pub v_spread: f32,
    /// Ammo granted by a weapon pickup or the matching ammo pickup.
    pub ammo_pickup: u32,
    /// Maximum ammunition held for this weapon without a gametype loadout override.
    pub ammo_max: u32,
    /// Ammo threshold below which the weapon is considered low-ammo.
    pub low_ammo: u32,
}

impl WeaponDef {
    /// Returns whether this weapon is an instant/hitscan-style weapon.
    ///
    /// The table encodes that as `speed == 0.0`; it includes lasergun,
    /// electrobolt, instagun, machinegun, and riotgun.
    pub fn is_instant(&self) -> bool {
        self.speed == 0.0
    }

    /// Returns whether firing spawns an in-flight projectile.
    pub fn is_projectile(&self) -> bool {
        !self.is_instant()
    }
}

const UP_MS: u32 = 50;
const DOWN_MS: u32 = 50;
const LASERGUN_RANGE: u32 = 850;
const ELECTROBOLT_RANGE: u32 = 9001;

#[allow(clippy::too_many_arguments)]
const fn def(
    id: WeaponId,
    name: &'static str,
    short_name: &'static str,
    shot: (u32, u32),
    timing: (u32, u32, u32, u32, bool),
    damage: [f32; 7],
    projectile: (f32, f32, f32),
    ammo: (u32, u32, u32),
) -> WeaponDef {
    let ray_range = if projectile.0 == 0.0 {
        (match id {
            Electrobolt => ELECTROBOLT_RANGE,
            _ => timing.3,
        }) as f32
    } else {
        0.0
    };
    WeaponDef {
        id,
        name,
        short_name,
        ammo_per_shot: shot.0,
        projectiles_per_shot: shot.1,
        switch_up_ms: timing.0,
        switch_down_ms: timing.1,
        refire_ms: timing.2,
        timeout: timing.3,
        ray_range,
        smooth_refire: timing.4,
        damage: damage[0],
        self_damage_ratio: damage[1],
        knockback: damage[2],
        stun: damage[3],
        splash_radius: damage[4],
        splash_min_damage: damage[5],
        splash_min_knockback: damage[6],
        speed: projectile.0,
        spread: projectile.1,
        v_spread: projectile.2,
        ammo_pickup: ammo.0,
        ammo_max: ammo.1,
        low_ammo: ammo.2,
    }
}

use WeaponId::*;

/// Indexed by [`WeaponId::index`].
pub static WEAPON_DEFS: [WeaponDef; WEAPON_COUNT] = [
    def(
        Gunblade,
        "gunblade",
        "gb",
        // The gunblade is always owned and has no ammo: it is the free fire mode.
        (0, 1),
        (UP_MS, DOWN_MS, 600, 5000, false),
        [30.0, 1.0, 90.0, 0.0, 80.0, 8.0, 10.0],
        (2500.0, 0.0, 0.0),
        (0, 0, 0),
    ),
    def(
        Machinegun,
        "machinegun",
        "mg",
        (1, 1),
        (UP_MS, DOWN_MS, 50, 6000, false),
        [8.0, 0.0, 10.0, 50.0, 0.0, 0.0, 0.0],
        (0.0, 250.0, 250.0),
        (100, 100, 20),
    ),
    def(
        Riotgun,
        "riotgun",
        "rg",
        (1, 20),
        (UP_MS, DOWN_MS, 800, 8192, false),
        [5.0, 0.0, 7.0, 85.0, 0.0, 0.0, 0.0],
        (0.0, 160.0, 90.0),
        (10, 10, 3),
    ),
    def(
        GrenadeLauncher,
        "grenadelauncher",
        "gl",
        (1, 1),
        (UP_MS, DOWN_MS, 800, 1250, false),
        [80.0, 1.0, 100.0, 1250.0, 125.0, 15.0, 35.0],
        (1000.0, 0.0, 0.0),
        (10, 10, 3),
    ),
    def(
        RocketLauncher,
        "rocketlauncher",
        "rl",
        (1, 1),
        (UP_MS, DOWN_MS, 900, 10000, false),
        [90.0, 1.0, 100.0, 1250.0, 100.0, 10.0, 35.0],
        (1150.0, 0.0, 0.0),
        (10, 10, 3),
    ),
    def(
        Plasmagun,
        "plasmagun",
        "pg",
        (1, 1),
        (UP_MS, DOWN_MS, 100, 5000, false),
        [15.0, 0.5, 20.0, 200.0, 45.0, 5.0, 1.0],
        (2500.0, 0.0, 0.0),
        (100, 100, 20),
    ),
    def(
        Lasergun,
        "lasergun",
        "lg",
        (1, 1),
        (UP_MS, DOWN_MS, 50, LASERGUN_RANGE, true),
        [7.0, 0.0, 12.0, 300.0, 0.0, 0.0, 0.0],
        (0.0, 0.0, 0.0),
        (100, 100, 20),
    ),
    def(
        Electrobolt,
        "electrobolt",
        "eb",
        (1, 1),
        (UP_MS, DOWN_MS, 1250, 900, false),
        [70.0, 0.0, 80.0, 1000.0, 0.0, 75.0, 35.0],
        (0.0, 0.0, 0.0),
        (10, 10, 3),
    ),
    def(
        Shockwave,
        "shockwave",
        "sw",
        (1, 1),
        (300, DOWN_MS, 950, 10000, false),
        [55.0, 1.0, 90.0, 500.0, 90.0, 55.0, 35.0],
        (775.0, 0.0, 0.0),
        (10, 10, 3),
    ),
    def(
        Instagun,
        "instagun",
        "ig",
        (1, 1),
        (UP_MS, DOWN_MS, 1300, 8024, false),
        [200.0, 0.1, 95.0, 1000.0, 80.0, 0.0, 0.0],
        (0.0, 0.0, 0.0),
        (10, 10, 0),
    ),
];

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn table_is_indexed_by_id() {
        for id in WeaponId::ALL {
            assert_eq!(id.def().id, id);
        }
    }

    #[test]
    fn legacy_spot_values() {
        let rl = WeaponId::RocketLauncher.def();
        assert_eq!(
            (rl.damage, rl.knockback, rl.splash_radius),
            (90.0, 100.0, 100.0)
        );
        assert_eq!((rl.speed, rl.refire_ms, rl.ammo_max), (1150.0, 900, 10));
        let rg = WeaponId::Riotgun.def();
        assert_eq!(
            (rg.projectiles_per_shot, rg.damage, rg.spread),
            (20, 5.0, 160.0)
        );
        let mg = WeaponId::Machinegun.def();
        assert_eq!((mg.refire_ms, mg.ammo_pickup, mg.low_ammo), (50, 100, 20));
        assert!(WeaponId::Lasergun.def().smooth_refire);
        assert_eq!(WeaponId::Shockwave.def().switch_up_ms, 300);
        let eb = WeaponId::Electrobolt.def();
        assert_eq!(eb.timeout, 900);
        assert_eq!(eb.ray_range, ELECTROBOLT_RANGE as f32);
    }

    #[test]
    fn hitscan_and_projectile_classification() {
        for id in [
            WeaponId::Machinegun,
            WeaponId::Riotgun,
            WeaponId::Lasergun,
            WeaponId::Electrobolt,
            WeaponId::Instagun,
        ] {
            assert!(id.def().is_instant() && !id.def().is_projectile(), "{id:?}");
        }
        for id in [
            WeaponId::Gunblade,
            WeaponId::GrenadeLauncher,
            WeaponId::RocketLauncher,
            WeaponId::Plasmagun,
            WeaponId::Shockwave,
        ] {
            assert!(id.def().is_projectile() && !id.def().is_instant(), "{id:?}");
        }
    }

    #[test]
    fn names_resolve() {
        assert_eq!(WeaponId::from_name("RL"), Some(WeaponId::RocketLauncher));
        assert_eq!(WeaponId::from_name("gunblade"), Some(WeaponId::Gunblade));
        assert_eq!(
            WeaponId::from_name("weapon_electrobolt"),
            Some(WeaponId::Electrobolt)
        );
        for (name, id) in [
            ("gb", WeaponId::Gunblade),
            ("mg", WeaponId::Machinegun),
            ("rg", WeaponId::Riotgun),
            ("gl", WeaponId::GrenadeLauncher),
            ("rl", WeaponId::RocketLauncher),
            ("pg", WeaponId::Plasmagun),
            ("lg", WeaponId::Lasergun),
            ("eb", WeaponId::Electrobolt),
            ("sw", WeaponId::Shockwave),
        ] {
            assert_eq!(WeaponId::from_name(name), Some(id));
        }
        assert_eq!(WeaponId::from_name("nope"), None);
    }
}
