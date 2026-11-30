/// Default Qfusion item catalogue, indexed by the network item tags used by HUD scripts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ItemKind {
    Weapon,
    Ammo,
    Armor,
    Health,
    Powerup,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ItemDef {
    pub tag: i32,
    pub kind: ItemKind,
    pub classname: &'static str,
    pub name: &'static str,
    pub short_name: &'static str,
    pub icon: Option<&'static str>,
    pub nogun_icon: Option<&'static str>,
    pub models: &'static [&'static str],
    pub color: [f32; 4],
    pub aliases: &'static [&'static str],
}

pub const WEAP_NONE: i32 = 0;
pub const WEAP_GUNBLADE: i32 = 1;
pub const WEAP_MACHINEGUN: i32 = 2;
pub const WEAP_RIOTGUN: i32 = 3;
pub const WEAP_GRENADELAUNCHER: i32 = 4;
pub const WEAP_ROCKETLAUNCHER: i32 = 5;
pub const WEAP_PLASMAGUN: i32 = 6;
pub const WEAP_LASERGUN: i32 = 7;
pub const WEAP_ELECTROBOLT: i32 = 8;
pub const WEAP_SHOCKWAVE: i32 = 9;
pub const WEAP_INSTAGUN: i32 = 10;
pub const WEAP_TOTAL: i32 = 11;
pub const AMMO_GUNBLADE: i32 = 11;
pub const AMMO_BULLETS: i32 = 12;
pub const AMMO_SHELLS: i32 = 13;
pub const AMMO_GRENADES: i32 = 14;
pub const AMMO_ROCKETS: i32 = 15;
pub const AMMO_PLASMA: i32 = 16;
pub const AMMO_LASERS: i32 = 17;
pub const AMMO_BOLTS: i32 = 18;
pub const AMMO_WAVES: i32 = 19;
pub const AMMO_INSTAS: i32 = 20;
pub const AMMO_WEAK_GUNBLADE: i32 = 21;
pub const AMMO_WEAK_BULLETS: i32 = 22;
pub const AMMO_WEAK_SHELLS: i32 = 23;
pub const AMMO_WEAK_GRENADES: i32 = 24;
pub const AMMO_WEAK_ROCKETS: i32 = 25;
pub const AMMO_WEAK_PLASMA: i32 = 26;
pub const AMMO_WEAK_LASERS: i32 = 27;
pub const AMMO_WEAK_BOLTS: i32 = 28;
pub const AMMO_WEAK_WAVES: i32 = 29;
pub const AMMO_WEAK_INSTAS: i32 = 30;
pub const AMMO_TOTAL: i32 = 31;
pub const ARMOR_GA: i32 = 31;
pub const ARMOR_YA: i32 = 32;
pub const ARMOR_RA: i32 = 33;
pub const ARMOR_SHARD: i32 = 34;
pub const ARMOR_TOTAL: i32 = 35;
pub const HEALTH_SMALL: i32 = 35;
pub const HEALTH_MEDIUM: i32 = 36;
pub const HEALTH_LARGE: i32 = 37;
pub const HEALTH_MEGA: i32 = 38;
pub const HEALTH_ULTRA: i32 = 39;
pub const HEALTH_TOTAL: i32 = 40;
pub const POWERUP_QUAD: i32 = 40;
pub const POWERUP_SHELL: i32 = 41;
pub const POWERUP_REGEN: i32 = 42;
pub const POWERUP_TOTAL: i32 = 43;
pub const AMMO_PACK_WEAK: i32 = 43;
pub const AMMO_PACK_STRONG: i32 = 44;
pub const AMMO_PACK: i32 = 45;
pub const ITEMS_TOTAL: i32 = 46;

const WHITE: [f32; 4] = [1.0, 1.0, 1.0, 1.0];
const EMPTY: &[&str] = &[];

pub static DEFAULT_ITEM_DEFS: [ItemDef; 45] = [
    ItemDef {
        tag: 1,
        kind: ItemKind::Weapon,
        classname: "weapon_gunblade",
        name: "Gunblade",
        short_name: "GB",
        icon: Some("gfx/hud/icons/weapon/gunblade"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_gunblade"),
        models: &["models/weapons/gunblade/gunblade.md3"],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 2,
        kind: ItemKind::Weapon,
        classname: "weapon_machinegun",
        name: "Machinegun",
        short_name: "MG",
        icon: Some("gfx/hud/icons/weapon/machinegun"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_machinegun"),
        models: &["models/weapons/machinegun/machinegun.md3"],
        color: [0.5, 0.5, 0.5, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 3,
        kind: ItemKind::Weapon,
        classname: "weapon_riotgun",
        name: "Riotgun",
        short_name: "RG",
        icon: Some("gfx/hud/icons/weapon/riot"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_riot"),
        models: &["models/weapons/riotgun/riotgun.md3"],
        color: [1.0, 0.5, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 4,
        kind: ItemKind::Weapon,
        classname: "weapon_grenadelauncher",
        name: "Grenade Launcher",
        short_name: "GL",
        icon: Some("gfx/hud/icons/weapon/grenade"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_grenade"),
        models: &["models/weapons/glauncher/glauncher.md3"],
        color: [0.0, 0.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 5,
        kind: ItemKind::Weapon,
        classname: "weapon_rocketlauncher",
        name: "Rocket Launcher",
        short_name: "RL",
        icon: Some("gfx/hud/icons/weapon/rocket"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_rocket"),
        models: &["models/weapons/rlauncher/rlauncher.md3"],
        color: [1.0, 0.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 6,
        kind: ItemKind::Weapon,
        classname: "weapon_plasmagun",
        name: "Plasmagun",
        short_name: "PG",
        icon: Some("gfx/hud/icons/weapon/plasma"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_plasma"),
        models: &["models/weapons/plasmagun/plasmagun.md3"],
        color: [0.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 7,
        kind: ItemKind::Weapon,
        classname: "weapon_lasergun",
        name: "Lasergun",
        short_name: "LG",
        icon: Some("gfx/hud/icons/weapon/laser"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_laser"),
        models: &["models/weapons/lasergun/lasergun.md3"],
        color: [1.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 8,
        kind: ItemKind::Weapon,
        classname: "weapon_electrobolt",
        name: "Electrobolt",
        short_name: "EB",
        icon: Some("gfx/hud/icons/weapon/electro"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_electro"),
        models: &["models/weapons/electrobolt/electrobolt.md3"],
        color: [0.0, 1.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 9,
        kind: ItemKind::Weapon,
        classname: "weapon_shockwave",
        name: "Shockwave",
        short_name: "SW",
        icon: Some("gfx/hud/icons/weapon/shockwave"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_shockwave"),
        models: &[
            "models/weapons/shockwave/shockwave.md3",
            "models/weapons/shockwave/shockwave_barrel.md3",
        ],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 10,
        kind: ItemKind::Weapon,
        classname: "weapon_instagun",
        name: "Instagun",
        short_name: "IG",
        icon: Some("gfx/hud/icons/weapon/instagun"),
        nogun_icon: Some("gfx/hud/icons/weapon/nogun_instagun"),
        models: &["models/weapons/instagun/instagun.md3"],
        color: [1.0, 0.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 11,
        kind: ItemKind::Ammo,
        classname: "ammo_gunblade",
        name: "Cells",
        short_name: "cells",
        icon: Some("gfx/hud/icons/ammo/gunbladeammo"),
        nogun_icon: None,
        models: &["models/items/ammo/gb/gb.md3"],
        color: [1.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 12,
        kind: ItemKind::Ammo,
        classname: "ammo_machinegun",
        name: "Bullets",
        short_name: "bullets",
        icon: Some("gfx/hud/icons/ammo/bulletsammo"),
        nogun_icon: None,
        models: &["models/items/ammo/mg/mg.md3"],
        color: [0.5, 0.5, 0.5, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 13,
        kind: ItemKind::Ammo,
        classname: "ammo_riotgun",
        name: "Shells",
        short_name: "shells",
        icon: Some("gfx/hud/icons/ammo/riotammo"),
        nogun_icon: None,
        models: &["models/items/ammo/rg/rg.md3"],
        color: [1.0, 0.5, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 14,
        kind: ItemKind::Ammo,
        classname: "ammo_grenadelauncher",
        name: "Grenades",
        short_name: "grens",
        icon: Some("gfx/hud/icons/ammo/grenadeammo"),
        nogun_icon: None,
        models: &["models/items/ammo/gl/gl.md3"],
        color: [0.0, 0.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 15,
        kind: ItemKind::Ammo,
        classname: "ammo_rocketlauncher",
        name: "Rockets",
        short_name: "rockets",
        icon: Some("gfx/hud/icons/ammo/rocketammo"),
        nogun_icon: None,
        models: &["models/items/ammo/rl/rl.md3"],
        color: [1.0, 0.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 16,
        kind: ItemKind::Ammo,
        classname: "ammo_plasmagun",
        name: "Plasma",
        short_name: "plasma",
        icon: Some("gfx/hud/icons/ammo/plasmaammo"),
        nogun_icon: None,
        models: &["models/items/ammo/pg/pg.md3"],
        color: [0.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 17,
        kind: ItemKind::Ammo,
        classname: "ammo_lasergun",
        name: "Lasers",
        short_name: "lasers",
        icon: Some("gfx/hud/icons/ammo/laserammo"),
        nogun_icon: None,
        models: &["models/items/ammo/lg/lg.md3"],
        color: [1.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 18,
        kind: ItemKind::Ammo,
        classname: "ammo_electrobolt",
        name: "Bolts",
        short_name: "bolts",
        icon: Some("gfx/hud/icons/ammo/electroammo"),
        nogun_icon: None,
        models: &["models/items/ammo/eb/eb.md3"],
        color: [0.0, 1.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 19,
        kind: ItemKind::Ammo,
        classname: "ammo_shockwave",
        name: "Waves",
        short_name: "waves",
        icon: Some("gfx/hud/icons/ammo/shockwaveammo"),
        nogun_icon: None,
        models: &["models/items/ammo/sw/sw.md3"],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 20,
        kind: ItemKind::Ammo,
        classname: "ammo_instagun",
        name: "Instas",
        short_name: "instas",
        icon: Some("gfx/hud/icons/ammo/instaammo"),
        nogun_icon: None,
        models: &["models/items/ammo/ig/ig.md3"],
        color: [0.0, 1.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 21,
        kind: ItemKind::Ammo,
        classname: "ammo_gunblade_weak",
        name: "Blades",
        short_name: "weak blades",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 22,
        kind: ItemKind::Ammo,
        classname: "ammo_machinegun_weak",
        name: "Weak bullets",
        short_name: "11mm",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: [0.5, 0.5, 0.5, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 23,
        kind: ItemKind::Ammo,
        classname: "ammo_riotgun_weak",
        name: "Weak Shells",
        short_name: "weak shells",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 24,
        kind: ItemKind::Ammo,
        classname: "ammo_grenadelauncher_weak",
        name: "Weak Grenades",
        short_name: "weak grens",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 25,
        kind: ItemKind::Ammo,
        classname: "ammo_rocketlauncher_weak",
        name: "Weak Rockets",
        short_name: "weak rox",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 26,
        kind: ItemKind::Ammo,
        classname: "ammo_plasmagun_weak",
        name: "Weak Plasma",
        short_name: "weak plasma",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 27,
        kind: ItemKind::Ammo,
        classname: "ammo_lasergun_weak",
        name: "Weak Lasers",
        short_name: "weak lasers",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 28,
        kind: ItemKind::Ammo,
        classname: "ammo_electrobolt_weak",
        name: "Weak Bolts",
        short_name: "weak bolts",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 29,
        kind: ItemKind::Ammo,
        classname: "ammo_shockwave_weak",
        name: "Weak Waves",
        short_name: "weak waves",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 30,
        kind: ItemKind::Ammo,
        classname: "ammo_instagun_weak",
        name: "Weak Instas",
        short_name: "weak instas",
        icon: None,
        nogun_icon: None,
        models: EMPTY,
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 31,
        kind: ItemKind::Armor,
        classname: "item_armor_ga",
        name: "Green Armor",
        short_name: "GA",
        icon: Some("gfx/hud/icons/armor/ga"),
        nogun_icon: None,
        models: &["models/items/armor/ga/ga.md3"],
        color: [0.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 32,
        kind: ItemKind::Armor,
        classname: "item_armor_ya",
        name: "Yellow Armor",
        short_name: "YA",
        icon: Some("gfx/hud/icons/armor/ya"),
        nogun_icon: None,
        models: &["models/items/armor/ya/ya.md3"],
        color: [1.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 33,
        kind: ItemKind::Armor,
        classname: "item_armor_ra",
        name: "Red Armor",
        short_name: "RA",
        icon: Some("gfx/hud/icons/armor/ra"),
        nogun_icon: None,
        models: &["models/items/armor/ra/ra.md3"],
        color: [1.0, 0.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 34,
        kind: ItemKind::Armor,
        classname: "item_armor_shard",
        name: "Armor Shard",
        short_name: "shard",
        icon: Some("gfx/hud/icons/armor/shard"),
        nogun_icon: None,
        models: &["models/items/armor/shard/shard.md3"],
        color: [0.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 35,
        kind: ItemKind::Health,
        classname: "item_health_small",
        name: "5 Health",
        short_name: "5H",
        icon: Some("gfx/hud/icons/health/5"),
        nogun_icon: None,
        models: &["models/items/health/small/small_health.md3"],
        color: [0.0, 1.0, 0.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 36,
        kind: ItemKind::Health,
        classname: "item_health_medium",
        name: "25 Health",
        short_name: "25H",
        icon: Some("gfx/hud/icons/health/25"),
        nogun_icon: None,
        models: &["models/items/health/medium/medium_health.md3"],
        color: [1.0, 1.0, 0.0, 1.0],
        aliases: &["Health"],
    },
    ItemDef {
        tag: 37,
        kind: ItemKind::Health,
        classname: "item_health_large",
        name: "50 Health",
        short_name: "50H",
        icon: Some("gfx/hud/icons/health/50"),
        nogun_icon: None,
        models: &["models/items/health/large/large_health.md3"],
        color: [1.0, 0.5, 0.0, 1.0],
        aliases: &["Large Health"],
    },
    ItemDef {
        tag: 38,
        kind: ItemKind::Health,
        classname: "item_health_mega",
        name: "Mega Health",
        short_name: "MH",
        icon: Some("gfx/hud/icons/health/100"),
        nogun_icon: None,
        models: &["models/items/health/mega/mega_health.md3"],
        color: [1.0, 0.0, 1.0, 1.0],
        aliases: &["100 Health"],
    },
    ItemDef {
        tag: 39,
        kind: ItemKind::Health,
        classname: "item_health_ultra",
        name: "Ultra Health",
        short_name: "UH",
        icon: Some("gfx/hud/icons/health/100ultra"),
        nogun_icon: None,
        models: &["models/items/health/ultra/ultra_health.md3"],
        color: [0.0, 1.0, 1.0, 1.0],
        aliases: &[],
    },
    ItemDef {
        tag: 40,
        kind: ItemKind::Powerup,
        classname: "item_quad",
        name: "Quad Damage",
        short_name: "QUAD",
        icon: Some("gfx/hud/icons/powerup/quad"),
        nogun_icon: None,
        models: &[
            "models/powerups/instant/quad.md3",
            "models/powerups/instant/quad_light.md3",
        ],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 41,
        kind: ItemKind::Powerup,
        classname: "item_warshell",
        name: "WarShell",
        short_name: "Shell",
        icon: Some("gfx/hud/icons/powerup/warshell"),
        nogun_icon: None,
        models: &[
            "models/powerups/instant/warshell_belt.md3",
            "models/powerups/instant/warshell_sphere.md3",
        ],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 42,
        kind: ItemKind::Powerup,
        classname: "item_regen",
        name: "Regeneration",
        short_name: "Regen",
        icon: Some("gfx/hud/icons/powerup/regen"),
        nogun_icon: None,
        models: &["models/powerups/instant/regen.md3"],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 43,
        kind: ItemKind::Ammo,
        classname: "item_ammopack_weak",
        name: "Ammo Pack Weak",
        short_name: "weakpack",
        icon: Some("gfx/hud/icons/ammo/pack"),
        nogun_icon: None,
        models: &["models/items/ammo/pack/pack.md3"],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 44,
        kind: ItemKind::Ammo,
        classname: "item_ammopack_strong",
        name: "Ammo Pack Strong",
        short_name: "strongpack",
        icon: Some("gfx/hud/icons/ammo/pack"),
        nogun_icon: None,
        models: &["models/items/ammo/pack/pack.md3"],
        color: WHITE,
        aliases: &[],
    },
    ItemDef {
        tag: 45,
        kind: ItemKind::Ammo,
        classname: "item_ammopack",
        name: "Ammo Pack",
        short_name: "pack",
        icon: Some("gfx/hud/icons/ammo/pack"),
        nogun_icon: None,
        models: &["models/items/ammo/pack/pack.md3"],
        color: WHITE,
        aliases: &[],
    },
];

pub fn item_by_tag(tag: i32) -> Option<&'static ItemDef> {
    DEFAULT_ITEM_DEFS.get(usize::try_from(tag - 1).ok()?)
}

pub fn item_by_classname(classname: &str) -> Option<&'static ItemDef> {
    let name = classname.trim().to_ascii_lowercase();
    match name.as_str() {
        "item_health" => return item_by_tag(36),
        "item_health_25" | "item_health_medium" => return item_by_tag(36),
        "item_health_50" => return item_by_tag(37),
        "item_health_5" => return item_by_tag(35),
        "item_health_100" => return item_by_tag(38),
        "item_armor_green" | "item_armor_greenarmor" => return item_by_tag(31),
        "item_armor_yellow" | "item_armor_yellowarmor" => return item_by_tag(32),
        "item_armor_red" | "item_armor_redarmor" => return item_by_tag(33),
        "item_armor" => return item_by_tag(31),
        _ => {}
    }
    DEFAULT_ITEM_DEFS
        .iter()
        .find(|item| item.classname.eq_ignore_ascii_case(&name))
}

pub fn item_by_hud_name(name: &str) -> Option<&'static ItemDef> {
    let raw = name.trim().trim_start_matches('#');
    let without_prefix = if raw.len() >= 5 && raw[..5].eq_ignore_ascii_case("ITEM_") {
        &raw[5..]
    } else {
        raw
    };
    let normalized = without_prefix
        .replace('_', " ")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ");
    DEFAULT_ITEM_DEFS.iter().find(|item| {
        item.name.eq_ignore_ascii_case(&normalized)
            || item.short_name.eq_ignore_ascii_case(&normalized)
            || item
                .aliases
                .iter()
                .any(|alias| alias.eq_ignore_ascii_case(&normalized))
    })
}
pub fn armor_tag_for_count(armor: f32) -> i32 {
    if armor <= 0.0 {
        0
    } else if armor >= 125.0 {
        ARMOR_RA
    } else if armor >= 100.0 {
        ARMOR_YA
    } else if armor >= 50.0 {
        ARMOR_GA
    } else {
        ARMOR_SHARD
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn catalog_lookups_cover_tags_names_and_legacy_classnames() {
        assert_eq!(item_by_tag(9).unwrap().models.len(), 2);
        assert_eq!(item_by_hud_name("ITEM_ROCKET_LAUNCHER").unwrap().tag, 5);
        assert_eq!(item_by_hud_name("ITEM_QUAD_DAMAGE").unwrap().tag, 40);
        assert_eq!(item_by_hud_name("ITEM_REGEN").unwrap().tag, 42);
        assert_eq!(item_by_hud_name("100 HEALTH").unwrap().tag, 38);
        assert_eq!(item_by_classname("item_health").unwrap().tag, 36);
        assert_eq!(item_by_classname("item_health_large").unwrap().tag, 37);
    }
    #[test]
    fn armor_counts_map_to_qfusion_tiers() {
        assert_eq!(armor_tag_for_count(0.0), 0);
        assert_eq!(armor_tag_for_count(49.0), ARMOR_SHARD);
        assert_eq!(armor_tag_for_count(50.0), ARMOR_GA);
        assert_eq!(armor_tag_for_count(100.0), ARMOR_YA);
        assert_eq!(armor_tag_for_count(125.0), ARMOR_RA);
    }
}
