pub fn map_bsp(name: &str) -> String {
    let name = name.trim_start_matches('/').trim_end_matches(".bsp");
    if name.starts_with("maps/") {
        format!("{name}.bsp")
    } else {
        format!("maps/{name}.bsp")
    }
}

pub fn weapon_model(directory: &str) -> String {
    format!("models/weapons/{directory}/{directory}.md3")
}

pub fn armor_model(tier: &str) -> String {
    format!("models/items/armor/{tier}/{tier}.md3")
}

pub fn health_model(size: &str) -> String {
    format!("models/items/health/{size}/{size}_health.md3")
}

pub fn capture_model(letter: &str) -> String {
    format!("models/objects/capture_{letter}/capture_{letter}.md3")
}

pub fn player_sound(model: &str, file: &str) -> String {
    format!("sounds/players/{model}/{file}")
}

pub fn sound_candidates(name: &str) -> Vec<String> {
    let name = normalize(name);
    let stem = name
        .strip_suffix(".ogg")
        .or_else(|| name.strip_suffix(".wav"));
    match stem {
        Some(stem) => {
            let first = if name.ends_with(".wav") { "wav" } else { "ogg" };
            let second = if first == "wav" { "ogg" } else { "wav" };
            vec![format!("{stem}.{first}"), format!("{stem}.{second}")]
        }
        None => vec![format!("{name}.ogg"), format!("{name}.wav")],
    }
}

pub fn normalize(name: &str) -> String {
    name.trim()
        .trim_start_matches('/')
        .replace('\\', "/")
        .to_ascii_lowercase()
}

pub mod models {
    pub const DEFAULT_PLAYER_MODEL: &str = "models/players/viciious/tris.iqm";
    pub const DEFAULT_PLAYER_SKIN: &str = "models/players/viciious/default.skin";
    pub const DEFAULT_PLAYER_ANIMATION: &str = "models/players/viciious/animation.cfg";
    pub const AMMO_BOX: &str = "models/items/ammo/ammobox/ammobox.md3";
    pub const AMMO_PACK: &str = "models/items/ammo/pack/pack.md3";
    pub const FLAG_BASE: &str = "models/objects/flag/flag_base.md3";
    pub const FLAG: &str = "models/objects/flag/flag.md3";
    pub const CAPTURE_INDICATOR: &str = "models/objects/capture_area/indicator.md3";
    pub const BOMB: &str = "models/objects/misc/bomb_centered.md3";
    pub const BOMB_ACTIVE: &str = "models/objects/misc/bomb_centered_active.md3";
    pub const WEAPON_GUNBLADE_BARREL: &str = "models/weapons/gunblade/gunblade_barrel.md3";
    pub const WEAPON_INSTAGUN_BARREL: &str = "models/weapons/instagun/instagun_barrel.md3";
    pub const WEAPON_SHOCKWAVE_BARREL: &str = "models/weapons/shockwave/shockwave_barrel.md3";
    pub const QUAD: &str = "models/powerups/instant/quad.md3";
    pub const QUAD_LIGHT: &str = "models/powerups/instant/quad_light.md3";
    pub const WARSHELL_BELT: &str = "models/powerups/instant/warshell_belt.md3";
    pub const WARSHELL_SPHERE: &str = "models/powerups/instant/warshell_sphere.md3";
    pub const REGEN: &str = "models/powerups/instant/regen.md3";
    pub const PROJECTILE_GUNBLADE: &str =
        "models/objects/projectile/gunblade/proj_gunbladeblast.md3";
    pub const PROJECTILE_GRENADE: &str = "models/objects/projectile/glauncher/grenadestrong.md3";
    pub const PROJECTILE_ROCKET: &str = "models/objects/projectile/rlauncher/rocket_strong.md3";
    pub const PROJECTILE_PLASMA: &str = "models/objects/projectile/plasmagun/proj_plasmagun.md3";
    pub const PROJECTILE_SHOCKWAVE: &str = "models/objects/projectile/shockwave/proj_shockwave.md3";
    pub const HIT_BULLET: &str = "models/weapon_hits/bullet/hit_bullet.md3";
    pub const HIT_GUNBLADE: &str = "models/weapon_hits/gunblade/hit_blastexp.md3";
    pub const HIT_PLASMA: &str = "models/weapon_hits/plasmagun/hit_plasmagun.md3";
    pub const HIT_LASER: &str = "models/weapon_hits/lasergun/hit_blastexp.md3";
    pub const HIT_ELECTROBOLT: &str = "models/weapon_hits/electrobolt/hit_electrobolt.md3";
    pub const HIT_INSTAGUN: &str = "models/weapon_hits/instagun/hit_instagun.md3";
}

pub mod shaders {
    pub const ROCKET_EXPLOSION: &str = "gfx/rocket_explosion";
    pub const EXPLOSION_RING: &str = "gfx/misc/rlexplo_ring";
    pub const SMOKE_PUFF: &str = "gfx/misc/smokepuff";
    pub const ROCKET_SMOKE: &str = "gfx/misc/rocketsmokepuff";
    pub const ROCKET_FIRE: &str = "gfx/misc/strong_rocket_fire";
    pub const GRENADE_SMOKE: &str = "gfx/grenadetrail_smoke_puf";
    pub const FLARE: &str = "flareShader";
    pub const BEAM_RING: &str = "gfx/misc/beamring";
    pub const BULLET_TRACER: &str = "gfx/misc/laser";
    pub const LASER_BEAM: &str = "gfx/misc/laserbeam";
    pub const ELECTRO_BEAM: &str = "gfx/misc/electro";
    pub const INSTA_BEAM: &str = "gfx/misc/instagun";
}

pub mod sounds {
    pub const TELEPORT_IN: &str = "sounds/world/tele_in";
    pub const TELEPORT_OUT: &str = "sounds/world/tele_out";
    pub const JUMPPAD: &str = "sounds/world/jumppad";
    pub const LAUNCHPAD: &str = "sounds/world/launchpad";
    pub const WALLJUMP_FAILED: &str = "sounds/world/ft_walljump_failed";
    pub const DOOR_START: &str = "sounds/movers/door_start";
    pub const DOOR_STOP: &str = "sounds/movers/door_stop";
    pub const PLAT_MOVE: &str = "sounds/movers/elevator_move";
    pub const WEAPON_SWITCH: &str = "sounds/weapons/weapon_switch";
    pub const WEAPON_NOAMMO: &str = "sounds/weapons/weapon_noammo";
    pub const GUNBLADE_FIRE: &str = "sounds/weapons/bladegun_strong_fire";
    pub const GUNBLADE_HIT: [&str; 3] = [
        "sounds/weapons/bladegun_strong_hit_1",
        "sounds/weapons/bladegun_strong_hit_2",
        "sounds/weapons/bladegun_strong_hit_3",
    ];
    pub const MACHINEGUN_FIRE: &str = "sounds/weapons/machinegun_fire";
    pub const BULLET_RICOCHET: [&str; 2] = ["sounds/weapons/ric1", "sounds/weapons/ric2"];
    pub const RIOTGUN_FIRE: &str = "sounds/weapons/riotgun_fire_strong";
    pub const RIOTGUN_HIT: &str = "sounds/weapons/riotgun_strong_hit";
    pub const GRENADE_FIRE: &str = "sounds/weapons/grenlaunch_strong";
    pub const GRENADE_BOUNCE: [&str; 2] = [
        "sounds/weapons/gren_strong_bounce1",
        "sounds/weapons/gren_strong_bounce2",
    ];
    pub const GRENADE_EXPLOSION: [&str; 2] = [
        "sounds/weapons/gren_strong_explosion1",
        "sounds/weapons/gren_strong_explosion2",
    ];
    pub const ROCKET_FIRE: &str = "sounds/weapons/rocket_fire_strong";
    pub const ROCKET_FLY: &str = "sounds/weapons/rocket_fly_strong";
    pub const ROCKET_EXPLOSION: &str = "sounds/weapons/rocket_strong_explosion";
    pub const PLASMA_FIRE: [&str; 3] = [
        "sounds/weapons/plasmagun_strong1",
        "sounds/weapons/plasmagun_strong2",
        "sounds/weapons/plasmagun_strong3",
    ];
    pub const PLASMA_FLY: &str = "sounds/weapons/plasmagun_strong_fly";
    pub const PLASMA_EXPLOSION: &str = "sounds/weapons/plasmagun_strong_explosion";
    pub const LASERGUN_FIRE: &str = "sounds/weapons/laser_strong_fire";
    pub const LASERGUN_HUM: &str = "sounds/weapons/laser_strong_hum";
    pub const LASERGUN_STOP: &str = "sounds/weapons/laser_strong_stop";
    pub const LASERGUN_HIT: [&str; 3] = [
        "sounds/weapons/laser_hit0",
        "sounds/weapons/laser_hit1",
        "sounds/weapons/laser_hit2",
    ];
    pub const ELECTROBOLT_FIRE: &str = "sounds/weapons/electrobolt_strong";
    pub const ELECTROBOLT_HIT: &str = "sounds/weapons/electrobolt_hit";
    pub const INSTAGUN_FIRE: &str = "sounds/weapons/instagun_strong";
    pub const WEAPON_HIT: [&str; 4] = [
        "sounds/misc/hit_0",
        "sounds/misc/hit_1",
        "sounds/misc/hit_2",
        "sounds/misc/hit_3",
    ];
    pub const PICKUP_WEAPON: &str = "sounds/items/weapon_pickup";
    pub const PICKUP_AMMO: &str = "sounds/items/ammo_pickup";
    pub const PICKUP_ARMOR_SHARD: &str = "sounds/items/armor_shard";
    pub const PICKUP_ARMOR_GA: &str = "sounds/items/armor_green";
    pub const PICKUP_ARMOR_YA: &str = "sounds/items/armor_yellow";
    pub const PICKUP_ARMOR_RA: &str = "sounds/items/armor_red";
    pub const PICKUP_HEALTH_5: &str = "sounds/items/health_5";
    pub const PICKUP_HEALTH_25: &str = "sounds/items/health_25";
    pub const PICKUP_HEALTH_50: &str = "sounds/items/health_50";
    pub const PICKUP_HEALTH_MEGA: &str = "sounds/items/megahealth";
    pub const PICKUP_QUAD: &str = "sounds/items/quad_pickup";
    pub const PICKUP_SHELL: &str = "sounds/items/shell_pickup";
    pub const PICKUP_REGEN: &str = "sounds/items/regen_pickup";
    pub const RESPAWN_ITEM: &str = "sounds/items/item_spawn";
    pub const RESPAWN_QUAD: &str = "sounds/items/quad_spawn";
    pub const RESPAWN_SHELL: &str = "sounds/items/shell_spawn";
    pub const RESPAWN_REGEN: &str = "sounds/items/regen_spawn";
    pub const MENU_OK: &str = "sounds/menu/ok";
    pub const BUILTIN: [&str; 44] = [
        TELEPORT_IN,
        TELEPORT_OUT,
        JUMPPAD,
        LAUNCHPAD,
        WALLJUMP_FAILED,
        DOOR_START,
        DOOR_STOP,
        PLAT_MOVE,
        WEAPON_SWITCH,
        WEAPON_NOAMMO,
        GUNBLADE_FIRE,
        MACHINEGUN_FIRE,
        RIOTGUN_FIRE,
        RIOTGUN_HIT,
        GRENADE_FIRE,
        ROCKET_FIRE,
        ROCKET_FLY,
        ROCKET_EXPLOSION,
        PLASMA_FLY,
        PLASMA_EXPLOSION,
        LASERGUN_FIRE,
        LASERGUN_HUM,
        LASERGUN_STOP,
        ELECTROBOLT_FIRE,
        ELECTROBOLT_HIT,
        INSTAGUN_FIRE,
        PICKUP_WEAPON,
        PICKUP_AMMO,
        PICKUP_ARMOR_SHARD,
        PICKUP_ARMOR_GA,
        PICKUP_ARMOR_YA,
        PICKUP_ARMOR_RA,
        PICKUP_HEALTH_5,
        PICKUP_HEALTH_25,
        PICKUP_HEALTH_50,
        PICKUP_HEALTH_MEGA,
        PICKUP_QUAD,
        PICKUP_SHELL,
        PICKUP_REGEN,
        RESPAWN_ITEM,
        RESPAWN_QUAD,
        RESPAWN_SHELL,
        RESPAWN_REGEN,
        MENU_OK,
    ];
}
