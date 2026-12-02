//! Canonical stock asset names and normalized path helpers.
//!
//! These functions construct VFS-style names only; they do not check whether
//! mounted content exists. The `normalize` and `sound_candidates` helpers also
//! implement the legacy case and extension behavior used when resolving names.

/// Converts a map name or an existing `maps/...bsp` name to a canonical BSP path.
///
/// Leading `/` characters are removed and trailing `.bsp` text is removed
/// before the result is formed. Names already beginning with `maps/` remain
/// there; other names receive `maps/` and a final `.bsp`.
pub fn map_bsp(name: &str) -> String {
    let name = name.trim_start_matches('/').trim_end_matches(".bsp");
    if name.starts_with("maps/") {
        format!("{name}.bsp")
    } else {
        format!("maps/{name}.bsp")
    }
}

/// Builds the primary MD3 path for a weapon directory name.
///
/// No directory validation or normalization is performed.
pub fn weapon_model(directory: &str) -> String {
    format!("models/weapons/{directory}/{directory}.md3")
}

/// Builds an armor-model MD3 path for a tier name such as `ga`, `ya`, or `ra`.
///
/// No tier validation or normalization is performed.
pub fn armor_model(tier: &str) -> String {
    format!("models/items/armor/{tier}/{tier}.md3")
}

/// Builds a health-model MD3 path for a size name.
///
/// The conventional `small`, `medium`, `large`, `mega`, and `ultra` names add
/// `_health` after the supplied size. No size validation is performed.
pub fn health_model(size: &str) -> String {
    format!("models/items/health/{size}/{size}_health.md3")
}

/// Builds a capture-area MD3 path for a lowercase or caller-supplied letter.
///
/// The letter is inserted directly into both directory and file names.
pub fn capture_model(letter: &str) -> String {
    format!("models/objects/capture_{letter}/capture_{letter}.md3")
}

/// Builds a player-sound VFS path from a player model directory and file stem.
///
/// The model and file components are not normalized or validated.
pub fn player_sound(model: &str, file: &str) -> String {
    format!("sounds/players/{model}/{file}")
}

/// Produces legacy Ogg/Wav lookup candidates for a stem or explicit sound name.
///
/// Inputs are normalized by [`normalize`]. If a trailing `.ogg` or `.wav` is
/// present, that stem is reused and the original format is tried first; for
/// `.wav` inputs the candidate order is WAV then OGG, and for `.ogg` it is OGG
/// then WAV. Extensionless names return OGG then WAV.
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

/// Normalizes a VFS-style asset name for comparison and candidate lookup.
///
/// This trims surrounding whitespace, removes leading `/` characters, replaces
/// backslashes with `/`, and applies ASCII lowercase conversion. It is the
/// same broad normalization used by asset path helpers, without testing a mount
/// or opening a file.
pub fn normalize(name: &str) -> String {
    name.trim()
        .trim_start_matches('/')
        .replace('\\', "/")
        .to_ascii_lowercase()
}

/// Canonical stock model, skin, and animation paths.
pub mod models {
    /// Default player IQM source model.
    pub const DEFAULT_PLAYER_MODEL: &str = "models/players/viciious/tris.iqm";
    /// Legacy skin applied by default to the stock IQM player model.
    pub const DEFAULT_PLAYER_SKIN: &str = "models/players/viciious/default.skin";
    /// Legacy standing/animation configuration for the stock player IQM.
    pub const DEFAULT_PLAYER_ANIMATION: &str = "models/players/viciious/animation.cfg";
    /// Generic ammo-box MD3 used for legacy ammo entities.
    pub const AMMO_BOX: &str = "models/items/ammo/ammobox/ammobox.md3";
    /// Strong ammo-pack MD3.
    pub const AMMO_PACK: &str = "models/items/ammo/pack/pack.md3";
    /// CTF flag-base MD3.
    pub const FLAG_BASE: &str = "models/objects/flag/flag_base.md3";
    /// CTF flag MD3 attached to `tag_flag1`.
    pub const FLAG: &str = "models/objects/flag/flag.md3";
    /// Default capture-area indicator MD3.
    pub const CAPTURE_INDICATOR: &str = "models/objects/capture_area/indicator.md3";
    /// Centered bomb MD3.
    pub const BOMB: &str = "models/objects/misc/bomb_centered.md3";
    /// Active centered-bomb MD3.
    pub const BOMB_ACTIVE: &str = "models/objects/misc/bomb_centered_active.md3";
    /// Gunblade barrel attachment MD3.
    pub const WEAPON_GUNBLADE_BARREL: &str = "models/weapons/gunblade/gunblade_barrel.md3";
    /// Instagun barrel attachment MD3.
    pub const WEAPON_INSTAGUN_BARREL: &str = "models/weapons/instagun/instagun_barrel.md3";
    /// Shockwave barrel attachment MD3.
    pub const WEAPON_SHOCKWAVE_BARREL: &str = "models/weapons/shockwave/shockwave_barrel.md3";
    /// Quad-damage powerup MD3.
    pub const QUAD: &str = "models/powerups/instant/quad.md3";
    /// Quad-damage glow/light MD3.
    pub const QUAD_LIGHT: &str = "models/powerups/instant/quad_light.md3";
    /// WarShell belt MD3.
    pub const WARSHELL_BELT: &str = "models/powerups/instant/warshell_belt.md3";
    /// WarShell sphere MD3.
    pub const WARSHELL_SPHERE: &str = "models/powerups/instant/warshell_sphere.md3";
    /// Regeneration powerup MD3.
    pub const REGEN: &str = "models/powerups/instant/regen.md3";
    /// Gunblade projectile blast MD3.
    pub const PROJECTILE_GUNBLADE: &str =
        "models/objects/projectile/gunblade/proj_gunbladeblast.md3";
    /// Strong grenade projectile MD3.
    pub const PROJECTILE_GRENADE: &str = "models/objects/projectile/glauncher/grenadestrong.md3";
    /// Strong rocket projectile MD3.
    pub const PROJECTILE_ROCKET: &str = "models/objects/projectile/rlauncher/rocket_strong.md3";
    /// Plasma-gun projectile MD3.
    pub const PROJECTILE_PLASMA: &str = "models/objects/projectile/plasmagun/proj_plasmagun.md3";
    /// Shockwave projectile MD3.
    pub const PROJECTILE_SHOCKWAVE: &str = "models/objects/projectile/shockwave/proj_shockwave.md3";
    /// Bullet hit-effect MD3.
    pub const HIT_BULLET: &str = "models/weapon_hits/bullet/hit_bullet.md3";
    /// Gunblade hit-explosion MD3.
    pub const HIT_GUNBLADE: &str = "models/weapon_hits/gunblade/hit_blastexp.md3";
    /// Plasma-gun hit-effect MD3.
    pub const HIT_PLASMA: &str = "models/weapon_hits/plasmagun/hit_plasmagun.md3";
    /// Lasergun hit-effect MD3.
    pub const HIT_LASER: &str = "models/weapon_hits/lasergun/hit_blastexp.md3";
    /// Electrobolt hit-effect MD3.
    pub const HIT_ELECTROBOLT: &str = "models/weapon_hits/electrobolt/hit_electrobolt.md3";
    /// Instagun hit-effect MD3.
    pub const HIT_INSTAGUN: &str = "models/weapon_hits/instagun/hit_instagun.md3";
}

/// Canonical stock shader names.
pub mod shaders {
    /// Rocket-explosion effect shader.
    pub const ROCKET_EXPLOSION: &str = "gfx/rocket_explosion";
    /// Rocket-explosion ring shader.
    pub const EXPLOSION_RING: &str = "gfx/misc/rlexplo_ring";
    /// Generic smoke-puff shader.
    pub const SMOKE_PUFF: &str = "gfx/misc/smokepuff";
    /// Rocket-smoke trail shader.
    pub const ROCKET_SMOKE: &str = "gfx/misc/rocketsmokepuff";
    /// Strong-rocket fire shader.
    pub const ROCKET_FIRE: &str = "gfx/misc/strong_rocket_fire";
    /// Grenade-trail smoke shader.
    pub const GRENADE_SMOKE: &str = "gfx/grenadetrail_smoke_puf";
    /// Generic flare shader name.
    pub const FLARE: &str = "flareShader";
    /// Beam-ring effect shader.
    pub const BEAM_RING: &str = "gfx/misc/beamring";
    /// Bullet-tracer/laser shader stem.
    pub const BULLET_TRACER: &str = "gfx/misc/laser";
    /// Lasergun beam shader.
    pub const LASER_BEAM: &str = "gfx/misc/laserbeam";
    /// Electrobolt beam shader.
    pub const ELECTRO_BEAM: &str = "gfx/misc/electro";
    /// Instagun beam shader.
    pub const INSTA_BEAM: &str = "gfx/misc/instagun";
}

/// Canonical stock world, weapon, pickup, and menu sound stems.
pub mod sounds {
    /// Teleporter arrival sound stem.
    pub const TELEPORT_IN: &str = "sounds/world/tele_in";
    /// Teleporter departure sound stem.
    pub const TELEPORT_OUT: &str = "sounds/world/tele_out";
    /// Jump-pad activation sound stem.
    pub const JUMPPAD: &str = "sounds/world/jumppad";
    /// Launch-pad activation sound stem.
    pub const LAUNCHPAD: &str = "sounds/world/launchpad";
    /// Failed wall-jump sound stem.
    pub const WALLJUMP_FAILED: &str = "sounds/world/ft_walljump_failed";
    /// Door-start movement sound stem.
    pub const DOOR_START: &str = "sounds/movers/door_start";
    /// Door-stop movement sound stem.
    pub const DOOR_STOP: &str = "sounds/movers/door_stop";
    /// Platform/elevator movement sound stem.
    pub const PLAT_MOVE: &str = "sounds/movers/elevator_move";
    /// Weapon-switch sound stem.
    pub const WEAPON_SWITCH: &str = "sounds/weapons/weapon_switch";
    /// Out-of-ammo sound stem.
    pub const WEAPON_NOAMMO: &str = "sounds/weapons/weapon_noammo";
    /// Strong gunblade fire sound stem.
    pub const GUNBLADE_FIRE: &str = "sounds/weapons/bladegun_strong_fire";
    /// Three strong gunblade hit sound stems.
    pub const GUNBLADE_HIT: [&str; 3] = [
        "sounds/weapons/bladegun_strong_hit_1",
        "sounds/weapons/bladegun_strong_hit_2",
        "sounds/weapons/bladegun_strong_hit_3",
    ];
    /// Machinegun fire sound stem.
    pub const MACHINEGUN_FIRE: &str = "sounds/weapons/machinegun_fire";
    /// Two bullet-ricochet sound stems.
    pub const BULLET_RICOCHET: [&str; 2] = ["sounds/weapons/ric1", "sounds/weapons/ric2"];
    /// Strong riotgun fire sound stem.
    pub const RIOTGUN_FIRE: &str = "sounds/weapons/riotgun_fire_strong";
    /// Strong riotgun hit sound stem.
    pub const RIOTGUN_HIT: &str = "sounds/weapons/riotgun_strong_hit";
    /// Strong grenade-launcher fire sound stem.
    pub const GRENADE_FIRE: &str = "sounds/weapons/grenlaunch_strong";
    /// Two strong grenade-bounce sound stems.
    pub const GRENADE_BOUNCE: [&str; 2] = [
        "sounds/weapons/gren_strong_bounce1",
        "sounds/weapons/gren_strong_bounce2",
    ];
    /// Two strong grenade-explosion sound stems.
    pub const GRENADE_EXPLOSION: [&str; 2] = [
        "sounds/weapons/gren_strong_explosion1",
        "sounds/weapons/gren_strong_explosion2",
    ];
    /// Strong rocket fire sound stem.
    pub const ROCKET_FIRE: &str = "sounds/weapons/rocket_fire_strong";
    /// Strong rocket flight sound stem.
    pub const ROCKET_FLY: &str = "sounds/weapons/rocket_fly_strong";
    /// Strong rocket explosion sound stem.
    pub const ROCKET_EXPLOSION: &str = "sounds/weapons/rocket_strong_explosion";
    /// Three strong plasmagun fire sound stems.
    pub const PLASMA_FIRE: [&str; 3] = [
        "sounds/weapons/plasmagun_strong1",
        "sounds/weapons/plasmagun_strong2",
        "sounds/weapons/plasmagun_strong3",
    ];
    /// Strong plasmagun flight sound stem.
    pub const PLASMA_FLY: &str = "sounds/weapons/plasmagun_strong_fly";
    /// Strong plasmagun explosion sound stem.
    pub const PLASMA_EXPLOSION: &str = "sounds/weapons/plasmagun_strong_explosion";
    /// Strong lasergun fire sound stem.
    pub const LASERGUN_FIRE: &str = "sounds/weapons/laser_strong_fire";
    /// Strong lasergun hum sound stem.
    pub const LASERGUN_HUM: &str = "sounds/weapons/laser_strong_hum";
    /// Strong lasergun stop sound stem.
    pub const LASERGUN_STOP: &str = "sounds/weapons/laser_strong_stop";
    /// Three strong lasergun hit sound stems.
    pub const LASERGUN_HIT: [&str; 3] = [
        "sounds/weapons/laser_hit0",
        "sounds/weapons/laser_hit1",
        "sounds/weapons/laser_hit2",
    ];
    /// Strong electrobolt fire sound stem.
    pub const ELECTROBOLT_FIRE: &str = "sounds/weapons/electrobolt_strong";
    /// Electrobolt hit sound stem.
    pub const ELECTROBOLT_HIT: &str = "sounds/weapons/electrobolt_hit";
    /// Strong instagun fire sound stem.
    pub const INSTAGUN_FIRE: &str = "sounds/weapons/instagun_strong";
    /// Four generic weapon-hit sound stems.
    pub const WEAPON_HIT: [&str; 4] = [
        "sounds/misc/hit_0",
        "sounds/misc/hit_1",
        "sounds/misc/hit_2",
        "sounds/misc/hit_3",
    ];
    /// Weapon-pickup sound stem.
    pub const PICKUP_WEAPON: &str = "sounds/items/weapon_pickup";
    /// Ammo-pickup sound stem.
    pub const PICKUP_AMMO: &str = "sounds/items/ammo_pickup";
    /// Armor-shard pickup sound stem.
    pub const PICKUP_ARMOR_SHARD: &str = "sounds/items/armor_shard";
    /// Green armor pickup sound stem.
    pub const PICKUP_ARMOR_GA: &str = "sounds/items/armor_green";
    /// Yellow armor pickup sound stem.
    pub const PICKUP_ARMOR_YA: &str = "sounds/items/armor_yellow";
    /// Red armor pickup sound stem.
    pub const PICKUP_ARMOR_RA: &str = "sounds/items/armor_red";
    /// Five-health pickup sound stem.
    pub const PICKUP_HEALTH_5: &str = "sounds/items/health_5";
    /// Twenty-five-health pickup sound stem.
    pub const PICKUP_HEALTH_25: &str = "sounds/items/health_25";
    /// Fifty-health pickup sound stem.
    pub const PICKUP_HEALTH_50: &str = "sounds/items/health_50";
    /// Mega-health pickup sound stem.
    pub const PICKUP_HEALTH_MEGA: &str = "sounds/items/megahealth";
    /// Quad-damage pickup sound stem.
    pub const PICKUP_QUAD: &str = "sounds/items/quad_pickup";
    /// WarShell pickup sound stem.
    pub const PICKUP_SHELL: &str = "sounds/items/shell_pickup";
    /// Regeneration pickup sound stem.
    pub const PICKUP_REGEN: &str = "sounds/items/regen_pickup";
    /// Generic item respawn sound stem.
    pub const RESPAWN_ITEM: &str = "sounds/items/item_spawn";
    /// Quad-damage respawn sound stem.
    pub const RESPAWN_QUAD: &str = "sounds/items/quad_spawn";
    /// WarShell respawn sound stem.
    pub const RESPAWN_SHELL: &str = "sounds/items/shell_spawn";
    /// Regeneration respawn sound stem.
    pub const RESPAWN_REGEN: &str = "sounds/items/regen_spawn";
    /// Menu confirmation sound stem.
    pub const MENU_OK: &str = "sounds/menu/ok";
    /// Built-in required stock sound stems, excluding separately expanded variants.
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
