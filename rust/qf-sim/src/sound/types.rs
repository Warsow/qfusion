use qf_math::Vec3;

pub const ATTN_NONE: f32 = 0.0;
pub const ATTN_DISTANT: f32 = 0.5;
pub const ATTN_NORM: f32 = 1.0;
pub const ATTN_IDLE: f32 = 2.5;
pub const ATTN_STATIC: f32 = 5.0;
pub const ATTN_WHISPER: f32 = 10.0;

/// Legacy entity channels. A non-`Auto` channel replaces the sound already playing on
/// the same entity and channel.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum SoundChannel {
    Auto,
    Pain,
    Voice,
    Item,
    Body,
    MuzzleFlash,
}

/// Sounds that depend on the player model (`*jump_1` and friends in legacy content).
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum PlayerSound {
    Jump,
    Dash,
    WallJump,
    /// Landing grunt; 0 is a light landing, 2 the heaviest.
    Fall(u8),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum SoundName {
    /// Asset path without a mandatory extension, e.g. `sounds/world/tele_in`.
    Path(String),
    Player(PlayerSound),
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum SoundPosition {
    /// Heard at full volume, centered, wherever the listener is.
    Local,
    /// Positioned in the world with the legacy distance rolloff factor. An
    /// attenuation of zero behaves like `Local`.
    World { origin: Vec3, attenuation: f32 },
}

#[derive(Clone, Debug, PartialEq)]
pub enum SoundEvent {
    Play {
        sound: SoundName,
        position: SoundPosition,
        volume: f32,
        channel: SoundChannel,
    },
    /// Starts (or restarts) a looping sound identified by `key`.
    LoopStart {
        key: u32,
        sound: SoundName,
        position: SoundPosition,
        volume: f32,
    },
    LoopStop {
        key: u32,
    },
}

pub const SOUND_TELEPORT_IN: &str = qf_content::assets::paths::sounds::TELEPORT_IN;
pub const SOUND_TELEPORT_OUT: &str = qf_content::assets::paths::sounds::TELEPORT_OUT;
pub const SOUND_JUMPPAD: &str = qf_content::assets::paths::sounds::JUMPPAD;
pub const SOUND_LAUNCHPAD: &str = qf_content::assets::paths::sounds::LAUNCHPAD;
pub const SOUND_WALLJUMP_FAILED: &str = qf_content::assets::paths::sounds::WALLJUMP_FAILED;

pub const SOUND_WEAPON_SWITCH: &str = qf_content::assets::paths::sounds::WEAPON_SWITCH;
pub const SOUND_WEAPON_NOAMMO: &str = qf_content::assets::paths::sounds::WEAPON_NOAMMO;
pub const SOUND_GUNBLADE_FIRE: &str = qf_content::assets::paths::sounds::GUNBLADE_FIRE;
pub const SOUND_GUNBLADE_HIT: [&str; 3] = qf_content::assets::paths::sounds::GUNBLADE_HIT;
pub const SOUND_MACHINEGUN_FIRE: &str = qf_content::assets::paths::sounds::MACHINEGUN_FIRE;
pub const SOUND_BULLET_RICOCHET: [&str; 2] = qf_content::assets::paths::sounds::BULLET_RICOCHET;
pub const SOUND_RIOTGUN_FIRE: &str = qf_content::assets::paths::sounds::RIOTGUN_FIRE;
pub const SOUND_RIOTGUN_HIT: &str = qf_content::assets::paths::sounds::RIOTGUN_HIT;
pub const SOUND_GRENADE_FIRE: &str = qf_content::assets::paths::sounds::GRENADE_FIRE;
pub const SOUND_GRENADE_BOUNCE: [&str; 2] = qf_content::assets::paths::sounds::GRENADE_BOUNCE;
pub const SOUND_GRENADE_EXPLOSION: [&str; 2] = qf_content::assets::paths::sounds::GRENADE_EXPLOSION;
pub const SOUND_ROCKET_FIRE: &str = qf_content::assets::paths::sounds::ROCKET_FIRE;
pub const SOUND_ROCKET_FLY: &str = qf_content::assets::paths::sounds::ROCKET_FLY;
pub const SOUND_ROCKET_EXPLOSION: &str = qf_content::assets::paths::sounds::ROCKET_EXPLOSION;
pub const SOUND_PLASMA_FIRE: [&str; 3] = qf_content::assets::paths::sounds::PLASMA_FIRE;
pub const SOUND_PLASMA_FLY: &str = qf_content::assets::paths::sounds::PLASMA_FLY;
pub const SOUND_PLASMA_EXPLOSION: &str = qf_content::assets::paths::sounds::PLASMA_EXPLOSION;
pub const SOUND_LASERGUN_FIRE: &str = qf_content::assets::paths::sounds::LASERGUN_FIRE;
pub const SOUND_LASERGUN_HUM: &str = qf_content::assets::paths::sounds::LASERGUN_HUM;
pub const SOUND_LASERGUN_STOP: &str = qf_content::assets::paths::sounds::LASERGUN_STOP;
pub const SOUND_LASERGUN_HIT: [&str; 3] = qf_content::assets::paths::sounds::LASERGUN_HIT;
pub const SOUND_ELECTROBOLT_FIRE: &str = qf_content::assets::paths::sounds::ELECTROBOLT_FIRE;
pub const SOUND_ELECTROBOLT_HIT: &str = qf_content::assets::paths::sounds::ELECTROBOLT_HIT;
pub const SOUND_INSTAGUN_FIRE: &str = qf_content::assets::paths::sounds::INSTAGUN_FIRE;
pub const SOUND_WEAPON_HIT: [&str; 4] = qf_content::assets::paths::sounds::WEAPON_HIT;
pub const SOUND_PICKUP_WEAPON: &str = qf_content::assets::paths::sounds::PICKUP_WEAPON;
pub const SOUND_PICKUP_AMMO: &str = qf_content::assets::paths::sounds::PICKUP_AMMO;
pub const SOUND_PICKUP_ARMOR_SHARD: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_SHARD;
pub const SOUND_PICKUP_ARMOR_GA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_GA;
pub const SOUND_PICKUP_ARMOR_YA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_YA;
pub const SOUND_PICKUP_ARMOR_RA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_RA;
pub const SOUND_PICKUP_HEALTH_5: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_5;
pub const SOUND_PICKUP_HEALTH_25: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_25;
pub const SOUND_PICKUP_HEALTH_50: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_50;
pub const SOUND_PICKUP_HEALTH_MEGA: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_MEGA;
pub const SOUND_PICKUP_QUAD: &str = qf_content::assets::paths::sounds::PICKUP_QUAD;
pub const SOUND_PICKUP_SHELL: &str = qf_content::assets::paths::sounds::PICKUP_SHELL;
pub const SOUND_PICKUP_REGEN: &str = qf_content::assets::paths::sounds::PICKUP_REGEN;
pub const SOUND_RESPAWN_ITEM: &str = qf_content::assets::paths::sounds::RESPAWN_ITEM;
pub const SOUND_RESPAWN_QUAD: &str = qf_content::assets::paths::sounds::RESPAWN_QUAD;
pub const SOUND_RESPAWN_SHELL: &str = qf_content::assets::paths::sounds::RESPAWN_SHELL;
pub const SOUND_RESPAWN_REGEN: &str = qf_content::assets::paths::sounds::RESPAWN_REGEN;

/// Every stock weapon, projectile, impact, hit-confirmation, and pickup sound path, for
/// preloading and content audits.
pub const WEAPON_AND_ITEM_SOUNDS: &[&str] = &[
    SOUND_WEAPON_SWITCH,
    SOUND_WEAPON_NOAMMO,
    SOUND_GUNBLADE_FIRE,
    SOUND_GUNBLADE_HIT[0],
    SOUND_GUNBLADE_HIT[1],
    SOUND_GUNBLADE_HIT[2],
    SOUND_MACHINEGUN_FIRE,
    SOUND_BULLET_RICOCHET[0],
    SOUND_BULLET_RICOCHET[1],
    SOUND_RIOTGUN_FIRE,
    SOUND_RIOTGUN_HIT,
    SOUND_GRENADE_FIRE,
    SOUND_GRENADE_BOUNCE[0],
    SOUND_GRENADE_BOUNCE[1],
    SOUND_GRENADE_EXPLOSION[0],
    SOUND_GRENADE_EXPLOSION[1],
    SOUND_ROCKET_FIRE,
    SOUND_ROCKET_FLY,
    SOUND_ROCKET_EXPLOSION,
    SOUND_PLASMA_FIRE[0],
    SOUND_PLASMA_FIRE[1],
    SOUND_PLASMA_FIRE[2],
    SOUND_PLASMA_FLY,
    SOUND_PLASMA_EXPLOSION,
    SOUND_LASERGUN_FIRE,
    SOUND_LASERGUN_HUM,
    SOUND_LASERGUN_STOP,
    SOUND_LASERGUN_HIT[0],
    SOUND_LASERGUN_HIT[1],
    SOUND_LASERGUN_HIT[2],
    SOUND_ELECTROBOLT_FIRE,
    SOUND_ELECTROBOLT_HIT,
    SOUND_INSTAGUN_FIRE,
    SOUND_WEAPON_HIT[0],
    SOUND_WEAPON_HIT[1],
    SOUND_WEAPON_HIT[2],
    SOUND_WEAPON_HIT[3],
    SOUND_PICKUP_WEAPON,
    SOUND_PICKUP_AMMO,
    SOUND_PICKUP_ARMOR_SHARD,
    SOUND_PICKUP_ARMOR_GA,
    SOUND_PICKUP_ARMOR_YA,
    SOUND_PICKUP_ARMOR_RA,
    SOUND_PICKUP_HEALTH_5,
    SOUND_PICKUP_HEALTH_25,
    SOUND_PICKUP_HEALTH_50,
    SOUND_PICKUP_HEALTH_MEGA,
    SOUND_PICKUP_QUAD,
    SOUND_PICKUP_SHELL,
    SOUND_PICKUP_REGEN,
    SOUND_RESPAWN_ITEM,
    SOUND_RESPAWN_QUAD,
    SOUND_RESPAWN_SHELL,
    SOUND_RESPAWN_REGEN,
];

pub(super) fn local(sound: SoundName, channel: SoundChannel) -> SoundEvent {
    SoundEvent::Play {
        sound,
        position: SoundPosition::Local,
        volume: 1.0,
        channel,
    }
}
