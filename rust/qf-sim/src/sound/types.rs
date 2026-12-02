//! Device-free sound event types and stock asset paths.
//!
//! A [`crate::sound::SoundEvent`] describes what a client audio system should play; it carries
//! no audio sink, samples, or real-time clock.  World positions use
//! [`qf_math::Vec3`] game units, and volume and attenuation remain the legacy
//! simulation-facing values chosen by the emitting rule.

use qf_math::Vec3;

/// Disables distance attenuation so the sound position is treated as local.
pub const ATTN_NONE: f32 = 0.0;
/// Legacy distant attenuation factor.
pub const ATTN_DISTANT: f32 = 0.5;
/// Default normal-distance attenuation factor.
pub const ATTN_NORM: f32 = 1.0;
/// Legacy idle/ambient attenuation factor.
pub const ATTN_IDLE: f32 = 2.5;
/// Legacy static/world-object attenuation factor.
pub const ATTN_STATIC: f32 = 5.0;
/// Legacy whispered/near-distance attenuation factor.
pub const ATTN_WHISPER: f32 = 10.0;

/// Legacy entity channels. A non-`Auto` channel replaces the sound already playing on
/// the same entity and channel.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum SoundChannel {
    /// General channel with no special replacement grouping.
    Auto,
    /// Channel used for pain or fall sounds.
    Pain,
    /// Channel used for voice/jump/wall-jump sounds.
    Voice,
    /// Channel used for item and weapon-switch pickup sounds.
    Item,
    /// Channel used for body, jump, and movement sounds.
    Body,
    /// Channel used for muzzle-flash-family sounds.
    MuzzleFlash,
}

/// Sounds that depend on the player model (`*jump_1` and friends in legacy content).
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum PlayerSound {
    /// Normal jump/double-jump/launch voice.
    Jump,
    /// Dash movement voice.
    Dash,
    /// Wall-jump voice.
    WallJump,
    /// Landing grunt.
    Fall(
        /// Severity index: 0 is light, 1 is moderate, and 2 is heavy.
        u8,
    ),
}

/// Asset identity for a concrete or player-model-dependent sound.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum SoundName {
    /// Asset path without a mandatory extension.
    ///
    /// An example is `sounds/world/tele_in`.
    Path(
        /// The asset path string.
        String,
    ),
    /// Player-model sound resolved by a client using the selected model.
    Player(
        /// The player movement sound category and optional severity.
        PlayerSound,
    ),
}

/// Whether a sound is listener-local or positioned in world coordinates.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum SoundPosition {
    /// Heard at full volume, centered, wherever the listener is.
    Local,
    /// Positioned in the world with a caller-supplied legacy attenuation factor.
    /// Speaker helpers map [`crate::sound::ATTN_NONE`] to `Local` instead of
    /// constructing this world variant.
    World {
        /// World/game-unit origin of the positioned sound.
        origin: Vec3,
        /// Legacy distance attenuation factor, such as [`crate::sound::ATTN_NORM`].
        attenuation: f32,
    },
}

/// One device-free playback or loop-control request.
#[derive(Clone, Debug, PartialEq)]
pub enum SoundEvent {
    /// Starts or replaces a one-shot sound.
    Play {
        /// Asset or player-model sound to play.
        sound: SoundName,
        /// Local or world positioning of the sound.
        position: SoundPosition,
        /// Base volume; this is independent of listener distance.
        volume: f32,
        /// Legacy entity/channel replacement behavior.
        channel: SoundChannel,
    },
    /// Starts (or restarts) a looping sound identified by `key`.
    LoopStart {
        /// Stable loop identity used to find and replace an existing loop.
        key: u32,
        /// Asset or player-model sound used for the loop.
        sound: SoundName,
        /// Local or world positioning of the loop.
        position: SoundPosition,
        /// Base volume of the loop.
        volume: f32,
    },
    /// Stops the loop identified by `key`.
    LoopStop {
        /// Stable loop identity to stop.
        key: u32,
    },
}

/// Teleporter entering sound asset path.
pub const SOUND_TELEPORT_IN: &str = qf_content::assets::paths::sounds::TELEPORT_IN;
/// Teleporter exiting sound asset path.
pub const SOUND_TELEPORT_OUT: &str = qf_content::assets::paths::sounds::TELEPORT_OUT;
/// Jump-pad pad-explosion sound asset path.
pub const SOUND_JUMPPAD: &str = qf_content::assets::paths::sounds::JUMPPAD;
/// Launch-pad sound asset path.
pub const SOUND_LAUNCHPAD: &str = qf_content::assets::paths::sounds::LAUNCHPAD;
/// Failed wall-jump sound asset path.
pub const SOUND_WALLJUMP_FAILED: &str = qf_content::assets::paths::sounds::WALLJUMP_FAILED;

/// Local weapon-switch sound asset path.
pub const SOUND_WEAPON_SWITCH: &str = qf_content::assets::paths::sounds::WEAPON_SWITCH;
/// Local no-ammunition click sound asset path.
pub const SOUND_WEAPON_NOAMMO: &str = qf_content::assets::paths::sounds::WEAPON_NOAMMO;
/// Gunblade fire sound asset path.
pub const SOUND_GUNBLADE_FIRE: &str = qf_content::assets::paths::sounds::GUNBLADE_FIRE;
/// Gunblade impact sound variants.
pub const SOUND_GUNBLADE_HIT: [&str; 3] = qf_content::assets::paths::sounds::GUNBLADE_HIT;
/// Machinegun fire sound asset path.
pub const SOUND_MACHINEGUN_FIRE: &str = qf_content::assets::paths::sounds::MACHINEGUN_FIRE;
/// Machinegun world-ricochet sound variants.
pub const SOUND_BULLET_RICOCHET: [&str; 2] = qf_content::assets::paths::sounds::BULLET_RICOCHET;
/// Riotgun fire sound asset path.
pub const SOUND_RIOTGUN_FIRE: &str = qf_content::assets::paths::sounds::RIOTGUN_FIRE;
/// Riotgun impact sound asset path.
pub const SOUND_RIOTGUN_HIT: &str = qf_content::assets::paths::sounds::RIOTGUN_HIT;
/// Grenade-launcher fire sound asset path.
pub const SOUND_GRENADE_FIRE: &str = qf_content::assets::paths::sounds::GRENADE_FIRE;
/// Grenade bounce sound variants.
pub const SOUND_GRENADE_BOUNCE: [&str; 2] = qf_content::assets::paths::sounds::GRENADE_BOUNCE;
/// Grenade explosion sound variants.
pub const SOUND_GRENADE_EXPLOSION: [&str; 2] = qf_content::assets::paths::sounds::GRENADE_EXPLOSION;
/// Rocket-launcher fire sound asset path.
pub const SOUND_ROCKET_FIRE: &str = qf_content::assets::paths::sounds::ROCKET_FIRE;
/// Rocket in-flight loop asset path.
pub const SOUND_ROCKET_FLY: &str = qf_content::assets::paths::sounds::ROCKET_FLY;
/// Rocket explosion sound asset path.
pub const SOUND_ROCKET_EXPLOSION: &str = qf_content::assets::paths::sounds::ROCKET_EXPLOSION;
/// Plasmagun fire sound variants.
pub const SOUND_PLASMA_FIRE: [&str; 3] = qf_content::assets::paths::sounds::PLASMA_FIRE;
/// Plasmagun in-flight loop asset path.
pub const SOUND_PLASMA_FLY: &str = qf_content::assets::paths::sounds::PLASMA_FLY;
/// Plasmagun explosion sound asset path.
pub const SOUND_PLASMA_EXPLOSION: &str = qf_content::assets::paths::sounds::PLASMA_EXPLOSION;
/// Lasergun fire/transient sound asset path.
pub const SOUND_LASERGUN_FIRE: &str = qf_content::assets::paths::sounds::LASERGUN_FIRE;
/// Lasergun sustained-beam loop asset path.
pub const SOUND_LASERGUN_HUM: &str = qf_content::assets::paths::sounds::LASERGUN_HUM;
/// Lasergun beam-stop sound asset path.
pub const SOUND_LASERGUN_STOP: &str = qf_content::assets::paths::sounds::LASERGUN_STOP;
/// Lasergun target-hit sound variants.
pub const SOUND_LASERGUN_HIT: [&str; 3] = qf_content::assets::paths::sounds::LASERGUN_HIT;
/// Electrobolt and shockwave fire sound asset path.
pub const SOUND_ELECTROBOLT_FIRE: &str = qf_content::assets::paths::sounds::ELECTROBOLT_FIRE;
/// Electrobolt/instagun impact sound asset path.
pub const SOUND_ELECTROBOLT_HIT: &str = qf_content::assets::paths::sounds::ELECTROBOLT_HIT;
/// Instagun fire sound asset path.
pub const SOUND_INSTAGUN_FIRE: &str = qf_content::assets::paths::sounds::INSTAGUN_FIRE;
/// Hit-confirmation tiers in light-to-heavy order.
pub const SOUND_WEAPON_HIT: [&str; 4] = qf_content::assets::paths::sounds::WEAPON_HIT;
/// Weapon pickup sound asset path.
pub const SOUND_PICKUP_WEAPON: &str = qf_content::assets::paths::sounds::PICKUP_WEAPON;
/// Ammunition pickup sound asset path.
pub const SOUND_PICKUP_AMMO: &str = qf_content::assets::paths::sounds::PICKUP_AMMO;
/// Armor-shard pickup sound asset path.
pub const SOUND_PICKUP_ARMOR_SHARD: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_SHARD;
/// Green armor pickup sound asset path.
pub const SOUND_PICKUP_ARMOR_GA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_GA;
/// Yellow armor pickup sound asset path.
pub const SOUND_PICKUP_ARMOR_YA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_YA;
/// Red armor pickup sound asset path.
pub const SOUND_PICKUP_ARMOR_RA: &str = qf_content::assets::paths::sounds::PICKUP_ARMOR_RA;
/// 5-health pickup sound asset path.
pub const SOUND_PICKUP_HEALTH_5: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_5;
/// 25-health pickup sound asset path.
pub const SOUND_PICKUP_HEALTH_25: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_25;
/// 50-health pickup sound asset path.
pub const SOUND_PICKUP_HEALTH_50: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_50;
/// Mega-health pickup sound asset path.
pub const SOUND_PICKUP_HEALTH_MEGA: &str = qf_content::assets::paths::sounds::PICKUP_HEALTH_MEGA;
/// Quad-damage pickup sound asset path.
pub const SOUND_PICKUP_QUAD: &str = qf_content::assets::paths::sounds::PICKUP_QUAD;
/// WarShell pickup sound asset path.
pub const SOUND_PICKUP_SHELL: &str = qf_content::assets::paths::sounds::PICKUP_SHELL;
/// Regeneration pickup sound asset path.
pub const SOUND_PICKUP_REGEN: &str = qf_content::assets::paths::sounds::PICKUP_REGEN;
/// Generic item respawn sound asset path.
pub const SOUND_RESPAWN_ITEM: &str = qf_content::assets::paths::sounds::RESPAWN_ITEM;
/// Quad-damage respawn sound asset path.
pub const SOUND_RESPAWN_QUAD: &str = qf_content::assets::paths::sounds::RESPAWN_QUAD;
/// WarShell respawn sound asset path.
pub const SOUND_RESPAWN_SHELL: &str = qf_content::assets::paths::sounds::RESPAWN_SHELL;
/// Regeneration respawn sound asset path.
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
