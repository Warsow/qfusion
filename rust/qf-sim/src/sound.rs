//! Device-independent sound requests emitted by the simulation.
//!
//! The engine never touches an audio device: it produces [`SoundEvent`]s and the
//! client decides how (and whether) to play them. Attenuation values are the legacy
//! OpenAL rolloff factors from `gs_public.h` (`S_DEFAULT_ATTENUATION_MODEL 3`).

use std::collections::{BTreeMap, BTreeSet};

use crate::combat::items::{ItemId, ItemKind, Powerup};
use crate::combat::pickups::PickupEvent;
use crate::combat::{Inventory, Projectile, WeaponEvent, WeaponId};
use crate::entities::TriggerEvent;
use crate::movement::pmove::{PmEvent, PredictedEvent};
use qf_content::bsp::entities::Entity;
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

fn local(sound: SoundName, channel: SoundChannel) -> SoundEvent {
    SoundEvent::Play {
        sound,
        position: SoundPosition::Local,
        volume: 1.0,
        channel,
    }
}

/// Maps a movement event of the local player to its sound, following `cg_main.cpp`.
pub fn sound_for_pmove_event(event: PredictedEvent) -> SoundEvent {
    match event.event {
        PmEvent::Jump | PmEvent::DoubleJump | PmEvent::JumpPad => {
            local(SoundName::Player(PlayerSound::Jump), SoundChannel::Body)
        }
        PmEvent::Dash => local(SoundName::Player(PlayerSound::Dash), SoundChannel::Body),
        PmEvent::WallJump => local(SoundName::Player(PlayerSound::WallJump), SoundChannel::Body),
        PmEvent::WallJumpFailed => local(
            SoundName::Path(SOUND_WALLJUMP_FAILED.into()),
            SoundChannel::Body,
        ),
        PmEvent::Fall => {
            let severity = match event.parameter {
                d if d > 10 => 2,
                d if d > 0 => 1,
                _ => 0,
            };
            local(
                SoundName::Player(PlayerSound::Fall(severity)),
                SoundChannel::Pain,
            )
        }
    }
}

/// Sounds for gameplay triggers. The trigger system (jump pads, teleporters) calls
/// these when it fires so the client only ever consumes [`SoundEvent`]s.
pub fn jump_pad_sounds(origin: Vec3) -> [SoundEvent; 2] {
    [
        local(SoundName::Player(PlayerSound::Jump), SoundChannel::Body),
        SoundEvent::Play {
            sound: SoundName::Path(SOUND_JUMPPAD.into()),
            position: SoundPosition::World {
                origin,
                attenuation: ATTN_NORM,
            },
            volume: 1.0,
            channel: SoundChannel::Auto,
        },
    ]
}

pub fn teleport_sound(origin: Vec3, entering: bool) -> SoundEvent {
    SoundEvent::Play {
        sound: SoundName::Path(
            if entering {
                SOUND_TELEPORT_IN
            } else {
                SOUND_TELEPORT_OUT
            }
            .into(),
        ),
        position: SoundPosition::World {
            origin,
            attenuation: ATTN_NORM,
        },
        volume: 1.0,
        channel: SoundChannel::Auto,
    }
}

/// Sounds for a trigger event. `from` is the player's position before the frame ran
/// and `to` the position after it (they differ for teleporters).
pub fn sounds_for_trigger_event(event: &TriggerEvent, from: Vec3, to: Vec3) -> Vec<SoundEvent> {
    match event {
        // The player's jump voice comes from the pmove JumpPad event.
        TriggerEvent::JumpPad { .. } => {
            let [_, pad] = jump_pad_sounds(from);
            vec![pad]
        }
        TriggerEvent::Teleport { .. } => {
            vec![teleport_sound(from, false), teleport_sound(to, true)]
        }
        _ => Vec::new(),
    }
}

pub const SPEAKER_LOOPED_ON: u32 = 1;
pub const SPEAKER_LOOPED_OFF: u32 = 2;
pub const SPEAKER_GLOBAL: u32 = 4;
pub const SPEAKER_RELATIVE: u32 = 8;
pub const SPEAKER_ACTIVATOR: u32 = 16;

#[derive(Clone, Debug, PartialEq)]
pub struct Speaker {
    /// Index into the map entity list; stable key for loop state and triggering.
    pub entity: usize,
    pub targetname: Option<String>,
    pub origin: Vec3,
    pub noise: String,
    pub volume: f32,
    pub attenuation: f32,
    pub spawnflags: u32,
    pub looping_on: bool,
}

impl Speaker {
    pub fn from_entity(index: usize, entity: &Entity) -> Result<Option<Self>, SpeakerWarning> {
        if !entity
            .get("classname")
            .is_some_and(|c| c.eq_ignore_ascii_case("target_speaker"))
        {
            return Ok(None);
        }
        let noise = entity.get("noise").map(str::trim).unwrap_or_default();
        if noise.is_empty() {
            return Err(SpeakerWarning {
                entity: index,
                message: "target_speaker with no noise".into(),
            });
        }
        let Some(origin) = entity.get("origin").and_then(parse_origin) else {
            return Err(SpeakerWarning {
                entity: index,
                message: format!("target_speaker {noise} has no valid origin"),
            });
        };
        let spawnflags = entity
            .get("spawnflags")
            .and_then(|v| v.trim().parse::<u32>().ok())
            .unwrap_or(0);
        let attenuation = match entity.get("attenuation").map(|v| v.trim().parse::<f32>()) {
            _ if spawnflags & SPEAKER_GLOBAL != 0 => ATTN_NONE,
            Some(Ok(-1.0)) => ATTN_NONE,
            Some(Ok(a)) if a.is_finite() && a > 0.0 => a,
            _ => ATTN_NORM,
        };
        let volume = match entity.get("volume").map(|v| v.trim().parse::<f32>()) {
            Some(Ok(v)) if v.is_finite() && v > 0.0 => v.min(1.0),
            _ => 1.0,
        };
        Ok(Some(Self {
            entity: index,
            targetname: entity.get("targetname").map(str::to_string),
            origin,
            noise: noise.to_string(),
            volume,
            attenuation,
            spawnflags,
            looping_on: spawnflags & SPEAKER_LOOPED_ON != 0,
        }))
    }

    pub fn is_looping(&self) -> bool {
        self.spawnflags & (SPEAKER_LOOPED_ON | SPEAKER_LOOPED_OFF) != 0
    }

    fn position(&self) -> SoundPosition {
        if self.attenuation == ATTN_NONE {
            SoundPosition::Local
        } else {
            SoundPosition::World {
                origin: self.origin,
                attenuation: self.attenuation,
            }
        }
    }

    pub fn loop_start(&self) -> SoundEvent {
        SoundEvent::LoopStart {
            key: self.entity as u32,
            sound: SoundName::Path(self.noise.clone()),
            position: self.position(),
            volume: self.volume,
        }
    }

    pub fn loop_stop(&self) -> SoundEvent {
        SoundEvent::LoopStop {
            key: self.entity as u32,
        }
    }

    pub fn trigger(&mut self, activator_origin: Option<Vec3>) -> SoundEvent {
        if self.is_looping() {
            self.looping_on = !self.looping_on;
            return if self.looping_on {
                self.loop_start()
            } else {
                self.loop_stop()
            };
        }
        let position = if self.spawnflags & SPEAKER_RELATIVE != 0 {
            SoundPosition::World {
                origin: activator_origin.unwrap_or(self.origin),
                attenuation: self.attenuation,
            }
        } else if self.spawnflags & SPEAKER_ACTIVATOR != 0 {
            SoundPosition::Local
        } else {
            self.position()
        };
        SoundEvent::Play {
            sound: SoundName::Path(self.noise.clone()),
            position,
            volume: self.volume,
            channel: if self.spawnflags & SPEAKER_RELATIVE != 0 {
                SoundChannel::Voice
            } else {
                SoundChannel::Auto
            },
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpeakerWarning {
    pub entity: usize,
    pub message: String,
}

/// `target_speaker` entities of a map with their runtime loop state.
#[derive(Clone, Debug, Default)]
pub struct SpeakerSet {
    pub speakers: Vec<Speaker>,
    pub warnings: Vec<SpeakerWarning>,
}

fn parse_origin(value: &str) -> Option<Vec3> {
    Vec3::parse(value)
}

impl SpeakerSet {
    /// Mirrors `SP_target_speaker`: entities without a noise are skipped, attenuation `-1`
    /// or the GLOBAL flag disables distance rolloff, and an unset attenuation means
    /// `ATTN_NORM`.
    pub fn from_entities(entities: &[Entity]) -> Self {
        let mut set = Self::default();
        for (index, entity) in entities.iter().enumerate() {
            match Speaker::from_entity(index, entity) {
                Ok(Some(speaker)) => set.speakers.push(speaker),
                Ok(None) => {}
                Err(warning) => set.warnings.push(warning),
            }
        }
        set
    }
    /// Events needed at map start: every pre-started loop.
    pub fn initial_events(&self) -> Vec<SoundEvent> {
        self.speakers
            .iter()
            .filter(|s| s.looping_on)
            .map(Speaker::loop_start)
            .collect()
    }

    /// Activates every speaker with this targetname. Looping speakers toggle; others
    /// play once. `activator_origin` is used for the RELATIVE flag.
    pub fn trigger(&mut self, targetname: &str, activator_origin: Vec3) -> Vec<SoundEvent> {
        let mut events = Vec::new();
        for speaker in &mut self.speakers {
            if speaker.targetname.as_deref() != Some(targetname) {
                continue;
            }
            events.push(speaker.trigger(Some(activator_origin)));
        }
        events
    }
}

pub const SOUND_DOOR_START: &str = qf_content::assets::paths::sounds::DOOR_START;
pub const SOUND_DOOR_STOP: &str = qf_content::assets::paths::sounds::DOOR_STOP;
pub const SOUND_PLAT_MOVE: &str = qf_content::assets::paths::sounds::PLAT_MOVE;

/// Loop keys of movers are tagged so they never collide with speaker keys.
const MOVER_LOOP_TAG: u32 = 0x8000_0000;
/// A mover that has not changed pose for this long counts as stopped.
const MOVER_IDLE_SECONDS: f32 = 0.1;

/// One mover's sounds; `None` means silent.
#[derive(Clone, Debug, PartialEq)]
pub struct MoverSound {
    pub entity: usize,
    pub model: usize,
    /// Center of the brush model at rest, relative to the pose origin.
    pub center: Vec3,
    pub start: Option<String>,
    pub stop: Option<String>,
    pub moving: Option<String>,
}

impl MoverSound {
    pub fn from_entity_with_bounds(
        index: usize,
        entity: &Entity,
        model_bounds: impl FnOnce(usize) -> Option<(Vec3, Vec3)>,
    ) -> Option<Self> {
        let defaults = match entity
            .get("classname")
            .unwrap_or_default()
            .to_ascii_lowercase()
            .as_str()
        {
            "func_door" | "func_door_rotating" => {
                (Some(SOUND_DOOR_START), Some(SOUND_DOOR_STOP), None)
            }
            "func_plat" => (None, None, Some(SOUND_PLAT_MOVE)),
            _ => return None,
        };
        let model = entity
            .get("model")
            .and_then(|m| m.strip_prefix('*'))
            .and_then(|m| m.parse::<usize>().ok())
            .filter(|&m| m != 0)?;
        let center = model_bounds(model).map_or(Vec3::ZERO, |(mins, maxs)| (mins + maxs) * 0.5);
        let sound = Self {
            entity: index,
            model,
            center,
            start: mover_noise(entity, "noise_start", defaults.0),
            stop: mover_noise(entity, "noise_stop", defaults.1),
            moving: mover_noise(entity, "noise", defaults.2),
        };
        (sound.start.is_some() || sound.stop.is_some() || sound.moving.is_some()).then_some(sound)
    }
}
/// Door, plat and rotating-door sounds. Derived on the client from pose changes, so the
/// simulation stays free of audio concerns.
#[derive(Debug, Default)]
pub struct MoverSounds {
    movers: Vec<MoverSound>,
    state: Vec<MoverState>,
}

#[derive(Debug, Default, Clone)]
struct MoverState {
    last: Option<(Vec3, Vec3)>,
    moving: bool,
    idle: f32,
}

fn mover_noise(entity: &Entity, key: &str, default: Option<&str>) -> Option<String> {
    match entity.get(key) {
        Some("silent") => None,
        Some(v) if v != "default" && !v.is_empty() => Some(v.to_string()),
        _ => default.map(str::to_string),
    }
}

impl MoverSounds {
    /// `bounds` are the `(mins, maxs)` of each BSP submodel.
    pub fn from_entities(entities: &[Entity], bounds: &[([f32; 3], [f32; 3])]) -> Self {
        let movers = entities
            .iter()
            .enumerate()
            .filter_map(|(index, entity)| {
                MoverSound::from_entity_with_bounds(index, entity, |model| {
                    bounds
                        .get(model)
                        .map(|(mins, maxs)| (Vec3::from_array(*mins), Vec3::from_array(*maxs)))
                })
            })
            .collect();
        Self::from_specs(movers)
    }

    pub fn from_specs(movers: Vec<MoverSound>) -> Self {
        let state = vec![MoverState::default(); movers.len()];
        Self { movers, state }
    }
    pub fn sounds(&self) -> &[MoverSound] {
        &self.movers
    }

    /// Diffs this frame's poses against the previous ones. `dt` is the frame time in seconds.
    pub fn update(&mut self, poses: &[crate::entities::MoverPose], dt: f32) -> Vec<SoundEvent> {
        let mut events = Vec::new();
        for (mover, state) in self.movers.iter().zip(self.state.iter_mut()) {
            let Some(pose) = poses.iter().find(|p| p.entity == mover.entity) else {
                continue;
            };
            let now = (pose.origin, pose.angles);
            let changed = state.last.is_some_and(|last| last != now);
            state.last = Some(now);
            let position = SoundPosition::World {
                origin: pose.origin + mover.center,
                attenuation: ATTN_STATIC,
            };
            let play = |name: &Option<String>| {
                name.as_ref().map(|n| SoundEvent::Play {
                    sound: SoundName::Path(n.clone()),
                    position,
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                })
            };
            let key = mover.entity as u32 | MOVER_LOOP_TAG;
            if changed {
                state.idle = 0.0;
                if !state.moving {
                    state.moving = true;
                    events.extend(play(&mover.start));
                    if let Some(name) = &mover.moving {
                        events.push(SoundEvent::LoopStart {
                            key,
                            sound: SoundName::Path(name.clone()),
                            position,
                            volume: 1.0,
                        });
                    }
                }
            } else if state.moving {
                state.idle += dt;
                if state.idle >= MOVER_IDLE_SECONDS {
                    state.moving = false;
                    if mover.moving.is_some() {
                        events.push(SoundEvent::LoopStop { key });
                    }
                    events.extend(play(&mover.stop));
                }
            }
        }
        events
    }
}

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

const LASERGUN_LOOP_TAG: u32 = 0x4000_0000;
const PROJECTILE_LOOP_TAG: u32 = 0x6000_0000;
const PROJECTILE_ID_MASK: u32 = 0x1FFF_FFFF;
const LASERGUN_IDLE_SECONDS: f32 = 0.085;
const LASERGUN_HIT_COOLDOWN: f32 = 0.09;
const NOAMMO_COOLDOWN: f32 = 0.40;

/// Maps an item pickup or respawn event to its sound (`gs_items.cpp`).
pub fn sound_for_pickup_event(
    event: &PickupEvent,
    origin: Vec3,
    local_player: usize,
) -> SoundEvent {
    match *event {
        PickupEvent::PickedUp { item, player, .. } => {
            let path = item_pickup_sound(item);
            let position = if player == local_player {
                SoundPosition::Local
            } else {
                SoundPosition::World {
                    origin,
                    attenuation: ATTN_NORM,
                }
            };
            SoundEvent::Play {
                sound: SoundName::Path(path.into()),
                position,
                volume: 1.0,
                channel: SoundChannel::Item,
            }
        }
        PickupEvent::Respawned { item, .. } => {
            let path = match item.def().kind {
                ItemKind::Powerup(Powerup::Quad) => SOUND_RESPAWN_QUAD,
                ItemKind::Powerup(Powerup::Warshell) => SOUND_RESPAWN_SHELL,
                ItemKind::Powerup(Powerup::Regen) => SOUND_RESPAWN_REGEN,
                _ => SOUND_RESPAWN_ITEM,
            };
            SoundEvent::Play {
                sound: SoundName::Path(path.into()),
                position: SoundPosition::World {
                    origin,
                    attenuation: ATTN_IDLE,
                },
                volume: 1.0,
                channel: SoundChannel::Auto,
            }
        }
    }
}

fn item_pickup_sound(item: ItemId) -> &'static str {
    let def = item.def();
    match def.kind {
        ItemKind::Weapon(_) => SOUND_PICKUP_WEAPON,
        ItemKind::Ammo(_) => SOUND_PICKUP_AMMO,
        ItemKind::Armor => match def.classname {
            "item_armor_shard" => SOUND_PICKUP_ARMOR_SHARD,
            "item_armor_ga" => SOUND_PICKUP_ARMOR_GA,
            "item_armor_ya" => SOUND_PICKUP_ARMOR_YA,
            _ => SOUND_PICKUP_ARMOR_RA,
        },
        ItemKind::Health { .. } => match def.classname {
            "item_health_small" => SOUND_PICKUP_HEALTH_5,
            "item_health_medium" => SOUND_PICKUP_HEALTH_25,
            "item_health_large" => SOUND_PICKUP_HEALTH_50,
            _ => SOUND_PICKUP_HEALTH_MEGA,
        },
        ItemKind::Powerup(Powerup::Quad) => SOUND_PICKUP_QUAD,
        ItemKind::Powerup(Powerup::Warshell) => SOUND_PICKUP_SHELL,
        ItemKind::Powerup(Powerup::Regen) => SOUND_PICKUP_REGEN,
    }
}

/// Stateful translator turning weapon events, in-flight projectiles, and local inventory
/// state into device-free [`SoundEvent`]s without mutating the deterministic simulation.
#[derive(Debug, Default)]
pub struct WeaponSounds {
    last_target: Option<WeaponId>,
    seen_inventory: bool,
    lasergun: BTreeMap<usize, (f32, Vec3)>,
    projectile_loops: BTreeSet<u32>,
    grenade_vel: BTreeMap<u32, Vec3>,
    laser_hit_cooldown: f32,
    noammo_cooldown: f32,
    serial: usize,
}

impl WeaponSounds {
    fn next_variant(&mut self, len: usize) -> usize {
        let v = self.serial % len;
        self.serial = self.serial.wrapping_add(1);
        v
    }

    fn shooter_pos(player: usize, local_player: usize, origin: Vec3) -> SoundPosition {
        if player == local_player {
            SoundPosition::Local
        } else {
            SoundPosition::World {
                origin,
                attenuation: ATTN_NORM,
            }
        }
    }

    fn update_impact(
        &mut self,
        weapon: WeaponId,
        origin: Vec3,
        hit_target: bool,
        riotgun_impact: &mut Option<Vec3>,
        out: &mut Vec<SoundEvent>,
    ) {
        match weapon {
            WeaponId::Riotgun => {
                riotgun_impact.get_or_insert(origin);
            }
            WeaponId::Machinegun => {
                if !hit_target {
                    let idx = self.next_variant(SOUND_BULLET_RICOCHET.len());
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(SOUND_BULLET_RICOCHET[idx].into()),
                        position: SoundPosition::World {
                            origin,
                            attenuation: ATTN_STATIC,
                        },
                        volume: 0.65,
                        channel: SoundChannel::Auto,
                    });
                }
            }
            WeaponId::Gunblade => {
                let idx = self.next_variant(SOUND_GUNBLADE_HIT.len());
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_GUNBLADE_HIT[idx].into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::GrenadeLauncher => {
                let idx = self.next_variant(SOUND_GRENADE_EXPLOSION.len());
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_GRENADE_EXPLOSION[idx].into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::RocketLauncher => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ROCKET_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Plasmagun => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_PLASMA_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_IDLE,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Lasergun => {
                if self.laser_hit_cooldown <= 0.0 {
                    self.laser_hit_cooldown = LASERGUN_HIT_COOLDOWN;
                    let idx = self.next_variant(SOUND_LASERGUN_HIT.len());
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(SOUND_LASERGUN_HIT[idx].into()),
                        position: SoundPosition::World {
                            origin,
                            attenuation: ATTN_STATIC,
                        },
                        volume: 0.85,
                        channel: SoundChannel::Auto,
                    });
                }
            }
            WeaponId::Electrobolt | WeaponId::Instagun => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ELECTROBOLT_HIT.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                });
            }
            WeaponId::Shockwave => {
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ROCKET_EXPLOSION.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 0.85,
                    channel: SoundChannel::Auto,
                });
                out.push(SoundEvent::Play {
                    sound: SoundName::Path(SOUND_ELECTROBOLT_HIT.into()),
                    position: SoundPosition::World {
                        origin,
                        attenuation: ATTN_NORM,
                    },
                    volume: 0.9,
                    channel: SoundChannel::Auto,
                });
            }
        }
    }

    /// Advances timers and produces weapon/projectile sound events for the frame.
    pub fn update(
        &mut self,
        local_player: usize,
        inventory: Option<&Inventory>,
        fire_held: bool,
        weapon_events: &[WeaponEvent],
        projectiles: &[Projectile],
        dt: f32,
    ) -> Vec<SoundEvent> {
        let mut out = Vec::new();
        self.laser_hit_cooldown = (self.laser_hit_cooldown - dt).max(0.0);
        self.noammo_cooldown = (self.noammo_cooldown - dt).max(0.0);

        // 1. Weapon switch & empty-click sounds for the local player.
        if let Some(inv) = inventory {
            let target = inv.target();
            if self.seen_inventory {
                if let (Some(prev), Some(next)) = (self.last_target, target)
                    && prev != next
                {
                    out.push(local(
                        SoundName::Path(SOUND_WEAPON_SWITCH.into()),
                        SoundChannel::Item,
                    ));
                }
            } else {
                self.seen_inventory = true;
            }
            self.last_target = target;

            if fire_held
                && self.noammo_cooldown <= 0.0
                && let Some(selected) = inv.selected()
                && !inv.has_ammo(selected)
            {
                self.noammo_cooldown = NOAMMO_COOLDOWN;
                out.push(local(
                    SoundName::Path(SOUND_WEAPON_NOAMMO.into()),
                    SoundChannel::Item,
                ));
            }
        }

        // 2. Weapon fire, impact, explosion, and hit-confirmation events.
        let mut riotgun_impact: Option<Vec3> = None;
        let mut hit_damage = 0.0f32;

        for event in weapon_events {
            match *event {
                WeaponEvent::Fired {
                    player,
                    weapon,
                    origin,
                    ..
                } => {
                    let position = Self::shooter_pos(player, local_player, origin);
                    if weapon == WeaponId::Lasergun {
                        let starting = !self.lasergun.contains_key(&player);
                        self.lasergun.insert(player, (0.0, origin));
                        if starting {
                            out.push(SoundEvent::Play {
                                sound: SoundName::Path(SOUND_LASERGUN_FIRE.into()),
                                position,
                                volume: 1.0,
                                channel: SoundChannel::Auto,
                            });
                        }
                        out.push(SoundEvent::LoopStart {
                            key: LASERGUN_LOOP_TAG | (player as u32 & PROJECTILE_ID_MASK),
                            sound: SoundName::Path(SOUND_LASERGUN_HUM.into()),
                            position,
                            volume: 1.0,
                        });
                        continue;
                    }
                    let path = match weapon {
                        WeaponId::Gunblade => SOUND_GUNBLADE_FIRE,
                        WeaponId::Machinegun => SOUND_MACHINEGUN_FIRE,
                        WeaponId::Riotgun => SOUND_RIOTGUN_FIRE,
                        WeaponId::GrenadeLauncher => SOUND_GRENADE_FIRE,
                        WeaponId::RocketLauncher => SOUND_ROCKET_FIRE,
                        WeaponId::Plasmagun => {
                            SOUND_PLASMA_FIRE[self.next_variant(SOUND_PLASMA_FIRE.len())]
                        }
                        WeaponId::Electrobolt | WeaponId::Shockwave => SOUND_ELECTROBOLT_FIRE,
                        WeaponId::Instagun => SOUND_INSTAGUN_FIRE,
                        WeaponId::Lasergun => unreachable!(),
                    };
                    out.push(SoundEvent::Play {
                        sound: SoundName::Path(path.into()),
                        position,
                        volume: 1.0,
                        channel: SoundChannel::Auto,
                    });
                }
                WeaponEvent::Impact {
                    weapon,
                    origin,
                    victim,
                    ..
                } => self.update_impact(
                    weapon,
                    origin,
                    victim.is_some(),
                    &mut riotgun_impact,
                    &mut out,
                ),
                WeaponEvent::EnemyImpact { weapon, origin, .. } => {
                    self.update_impact(weapon, origin, true, &mut riotgun_impact, &mut out)
                }
                WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } if attacker == local_player && victim != local_player && amount > 0.0 => {
                    hit_damage += amount;
                }
                WeaponEvent::EnemyDamage {
                    attacker, amount, ..
                } if attacker == local_player && amount > 0.0 => {
                    hit_damage += amount;
                }
                _ => {}
            }
        }

        if let Some(origin) = riotgun_impact {
            out.push(SoundEvent::Play {
                sound: SoundName::Path(SOUND_RIOTGUN_HIT.into()),
                position: SoundPosition::World {
                    origin,
                    attenuation: ATTN_NORM,
                },
                volume: 1.0,
                channel: SoundChannel::Auto,
            });
        }

        if hit_damage > 0.0 {
            let tier = match hit_damage {
                d if d >= 70.0 => 3,
                d if d >= 35.0 => 2,
                d if d >= 15.0 => 1,
                _ => 0,
            };
            out.push(local(
                SoundName::Path(SOUND_WEAPON_HIT[tier].into()),
                SoundChannel::Auto,
            ));
        }

        // 3. Lasergun hum expiry & stop sound.
        let mut stopped_lg = Vec::new();
        for (&player, (idle, origin)) in &mut self.lasergun {
            *idle += dt;
            if *idle >= LASERGUN_IDLE_SECONDS {
                stopped_lg.push((player, *origin));
            }
        }
        for (player, origin) in stopped_lg {
            self.lasergun.remove(&player);
            out.push(SoundEvent::LoopStop {
                key: LASERGUN_LOOP_TAG | (player as u32 & PROJECTILE_ID_MASK),
            });
            out.push(SoundEvent::Play {
                sound: SoundName::Path(SOUND_LASERGUN_STOP.into()),
                position: Self::shooter_pos(player, local_player, origin),
                volume: 1.0,
                channel: SoundChannel::Auto,
            });
        }

        // 4. In-flight projectile loops & grenade bounces.
        let mut still_looping = BTreeSet::new();
        let mut live_grenades = BTreeSet::new();
        for p in projectiles {
            if p.weapon == WeaponId::GrenadeLauncher {
                live_grenades.insert(p.id);
                if let Some(&prev) = self.grenade_vel.get(&p.id) {
                    let bounced = (p.velocity.x - prev.x).abs() > 1.0
                        || (p.velocity.y - prev.y).abs() > 1.0
                        || p.velocity.z > prev.z + 1.0;
                    if bounced {
                        let idx = self.next_variant(SOUND_GRENADE_BOUNCE.len());
                        out.push(SoundEvent::Play {
                            sound: SoundName::Path(SOUND_GRENADE_BOUNCE[idx].into()),
                            position: SoundPosition::World {
                                origin: p.origin,
                                attenuation: ATTN_IDLE,
                            },
                            volume: 0.9,
                            channel: SoundChannel::Auto,
                        });
                    }
                }
                self.grenade_vel.insert(p.id, p.velocity);
                continue;
            }

            let loop_spec = match p.weapon {
                WeaponId::RocketLauncher => Some((SOUND_ROCKET_FLY, ATTN_NORM)),
                WeaponId::Plasmagun | WeaponId::Gunblade | WeaponId::Shockwave => {
                    Some((SOUND_PLASMA_FLY, ATTN_STATIC))
                }
                _ => None,
            };
            if let Some((sound, attenuation)) = loop_spec {
                still_looping.insert(p.id);
                out.push(SoundEvent::LoopStart {
                    key: PROJECTILE_LOOP_TAG | (p.id & PROJECTILE_ID_MASK),
                    sound: SoundName::Path(sound.into()),
                    position: SoundPosition::World {
                        origin: p.origin,
                        attenuation,
                    },
                    volume: 1.0,
                });
            }
        }

        for &ended in self.projectile_loops.difference(&still_looping) {
            out.push(SoundEvent::LoopStop {
                key: PROJECTILE_LOOP_TAG | (ended & PROJECTILE_ID_MASK),
            });
        }
        self.projectile_loops = still_looping;
        self.grenade_vel.retain(|id, _| live_grenades.contains(id));

        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::entities::MoverPose;
    use qf_content::bsp::entities::parse_entities;

    fn pose(entity: usize, z: f32) -> MoverPose {
        MoverPose {
            entity,
            model: 1,
            origin: qf_math::Vec3::new(0.0, 0.0, z),
            angles: qf_math::Vec3::ZERO,
        }
    }

    #[test]
    fn door_plays_start_then_stop_and_plat_loops() {
        let entities = parse_entities(
            r#"{ "classname" "worldspawn" }
            { "classname" "func_door" "model" "*1" }
            { "classname" "func_plat" "model" "*2" }
            { "classname" "func_door" "model" "*3" "noise_start" "silent" }
            { "classname" "func_button" "model" "*4" }"#,
        )
        .unwrap();
        let bounds = vec![([0.0; 3], [0.0; 3]); 5];
        let mut m = MoverSounds::from_entities(&entities, &bounds);
        assert_eq!(m.sounds().len(), 3);
        assert!(
            m.update(&[pose(1, 0.0), pose(2, 0.0), pose(3, 0.0)], 0.01)
                .is_empty()
        );
        let ev = m.update(&[pose(1, 1.0), pose(2, 1.0), pose(3, 1.0)], 0.01);
        let plays = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::Play { .. }))
            .count();
        let loops = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::LoopStart { .. }))
            .count();
        assert_eq!((plays, loops), (1, 1));
        let still = [pose(1, 1.0), pose(2, 1.0), pose(3, 1.0)];
        assert!(m.update(&still, 0.05).is_empty());
        let ev = m.update(&still, 0.06);
        let plays = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::Play { .. }))
            .count();
        let stops = ev
            .iter()
            .filter(|e| matches!(e, SoundEvent::LoopStop { .. }))
            .count();
        assert_eq!((plays, stops), (2, 1));
    }

    fn speakers(text: &str) -> SpeakerSet {
        SpeakerSet::from_entities(&parse_entities(text).unwrap())
    }
    #[test]
    fn speaker_from_entity_handles_matching_and_warnings() {
        let entities = parse_entities(
            r#"{ "classname" "info_player_start" }
            { "classname" "target_speaker" "origin" "0 0 0" }
            { "classname" "target_speaker" "noise" "missing-origin" }
            { "classname" "Target_Speaker" "origin" "1 2 3" "noise" " fan "
              "targetname" "alarm" "spawnflags" "1" "volume" "2" }"#,
        )
        .unwrap();
        assert_eq!(Speaker::from_entity(0, &entities[0]), Ok(None));
        assert_eq!(
            Speaker::from_entity(1, &entities[1]).unwrap_err().message,
            "target_speaker with no noise"
        );
        assert!(
            Speaker::from_entity(2, &entities[2])
                .unwrap_err()
                .message
                .contains("no valid origin")
        );
        let speaker = Speaker::from_entity(3, &entities[3]).unwrap().unwrap();
        assert_eq!(speaker.entity, 3);
        assert_eq!(speaker.noise, "fan");
        assert_eq!(speaker.origin, Vec3::new(1.0, 2.0, 3.0));
        assert_eq!(speaker.volume, 1.0);
        assert_eq!(speaker.targetname.as_deref(), Some("alarm"));
        assert!(speaker.looping_on);
    }

    #[test]
    fn speaker_trigger_toggles_loops_and_positions_one_shots() {
        let mut looping = Speaker {
            entity: 7,
            targetname: None,
            origin: Vec3::ONE,
            noise: "loop".into(),
            volume: 0.5,
            attenuation: ATTN_NORM,
            spawnflags: SPEAKER_LOOPED_OFF,
            looping_on: false,
        };
        assert!(matches!(
            looping.trigger(None),
            SoundEvent::LoopStart { key: 7, .. }
        ));
        assert_eq!(looping.trigger(None), looping.loop_stop());

        let mut relative = Speaker {
            entity: 8,
            targetname: None,
            origin: Vec3::ONE,
            noise: "shot".into(),
            volume: 1.0,
            attenuation: ATTN_STATIC,
            spawnflags: SPEAKER_RELATIVE,
            looping_on: false,
        };
        let event = relative.trigger(None);
        assert_eq!(
            event,
            SoundEvent::Play {
                sound: SoundName::Path("shot".into()),
                position: SoundPosition::World {
                    origin: Vec3::ONE,
                    attenuation: ATTN_STATIC,
                },
                volume: 1.0,
                channel: SoundChannel::Voice,
            }
        );
        relative.spawnflags = SPEAKER_ACTIVATOR;
        assert!(matches!(
            relative.trigger(Some(Vec3::splat(9.0))),
            SoundEvent::Play {
                position: SoundPosition::Local,
                ..
            }
        ));
    }

    #[test]
    fn mover_sound_from_entity_uses_noise_rules_and_bounds() {
        let entities = parse_entities(
            r#"{ "classname" "func_door" "model" "*2" }
            { "classname" "func_plat" "model" "*3" "noise" "silent" }
            { "classname" "func_plat" "model" "*4" "noise" "custom/move" }
            { "classname" "func_door" "model" "bad" }"#,
        )
        .unwrap();
        let door = MoverSound::from_entity_with_bounds(0, &entities[0], |model| {
            assert_eq!(model, 2);
            Some((Vec3::new(-2.0, -4.0, -6.0), Vec3::new(4.0, 6.0, 8.0)))
        })
        .unwrap();
        assert_eq!(door.entity, 0);
        assert_eq!(door.model, 2);
        assert_eq!(door.center, Vec3::new(1.0, 1.0, 1.0));
        assert_eq!(door.start.as_deref(), Some(SOUND_DOOR_START));
        assert_eq!(door.stop.as_deref(), Some(SOUND_DOOR_STOP));
        assert!(MoverSound::from_entity_with_bounds(1, &entities[1], |_| None).is_none());
        assert_eq!(
            MoverSound::from_entity_with_bounds(2, &entities[2], |_| None)
                .unwrap()
                .moving
                .as_deref(),
            Some("custom/move")
        );
        assert!(MoverSound::from_entity_with_bounds(3, &entities[3], |_| None).is_none());
    }

    #[test]
    fn mover_sounds_from_specs_initializes_runtime_state() {
        let spec = MoverSound {
            entity: 4,
            model: 1,
            center: Vec3::ZERO,
            start: Some("start".into()),
            stop: Some("stop".into()),
            moving: None,
        };
        let mut sounds = MoverSounds::from_specs(vec![spec.clone()]);
        assert_eq!(sounds.sounds(), &[spec]);
        assert!(sounds.update(&[pose(4, 0.0)], 0.01).is_empty());
        assert!(matches!(
            &sounds.update(&[pose(4, 1.0)], 0.01)[0],
            SoundEvent::Play {
                sound: SoundName::Path(path),
                ..
            } if path == "start"
        ));
    }

    #[test]
    fn parses_looping_ambient_speaker() {
        let set = speakers(
            r#"{ "classname" "worldspawn" }
            { "classname" "target_speaker" "origin" "10 20 30" "noise" "sounds/ambient/fan.ogg"
              "attenuation" "3" "spawnflags" "1" }"#,
        );
        assert_eq!(set.speakers.len(), 1);
        let s = &set.speakers[0];
        assert_eq!(s.entity, 1);
        assert_eq!(s.origin, Vec3::new(10.0, 20.0, 30.0));
        assert_eq!(s.attenuation, 3.0);
        assert!(s.is_looping() && s.looping_on);
        assert_eq!(set.initial_events().len(), 1);
    }

    #[test]
    fn attenuation_defaults_follow_legacy() {
        let set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" "noise" "a" }
            { "classname" "target_speaker" "origin" "0 0 0" "noise" "b" "attenuation" "-1" }
            { "classname" "target_speaker" "origin" "0 0 0" "noise" "c" "attenuation" "3" "spawnflags" "4" }"#,
        );
        let att: Vec<f32> = set.speakers.iter().map(|s| s.attenuation).collect();
        assert_eq!(att, [ATTN_NORM, ATTN_NONE, ATTN_NONE]);
    }

    #[test]
    fn missing_noise_or_origin_is_reported_not_silently_dropped() {
        let set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" }
            { "classname" "target_speaker" "noise" "x" }"#,
        );
        assert!(set.speakers.is_empty());
        assert_eq!(set.warnings.len(), 2);
    }

    #[test]
    fn looping_speaker_toggles_and_one_shot_plays() {
        let mut set = speakers(
            r#"{ "classname" "target_speaker" "origin" "0 0 0" "noise" "loop" "targetname" "t" "spawnflags" "2" }
            { "classname" "target_speaker" "origin" "1 0 0" "noise" "shot" "targetname" "t" }"#,
        );
        assert!(set.initial_events().is_empty());
        let first = set.trigger("t", Vec3::ZERO);
        assert!(matches!(first[0], SoundEvent::LoopStart { key: 0, .. }));
        assert!(matches!(first[1], SoundEvent::Play { .. }));
        let second = set.trigger("t", Vec3::ZERO);
        assert_eq!(second[0], SoundEvent::LoopStop { key: 0 });
        assert!(set.trigger("other", Vec3::ZERO).is_empty());
    }

    #[test]
    fn activator_flag_plays_locally() {
        let mut set = speakers(
            r#"{ "classname" "target_speaker" "origin" "9 9 9" "noise" "x" "targetname" "t" "spawnflags" "16" }"#,
        );
        let SoundEvent::Play { position, .. } = &set.trigger("t", Vec3::ZERO)[0] else {
            panic!("expected play");
        };
        assert_eq!(*position, SoundPosition::Local);
    }

    #[test]
    fn fall_severity_follows_damage() {
        let sev = |parameter| match sound_for_pmove_event(PredictedEvent {
            event: PmEvent::Fall,
            parameter,
        }) {
            SoundEvent::Play {
                sound: SoundName::Player(PlayerSound::Fall(n)),
                ..
            } => n,
            other => panic!("{other:?}"),
        };
        assert_eq!((sev(0), sev(5), sev(11)), (0, 1, 2));
    }

    #[test]
    fn trigger_events_map_to_sounds() {
        let pad = TriggerEvent::JumpPad {
            entity: 0,
            velocity: qf_math::Vec3::ZERO,
        };
        assert_eq!(
            sounds_for_trigger_event(&pad, Vec3::ONE, Vec3::splat(2.0)).len(),
            1
        );
        let tele = TriggerEvent::Teleport {
            entity: 0,
            destination: crate::entities::Destination {
                origin: qf_math::Vec3::ZERO,
                angles: qf_math::Vec3::ZERO,
            },
            velocity: qf_math::Vec3::ZERO,
        };
        let sounds = sounds_for_trigger_event(&tele, Vec3::ONE, Vec3::splat(2.0));
        assert_eq!(sounds[0], teleport_sound(Vec3::ONE, false));
        assert_eq!(sounds[1], teleport_sound(Vec3::splat(2.0), true));
        let kill = TriggerEvent::Kill { entity: 0 };
        assert!(sounds_for_trigger_event(&kill, Vec3::ZERO, Vec3::ZERO).is_empty());
    }

    #[test]
    fn failed_wall_jump_uses_world_sound() {
        let ev = sound_for_pmove_event(PredictedEvent {
            event: PmEvent::WallJumpFailed,
            parameter: 0,
        });
        assert!(matches!(
            ev,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WALLJUMP_FAILED
        ));
    }

    #[test]
    fn weapon_fire_fly_loop_and_explosion_sounds() {
        let mut ws = WeaponSounds::default();
        let rocket = Projectile {
            id: 42,
            owner: 0,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(100.0, 0.0, 0.0),
            velocity: Vec3::new(1150.0, 0.0, 0.0),
            age_ms: 8,
        };
        let ev = ws.update(
            0,
            None,
            false,
            &[WeaponEvent::Fired {
                player: 0,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::ZERO,
                direction: Vec3::X,
            }],
            std::slice::from_ref(&rocket),
            0.016,
        );
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::Play {
                sound: SoundName::Path(p),
                position: SoundPosition::Local,
                ..
            } if p == SOUND_ROCKET_FIRE
        )));
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::LoopStart {
                sound: SoundName::Path(p),
                ..
            } if p == SOUND_ROCKET_FLY
        )));

        // Detonation stops the fly loop and plays the rocket explosion.
        let ev = ws.update(
            0,
            None,
            false,
            &[WeaponEvent::Impact {
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(300.0, 0.0, 0.0),
                normal: -Vec3::X,
                victim: None,
            }],
            &[],
            0.016,
        );
        assert!(ev.iter().any(|e| matches!(e, SoundEvent::LoopStop { .. })));
        assert!(ev.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_ROCKET_EXPLOSION
        )));
    }

    #[test]
    fn enemy_impacts_play_impact_and_hit_confirmation_sounds() {
        let mut sounds = WeaponSounds::default();
        let events = sounds.update(
            0,
            None,
            false,
            &[
                WeaponEvent::EnemyImpact {
                    weapon: WeaponId::Electrobolt,
                    origin: Vec3::new(300.0, 0.0, 40.0),
                    normal: -Vec3::X,
                    victim: 7,
                },
                WeaponEvent::EnemyDamage {
                    victim: 7,
                    attacker: 0,
                    weapon: WeaponId::Electrobolt,
                    amount: 35.0,
                },
            ],
            &[],
            0.008,
        );
        assert!(events.iter().any(|event| matches!(
            event,
            SoundEvent::Play { sound: SoundName::Path(path), .. }
                if path == SOUND_ELECTROBOLT_HIT
        )));
        assert!(events.iter().any(|event| matches!(
            event,
            SoundEvent::Play { sound: SoundName::Path(path), .. }
                if SOUND_WEAPON_HIT.iter().any(|candidate| path == candidate)
        )));
    }

    #[test]
    fn lasergun_hum_starts_once_and_plays_stop_when_released() {
        let mut ws = WeaponSounds::default();
        let shot = [WeaponEvent::Fired {
            player: 0,
            weapon: WeaponId::Lasergun,
            origin: Vec3::ZERO,
            direction: Vec3::X,
        }];
        let first = ws.update(0, None, true, &shot, &[], 0.05);
        assert!(first.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_FIRE
        )));
        assert!(first.iter().any(|e| matches!(
            e,
            SoundEvent::LoopStart { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_HUM
        )));

        // Subsequent sustained ticks keep the hum alive without re-triggering the start transient.
        let second = ws.update(0, None, true, &shot, &[], 0.05);
        assert!(!second.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_FIRE
        )));

        // Releasing fire stops the hum and plays `laser_strong_stop`.
        let released = ws.update(0, None, false, &[], &[], 0.10);
        assert!(
            released
                .iter()
                .any(|e| matches!(e, SoundEvent::LoopStop { .. }))
        );
        assert!(released.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_LASERGUN_STOP
        )));
    }

    #[test]
    fn riotgun_pellets_coalesce_and_grenade_bounces_emit_sound() {
        let mut ws = WeaponSounds::default();
        let impacts: Vec<WeaponEvent> = (0..20)
            .map(|i| WeaponEvent::Impact {
                weapon: WeaponId::Riotgun,
                origin: Vec3::new(200.0, i as f32, 0.0),
                normal: -Vec3::X,
                victim: Some(1),
            })
            .chain((0..20).map(|_| WeaponEvent::Damage {
                victim: 1,
                attacker: 0,
                weapon: WeaponId::Riotgun,
                amount: 5.0,
            }))
            .collect();
        let ev = ws.update(0, None, false, &impacts, &[], 0.016);
        assert_eq!(
            ev.iter()
                .filter(|e| matches!(
                    e,
                    SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_RIOTGUN_HIT
                ))
                .count(),
            1
        );
        assert_eq!(
            ev.iter()
                .filter(|e| matches!(
                    e,
                    SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WEAPON_HIT[3]
                ))
                .count(),
            1
        );

        let mut g = Projectile {
            id: 9,
            owner: 0,
            weapon: WeaponId::GrenadeLauncher,
            origin: Vec3::new(50.0, 0.0, 10.0),
            velocity: Vec3::new(600.0, 0.0, -200.0),
            age_ms: 100,
        };
        assert!(
            ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016)
                .is_empty()
        );
        // Free-fall only lowers vz: no bounce sound.
        g.velocity.z = -212.8;
        assert!(
            ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016)
                .is_empty()
        );
        // Floor bounce flips vz upward: plays bounce sound.
        g.velocity.z = 106.4;
        let bounce = ws.update(0, None, false, &[], std::slice::from_ref(&g), 0.016);
        assert_eq!(bounce.len(), 1);
    }

    #[test]
    fn weapon_switch_and_pickup_sounds() {
        use crate::combat::items::item_by_classname;
        let mut ws = WeaponSounds::default();
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 5);
        // Initial observation of inventory is silent.
        assert!(ws.update(0, Some(&inv), false, &[], &[], 0.016).is_empty());
        inv.request_select(WeaponId::RocketLauncher);
        let switched = ws.update(0, Some(&inv), false, &[], &[], 0.016);
        assert!(switched.iter().any(|e| matches!(
            e,
            SoundEvent::Play { sound: SoundName::Path(p), .. } if p == SOUND_WEAPON_SWITCH
        )));

        let quad = item_by_classname("item_quad").unwrap();
        let picked = sound_for_pickup_event(
            &PickupEvent::PickedUp {
                pickup: 0,
                item: quad,
                player: 0,
            },
            Vec3::ZERO,
            0,
        );
        assert!(matches!(
            picked,
            SoundEvent::Play {
                sound: SoundName::Path(p),
                position: SoundPosition::Local,
                ..
            } if p == SOUND_PICKUP_QUAD
        ));
    }
}
