use crate::combat::items::{ItemId, ItemKind, Powerup};
use crate::combat::pickups::PickupEvent;
use crate::entities::TriggerEvent;
use crate::movement::pmove::{PmEvent, PredictedEvent};
use qf_math::Vec3;

use super::types::*;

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
