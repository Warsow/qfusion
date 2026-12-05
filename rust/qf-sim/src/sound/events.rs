//! Device-free translation from movement, trigger, and pickup events to sounds.
//!
//! The helpers in this module do not open an audio device or inspect listener
//! state.  They choose local or world [`crate::sound::SoundPosition`] requests
//! and leave playback policy to the client.

use crate::combat::items::{ItemId, ItemKind, Powerup};
use crate::combat::pickups::PickupEvent;
use crate::entities::TriggerEvent;
use crate::movement::pmove::{PmEvent, PredictedEvent};
use qf_math::Vec3;

use super::types::*;

/// Maps a movement event of the local player to its sound, following `cg_main.cpp`.
///
/// Jump, double-jump, and jump-pad events use the same local jump voice; dash
/// and wall-jump use their own voices.  A wall-jump failure uses the configured
/// world-independent failure path.  Fall severity is derived from
/// `PredictedEvent.parameter`: 0 for no positive damage, 1 for values 1-10,
/// and 2 above 10.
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

/// Returns the local jump voice and world pad sound for a jump pad.
///
/// The trigger system calls this at a pad origin so the client receives two
/// independent [`crate::sound::SoundEvent`] requests: a local body voice
/// and the positioned pad effect at normal attenuation.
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

/// Builds the entering or exiting teleporter sound at a world origin.
///
/// `entering == true` selects the teleporter-in asset; `false` selects the
/// teleporter-out asset.  Both use normal world attenuation and the legacy
/// `Auto` channel.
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

/// Converts supported attributed trigger events to sound requests.
///
/// The event's actual world-space origins are used; a listener pose is never a substitute for
/// source attribution. Jump pads emit only the positioned pad sound because movement Pmove
/// supplies the jump voice. Teleports emit exit and entering sounds in that order.
pub fn sounds_for_attributed_trigger(event: &TriggerEvent) -> Vec<SoundEvent> {
    match event {
        TriggerEvent::JumpPad { origin, .. } => {
            let [_, pad] = jump_pad_sounds(*origin);
            vec![pad]
        }
        TriggerEvent::Teleport {
            origin,
            destination,
            ..
        } => vec![
            teleport_sound(*origin, false),
            teleport_sound(destination.origin, true),
        ],
        _ => Vec::new(),
    }
}

/// Backward-compatible wrapper. Source positions always come from the event, never listener state.
pub fn sounds_for_trigger_event(event: &TriggerEvent, _from: Vec3, _to: Vec3) -> Vec<SoundEvent> {
    sounds_for_attributed_trigger(event)
}
/// Maps a [`crate::combat::pickups::PickupEvent`] to one device-free sound.
///
/// A local player's pickup is listener-local and uses the `Item` channel.
/// Another player's pickup is positioned at `origin` with normal attenuation.
/// Respawns use the idle attenuation class and the generic item respawn path,
/// with dedicated quad, WarShell, and regeneration respawn paths.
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
