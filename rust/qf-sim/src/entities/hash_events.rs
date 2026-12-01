pub(super) fn outbox(hash: &mut Fnv, value: &Outbox) {
    hash.slice(&value.events, trigger_event);
    hash.slice(&value.predicted, predicted_event);
    hash.slice(&value.weapons, weapon_event);
    hash.slice(&value.pickups, pickup_event_with_origin);
    hash.slice(&value.sounds, sound_event);
}

fn predicted_event(hash: &mut Fnv, value: &PredictedEvent) {
    hash.u8(match value.event {
        PmEvent::Dash => 0,
        PmEvent::WallJump => 1,
        PmEvent::WallJumpFailed => 2,
        PmEvent::DoubleJump => 3,
        PmEvent::Jump => 4,
        PmEvent::JumpPad => 5,
        PmEvent::Fall => 6,
    });
    hash.i32(value.parameter);
}

fn trigger_event(hash: &mut Fnv, value: &crate::entities::TriggerEvent) {
    use crate::entities::TriggerEvent::*;
    match value {
        JumpPad { entity, velocity } => {
            hash.u8(0);
            hash.u64(*entity as u64);
            hash.vec3(*velocity);
        }
        Teleport {
            entity,
            destination,
            velocity,
        } => {
            hash.u8(1);
            hash.u64(*entity as u64);
            hash.vec3(destination.origin);
            hash.angles(destination.angles);
            hash.vec3(*velocity);
        }
        Hurt {
            entity,
            victim,
            damage,
            kill,
            no_protection,
        } => {
            hash.u8(2);
            hash.u64(*entity as u64);
            hash.opt(victim.as_ref(), Fnv::u8_ref);
            hash.i32(*damage);
            hash.bool(*kill);
            hash.bool(*no_protection);
        }
        Used { source, target } => {
            hash.u8(3);
            hash.u64(*source as u64);
            hash.u64(*target as u64);
        }
        Message { entity, text } => {
            hash.u8(4);
            hash.u64(*entity as u64);
            hash.str(text);
        }
        Kill { entity, victim } => {
            hash.u8(5);
            hash.u64(*entity as u64);
            hash.opt(victim.as_ref(), Fnv::u8_ref);
        }
        Telefrag { entity, victim } => {
            hash.u8(6);
            hash.u64(*entity as u64);
            match victim {
                crate::entities::Victim::Slot(value) => {
                    hash.u8(0);
                    hash.u8(*value);
                }
                crate::entities::Victim::Player => hash.u8(1),
                crate::entities::Victim::Occupant(value) => {
                    hash.u8(2);
                    hash.u32(*value);
                }
            }
        }
        Crush {
            entity,
            victim,
            damage,
        } => {
            hash.u8(7);
            hash.u64(*entity as u64);
            hash.opt(victim.as_ref(), Fnv::u8_ref);
            hash.i32(*damage);
        }
    }
}

fn weapon_event(hash: &mut Fnv, value: &WeaponEvent) {
    use WeaponEvent::*;
    match value {
        Fired {
            player,
            weapon,
            origin,
            direction,
        } => {
            hash.u8(0);
            hash.u64(*player as u64);
            hash.u64(weapon.index() as u64);
            hash.vec3(*origin);
            hash.vec3(*direction);
        }
        Tracer {
            player,
            weapon,
            from,
            to,
        } => {
            hash.u8(1);
            hash.u64(*player as u64);
            hash.u64(weapon.index() as u64);
            hash.vec3(*from);
            hash.vec3(*to);
        }
        Projectile {
            id,
            weapon,
            origin,
            velocity,
        } => {
            hash.u8(2);
            hash.u32(*id);
            hash.u64(weapon.index() as u64);
            hash.vec3(*origin);
            hash.vec3(*velocity);
        }
        Impact {
            weapon,
            origin,
            normal,
            victim,
        } => {
            hash.u8(3);
            hash.u64(weapon.index() as u64);
            hash.vec3(*origin);
            hash.vec3(*normal);
            hash.opt(victim.as_ref(), |h, v| h.u64(*v as u64));
        }
        EnemyImpact {
            weapon,
            origin,
            normal,
            victim,
        } => {
            hash.u8(4);
            hash.u64(weapon.index() as u64);
            hash.vec3(*origin);
            hash.vec3(*normal);
            hash.u32(*victim);
        }
        Damage {
            victim,
            attacker,
            weapon,
            amount,
        } => {
            hash.u8(5);
            hash.u64(*victim as u64);
            hash.u64(*attacker as u64);
            hash.u64(weapon.index() as u64);
            hash.f32_bits(*amount);
        }
        EnemyDamage {
            victim,
            attacker,
            weapon,
            amount,
        } => {
            hash.u8(6);
            hash.u32(*victim);
            hash.u64(*attacker as u64);
            hash.u64(weapon.index() as u64);
            hash.f32_bits(*amount);
        }
    }
}

fn pickup_event_with_origin(hash: &mut Fnv, value: &(PickupEvent, Vec3)) {
    pickup_event(hash, &value.0);
    hash.vec3(value.1);
}

fn pickup_event(hash: &mut Fnv, value: &PickupEvent) {
    match value {
        PickupEvent::PickedUp {
            pickup,
            item,
            player,
        } => {
            hash.u8(0);
            hash.u64(*pickup as u64);
            hash.u64(item.0 as u64);
            hash.u64(*player as u64);
        }
        PickupEvent::Respawned { pickup, item } => {
            hash.u8(1);
            hash.u64(*pickup as u64);
            hash.u64(item.0 as u64);
        }
    }
}

fn sound_event(hash: &mut Fnv, value: &SoundEvent) {
    match value {
        SoundEvent::Play {
            sound,
            position,
            volume,
            channel,
        } => {
            hash.u8(0);
            sound_name(hash, sound);
            sound_position(hash, position);
            hash.f32_bits(*volume);
            sound_channel(hash, *channel);
        }
        SoundEvent::LoopStart {
            key,
            sound,
            position,
            volume,
        } => {
            hash.u8(1);
            hash.u32(*key);
            sound_name(hash, sound);
            sound_position(hash, position);
            hash.f32_bits(*volume);
        }
        SoundEvent::LoopStop { key } => {
            hash.u8(2);
            hash.u32(*key);
        }
    }
}

fn sound_name(hash: &mut Fnv, value: &SoundName) {
    match value {
        SoundName::Path(path) => {
            hash.u8(0);
            hash.str(path);
        }
        SoundName::Player(sound) => {
            hash.u8(1);
            match sound {
                crate::sound::PlayerSound::Jump => hash.u8(0),
                crate::sound::PlayerSound::Dash => hash.u8(1),
                crate::sound::PlayerSound::WallJump => hash.u8(2),
                crate::sound::PlayerSound::Fall(value) => {
                    hash.u8(3);
                    hash.u8(*value);
                }
            }
        }
    }
}

fn sound_position(hash: &mut Fnv, value: &SoundPosition) {
    match value {
        SoundPosition::Local => hash.u8(0),
        SoundPosition::World {
            origin,
            attenuation,
        } => {
            hash.u8(1);
            hash.vec3(*origin);
            hash.f32_bits(*attenuation);
        }
    }
}

fn sound_channel(hash: &mut Fnv, value: SoundChannel) {
    hash.u8(match value {
        SoundChannel::Auto => 0,
        SoundChannel::Pain => 1,
        SoundChannel::Voice => 2,
        SoundChannel::Item => 3,
        SoundChannel::Body => 4,
        SoundChannel::MuzzleFlash => 5,
    });
}
