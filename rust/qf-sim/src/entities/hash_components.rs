pub(super) fn placement(hash: &mut Fnv, value: &Placement) {
    hash.vec3(value.origin);
    hash.angles(value.angles);
}

pub(super) fn assets(hash: &mut Fnv, value: &EntityAssets) {
    hash.slice(&value.models, model_reference);
    hash.bool(value.has_origin);
}

fn model_reference(hash: &mut Fnv, value: &EntityModelReference) {
    hash.str(&value.model);
    hash.opt(value.attach_to_tag.as_ref(), |hash, (owner, tag)| {
        hash.str(owner);
        hash.str(tag);
    });
    hash.bool(value.animated);
}

pub(super) fn hitbox(hash: &mut Fnv, value: &Hitbox) {
    hash.vec3(value.origin);
    hash.vec3(value.mins);
    hash.vec3(value.maxs);
}

pub(super) fn volume(hash: &mut Fnv, value: &Volume) {
    hash.u64(value.model as u64);
    hash.vec3(value.origin);
    hash.vec3(value.mins);
    hash.vec3(value.maxs);
    hash.vec3(value.absmin);
    hash.vec3(value.absmax);
}

pub(super) fn timing(hash: &mut Fnv, value: &Timing) {
    hash.f32_bits(value.wait_s);
    hash.i64(value.ready_after);
}

pub(super) fn links(hash: &mut Fnv, value: &Links) {
    hash.opt(value.targetname.as_deref(), Fnv::str);
    hash.opt(value.target.as_deref(), Fnv::str);
    hash.opt(value.killtarget.as_deref(), Fnv::str);
    hash.opt(value.message.as_deref(), Fnv::str);
    hash.i64(value.delay_ms);
}

pub(super) fn touch(hash: &mut Fnv, value: &TouchKind, mover_lumps: &[usize]) {
    match value {
        TouchKind::Push { velocity, once } => {
            hash.u8(0);
            hash.vec3(*velocity);
            hash.bool(*once);
        }
        TouchKind::Teleport {
            destination,
            spectator_only,
        } => {
            hash.u8(1);
            hash.vec3(destination.origin);
            hash.angles(destination.angles);
            hash.bool(*spectator_only);
        }
        TouchKind::Hurt {
            damage,
            kill,
            no_protection,
        } => {
            hash.u8(2);
            hash.i32(*damage);
            hash.bool(*kill);
            hash.bool(*no_protection);
        }
        TouchKind::Multi { not_player } => {
            hash.u8(3);
            hash.bool(*not_player);
        }
        TouchKind::MoverTrigger { owner, plat } => {
            hash.u8(4);
            hash.u64(
                mover_lumps
                    .binary_search(owner)
                    .expect("mover trigger owner") as u64,
            );
            hash.bool(*plat);
        }
    }
}

pub(super) fn use_kind(hash: &mut Fnv, value: &UseKind, mover_lumps: &[usize]) {
    match value {
        UseKind::Multi => hash.u8(0),
        UseKind::Enable => hash.u8(1),
        UseKind::Relay => hash.u8(2),
        UseKind::Delay { wait_s } => {
            hash.u8(3);
            hash.f32_bits(*wait_s);
        }
        UseKind::Kill => hash.u8(4),
        UseKind::Teleporter { spectator_only } => {
            hash.u8(5);
            hash.bool(*spectator_only);
        }
        UseKind::Counter { remaining, silent } => {
            hash.u8(6);
            hash.i32(*remaining);
            hash.bool(*silent);
        }
        UseKind::HurtToggle => hash.u8(7),
        UseKind::Print { silent } => {
            hash.u8(8);
            hash.bool(*silent);
        }
        UseKind::Killbox => hash.u8(9),
        UseKind::Mover(lump) => {
            hash.u8(10);
            hash.u64(mover_lumps.binary_search(lump).expect("use mover") as u64);
        }
        UseKind::Speaker => hash.u8(11),
    }
}

pub(super) fn think(hash: &mut Fnv, value: &Think) {
    hash.i64(value.due_ms);
    hash.u8(value.kind as u8);
}

pub(super) fn pickup(hash: &mut Fnv, value: &PickupItem) {
    hash.u64(value.item.0 as u64);
    match value.state {
        PickupState::Available => hash.u8(0),
        PickupState::RespawnAt(at) => {
            hash.u8(1);
            hash.u64(at);
        }
        PickupState::Disabled => hash.u8(2),
    }
}

pub(super) fn speaker(hash: &mut Fnv, value: &SpeakerComp) {
    let value = &value.0;
    hash.u64(value.entity as u64);
    hash.opt(value.targetname.as_deref(), Fnv::str);
    hash.vec3(value.origin);
    hash.str(&value.noise);
    hash.f32_bits(value.volume);
    hash.f32_bits(value.attenuation);
    hash.u32(value.spawnflags);
    hash.bool(value.looping_on);
}

pub(super) fn occupant(hash: &mut Fnv, value: &crate::entities::Occupant) {
    hash.u32(value.id);
    hash.vec3(value.origin);
    hash.vec3(value.mins);
    hash.vec3(value.maxs);
}
