pub(super) fn bomb_state(hash: &mut Fnv, value: &BombObjectiveState) {
    hash.u8(value.phase as u8);
    hash.vec3(value.origin);
    hash.vec3(value.velocity);
    hash.opt(value.carrier.as_ref(), Fnv::u8_ref);
    hash.opt(value.site.as_ref(), Fnv::u8_ref);
    hash.i64(value.since_ms);
    hash.i64(value.explode_at_ms);
    hash.i64(value.arm_ms);
    hash.i64(value.defuse_ms);
    hash.opt(value.dropper.as_ref(), Fnv::u8_ref);
    hash.i64(value.retake_at_ms);
    hash.bool(value.hurry);
}

pub(super) fn bomb_site(hash: &mut Fnv, value: &BombSiteSpec) {
    hash.str(&value.letter);
    hash.vec3(value.indicator);
    hash.slice(&value.triggers, |hash, bounds| {
        hash.bounds(*bounds);
    });
    hash.slice(&value.explosions, site_explosion);
}

fn site_explosion(hash: &mut Fnv, value: &SiteExplosionSpec) {
    hash.vec3(value.origin);
    hash.f64_bits(value.radius);
    hash.f64_bits(value.damage);
    hash.i64(value.delay_ms);
    hash.opt(value.mover_lump.as_ref(), |hash, value| {
        hash.u64(*value as u64)
    });
}

pub(super) fn scheduled_timer(hash: &mut Fnv, value: &ScheduledTimerSpec) {
    hash.u32(value.id);
    hash.i64(value.due_ms);
    hash.str(&value.kind);
    hash.vec3(value.origin);
    hash.f64_bits(value.radius);
    hash.f64_bits(value.damage);
    hash.opt(value.mover_lump.as_ref(), |hash, value| {
        hash.u64(*value as u64)
    });
}

pub(super) fn occupant(hash: &mut Fnv, value: &crate::entities::Occupant) {
    hash.u32(value.id);
    hash.vec3(value.origin);
    hash.vec3(value.mins);
    hash.vec3(value.maxs);
}

pub(super) fn view_angles(hash: &mut Fnv, value: ViewAngles) {
    hash.f32_bits(value.pitch);
    hash.f32_bits(value.yaw);
    hash.f32_bits(value.roll);
}
