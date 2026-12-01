use super::*;

pub(in crate::entities) fn state(
    hash: &mut crate::entities::hash::Fnv,
    mover: &Mover,
    mover_lumps: &[usize],
) {
    hash.u64(mover.lump as u64);
    hash.u8(mover.kind as u8);
    hash.u64(mover.model as u64);
    hash.vec3(mover.origin);
    hash.angles(mover.angles);
    hash.vec3(mover.mins);
    hash.vec3(mover.maxs);
    hash.vec3(mover.velocity);
    hash.vec3(mover.avelocity);
    hash.opt(mover.linear.as_ref(), |hash, linear| {
        hash.vec3(linear.begin);
        hash.vec3(linear.end);
        hash.i64(linear.timestamp);
        hash.i64(linear.duration);
    });
    hash.u8(mover.state as u8);
    hash.f32_bits(mover.speed);
    hash.f32_bits(mover.wait_s);
    hash.vec3(mover.movedir);
    hash.f32_bits(mover.distance);
    hash.vec3(mover.start_origin);
    hash.vec3(mover.end_origin);
    hash.angles(mover.start_angles);
    hash.angles(mover.end_angles);
    hash.vec3(mover.dest);
    hash.angles(mover.dest_angles);
    hash.opt(mover.end_func.as_ref(), |hash, value| hash.u8(*value as u8));
    hash.opt(mover.think.as_ref(), |hash, (at, kind)| {
        hash.i64(*at);
        hash.u8(*kind as u8);
    });
    hash.i32(mover.spawnflags);
    hash.i32(mover.dmg);
    hash.i32(mover.health);
    hash.i32(mover.max_health);
    hash.f32_bits(mover.accel);
    hash.f32_bits(mover.decel);
    hash.f32_bits(mover.current_speed);
    hash.opt(mover.team.as_deref(), |hash, team| hash.str(team));
    hash.u64(
        mover_lumps
            .binary_search(&mover.leader_lump)
            .expect("mover leader") as u64,
    );
    hash.opt(mover.next_lump.as_ref(), |hash, lump| {
        hash.u64(mover_lumps.binary_search(lump).expect("mover follower") as u64);
    });
    hash.bool(mover.follower);
    hash.bool(mover.pushes);
    hash.i64(mover.trigger_stamp);
    hash.bool(mover.touchable);
    hash.bool(mover.active);
    hash.bool(mover.can_use);
    hash.f32_bits(mover.delay_s);
    hash.bool(mover.initial_active);
    hash.bool(mover.initial_can_use);
    hash.i32(mover.initial_max_health);
}
