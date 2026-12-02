pub(super) fn command(hash: &mut Fnv, value: &Cmd) {
    walk_command(hash, &value.0);
}

pub(super) fn walker(hash: &mut Fnv, value: &Walker) {
    walk_player(hash, &value.0);
}

fn walk_command(hash: &mut Fnv, value: &WalkCommand) {
    hash.f32_bits(value.forward);
    hash.f32_bits(value.right);
    hash.f32_bits(value.up);
    hash.bool(value.special);
    hash.bool(value.zoom);
    view_angles(hash, value.view_angles);
}

fn walk_player(hash: &mut Fnv, value: &WalkPlayer) {
    pmove_state(hash, &value.state);
    view_angles(hash, value.view_angles);
    pmove_rules(hash, &value.rules);
    hash.slice(&value.events, predicted_event);
    hash.opt(value.ground_entity.as_ref(), Fnv::i32_ref);
    hash.slice(&value.touched, Fnv::i32_ref);
}

fn pmove_state(hash: &mut Fnv, value: &PmoveState) {
    hash.u8(value.pm_type as u8);
    hash.vec3(value.origin);
    hash.vec3(value.velocity);
    hash.u32(value.flags);
    hash.i32(value.pm_time);
    hash.i32(value.gravity);
    hash.i16(value.delta_angles[0]);
    hash.i16(value.delta_angles[1]);
    hash.i16(value.delta_angles[2]);
    pmove_stats(hash, &value.stats);
    hash.angles(value.view_angles);
    hash.f32_bits(value.view_height);
    hash.vec3(value.mins);
    hash.vec3(value.maxs);
}

pub(super) fn pmove_stats(hash: &mut Fnv, value: &PmoveStats) {
    hash.u32(value.features);
    hash.i32(value.no_user_control);
    hash.i32(value.knockback);
    hash.i32(value.crouch_time);
    hash.i32(value.zoom_time);
    hash.i32(value.dash_time);
    hash.i32(value.wall_jump_time);
    hash.i32(value.no_auto_attack);
    hash.i32(value.stun);
    hash.i32(value.max_speed);
    hash.i32(value.jump_speed);
    hash.i32(value.dash_speed);
    hash.i32(value.forward_time);
    hash.i32(value.crouch_slide_time);
}

fn pmove_rules(hash: &mut Fnv, value: &PmoveRules) {
    hash.bool(value.fall_damage);
    hash.bool(value.match_paused);
    hash.bool(value.snap_initially);
    hash.bool(value.skip_collision);
    hash.bool(value.skip_ladders);
}

pub(super) fn last_tick(hash: &mut Fnv, value: &LastTick) {
    hash.opt(value.0.as_ref(), tick_outcome);
}

fn tick_outcome(hash: &mut Fnv, value: &TickOutcome) {
    pmove_command(hash, &value.command);
    pmove_result(hash, &value.result);
}

fn pmove_command(hash: &mut Fnv, value: &PmoveCommand) {
    hash.u8(value.msec);
    hash.u8(value.buttons);
    hash.i8(value.forward_move);
    hash.i8(value.side_move);
    hash.i8(value.up_move);
    hash.i16(value.angles[0]);
    hash.i16(value.angles[1]);
    hash.i16(value.angles[2]);
}

fn pmove_result(hash: &mut Fnv, value: &PmoveResult) {
    hash.slice(&value.events, predicted_event);
    hash.slice(&value.touch_entities, Fnv::i32_ref);
    hash.opt(value.ground_entity.as_ref(), Fnv::i32_ref);
    hash.u8(value.water_level);
    hash.u32(value.water_type);
    hash.bool(value.ladder);
    hash.f32_bits(value.step);
}

pub(super) fn team(hash: &mut Fnv, value: &TeamC) {
    hash.u8(match value.0 {
        Team::Alpha => 0,
        Team::Beta => 1,
        Team::Spectator => 2,
    });
}

pub(super) fn stats(hash: &mut Fnv, value: &crate::entities::players::PlayerStats) {
    hash.u64(value.0.len() as u64);
    for (key, count) in &value.0 {
        hash.str(key);
        hash.i64_ref(count);
    }
}

pub(super) fn inventory(hash: &mut Fnv, value: &Inventory) {
    hash.slice(&value.owned, Fnv::bool_ref);
    hash.slice(&value.ammo, Fnv::u32_ref);
    hash.slice(&value.powerups, Fnv::u32_ref);
    weapon_opt(hash, value.selected);
    weapon_opt(hash, value.pending);
    hash.u8(match value.state {
        WeaponState::Ready => 0,
        WeaponState::Firing => 1,
        WeaponState::Reloading => 2,
        WeaponState::SwitchingUp => 3,
        WeaponState::SwitchingDown => 4,
    });
    hash.u32(value.state_ms);
    hash.bool(value.infinite_ammo);
}

fn weapon_opt(hash: &mut Fnv, value: Option<crate::combat::weapons::WeaponId>) {
    hash.opt(value.as_ref(), |hash, value| hash.u64(value.index() as u64));
}

pub(super) fn weapon_cmd(hash: &mut Fnv, value: &crate::entities::weapons::WeaponCmd) {
    player_input(hash, &value.0);
}

fn player_input(hash: &mut Fnv, value: &PlayerInput) {
    hash.bool(value.fire);
    weapon_opt(hash, value.select);
    hash.i32(value.cycle);
}

pub(super) fn projectile(hash: &mut Fnv, value: &Projectile) {
    hash.u32(value.id);
    hash.u64(value.owner as u64);
    hash.u64(value.weapon.index() as u64);
    hash.vec3(value.origin);
    hash.vec3(value.velocity);
    hash.u32(value.age_ms);
}

pub(super) fn view_angles(hash: &mut Fnv, value: ViewAngles) {
    hash.f32_bits(value.pitch);
    hash.f32_bits(value.yaw);
    hash.f32_bits(value.roll);
}
