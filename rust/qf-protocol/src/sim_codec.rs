use crate::codec::{WireReader, WireWriter};
use crate::types::ProtocolError;
use qf_math::{Vec3, ViewAngles};
use qf_sim::combat::items::{ItemId, Powerup};
use qf_sim::combat::pickups::PickupEvent;
use qf_sim::combat::{
    Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId, WeaponState,
};
use qf_sim::entities::{Destination, MoverPose, TriggerEvent, Victim};
use qf_sim::movement::pmove::{PmType, PmoveState, PmoveStats};
use qf_sim::movement::walk::WalkCommand;
use qf_sim::sound::{PlayerSound, SoundChannel, SoundEvent, SoundName, SoundPosition};

#[inline]
fn invalid(field: &'static str) -> ProtocolError {
    ProtocolError::InvalidField(field)
}

pub(crate) fn write_vec3(w: &mut WireWriter<'_>, value: &Vec3) -> Result<(), ProtocolError> {
    w.write_f32(value.x, "vec3.x")?;
    w.write_f32(value.y, "vec3.y")?;
    w.write_f32(value.z, "vec3.z")
}

pub(crate) fn read_vec3(r: &mut WireReader<'_>) -> Result<Vec3, ProtocolError> {
    Ok(Vec3 {
        x: r.read_f32("vec3.x")?,
        y: r.read_f32("vec3.y")?,
        z: r.read_f32("vec3.z")?,
    })
}

pub(crate) fn write_view_angles(
    w: &mut WireWriter<'_>,
    value: &ViewAngles,
) -> Result<(), ProtocolError> {
    w.write_f32(value.pitch, "view_angles.pitch")?;
    w.write_f32(value.yaw, "view_angles.yaw")?;
    w.write_f32(value.roll, "view_angles.roll")
}

pub(crate) fn read_view_angles(r: &mut WireReader<'_>) -> Result<ViewAngles, ProtocolError> {
    Ok(ViewAngles {
        pitch: r.read_f32("view_angles.pitch")?,
        yaw: r.read_f32("view_angles.yaw")?,
        roll: r.read_f32("view_angles.roll")?,
    })
}

pub(crate) fn write_team(w: &mut WireWriter<'_>, value: &Team) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        Team::Alpha => 0,
        Team::Beta => 1,
        Team::Spectator => 2,
    })
}

pub(crate) fn read_team(r: &mut WireReader<'_>) -> Result<Team, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(Team::Alpha),
        1 => Ok(Team::Beta),
        2 => Ok(Team::Spectator),
        _ => Err(invalid("team")),
    }
}

pub(crate) fn write_weapon_id(
    w: &mut WireWriter<'_>,
    value: &WeaponId,
) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        WeaponId::Gunblade => 0,
        WeaponId::Machinegun => 1,
        WeaponId::Riotgun => 2,
        WeaponId::GrenadeLauncher => 3,
        WeaponId::RocketLauncher => 4,
        WeaponId::Plasmagun => 5,
        WeaponId::Lasergun => 6,
        WeaponId::Electrobolt => 7,
        WeaponId::Shockwave => 8,
        WeaponId::Instagun => 9,
    })
}

pub(crate) fn read_weapon_id(r: &mut WireReader<'_>) -> Result<WeaponId, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(WeaponId::Gunblade),
        1 => Ok(WeaponId::Machinegun),
        2 => Ok(WeaponId::Riotgun),
        3 => Ok(WeaponId::GrenadeLauncher),
        4 => Ok(WeaponId::RocketLauncher),
        5 => Ok(WeaponId::Plasmagun),
        6 => Ok(WeaponId::Lasergun),
        7 => Ok(WeaponId::Electrobolt),
        8 => Ok(WeaponId::Shockwave),
        9 => Ok(WeaponId::Instagun),
        _ => Err(invalid("weapon_id")),
    }
}

fn write_option_weapon_id(
    w: &mut WireWriter<'_>,
    value: Option<WeaponId>,
) -> Result<(), ProtocolError> {
    match value {
        None => w.write_u8(0),
        Some(weapon) => {
            w.write_u8(1)?;
            write_weapon_id(w, &weapon)
        }
    }
}

fn read_option_weapon_id(r: &mut WireReader<'_>) -> Result<Option<WeaponId>, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(None),
        1 => Ok(Some(read_weapon_id(r)?)),
        _ => Err(invalid("option_weapon_id")),
    }
}

fn write_pm_type(w: &mut WireWriter<'_>, value: PmType) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        PmType::Normal => 0,
        PmType::Spectator => 1,
        PmType::Gib => 2,
        PmType::Freeze => 3,
        PmType::Chasecam => 4,
    })
}

fn read_pm_type(r: &mut WireReader<'_>) -> Result<PmType, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(PmType::Normal),
        1 => Ok(PmType::Spectator),
        2 => Ok(PmType::Gib),
        3 => Ok(PmType::Freeze),
        4 => Ok(PmType::Chasecam),
        _ => Err(invalid("pm_type")),
    }
}

pub(crate) fn write_pmove(w: &mut WireWriter<'_>, value: &PmoveState) -> Result<(), ProtocolError> {
    write_pm_type(w, value.pm_type)?;
    write_vec3(w, &value.origin)?;
    write_vec3(w, &value.velocity)?;
    w.write_u32(value.flags)?;
    w.write_i32(value.pm_time)?;
    w.write_i32(value.gravity)?;
    w.write_i16(value.delta_angles[0])?;
    w.write_i16(value.delta_angles[1])?;
    w.write_i16(value.delta_angles[2])?;
    w.write_u32(value.stats.features)?;
    w.write_i32(value.stats.no_user_control)?;
    w.write_i32(value.stats.knockback)?;
    w.write_i32(value.stats.crouch_time)?;
    w.write_i32(value.stats.zoom_time)?;
    w.write_i32(value.stats.dash_time)?;
    w.write_i32(value.stats.wall_jump_time)?;
    w.write_i32(value.stats.no_auto_attack)?;
    w.write_i32(value.stats.stun)?;
    w.write_i32(value.stats.max_speed)?;
    w.write_i32(value.stats.jump_speed)?;
    w.write_i32(value.stats.dash_speed)?;
    w.write_i32(value.stats.forward_time)?;
    w.write_i32(value.stats.crouch_slide_time)?;
    write_vec3(w, &value.view_angles)?;
    w.write_f32(value.view_height, "pmove.view_height")?;
    write_vec3(w, &value.mins)?;
    write_vec3(w, &value.maxs)
}

pub(crate) fn read_pmove(r: &mut WireReader<'_>) -> Result<PmoveState, ProtocolError> {
    let pm_type = read_pm_type(r)?;
    let origin = read_vec3(r)?;
    let velocity = read_vec3(r)?;
    let flags = r.read_u32()?;
    let pm_time = r.read_i32()?;
    let gravity = r.read_i32()?;
    let delta_angles = [r.read_i16()?, r.read_i16()?, r.read_i16()?];
    let stats = PmoveStats {
        features: r.read_u32()?,
        no_user_control: r.read_i32()?,
        knockback: r.read_i32()?,
        crouch_time: r.read_i32()?,
        zoom_time: r.read_i32()?,
        dash_time: r.read_i32()?,
        wall_jump_time: r.read_i32()?,
        no_auto_attack: r.read_i32()?,
        stun: r.read_i32()?,
        max_speed: r.read_i32()?,
        jump_speed: r.read_i32()?,
        dash_speed: r.read_i32()?,
        forward_time: r.read_i32()?,
        crouch_slide_time: r.read_i32()?,
    };
    let view_angles = read_vec3(r)?;
    let view_height = r.read_f32("pmove.view_height")?;
    let mins = read_vec3(r)?;
    let maxs = read_vec3(r)?;
    Ok(PmoveState {
        pm_type,
        origin,
        velocity,
        flags,
        pm_time,
        gravity,
        delta_angles,
        stats,
        view_angles,
        view_height,
        mins,
        maxs,
    })
}
fn validate_inventory(inv: &Inventory) -> Result<(), ProtocolError> {
    let selected = inv.selected();
    let pending = inv.pending();
    let state = inv.state();
    let timer = inv.state_remaining_ms();

    if selected.is_some_and(|weapon| !inv.owns(weapon)) {
        return Err(invalid("inventory"));
    }
    if pending.is_some_and(|weapon| !inv.owns(weapon)) {
        return Err(invalid("inventory"));
    }

    let has_owned = WeaponId::ALL.into_iter().any(|weapon| inv.owns(weapon));
    if !has_owned {
        if selected.is_some() || pending.is_some() || state != WeaponState::Ready || timer != 0 {
            return Err(invalid("inventory"));
        }
    } else if selected.is_none() {
        return Err(invalid("inventory"));
    }

    // Reselecting the selected weapon while another is pending is reachable,
    // but only if a different owned weapon was available to select first.
    if let (Some(selected), Some(pending)) = (selected, pending)
        && selected == pending
        && !WeaponId::ALL
            .into_iter()
            .any(|weapon| weapon != selected && inv.owns(weapon))
    {
        return Err(invalid("inventory"));
    }

    match state {
        WeaponState::Ready => {
            if timer != 0 {
                return Err(invalid("inventory"));
            }
        }
        WeaponState::Firing => {
            if selected.is_none() || timer == 0 || timer > selected.unwrap().def().refire_ms {
                return Err(invalid("inventory"));
            }
        }
        // The public API currently has no operation that enters Reloading.
        WeaponState::Reloading => return Err(invalid("inventory")),
        WeaponState::SwitchingUp => {
            if selected.is_none()
                || pending.is_some()
                || timer == 0
                || timer > selected.unwrap().def().switch_up_ms
            {
                return Err(invalid("inventory"));
            }
        }
        WeaponState::SwitchingDown => {
            if let (Some(selected), Some(_pending)) = (selected, pending) {
                if timer == 0 || timer > selected.def().switch_down_ms {
                    return Err(invalid("inventory"));
                }
            } else {
                return Err(invalid("inventory"));
            }
        }
    }
    Ok(())
}

#[inline]
fn inventory_weapon_index(weapon: WeaponId) -> usize {
    match weapon {
        WeaponId::Gunblade => 0,
        WeaponId::Machinegun => 1,
        WeaponId::Riotgun => 2,
        WeaponId::GrenadeLauncher => 3,
        WeaponId::RocketLauncher => 4,
        WeaponId::Plasmagun => 5,
        WeaponId::Lasergun => 6,
        WeaponId::Electrobolt => 7,
        WeaponId::Shockwave => 8,
        WeaponId::Instagun => 9,
    }
}

#[inline]
fn validate_inventory_fields(
    owned: &[bool; 10],
    selected: Option<WeaponId>,
    pending: Option<WeaponId>,
    state: WeaponState,
    timer: u32,
    switch_timings_ms: (u32, u32, u32),
) -> Result<(), ProtocolError> {
    let (switch_up_ms, refire_ms, switch_down_ms) = switch_timings_ms;
    if selected.is_some_and(|weapon| !owned[inventory_weapon_index(weapon)])
        || pending.is_some_and(|weapon| !owned[inventory_weapon_index(weapon)])
    {
        return Err(invalid("inventory"));
    }

    if selected.is_none() && owned.iter().any(|&is_owned| is_owned) {
        return Err(invalid("inventory"));
    }

    // Reselecting the selected weapon while another is pending requires another
    // owned weapon to make that pending state reachable through the public API.
    if let (Some(selected), Some(pending)) = (selected, pending)
        && selected == pending
    {
        let selected_index = inventory_weapon_index(selected);
        if !owned
            .iter()
            .enumerate()
            .any(|(index, &is_owned)| index != selected_index && is_owned)
        {
            return Err(invalid("inventory"));
        }
    }

    match state {
        WeaponState::Ready if timer == 0 => {}
        WeaponState::Firing if selected.is_some() && timer > 0 && timer <= refire_ms => {}
        WeaponState::SwitchingUp
            if selected.is_some() && pending.is_none() && timer > 0 && timer <= switch_up_ms => {}
        WeaponState::SwitchingDown
            if selected.is_some() && pending.is_some() && timer > 0 && timer <= switch_down_ms => {}
        // The public API currently has no operation that enters Reloading.
        _ => return Err(invalid("inventory")),
    }
    Ok(())
}

pub(crate) fn write_inventory(
    w: &mut WireWriter<'_>,
    value: &Inventory,
) -> Result<(), ProtocolError> {
    validate_inventory(value)?;
    for &weapon in &WeaponId::ALL {
        w.write_u32(value.ammo(weapon))?;
    }
    w.write_u32(value.powerup_seconds(Powerup::Quad))?;
    w.write_u32(value.powerup_seconds(Powerup::Warshell))?;
    w.write_u32(value.powerup_seconds(Powerup::Regen))?;
    for &weapon in &WeaponId::ALL {
        w.write_bool(value.owns(weapon))?;
    }
    write_option_weapon_id(w, value.selected())?;
    write_option_weapon_id(w, value.pending())?;
    w.write_u8(match value.state() {
        WeaponState::Ready => 0,
        WeaponState::Firing => 1,
        WeaponState::Reloading => 2,
        WeaponState::SwitchingUp => 3,
        WeaponState::SwitchingDown => 4,
    })?;
    w.write_u32(value.state_remaining_ms())?;
    w.write_bool(value.infinite_ammo())
}

pub(crate) fn read_inventory(r: &mut WireReader<'_>) -> Result<Inventory, ProtocolError> {
    // Inventory's fixed numeric/ownership prefix is 62 bytes. Read it in one
    // bounds-checked slice so snapshot decode avoids 23 individual cursor calls.
    let prefix = r.read_bytes(40 + 12 + 10)?;
    let mut offset = 0;
    let mut ammo = [0u32; 10];
    for amount in &mut ammo {
        *amount = u32::from_be_bytes([
            prefix[offset],
            prefix[offset + 1],
            prefix[offset + 2],
            prefix[offset + 3],
        ]);
        offset += 4;
    }
    let mut powerups = [0u32; 3];
    for seconds in &mut powerups {
        *seconds = u32::from_be_bytes([
            prefix[offset],
            prefix[offset + 1],
            prefix[offset + 2],
            prefix[offset + 3],
        ]);
        offset += 4;
    }
    let mut owned = [false; 10];
    for flag in &mut owned {
        *flag = match prefix[offset] {
            0 => false,
            1 => true,
            _ => return Err(invalid("inventory.owned")),
        };
        offset += 1;
    }

    let selected = read_option_weapon_id(r)?;
    let pending = read_option_weapon_id(r)?;
    let state = match r.read_u8()? {
        0 => WeaponState::Ready,
        1 => WeaponState::Firing,
        2 => return Err(invalid("inventory")),
        3 => WeaponState::SwitchingUp,
        4 => WeaponState::SwitchingDown,
        _ => return Err(invalid("inventory")),
    };
    let timer = r.read_u32()?;
    let infinite_ammo = r.read_bool()?;

    let (switch_up_ms, refire_ms, switch_down_ms) = selected
        .map(|weapon| {
            let def = weapon.def();
            (def.switch_up_ms, def.refire_ms, def.switch_down_ms)
        })
        .unwrap_or_default();
    validate_inventory_fields(
        &owned,
        selected,
        pending,
        state,
        timer,
        (switch_up_ms, refire_ms, switch_down_ms),
    )?;

    // Default is already the cleared inventory; calling clear() here would
    // repeat the full reset before reconstructing the decoded state.
    let mut inv = Inventory::default();

    if let Some(initial) = selected {
        inv.give_weapon(initial, ammo[inventory_weapon_index(initial)]);
    }
    for (index, &weapon) in WeaponId::ALL.iter().enumerate() {
        if owned[index] && Some(weapon) != selected {
            inv.give_weapon(weapon, ammo[index]);
        }
    }

    if let Some(selected) = selected {
        match state {
            WeaponState::SwitchingUp => {
                inv.tick(switch_up_ms - timer);
            }
            WeaponState::Ready | WeaponState::Firing | WeaponState::SwitchingDown => {
                inv.tick(switch_up_ms);

                if let Some(pending) = pending {
                    if pending == selected {
                        let alternate =
                            WeaponId::ALL
                                .iter()
                                .enumerate()
                                .find_map(|(index, &weapon)| {
                                    (weapon != selected && owned[index]).then_some(weapon)
                                });
                        let Some(alternate) = alternate else {
                            return Err(invalid("inventory"));
                        };
                        if !inv.request_select(alternate) || !inv.request_select(selected) {
                            return Err(invalid("inventory"));
                        }
                    } else if !inv.request_select(pending) {
                        return Err(invalid("inventory"));
                    }
                }

                match state {
                    WeaponState::Ready if pending.is_some() => {
                        // begin_refire preserves pending; expiry returns to Ready
                        // without consuming the request.
                        inv.begin_refire();
                        inv.tick(refire_ms);
                    }
                    WeaponState::Ready => {}
                    WeaponState::Firing => {
                        inv.begin_refire();
                        inv.tick(refire_ms - timer);
                    }
                    WeaponState::SwitchingDown => {
                        inv.tick(switch_down_ms - timer);
                    }
                    WeaponState::SwitchingUp | WeaponState::Reloading => {
                        return Err(invalid("inventory"));
                    }
                }
            }
            WeaponState::Reloading => return Err(invalid("inventory")),
        }
    }
    for (index, &weapon) in WeaponId::ALL.iter().enumerate() {
        // give_weapon already restored the ammo for owned weapons. Only the
        // unowned entries need the separate setter, and they remain observable.
        if !owned[index] && ammo[index] != 0 {
            // Unowned zero-ammo entries already match Inventory::default().
            inv.set_ammo(weapon, ammo[index]);
        }
    }
    if powerups[0] != 0 {
        inv.add_powerup(Powerup::Quad, powerups[0]);
    }
    if powerups[1] != 0 {
        inv.add_powerup(Powerup::Warshell, powerups[1]);
    }
    if powerups[2] != 0 {
        inv.add_powerup(Powerup::Regen, powerups[2]);
    }
    if infinite_ammo {
        inv.set_infinite_ammo(true);
    }

    if inv.selected() != selected
        || inv.pending() != pending
        || inv.state() != state
        || inv.state_remaining_ms() != timer
        || inv.infinite_ammo() != infinite_ammo
    {
        return Err(invalid("inventory"));
    }
    for (index, &weapon) in WeaponId::ALL.iter().enumerate() {
        if inv.owns(weapon) != owned[index] || inv.ammo(weapon) != ammo[index] {
            return Err(invalid("inventory"));
        }
    }
    if inv.powerup_seconds(Powerup::Quad) != powerups[0]
        || inv.powerup_seconds(Powerup::Warshell) != powerups[1]
        || inv.powerup_seconds(Powerup::Regen) != powerups[2]
    {
        return Err(invalid("inventory"));
    }
    Ok(inv)
}

pub(crate) fn write_mover(w: &mut WireWriter<'_>, value: &MoverPose) -> Result<(), ProtocolError> {
    if value.entity > u32::MAX as usize {
        return Err(invalid("mover.entity"));
    }
    if value.model > u32::MAX as usize {
        return Err(invalid("mover.model"));
    }
    w.write_u32(value.entity as u32)?;
    w.write_u32(value.model as u32)?;
    write_vec3(w, &value.origin)?;
    write_vec3(w, &value.angles)
}

pub(crate) fn read_mover(r: &mut WireReader<'_>) -> Result<MoverPose, ProtocolError> {
    Ok(MoverPose {
        entity: r.read_u32()? as usize,
        model: r.read_u32()? as usize,
        origin: read_vec3(r)?,
        angles: read_vec3(r)?,
    })
}

pub(crate) fn write_projectile(
    w: &mut WireWriter<'_>,
    value: &Projectile,
) -> Result<(), ProtocolError> {
    if value.owner >= 64 {
        return Err(invalid("projectile.owner"));
    }
    w.write_u32(value.id)?;
    w.write_u32(value.owner as u32)?;
    write_weapon_id(w, &value.weapon)?;
    write_vec3(w, &value.origin)?;
    write_vec3(w, &value.velocity)?;
    w.write_u32(value.age_ms)
}

pub(crate) fn read_projectile(r: &mut WireReader<'_>) -> Result<Projectile, ProtocolError> {
    let id = r.read_u32()?;
    let owner = r.read_u32()?;
    if owner >= 64 {
        return Err(invalid("projectile.owner"));
    }
    let weapon = read_weapon_id(r)?;
    let origin = read_vec3(r)?;
    let velocity = read_vec3(r)?;
    let age_ms = r.read_u32()?;
    Ok(Projectile {
        id,
        owner: owner as usize,
        weapon,
        origin,
        velocity,
        age_ms,
    })
}
fn write_usize_u32(
    w: &mut WireWriter<'_>,
    value: usize,
    field: &'static str,
) -> Result<(), ProtocolError> {
    if value > u32::MAX as usize {
        return Err(invalid(field));
    }
    w.write_u32(value as u32)
}

fn read_usize_u32(r: &mut WireReader<'_>) -> Result<usize, ProtocolError> {
    Ok(r.read_u32()? as usize)
}

fn write_option_u8_slot(w: &mut WireWriter<'_>, value: Option<u8>) -> Result<(), ProtocolError> {
    match value {
        None => w.write_u8(0),
        Some(slot) => {
            if slot >= 64 {
                return Err(invalid("slot"));
            }
            w.write_u8(1)?;
            w.write_u8(slot)
        }
    }
}

fn read_option_u8_slot(r: &mut WireReader<'_>) -> Result<Option<u8>, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(None),
        1 => {
            let slot = r.read_u8()?;
            if slot >= 64 {
                return Err(invalid("slot"));
            }
            Ok(Some(slot))
        }
        _ => Err(invalid("slot")),
    }
}

pub(crate) fn write_weapon_event(
    w: &mut WireWriter<'_>,
    value: &WeaponEvent,
) -> Result<(), ProtocolError> {
    match value {
        WeaponEvent::Fired {
            player,
            weapon,
            origin,
            direction,
        } => {
            if *player >= 64 {
                return Err(invalid("weapon_event.player"));
            }
            w.write_u8(0)?;
            w.write_u32(*player as u32)?;
            write_weapon_id(w, weapon)?;
            write_vec3(w, origin)?;
            write_vec3(w, direction)
        }
        WeaponEvent::Tracer {
            player,
            weapon,
            from,
            to,
        } => {
            if *player >= 64 {
                return Err(invalid("weapon_event.player"));
            }
            w.write_u8(1)?;
            w.write_u32(*player as u32)?;
            write_weapon_id(w, weapon)?;
            write_vec3(w, from)?;
            write_vec3(w, to)
        }
        WeaponEvent::Projectile {
            id,
            weapon,
            origin,
            velocity,
        } => {
            w.write_u8(2)?;
            w.write_u32(*id)?;
            write_weapon_id(w, weapon)?;
            write_vec3(w, origin)?;
            write_vec3(w, velocity)
        }
        WeaponEvent::Impact {
            weapon,
            origin,
            normal,
            victim,
        } => {
            w.write_u8(3)?;
            write_weapon_id(w, weapon)?;
            write_vec3(w, origin)?;
            write_vec3(w, normal)?;
            match victim {
                None => w.write_u8(0),
                Some(slot) => {
                    if *slot >= 64 {
                        return Err(invalid("weapon_event.victim"));
                    }
                    w.write_u8(1)?;
                    w.write_u32(*slot as u32)
                }
            }
        }
        WeaponEvent::Damage { .. } => Err(invalid("weapon_event")),
    }
}

pub(crate) fn read_weapon_event(r: &mut WireReader<'_>) -> Result<WeaponEvent, ProtocolError> {
    match r.read_u8()? {
        0 => {
            let player = r.read_u32()?;
            if player >= 64 {
                return Err(invalid("weapon_event.player"));
            }
            let weapon = read_weapon_id(r)?;
            let origin = read_vec3(r)?;
            let direction = read_vec3(r)?;
            Ok(WeaponEvent::Fired {
                player: player as usize,
                weapon,
                origin,
                direction,
            })
        }
        1 => {
            let player = r.read_u32()?;
            if player >= 64 {
                return Err(invalid("weapon_event.player"));
            }
            let weapon = read_weapon_id(r)?;
            let from = read_vec3(r)?;
            let to = read_vec3(r)?;
            Ok(WeaponEvent::Tracer {
                player: player as usize,
                weapon,
                from,
                to,
            })
        }
        2 => {
            let id = r.read_u32()?;
            let weapon = read_weapon_id(r)?;
            let origin = read_vec3(r)?;
            let velocity = read_vec3(r)?;
            Ok(WeaponEvent::Projectile {
                id,
                weapon,
                origin,
                velocity,
            })
        }
        3 => {
            let weapon = read_weapon_id(r)?;
            let origin = read_vec3(r)?;
            let normal = read_vec3(r)?;
            let victim = match r.read_u8()? {
                0 => None,
                1 => {
                    let slot = r.read_u32()?;
                    if slot >= 64 {
                        return Err(invalid("weapon_event.victim"));
                    }
                    Some(slot as usize)
                }
                _ => return Err(invalid("weapon_event.victim")),
            };
            Ok(WeaponEvent::Impact {
                weapon,
                origin,
                normal,
                victim,
            })
        }
        4 => Err(invalid("weapon_event")),
        _ => Err(invalid("weapon_event")),
    }
}

pub(crate) fn write_trigger_event(
    w: &mut WireWriter<'_>,
    value: &TriggerEvent,
) -> Result<(), ProtocolError> {
    match value {
        TriggerEvent::JumpPad {
            entity,
            actor,
            origin,
            velocity,
        } => {
            w.write_u8(0)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            write_option_u8_slot(w, *actor)?;
            write_vec3(w, origin)?;
            write_vec3(w, velocity)
        }
        TriggerEvent::Teleport {
            entity,
            actor,
            origin,
            destination,
            velocity,
        } => {
            w.write_u8(1)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            write_option_u8_slot(w, *actor)?;
            write_vec3(w, origin)?;
            write_vec3(w, &destination.origin)?;
            write_vec3(w, &destination.angles)?;
            write_vec3(w, velocity)
        }
        TriggerEvent::Hurt {
            entity,
            victim,
            damage,
            kill,
            no_protection,
        } => {
            w.write_u8(2)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            write_option_u8_slot(w, *victim)?;
            w.write_i32(*damage)?;
            w.write_bool(*kill)?;
            w.write_bool(*no_protection)
        }
        TriggerEvent::Used { source, target } => {
            w.write_u8(3)?;
            write_usize_u32(w, *source, "trigger.source")?;
            write_usize_u32(w, *target, "trigger.target")
        }
        TriggerEvent::Message { entity, text } => {
            w.write_u8(4)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            w.write_str(text)
        }
        TriggerEvent::Kill { entity, victim } => {
            w.write_u8(5)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            write_option_u8_slot(w, *victim)
        }
        TriggerEvent::Telefrag { entity, victim } => {
            w.write_u8(6)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            match victim {
                Victim::Slot(slot) => {
                    if *slot >= 64 {
                        return Err(invalid("trigger.victim_slot"));
                    }
                    w.write_u8(0)?;
                    w.write_u8(*slot)
                }
                Victim::Player => w.write_u8(1),
                Victim::Occupant(id) => {
                    w.write_u8(2)?;
                    w.write_u32(*id)
                }
            }
        }
        TriggerEvent::Crush {
            entity,
            victim,
            damage,
        } => {
            w.write_u8(7)?;
            write_usize_u32(w, *entity, "trigger.entity")?;
            write_option_u8_slot(w, *victim)?;
            w.write_i32(*damage)
        }
    }
}

pub(crate) fn read_trigger_event(r: &mut WireReader<'_>) -> Result<TriggerEvent, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(TriggerEvent::JumpPad {
            entity: read_usize_u32(r)?,
            actor: read_option_u8_slot(r)?,
            origin: read_vec3(r)?,
            velocity: read_vec3(r)?,
        }),
        1 => {
            let entity = read_usize_u32(r)?;
            let actor = read_option_u8_slot(r)?;
            let origin = read_vec3(r)?;
            let destination_origin = read_vec3(r)?;
            let angles = read_vec3(r)?;
            let velocity = read_vec3(r)?;
            Ok(TriggerEvent::Teleport {
                entity,
                actor,
                origin,
                destination: Destination {
                    origin: destination_origin,
                    angles,
                },
                velocity,
            })
        }
        2 => Ok(TriggerEvent::Hurt {
            entity: read_usize_u32(r)?,
            victim: read_option_u8_slot(r)?,
            damage: r.read_i32()?,
            kill: r.read_bool()?,
            no_protection: r.read_bool()?,
        }),
        3 => Ok(TriggerEvent::Used {
            source: read_usize_u32(r)?,
            target: read_usize_u32(r)?,
        }),
        4 => Ok(TriggerEvent::Message {
            entity: read_usize_u32(r)?,
            text: r.read_str()?.to_owned(),
        }),
        5 => Ok(TriggerEvent::Kill {
            entity: read_usize_u32(r)?,
            victim: read_option_u8_slot(r)?,
        }),
        6 => {
            let entity = read_usize_u32(r)?;
            let victim = match r.read_u8()? {
                0 => {
                    let slot = r.read_u8()?;
                    if slot >= 64 {
                        return Err(invalid("trigger.victim_slot"));
                    }
                    Victim::Slot(slot)
                }
                1 => Victim::Player,
                2 => Victim::Occupant(r.read_u32()?),
                _ => return Err(invalid("trigger.victim")),
            };
            Ok(TriggerEvent::Telefrag { entity, victim })
        }
        7 => Ok(TriggerEvent::Crush {
            entity: read_usize_u32(r)?,
            victim: read_option_u8_slot(r)?,
            damage: r.read_i32()?,
        }),
        _ => Err(invalid("trigger_event")),
    }
}

pub(crate) fn write_pickup_event(
    w: &mut WireWriter<'_>,
    value: &PickupEvent,
) -> Result<(), ProtocolError> {
    match value {
        PickupEvent::PickedUp {
            pickup,
            item,
            player,
        } => {
            if *player >= 64 {
                return Err(invalid("pickup.player"));
            }
            if item.0 >= qf_sim::combat::items::ITEM_DEFS.len() {
                return Err(invalid("item_id"));
            }
            w.write_u8(0)?;
            write_usize_u32(w, *pickup, "pickup.pickup")?;
            write_usize_u32(w, item.0, "item_id")?;
            w.write_u32(*player as u32)
        }
        PickupEvent::Respawned { pickup, item } => {
            if item.0 >= qf_sim::combat::items::ITEM_DEFS.len() {
                return Err(invalid("item_id"));
            }
            w.write_u8(1)?;
            write_usize_u32(w, *pickup, "pickup.pickup")?;
            write_usize_u32(w, item.0, "item_id")
        }
    }
}

pub(crate) fn read_pickup_event(r: &mut WireReader<'_>) -> Result<PickupEvent, ProtocolError> {
    match r.read_u8()? {
        0 => {
            let pickup = read_usize_u32(r)?;
            let item_index = read_usize_u32(r)?;
            if item_index >= qf_sim::combat::items::ITEM_DEFS.len() {
                return Err(invalid("item_id"));
            }
            let player = r.read_u32()?;
            if player >= 64 {
                return Err(invalid("pickup.player"));
            }
            Ok(PickupEvent::PickedUp {
                pickup,
                item: ItemId(item_index),
                player: player as usize,
            })
        }
        1 => {
            let pickup = read_usize_u32(r)?;
            let item_index = read_usize_u32(r)?;
            if item_index >= qf_sim::combat::items::ITEM_DEFS.len() {
                return Err(invalid("item_id"));
            }
            Ok(PickupEvent::Respawned {
                pickup,
                item: ItemId(item_index),
            })
        }
        _ => Err(invalid("pickup_event")),
    }
}
fn write_sound_name(w: &mut WireWriter<'_>, value: &SoundName) -> Result<(), ProtocolError> {
    match value {
        SoundName::Path(path) => {
            w.write_u8(0)?;
            w.write_str(path)
        }
        SoundName::Player(sound) => {
            w.write_u8(1)?;
            match sound {
                PlayerSound::Jump => w.write_u8(0),
                PlayerSound::Dash => w.write_u8(1),
                PlayerSound::WallJump => w.write_u8(2),
                PlayerSound::Fall(severity) => {
                    w.write_u8(3)?;
                    w.write_u8(*severity)
                }
            }
        }
    }
}

fn read_sound_name(r: &mut WireReader<'_>) -> Result<SoundName, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(SoundName::Path(r.read_str()?.to_owned())),
        1 => match r.read_u8()? {
            0 => Ok(SoundName::Player(PlayerSound::Jump)),
            1 => Ok(SoundName::Player(PlayerSound::Dash)),
            2 => Ok(SoundName::Player(PlayerSound::WallJump)),
            3 => Ok(SoundName::Player(PlayerSound::Fall(r.read_u8()?))),
            _ => Err(invalid("player_sound")),
        },
        _ => Err(invalid("sound_name")),
    }
}

fn write_sound_position(
    w: &mut WireWriter<'_>,
    value: &SoundPosition,
) -> Result<(), ProtocolError> {
    match value {
        SoundPosition::Local => w.write_u8(0),
        SoundPosition::World {
            origin,
            attenuation,
        } => {
            w.write_u8(1)?;
            write_vec3(w, origin)?;
            w.write_f32(*attenuation, "sound.attenuation")
        }
    }
}

fn read_sound_position(r: &mut WireReader<'_>) -> Result<SoundPosition, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(SoundPosition::Local),
        1 => Ok(SoundPosition::World {
            origin: read_vec3(r)?,
            attenuation: r.read_f32("sound.attenuation")?,
        }),
        _ => Err(invalid("sound_position")),
    }
}

fn write_sound_channel(w: &mut WireWriter<'_>, value: &SoundChannel) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        SoundChannel::Auto => 0,
        SoundChannel::Pain => 1,
        SoundChannel::Voice => 2,
        SoundChannel::Item => 3,
        SoundChannel::Body => 4,
        SoundChannel::MuzzleFlash => 5,
    })
}

fn read_sound_channel(r: &mut WireReader<'_>) -> Result<SoundChannel, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(SoundChannel::Auto),
        1 => Ok(SoundChannel::Pain),
        2 => Ok(SoundChannel::Voice),
        3 => Ok(SoundChannel::Item),
        4 => Ok(SoundChannel::Body),
        5 => Ok(SoundChannel::MuzzleFlash),
        _ => Err(invalid("sound_channel")),
    }
}

pub(crate) fn write_sound_event(
    w: &mut WireWriter<'_>,
    value: &SoundEvent,
) -> Result<(), ProtocolError> {
    match value {
        SoundEvent::Play {
            sound,
            position,
            volume,
            channel,
        } => {
            w.write_u8(0)?;
            write_sound_name(w, sound)?;
            write_sound_position(w, position)?;
            w.write_f32(*volume, "sound.volume")?;
            write_sound_channel(w, channel)
        }
        SoundEvent::LoopStart {
            key,
            sound,
            position,
            volume,
        } => {
            w.write_u8(1)?;
            w.write_u32(*key)?;
            write_sound_name(w, sound)?;
            write_sound_position(w, position)?;
            w.write_f32(*volume, "sound.volume")
        }
        SoundEvent::LoopStop { key } => {
            w.write_u8(2)?;
            w.write_u32(*key)
        }
    }
}

pub(crate) fn read_sound_event(r: &mut WireReader<'_>) -> Result<SoundEvent, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(SoundEvent::Play {
            sound: read_sound_name(r)?,
            position: read_sound_position(r)?,
            volume: r.read_f32("sound.volume")?,
            channel: read_sound_channel(r)?,
        }),
        1 => Ok(SoundEvent::LoopStart {
            key: r.read_u32()?,
            sound: read_sound_name(r)?,
            position: read_sound_position(r)?,
            volume: r.read_f32("sound.volume")?,
        }),
        2 => Ok(SoundEvent::LoopStop { key: r.read_u32()? }),
        _ => Err(invalid("sound_event")),
    }
}

pub(crate) fn write_walk_command(
    w: &mut WireWriter<'_>,
    value: &WalkCommand,
) -> Result<(), ProtocolError> {
    if !value.forward.is_finite() || value.forward < -1.0 || value.forward > 1.0 {
        return Err(invalid("walk.forward"));
    }
    if !value.right.is_finite() || value.right < -1.0 || value.right > 1.0 {
        return Err(invalid("walk.right"));
    }
    if !value.up.is_finite() || value.up < -1.0 || value.up > 1.0 {
        return Err(invalid("walk.up"));
    }
    w.write_f32(value.forward, "walk.forward")?;
    w.write_f32(value.right, "walk.right")?;
    w.write_f32(value.up, "walk.up")?;
    w.write_bool(value.special)?;
    w.write_bool(value.zoom)?;
    write_view_angles(w, &value.view_angles)
}

pub(crate) fn read_walk_command(r: &mut WireReader<'_>) -> Result<WalkCommand, ProtocolError> {
    let forward = r.read_f32("walk.forward")?;
    let right = r.read_f32("walk.right")?;
    let up = r.read_f32("walk.up")?;
    if forward < -1.0 || forward > 1.0 {
        return Err(invalid("walk.forward"));
    }
    if right < -1.0 || right > 1.0 {
        return Err(invalid("walk.right"));
    }
    if up < -1.0 || up > 1.0 {
        return Err(invalid("walk.up"));
    }
    let special = r.read_bool()?;
    let zoom = r.read_bool()?;
    let view_angles = read_view_angles(r)?;
    Ok(WalkCommand {
        forward,
        right,
        up,
        special,
        zoom,
        view_angles,
    })
}

pub(crate) fn write_player_input(
    w: &mut WireWriter<'_>,
    value: &PlayerInput,
) -> Result<(), ProtocolError> {
    w.write_bool(value.fire)?;
    write_option_weapon_id(w, value.select)?;
    if value.cycle < i8::MIN as i32 || value.cycle > i8::MAX as i32 {
        return Err(invalid("player_input.cycle"));
    }
    w.write_i8(value.cycle as i8)
}

pub(crate) fn read_player_input(r: &mut WireReader<'_>) -> Result<PlayerInput, ProtocolError> {
    Ok(PlayerInput {
        fire: r.read_bool()?,
        select: read_option_weapon_id(r)?,
        cycle: r.read_i8()? as i32,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inventory_reachable_ready_round_trip() {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::RocketLauncher, 7);
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.tick(WeaponId::RocketLauncher.def().switch_up_ms);
        inv.set_ammo(WeaponId::Machinegun, 23);
        inv.add_powerup(Powerup::Quad, 30);
        inv.set_infinite_ammo(true);

        let mut out = [0u8; 256];
        let mut w = WireWriter::new(&mut out);
        write_inventory(&mut w, &inv).unwrap();
        let len = w.position();
        let mut r = WireReader::new(&out[..len]);
        let restored = read_inventory(&mut r).unwrap();
        r.finish().unwrap();

        assert_eq!(restored.selected(), inv.selected());
        assert_eq!(restored.pending(), inv.pending());
        assert_eq!(restored.state(), inv.state());
        assert_eq!(restored.state_remaining_ms(), inv.state_remaining_ms());
        for &weapon in &WeaponId::ALL {
            assert_eq!(restored.owns(weapon), inv.owns(weapon));
            assert_eq!(restored.ammo(weapon), inv.ammo(weapon));
        }
    }

    #[test]
    fn damage_and_out_of_range_item_are_rejected() {
        let mut out = [0u8; 128];
        let damage = WeaponEvent::Damage {
            victim: 0,
            attacker: 1,
            weapon: WeaponId::RocketLauncher,
            amount: 25.0,
        };
        let mut w = WireWriter::new(&mut out);
        assert!(matches!(
            write_weapon_event(&mut w, &damage),
            Err(ProtocolError::InvalidField(_))
        ));

        let bad_item = PickupEvent::Respawned {
            pickup: 0,
            item: ItemId(qf_sim::combat::items::ITEM_DEFS.len()),
        };
        let mut w = WireWriter::new(&mut out);
        assert!(matches!(
            write_pickup_event(&mut w, &bad_item),
            Err(ProtocolError::InvalidField(_))
        ));
    }
}

#[cfg(test)]
mod inventory_phase_tests {
    use super::*;

    fn assert_inventory_eq(actual: &Inventory, expected: &Inventory) {
        assert_eq!(actual.selected(), expected.selected());
        assert_eq!(actual.pending(), expected.pending());
        assert_eq!(actual.state(), expected.state());
        assert_eq!(actual.state_remaining_ms(), expected.state_remaining_ms());
        assert_eq!(actual.infinite_ammo(), expected.infinite_ammo());
        for &weapon in &WeaponId::ALL {
            assert_eq!(actual.owns(weapon), expected.owns(weapon));
            assert_eq!(actual.ammo(weapon), expected.ammo(weapon));
        }
        assert_eq!(
            actual.powerup_seconds(Powerup::Quad),
            expected.powerup_seconds(Powerup::Quad)
        );
        assert_eq!(
            actual.powerup_seconds(Powerup::Warshell),
            expected.powerup_seconds(Powerup::Warshell)
        );
        assert_eq!(
            actual.powerup_seconds(Powerup::Regen),
            expected.powerup_seconds(Powerup::Regen)
        );
    }

    fn round_trip(inv: &Inventory) {
        let mut out = [0u8; 256];
        let mut w = WireWriter::new(&mut out);
        write_inventory(&mut w, inv).unwrap();
        let len = w.position();
        let mut r = WireReader::new(&out[..len]);
        let restored = read_inventory(&mut r).unwrap();
        r.finish().unwrap();
        assert_inventory_eq(&restored, inv);
    }

    fn armed() -> Inventory {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 5);
        inv.set_ammo(WeaponId::Machinegun, 23); // Ammo may exist without ownership.
        inv.add_powerup(Powerup::Quad, 11);
        inv.add_powerup(Powerup::Warshell, 7);
        inv.add_powerup(Powerup::Regen, 3);
        inv.set_infinite_ammo(true);
        inv
    }

    #[test]
    fn ready_inventory_preserves_unowned_ammo_powerups_and_flags() {
        let mut inv = armed();
        inv.tick(WeaponId::Gunblade.def().switch_up_ms);
        round_trip(&inv);
    }

    #[test]
    fn firing_and_ready_with_pending_round_trip() {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 5);
        inv.tick(WeaponId::Gunblade.def().switch_up_ms);
        assert!(inv.request_select(WeaponId::RocketLauncher));
        inv.begin_refire();

        assert_eq!(inv.selected(), Some(WeaponId::Gunblade));
        assert_eq!(inv.pending(), Some(WeaponId::RocketLauncher));
        assert_eq!(inv.state(), WeaponState::Firing);
        round_trip(&inv);

        inv.tick(WeaponId::Gunblade.def().refire_ms);
        assert_eq!(inv.state(), WeaponState::Ready);
        assert_eq!(inv.pending(), Some(WeaponId::RocketLauncher));
        round_trip(&inv);
    }

    #[test]
    fn partial_firing_timer_with_pending_round_trips() {
        let mut inv = Inventory::default();
        inv.give_weapon(WeaponId::Gunblade, 0);
        inv.give_weapon(WeaponId::RocketLauncher, 5);
        inv.tick(WeaponId::Gunblade.def().switch_up_ms);
        assert!(inv.request_select(WeaponId::RocketLauncher));
        inv.begin_refire();
        inv.tick(17);
        round_trip(&inv);
    }

    #[test]
    fn switching_up_down_and_reselect_round_trip() {
        let mut switching_up = Inventory::default();
        switching_up.give_weapon(WeaponId::Machinegun, 12);
        switching_up.tick(40);
        round_trip(&switching_up);

        let mut switching_down = armed();
        switching_down.tick(WeaponId::Gunblade.def().switch_up_ms);
        assert!(switching_down.request_select(WeaponId::RocketLauncher));
        switching_down.tick(20);
        round_trip(&switching_down);

        // Reselecting the held weapon changes pending without restarting the
        // lower timer, making pending == selected a reachable state.
        assert!(switching_down.request_select(WeaponId::Gunblade));
        assert_eq!(switching_down.pending(), Some(WeaponId::Gunblade));
        round_trip(&switching_down);
    }

    #[test]
    fn ready_with_reselected_current_weapon_round_trips() {
        let mut inv = armed();
        inv.tick(WeaponId::Gunblade.def().switch_up_ms);
        assert!(inv.request_select(WeaponId::RocketLauncher));
        assert!(inv.request_select(WeaponId::Gunblade));
        inv.begin_refire();
        inv.tick(WeaponId::Gunblade.def().refire_ms);
        assert_eq!(inv.state(), WeaponState::Ready);
        assert_eq!(inv.pending(), Some(WeaponId::Gunblade));
        round_trip(&inv);
    }
}
