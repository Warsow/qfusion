use crate::movement::pmove::{MASK_PLAYERSOLID, PmType};

use super::step::{door_go_down, door_go_up, linear_position, plat_go_down, plat_go_up};
use super::*;

pub(super) fn physics_pusher(world: &mut World, ctx: &mut Ctx, team: &[usize], time_ms: i64) {
    let mut moved: Vec<(usize, Vec3, Vec3)> = Vec::new();
    let mut blocked = None;
    for &part in team {
        let m = world
            .get::<Mover>(mover_entity(world, part))
            .expect("mover component");
        if !m.active || (m.velocity.is_zero() && m.avelocity.is_zero() && m.linear.is_none()) {
            continue;
        }
        let amove = m.avelocity * FRAME_S;
        let delta = match &m.linear {
            Some(linear) => linear_position(linear, time_ms) - m.origin,
            None => m.velocity * FRAME_S,
        };
        let result = if m.pushes {
            push(world, ctx, part, delta, amove)
        } else {
            let m = mv(world, part);
            m.origin += delta;
            m.angles += amove;
            refresh_mover_poses(world);
            Ok(())
        };
        if let Err(victim) = result {
            blocked = Some((part, victim));
            break;
        }
        moved.push((part, delta, amove));
    }
    let Some((obstacle_of, victim)) = blocked else {
        return;
    };
    for (part, delta, amove) in moved {
        let m = mv(world, part);
        m.origin -= delta;
        m.angles -= amove;
    }
    refresh_mover_poses(world);
    for &part in team {
        if let Some((due, _)) = &mut mv(world, part).think {
            *due += FRAME_MS;
        }
    }
    blocked_by_player(world, obstacle_of, victim);
}

/// `moveinfo.blocked` with the player as the obstacle.
fn blocked_by_player(world: &mut World, i: usize, victim: Option<u8>) {
    let m = mv(world, i);
    let (lump, dmg, kind, state, flags, wait) =
        (m.lump, m.dmg, m.kind, m.state, m.spawnflags, m.wait_s);
    if kind == MoverKind::Button {
        return;
    }
    world
        .resource_mut::<super::components::Outbox>()
        .events
        .push(TriggerEvent::Crush {
            entity: lump,
            victim,
            damage: dmg,
        });
    match kind {
        MoverKind::Door | MoverKind::DoorRotating => {
            if flags & DOOR_CRUSHER != 0 || wait < 0.0 {
                return;
            }
            let leader = mv(world, i).leader_lump;
            for part in team_of(world, leader) {
                if state == State::Down {
                    door_go_up(world, part);
                } else {
                    door_go_down(world, part);
                }
            }
        }
        MoverKind::Plat => match state {
            State::Up => plat_go_down(world, i),
            State::Down => plat_go_up(world, i),
            _ => {}
        },
        _ => {}
    }
}

fn blocked_at(world: &World, ctx: &Ctx, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
    let all = MoverWorld::new(
        ctx.world,
        ctx.models,
        &world.resource::<MoverPoseCache>().poses,
    );
    let trace = all.trace(origin, mins, maxs, origin, MASK_PLAYERSOLID);
    trace.start_solid || trace.all_solid
}

/// `SV_Push` for one pusher; false when a player blocks it.
fn push(
    world: &mut World,
    ctx: &mut Ctx,
    i: usize,
    delta: Vec3,
    amove: Vec3,
) -> Result<(), Option<u8>> {
    let m = mv(world, i);
    let (old_origin, old_angles) = (m.origin, m.angles);
    m.origin += delta;
    m.angles += amove;
    let (lump, pusher_origin, bounds) = (
        m.lump,
        m.origin,
        abs_bounds(m.origin, m.angles, m.mins, m.maxs),
    );
    refresh_mover_poses(world);

    let mut pushed_players: [Option<(usize, Vec3)>; 64] = [None; 64];
    let mut pushed_count = 0;
    for index in 0..ctx.players.len() {
        let (pm_type, origin, mins, maxs, ground) = {
            let Some(player) = &ctx.players[index] else {
                continue;
            };
            (
                player.state.pm_type,
                player.state.origin,
                player.state.mins,
                player.state.maxs,
                player.ground_entity,
            )
        };
        if pm_type > PmType::Normal {
            continue;
        }
        let riding = ground == Some(lump as i32);
        if !riding {
            let overlaps = bounds.overlaps_open(&Bounds::at(origin, mins, maxs));
            if !overlaps || !blocked_at(world, ctx, origin, mins, maxs) {
                continue;
            }
        }

        let mut pushed = origin + delta;
        if !amove.is_zero() {
            let relative = pushed - pusher_origin;
            let rotated = Angles::from_array((-amove).to_array())
                .to_axis()
                .mul_vec3(relative);
            pushed += rotated - relative;
        }
        if !blocked_at(world, ctx, pushed, mins, maxs) {
            ctx.players[index].as_mut().unwrap().state.origin = pushed;
            pushed_players[pushed_count] = Some((index, origin));
            pushed_count += 1;
            continue;
        }
        // Staying put is fine when the old position is still free.
        if !blocked_at(world, ctx, origin, mins, maxs) {
            continue;
        }
        for (index, origin) in pushed_players.into_iter().take(pushed_count).flatten() {
            ctx.players[index].as_mut().unwrap().state.origin = origin;
        }
        let m = mv(world, i);
        m.origin = old_origin;
        m.angles = old_angles;
        refresh_mover_poses(world);
        return Err(ctx.players[index].as_ref().unwrap().slot);
    }
    Ok(())
}
