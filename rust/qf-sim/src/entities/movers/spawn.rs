use super::step::use_mover;
use super::*;

// ---------------------------------------------------------------- spawning

fn model_of(entity: &LumpEntity) -> Option<usize> {
    entity
        .get("model")?
        .strip_prefix('*')?
        .parse::<usize>()
        .ok()
        .filter(|&model| model != 0)
}

fn key(entity: &LumpEntity, name: &str) -> f32 {
    entity.get(name).map_or(0.0, atof)
}

fn or_default(value: f32, default: f32) -> f32 {
    if value != 0.0 { value } else { default }
}

pub(in crate::entities) fn spawn_all(
    world: &mut World,
    lump: &[LumpEntity],
    models: &(impl BrushModels + ?Sized),
) {
    world.insert_resource(MoverIndex::default());
    world.insert_resource(MoverPoseCache::default());
    let mut movers = Vec::new();
    for (index, entity) in lump.iter().enumerate() {
        let Some(Some(ecs)) = world.resource::<Registry>().by_lump.get(index).copied() else {
            continue;
        };
        let classname = entity
            .get("classname")
            .unwrap_or_default()
            .to_ascii_lowercase();
        let kind = match classname.as_str() {
            "func_door" => MoverKind::Door,
            "func_door_rotating" => MoverKind::DoorRotating,
            "func_plat" => MoverKind::Plat,
            "func_button" => MoverKind::Button,
            "func_rotating" => MoverKind::Rotating,
            "func_explosive" => MoverKind::Explosive,
            "func_wall" => MoverKind::Wall,
            _ => continue,
        };
        let Some(model) = model_of(entity) else {
            continue;
        };
        let Some((mins, maxs)) = models.model_bounds(model) else {
            continue;
        };
        movers.push(build(ecs, index, kind, model, mins, maxs, entity));
    }
    link_teams(&mut movers);
    let mover_lumps: Vec<usize> = movers.iter().map(|mover| mover.lump).collect();
    for mover in movers {
        let (entity, lump, can_use) = (mover.entity, mover.lump, mover.can_use);
        world.entity_mut(entity).insert(mover);
        if can_use {
            world.entity_mut(entity).insert(UseKind::Mover(lump));
        }
    }
    world.resource_mut::<MoverIndex>().mover_lumps = mover_lumps.clone();
    refresh_mover_poses(world);

    for lump in mover_lumps {
        let (kind, spawnflags, start_open_use) = {
            let entity = mover_entity(world, lump);
            let m = world.get::<Mover>(entity).expect("mover component");
            (
                m.kind,
                m.spawnflags,
                m.kind == MoverKind::Rotating && m.spawnflags & ROTATING_START_OFF == 0,
            )
        };
        if kind == MoverKind::Plat {
            spawn_plat_trigger(world, lump, spawnflags);
        }
        if start_open_use {
            use_mover(world, lump);
        }
    }
    refresh_mover_poses(world);
}
#[allow(clippy::too_many_arguments)]
fn build(
    entity: Entity,
    lump: usize,
    kind: MoverKind,
    model: usize,
    mins: Vec3,
    maxs: Vec3,
    source: &LumpEntity,
) -> Mover {
    let spawnflags = source.get("spawnflags").map_or(0, atoi);
    let origin = source
        .get("origin")
        .and_then(Vec3::parse)
        .unwrap_or(Vec3::ZERO);
    let size = maxs - mins;
    let dmg = or_default(key(source, "dmg"), 2.0) as i32;
    let mut m = Mover {
        entity,
        lump,
        kind,
        model,
        origin,
        angles: Vec3::ZERO,
        mins,
        maxs,
        velocity: Vec3::ZERO,
        avelocity: Vec3::ZERO,
        linear: None,
        state: State::Bottom,
        speed: 0.0,
        wait_s: key(source, "wait"),
        movedir: Vec3::ZERO,
        distance: 0.0,
        start_origin: origin,
        end_origin: origin,
        start_angles: Vec3::ZERO,
        end_angles: Vec3::ZERO,
        dest: origin,
        dest_angles: Vec3::ZERO,
        end_func: None,
        think: None,
        spawnflags,
        dmg,
        health: 0,
        max_health: 0,
        accel: 0.0,
        decel: 0.0,
        current_speed: 0.0,
        team: source.get("team").map(str::to_owned),
        leader_lump: 0,
        next_lump: None,
        follower: false,
        pushes: true,
        trigger_stamp: i64::MIN / 2,
        touchable: false,
        active: true,
        can_use: true,
        delay_s: key(source, "delay"),
        initial_active: true,
        initial_can_use: true,
        initial_max_health: 0,
    };
    let health = source.get("health").map_or(0, atoi);
    let lip = |default: f32| or_default(key(source, "lip"), default);
    match kind {
        MoverKind::Door => {
            m.movedir = movedir(source);
            m.speed = or_default(key(source, "speed"), 600.0);
            m.wait_s = or_default(m.wait_s, 2.0);
            if health > 0 {
                m.health = health;
                m.max_health = health;
            }
            m.distance = (0..3).map(|i| m.movedir[i].abs() * size[i]).sum::<f32>() - lip(8.0);
            m.start_origin = origin;
            m.end_origin = origin + m.movedir * m.distance;
            if spawnflags & DOOR_START_OPEN != 0 {
                m.origin = m.end_origin;
                std::mem::swap(&mut m.start_origin, &mut m.end_origin);
                m.movedir = -m.movedir;
            }
            m.think = Some((
                1,
                if m.health > 0 || source.get("targetname").is_some() {
                    MoverThink::CalcMoveSpeed
                } else {
                    MoverThink::SpawnDoorTrigger
                },
            ));
        }
        MoverKind::DoorRotating => {
            m.speed = or_default(key(source, "speed"), 100.0);
            m.wait_s = or_default(m.wait_s, 3.0);
            m.movedir = if spawnflags & DOOR_X_AXIS != 0 {
                Vec3::Z
            } else if spawnflags & DOOR_Y_AXIS != 0 {
                Vec3::X
            } else {
                Vec3::Y
            };
            if spawnflags & DOOR_REVERSE != 0 {
                m.movedir = -m.movedir;
            }
            m.distance = or_default(key(source, "distance"), 90.0);
            if health > 0 {
                m.health = health;
                m.max_health = health;
            }
            m.start_angles = Vec3::ZERO;
            m.end_angles = m.movedir * m.distance;
            if spawnflags & DOOR_START_OPEN != 0 {
                m.angles = m.end_angles;
                std::mem::swap(&mut m.start_angles, &mut m.end_angles);
                m.movedir = -m.movedir;
            }
            m.think = Some((
                1,
                if m.health > 0 || source.get("targetname").is_some() {
                    MoverThink::CalcMoveSpeed
                } else {
                    MoverThink::SpawnDoorTrigger
                },
            ));
        }
        MoverKind::Plat => {
            m.speed = or_default(key(source, "speed"), 300.0);
            let height = key(source, "height");
            m.start_origin = origin;
            m.end_origin = origin;
            m.end_origin[2] -= if height != 0.0 {
                height
            } else {
                size[2] - lip(8.0)
            };
            m.distance = lip(8.0);
            if source.get("targetname").is_some() {
                m.state = State::Top;
            } else {
                m.origin = m.end_origin;
                m.state = State::Bottom;
            }
        }
        MoverKind::Button => {
            m.movedir = movedir(source);
            m.speed = or_default(key(source, "speed"), 40.0);
            m.wait_s = or_default(m.wait_s, 3.0);
            m.distance = (0..3).map(|i| m.movedir[i].abs() * size[i]).sum::<f32>() - lip(4.0);
            m.start_origin = origin;
            m.end_origin = origin + m.movedir * m.distance;
            if health > 0 {
                m.health = health;
                m.max_health = health;
            } else if source.get("targetname").is_none() {
                m.touchable = true;
            }
        }
        MoverKind::Rotating => {
            m.angles = entity_angles(source);
            m.pushes = spawnflags & ROTATING_STOP == 0;
            m.state = State::Stopped;
            m.speed = or_default(key(source, "speed"), 100.0);
            m.movedir = if spawnflags & ROTATING_X_AXIS != 0 {
                Vec3::Z
            } else if spawnflags & ROTATING_Y_AXIS != 0 {
                Vec3::X
            } else {
                Vec3::Y
            };
            if spawnflags & ROTATING_REVERSE != 0 {
                m.movedir = -m.movedir;
            }
            let rate = |name| {
                let value = key(source, name);
                if value < 0.0 { 0.0 } else { value * 0.1 }
            };
            m.accel = rate("accel");
            m.decel = rate("decel");
        }
        MoverKind::Explosive => {
            m.pushes = false;
            if spawnflags & 1 != 0 {
                // `TRIGGER_SPAWN`: hidden and non-solid until triggered.
                m.active = false;
                m.can_use = true;
            } else {
                m.active = true;
                m.can_use = source.get("targetname").is_some();
            }
            if !m.can_use {
                let h = if health > 0 { health } else { 100 };
                m.health = h;
                m.max_health = h;
            }
        }
        MoverKind::Wall => {
            m.pushes = false;
            if spawnflags & 7 == 0 {
                m.active = true;
                m.can_use = false;
            } else {
                let mut flags = spawnflags | 1;
                if flags & 4 != 0 {
                    flags |= 2;
                }
                m.spawnflags = flags;
                m.active = flags & 4 != 0;
                m.can_use = true;
            }
        }
    }
    m.initial_active = m.active;
    m.initial_can_use = m.can_use;
    m.initial_max_health = m.max_health;
    m
}

fn link_teams(movers: &mut [Mover]) {
    let mut linked = vec![false; movers.len()];
    for i in 0..movers.len() {
        movers[i].leader_lump = movers[i].lump;
        if linked[i] || movers[i].team.is_none() {
            continue;
        }
        let mut tail = i;
        for j in i + 1..movers.len() {
            if !linked[j] && movers[j].team == movers[i].team {
                linked[j] = true;
                movers[j].leader_lump = movers[i].lump;
                movers[j].follower = true;
                movers[tail].next_lump = Some(movers[j].lump);
                tail = j;
            }
        }
    }
}

fn spawn_plat_trigger(world: &mut World, lump: usize, spawnflags: i32) {
    let (mins, maxs, lip, travel) = {
        let m = mv(world, lump);
        (
            m.mins,
            m.maxs,
            m.distance,
            (m.start_origin[2] - m.end_origin[2]).max(0.0),
        )
    };
    let mut tmin = Vec3::new(
        mins[0] + PLAT_TRIGGER_MARGIN,
        mins[1] + PLAT_TRIGGER_MARGIN,
        0.0,
    );
    let mut tmax = Vec3::new(
        maxs[0] - PLAT_TRIGGER_MARGIN,
        maxs[1] - PLAT_TRIGGER_MARGIN,
        maxs[2] + 8.0,
    );
    tmin[2] = tmax[2] - (travel + lip);
    if spawnflags & PLAT_LOW_TRIGGER != 0 {
        tmax[2] = tmin[2] + 8.0;
    }
    for axis in 0..2 {
        if tmax[axis] - tmin[axis] <= 0.0 {
            tmin[axis] = (mins[axis] + maxs[axis]) * 0.5;
            tmax[axis] = tmin[axis] + 1.0;
        }
    }
    spawn_trigger(world, lump, lump, tmin, tmax, true);
}
pub(super) fn spawn_trigger(
    world: &mut World,
    lump: usize,
    owner: usize,
    mins: Vec3,
    maxs: Vec3,
    plat: bool,
) {
    world.spawn((
        LumpIndex(lump),
        Volume {
            model: 0,
            origin: Vec3::ZERO,
            mins,
            maxs,
            absmin: mins - Vec3::ONE,
            absmax: maxs + Vec3::ONE,
        },
        Enabled(true),
        TouchKind::MoverTrigger { owner, plat },
    ));
}

// ------------------------------------------------------------------- moves
