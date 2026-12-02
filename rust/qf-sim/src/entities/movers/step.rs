use super::push::physics_pusher;
use super::spawn::spawn_trigger;
use super::*;

// ------------------------------------------------------------------- moves

fn move_calc(world: &mut World, i: usize, dest: Vec3, end: EndFunc) {
    let time = now(world);
    let current = world.resource::<MoverIndex>().current_captain;
    let m = mv(world, i);
    m.velocity = Vec3::ZERO;
    m.dest = dest;
    m.end_func = Some(end);
    m.linear = None;
    let captain = if m.follower { m.leader_lump } else { i };
    if current == Some(captain) {
        move_begin(world, i);
    } else {
        mv(world, i).think = Some((time + 1, MoverThink::MoveBegin));
    }
}

fn move_begin(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    let (dir, dist) = (m.dest - m.origin).normalize_with_len();
    m.velocity = dir * m.speed;
    let duration = if m.speed > 0.0 {
        ((dist * 1000.0 / m.speed) as i64).max(1)
    } else {
        1
    };
    m.linear = Some(Linear {
        begin: m.origin,
        end: m.dest,
        timestamp: time - FRAME_MS,
        duration,
    });
    m.think = Some((time + 1, MoverThink::MoveWatch));
}

fn move_watch(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    let done = m.linear.is_none_or(|l| time - l.timestamp >= l.duration);
    m.think = Some((
        time + 1,
        if done {
            MoverThink::MoveDone
        } else {
            MoverThink::MoveWatch
        },
    ));
}

fn move_done(world: &mut World, i: usize) {
    let m = mv(world, i);
    m.velocity = Vec3::ZERO;
    if let Some(end) = m.end_func.take() {
        end_func(world, i, end);
    }
}

pub(super) fn linear_position(linear: &Linear, time: i64) -> Vec3 {
    let move_time = (time - linear.timestamp).max(0).min(linear.duration);
    if move_time >= linear.duration {
        return linear.end;
    }
    let fraction = move_time as f32 / linear.duration as f32;
    linear.begin + (linear.end - linear.begin) * fraction
}

fn angle_calc(world: &mut World, i: usize, dest: Vec3, end: EndFunc) {
    let time = now(world);
    let current = world.resource::<MoverIndex>().current_captain;
    let m = mv(world, i);
    m.avelocity = Vec3::ZERO;
    m.dest_angles = dest;
    m.end_func = Some(end);
    let captain = if m.follower { m.leader_lump } else { i };
    if current == Some(captain) {
        angle_begin(world, i);
    } else {
        mv(world, i).think = Some((time + 1, MoverThink::AngleBegin));
    }
}

/// `AngleMove_AdjustFinalStep`. The final step covers exactly the remaining
/// angle (the legacy step is a unit vector, which overshoots).
fn angle_final_step(m: &mut Mover) -> bool {
    let delta = m.dest_angles - m.angles;
    let remaining = delta.length();
    if remaining <= m.speed * FRAME_S {
        m.avelocity = delta * (1.0 / FRAME_S);
        return true;
    }
    false
}

fn angle_begin(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    if angle_final_step(m) {
        m.think = Some((time + 1, MoverThink::AngleDone));
        return;
    }
    let (dir, _) = (m.dest_angles - m.angles).normalize_with_len();
    m.avelocity = dir * m.speed;
    m.think = Some((time + 1, MoverThink::AngleWatch));
}

fn angle_watch(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    let (dir, _) = (m.dest_angles - m.angles).normalize_with_len();
    if dir.is_zero() {
        return angle_done(world, i);
    }
    if angle_final_step(m) {
        m.think = Some((time + 1, MoverThink::AngleDone));
        return;
    }
    m.avelocity = dir * m.speed;
    m.think = Some((time + 1, MoverThink::AngleWatch));
}

fn angle_done(world: &mut World, i: usize) {
    let m = mv(world, i);
    m.avelocity = Vec3::ZERO;
    m.angles = m.dest_angles;
    if let Some(end) = m.end_func.take() {
        end_func(world, i, end);
    }
}

fn end_func(world: &mut World, i: usize, end: EndFunc) {
    let time = now(world);
    let m = mv(world, i);
    match end {
        EndFunc::DoorHitTop => {
            m.state = State::Top;
            if m.spawnflags & DOOR_TOGGLE != 0 {
                return;
            }
            if m.wait_s >= 0.0 {
                m.think = Some((time + seconds_to_ms(m.wait_s), MoverThink::DoorGoDown));
            }
        }
        EndFunc::DoorHitBottom | EndFunc::PlatHitBottom | EndFunc::ButtonDone => {
            m.state = State::Bottom;
        }
        EndFunc::PlatHitTop => {
            m.state = State::Top;
            m.think = Some((time + PLAT_WAIT_MS, MoverThink::PlatGoDown));
        }
        EndFunc::ButtonWait => {
            m.state = State::Top;
            let (entity, wait_s) = (m.entity, m.wait_s);
            logic::use_targets(world, entity);
            if wait_s >= 0.0 {
                mv(world, i).think = Some((time + seconds_to_ms(wait_s), MoverThink::ButtonReturn));
            }
        }
    }
}

// ------------------------------------------------------------------- thinks

fn run_think(world: &mut World, i: usize) {
    let time = now(world);
    let Some((due, kind)) = world
        .get::<Mover>(mover_entity(world, i))
        .and_then(|mover| mover.think)
    else {
        return;
    };
    if due > time {
        return;
    }
    mv(world, i).think = None;
    match kind {
        MoverThink::MoveBegin => move_begin(world, i),
        MoverThink::MoveWatch => move_watch(world, i),
        MoverThink::MoveDone => move_done(world, i),
        MoverThink::AngleBegin => angle_begin(world, i),
        MoverThink::AngleWatch => angle_watch(world, i),
        MoverThink::AngleDone => angle_done(world, i),
        MoverThink::DoorGoDown => door_go_down(world, i),
        MoverThink::PlatGoDown => plat_go_down(world, i),
        MoverThink::ButtonReturn => {
            mv(world, i).state = State::Down;
            let dest = mv(world, i).start_origin;
            move_calc(world, i, dest, EndFunc::ButtonDone);
        }
        MoverThink::RotateAccel => rotate_think(world, i, true),
        MoverThink::RotateDecel => rotate_think(world, i, false),
        MoverThink::SpawnDoorTrigger => spawn_door_trigger(world, i),
        MoverThink::CalcMoveSpeed => calc_move_speed(world, i),
        MoverThink::Explode => explode_mover(world, i),
    }
}

/// `Think_CalcMoveSpeed`: all doors of a team arrive together.
fn calc_move_speed(world: &mut World, i: usize) {
    if mv(world, i).follower {
        return;
    }
    let team = team_of(world, i);
    let shortest = team
        .iter()
        .map(|&part| mv(world, part).distance.abs())
        .fold(f32::INFINITY, f32::min);
    for part in team {
        let m = mv(world, part);
        let time = shortest / m.speed;
        if time > 0.0 {
            m.speed = m.distance.abs() / time;
        }
    }
}

/// `Think_SpawnDoorTrigger`.
fn spawn_door_trigger(world: &mut World, i: usize) {
    if mv(world, i).follower {
        return;
    }
    let team = team_of(world, i);
    let mut bounds = Bounds::EMPTY;
    for &part in &team {
        let m = mv(world, part);
        bounds.encapsulate_bounds(abs_bounds(m.origin, m.angles, m.mins, m.maxs));
    }
    let mut mins = bounds.mins;
    let mut maxs = bounds.maxs;
    for axis in 0..2 {
        mins[axis] -= DOOR_TRIGGER_MARGIN;
        maxs[axis] += DOOR_TRIGGER_MARGIN;
    }
    let lump = mv(world, i).lump;
    spawn_trigger(world, lump, i, mins, maxs, false);
    calc_move_speed(world, i);
}

// ---------------------------------------------------------------- behaviour

/// `ent->use` of every mover.
pub(in crate::entities) fn use_mover(world: &mut World, i: usize) {
    match mv(world, i).kind {
        MoverKind::Door | MoverKind::DoorRotating => door_use(world, i),
        MoverKind::Plat => {
            if mv(world, i).think.is_none() {
                plat_go_down(world, i);
            }
        }
        MoverKind::Button => button_fire(world, i),
        MoverKind::Rotating => rotating_use(world, i),
        MoverKind::Explosive => explosive_use(world, i),
        MoverKind::Wall => wall_use(world, i),
    }
    refresh_mover_poses(world);
}

fn explosive_use(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    if !m.can_use {
        return;
    }
    if m.spawnflags & 1 != 0 {
        // `func_explosive_spawn`
        m.active = true;
        m.can_use = false;
        let entity = m.entity;
        world.entity_mut(entity).remove::<UseKind>();
        return;
    }
    if !m.active {
        return;
    }
    if m.delay_s > 0.0 {
        m.think = Some((time + seconds_to_ms(m.delay_s), MoverThink::Explode));
        return;
    }
    explode_mover(world, i);
}

fn explode_mover(world: &mut World, i: usize) {
    let m = mv(world, i);
    if !m.active {
        return;
    }
    let (entity, reusable, max_health) = (m.entity, m.can_use, m.max_health);
    logic::use_targets(world, entity);
    let m = mv(world, i);
    m.active = false;
    m.think = None;
    if reusable {
        m.health = max_health;
    } else {
        m.health = 0;
        m.max_health = 0;
    }
}

fn wall_use(world: &mut World, i: usize) {
    let m = mv(world, i);
    if !m.can_use {
        return;
    }
    m.active = !m.active;
    if m.spawnflags & 2 == 0 {
        m.can_use = false;
        let entity = m.entity;
        world.entity_mut(entity).remove::<UseKind>();
    }
}

/// Immediately destroys/hides the `func_explosive` at lump index `lump` (when a scripted
/// gametype handles its own blast delay).
pub(in crate::entities) fn destroy_explosive(world: &mut World, lump: usize) -> bool {
    let Some(entity) = world
        .resource::<Registry>()
        .by_lump
        .get(lump)
        .copied()
        .flatten()
    else {
        return false;
    };
    if !world
        .get::<Mover>(entity)
        .is_some_and(|mover| mover.kind == MoverKind::Explosive)
    {
        return false;
    }
    explode_mover(world, lump);
    refresh_mover_poses(world);
    true
}

/// Restores `func_explosive` entities to their spawn state at the start of a round.
pub(in crate::entities) fn reset_explosives(world: &mut World) {
    let movers = world.resource::<MoverIndex>().mover_lumps.clone();
    for lump in movers {
        let (entity, can_use) = {
            let m = mv(world, lump);
            if m.kind != MoverKind::Explosive {
                continue;
            }
            m.active = m.initial_active;
            m.can_use = m.initial_can_use;
            m.max_health = m.initial_max_health;
            m.health = m.initial_max_health;
            m.think = None;
            (m.entity, m.can_use)
        };
        if can_use {
            world.entity_mut(entity).insert(UseKind::Mover(lump));
        } else {
            world.entity_mut(entity).remove::<UseKind>();
        }
    }
    refresh_mover_poses(world);
}

fn door_use(world: &mut World, i: usize) {
    let m = mv(world, i);
    if m.follower {
        return;
    }
    let down = m.spawnflags & DOOR_TOGGLE != 0 && matches!(m.state, State::Up | State::Top);
    for part in team_of(world, i) {
        if down {
            door_go_down(world, part);
        } else {
            door_go_up(world, part);
        }
    }
}

pub(super) fn door_go_up(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    match m.state {
        State::Up => return,
        State::Top => {
            if m.wait_s >= 0.0 {
                m.think = Some((time + seconds_to_ms(m.wait_s), MoverThink::DoorGoDown));
            }
            return;
        }
        _ => {}
    }
    m.state = State::Up;
    let (rotating, entity, end_origin, end_angles) = (
        m.kind == MoverKind::DoorRotating,
        m.entity,
        m.end_origin,
        m.end_angles,
    );
    if rotating {
        angle_calc(world, i, end_angles, EndFunc::DoorHitTop);
    } else {
        move_calc(world, i, end_origin, EndFunc::DoorHitTop);
    }
    logic::use_targets(world, entity);
}

pub(super) fn door_go_down(world: &mut World, i: usize) {
    let m = mv(world, i);
    if m.max_health != 0 {
        m.health = m.max_health;
    }
    m.state = State::Down;
    let (rotating, start_origin, start_angles) = (
        m.kind == MoverKind::DoorRotating,
        m.start_origin,
        m.start_angles,
    );
    if rotating {
        angle_calc(world, i, start_angles, EndFunc::DoorHitBottom);
    } else {
        move_calc(world, i, start_origin, EndFunc::DoorHitBottom);
    }
}

pub(super) fn plat_go_down(world: &mut World, i: usize) {
    let m = mv(world, i);
    m.state = State::Down;
    let dest = m.end_origin;
    move_calc(world, i, dest, EndFunc::PlatHitBottom);
}

pub(super) fn plat_go_up(world: &mut World, i: usize) {
    let m = mv(world, i);
    m.state = State::Up;
    let dest = m.start_origin;
    move_calc(world, i, dest, EndFunc::PlatHitTop);
}

fn button_fire(world: &mut World, i: usize) {
    let m = mv(world, i);
    if matches!(m.state, State::Up | State::Top) {
        return;
    }
    m.state = State::Up;
    let dest = m.end_origin;
    move_calc(world, i, dest, EndFunc::ButtonWait);
}

fn rotating_use(world: &mut World, i: usize) {
    let time = now(world);
    let m = mv(world, i);
    match m.state {
        State::Accel | State::FullSpeed => {
            if m.decel == 0.0 {
                m.avelocity = Vec3::ZERO;
                m.current_speed = 0.0;
                m.state = State::Stopped;
                m.think = None;
            } else {
                m.state = State::Decel;
                m.think = Some((time + 1, MoverThink::RotateDecel));
            }
        }
        _ => {
            if m.accel == 0.0 {
                m.avelocity = m.movedir * m.speed;
                m.state = State::FullSpeed;
            } else {
                m.state = State::Accel;
                m.think = Some((time + 1, MoverThink::RotateAccel));
            }
        }
    }
}

fn rotate_think(world: &mut World, i: usize, accelerating: bool) {
    let time = now(world);
    let m = mv(world, i);
    if accelerating {
        if m.current_speed >= m.speed {
            m.current_speed = m.speed;
            m.avelocity = m.movedir * m.speed;
            m.state = State::FullSpeed;
            return;
        }
        m.current_speed += m.accel;
        m.think = Some((time + 1, MoverThink::RotateAccel));
    } else {
        if m.current_speed <= 0.0 {
            m.current_speed = 0.0;
            m.avelocity = Vec3::ZERO;
            m.state = State::Stopped;
            return;
        }
        m.current_speed -= m.decel;
        m.think = Some((time + 1, MoverThink::RotateDecel));
    }
    m.avelocity = m.movedir * m.current_speed;
}

/// A touch of a door or plat trigger volume by the living player.
pub(in crate::entities) fn trigger_touched(world: &mut World, owner: usize, plat: bool) {
    let time = now(world);
    if plat {
        match mv(world, owner).state {
            State::Bottom => plat_go_up(world, owner),
            State::Top => mv(world, owner).think = Some((time + 1000, MoverThink::PlatGoDown)),
            _ => {}
        }
        return;
    }
    let m = mv(world, owner);
    if time < m.trigger_stamp + DOOR_TRIGGER_RETRIGGER_MS {
        return;
    }
    m.trigger_stamp = time;
    door_use(world, owner);
}

/// `button_touch`: the player walked into a solid button.
pub(in crate::entities) fn touched_by_player(world: &mut World, lump: usize, time_ms: i64) {
    let Some(entity) = world
        .resource::<Registry>()
        .by_lump
        .get(lump)
        .copied()
        .flatten()
    else {
        return;
    };
    if world
        .get::<Mover>(entity)
        .is_some_and(|mover| mover.touchable)
    {
        world.resource_mut::<Level>().set_time(time_ms);
        super::super::replication::latch_epoch(world);
        button_fire(world, lump);
        refresh_mover_poses(world);
    }
}

/// `door_killed` / `button_killed`: damage dealt to a shootable mover.
pub(in crate::entities) fn shoot(
    world: &mut World,
    lump: usize,
    damage: i32,
    time_ms: i64,
) -> bool {
    let Some(entity) = world
        .resource::<Registry>()
        .by_lump
        .get(lump)
        .copied()
        .flatten()
    else {
        return false;
    };
    if world.get::<Mover>(entity).is_none() {
        return false;
    }
    let m = mv(world, lump);
    if m.max_health == 0 {
        return false;
    }
    m.health -= damage;
    if m.health > 0 {
        return true;
    }
    let is_explosive = m.kind == MoverKind::Explosive;
    m.health = m.max_health;
    world.resource_mut::<Level>().set_time(time_ms);
    super::super::replication::latch_epoch(world);
    if is_explosive {
        explode_mover(world, lump);
    } else {
        use_mover(world, lump);
    }
    refresh_mover_poses(world);
    true
}

// ------------------------------------------------------------------ physics

/// Runs the movers for one tick: thinks, then the pusher of each team.
pub(in crate::entities) fn step(
    world: &mut World,
    models: &dyn BrushModels,
    static_world: &dyn PmoveWorld,
    time_ms: i64,
    players: &mut [Option<PushedPlayer<'_>>],
) {
    world.resource_mut::<Level>().set_time(time_ms);
    super::super::replication::latch_epoch(world);
    let mut ctx = Ctx {
        models,
        world: static_world,
        players,
    };
    let captains: Vec<usize> = world
        .resource::<MoverIndex>()
        .mover_lumps
        .iter()
        .copied()
        .filter(|&lump| {
            !world
                .get::<Mover>(mover_entity(world, lump))
                .expect("mover component")
                .follower
        })
        .collect();
    for captain in captains {
        world.resource_mut::<MoverIndex>().current_captain = Some(captain);
        let team = team_of(world, captain);
        for &part in &team {
            run_think(world, part);
        }
        physics_pusher(world, &mut ctx, &team, time_ms);
        world.resource_mut::<MoverIndex>().current_captain = None;
    }
}
