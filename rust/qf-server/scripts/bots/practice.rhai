fn vadd(a, b) {
    [a[0] + b[0], a[1] + b[1], a[2] + b[2]]
}

fn vsub(a, b) {
    [a[0] - b[0], a[1] - b[1], a[2] - b[2]]
}

fn vscale(v, s) {
    [v[0] * s, v[1] * s, v[2] * s]
}

fn distance2(a, b) {
    let dx = b[0] - a[0];
    let dy = b[1] - a[1];
    sqrt(dx * dx + dy * dy)
}

fn nearest_visible_enemy(b, enemies) {
    let origin = b.origin();
    let best = ();
    let best_distance = 1000000000.0;

    for enemy in enemies {
        if enemy.alive {
            let distance = distance2(origin, enemy.origin);
            if distance < best_distance {
                best_distance = distance;
                best = enemy;
            }
        }
    }
    best
}

fn nearest_objective(b, objectives) {
    let origin = b.origin();
    let best = ();
    let best_distance = 1000000000.0;

    for objective in objectives {
        if objective.origin != () {
            let distance = distance2(origin, objective.origin);
            if distance < best_distance {
                best_distance = distance;
                best = objective;
            }
        }
    }
    best
}

fn init_bot(b) {
    this.target_origin = ();
    this.target_index = 0;
    this.strafe = 1.0;

    b.select_weapon("rl");
    b.set_move(0.0, 0.0, 0.0, false, false);
    b.set_fire(false);
}

fn tick_bot(b) {
    b.set_fire(false);

    if b.team() == 2 {
        b.command("join", "any");
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    if b.can_ready() && !b.is_ready() {
        b.command("ready", "");
    }

    if !b.alive() {
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    let enemy = nearest_visible_enemy(b, b.visible_enemies());
    if enemy != () {
        let origin = b.origin();
        let dx = enemy.origin[0] - origin[0];
        let dy = enemy.origin[1] - origin[1];
        let dz = enemy.origin[2] - origin[2];
        let horizontal = sqrt(dx * dx + dy * dy);
        let yaw = (dx == 0.0 && dy == 0.0) ? 0.0 : atan2(dy, dx) * 57.29577951308232;
        let pitch = (dz == 0.0 && horizontal == 0.0) ? 0.0 : atan2(dz, horizontal) * 57.29577951308232;

        b.set_angles(pitch, yaw);
        b.set_move(0.25, this.strafe * 0.25, 0.0, false, false);
        if b.can_shoot() {
            b.set_fire(true);
        } else {
            b.set_fire(false);
        }
        return;
    }

    let objectives = b.objectives();
    if objectives.len() == 0 {
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    let origin = b.origin();
    if this.target_origin == () {
        let target = nearest_objective(b, objectives);
        if target != () {
            this.target_origin = target.origin;
        }
    }

    if this.target_origin == () {
        this.target_index = (this.target_index + 1) % objectives.len();
        this.target_origin = objectives[this.target_index].origin;
    }

    if distance2(origin, this.target_origin) < 96.0 {
        this.target_index = (this.target_index + 1) % objectives.len();
        this.target_origin = objectives[this.target_index].origin;
    }

    let dx = this.target_origin[0] - origin[0];
    let dy = this.target_origin[1] - origin[1];
    let horizontal = sqrt(dx * dx + dy * dy);
    if horizontal < 0.001 {
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    let nx = dx / horizontal;
    let ny = dy / horizontal;
    let forward_end = [origin[0] + nx * 160.0, origin[1] + ny * 160.0, origin[2]];
    let mins = [-16.0, -16.0, -24.0];
    let maxs = [16.0, 16.0, 40.0];
    let forward_trace = b.trace(origin, forward_end, mins, maxs);

    let forward = 1.0;
    let right = 0.0;
    if forward_trace.fraction < 0.72 {
        forward = 0.35;

        let yaw = atan2(ny, nx);
        let left_yaw = yaw + 1.5707963267948966;
        let right_yaw = yaw - 1.5707963267948966;
        let left_end = [origin[0] + cos(left_yaw) * 110.0,
                        origin[1] + sin(left_yaw) * 110.0,
                        origin[2]];
        let right_end = [origin[0] + cos(right_yaw) * 110.0,
                         origin[1] + sin(right_yaw) * 110.0,
                         origin[2]];
        let left_trace = b.trace(origin, left_end, mins, maxs);
        let right_trace = b.trace(origin, right_end, mins, maxs);

        if left_trace.fraction >= right_trace.fraction {
            right = 1.0;
        } else {
            right = -1.0;
        }
        this.strafe = right;
    }

    b.set_move(forward, right, 0.0, false, false);
    b.set_fire(false);
}

