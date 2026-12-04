fn angle_from_xy(y, x) {
    let angle = 0.0;
    if x > 0.0 {
        angle = atan(y / x);
    } else if x < 0.0 {
        angle = atan(y / x);
        if y >= 0.0 {
            angle += 3.141592653589793;
        } else {
            angle -= 3.141592653589793;
        }
    } else if y > 0.0 {
        angle = 1.5707963267948966;
    } else if y < 0.0 {
        angle = -1.5707963267948966;
    }
    angle
}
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

fn nearest_objective(origin, objectives, kind) {
    let best = ();
    let best_distance = 1000000000.0;

    for objective in objectives {
        if objective.kind == kind && objective.origin != () {
            let distance = distance2(origin, objective.origin);
            if distance < best_distance {
                best_distance = distance;
                best = objective;
            }
        }
    }
    best
}

fn objective_count(objectives, kind) {
    let count = 0;
    for objective in objectives {
        if objective.kind == kind {
            count += 1;
        }
    }
    count
}

fn objective_at(objectives, kind, target_index) {
    let index = 0;
    for objective in objectives {
        if objective.kind == kind {
            if index == target_index {
                return objective;
            }
            index += 1;
        }
    }
    ()
}

fn move_toward(b, origin, target, stop_distance) {
    let dx = target[0] - origin[0];
    let dy = target[1] - origin[1];
    let horizontal = sqrt(dx * dx + dy * dy);
    if horizontal <= stop_distance || horizontal < 0.001 {
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return 0.0;
    }

    let target_yaw = angle_from_xy(dy, dx) * 57.29577951308232;
    b.set_angles(0.0, target_yaw);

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

        let yaw = angle_from_xy(ny, nx);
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

        if left_trace.fraction > right_trace.fraction {
            right = -1.0;
        } else if right_trace.fraction > left_trace.fraction {
            right = 1.0;
        }
    }

    b.set_move(forward, right, 0.0, false, false);
    b.set_fire(false);
    right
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

    if b.can_ready() {
        if !b.is_ready() {
            b.command("ready", "");
        }
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }
    if !b.alive() {
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    let origin = b.origin();
    let hud = b.hud();
    let bomb_phase = hud.bomb;
    if hud.carrying && hud.plant_site != "" {
        this.target_origin = ();
        b.set_move(0.0, 0.0, 0.0, false, false);
        b.set_fire(false);
        return;
    }

    let enemy = nearest_visible_enemy(b, b.visible_enemies());
    if enemy != () {
        let dx = enemy.origin[0] - origin[0];
        let dy = enemy.origin[1] - origin[1];
        let dz = enemy.origin[2] - origin[2];
        let horizontal = sqrt(dx * dx + dy * dy);
        let yaw = 0.0;
        if dx != 0.0 || dy != 0.0 {
            yaw = angle_from_xy(dy, dx) * 57.29577951308232;
        }
        let pitch = 0.0;
        if dz != 0.0 || horizontal != 0.0 {
            pitch = angle_from_xy(dz, horizontal) * 57.29577951308232;
        }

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

    let target = ();
    let stop_distance = 0.0;
    if hud.attacker && (bomb_phase == "dropping" || bomb_phase == "dropped" || bomb_phase == "planting" || bomb_phase == "planted") {
        target = nearest_objective(origin, objectives, "bomb");
        if bomb_phase == "dropping" || bomb_phase == "dropped" {
            stop_distance = 20.0;
        } else {
            stop_distance = 60.0;
        }
    } else if !hud.attacker && bomb_phase == "armed" {
        target = nearest_objective(origin, objectives, "bomb");
        stop_distance = 60.0;
    } else if hud.carrying {
        target = nearest_objective(origin, objectives, "site");
    } else {
        let sites = objective_count(objectives, "site");
        if sites > 0 {
            if this.target_origin == () {
                let site = objective_at(objectives, "site", this.target_index % sites);
                if site != () {
                    this.target_origin = site.origin;
                }
            }
            if this.target_origin != () && distance2(origin, this.target_origin) < 96.0 {
                this.target_index = (this.target_index + 1) % sites;
                let site = objective_at(objectives, "site", this.target_index);
                if site != () {
                    this.target_origin = site.origin;
                }
            }
            if this.target_origin != () {
                target = #{ origin: this.target_origin };
            }
        }
    }

    if target != () {
        this.target_origin = target.origin;
        this.strafe = move_toward(b, origin, target.origin, stop_distance);
        return;
    }

    this.target_origin = ();
    b.set_move(0.0, 0.0, 0.0, false, false);
    b.set_fire(false);
}
