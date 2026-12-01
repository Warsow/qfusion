// Bomb and Defuse gametype (port of source/server/game/progs/gametypes/bomb).
//
// This script owns the rules: match and round lifecycle, roles, bomb carrier, planting,
// arming, defusing, explosions, scoring and the HUD data. It is not tied to a map: it
// finds spawns and bomb sites by entity classname through the generic host API
// (`g.entities_by_classname(...)`, `g.trace()`, `g.los()`, `g.spawn()`, ...). Teams are 0 (alpha) and
// 1 (beta). Times are milliseconds unless a config value says seconds.

// Legacy cvar defaults: g_bomb_roundtime, g_bomb_bombtimer, g_bomb_armtime,
// g_bomb_defusetime, g_bomb_carriers, g_bomb_spawnprotection, g_scorelimit,
// g_countdown_time, g_timelimit.
fn config() {
    #{
        round_time: 60,
        bomb_timer: 30,
        arm_time: 4,
        defuse_time: 7,
        carriers: true,
        spawn_protection: 3,
        score_limit: 16,
        countdown_time: 5,
        time_limit_minutes: 0,
    }
}

fn ms(seconds) {
    (seconds * 1000.0).round().to_int()
}

// True when attackers and defenders trade places before the round about to start.
// `round_count` is the number of rounds already started. Mirrors round.as
// roundNewState(ROUNDSTATE_PRE), including its quirk of swapping every round once
// round_count >= 2 * (score_limit - 1).
fn swap_roles(round_count, score_limit) {
    if score_limit == 0 {
        return true;
    }
    let limit = score_limit - 1;
    round_count == limit || round_count >= limit * 2
}

fn overlaps(a_mins, a_maxs, b_mins, b_maxs) {
    for axis in 0..3 {
        if a_mins[axis] > b_maxs[axis] || a_maxs[axis] < b_mins[axis] {
            return false;
        }
    }
    true
}

fn player_bounds(origin) {
    #{ mins: vadd(origin, [-16.0, -16.0, -24.0]), maxs: vadd(origin, [16.0, 16.0, 40.0]) }
}

fn bomb_bounds(origin) {
    #{ mins: vadd(origin, [-16.0, -16.0, -8.0]), maxs: vadd(origin, [16.0, 16.0, 48.0]) }
}

fn spawn_point(e) {
    let yaw = 0.0;
    if e.angles != () {
        yaw = e.angles[1];
    } else if e.angle != () {
        yaw = to_num(e.angle, 0.0);
    }
    #{ origin: e.origin, yaw: yaw }
}

fn ammo_for(weapon) {
    if weapon == "rl" || weapon == "eb" || weapon == "rg" { 15 }
    else if weapon == "lg" { 180 }
    else if weapon == "pg" { 140 }
    else if weapon == "mg" { 150 }
    else if weapon == "gl" { 10 }
    else if weapon == "gb" { 1 }
    else { 0 }
}

// ---------------------------------------------------------------- setup

fn init(g) {
    let cfg = config();
    this.cfg = #{
        round: ms(cfg.round_time),
        bomb: ms(cfg.bomb_timer),
        arm: ms(cfg.arm_time),
        defuse: ms(cfg.defuse_time),
        carriers: cfg.carriers,
        protect: cfg.spawn_protection,
        score_limit: cfg.score_limit,
        countdown: ms(cfg.countdown_time),
        time_limit: ms(cfg.time_limit_minutes * 60),
    };
    this.started = false;
    this.match_state = "warmup";
    this.ready = #{};
    g.set_movement_locked(false);
    this.state_since = 0;
    this.match_started = 0;
    this.round_state = "pre";
    this.round_started = 0;
    this.round_count = 0;
    this.attacker = 0;
    this.scores = [0, 0];
    this.team_at_start = [0, 0];
    g.reset_bomb();
    g.clear_timers();
    this.winner = -1;
    this.loads = #{};
    this.atk_spawns = [];
    this.def_spawns = [];
    g.clear_bomb_sites();
    this.scan_map(g);
    if this.atk_spawns.len() == 0 || this.def_spawns.len() == 0 || g.bomb_site_count() == 0 {
        throw "map needs team_CTF_alphaspawn, team_CTF_betaspawn and misc_capture_area_indicator";
    }
}

// Legacy roles pick spawns by role, not team colour: attackers use the beta spawns.
fn scan_map(g) {
    let letters = ["A", "B"];
    for e in g.entities_by_classname("team_ctf_betaspawn") {
        this.atk_spawns.push(spawn_point(e));
    }
    for e in g.entities_by_classname("team_ctf_alphaspawn") {
        this.def_spawns.push(spawn_point(e));
    }
    for e in g.entities_by_classname("misc_capture_area_indicator") {
        if e.origin == () {
            continue;
        }
        if g.bomb_site_count() >= 2 {
            break;
        }
        let origin = e.origin;
        let flags = 0;
        if e.spawnflags != () {
            flags = to_num(e.spawnflags, 0.0).to_int();
        }
        // Spawnflag 1 keeps the indicator where the mapper put it.
        if (flags & 1) == 0 {
            let t = g.trace(vadd(origin, [0.0, 0.0, 16.0]), vadd(origin, [0.0, 0.0, -512.0]), [-16.0, -16.0, -24.0], [16.0, 16.0, 32.0]);
            if t.start_solid {
                continue;
            }
            origin = t.end;
        }
        let triggers = [];
        if e.targetname != () {
            for o in g.entities_by_classname("trigger_capture_area") {
                if o.target == e.targetname && o.bounds != () {
                    triggers.push(o.bounds);
                }
            }
        }
        let explosions = [];
        if e.target != () {
            explosions = g.explosives(e.target);
        }
        g.add_bomb_site(letters[g.bomb_site_count()], origin, triggers, explosions);
    }
}

fn start_match(g) {
    this.started = true;
    this.match_state = "countdown";
    this.state_since = g.now();
    this.match_started = g.now();
    this.ready = #{};
    g.set_movement_locked(true);
    g.emit("countdown", #{});
    for p in g.players() {
        let id = p.id;
        if !g.is_spectator(id) {
            this.spawn_player(g, id);
        }
    }
}

fn on_player_joined(g, id) {
    this.ready[id.to_string()] = false;
    if g.is_spectator(id) {
        return;
    }
    if this.match_state == "warmup" {
        this.spawn_player(g, id);
    } else if this.started && this.match_state == "countdown" {
        this.spawn_player(g, id);
    }
}

// ---------------------------------------------------------------- players

fn ensure_loadout(id) {
    let key = id.to_string();
    if !this.loads.contains(key) {
        this.loads[key] = #{ primary: ["rl", "eb"], secondary: "pg" };
    }
    key
}

fn give_inventory(g, id) {
    let load = this.loads[this.ensure_loadout(id)];
    g.clear_weapons(id);
    g.give_weapon(id, "gunblade", 0);
    for weapon in load.primary {
        g.give_weapon(id, weapon, ammo_for(weapon));
    }
    g.give_weapon(id, load.secondary, ammo_for(load.secondary));
}

fn spawn_player(g, id) {
    let spawns = this.def_spawns;
    if g.team(id) == this.attacker {
        spawns = this.atk_spawns;
    }
    let free = [];
    for s in spawns {
        let taken = false;
        for p in g.players() {
            if g.alive(p) && g.origin(p) == s.origin {
                taken = true;
                break;
            }
        }
        if !taken {
            free.push(s);
        }
    }
    let pool = spawns;
    if free.len() > 0 {
        pool = free;
    }
    let s = pool[g.rand(pool.len())];
    g.spawn_at(id, s.origin, s.yaw);
    this.give_inventory(g, id);
}

fn team_alive(g, team) {
    let n = 0;
    for p in g.players() {
        let id = p.id;
        if g.alive(id) && g.team(id) == team {
            n += 1;
        }
    }
    n
}

fn team_size(g, team) {
    let n = 0;
    for p in g.players() {
        let id = p.id;
        if g.team(id) == team {
            n += 1;
        }
    }
    n
}

fn on_command(g, id, name, args) {
    if name == "drop" {
        if g.bomb_carrier() == id && this.round_state == "round" {
            this.release_bomb(g, id, true);
        }
        return true;
    }
    if name == "ready" {
        if g.is_spectator(id) || this.match_state != "warmup" {
            return false;
        }
        this.ready[id.to_string()] = true;
        g.emit("player_ready", #{ player: id, ready: true });
        this.check_all_ready(g);
        return true;
    }
    if name == "notready" {
        if g.is_spectator(id) || (this.match_state != "warmup" && this.match_state != "countdown") {
            return false;
        }
        this.ready[id.to_string()] = false;
        g.emit("player_ready", #{ player: id, ready: false });
        if this.match_state == "countdown" {
            this.match_state = "warmup";
            this.started = false;
            g.set_movement_locked(false);
            g.emit("warmup", #{});
        }
        return true;
    }
    if name == "toggleready" {
        if g.is_spectator(id) || (this.match_state != "warmup" && this.match_state != "countdown") {
            return false;
        }
        let key = id.to_string();
        let is_ready = this.ready.contains(key) && this.ready[key];
        if is_ready {
            this.ready[key] = false;
            g.emit("player_ready", #{ player: id, ready: false });
            if this.match_state == "countdown" {
                this.match_state = "warmup";
                this.started = false;
                g.set_movement_locked(false);
                g.emit("warmup", #{});
            }
        } else {
            this.ready[key] = true;
            g.emit("player_ready", #{ player: id, ready: true });
            if this.match_state == "warmup" {
                this.check_all_ready(g);
            }
        }
        return true;
    }
    if name == "suicide" {
        if g.is_spectator(id) {
            return true;
        }
        if this.match_state == "warmup" {
            if g.alive(id) {
                this.spawn_player(g, id);
            }
        } else if this.match_state == "playing" {
            this.on_damage(g, id, -1, g.health(id) + g.armor(id) + 1.0);
        }
        return true;
    }
    if name == "carrier" {
        if args == "off" || args == "0" {
            g.set_stat(id, "no_carrier", 1);
        } else if args == "on" || args == "1" {
            g.set_stat(id, "no_carrier", 0);
        } else if args == "" {
            g.set_stat(id, "no_carrier", if g.stat(id, "no_carrier") == 0 { 1 } else { 0 });
        }
        return true;
    }
    if name == "primary" {
        let picks = args.split(" ");
        if picks.len() != 2 || picks[0] == picks[1] {
            return false;
        }
        for pick in picks {
            if !["rl", "lg", "eb"].contains(pick) {
                return false;
            }
        }
        this.loads[this.ensure_loadout(id)].primary = picks;
        this.regive(g, id);
        return true;
    }
    if name == "secondary" {
        if !["pg", "rg", "mg", "gl", "gb"].contains(args) {
            return false;
        }
        this.loads[this.ensure_loadout(id)].secondary = args;
        this.regive(g, id);
        return true;
    }
    false
}

fn check_all_ready(g) {
    let active = 0;
    let all_ready = true;
    for p in g.players() {
        let id = p.id;
        if !g.is_spectator(id) {
            active += 1;
            let key = id.to_string();
            if !this.ready.contains(key) || this.ready[key] != true {
                all_ready = false;
            }
        }
    }
    if active > 0 && all_ready {
        this.start_match(g);
    }
}

// Selecting during the pre-round phase re-issues the inventory immediately.
fn regive(g, id) {
    if (this.match_state == "warmup" || (this.match_state == "playing" && this.round_state == "pre")) && g.alive(id) && !g.is_spectator(id) {
        this.give_inventory(g, id);
    }
}

fn on_team_change(g, id, team) {
    if g.team(id) == team {
        return;
    }
    if g.bomb_carrier() == id {
        this.release_bomb(g, id, false);
    }
    g.set_team(id, team);
    this.ready[id.to_string()] = false;

    if team == 2 {
        g.ghost(id);
        g.clear_weapons(id);
        if this.match_state == "playing" && this.round_state == "round" {
            this.team_at_start = [this.team_size(g, 0), this.team_size(g, 1)];
            this.check_elimination(g);
        }
        if this.match_state == "countdown" && this.team_size(g, 0) + this.team_size(g, 1) == 0 {
            this.match_state = "warmup";
            this.started = false;
            g.set_movement_locked(false);
            g.emit("warmup", #{});
        }
        if this.match_state == "warmup" {
            this.check_all_ready(g);
        }
    } else if team == 0 || team == 1 {
        if this.match_state == "warmup" {
            this.spawn_player(g, id);
        } else if this.match_state == "countdown" && this.started {
            this.spawn_player(g, id);
        } else if this.match_state == "playing" {
            g.ghost(id);
            if this.round_state == "round" {
                this.team_at_start = [this.team_size(g, 0), this.team_size(g, 1)];
                this.check_elimination(g);
            }
        }
    }
}

// ---------------------------------------------------------------- damage

fn spawn_protected(g) {
    (g.now() - this.round_started) / 1000 <= this.cfg.protect
}

fn on_damage(g, victim, attacker, amount) {
    if g.is_spectator(victim) || !g.alive(victim) {
        return;
    }
    if this.match_state == "warmup" {
        if g.apply_damage(victim, amount) {
            g.emit("killed", #{ victim: victim, attacker: attacker });
            this.spawn_player(g, victim);
        }
        return;
    }
    if this.match_state != "playing" {
        return;
    }
    if this.round_state != "round" && this.round_state != "finished" {
        return;
    }
    if attacker >= 0 && attacker != victim && g.alive(attacker) && g.team(attacker) == g.team(victim)
        && this.round_state == "round" && this.spawn_protected(g) {
        this.punish(g, attacker, amount);
        return;
    }
    if g.apply_damage(victim, amount) {
        this.after_death(g, victim, attacker);
    }
}

// Teamdamage during spawn protection is reflected: harsher in the first third of the
// window, softer in the last.
fn punish(g, attacker, amount) {
    let protect = this.cfg.protect;
    let third = protect / 3;
    let elapsed = (g.now() - this.round_started) / 1000;
    let dmg = amount;
    if elapsed <= third {
        dmg *= 2.0;
    } else if elapsed >= protect - third {
        dmg *= 0.5;
    }
    g.set_armor(attacker, max(g.armor(attacker) - dmg * 0.5, 0.0));
    g.emit("punished", #{ player: attacker, damage: dmg });
    let health = g.health(attacker) - dmg;
    if health <= 0.0 {
        g.ghost(attacker);
        this.after_death(g, attacker, attacker);
    } else {
        g.set_health(attacker, health);
    }
}

fn after_death(g, victim, attacker) {
    g.set_stat(victim, "deaths", g.stat(victim, "deaths") + 1);
    if attacker >= 0 && attacker != victim {
        g.set_stat(attacker, "kills", g.stat(attacker, "kills") + 1);
    }
    g.emit("killed", #{ victim: victim, attacker: attacker });
    if g.bomb_carrier() == victim {
        this.release_bomb(g, victim, true);
        let velocity = g.bomb_velocity();
        velocity[2] *= 0.5;
        g.set_bomb_velocity(velocity);
    }
    if this.round_state == "round" {
        this.check_elimination(g);
    }
}

// Radius damage to every living player with a clear line from `origin`. The engine picks
// the victims (slot order, deterministic) and the falloff; the rules (`on_damage`) apply.
fn radius_damage(g, origin, radius, damage, falloff) {
    for hit in g.radius_damage(origin, radius, damage, falloff) {
        this.on_damage(g, hit.victim, -1, hit.amount);
    }
}

// ---------------------------------------------------------------- rounds

fn check_elimination(g) {
    let attacker = this.attacker;
    let defender = 1 - attacker;
    let attackers_out = this.team_at_start[attacker] > 0 && this.team_alive(g, attacker) == 0;
    let defenders_out = this.team_at_start[defender] > 0 && this.team_alive(g, defender) == 0;
    if defenders_out {
        this.round_won(g, attacker, "elimination");
    } else if attackers_out && g.bomb_state() != "armed" {
        this.round_won(g, defender, "elimination");
    }
}

fn round_won(g, team, reason) {
    if this.round_state != "round" {
        return;
    }
    this.scores[team] += 1;
    this.round_state = "finished";
    this.state_since = g.now();
    g.emit("round_won", #{ team: team, reason: reason });
}

fn match_over() {
    let limit = this.cfg.score_limit;
    let a = this.scores[0];
    let b = this.scores[1];
    limit > 0 && max(a, b) >= limit && abs(a - b) > 1
}

fn end_match(g) {
    this.winner = -1;
    if this.scores[0] > this.scores[1] {
        this.winner = 0;
    } else if this.scores[1] > this.scores[0] {
        this.winner = 1;
    }
    this.match_state = "postmatch";
    this.state_since = g.now();
    g.set_movement_locked(true);
    g.emit("match_won", #{ team: this.winner });
}

fn begin_pre(g) {
    if swap_roles(this.round_count, this.cfg.score_limit) {
        this.attacker = 1 - this.attacker;
    }
    this.round_count += 1;
    this.match_state = "playing";
    this.round_state = "pre";
    this.state_since = g.now();
    g.clear_timers();
    g.reset_bomb();
    g.reset_explosives();
    for p in g.players() {
        let id = p.id;
        g.ghost(id);
    }
    for p in g.players() {
        let id = p.id;
        if !g.is_spectator(id) {
            this.spawn_player(g, id);
        }
    }
    this.team_at_start = [this.team_size(g, 0), this.team_size(g, 1)];
    g.set_movement_locked(true);
    g.emit("round_starting", #{ round: this.round_count, attacker: this.attacker });
    this.give_bomb(g);
}

fn give_bomb(g) {
    let attackers = [];
    let preferred = [];
    for p in g.players() {
        let id = p.id;
        if g.team(id) == this.attacker && !g.is_spectator(id) {
            attackers.push(id);
            if this.cfg.carriers && g.stat(id, "no_carrier") == 0 {
                preferred.push(id);
            }
        }
    }
    if attackers.len() == 0 {
        return;
    }
    let pool = attackers;
    if preferred.len() > 0 {
        pool = preferred;
    }
    let carrier = pool[g.rand(pool.len())];
    g.set_bomb_state("carried");
    g.set_bomb_carrier(carrier);
    g.emit("bomb_given", #{ player: carrier });
}

fn begin_round(g) {
    this.round_state = "round";
    this.round_started = g.now();
    this.state_since = g.now();
    g.set_movement_locked(false);
    g.emit("round_started", #{});
}

fn tick(g) {
    let now = g.now();
    if this.match_state == "warmup" {
        return;
    }
    if this.match_state == "postmatch" {
        return;
    }
    if this.match_state == "countdown" {
        if this.started && now - this.state_since >= this.cfg.countdown {
            this.begin_pre(g);
        }
        return;
    }
    if this.cfg.time_limit > 0 && now - this.match_started >= this.cfg.time_limit {
        this.end_match(g);
        return;
    }
    this.run_pending(g);
    if this.round_state == "pre" {
        if now - this.state_since >= 5000 {
            this.begin_round(g);
        }
    } else if this.round_state == "round" {
        this.tick_round(g);
    } else if this.round_state == "finished" {
        if now - this.state_since >= 1500 {
            this.round_state = "post";
            this.state_since = now;
        }
    } else if now - this.state_since >= 3000 {
        if this.match_over() {
            this.end_match(g);
        } else {
            this.begin_pre(g);
        }
    }
}

fn tick_round(g) {
    this.tick_bomb(g);
    if this.round_state != "round" {
        return;
    }
    if g.now() - this.round_started >= this.cfg.round && g.bomb_state() != "armed" {
        this.round_won(g, 1 - this.attacker, "timeout");
    }
}

// ---------------------------------------------------------------- bomb

fn tick_bomb(g) {
    let state = g.bomb_state();
    if state == "carried" {
        let carrier = g.bomb_carrier();
        if carrier < 0 {
            return;
        }
        g.set_bomb_origin(g.origin(carrier));
        this.try_plant(g, carrier);
    } else if state == "dropping" {
        this.step_dropping(g);
        this.check_lost(g);
        this.try_pickup(g);
    } else if state == "dropped" {
        this.check_lost(g);
        this.try_pickup(g);
    } else if state == "planting" || state == "planted" {
        if state == "planting" && g.now() - g.bomb_since() >= 300 {
            g.set_bomb_state("planted");
        }
        this.tick_arming(g);
    } else if state == "armed" {
        this.tick_armed(g);
    }
}

fn release_bomb(g, id, toss) {
    let o = g.origin(id);
    let f = g.forward(id);
    g.set_bomb_carrier(-1);
    g.set_bomb_dropper(id);
    g.set_bomb_retake_at(g.now() + 1000);
    g.set_bomb_since(g.now());
    if toss {
        let eye = vadd(o, [0.0, 0.0, 30.0]);
        g.set_bomb_origin(vadd(vadd(eye, vscale(f, 24.0)), [0.0, 0.0, -16.0]));
        let throw_velocity = vadd(g.velocity(id), vscale(f, 200.0));
        throw_velocity[2] = 300.0;
        g.set_bomb_velocity(throw_velocity);
        g.set_bomb_state("dropping");
    } else {
        g.set_bomb_origin(o);
        g.set_bomb_velocity([0.0, 0.0, 0.0]);
        g.set_bomb_state("dropped");
    }
    g.emit("bomb_dropped", #{ origin: g.bomb_origin() });
}

// A bomb that leaves the world is lost, which hands the round to the defenders.
fn check_lost(g) {
    if !g.in_world(g.bomb_origin()) {
        this.round_won(g, 1 - this.attacker, "bomb_lost");
    }
}

fn step_dropping(g) {
    let dt = 0.008;
    let v = g.bomb_velocity();
    v[2] -= 850.0 * dt;
    let end = vadd(g.bomb_origin(), vscale(v, dt));
    let t = g.trace(g.bomb_origin(), end, [-16.0, -16.0, -8.0], [16.0, 16.0, 48.0]);
    g.set_bomb_origin(t.end);
    g.set_bomb_velocity(v);
    let settled = g.now() - g.bomb_since() >= 10000;
    if t.fraction < 1.0 || t.start_solid {
        if t.normal[2] > 0.7 || settled || t.start_solid {
            g.set_bomb_velocity([0.0, 0.0, 0.0]);
            g.set_bomb_state("dropped");
        } else {
            let into = vdot(v, t.normal);
            g.set_bomb_velocity(vscale(vsub(v, vscale(t.normal, into * 1.5)), 0.5));
        }
    } else if settled {
        g.set_bomb_velocity([0.0, 0.0, 0.0]);
        g.set_bomb_state("dropped");
    }
}

fn try_pickup(g) {
    let b = bomb_bounds(g.bomb_origin());
    for p in g.players() {
        let id = p.id;
        if !g.alive(id) || g.team(id) != this.attacker {
            continue;
        }
        if g.bomb_dropper() == id && g.now() < g.bomb_retake_at() {
            continue;
        }
        let p = player_bounds(g.origin(id));
        if overlaps(p.mins, p.maxs, b.mins, b.maxs) {
            g.set_bomb_state("carried");
            g.set_bomb_carrier(id);
            g.emit("bomb_picked_up", #{ player: id });
            return;
        }
    }
}

fn on_ground(g, origin) {
    let t = g.trace(origin, vadd(origin, [0.0, 0.0, -1.0]), [-16.0, -16.0, -24.0], [16.0, 16.0, 40.0]);
    !t.start_solid && t.fraction < 1.0 && t.normal[2] >= 0.90
}

// A site is usable when the carrier touches its capture trigger; sites without a
// trigger fall back to proximity and line of sight to the indicator.
fn plant_site(g, carrier) {
    let origin = g.origin(carrier);
    let body = player_bounds(origin);
    for i in 0..g.bomb_site_count() {
        let site = g.bomb_sites()[i];
        if site.triggers.len() == 0 {
            if vdist(site.indicator, origin) <= 400.0 && g.los(vadd(site.indicator, [0.0, 0.0, 96.0]), origin) {
                return i;
            }
        } else {
            for trigger in site.triggers {
                if overlaps(trigger.mins, trigger.maxs, body.mins, body.maxs) {
                    return i;
                }
            }
        }
    }
    -1
}

fn try_plant(g, carrier) {
    if vlen(g.velocity(carrier)) > 400.0 {
        return;
    }
    let site = this.plant_site(g, carrier);
    if site < 0 {
        return;
    }
    let origin = g.origin(carrier);
    if !on_ground(g, origin) {
        return;
    }
    let t = g.trace(origin, vadd(origin, [0.0, 0.0, -512.0]), [-16.0, -16.0, -8.0], [16.0, 16.0, 48.0]);
    g.set_bomb_origin(t.end);
    g.set_bomb_carrier(-1);
    g.set_bomb_site(site);
    g.set_bomb_state("planting");
    g.set_bomb_since(g.now());
    g.set_bomb_arm(0);
    g.set_bomb_defuse(0);
    g.set_stat(carrier, "plants", g.stat(carrier, "plants") + 1);
    g.emit("bomb_planted", #{ site: site, letter: g.bomb_sites()[site].letter });
}

// Living players of `team` within 100 units of the bomb with a clear line to it.
fn nearby(g, team) {
    let center = vadd(g.bomb_origin(), [0.0, 0.0, 8.0]);
    let found = [];
    for p in g.players() {
        let id = p.id;
        if g.alive(id) && g.team(id) == team && vdist(center, g.origin(id)) <= 100.0 && g.los(center, g.origin(id)) {
            found.push(id);
        }
    }
    found
}

fn tick_arming(g) {
    if this.nearby(g, this.attacker).len() > 0 {
        g.set_bomb_arm(g.bomb_arm() + 8);
    } else {
        g.set_bomb_arm(max(g.bomb_arm() - 8, 0));
    }
    if g.bomb_arm() >= this.cfg.arm {
        g.set_bomb_state("armed");
        g.set_bomb_explode_at(g.now() + this.cfg.bomb);
        g.set_bomb_defuse(0);
        g.emit("bomb_armed", #{ site: g.bomb_site(), letter: g.bomb_sites()[g.bomb_site()].letter });
        this.check_elimination(g);
    }
}

fn tick_armed(g) {
    let site = g.bomb_site();
    let letter = g.bomb_sites()[site].letter;
    let defenders = this.nearby(g, 1 - this.attacker);
    if defenders.len() == 0 {
        g.set_bomb_defuse(max(g.bomb_defuse() - 8, 0));
    } else {
        g.set_bomb_defuse(g.bomb_defuse() + 8);
    }
    // Defusing is checked before exploding so a tie goes to the defenders.
    if g.bomb_defuse() >= this.cfg.defuse {
        for id in defenders {
            g.set_stat(id, "defuses", g.stat(id, "defuses") + 1);
        }
        g.set_bomb_state("defused");
        g.emit("bomb_defused", #{ site: site, letter: letter });
        this.round_won(g, 1 - this.attacker, "bomb_defused");
        return;
    }
    if g.bomb_explode_at() - g.now() <= 12000 && !g.bomb_hurry() {
        g.set_bomb_hurry(true);
        g.emit("hurry_up", #{ team: 1 - this.attacker });
    }
    if g.now() >= g.bomb_explode_at() {
        this.explode(g, site);
    }
}

fn explode(g, site) {
    g.set_bomb_state("exploded");
    g.emit("bomb_exploded", #{ site: site, letter: g.bomb_sites()[site].letter });
    // Score first so the blast's own kills cannot end the round a second time.
    this.round_won(g, this.attacker, "bomb_exploded");
    this.radius_damage(g, vadd(g.bomb_origin(), [0.0, 0.0, 8.0]), 9001.0, 9001.0, false);
    for e in g.bomb_sites()[site].explosions {
        g.schedule_explosion_timer(g.now() + e.delay, e.origin, e.radius, e.damage, e.mover);
    }
}

fn run_pending(g) {
    for e in g.take_due_timers() {
        if e.mover != () {
            g.destroy_explosive(e.mover);
        }
        g.emit("explosion", #{ origin: e.origin, radius: e.radius });
        this.radius_damage(g, e.origin, e.radius, e.damage, true);
    }
}

// ---------------------------------------------------------------- HUD

fn hud(g, id) {
    let b_state = g.bomb_state();
    let b_carrier = g.bomb_carrier();
    let b_origin = g.bomb_origin();
    let now = g.now();
    let clock = 0;
    if this.match_state == "countdown" {
        clock = max(this.state_since + this.cfg.countdown - now, 0);
    } else if this.match_state == "playing" {
        if this.round_state == "pre" {
            clock = max(this.state_since + 5000 - now, 0);
        } else if this.round_state == "round" {
            if b_state == "armed" {
                clock = max(g.bomb_explode_at() - now, 0);
            } else {
                clock = max(this.round_started + this.cfg.round - now, 0);
            }
        }
    }
    let progress = 0.0;
    if b_state == "planting" || b_state == "planted" {
        progress = g.bomb_arm().to_float() / this.cfg.arm.to_float();
    } else if b_state == "armed" {
        progress = g.bomb_defuse().to_float() / this.cfg.defuse.to_float();
    }
    let letter = "";
    if g.bomb_site() >= 0 {
        letter = g.bomb_sites()[g.bomb_site()].letter;
    }
    let plant_letter = "";
    if b_carrier == id && b_state == "carried" {
        let s = this.plant_site(g, id);
        if s >= 0 {
            plant_letter = g.bomb_sites()[s].letter;
        }
    }
    let can_shoot = g.alive(id) && !g.is_spectator(id) && (this.match_state == "warmup" || (this.match_state == "playing" && this.round_state == "round"));
    let is_ready = this.ready.contains(id.to_string()) && this.ready[id.to_string()];
    let carrier_pref = g.stat(id, "no_carrier") == 0;
    #{
        plant_site: plant_letter,
        match_state: this.match_state,
        round_state: this.round_state,
        round: this.round_count,
        clock_ms: clock,
        score_alpha: this.scores[0],
        score_beta: this.scores[1],
        team: g.team(id),
        attacker: g.team(id) == this.attacker,
        alive: g.alive(id),
        health: g.health(id),
        armor: g.armor(id),
        carrying: b_carrier == id,
        bomb: b_state,
        bomb_origin: b_origin,
        bomb_site: letter,
        progress: min(max(progress, 0.0), 1.0),
        winner: this.winner,
        gametype: "bomb",
        spectating: g.is_spectator(id),
        can_shoot: can_shoot,
        ready: is_ready,
        carrier_pref: carrier_pref,
    }
}
