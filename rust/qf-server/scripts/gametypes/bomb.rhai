// Bomb and Defuse gametype. The script owns all objective and match state.

fn spawn_filter() {
    #{ mode_tag: "bomb", team_based: true, spawn_pickups: false, max_players_in_team: 5 }
}

fn ms(seconds) {
    (seconds * 1000.0).to_int()
}

fn speed(value) {
    let x = value[0];
    let y = value[1];
    let z = value[2];
    (x * x + y * y + z * z).sqrt()
}

fn distance(a, b) {
    let d = vsub(a, b);
    let x = d[0];
    let y = d[1];
    let z = d[2];
    (x * x + y * y + z * z).sqrt()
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

fn swap_roles(round_count, score_limit) {
    if score_limit == 0 {
        return true;
    }
    let limit = score_limit - 1;
    round_count == limit || round_count >= limit * 2
}

fn cvar_float(g, key, fallback) {
    to_num(g.cvar(key), fallback)
}

fn cvar_int(g, key, fallback) {
    cvar_float(g, key, fallback).to_int()
}

fn cvar_bool(g, key, fallback) {
    let value = g.cvar(key);
    if value == "" {
        return fallback;
    }
    let lower = value.to_lower();
    if lower == "0" || lower == "off" || lower == "false" || lower == "no" {
        false
    } else if lower == "1" || lower == "on" || lower == "true" || lower == "yes" {
        true
    } else {
        fallback
    }
}

fn player_bounds(origin) {
    #{ mins: vadd(origin, [-16.0, -16.0, -24.0]), maxs: vadd(origin, [16.0, 16.0, 40.0]) }
}

fn bomb_bounds(origin) {
    #{ mins: vadd(origin, [-16.0, -16.0, -8.0]), maxs: vadd(origin, [16.0, 16.0, 48.0]) }
}

fn init(g) {
    this.cfg = #{
        round: ms(cvar_float(g, "g_bomb_roundtime", 60.0)),
        bomb: ms(cvar_float(g, "g_bomb_bombtimer", 30.0)),
        arm: ms(cvar_float(g, "g_bomb_armtime", 4.0)),
        defuse: ms(cvar_float(g, "g_bomb_defusetime", 7.0)),
        carriers: cvar_bool(g, "g_bomb_carriers", true),
        protect: cvar_float(g, "g_bomb_spawnprotection", 3.0),
        score_limit: cvar_int(g, "g_scorelimit", 16),
        countdown: ms(cvar_float(g, "g_countdown_time", 5.0)),
        time_limit: ms(cvar_float(g, "g_timelimit", 0.0) * 60.0),
    };

    this.started = false;
    this.match_state = "warmup";
    this.ready = #{};
    this.state_since = 0;
    this.match_started = 0;
    this.round_state = "pre";
    this.round_started = 0;
    this.round_count = 0;
    this.attacker = 0;
    this.scores = [0, 0];
    this.team_at_start = [0, 0];
    this.winner = -1;
    this.loads = #{};
    this.atk_spawns = [];
    this.def_spawns = [];
    this.sites = [];
    this.pushes = [];
    this.payloads = #{};
    this.next_payload = 1;

    this.bomb = #{
        phase: "idle", origin: [0.0, 0.0, 0.0], velocity: [0.0, 0.0, 0.0],
        carrier: -1, dropper: -1, retake_at: 0, since: 0, site: -1,
        explode_at: 0, arm: 0, defuse: 0, hurry: false,
        plant_lock_until: 0, motion_owner: -1, motion_origin: (), motion_at: 0, planting_carrier: -1,
    };

    g.set_movement_locked(false);
    g.clear_timers();
    g.reset_movers();
    g.clear_world_model(0);
    this.scan_map(g);

    if this.atk_spawns.len() == 0 || this.def_spawns.len() == 0 || this.sites.len() == 0 {
        throw "map needs team_CTF_alphaspawn, team_CTF_betaspawn and a bomb site";
    }
}

fn scan_map(g) {
    let letters = ["A", "B"];
    for e in g.entities_by_classname("trigger_push") {
        if e.bounds != () {
            let bounds = e.bounds;
            this.pushes.push(#{ mins: bounds.mins, maxs: bounds.maxs });
        }
    }
    for e in g.entities_by_classname("team_ctf_betaspawn") {
        this.atk_spawns.push(spawn_point(e));
    }
    for e in g.entities_by_classname("team_ctf_alphaspawn") {
        this.def_spawns.push(spawn_point(e));
    }

    for e in g.entities_by_classname("misc_capture_area_indicator") {
        if this.sites.len() >= 2 {
            break;
        }
        if e.origin == () {
            continue;
        }

        let origin = e.origin;
        let flags = 0;
        if e.spawnflags != () {
            flags = to_num(e.spawnflags, 0.0).to_int();
        }
        if (flags & 1) == 0 {
            let t = g.trace(vadd(origin, [0.0, 0.0, 16.0]), vadd(origin, [0.0, 0.0, -512.0]), [-16.0, -16.0, -24.0], [16.0, 16.0, 32.0]);
            if t.start_solid {
                continue;
            }
            origin = t.end;
        }
        g.register_objective_site(letters[this.sites.len()], origin);

        let triggers = [];
        if e.targetname != () {
            for o in g.entities_by_classname("trigger_capture_area") {
                if o.target == e.targetname && o.bounds != () {
                    let bounds = o.bounds;
                    triggers.push(#{ mins: bounds.mins, maxs: bounds.maxs });
                }
            }
        }

        let explosions = [];
        if e.target != () {
            explosions = g.explosives(e.target);
        }
        let letter = letters[this.sites.len()];
        this.sites.push(#{ letter: letter, indicator: origin, triggers: triggers, explosions: explosions });
    }
}

fn sync_world_model(g) {
    let phase = this.bomb.phase;
    if phase == "armed" {
        g.set_world_model(0, "models/objects/misc/bomb_centered_active.md3", this.bomb.origin, 0.0);
    } else if phase == "dropping" || phase == "dropped" || phase == "planting" || phase == "planted" || phase == "defused" {
        g.set_world_model(0, "models/objects/misc/bomb_centered.md3", this.bomb.origin, 0.0);
    } else {
        g.clear_world_model(0);
    }
}

fn ensure_loadout(id) {
    let key = id.to_string();
    if !this.loads.contains(key) {
        this.loads[key] = #{ primary: ["rl", "eb"], secondary: "pg", carrier: true };
    }
    key
}

fn give_inventory(g, id) {
    let key = this.ensure_loadout(id);
    let load = this.loads[key];
    g.clear_weapons(id);
    g.give_weapon(id, "gunblade", 0);
    for weapon in load.primary {
        g.give_weapon(id, weapon, ammo_for(weapon));
    }
    g.give_weapon(id, load.secondary, ammo_for(load.secondary));
    g.set_infinite_ammo(id, false);
    g.set_health(id, 100.0);
    g.set_armor(id, 100.0);
    if load.primary.len() > 0 {
        g.select_weapon(id, load.primary[0]);
    }
}

fn spawn_player(g, id) {
    if g.is_spectator(id) {
        g.ghost(id);
        g.clear_weapons(id);
        g.set_noclip(id, true);
        return;
    }

    let spawns = this.def_spawns;
    if g.team(id) == this.attacker {
        spawns = this.atk_spawns;
    }

    let free = [];
    for s in spawns {
        let taken = false;
        for p in g.players() {
            if g.alive(p.id) && g.origin(p.id) == s.origin {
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
    let chosen = s;
    if g.team(id) == this.attacker && this.pushes.len() > 0 {
        let push = this.pushes[0];
        let width = (push.maxs[0] - push.mins[0]) / 2.0;
        if width > 0.0 {
            chosen = #{ origin: [push.mins[0] - 17.0, (push.mins[1] + push.maxs[1]) / 2.0, s.origin[2]], yaw: s.yaw };
        }
    }
    g.spawn_at(id, chosen.origin, chosen.yaw);
    g.set_noclip(id, false);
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

fn start_match(g) {
    this.started = true;
    this.match_state = "countdown";
    this.state_since = g.now();
    this.match_started = g.now();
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
        g.ghost(id);
        g.clear_weapons(id);
        g.set_noclip(id, true);
    } else if this.match_state == "warmup" {
        this.spawn_player(g, id);
    } else if this.started && this.match_state == "countdown" {
        this.spawn_player(g, id);
    } else if this.match_state == "playing" {
        g.ghost(id);
        g.set_noclip(id, false);
    } else if this.match_state == "postmatch" {
        g.ghost(id);
        g.set_noclip(id, false);
    }
}
fn on_player_left(g, id) {
    this.cancel_planting_departure(g, id);
    if this.bomb.carrier == id {
        this.release_bomb(g, id, false);
    }
    g.ghost(id);
    g.set_team(id, 2);
    g.clear_weapons(id);
    g.set_noclip(id, true);
    this.ready[id.to_string()] = false;
    if this.match_state == "playing" && this.round_state == "round" {
        this.check_elimination(g);
    }
    if this.match_state == "countdown" && this.team_size(g, 0) + this.team_size(g, 1) == 0 {
        this.match_state = "warmup";
        this.started = false;
        g.set_movement_locked(false);
        g.emit("warmup", #{});
    }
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

fn regive(g, id) {
    if (this.match_state == "warmup" || (this.match_state == "playing" && this.round_state == "pre")) && g.alive(id) && !g.is_spectator(id) {
        this.give_inventory(g, id);
    }
}

fn on_team_change(g, id, team) {
    if g.team(id) == team {
        return;
    }
    this.cancel_planting_departure(g, id);
    if this.bomb.carrier == id {
        this.release_bomb(g, id, false);
    }
    g.set_team(id, team);
    this.ready[id.to_string()] = false;

    if team == 2 {
        g.ghost(id);
        g.clear_weapons(id);
        g.set_noclip(id, true);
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
    } else if team == 0 || team == 1 {
        g.set_noclip(id, false);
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
        } else if this.match_state == "postmatch" {
            g.ghost(id);
        }
    }
}

fn on_command(g, id, name, args) {
    if name == "drop" {
        if this.bomb.carrier == id && this.round_state == "round" {
            this.release_bomb(g, id, true);
        }
        return true;
    }

    if name == "join" || name == "joinalpha" || name == "joinbeta" || name == "spec" || name == "spectate" || name == "spectator" {
        let target = -1;
        let choice = args.to_lower();
        if name == "joinalpha" || choice == "alpha" {
            target = 0;
        } else if name == "joinbeta" || choice == "beta" {
            target = 1;
        } else if choice == "spec" || choice == "spectate" || choice == "spectator" || name == "spec" || name == "spectate" {
            target = 2;
        } else if choice == "any" || choice == "" {
            let alpha = this.team_size(g, 0);
            let beta = this.team_size(g, 1);
            target = if beta < alpha { 1 } else { 0 };
        }
        if target >= 0 {
            this.on_team_change(g, id, target);
            return true;
        }
        return false;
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
                g.apply_damage(id, g.health(id) + g.armor(id) + 1.0);
                g.emit("killed", #{ victim: id, attacker: -1 });
                this.spawn_player(g, id);
            }
        } else if this.match_state == "playing" {
            this.on_damage(g, id, -1, g.health(id) + g.armor(id) + 1.0, "suicide");
        }
        return true;
    }

    if name == "carrier" {
        let key = this.ensure_loadout(id);
        if args == "off" || args == "0" {
            this.loads[key].carrier = false;
        } else if args == "on" || args == "1" {
            this.loads[key].carrier = true;
        } else if args == "" {
            this.loads[key].carrier = !this.loads[key].carrier;
        } else {
            return false;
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
        let key = this.ensure_loadout(id);
        this.loads[key].primary = picks;
        this.regive(g, id);
        return true;
    }

    if name == "secondary" {
        if !["pg", "rg", "mg", "gl", "gb"].contains(args) {
            return false;
        }
        let key = this.ensure_loadout(id);
        this.loads[key].secondary = args;
        this.regive(g, id);
        return true;
    }

    false
}

fn options_schema(g) {
    [
        #{ id: "primary", label: "Primary Weapons", command: "primary", kind: "multi", count: 2,
           choices: [#{ value: "rl", label: "Rocket Launcher" }, #{ value: "lg", label: "Lasergun" }, #{ value: "eb", label: "Electrobolt" }] },
        #{ id: "secondary", label: "Secondary Weapon", command: "secondary", kind: "single", count: 1,
           choices: [#{ value: "pg", label: "Plasmagun" }, #{ value: "rg", label: "Riotgun" }, #{ value: "mg", label: "Machinegun" }, #{ value: "gl", label: "Grenadelauncher" }, #{ value: "gb", label: "Gunblade" }] },
        #{ id: "carrier", label: "Preferred Bomb Carrier", command: "carrier", kind: "toggle", count: 1,
           choices: [] },
    ]
}

fn option_values(g, id) {
    let key = id.to_string();
    let primary = "rl eb";
    let secondary = "pg";
    let carrier = "on";
    if this.loads.contains(key) {
        let load = this.loads[key];
        primary = load.primary[0] + " " + load.primary[1];
        secondary = load.secondary;
        carrier = if load.carrier { "on" } else { "off" };
    }
    #{ primary: primary, secondary: secondary, carrier: carrier }
}

fn spawn_protected(g) {
    (g.now() - this.round_started) / 1000.0 <= this.cfg.protect
}

fn punish(g, attacker, amount) {
    let protect = this.cfg.protect;
    let third = protect / 3.0;
    let elapsed = (g.now() - this.round_started) / 1000.0;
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

fn on_damage(g, victim, attacker, amount, cause) {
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
    if attacker >= 0 && attacker != victim && g.alive(attacker)
        && g.team(attacker) == g.team(victim)
        && this.round_state == "round" && this.spawn_protected(g) {
        this.punish(g, attacker, amount);
        return;
    }
    if g.apply_damage(victim, amount) {
        this.after_death(g, victim, attacker);
    }
}

fn after_death(g, victim, attacker) {
    g.set_stat(victim, "deaths", g.stat(victim, "deaths") + 1);
    if attacker >= 0 && attacker != victim {
        g.set_stat(attacker, "kills", g.stat(attacker, "kills") + 1);
    }
    g.emit("killed", #{ victim: victim, attacker: attacker });

    this.cancel_planting_departure(g, victim);
    if this.bomb.carrier == victim {
        this.release_bomb(g, victim, true);
        let velocity = this.bomb.velocity;
        velocity[2] *= 0.5;
        this.bomb.velocity = velocity;
        this.sync_world_model(g);
    }
    if this.round_state == "round" {
        this.check_elimination(g);
    }
}

fn radius_damage(g, origin, radius, damage, falloff) {
    for hit in g.radius_damage(origin, radius, damage, falloff) {
        this.on_damage(g, hit.victim, -1, hit.amount, "explosion");
    }
}
fn check_elimination(g) {
    let attacker = this.attacker;
    let defender = 1 - attacker;
    let attackers_out = this.team_at_start[attacker] > 0 && this.team_alive(g, attacker) == 0;
    let defenders_out = this.team_at_start[defender] > 0 && this.team_alive(g, defender) == 0;
    if defenders_out {
        this.round_won(g, attacker, "elimination");
    } else if attackers_out && this.bomb.phase != "armed" {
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
    for p in g.players() {
        this.ready[p.id.to_string()] = false;
    }

    g.clear_timers();
    this.payloads = #{};
    this.next_payload = 1;
    g.reset_movers();

    this.bomb = #{
        phase: "idle", origin: [0.0, 0.0, 0.0], velocity: [0.0, 0.0, 0.0],
        carrier: -1, dropper: -1, retake_at: 0, since: 0, site: -1,
        explode_at: 0, arm: 0, defuse: 0, hurry: false,
        plant_lock_until: 0, motion_owner: -1, motion_origin: (), motion_at: 0, planting_carrier: -1,
    };
    this.sync_world_model(g);

    for p in g.players() {
        g.ghost(p.id);
    }
    for p in g.players() {
        if !g.is_spectator(p.id) {
            this.spawn_player(g, p.id);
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
            if this.cfg.carriers {
                let key = id.to_string();
                let prefer = true;
                if this.loads.contains(key) {
                    prefer = this.loads[key].carrier;
                }
                if prefer {
                    preferred.push(id);
                }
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
    this.bomb.phase = "carried";
    this.bomb.carrier = carrier;
    this.bomb.origin = g.origin(carrier);
    this.sync_world_model(g);
    g.emit("bomb_given", #{ player: carrier });
}

fn begin_round(g) {
    this.round_state = "round";
    this.round_started = g.now();
    this.state_since = g.now();
    g.set_movement_locked(false);
    g.emit("round_started", #{});
}

fn cancel_planting_departure(g, id) {
    if this.bomb.phase == "planting" && this.bomb.planting_carrier == id {
        let origin = g.origin(id);
        this.bomb.phase = "dropped";
        this.bomb.origin = origin;
        this.bomb.velocity = [0.0, 0.0, 0.0];
        this.bomb.carrier = -1;
        this.bomb.dropper = id;
        this.bomb.retake_at = g.now() + 1000;
        this.bomb.since = 0;
        this.bomb.arm = 0;
        this.bomb.defuse = 0;
        this.bomb.motion_owner = -1;
        this.bomb.motion_origin = ();
        this.bomb.motion_at = 0;
        this.bomb.planting_carrier = -1;
        g.emit("bomb_dropped", #{ origin: origin });
        this.sync_world_model(g);
    }
}

fn release_bomb(g, id, toss) {
    let o = g.origin(id);
    let f = g.forward(id);
    this.bomb.carrier = -1;
    this.bomb.dropper = id;
    this.bomb.retake_at = g.now() + 1000;
    this.bomb.since = g.now();

    if toss {
        let eye = vadd(o, [0.0, 0.0, 30.0]);
        this.bomb.origin = vadd(vadd(eye, vscale(f, 24.0)), [0.0, 0.0, -16.0]);
        let throw_velocity = vadd(g.velocity(id), vscale(f, 200.0));
        throw_velocity[2] = 300.0;
        this.bomb.velocity = throw_velocity;
        this.bomb.phase = "dropping";
    } else {
        this.bomb.origin = o;
        this.bomb.velocity = [0.0, 0.0, 0.0];
        this.bomb.phase = "dropped";
    }
    this.sync_world_model(g);
    g.emit("bomb_dropped", #{ origin: this.bomb.origin });
}

fn check_lost(g) {
    if !g.in_world(this.bomb.origin) {
        this.round_won(g, 1 - this.attacker, "bomb_lost");
    }
}

fn step_dropping(g) {
    let dt = 0.008;
    let v = this.bomb.velocity;
    v[2] -= 850.0 * dt;
    let end = vadd(this.bomb.origin, vscale(v, dt));
    let t = g.trace(this.bomb.origin, end, [-16.0, -16.0, -8.0], [16.0, 16.0, 48.0]);
    this.bomb.origin = t.end;
    this.bomb.velocity = v;

    let settled = g.now() - this.bomb.since >= 10000;
    if t.fraction < 1.0 || t.start_solid {
        if t.normal[2] > 0.7 || settled || t.start_solid {
            this.bomb.velocity = [0.0, 0.0, 0.0];
            this.bomb.phase = "dropped";
        } else {
            let into = v[0] * t.normal[0] + v[1] * t.normal[1] + v[2] * t.normal[2];
            let reflected = vsub(v, vscale(t.normal, into * 1.5));
            this.bomb.velocity = vscale(reflected, 0.5);
        }
    } else if settled {
        this.bomb.velocity = [0.0, 0.0, 0.0];
        this.bomb.phase = "dropped";
    }
    this.sync_world_model(g);
}

fn try_pickup(g) {
    let b = bomb_bounds(this.bomb.origin);
    for p in g.players() {
        let id = p.id;
        if !g.alive(id) || g.team(id) != this.attacker {
            continue;
        }
        if this.bomb.dropper == id && g.now() < this.bomb.retake_at {
            continue;
        }
        let pb = player_bounds(g.origin(id));
        if g.box_overlaps(pb.mins, pb.maxs, b.mins, b.maxs) {
            this.bomb.phase = "carried";
            this.bomb.carrier = id;
            this.bomb.dropper = -1;
            this.bomb.retake_at = 0;
            this.sync_world_model(g);
            g.emit("bomb_picked_up", #{ player: id });
            return;
        }
    }
}

fn on_ground(g, origin) {
    let foot = vadd(origin, [0.0, 0.0, 8.0]);
    let t = g.trace(foot, vadd(foot, [0.0, 0.0, -32.0]), [-16.0, -16.0, -1.0], [16.0, 16.0, 1.0]);
    t.fraction < 1.0 && t.normal[2] >= 0.90
}

fn plant_site(g, carrier) {
    let carrier_origin = g.origin(carrier);
    let pb = player_bounds(carrier_origin);
    for i in 0..this.sites.len() {
        let site = this.sites[i];
        let triggered = false;
        for trigger in site.triggers {
            if g.box_overlaps(pb.mins, pb.maxs, trigger.mins, trigger.maxs) {
                triggered = true;
                break;
            }
        }
        if triggered {
            return i;
        }
        if site.triggers.len() == 0
            && distance(site.indicator, carrier_origin) <= 400.0
            && g.los(vadd(site.indicator, [0.0, 0.0, 96.0]), carrier_origin) {
            return i;
        }
    }
    -1
}

fn observe_carrier_motion(g, carrier) {
    let now = g.now();
    let origin = g.origin(carrier);
    if this.bomb.motion_owner != carrier {
        this.bomb.motion_owner = carrier;
        this.bomb.motion_origin = origin;
        this.bomb.motion_at = now;
        return;
    }
    let elapsed = now - this.bomb.motion_at;
    if elapsed > 0 {
        let estimated_speed = distance(origin, this.bomb.motion_origin) * 1000.0 / elapsed.to_float();
        if estimated_speed > 400.0 {
            this.bomb.plant_lock_until = max(this.bomb.plant_lock_until, now + 300);
        }
    }
    this.bomb.motion_origin = origin;
    this.bomb.motion_at = now;
}

fn try_plant(g, carrier) {
    if speed(g.velocity(carrier)) > 400.0 || g.now() < this.bomb.plant_lock_until {
        return;
    }
    let site = this.plant_site(g, carrier);
    if site < 0 {
        return;
    }
    let origin = g.origin(carrier);
    if !this.on_ground(g, origin) {
        return;
    }
    let t = g.trace(origin, vadd(origin, [0.0, 0.0, -512.0]), [-16.0, -16.0, -8.0], [16.0, 16.0, 48.0]);
    this.bomb.origin = t.end;
    this.bomb.carrier = -1;
    this.bomb.site = site;
    this.bomb.phase = "planting";
    this.bomb.planting_carrier = carrier;
    this.bomb.since = g.now();
    this.bomb.arm = 0;
    this.bomb.defuse = 0;
    g.set_stat(carrier, "plants", g.stat(carrier, "plants") + 1);
    g.emit("bomb_planted", #{ site: site, letter: this.sites[site].letter });
    this.sync_world_model(g);
}

fn nearby(g, team) {
    g.players_in_los_radius(this.bomb.origin, 100.0, team)
}

fn tick_arming(g) {
    if this.nearby(g, this.attacker).len() > 0 {
        this.bomb.arm += 8;
    } else {
        this.bomb.arm = max(this.bomb.arm - 8, 0);
    }
    if this.bomb.arm >= this.cfg.arm {
        this.bomb.phase = "armed";
        this.bomb.explode_at = g.now() + this.cfg.bomb;
        this.bomb.defuse = 0;
        g.emit("bomb_armed", #{ site: this.bomb.site, letter: this.sites[this.bomb.site].letter });
        this.sync_world_model(g);
        this.check_elimination(g);
    }
}

fn tick_bomb(g) {
    let phase = this.bomb.phase;
    if phase == "carried" {
        let carrier = this.bomb.carrier;
        if carrier < 0 {
            return;
        }
        this.observe_carrier_motion(g, carrier);
        this.bomb.origin = g.origin(carrier);
        this.try_plant(g, carrier);
    } else if phase == "dropping" {
        this.step_dropping(g);
        this.check_lost(g);
        this.try_pickup(g);
    } else if phase == "dropped" {
        this.check_lost(g);
        this.try_pickup(g);
    } else if phase == "planting" {
        let carrier = this.bomb.planting_carrier;
        if carrier >= 0 {
            this.observe_carrier_motion(g, carrier);
            if g.now() < this.bomb.plant_lock_until {
                this.bomb.phase = "carried";
                this.bomb.carrier = carrier;
                this.bomb.planting_carrier = -1;
                this.bomb.since = 0;
                this.bomb.origin = g.origin(carrier);
                this.sync_world_model(g);
                return;
            }
        }
        if g.now() - this.bomb.since >= 300 {
            this.bomb.phase = "planted";
            this.bomb.planting_carrier = -1;
            this.sync_world_model(g);
        }
        this.tick_arming(g);
    } else if phase == "planted" {
        this.tick_arming(g);
    } else if phase == "armed" {
        this.tick_armed(g);
    }
}

fn tick_armed(g) {
    let defenders = this.nearby(g, 1 - this.attacker);
    if defenders.len() == 0 {
        this.bomb.defuse = max(this.bomb.defuse - 8, 0);
    } else {
        this.bomb.defuse += 8;
    }
    if this.bomb.defuse >= this.cfg.defuse {
        for id in defenders {
            g.set_stat(id, "defuses", g.stat(id, "defuses") + 1);
        }
        this.bomb.phase = "defused";
        this.sync_world_model(g);
        g.emit("bomb_defused", #{ site: this.bomb.site, letter: this.sites[this.bomb.site].letter });
        this.round_won(g, 1 - this.attacker, "bomb_defused");
        return;
    }
    if this.bomb.explode_at - g.now() <= 12000 && !this.bomb.hurry {
        this.bomb.hurry = true;
        g.emit("hurry_up", #{ team: 1 - this.attacker });
    }
    if g.now() >= this.bomb.explode_at {
        this.explode(g, this.bomb.site);
    }
}
fn add_payload(g, payload) {
    let key = this.next_payload;
    this.next_payload += 1;
    this.payloads[key.to_string()] = payload;
    key
}

fn schedule_explosion(g, delay, origin, radius, damage, mover) {
    let payload = #{ kind: "explosion", origin: origin, radius: radius, damage: damage, mover: mover };
    let key = this.add_payload(g, payload);
    g.schedule_timer(max(delay, 0), 0, "explosion", key);
}

fn explode(g, site) {
    this.bomb.phase = "exploded";
    let letter = this.sites[site].letter;
    g.emit("bomb_exploded", #{ site: site, letter: letter });
    this.round_won(g, this.attacker, "bomb_exploded");
    this.radius_damage(g, vadd(this.bomb.origin, [0.0, 0.0, 8.0]), 9001.0, 9001.0, 0.0);

    for e in this.sites[site].explosions {
        let mover = -1;
        if e.mover != () {
            mover = e.mover;
        }
        this.schedule_explosion(g, e.delay, e.origin, e.radius, e.damage, mover);
    }
    this.sync_world_model(g);
}

fn run_pending(g) {
    for e in g.take_due_timers() {
        let key = e.payload.to_string();
        if !this.payloads.contains(key) {
            continue;
        }
        let payload = this.payloads[key];
        if payload.kind == "explosion" {
            if payload.mover >= 0 {
                g.destroy_mover(payload.mover);
            }
            g.emit("explosion", #{ origin: payload.origin, radius: payload.radius });
            this.radius_damage(g, payload.origin, payload.radius, payload.damage, 1.0);
        }
        this.payloads[key] = ();
    }
}

fn tick_round(g) {
    this.tick_bomb(g);
    if this.round_state != "round" {
        return;
    }
    if g.now() - this.round_started >= this.cfg.round && this.bomb.phase != "armed" {
        this.round_won(g, 1 - this.attacker, "timeout");
    }
}

fn tick(g) {
    let now = g.now();

    if this.bomb.phase == "carried" {
        let carrier = this.bomb.carrier;
        if carrier >= 0 && g.alive(carrier) {
            this.bomb.origin = g.origin(carrier);
        } else if this.match_state != "playing" || this.round_state != "round" {
            if carrier >= 0 {
                this.release_bomb(g, carrier, false);
            } else {
                this.bomb.phase = "idle";
            }
        }
    }


    if this.match_state == "warmup" {
        this.sync_world_model(g);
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
            this.tick_round(g);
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



fn hud(g, id) {
    let bomb_phase = this.bomb.phase;
    let bomb_origin = this.bomb.origin;
    let now = g.now();
    let clock = 0;

    if this.match_state == "countdown" {
        clock = max(this.state_since + this.cfg.countdown - now, 0);
    } else if this.match_state == "playing" {
        if this.round_state == "pre" {
            clock = max(this.state_since + 5000 - now, 0);
        } else if this.round_state == "round" {
            if bomb_phase == "armed" {
                clock = max(this.bomb.explode_at - now, 0);
            } else {
                clock = max(this.round_started + this.cfg.round - now, 0);
            }
        }
    }

    let progress = 0.0;
    if bomb_phase == "planting" || bomb_phase == "planted" {
        progress = this.bomb.arm.to_float() / this.cfg.arm.to_float();
    } else if bomb_phase == "armed" {
        progress = this.bomb.defuse.to_float() / this.cfg.defuse.to_float();
    }

    let letter = "";
    if this.bomb.site >= 0 {
        letter = this.sites[this.bomb.site].letter;
    }

    let plant_letter = "";
    if this.bomb.carrier == id && bomb_phase == "carried" {
        let site = this.plant_site(g, id);
        if site >= 0 {
            plant_letter = this.sites[site].letter;
        }
    }

    let can_shoot = g.alive(id) && !g.is_spectator(id)
        && (this.match_state == "warmup" || (this.match_state == "playing" && this.round_state == "round"));

    let show_bomb_origin = true;
    if bomb_phase == "carried" {
        let carrier = this.bomb.carrier;
        show_bomb_origin = id == carrier || g.is_spectator(id)
            || g.team(id) == g.team(carrier)
            || g.los(vadd(g.origin(id), [0.0, 0.0, 30.0]), vadd(g.origin(carrier), [0.0, 0.0, 30.0]));
    }

    let key = id.to_string();
    let is_ready = this.ready.contains(key) && this.ready[key];
    let carrier_pref = true;
    if this.loads.contains(key) {
        carrier_pref = this.loads[key].carrier;
    }

    let result = #{
        gametype: "bomb",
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
        carrying: this.bomb.carrier == id,
        bomb: bomb_phase,
        bomb_carrier: this.bomb.carrier,
        site: letter,
        bomb_site: letter,
        plant_site: plant_letter,
        progress: min(max(progress, 0.0), 1.0),
        winner: this.winner,
        spectating: g.is_spectator(id),
        can_shoot: can_shoot,
        ready: is_ready,
        carrier_pref: carrier_pref,
    };
    if show_bomb_origin {
        result["bomb_origin"] = bomb_origin;
    }
    result
}

fn public_objectives(g, id) {
    let result = [];
    for site in this.sites {
        result.push(#{ kind: "bomb_site", label: site.letter, origin: site.indicator });
    }

    let phase = this.bomb.phase;
    if phase == "dropping" || phase == "dropped" || phase == "planting" || phase == "planted" || phase == "armed" || phase == "defused" {
        let label = "Bomb";
        if this.bomb.site >= 0 {
            label = "Bomb " + this.sites[this.bomb.site].letter;
        }
        result.push(#{ kind: "bomb", label: label, origin: this.bomb.origin });
    }
    result
}