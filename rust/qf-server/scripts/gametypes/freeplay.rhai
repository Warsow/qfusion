fn spawn_filter() {
    #{
        mode_tag: "freeplay",
        team_based: true,
        spawn_pickups: true,
        max_players_in_team: 0,
    }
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

fn init(g) {
    this.alpha_spawns = [];
    this.beta_spawns = [];
    this.fallback_spawns = [];

    for e in g.entities_by_classname("team_ctf_alphaspawn") {
        this.alpha_spawns.push(spawn_point(e));
    }
    for e in g.entities_by_classname("team_ctf_betaspawn") {
        this.beta_spawns.push(spawn_point(e));
    }

    let fallback_entities = [];
    for classname in ["info_player_deathmatch", "info_player_start", "info_player_intermission"] {
        for e in g.entities_by_classname(classname) {
            fallback_entities.push(e);
        }
    }
    let i = 0;
    while i + 1 < fallback_entities.len() {
        let j = i;
        while j + 1 < fallback_entities.len() {
            if fallback_entities[j].index > fallback_entities[j + 1].index {
                let tmp = fallback_entities[j];
                fallback_entities[j] = fallback_entities[j + 1];
                fallback_entities[j + 1] = tmp;
            }
            j += 1;
        }
        i += 1;
    }
    for e in fallback_entities {
        this.fallback_spawns.push(spawn_point(e));
    }

    if this.alpha_spawns.len() == 0
       && this.beta_spawns.len() == 0
       && this.fallback_spawns.len() == 0 {
        this.fallback_spawns = [#{ origin: [0.0, 0.0, 0.0], yaw: 0.0 }];
    }

    this.match_state = "playing";
    this.started = true;
    g.set_movement_locked(false);
}

fn start_match(g) {
    this.match_state = "playing";
    this.started = true;
    g.set_movement_locked(false);
    for p in g.players() {
        let id = p.id;
        if g.team(id) != 2 && !g.alive(id) {
            this.spawn_player(g, id);
        }
    }
}

fn give_inventory(g, id) {
    g.clear_weapons(id);
    g.give_weapon(id, "gb", 0);
    g.give_weapon(id, "mg", 100);
    g.give_weapon(id, "rg", 100);
    g.give_weapon(id, "gl", 100);
    g.give_weapon(id, "rl", 100);
    g.give_weapon(id, "pg", 100);
    g.give_weapon(id, "lg", 100);
    g.give_weapon(id, "eb", 100);
    g.give_weapon(id, "sw", 100);
    g.set_infinite_ammo(id, true);
    g.select_weapon(id, "rl");
    g.set_health(id, 100.0);
    g.set_armor(id, 100.0);
}

fn spawn_player(g, id) {
    if g.team(id) == 2 {
        g.ghost(id);
        g.set_noclip(id, true);
        return;
    }

    let spawns = this.beta_spawns;
    if g.team(id) == 0 {
        spawns = this.alpha_spawns;
    }
    if spawns.len() == 0 {
        spawns = this.fallback_spawns;
    }
    if spawns.len() == 0 {
        spawns = if g.team(id) == 0 { this.beta_spawns } else { this.alpha_spawns };
    }

    if spawns.len() == 0 {
        spawns = [#{ origin: [0.0, 0.0, 0.0], yaw: 0.0 }];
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

    let s = pool[0];
    g.spawn_at(id, s.origin, s.yaw);
    this.give_inventory(g, id);
}

fn on_player_joined(g, id) {
    if g.team(id) != 2 {
        this.spawn_player(g, id);
    } else {
        g.ghost(id);
        g.clear_weapons(id);
        g.set_noclip(id, true);
    }
}

fn on_team_change(g, id, team) {
    if g.team(id) == team {
        return;
    }
    g.set_team(id, team);
    if team == 2 {
        g.ghost(id);
        g.clear_weapons(id);
        g.set_noclip(id, true);
    } else if team == 0 || team == 1 {
        this.spawn_player(g, id);
    }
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

fn on_damage(g, victim, attacker, amount) {
    if !g.alive(victim) || g.is_spectator(victim) {
        return;
    }
    if attacker == victim {
        return;
    }
    if attacker >= 0 && attacker != victim && g.team(attacker) == g.team(victim) {
        return;
    }

    if g.apply_damage(victim, amount) {
        g.set_stat(victim, "deaths", g.stat(victim, "deaths") + 1);
        if attacker >= 0 && attacker != victim {
            g.set_stat(attacker, "kills", g.stat(attacker, "kills") + 1);
        }
        g.emit("killed", #{ victim: victim, attacker: attacker });
        this.spawn_player(g, victim);
    }
}

fn tick(g) {
    for p in g.players() {
        let id = p.id;
        if g.alive(id) && !g.is_spectator(id) && !g.in_world(g.origin(id)) {
            g.set_stat(id, "deaths", g.stat(id, "deaths") + 1);
            g.emit("killed", #{ victim: id, attacker: -1 });
            this.spawn_player(g, id);
        }
    }
}

fn on_command(g, id, name, args) {
    if name == "suicide" {
        if g.alive(id) && !g.is_spectator(id) {
            g.set_stat(id, "deaths", g.stat(id, "deaths") + 1);
            g.emit("killed", #{ victim: id, attacker: -1 });
            this.spawn_player(g, id);
        }
        return true;
    }

    if name == "join" {
        let choice = args.to_lower();
        let target = 0;
        if choice == "beta" {
            target = 1;
        } else if choice == "alpha" {
            target = 0;
        } else if choice == "spec" || choice == "spectator" {
            target = 2;
        } else if choice == "any" || choice == "" {
            let alpha = this.team_size(g, 0);
            let beta = this.team_size(g, 1);
            target = if beta < alpha { 1 } else { 0 };
        } else {
            return false;
        }
        this.on_team_change(g, id, target);
        return true;
    }

    if name == "spec" || name == "spectate" || name == "spectator" {
        this.on_team_change(g, id, 2);
        return true;
    }

    false
}



fn hud(g, id) {
    #{
        gametype: "freeplay",
        match_state: "playing",
        team: g.team(id),
        spectating: g.is_spectator(id),
        alive: g.alive(id),
        health: g.health(id),
        armor: g.armor(id),
        can_shoot: g.alive(id) && !g.is_spectator(id),
        kills: g.stat(id, "kills"),
        deaths: g.stat(id, "deaths"),
    }
}

fn public_objectives(g, id) {
    []
}
