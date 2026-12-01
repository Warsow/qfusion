use std::collections::BTreeMap;

use qf_math::Vec3;
use qf_sim::combat::player::{DamageCause, DamageRequest, Team};
use qf_sim::combat::weapons::WeaponId;
use qf_sim::value::Value;
use rhai::{Dynamic, Engine};

use super::{ScriptResult, from_vec3, number, to_vec3};
use crate::host::event::GameEvent;
use crate::host::handles::{Game, PlayerHandle};

fn apply_damage(g: &Game, victim: usize, amount: f32) -> ScriptResult<bool> {
    let mut core = g.core();
    if core.sim.map().get_player(victim).is_none() {
        return Err(format!("no such player {victim}").into());
    }

    let request = match core.active_damage {
        Some(request) if request.victim == victim => {
            core.active_damage = None;
            request
        }
        _ => {
            let cause = if core.take_pending_blast_damage(victim, amount) {
                DamageCause::Blast
            } else {
                DamageCause::World
            };
            let request = DamageRequest {
                victim,
                attacker: None,
                amount,
                cause,
            };
            core.sim_events.push(qf_sim::sim::SimEvent::Damage(request));
            request
        }
    };
    let died = core
        .sim
        .apply_player_damage(victim, amount)
        .expect("player existence checked above");
    if died {
        core.sim_events.push(qf_sim::sim::SimEvent::Killed {
            victim,
            attacker: request.attacker,
            cause: request.cause,
        });
    }
    Ok(died)
}

pub(super) fn register_player_api(engine: &mut Engine) {
    engine.register_fn(
        "player",
        |g: &mut Game, id: i64| -> ScriptResult<PlayerHandle> {
            let count = g.core().sim.map().player_count();
            let id = usize::try_from(id).map_err(|_| format!("no such player {id}"))?;
            if id >= count {
                return Err(format!("no such player {id}").into());
            }
            let slot = u8::try_from(id).map_err(|_| format!("no such player {id}"))?;
            Ok(PlayerHandle(slot))
        },
    );
    engine.register_fn("players", |g: &mut Game| -> rhai::Array {
        let count = g.core().sim.map().player_count();
        (0..count)
            .filter_map(|id| u8::try_from(id).ok())
            .map(PlayerHandle)
            .map(Dynamic::from)
            .collect::<rhai::Array>()
    });
    engine.register_fn("player_count", |g: &mut Game| {
        g.core().sim.map_mut().player_count() as i64
    });
    engine.register_fn("team", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.team.index() as i64)
    });
    engine.register_fn("alive", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.alive)
    });
    engine.register_fn("health", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| f64::from(p.health))
    });
    engine.register_fn("armor", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| f64::from(p.armor))
    });
    engine.register_fn("origin", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.origin))
    });
    engine.register_fn("velocity", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.velocity))
    });
    engine.register_fn("forward", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.forward()))
    });
    engine.register_fn(
        "set_team",
        |g: &mut Game, id: i64, team: i64| -> ScriptResult<()> {
            let team = Team::from_index(team).ok_or("team must be 0, 1, or 2")?;
            g.player_mut(id, |p| {
                p.team = team;
                if team.is_spectator() {
                    p.alive = false;
                    p.health = 0.0;
                    p.armor = 0.0;
                    p.inventory.clear();
                }
            })?;
            if let Ok(slot) = u8::try_from(id) {
                let mut core = g.core();
                core.sim.set_noclip(slot, team.is_spectator());
                if team.is_spectator() {
                    core.sim.set_alive(slot, false);
                }
            }
            Ok(())
        },
    );
    engine.register_fn("is_spectator", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.team.is_spectator())
    });
    engine.register_fn(
        "set_noclip",
        |g: &mut Game, id: i64, enabled: bool| -> ScriptResult<()> {
            g.player_mut(id, |_| {})?;
            if let Ok(slot) = u8::try_from(id) {
                g.core().sim.set_noclip(slot, enabled);
            }
            Ok(())
        },
    );
    engine.register_fn(
        "set_infinite_ammo",
        |g: &mut Game, id: i64, enabled: bool| -> ScriptResult<()> {
            g.player_mut(id, |p| p.inventory.set_infinite_ammo(enabled))
        },
    );
    engine.register_fn(
        "spawn_at",
        |g: &mut Game, id: i64, origin: rhai::Array, yaw: Dynamic| -> ScriptResult<()> {
            let origin = to_vec3(&origin)?;
            let yaw = number(&yaw)?;
            g.player_mut(id, |p| {
                p.alive = true;
                p.give_inventory();
                p.origin = origin;
                p.velocity = Vec3::ZERO;
                p.yaw = yaw;
                p.pitch = 0.0;
            })?;
            if let Ok(slot) = u8::try_from(id) {
                g.core().sim.set_noclip(slot, false);
                g.core()
                    .sim
                    .map_mut()
                    .set_player_motion(slot, origin, Vec3::ZERO, yaw, 0.0);
            }
            let mut fields = BTreeMap::new();
            fields.insert("player".into(), Value::Int(id));
            fields.insert("origin".into(), Value::Vec3(origin));
            fields.insert("yaw".into(), Value::Float(f64::from(yaw)));
            g.core().events.push(GameEvent {
                kind: "spawn".into(),
                fields,
            });
            Ok(())
        },
    );
    engine.register_fn("ghost", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| {
            p.alive = false;
            p.health = 0.0;
        })
    });
    engine.register_fn(
        "apply_damage",
        |g: &mut Game, id: i64, amount: Dynamic| -> ScriptResult<bool> {
            let slot = usize::try_from(id).map_err(|_| format!("no such player {id}"))?;
            let amount = number(&amount)?;
            apply_damage(g, slot, amount)
        },
    );
    engine.register_fn(
        "set_health",
        |g: &mut Game, id: i64, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_mut(id, |p| p.health = value)
        },
    );
    engine.register_fn(
        "set_armor",
        |g: &mut Game, id: i64, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_mut(id, |p| p.armor = value)
        },
    );
    engine.register_fn("stat", |g: &mut Game, id: i64, name: &str| {
        g.player_mut(id, |p| p.stats.get(name).copied().unwrap_or(0))
    });
    engine.register_fn(
        "set_stat",
        |g: &mut Game, id: i64, name: &str, value: i64| {
            g.player_mut(id, |p| {
                p.stats.insert(name.to_owned(), value);
            })
        },
    );
    engine.register_fn("clear_weapons", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.inventory.clear())
    });
    engine.register_fn(
        "give_weapon",
        |g: &mut Game, id: i64, name: &str, ammo: i64| -> ScriptResult<()> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| {
                p.inventory.give_weapon(weapon, ammo.max(0) as u32);
            })
        },
    );
    engine.register_fn(
        "select_weapon",
        |g: &mut Game, id: i64, name: &str| -> ScriptResult<bool> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| p.inventory.request_select(weapon))
        },
    );
    engine.register_fn("weapon", |g: &mut Game, id: i64| -> ScriptResult<String> {
        g.player_mut(id, |p| {
            p.inventory
                .selected()
                .map_or_else(String::new, |w| w.def().short_name.to_owned())
        })
    });
    engine.register_fn(
        "ammo",
        |g: &mut Game, id: i64, name: &str| -> ScriptResult<i64> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| i64::from(p.inventory.ammo(weapon)))
        },
    );
    engine.register_fn("team", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| p.team.index() as i64)
    });
    engine.register_fn(
        "set_team",
        |g: &mut Game, player: PlayerHandle, team: i64| -> ScriptResult<()> {
            let team = Team::from_index(team).ok_or("team must be 0, 1, or 2")?;
            g.player_handle_mut(player, |p| {
                p.team = team;
                if team.is_spectator() {
                    p.alive = false;
                    p.health = 0.0;
                    p.armor = 0.0;
                    p.inventory.clear();
                }
            })?;
            let mut core = g.core();
            core.sim.set_noclip(player.0, team.is_spectator());
            if team.is_spectator() {
                core.sim.set_alive(player.0, false);
            }
            Ok(())
        },
    );
    engine.register_fn("is_spectator", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| p.team.is_spectator())
    });
    engine.register_fn("alive", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| p.alive)
    });
    engine.register_fn("health", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| f64::from(p.health))
    });
    engine.register_fn(
        "set_health",
        |g: &mut Game, player: PlayerHandle, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_handle_mut(player, |p| p.health = value)
        },
    );
    engine.register_fn("armor", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| f64::from(p.armor))
    });
    engine.register_fn(
        "set_armor",
        |g: &mut Game, player: PlayerHandle, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_handle_mut(player, |p| p.armor = value)
        },
    );
    engine.register_fn("origin", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| from_vec3(p.origin))
    });
    engine.register_fn("velocity", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| from_vec3(p.velocity))
    });
    engine.register_fn("forward", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| from_vec3(p.forward()))
    });
    engine.register_fn(
        "spawn_at",
        |g: &mut Game,
         player: PlayerHandle,
         origin: rhai::Array,
         yaw: Dynamic|
         -> ScriptResult<()> {
            let origin = to_vec3(&origin)?;
            let yaw = number(&yaw)?;
            g.player_handle_mut(player, |p| {
                p.alive = true;
                p.give_inventory();
                p.origin = origin;
                p.velocity = Vec3::ZERO;
                p.yaw = yaw;
                p.pitch = 0.0;
            })?;
            {
                let mut core = g.core();
                core.sim.set_noclip(player.0, false);
                core.sim
                    .map_mut()
                    .set_player_motion(player.0, origin, Vec3::ZERO, yaw, 0.0);
                let fields = [
                    ("player".to_owned(), Value::Int(i64::from(player.0))),
                    ("origin".to_owned(), Value::Vec3(origin)),
                    ("yaw".to_owned(), Value::Float(f64::from(yaw))),
                ]
                .into_iter()
                .collect();
                core.events.push(GameEvent {
                    kind: "spawn".into(),
                    fields,
                });
            }
            Ok(())
        },
    );
    engine.register_fn("ghost", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| {
            p.alive = false;
            p.health = 0.0;
        })
    });
    engine.register_fn(
        "apply_damage",
        |g: &mut Game, player: PlayerHandle, amount: Dynamic| -> ScriptResult<bool> {
            g.player_handle_mut(player, |_| {})?;
            let amount = number(&amount)?;
            apply_damage(g, usize::from(player.0), amount)
        },
    );
    engine.register_fn("stat", |g: &mut Game, player: PlayerHandle, name: &str| {
        g.player_handle_mut(player, |p| p.stats.get(name).copied().unwrap_or(0))
    });
    engine.register_fn(
        "set_stat",
        |g: &mut Game, player: PlayerHandle, name: &str, value: i64| {
            g.player_handle_mut(player, |p| {
                p.stats.insert(name.to_owned(), value);
            })
        },
    );
    engine.register_fn("clear_weapons", |g: &mut Game, player: PlayerHandle| {
        g.player_handle_mut(player, |p| p.inventory.clear())
    });
    engine.register_fn(
        "give_weapon",
        |g: &mut Game, player: PlayerHandle, name: &str, ammo: i64| -> ScriptResult<()> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_handle_mut(player, |p| {
                p.inventory.give_weapon(weapon, ammo.max(0) as u32);
            })
        },
    );
    engine.register_fn(
        "select_weapon",
        |g: &mut Game, player: PlayerHandle, name: &str| -> ScriptResult<bool> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_handle_mut(player, |p| p.inventory.request_select(weapon))
        },
    );
    engine.register_fn(
        "weapon",
        |g: &mut Game, player: PlayerHandle| -> ScriptResult<String> {
            g.player_handle_mut(player, |p| {
                p.inventory
                    .selected()
                    .map_or_else(String::new, |w| w.def().short_name.to_owned())
            })
        },
    );
    engine.register_fn(
        "ammo",
        |g: &mut Game, player: PlayerHandle, name: &str| -> ScriptResult<i64> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_handle_mut(player, |p| i64::from(p.inventory.ammo(weapon)))
        },
    );
    engine.register_fn(
        "set_noclip",
        |g: &mut Game, player: PlayerHandle, enabled: bool| -> ScriptResult<()> {
            g.player_handle_mut(player, |_| {})?;
            g.core().sim.set_noclip(player.0, enabled);
            Ok(())
        },
    );
    engine.register_fn(
        "set_infinite_ammo",
        |g: &mut Game, player: PlayerHandle, enabled: bool| -> ScriptResult<()> {
            g.player_handle_mut(player, |p| p.inventory.set_infinite_ammo(enabled))
        },
    );
}
