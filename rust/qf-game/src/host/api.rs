use std::collections::BTreeMap;

use qf_content::bsp::Model;
use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_sim::combat::player::Team;
use qf_sim::combat::weapons::WeaponId;
use qf_sim::value::Value;
use rhai::{Dynamic, Engine, EvalAltResult, Map};

use super::core::Game;
use super::event::{GameEvent, value_from_dynamic};

pub(super) type ScriptResult<T> = Result<T, Box<EvalAltResult>>;

fn entity_index(index: i64) -> ScriptResult<usize> {
    usize::try_from(index).map_err(|_| format!("no such entity {index}").into())
}

fn number(value: &Dynamic) -> ScriptResult<f32> {
    let value = value
        .as_float()
        .map(|f| f64::from(f as f32))
        .or_else(|_| value.as_int().map(|i| i as f64))
        .map_err(|_| "expected a number")?;
    if !value.is_finite() {
        return Err("expected a finite number".into());
    }
    let value = value as f32;
    if !value.is_finite() {
        return Err("expected a finite number".into());
    }
    Ok(value)
}

fn positive_number(value: &Dynamic, name: &str) -> ScriptResult<f32> {
    let value = number(value)?;
    if value <= 0.0 {
        return Err(format!("{name} must be positive").into());
    }
    Ok(value)
}

fn enemy_id(value: i64) -> ScriptResult<u32> {
    u32::try_from(value).map_err(|_| "enemy id must be a non-negative u32".into())
}

fn enemy_exists(g: &Game, id: u32) -> bool {
    g.core()
        .sim
        .map_mut()
        .enemies()
        .iter()
        .any(|enemy| enemy.id == id)
}

pub(super) fn to_vec3(array: &rhai::Array) -> ScriptResult<Vec3> {
    if array.len() != 3 {
        return Err("expected a 3-component vector".into());
    }
    Ok(Vec3::new(
        number(&array[0])?,
        number(&array[1])?,
        number(&array[2])?,
    ))
}

fn from_vec3(vector: Vec3) -> rhai::Array {
    vector
        .to_array()
        .iter()
        .map(|c| Dynamic::from_float(f64::from(*c)))
        .collect()
}

pub(super) fn export_entity(entity: &Entity, models: &[Model]) -> Map {
    let mut map = Map::new();
    for (key, value) in &entity.properties {
        let parsed = match key.as_str() {
            "origin" | "angles" => Vec3::parse(value).map(|v| Dynamic::from(from_vec3(v))),
            _ => None,
        };
        map.insert(
            key.as_str().into(),
            parsed.unwrap_or_else(|| Dynamic::from(value.clone())),
        );
    }
    let model = entity
        .get("model")
        .and_then(|model| model.strip_prefix('*'))
        .and_then(|index| index.parse::<usize>().ok())
        .and_then(|index| models.get(index));
    if let Some(model) = model {
        let mut bounds = Map::new();
        bounds.insert(
            "mins".into(),
            Dynamic::from(from_vec3(Vec3::from_array(model.mins))),
        );
        bounds.insert(
            "maxs".into(),
            Dynamic::from(from_vec3(Vec3::from_array(model.maxs))),
        );
        map.insert("bounds".into(), Dynamic::from(bounds));
    }
    map
}

fn field_number(entity: &Map, key: &str, default: f64) -> f64 {
    entity
        .get(key)
        .and_then(|v| v.clone().into_string().ok())
        .and_then(|s| s.trim().parse::<f64>().ok())
        .filter(|v| v.is_finite())
        .unwrap_or(default)
}

/// The `target_explosion` / `func_explosive` entities named `target`, as blast
/// descriptions (`origin`, `radius`, `damage`, `delay` in ms) in map order. Defaults
/// follow the legacy `G_Spawn` rules: radius falls back to `dmg + 100`, damage is at least 1.
fn map_explosives(entities: &[Dynamic], target: &str) -> rhai::Array {
    let mut blasts = rhai::Array::new();
    for (lump_index, entity) in entities.iter().enumerate() {
        let Some(entity) = entity.read_lock::<Map>() else {
            continue;
        };
        let text = |key: &str| entity.get(key).and_then(|v| v.clone().into_string().ok());
        let (Some(name), Some(class)) = (text("targetname"), text("classname")) else {
            continue;
        };
        if name != target {
            continue;
        }
        let mut damage = field_number(&entity, "dmg", 0.0);
        let mut radius = field_number(&entity, "radius", 0.0);
        if radius <= 0.0 {
            radius = damage + 100.0;
        }
        let delay = field_number(&entity, "delay", 0.0);
        damage = damage.max(1.0);
        let class_lower = class.to_ascii_lowercase();
        let origin = match class_lower.as_str() {
            "target_explosion" => entity
                .get("origin")
                .and_then(|v| v.clone().into_array().ok()),
            "func_explosive" => entity
                .get("bounds")
                .and_then(|v| v.clone().try_cast::<Map>())
                .and_then(|b| {
                    let mins = b.get("mins")?.clone().into_array().ok()?;
                    let maxs = b.get("maxs")?.clone().into_array().ok()?;
                    let centre = |i: usize| -> Option<Dynamic> {
                        let (lo, hi) =
                            (mins.get(i)?.as_float().ok()?, maxs.get(i)?.as_float().ok()?);
                        Some(Dynamic::from_float((lo + hi) * 0.5))
                    };
                    Some(vec![centre(0)?, centre(1)?, centre(2)?])
                }),
            _ => None,
        };
        let Some(origin) = origin else { continue };
        let mut blast = Map::new();
        blast.insert("origin".into(), Dynamic::from(origin));
        blast.insert("radius".into(), Dynamic::from_float(radius));
        blast.insert("damage".into(), Dynamic::from_float(damage));
        blast.insert(
            "delay".into(),
            Dynamic::from((delay * 1000.0).round() as i64),
        );
        if class_lower == "func_explosive" {
            blast.insert("mover".into(), Dynamic::from(lump_index as i64));
        }
        blasts.push(Dynamic::from(blast));
    }
    blasts
}

pub(super) fn register_api(engine: &mut Engine) {
    engine.register_fn("explosives", |g: &mut Game, target: &str| {
        map_explosives(&g.core().entities, target)
    });
    engine.register_type_with_name::<Game>("Game");
    engine.register_fn("now", |g: &mut Game| g.core().now_ms() as i64);
    engine.register_fn("rand", |g: &mut Game, count: i64| -> ScriptResult<i64> {
        if count <= 0 {
            return Err("rand needs a positive count".into());
        }
        Ok(g.core().sim.map_mut().script_rng_below(count as usize) as i64)
    });
    engine.register_fn("entities", |g: &mut Game| g.core().entities.clone());
    engine.register_fn(
        "set_world_model",
        |g: &mut Game,
         id: i64,
         model: &str,
         origin: rhai::Array,
         yaw: Dynamic|
         -> ScriptResult<()> {
            let id = u32::try_from(id).map_err(|_| "world model id must be non-negative")?;
            if model.is_empty() {
                return Err("world model path must not be empty".into());
            }
            g.core().sim.set_dynamic_model(
                id,
                Some((
                    to_vec3(&origin)?,
                    number(&yaw)?,
                    vec![qf_content::assets::EntityModelReference {
                        model: model.to_owned(),
                        attach_to_tag: None,
                        animated: false,
                    }],
                )),
            );
            Ok(())
        },
    );
    engine.register_fn(
        "clear_world_model",
        |g: &mut Game, id: i64| -> ScriptResult<()> {
            let id = u32::try_from(id).map_err(|_| "world model id must be non-negative")?;
            g.core().sim.set_dynamic_model(id, None);
            Ok(())
        },
    );
    engine.register_fn(
        "spawn_enemy",
        |g: &mut Game,
         id: i64,
         origin: rhai::Array,
         yaw: Dynamic,
         health: Dynamic|
         -> ScriptResult<()> {
            let id = enemy_id(id)?;
            let origin = to_vec3(&origin)?;
            let yaw = number(&yaw)?;
            let health = positive_number(&health, "enemy health")?;
            g.core()
                .sim
                .map_mut()
                .set_enemy_at(id, origin, yaw, health)
                .then_some(())
                .ok_or_else(|| "invalid static enemy specification".into())
        },
    );
    engine.register_fn(
        "spawn_enemy_with_model",
        |g: &mut Game,
         id: i64,
         model: &str,
         skin: &str,
         origin: rhai::Array,
         yaw: Dynamic,
         health: Dynamic|
         -> ScriptResult<()> {
            let id = enemy_id(id)?;
            let model = model.trim();
            if model.is_empty() {
                return Err("enemy model path must not be empty".into());
            }
            let skin = skin.trim();
            let skin = (!skin.is_empty()).then(|| skin.to_owned());
            let origin = to_vec3(&origin)?;
            let yaw = number(&yaw)?;
            let health = positive_number(&health, "enemy health")?;
            g.core()
                .sim
                .map_mut()
                .set_enemy_with_model(
                    id,
                    origin,
                    yaw,
                    health,
                    qf_content::assets::EntityModelReference {
                        model: model.to_owned(),
                        attach_to_tag: None,
                        animated: false,
                    },
                    skin,
                )
                .then_some(())
                .ok_or_else(|| "invalid static enemy specification".into())
        },
    );
    engine.register_fn("clear_enemy", |g: &mut Game, id: i64| -> ScriptResult<()> {
        let id = enemy_id(id)?;
        if !enemy_exists(g, id) {
            return Err(format!("no such enemy {id}").into());
        }
        g.core().sim.map_mut().clear_enemy(id);
        Ok(())
    });
    engine.register_fn(
        "set_enemy_visible",
        |g: &mut Game, id: i64, visible: bool| -> ScriptResult<()> {
            let id = enemy_id(id)?;
            if !enemy_exists(g, id) {
                return Err(format!("no such enemy {id}").into());
            }
            g.core().sim.map_mut().set_enemy_visible(id, visible);
            Ok(())
        },
    );
    engine.register_fn(
        "enemy_health",
        |g: &mut Game, id: i64| -> ScriptResult<f64> {
            let id = enemy_id(id)?;
            if !enemy_exists(g, id) {
                return Err(format!("no such enemy {id}").into());
            }
            g.core()
                .sim
                .map_mut()
                .enemy_health(id)
                .map(f64::from)
                .ok_or_else(|| format!("no such enemy {id}").into())
        },
    );
    engine.register_fn(
        "enemy_alive",
        |g: &mut Game, id: i64| -> ScriptResult<bool> {
            let id = enemy_id(id)?;
            if !enemy_exists(g, id) {
                return Err(format!("no such enemy {id}").into());
            }
            Ok(g.core().sim.map_mut().enemy_alive(id))
        },
    );
    engine.register_fn(
        "apply_enemy_damage",
        |g: &mut Game, id: i64, amount: Dynamic| -> ScriptResult<bool> {
            let id = enemy_id(id)?;
            let amount = positive_number(&amount, "enemy damage")?;
            if !enemy_exists(g, id) {
                return Err(format!("no such enemy {id}").into());
            }
            if !g.core().sim.map_mut().enemy_alive(id) {
                return Ok(false);
            }
            let mut core = g.core();
            match core.sim.map_mut().apply_enemy_damage(id, amount) {
                Some(remaining) => {
                    core.pending_enemy_damage.push((id, -1, amount, remaining));
                    Ok(true)
                }
                None => Ok(false),
            }
        },
    );
    engine.register_fn(
        "trace",
        |g: &mut Game,
         start: rhai::Array,
         end: rhai::Array,
         mins: rhai::Array,
         maxs: rhai::Array|
         -> ScriptResult<Map> {
            let trace = g.core().trace(
                to_vec3(&start)?,
                to_vec3(&mins)?,
                to_vec3(&maxs)?,
                to_vec3(&end)?,
            );
            let mut map = Map::new();
            map.insert(
                "fraction".into(),
                Dynamic::from_float(f64::from(trace.fraction)),
            );
            map.insert("end".into(), Dynamic::from(from_vec3(trace.end_position)));
            map.insert(
                "normal".into(),
                Dynamic::from(from_vec3(trace.plane_normal)),
            );
            map.insert("start_solid".into(), Dynamic::from(trace.start_solid));
            Ok(map)
        },
    );
    engine.register_fn(
        "radius_damage",
        |g: &mut Game,
         origin: rhai::Array,
         radius: f64,
         damage: f64,
         falloff: bool|
         -> ScriptResult<rhai::Array> {
            let origin = to_vec3(&origin)?;
            let core = g.core();
            let world = core.world.clone();
            let models = core.models.clone();
            let hits = core
                .sim
                .radius_damage(&*world, &*models, origin, radius, damage, falloff);
            Ok(hits
                .into_iter()
                .map(|(victim, amount)| {
                    let mut hit = Map::new();
                    hit.insert("victim".into(), Dynamic::from(victim as i64));
                    hit.insert("amount".into(), Dynamic::from_float(amount));
                    Dynamic::from(hit)
                })
                .collect())
        },
    );
    engine.register_fn(
        "los",
        |g: &mut Game, from: rhai::Array, to: rhai::Array| -> ScriptResult<bool> {
            let trace = g
                .core()
                .trace(to_vec3(&from)?, Vec3::ZERO, Vec3::ZERO, to_vec3(&to)?);
            Ok(trace.fraction >= 1.0)
        },
    );
    engine.register_fn(
        "use_entity",
        |g: &mut Game, index: i64| -> ScriptResult<bool> {
            let mut core = g.core();
            let (index, now) = (entity_index(index)?, core.now_ms() as i64);
            let fired = core.sim.map_mut().activate(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn(
        "fire_targets",
        |g: &mut Game, index: i64| -> ScriptResult<bool> {
            let mut core = g.core();
            let (index, now) = (entity_index(index)?, core.now_ms() as i64);
            let fired = core.sim.map_mut().use_targets_of(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn("reset_explosives", |g: &mut Game| {
        g.core().sim.map_mut().reset_explosives();
    });
    engine.register_fn(
        "destroy_explosive",
        |g: &mut Game, index: i64| -> ScriptResult<bool> {
            let mut core = g.core();
            let index = entity_index(index)?;
            let destroyed = core.sim.map_mut().destroy_explosive(index);
            core.forward_map_events();
            Ok(destroyed)
        },
    );
    engine.register_fn(
        "in_world",
        |g: &mut Game, point: rhai::Array| -> ScriptResult<bool> {
            Ok(g.core().world_bounds.contains(to_vec3(&point)?))
        },
    );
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
            let mut core = g.core();
            let died = core
                .sim
                .apply_player_damage(slot, amount)
                .ok_or_else(|| format!("no such player {id}"))?;
            if died && let Some(request) = core.active_damage {
                core.sim_events.push(qf_sim::sim::SimEvent::Killed {
                    victim: slot,
                    attacker: request.attacker,
                    cause: request.cause,
                });
            }
            Ok(died)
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
    engine.register_fn("set_movement_locked", |g: &mut Game, locked: bool| {
        g.core().sim.map_mut().set_movement_locked(locked);
    });
    engine.register_fn("emit", |g: &mut Game, kind: &str, data: Map| {
        let fields = data
            .iter()
            .filter_map(|(key, value)| Some((key.to_string(), value_from_dynamic(value)?)))
            .collect();
        g.core().events.push(GameEvent {
            kind: kind.to_owned(),
            fields,
        });
    });
    engine.register_fn(
        "to_num",
        |text: &str, default: Dynamic| -> ScriptResult<f64> {
            let default = number(&default)?;
            Ok(text
                .trim()
                .parse::<f64>()
                .ok()
                .filter(|v| v.is_finite())
                .unwrap_or(f64::from(default)))
        },
    );
    engine.register_fn(
        "vadd",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? + to_vec3(&b)?))
        },
    );
    engine.register_fn(
        "vsub",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? - to_vec3(&b)?))
        },
    );
    engine.register_fn(
        "vscale",
        |a: rhai::Array, s: Dynamic| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? * number(&s)?))
        },
    );
    engine.register_fn(
        "vdot",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<f64> {
            Ok(f64::from(to_vec3(&a)?.dot(to_vec3(&b)?)))
        },
    );
    engine.register_fn("vlen", |a: rhai::Array| -> ScriptResult<f64> {
        Ok(f64::from(to_vec3(&a)?.length()))
    });
    engine.register_fn(
        "vdist",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<f64> {
            Ok(f64::from(to_vec3(&a)?.distance(to_vec3(&b)?)))
        },
    );
}
