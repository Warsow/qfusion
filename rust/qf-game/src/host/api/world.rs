use qf_math::Vec3;
use rhai::{Dynamic, Engine, Map};

use super::{ScriptResult, entity_index, from_vec3, number, to_vec3};
use crate::host::event::{GameEvent, value_from_dynamic};
use crate::host::handles::{EntHandle, Game};

pub(super) fn register_world_api(engine: &mut Engine) {
    engine.register_fn("explosives", |g: &mut Game, target: &str| {
        g.core().catalog.map_explosives(target)
    });

    engine.register_fn("now", |g: &mut Game| g.core().now_ms() as i64);
    engine.register_fn("rand", |g: &mut Game, count: i64| -> ScriptResult<i64> {
        if count <= 0 {
            return Err("rand needs a positive count".into());
        }
        Ok(g.core().sim.map_mut().script_rng_below(count as usize) as i64)
    });
    engine.register_fn("entities", |g: &mut Game| g.core().catalog.entities());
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
            let mut core = g.core();
            let world = core.world.clone();
            let models = core.models.clone();
            let hits = core
                .sim
                .radius_damage(&*world, &*models, origin, radius, damage, falloff);
            core.pending_blast_damage
                .extend(hits.iter().map(|&(victim, amount)| (victim, amount as f32)));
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
        "entity",
        |g: &mut Game, index: i64| -> ScriptResult<EntHandle> {
            let index = usize::try_from(index).map_err(|_| format!("no such entity {index}"))?;
            if index >= g.core().catalog.len() {
                return Err(format!("no such entity {index}").into());
            }
            Ok(EntHandle(index))
        },
    );
    engine.register_fn("entity_count", |g: &mut Game| g.core().catalog.len() as i64);
    engine.register_fn("entities_by_classname", |g: &mut Game, classname: &str| {
        g.core()
            .catalog
            .by_classname(classname)
            .into_iter()
            .map(EntHandle)
            .map(Dynamic::from)
            .collect::<rhai::Array>()
    });
    engine.register_fn(
        "entities_by_targetname",
        |g: &mut Game, targetname: &str| {
            g.core()
                .catalog
                .by_targetname(targetname)
                .into_iter()
                .map(EntHandle)
                .map(Dynamic::from)
                .collect::<rhai::Array>()
        },
    );
    engine.register_fn(
        "use_entity",
        |g: &mut Game, entity: EntHandle| -> ScriptResult<bool> {
            let index = g.entity_index(entity)?;
            let mut core = g.core();
            let now = core.now_ms() as i64;
            let fired = core.sim.map_mut().activate(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn(
        "fire_targets",
        |g: &mut Game, entity: EntHandle| -> ScriptResult<bool> {
            let index = g.entity_index(entity)?;
            let mut core = g.core();
            let now = core.now_ms() as i64;
            let fired = core.sim.map_mut().use_targets_of(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn(
        "destroy_explosive",
        |g: &mut Game, entity: EntHandle| -> ScriptResult<bool> {
            let index = g.entity_index(entity)?;
            let mut core = g.core();
            let destroyed = core.sim.map_mut().destroy_explosive(index);
            core.forward_map_events();
            Ok(destroyed)
        },
    );
}
