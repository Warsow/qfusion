use rhai::{Dynamic, Engine};

use super::{ScriptResult, enemy_exists, enemy_id, number, positive_number, to_vec3};
use crate::host::handles::Game;

pub(super) fn register_enemy_api(engine: &mut Engine) {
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
}
