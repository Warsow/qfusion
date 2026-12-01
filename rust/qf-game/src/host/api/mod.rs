use qf_math::Vec3;
use rhai::{Dynamic, Engine, EvalAltResult};

use super::handles::Game;

pub(super) mod bomb;
pub(super) mod enemies;
pub(super) mod math;
pub(super) mod players;
pub(super) mod world;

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

pub(super) fn from_vec3(vector: Vec3) -> rhai::Array {
    vector
        .to_array()
        .iter()
        .map(|c| Dynamic::from_float(f64::from(*c)))
        .collect()
}
pub(super) fn register_api(engine: &mut Engine) {
    engine.register_type_with_name::<Game>("Game");
    super::handles::register_handles(engine);
    world::register_world_api(engine);
    bomb::register_bomb_api(engine);
    players::register_player_api(engine);
    enemies::register_enemy_api(engine);
    math::register_math_api(engine);
}
