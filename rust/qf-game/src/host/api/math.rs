use rhai::{Dynamic, Engine};

use super::{ScriptResult, from_vec3, number, to_vec3};

pub(super) fn register_math_api(engine: &mut Engine) {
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
