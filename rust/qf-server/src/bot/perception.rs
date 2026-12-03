use std::collections::BTreeMap;

use qf_math::Vec3;
use qf_protocol::NetGameEvent;
use qf_sim::sound::{SoundEvent, SoundName, SoundPosition};

use crate::gametype::ScriptValue;

const MAX_ITEMS: usize = 128;
const MAX_MAP_FIELDS: usize = 128;
const MAX_STRING_BYTES: usize = 1024;
const MAX_COORDINATE: f64 = 1_000_000.0;

/// Validates and projects host-provided values onto the bot's public observation ABI.
/// The provider must supply publication-frozen observations; enemy LOS filtering belongs
/// to the engine adapter, never to the script host.
pub(super) fn sanitize_result(
    method: &str,
    args: &[ScriptValue],
    value: ScriptValue,
) -> Result<ScriptValue, String> {
    match method {
        "slot" => int_in(value, 0, 63, "slot"),
        "team" => int_in(value, 0, 2, "team"),
        "alive" | "can_shoot" | "is_ready" | "can_ready" | "los" => bool_value(value, method),
        "origin" | "velocity" => vector_value(value, method),
        "view_angles" => {
            let result = vector_value(value, method)?;
            let ScriptValue::Array(angles) = &result else {
                unreachable!();
            };
            let pitch = number(&angles[0], "pitch")?;
            if !(-90.0..=90.0).contains(&pitch) {
                return Err("view pitch is outside [-90, 90]".into());
            }
            Ok(result)
        }
        "health" | "armor" => number_value(value, 0.0, 10_000.0, method),
        "now" => int_in(value, 0, i64::MAX, "now"),
        "rand" => {
            let limit = match args {
                [ScriptValue::Int(limit)] if *limit > 0 => *limit,
                _ => return Err("rand requires a positive integer limit".into()),
            };
            let result = int_in(value, 0, limit - 1, "rand result")?;
            Ok(result)
        }
        "inventory" => generic_array(value, "inventory"),
        "team_counts" => team_counts(value),
        "teammates" | "visible_enemies" => player_array(value, method),
        "visible_pickups" => marker_array(value, method, MarkerKind::Pickup),
        "visible_projectiles" => marker_array(value, method, MarkerKind::Projectile),
        "objectives" => marker_array(value, method, MarkerKind::Objective),
        "hud" => map_value(value, "hud"),
        "trace" => trace_map(value),
        "set_move" | "set_angles" | "set_fire" | "select_weapon" | "command" => {
            if matches!(value, ScriptValue::Unit) {
                Ok(ScriptValue::Unit)
            } else {
                Err(format!("{method} must return unit"))
            }
        }
        _ => Err(format!("unknown bot API method `{method}`")),
    }
}

fn int_in(value: ScriptValue, min: i64, max: i64, name: &str) -> Result<ScriptValue, String> {
    match value {
        ScriptValue::Int(value) if (min..=max).contains(&value) => Ok(ScriptValue::Int(value)),
        _ => Err(format!("{name} must be an integer in {min}..={max}")),
    }
}

fn bool_value(value: ScriptValue, name: &str) -> Result<ScriptValue, String> {
    match value {
        ScriptValue::Bool(value) => Ok(ScriptValue::Bool(value)),
        _ => Err(format!("{name} must be a boolean")),
    }
}

fn number(value: &ScriptValue, name: &str) -> Result<f64, String> {
    let number = match value {
        ScriptValue::Float(value) => *value,
        ScriptValue::Int(value) => *value as f64,
        _ => return Err(format!("{name} must be numeric")),
    };
    if !number.is_finite() || number.abs() > MAX_COORDINATE {
        return Err(format!("{name} must be finite and bounded"));
    }
    Ok(number)
}

fn number_value(value: ScriptValue, min: f64, max: f64, name: &str) -> Result<ScriptValue, String> {
    let number = number(&value, name)?;
    if !(min..=max).contains(&number) {
        return Err(format!("{name} is outside its allowed range"));
    }
    Ok(ScriptValue::Float(number))
}

fn vector_value(value: ScriptValue, name: &str) -> Result<ScriptValue, String> {
    let ScriptValue::Array(values) = value else {
        return Err(format!("{name} must be a three-component vector"));
    };
    if values.len() != 3 {
        return Err(format!("{name} must be a three-component vector"));
    }
    let values = values
        .iter()
        .map(|value| number(value, name).map(ScriptValue::Float))
        .collect::<Result<Vec<_>, _>>()?;
    Ok(ScriptValue::Array(values))
}

fn generic_array(value: ScriptValue, name: &str) -> Result<ScriptValue, String> {
    let ScriptValue::Array(values) = value else {
        return Err(format!("{name} must be an array"));
    };
    if values.len() > MAX_ITEMS {
        return Err(format!("{name} contains too many entries"));
    }
    Ok(ScriptValue::Array(
        values
            .into_iter()
            .map(|value| sanitize_generic(value, 0))
            .collect::<Result<Vec<_>, _>>()?,
    ))
}

fn map_value(value: ScriptValue, name: &str) -> Result<ScriptValue, String> {
    let ScriptValue::Map(values) = value else {
        return Err(format!("{name} must be a map"));
    };
    sanitize_map(values, 0)
}

fn sanitize_generic(value: ScriptValue, depth: usize) -> Result<ScriptValue, String> {
    if depth > 4 {
        return Err("observation nesting is too deep".into());
    }
    match value {
        ScriptValue::Unit => Ok(ScriptValue::Unit),
        ScriptValue::Bool(value) => Ok(ScriptValue::Bool(value)),
        ScriptValue::Int(value) => Ok(ScriptValue::Int(value)),
        ScriptValue::Float(value) if value.is_finite() && value.abs() <= MAX_COORDINATE => {
            Ok(ScriptValue::Float(value))
        }
        ScriptValue::Float(_) => {
            Err("observation contains a non-finite or unbounded number".into())
        }
        ScriptValue::String(value)
            if value.len() <= MAX_STRING_BYTES && !value.chars().any(char::is_control) =>
        {
            Ok(ScriptValue::String(value))
        }
        ScriptValue::String(_) => Err("observation contains an invalid or oversized string".into()),
        ScriptValue::Array(values) if values.len() <= MAX_ITEMS => Ok(ScriptValue::Array(
            values
                .into_iter()
                .map(|value| sanitize_generic(value, depth + 1))
                .collect::<Result<Vec<_>, _>>()?,
        )),
        ScriptValue::Array(_) => Err("observation array is too large".into()),
        ScriptValue::Map(values) => sanitize_map(values, depth + 1),
    }
}

fn sanitize_map(
    values: BTreeMap<String, ScriptValue>,
    depth: usize,
) -> Result<ScriptValue, String> {
    if values.len() > MAX_MAP_FIELDS || depth > 4 {
        return Err("observation map is too large or deeply nested".into());
    }
    let mut result = BTreeMap::new();
    for (key, value) in values {
        if key.is_empty() || key.len() > 64 || key.chars().any(char::is_control) {
            return Err("observation contains an invalid map key".into());
        }
        result.insert(key, sanitize_generic(value, depth)?);
    }
    Ok(ScriptValue::Map(result))
}

fn team_counts(value: ScriptValue) -> Result<ScriptValue, String> {
    let ScriptValue::Map(values) = value else {
        return Err("team_counts must return a map".into());
    };
    if values.len() > 3 {
        return Err("team_counts contains too many entries".into());
    }
    let mut result = BTreeMap::new();
    for (team, count) in values {
        if !matches!(
            team.as_str(),
            "alpha" | "beta" | "spectator" | "spectators" | "0" | "1" | "2"
        ) {
            return Err("team_counts contains an unknown team".into());
        }
        let ScriptValue::Int(count) = count else {
            return Err("team_counts values must be integers".into());
        };
        if !(0..=64).contains(&count) {
            return Err("team_counts values must be in 0..=64".into());
        }
        result.insert(team, ScriptValue::Int(count));
    }
    Ok(ScriptValue::Map(result))
}

fn player_array(value: ScriptValue, name: &str) -> Result<ScriptValue, String> {
    let ScriptValue::Array(players) = value else {
        return Err(format!("{name} must return an array"));
    };
    if players.len() > MAX_ITEMS {
        return Err(format!("{name} contains too many entries"));
    }
    players
        .into_iter()
        .map(player_map)
        .collect::<Result<Vec<_>, _>>()
        .map(ScriptValue::Array)
}

fn player_map(value: ScriptValue) -> Result<ScriptValue, String> {
    let ScriptValue::Map(mut fields) = value else {
        return Err("observed player must be a map".into());
    };
    let id = take_int(&mut fields, "id", 0, 63)?;
    let team = take_int(&mut fields, "team", 0, 2)?;
    let alive = take_bool(&mut fields, "alive")?;
    let origin = take_vector(&mut fields, "origin")?;
    let velocity = take_vector(&mut fields, "velocity")?;
    let mut result = BTreeMap::new();
    result.insert("id".into(), ScriptValue::Int(id));
    result.insert("team".into(), ScriptValue::Int(team));
    result.insert("alive".into(), ScriptValue::Bool(alive));
    result.insert("origin".into(), origin);
    result.insert("velocity".into(), velocity);
    Ok(ScriptValue::Map(result))
}

#[derive(Clone, Copy)]
enum MarkerKind {
    Pickup,
    Projectile,
    Objective,
}

fn marker_array(value: ScriptValue, name: &str, kind: MarkerKind) -> Result<ScriptValue, String> {
    let ScriptValue::Array(markers) = value else {
        return Err(format!("{name} must return an array"));
    };
    if markers.len() > MAX_ITEMS {
        return Err(format!("{name} contains too many entries"));
    }
    markers
        .into_iter()
        .map(|marker| marker_map(marker, kind))
        .collect::<Result<Vec<_>, _>>()
        .map(ScriptValue::Array)
}

fn marker_map(value: ScriptValue, kind: MarkerKind) -> Result<ScriptValue, String> {
    let ScriptValue::Map(mut fields) = value else {
        return Err("observation marker must be a map".into());
    };
    let mut result = BTreeMap::new();
    let marker_kind = take_string(&mut fields, "kind", 64)?;
    result.insert("kind".into(), ScriptValue::String(marker_kind));
    if matches!(kind, MarkerKind::Objective | MarkerKind::Pickup) {
        if let Some(label) = fields.remove("label") {
            let label = string_value(label, "label", 128)?;
            result.insert("label".into(), ScriptValue::String(label));
        } else if matches!(kind, MarkerKind::Objective) {
            return Err("objective marker lacks label".into());
        }
    }
    result.insert("origin".into(), take_vector(&mut fields, "origin")?);
    if matches!(kind, MarkerKind::Projectile) {
        result.insert("velocity".into(), take_vector(&mut fields, "velocity")?);
    }
    Ok(ScriptValue::Map(result))
}

fn trace_map(value: ScriptValue) -> Result<ScriptValue, String> {
    let ScriptValue::Map(mut fields) = value else {
        return Err("trace must return a map".into());
    };
    let fraction = fields
        .remove("fraction")
        .ok_or_else(|| "trace result lacks fraction".to_owned())?;
    let fraction = number_value(fraction, 0.0, 1.0, "trace fraction")?;
    let end = take_vector(&mut fields, "end")?;
    let normal = take_vector(&mut fields, "normal")?;
    let start_solid = take_bool(&mut fields, "start_solid")?;
    let mut result = BTreeMap::new();
    result.insert("fraction".into(), fraction);
    result.insert("end".into(), end);
    result.insert("normal".into(), normal);
    result.insert("start_solid".into(), ScriptValue::Bool(start_solid));
    Ok(ScriptValue::Map(result))
}

fn take_int(
    fields: &mut BTreeMap<String, ScriptValue>,
    key: &str,
    min: i64,
    max: i64,
) -> Result<i64, String> {
    let value = fields
        .remove(key)
        .ok_or_else(|| format!("observation lacks {key}"))?;
    match int_in(value, min, max, key)? {
        ScriptValue::Int(value) => Ok(value),
        _ => unreachable!(),
    }
}

fn take_bool(fields: &mut BTreeMap<String, ScriptValue>, key: &str) -> Result<bool, String> {
    let value = fields
        .remove(key)
        .ok_or_else(|| format!("observation lacks {key}"))?;
    match bool_value(value, key)? {
        ScriptValue::Bool(value) => Ok(value),
        _ => unreachable!(),
    }
}

fn take_vector(
    fields: &mut BTreeMap<String, ScriptValue>,
    key: &str,
) -> Result<ScriptValue, String> {
    let value = fields
        .remove(key)
        .ok_or_else(|| format!("observation lacks {key}"))?;
    vector_value(value, key)
}

fn take_string(
    fields: &mut BTreeMap<String, ScriptValue>,
    key: &str,
    max_bytes: usize,
) -> Result<String, String> {
    let value = fields
        .remove(key)
        .ok_or_else(|| format!("observation lacks {key}"))?;
    string_value(value, key, max_bytes)
}

fn string_value(value: ScriptValue, name: &str, max_bytes: usize) -> Result<String, String> {
    match value {
        ScriptValue::String(value)
            if !value.is_empty()
                && value.len() <= max_bytes
                && !value.chars().any(char::is_control) =>
        {
            Ok(value)
        }
        _ => Err(format!("{name} must be a non-empty bounded string")),
    }
}

pub(super) fn listener_origin(value: ScriptValue) -> Option<Vec3> {
    let ScriptValue::Array(values) = value else {
        return None;
    };
    if values.len() != 3 {
        return None;
    }
    let x = number(&values[0], "listener origin").ok()? as f32;
    let y = number(&values[1], "listener origin").ok()? as f32;
    let z = number(&values[2], "listener origin").ok()? as f32;
    let origin = Vec3::new(x, y, z);
    origin.is_finite().then_some(origin)
}
/// Reduces sound events to coarse, source-anonymous cues. Exact asset names, owners,
/// entity IDs, and sub-cell positions are intentionally not exposed to bot scripts.
pub(super) fn audible_cue(event: &NetGameEvent, listener: Vec3) -> Option<ScriptValue> {
    let NetGameEvent::Sound(sound) = event else {
        return None;
    };
    let (name, position, volume) = match sound {
        SoundEvent::Play {
            sound,
            position,
            volume,
            ..
        }
        | SoundEvent::LoopStart {
            sound,
            position,
            volume,
            ..
        } => (sound, position, *volume),
        SoundEvent::LoopStop { .. } => return None,
    };
    let SoundPosition::World {
        origin,
        attenuation,
    } = position
    else {
        return None;
    };
    if !origin.is_finite()
        || origin.x.abs() > MAX_COORDINATE as f32
        || origin.y.abs() > MAX_COORDINATE as f32
        || origin.z.abs() > MAX_COORDINATE as f32
        || !volume.is_finite()
        || volume < 0.25
        || !attenuation.is_finite()
        || !(0.0..=2.5).contains(attenuation)
    {
        return None;
    }
    let distance_squared = (*origin - listener).length_squared();
    let audible_range =
        (1024.0 / f64::from((*attenuation).max(0.5))) * f64::from(volume.clamp(0.0, 1.0));
    if f64::from(distance_squared) > audible_range * audible_range {
        return None;
    }
    let category = match name {
        SoundName::Player(_) => "movement",
        SoundName::Path(path) => classify_sound(path),
    };
    let quantize = |value: f32| (value / 256.0).round() * 256.0;
    let mut cue = BTreeMap::new();
    cue.insert("kind".into(), ScriptValue::String("audible".into()));
    cue.insert("category".into(), ScriptValue::String(category.into()));
    cue.insert(
        "origin".into(),
        ScriptValue::Array(
            [origin.x, origin.y, origin.z]
                .into_iter()
                .map(|value| ScriptValue::Float(f64::from(quantize(value))))
                .collect(),
        ),
    );
    Some(ScriptValue::Map(cue))
}

fn classify_sound(path: &str) -> &'static str {
    let path = path.to_ascii_lowercase();
    if path.contains("weapon") || path.contains("rocket") || path.contains("grenade") {
        "weapon"
    } else if path.contains("pickup") || path.contains("item") {
        "pickup"
    } else if path.contains("jump") || path.contains("fall") || path.contains("dash") {
        "movement"
    } else {
        "world"
    }
}
