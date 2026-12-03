use std::collections::BTreeMap;

use qf_math::Vec3;
use qf_protocol::{GametypeOptionDef, OptionChoice, OptionKind};
use qf_sim::value::Value;
use rhai::{Dynamic, Map};

use super::{ObjectiveMarker, ScriptValue};
use crate::{ServerError, ServerResult};

pub(crate) const MAX_VALUE_DEPTH: usize = 32;
pub(crate) const MAX_VALUE_NODES: usize = 16_384;
pub(crate) const MAX_STRING_BYTES: usize = 64 * 1024;
pub(crate) const MAX_NUMBER: f64 = 1.0e9;

fn invalid(message: impl Into<String>) -> ServerError {
    ServerError::new(message)
}

fn bounded_number(value: f64) -> ServerResult<f64> {
    if !value.is_finite() || value.abs() > MAX_NUMBER {
        return Err(invalid("script number is non-finite or out of bounds"));
    }
    Ok(value)
}

pub(crate) fn script_value_to_dynamic(value: &ScriptValue) -> ServerResult<Dynamic> {
    let mut budget = MAX_VALUE_NODES;
    to_dynamic(value, 0, &mut budget)
}

fn to_dynamic(value: &ScriptValue, depth: usize, budget: &mut usize) -> ServerResult<Dynamic> {
    if depth > MAX_VALUE_DEPTH || *budget == 0 {
        return Err(invalid("script value exceeds nesting or size limit"));
    }
    *budget -= 1;
    Ok(match value {
        ScriptValue::Unit => Dynamic::UNIT,
        ScriptValue::Bool(value) => Dynamic::from(*value),
        ScriptValue::Int(value) => Dynamic::from(*value),
        ScriptValue::Float(value) => Dynamic::from_float(bounded_number(*value)?),
        ScriptValue::String(value) => {
            check_string(value)?;
            Dynamic::from(value.clone())
        }
        ScriptValue::Array(values) => {
            let mut array = rhai::Array::with_capacity(values.len());
            for value in values {
                array.push(to_dynamic(value, depth + 1, budget)?);
            }
            Dynamic::from(array)
        }
        ScriptValue::Map(values) => {
            let mut map = Map::new();
            for (key, value) in values {
                check_string(key)?;
                map.insert(key.as_str().into(), to_dynamic(value, depth + 1, budget)?);
            }
            Dynamic::from(map)
        }
    })
}

pub(crate) fn dynamic_to_script_value(value: &Dynamic) -> ServerResult<ScriptValue> {
    let mut budget = MAX_VALUE_NODES;
    from_dynamic(value, 0, &mut budget)
}

fn from_dynamic(value: &Dynamic, depth: usize, budget: &mut usize) -> ServerResult<ScriptValue> {
    if depth > MAX_VALUE_DEPTH || *budget == 0 {
        return Err(invalid("script value exceeds nesting or size limit"));
    }
    *budget -= 1;
    if value.is_unit() {
        return Ok(ScriptValue::Unit);
    }
    if value.is::<bool>() {
        return Ok(ScriptValue::Bool(value.clone_cast::<bool>()));
    }
    if value.is::<i64>() {
        return Ok(ScriptValue::Int(value.clone_cast::<i64>()));
    }
    if value.is::<f64>() {
        return Ok(ScriptValue::Float(bounded_number(
            value.clone_cast::<f64>(),
        )?));
    }
    if value.is::<rhai::ImmutableString>() {
        let text = value.clone_cast::<rhai::ImmutableString>().to_string();
        check_string(&text)?;
        return Ok(ScriptValue::String(text));
    }
    if value.is::<String>() {
        let text = value.clone_cast::<String>();
        check_string(&text)?;
        return Ok(ScriptValue::String(text));
    }
    if let Some(array) = value.clone().try_cast::<rhai::Array>() {
        let mut values = Vec::with_capacity(array.len());
        for value in &array {
            values.push(from_dynamic(value, depth + 1, budget)?);
        }
        return Ok(ScriptValue::Array(values));
    }
    if let Some(map) = value.clone().try_cast::<Map>() {
        let mut values = BTreeMap::new();
        for (key, value) in map {
            let key = key.to_string();
            check_string(&key)?;
            values.insert(key, from_dynamic(&value, depth + 1, budget)?);
        }
        return Ok(ScriptValue::Map(values));
    }
    Err(invalid(format!(
        "unsupported Rhai value type `{}`",
        value.type_name()
    )))
}

fn check_string(value: &str) -> ServerResult<()> {
    if value.len() > MAX_STRING_BYTES {
        return Err(invalid("script string exceeds size limit"));
    }
    Ok(())
}

pub(crate) fn string(value: &ScriptValue, field: &str) -> ServerResult<String> {
    match value {
        ScriptValue::String(value) => {
            check_string(value)?;
            Ok(value.clone())
        }
        _ => Err(invalid(format!("expected string for `{field}`"))),
    }
}

pub(crate) fn int(value: &ScriptValue, field: &str) -> ServerResult<i64> {
    match value {
        ScriptValue::Int(value) => Ok(*value),
        _ => Err(invalid(format!("expected integer for `{field}`"))),
    }
}

pub(crate) fn number(value: &ScriptValue, field: &str) -> ServerResult<f64> {
    match value {
        ScriptValue::Int(value) => bounded_number(*value as f64),
        ScriptValue::Float(value) => bounded_number(*value),
        _ => Err(invalid(format!("expected number for `{field}`"))),
    }
}

pub(crate) fn boolean(value: &ScriptValue, field: &str) -> ServerResult<bool> {
    match value {
        ScriptValue::Bool(value) => Ok(*value),
        _ => Err(invalid(format!("expected boolean for `{field}`"))),
    }
}

pub(crate) fn vector(value: &ScriptValue, field: &str) -> ServerResult<Vec3> {
    let ScriptValue::Array(values) = value else {
        return Err(invalid(format!("expected vector for `{field}`")));
    };
    if values.len() != 3 {
        return Err(invalid(format!("expected three components for `{field}`")));
    }
    let mut components = [0.0_f32; 3];
    for (index, value) in values.iter().enumerate() {
        let value = number(value, field)?;
        let value = value as f32;
        if !value.is_finite() {
            return Err(invalid(format!("vector `{field}` is out of bounds")));
        }
        components[index] = value;
    }
    Ok(Vec3::from_array(components))
}

fn map<'a>(value: &'a ScriptValue, field: &str) -> ServerResult<&'a BTreeMap<String, ScriptValue>> {
    match value {
        ScriptValue::Map(value) => Ok(value),
        _ => Err(invalid(format!("expected map for `{field}`"))),
    }
}

fn required<'a>(
    values: &'a BTreeMap<String, ScriptValue>,
    key: &str,
) -> ServerResult<&'a ScriptValue> {
    values
        .get(key)
        .ok_or_else(|| invalid(format!("missing `{key}` in gametype result")))
}

pub(crate) fn spawn_filter(value: &ScriptValue) -> ServerResult<qf_sim::entities::MapSpawnFilter> {
    let values = map(value, "spawn_filter")?;
    let mode_tag = string(required(values, "mode_tag")?, "mode_tag")?;
    if mode_tag.is_empty() || mode_tag.len() > 64 {
        return Err(invalid("spawn_filter mode_tag must contain 1..=64 bytes"));
    }
    let team_based = boolean(required(values, "team_based")?, "team_based")?;
    let spawn_pickups = boolean(required(values, "spawn_pickups")?, "spawn_pickups")?;
    let max_players_in_team = i32::try_from(int(
        required(values, "max_players_in_team")?,
        "max_players_in_team",
    )?)
    .map_err(|_| invalid("max_players_in_team is out of range"))?;
    if max_players_in_team < 0 {
        return Err(invalid("max_players_in_team cannot be negative"));
    }
    Ok(qf_sim::entities::MapSpawnFilter {
        mode_tag,
        team_based,
        spawn_pickups,
        max_players_in_team,
    })
}

pub(crate) fn options_schema(value: &ScriptValue) -> ServerResult<Vec<GametypeOptionDef>> {
    let ScriptValue::Array(entries) = value else {
        return Err(invalid("options_schema must return an array"));
    };
    if entries.len() > 256 {
        return Err(invalid("options_schema exceeds 256 definitions"));
    }
    let mut output = Vec::with_capacity(entries.len());
    let mut ids = std::collections::BTreeSet::new();
    for entry in entries {
        let entry = map(entry, "option definition")?;
        let id = string(required(entry, "id")?, "id")?;
        let label = string(required(entry, "label")?, "label")?;
        let command = string(required(entry, "command")?, "command")?;
        if id.is_empty() || !ids.insert(id.clone()) {
            return Err(invalid("option ids must be non-empty and unique"));
        }
        let kind_name = string(required(entry, "kind")?, "kind")?;
        let choices_value = required(entry, "choices")?;
        let ScriptValue::Array(choices) = choices_value else {
            return Err(invalid("option choices must be an array"));
        };
        if choices.len() > 256 {
            return Err(invalid("option choices exceed 256 entries"));
        }
        let mut converted_choices = Vec::with_capacity(choices.len());
        for choice in choices {
            let choice = map(choice, "option choice")?;
            converted_choices.push(OptionChoice {
                value: string(required(choice, "value")?, "choice value")?,
                label: string(required(choice, "label")?, "choice label")?,
            });
        }
        let kind = match kind_name.as_str() {
            "toggle" => OptionKind::Toggle,
            "single" => OptionKind::SingleSelect,
            "multi" => {
                let count = u8::try_from(int(required(entry, "count")?, "count")?)
                    .map_err(|_| invalid("multi option count is out of range"))?;
                if count == 0 {
                    return Err(invalid("multi option count must be positive"));
                }
                OptionKind::MultiSelect { count }
            }
            _ => return Err(invalid(format!("unknown option kind `{kind_name}`"))),
        };
        if matches!(kind, OptionKind::Toggle) && !converted_choices.is_empty() {
            return Err(invalid("toggle options cannot have choices"));
        }
        if matches!(
            kind,
            OptionKind::SingleSelect | OptionKind::MultiSelect { .. }
        ) && converted_choices.is_empty()
        {
            return Err(invalid("selection options must have at least one choice"));
        }
        output.push(GametypeOptionDef {
            id,
            label,
            command,
            kind,
            choices: converted_choices,
        });
    }
    Ok(output)
}

pub(crate) fn option_values(value: &ScriptValue) -> ServerResult<Vec<(String, String)>> {
    let values = map(value, "option_values")?;
    if values.len() > 256 {
        return Err(invalid("option_values exceeds 256 entries"));
    }
    values
        .iter()
        .map(|(key, value)| Ok((key.clone(), string(value, key)?)))
        .collect()
}

pub(crate) fn hud_values(value: &ScriptValue) -> ServerResult<BTreeMap<String, Value>> {
    let values = map(value, "hud")?;
    if values.len() > 256 {
        return Err(invalid("hud exceeds 256 values"));
    }
    values
        .iter()
        .map(|(key, value)| {
            let converted = match value.clone() {
                ScriptValue::Bool(value) => Value::Bool(value),
                ScriptValue::Int(value) => Value::Int(value),
                ScriptValue::Float(value) => Value::Float(bounded_number(value)?),
                ScriptValue::String(value) => {
                    check_string(&value)?;
                    Value::Str(value)
                }
                ScriptValue::Array(_) => Value::Vec3(vector(value, key)?),
                ScriptValue::Map(_) | ScriptValue::Unit => {
                    return Err(invalid(format!("unsupported HUD value for `{key}`")));
                }
            };
            Ok((key.clone(), converted))
        })
        .collect()
}

pub(crate) fn objectives(value: &ScriptValue) -> ServerResult<Vec<ObjectiveMarker>> {
    let ScriptValue::Array(entries) = value else {
        return Err(invalid("public_objectives must return an array"));
    };
    if entries.len() > 256 {
        return Err(invalid("public_objectives exceeds 256 markers"));
    }
    entries
        .iter()
        .map(|entry| {
            let entry = map(entry, "objective")?;
            Ok(ObjectiveMarker {
                kind: string(required(entry, "kind")?, "kind")?,
                label: string(required(entry, "label")?, "label")?,
                origin: vector(required(entry, "origin")?, "origin")?,
            })
        })
        .collect()
}

pub(crate) fn damage_cause_name(cause: qf_sim::combat::player::DamageCause) -> &'static str {
    use qf_sim::combat::player::DamageCause;
    match cause {
        DamageCause::Weapon => "weapon",
        DamageCause::Blast => "blast",
        DamageCause::Trigger => "trigger",
        DamageCause::Crush => "crush",
        DamageCause::Telefrag => "telefrag",
        DamageCause::World => "world",
    }
}

pub(crate) fn vec3_value(value: Vec3) -> ScriptValue {
    ScriptValue::Array(
        value
            .to_array()
            .into_iter()
            .map(|component| ScriptValue::Float(f64::from(component)))
            .collect(),
    )
}
