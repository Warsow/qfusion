use std::collections::BTreeMap;
use std::fmt;

use qf_math::Vec3;
use qf_sim::value::Value;
use rhai::{Dynamic, ImmutableString};

use super::api::to_vec3;

#[derive(Debug)]
pub enum GameError {
    Script(String),
}

impl fmt::Display for GameError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::Script(message) = self;
        write!(f, "gametype script error: {message}")
    }
}

impl std::error::Error for GameError {}

pub(super) fn value_from_dynamic(value: &Dynamic) -> Option<Value> {
    if let Ok(int) = value.as_int() {
        Some(Value::Int(int))
    } else if let Ok(float) = value.as_float() {
        Some(Value::Float(float))
    } else if let Ok(flag) = value.as_bool() {
        Some(Value::Bool(flag))
    } else if let Some(text) = value.clone().try_cast::<ImmutableString>() {
        Some(Value::Str(text.to_string()))
    } else {
        value
            .clone()
            .try_cast::<rhai::Array>()
            .and_then(|array| to_vec3(&array).ok())
            .map(Value::Vec3)
    }
}

/// Something the script reported to the outside world (client, tests, server).
#[derive(Clone, Debug, PartialEq)]
pub struct GameEvent {
    pub kind: String,
    pub fields: BTreeMap<String, Value>,
}

impl GameEvent {
    pub fn int(&self, key: &str) -> Option<i64> {
        match self.fields.get(key)? {
            Value::Int(value) => Some(*value),
            _ => None,
        }
    }

    pub fn text(&self, key: &str) -> Option<&str> {
        match self.fields.get(key)? {
            Value::Str(value) => Some(value),
            _ => None,
        }
    }

    pub fn float(&self, key: &str) -> Option<f64> {
        match self.fields.get(key)? {
            Value::Float(value) => Some(*value),
            Value::Int(value) => Some(*value as f64),
            _ => None,
        }
    }

    pub fn vec3(&self, key: &str) -> Option<Vec3> {
        match self.fields.get(key)? {
            Value::Vec3(value) => Some(*value),
            _ => None,
        }
    }
}
