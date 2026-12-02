use std::collections::BTreeMap;
use std::fmt;

use qf_math::Vec3;
use qf_sim::value::Value;
use rhai::{Dynamic, ImmutableString};

use super::api::to_vec3;

/// Error returned when a gametype script cannot compile or execute.
///
/// The host wraps Rhai compile, hook, operation-budget, and registered API failures in
/// this enum. The contained message describes the failing script or host operation.
#[derive(Debug)]
pub enum GameError {
    /// A script compile, hook, operation-budget, or Rhai API error.
    ///
    /// The contained string is human-readable text from Rhai or the host wrapper.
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
    /// Script- or host-defined event category, such as `spawn`, `use`, or `script_fault`.
    pub kind: String,
    /// Named typed fields attached to the event.
    ///
    /// Conversion from Rhai supports integers, floats, booleans, strings, and
    /// three-component arrays/vectors; unsupported dynamic values are omitted.
    pub fields: BTreeMap<String, Value>,
}

impl GameEvent {
    /// Return an integer field if the field exists and contains [`qf_sim::value::Value::Int`].
    pub fn int(&self, key: &str) -> Option<i64> {
        match self.fields.get(key)? {
            Value::Int(value) => Some(*value),
            _ => None,
        }
    }

    /// Return a text field if the field exists and contains [`qf_sim::value::Value::Str`].
    pub fn text(&self, key: &str) -> Option<&str> {
        match self.fields.get(key)? {
            Value::Str(value) => Some(value),
            _ => None,
        }
    }

    /// Return a floating-point field.
    ///
    /// Integer fields are converted to `f64`; boolean, text, and vector fields return
    /// `None`.
    pub fn float(&self, key: &str) -> Option<f64> {
        match self.fields.get(key)? {
            Value::Float(value) => Some(*value),
            Value::Int(value) => Some(*value as f64),
            _ => None,
        }
    }

    /// Return a three-component vector field if it contains [`qf_sim::value::Value::Vec3`].
    pub fn vec3(&self, key: &str) -> Option<Vec3> {
        match self.fields.get(key)? {
            Value::Vec3(value) => Some(*value),
            _ => None,
        }
    }
}
