use std::collections::BTreeMap;

use qf_content::bsp::{Model, entities::Entity};
use qf_math::{Bounds, Vec3};

use super::{ScriptValue, api::vec3_value};

#[derive(Clone, Debug)]
pub struct Entry {
    /// Original entity-lump position; query result ordering follows this index.
    pub index: usize,
    /// Ordered original properties, including duplicate keys.
    pub properties: Vec<(String, String)>,
    pub origin: Option<Vec3>,
    pub angles: Option<Vec3>,
    /// BSP model bounds are already expressed in world coordinates.
    pub world_bounds: Option<Bounds>,
    property_lookup: BTreeMap<String, String>,
    classname_lower: Option<String>,
}

impl Entry {
    pub fn property(&self, key: &str) -> Option<&str> {
        self.property_lookup.get(key).map(String::as_str)
    }

    pub fn classname(&self) -> Option<&str> {
        self.property("classname")
    }

    pub fn targetname(&self) -> Option<&str> {
        self.property("targetname")
    }

    pub fn script_value(&self) -> ScriptValue {
        let mut values = BTreeMap::new();
        values.insert("index".into(), ScriptValue::Int(self.index as i64));
        for (key, value) in &self.property_lookup {
            let value = match key.as_str() {
                "origin" => self
                    .origin
                    .map(vec3_value)
                    .unwrap_or_else(|| ScriptValue::String(value.clone())),
                "angles" => self
                    .angles
                    .map(vec3_value)
                    .unwrap_or_else(|| ScriptValue::String(value.clone())),
                _ => ScriptValue::String(value.clone()),
            };
            values.insert(key.clone(), value);
        }
        if let Some(bounds) = self.world_bounds {
            let mut corners = BTreeMap::new();
            corners.insert("mins".into(), vec3_value(bounds.mins));
            corners.insert("maxs".into(), vec3_value(bounds.maxs));
            values.insert("bounds".into(), ScriptValue::Map(corners));
        }
        ScriptValue::Map(values)
    }
}

pub(crate) struct Impl {
    entries: Vec<Entry>,
    by_classname: BTreeMap<String, Vec<usize>>,
    by_targetname: BTreeMap<String, Vec<usize>>,
}

impl Impl {
    pub(crate) fn new(entities: &[Entity], models: &[Model]) -> Self {
        let mut entries = Vec::with_capacity(entities.len());
        let mut by_classname: BTreeMap<String, Vec<usize>> = BTreeMap::new();
        let mut by_targetname: BTreeMap<String, Vec<usize>> = BTreeMap::new();

        for (index, entity) in entities.iter().enumerate() {
            let mut property_lookup = BTreeMap::new();
            for (key, value) in &entity.properties {
                property_lookup.insert(key.clone(), value.clone());
            }
            let classname_lower = property_lookup
                .get("classname")
                .map(|value| value.to_ascii_lowercase());
            let targetname_lower = property_lookup
                .get("targetname")
                .map(|value| value.to_ascii_lowercase());
            if let Some(classname) = &classname_lower {
                by_classname
                    .entry(classname.clone())
                    .or_default()
                    .push(index);
            }
            if let Some(targetname) = &targetname_lower {
                by_targetname
                    .entry(targetname.clone())
                    .or_default()
                    .push(index);
            }
            let origin = property_lookup
                .get("origin")
                .and_then(|value| Vec3::parse(value));
            let angles = property_lookup
                .get("angles")
                .and_then(|value| Vec3::parse(value));
            let world_bounds = property_lookup
                .get("model")
                .and_then(|model| model.strip_prefix('*'))
                .and_then(|model| model.parse::<usize>().ok())
                .and_then(|model| models.get(model))
                .map(|model| Bounds {
                    mins: Vec3::from_array(model.mins),
                    maxs: Vec3::from_array(model.maxs),
                });
            entries.push(Entry {
                index,
                properties: entity.properties.clone(),
                origin,
                angles,
                world_bounds,
                property_lookup,
                classname_lower,
            });
        }

        Self {
            entries,
            by_classname,
            by_targetname,
        }
    }

    pub(crate) fn entries(&self) -> &[Entry] {
        &self.entries
    }

    pub(crate) fn get(&self, index: usize) -> Option<&Entry> {
        self.entries.get(index)
    }

    pub(crate) fn by_classname(&self, classname: &str) -> Vec<usize> {
        self.by_classname
            .get(&classname.to_ascii_lowercase())
            .cloned()
            .unwrap_or_default()
    }

    pub(crate) fn by_targetname(&self, targetname: &str) -> Vec<usize> {
        self.by_targetname
            .get(&targetname.to_ascii_lowercase())
            .cloned()
            .unwrap_or_default()
    }

    pub(crate) fn explosives(&self, target: &str) -> Vec<ScriptValue> {
        self.by_targetname(target)
            .into_iter()
            .filter_map(|index| {
                let entry = self.get(index)?;
                let classname = entry.classname_lower.as_deref()?;
                let origin = match classname {
                    "target_explosion" => entry.origin?,
                    "func_explosive" => entry.world_bounds?.center(),
                    _ => return None,
                };
                let damage = number_property(entry, "dmg", 0.0).max(1.0);
                let mut radius = number_property(entry, "radius", 0.0);
                if radius <= 0.0 {
                    radius = (damage + 100.0).min(super::api::MAX_NUMBER);
                }
                let delay_ms = (number_property(entry, "delay", 0.0) * 1000.0)
                    .round()
                    .clamp(0.0, 1_000_000_000.0) as i64;
                let mut blast = BTreeMap::new();
                blast.insert("origin".into(), vec3_value(origin));
                blast.insert("radius".into(), ScriptValue::Float(radius));
                blast.insert("damage".into(), ScriptValue::Float(damage));
                blast.insert("delay".into(), ScriptValue::Int(delay_ms));
                if classname == "func_explosive" {
                    blast.insert("mover".into(), ScriptValue::Int(index as i64));
                }
                Some(ScriptValue::Map(blast))
            })
            .collect()
    }
}

impl super::EntityCatalog {
    pub fn new(entities: &[Entity], models: &[Model]) -> Self {
        Self {
            inner: Impl::new(entities, models),
        }
    }

    pub fn entries(&self) -> &[Entry] {
        self.inner.entries()
    }

    pub fn len(&self) -> usize {
        self.inner.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.inner.entries.is_empty()
    }

    pub fn get(&self, index: usize) -> Option<&Entry> {
        self.inner.get(index)
    }

    pub fn by_classname(&self, classname: &str) -> Vec<usize> {
        self.inner.by_classname(classname)
    }

    pub fn by_targetname(&self, targetname: &str) -> Vec<usize> {
        self.inner.by_targetname(targetname)
    }

    pub fn explosives(&self, target: &str) -> Vec<ScriptValue> {
        self.inner.explosives(target)
    }

    pub(crate) fn is_static_objective_origin(&self, origin: Vec3) -> bool {
        self.inner.entries().iter().any(|entry| {
            let static_origins = [
                entry.origin,
                entry.world_bounds.map(|bounds| bounds.center()),
            ];
            static_origins.iter().flatten().any(|static_origin| {
                let delta = origin - *static_origin;
                if delta.length_squared() <= 1.0 {
                    return true;
                }
                let horizontal_squared = delta[0] * delta[0] + delta[1] * delta[1];
                horizontal_squared <= 1.0
                    && origin[2] >= static_origin[2] - 540.0
                    && origin[2] <= static_origin[2] + 32.0
            })
        })
    }
}

fn number_property(entry: &Entry, key: &str, default: f64) -> f64 {
    entry
        .property(key)
        .and_then(|value| value.trim().parse::<f64>().ok())
        .filter(|value| value.is_finite() && value.abs() <= super::api::MAX_NUMBER)
        .unwrap_or(default)
}
