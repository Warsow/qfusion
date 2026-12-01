use std::collections::BTreeMap;

use qf_content::bsp::Model;
use qf_content::bsp::entities::Entity;
use qf_math::{Bounds, Vec3};
use rhai::{Dynamic, Map};

pub(super) struct CatalogEntry {
    pub(super) index: usize,
    pub(super) classname_lower: Option<String>,
    pub(super) origin: Option<Vec3>,
    pub(super) angles: Option<Vec3>,
    pub(super) bounds: Option<Bounds>,
    pub(super) properties: BTreeMap<String, String>,
    pub(super) rhai_map: Map,
}

impl CatalogEntry {
    pub(super) fn property(&self, key: &str) -> Option<&str> {
        self.properties.get(key).map(String::as_str)
    }

    pub(super) fn rhai_property(&self, key: &str) -> Dynamic {
        self.rhai_map.get(key).cloned().unwrap_or(Dynamic::UNIT)
    }
}

pub(super) struct EntityCatalog {
    entries: Vec<CatalogEntry>,
    by_classname: BTreeMap<String, Vec<usize>>,
    by_targetname: BTreeMap<String, Vec<usize>>,
    legacy_entities: rhai::Array,
}

impl EntityCatalog {
    pub(super) fn new(entities: &[Entity], models: &[Model]) -> Self {
        let mut entries = Vec::with_capacity(entities.len());
        let mut by_classname: BTreeMap<String, Vec<usize>> = BTreeMap::new();
        let mut by_targetname: BTreeMap<String, Vec<usize>> = BTreeMap::new();
        let mut legacy_entities = rhai::Array::with_capacity(entities.len());

        for (index, entity) in entities.iter().enumerate() {
            let properties: BTreeMap<_, _> = entity
                .properties
                .iter()
                .map(|(key, value)| (key.clone(), value.clone()))
                .collect();
            let classname_lower = properties
                .get("classname")
                .map(|value| value.to_ascii_lowercase());
            let targetname_lower = properties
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
            let origin = properties
                .get("origin")
                .and_then(|value| Vec3::parse(value));
            let angles = properties
                .get("angles")
                .and_then(|value| Vec3::parse(value));
            let bounds = properties
                .get("model")
                .and_then(|model| model.strip_prefix('*'))
                .and_then(|model| model.parse::<usize>().ok())
                .and_then(|model| models.get(model))
                .map(|model| Bounds {
                    mins: Vec3::from_array(model.mins),
                    maxs: Vec3::from_array(model.maxs),
                });
            let rhai_map = export_entity(entity, models);
            legacy_entities.push(Dynamic::from(rhai_map.clone()));
            entries.push(CatalogEntry {
                index,
                classname_lower,
                origin,
                angles,
                bounds,
                properties,
                rhai_map,
            });
        }

        Self {
            entries,
            by_classname,
            by_targetname,
            legacy_entities,
        }
    }

    pub(super) fn len(&self) -> usize {
        self.entries.len()
    }

    pub(super) fn get(&self, index: usize) -> Option<&CatalogEntry> {
        self.entries.get(index)
    }

    pub(super) fn entities(&self) -> rhai::Array {
        self.legacy_entities.clone()
    }

    pub(super) fn by_classname(&self, classname: &str) -> Vec<usize> {
        self.by_classname
            .get(&classname.to_ascii_lowercase())
            .cloned()
            .unwrap_or_default()
    }

    pub(super) fn by_targetname(&self, targetname: &str) -> Vec<usize> {
        self.by_targetname
            .get(&targetname.to_ascii_lowercase())
            .cloned()
            .unwrap_or_default()
    }

    pub(super) fn map_explosives(&self, target: &str) -> rhai::Array {
        self.by_targetname
            .get(&target.to_ascii_lowercase())
            .into_iter()
            .flatten()
            .filter_map(|&lump_index| {
                let entry = &self.entries[lump_index];
                if entry.property("targetname") != Some(target) {
                    return None;
                }
                let class = entry.classname_lower.as_deref()?;
                let mut damage = number_property(entry, "dmg", 0.0);
                let mut radius = number_property(entry, "radius", 0.0);
                if radius <= 0.0 {
                    radius = damage + 100.0;
                }
                let delay = number_property(entry, "delay", 0.0);
                damage = damage.max(1.0);
                let origin = match class {
                    "target_explosion" => entry.origin?,
                    "func_explosive" => entry.bounds?.center(),
                    _ => return None,
                };
                let mut blast = Map::new();
                blast.insert("origin".into(), Dynamic::from(vector(origin)));
                blast.insert("radius".into(), Dynamic::from_float(radius));
                blast.insert("damage".into(), Dynamic::from_float(damage));
                blast.insert(
                    "delay".into(),
                    Dynamic::from((delay * 1000.0).round() as i64),
                );
                if class == "func_explosive" {
                    blast.insert("mover".into(), Dynamic::from(lump_index as i64));
                }
                Some(Dynamic::from(blast))
            })
            .collect()
    }
}

fn number_property(entry: &CatalogEntry, key: &str, default: f64) -> f64 {
    entry
        .property(key)
        .and_then(|value| value.trim().parse::<f64>().ok())
        .filter(|value| value.is_finite())
        .unwrap_or(default)
}

fn vector(value: Vec3) -> rhai::Array {
    value
        .to_array()
        .iter()
        .map(|component| Dynamic::from_float(f64::from(*component)))
        .collect()
}

pub(super) fn export_entity(entity: &Entity, models: &[Model]) -> Map {
    let mut map = Map::new();
    for (key, value) in &entity.properties {
        let parsed = match key.as_str() {
            "origin" | "angles" => Vec3::parse(value).map(|v| Dynamic::from(vector(v))),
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
            Dynamic::from(vector(Vec3::from_array(model.mins))),
        );
        bounds.insert(
            "maxs".into(),
            Dynamic::from(vector(Vec3::from_array(model.maxs))),
        );
        map.insert("bounds".into(), Dynamic::from(bounds));
    }
    map
}
