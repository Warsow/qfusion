//! Entity-classname to stock MD3 model placement mappings.
//!
//! These helpers translate Warsow-style entity data into
//! [`crate::assets::EntityModelReference`]
//! values. They do not read or validate assets in the VFS; callers use the returned
//! model paths for loading and attachment.

use super::paths::models;
use super::{EntityModelReference, paths};
use crate::bsp::entities::Entity;

fn item(model: impl Into<String>) -> EntityModelReference {
    EntityModelReference {
        model: model.into(),
        attach_to_tag: None,
        animated: true,
    }
}

fn stationary(model: impl Into<String>) -> EntityModelReference {
    EntityModelReference {
        model: model.into(),
        attach_to_tag: None,
        animated: false,
    }
}

/// Maps a lowercased entity classname to stock MD3 model references.
///
/// Weapon classnames select a primary weapon model and, for Gunblade, Instagun,
/// and Shockwave, an attached barrel model with `tag_barrel`. Ammo classnames
/// map known weak/legacy ammo prefixes to the ammo box; unknown ammo classnames
/// return no models. Armor and health classnames use their size/tier aliases,
/// and the function includes legacy Quake-style powerup, flag, ammo, and capture
/// names.
///
/// The returned models are VFS-style paths, with `animated: true` for ordinary
/// pickup/weapon placements and `animated: false` for fixed stock placements
/// such as flag bases and capture indicators.
pub fn models_for_classname(classname: &str) -> Vec<EntityModelReference> {
    let classname = classname.to_ascii_lowercase();
    if let Some(weapon) = classname.strip_prefix("weapon_")
        && let Some(directory) = weapon_dir(weapon)
    {
        let primary = paths::weapon_model(directory);
        let mut result = vec![item(primary.clone())];
        if let Some(barrel) = weapon_barrel_model(directory) {
            result.push(EntityModelReference {
                model: barrel.into(),
                attach_to_tag: Some((primary, "tag_barrel")),
                animated: true,
            });
        }
        return result;
    }
    if let Some(weapon) = classname.strip_prefix("ammo_") {
        if weapon_dir(weapon.trim_end_matches("_weak")).is_some() || is_legacy_ammo_suffix(weapon) {
            return vec![item(models::AMMO_BOX)];
        }
        return Vec::new();
    }
    if let Some(tier) = classname.strip_prefix("item_armor_")
        && let Some(tier) = armor_tier(tier)
    {
        return vec![item(paths::armor_model(tier))];
    }
    if let Some(size) = classname.strip_prefix("item_health_") {
        return if matches!(size, "small" | "medium" | "large" | "mega" | "ultra") {
            vec![item(paths::health_model(size))]
        } else {
            Vec::new()
        };
    }
    match classname.as_str() {
        "item_health" => vec![item(paths::health_model("medium"))],
        "item_armor1" => vec![item(paths::armor_model("ga"))],
        "item_armor2" | "item_power_screen" => vec![item(paths::armor_model("ya"))],
        "item_armorinv" | "item_power_shield" => vec![item(paths::armor_model("ra"))],
        "item_ammopack"
        | "item_ammopack_weak"
        | "item_ammopack_strong"
        | "item_pack"
        | "item_bandolier" => vec![item(models::AMMO_PACK)],
        "item_shells" | "item_spikes" | "item_rockets" | "item_cells" | "item_weapon" => {
            vec![item(models::AMMO_BOX)]
        }
        "item_quad" | "item_artifact_super_damage" => {
            vec![item(models::QUAD), item(models::QUAD_LIGHT)]
        }
        "item_warshell"
        | "item_enviro"
        | "item_artifact_invulnerability"
        | "item_artifact_envirosuit" => {
            vec![item(models::WARSHELL_BELT), item(models::WARSHELL_SPHERE)]
        }
        "item_regen" => vec![item(models::REGEN)],
        "team_ctf_alphaflag" | "team_ctf_betaflag" | "team_ctf_redflag" | "team_ctf_blueflag"
        | "item_flag_team1" | "item_flag_team2" => vec![
            stationary(models::FLAG_BASE),
            EntityModelReference {
                model: models::FLAG.into(),
                attach_to_tag: Some((models::FLAG_BASE.into(), "tag_flag1")),
                animated: false,
            },
        ],
        "misc_capture_area_indicator" | "capture_area_indicator" => {
            vec![stationary(models::CAPTURE_INDICATOR)]
        }
        _ => Vec::new(),
    }
}

/// Maps a BSP entity to stock and explicitly supplied MD3 model references.
///
/// A `capture_area_indicator` entity uses `arealetter` for `a` through `d`;
/// other or missing letters fall back to the generic capture indicator.
/// `item_health` with spawnflags bit 2 set uses the mega model, otherwise
/// medium health. All other classnames use [`models_for_classname`].
///
/// If the classname mapping is empty, an explicit `model` ending in `.md3` is
/// accepted when it is not a BSP inline-model reference (`*name`). An explicit
/// `model2` is always accepted independently and must also end in `.md3`.
/// Explicit paths are normalized to `/`, stripped of leading `/`, and lowercased.
///
/// # Example
/// ```rust
/// use qf_content::assets::{entity_models, paths};
/// use qf_content::bsp::entities::Entity;
///
/// let entity = Entity {
///     properties: vec![
///         ("classname".into(), "capture_area_indicator".into()),
///         ("arealetter".into(), "b".into()),
///     ],
/// };
/// let models = entity_models::models_for_entity(&entity);
/// assert_eq!(models[0].model, paths::capture_model("b"));
/// assert!(!models[0].animated);
/// ```
pub fn models_for_entity(entity: &Entity) -> Vec<EntityModelReference> {
    let classname = entity.get("classname").unwrap_or("");
    let lower = classname.to_ascii_lowercase();
    let mut result = if lower == "capture_area_indicator" {
        let model = match entity
            .get("arealetter")
            .map(|value| value.trim().to_ascii_lowercase())
            .as_deref()
        {
            Some(letter @ ("a" | "b" | "c" | "d")) => paths::capture_model(letter),
            _ => models::CAPTURE_INDICATOR.into(),
        };
        vec![stationary(model)]
    } else if lower == "item_health" {
        let flags = entity
            .get("spawnflags")
            .and_then(|value| value.trim().parse::<u32>().ok())
            .unwrap_or(0);
        let size = if flags & 2 != 0 { "mega" } else { "medium" };
        vec![item(paths::health_model(size))]
    } else {
        models_for_classname(classname)
    };

    if result.is_empty()
        && let Some(path) = explicit_md3(entity.get("model"))
    {
        result.push(stationary(path));
    }
    if let Some(path) = explicit_md3(entity.get("model2")) {
        result.push(stationary(path));
    }
    result
}

fn explicit_md3(value: Option<&str>) -> Option<String> {
    let trimmed = value?.trim();
    if trimmed.is_empty() || trimmed.starts_with('*') {
        return None;
    }
    let normalized = trimmed.replace('\\', "/");
    let normalized = normalized.trim_start_matches('/');
    normalized
        .to_ascii_lowercase()
        .ends_with(".md3")
        .then(|| normalized.to_string())
}

fn weapon_dir(weapon: &str) -> Option<&'static str> {
    Some(match weapon {
        "rocketlauncher" => "rlauncher",
        "grenadelauncher" => "glauncher",
        "riotgun" | "shotgun" | "supershotgun" => "riotgun",
        "plasmagun" | "nailgun" | "supernailgun" | "hyperblaster" | "bfg" => "plasmagun",
        "machinegun" | "chaingun" | "hmg" => "machinegun",
        "lasergun" | "lightning" => "lasergun",
        "electrobolt" | "railgun" => "electrobolt",
        "gunblade" | "gauntlet" => "gunblade",
        "instagun" => "instagun",
        "shockwave" => "shockwave",
        _ => return None,
    })
}

fn weapon_barrel_model(directory: &str) -> Option<&'static str> {
    match directory {
        "gunblade" => Some(models::WEAPON_GUNBLADE_BARREL),
        "instagun" => Some(models::WEAPON_INSTAGUN_BARREL),
        "shockwave" => Some(models::WEAPON_SHOCKWAVE_BARREL),
        _ => None,
    }
}

fn is_legacy_ammo_suffix(suffix: &str) -> bool {
    matches!(
        suffix,
        "shells"
            | "bullets"
            | "grenades"
            | "rockets"
            | "cells"
            | "slugs"
            | "lightning"
            | "instas"
            | "bfg"
            | "hmg"
    )
}

fn armor_tier(tier: &str) -> Option<&'static str> {
    match tier {
        "ga" | "jacket" => Some("ga"),
        "ya" | "combat" => Some("ya"),
        "ra" | "body" => Some("ra"),
        "shard" => Some("shard"),
        _ => None,
    }
}
