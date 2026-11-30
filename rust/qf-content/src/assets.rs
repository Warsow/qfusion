//! Shared, CPU-side asset discovery and loading.
//!
//! GPU resources intentionally remain owned by renderers. This manager centralizes
//! source precedence, stock paths, parsed content, and cacheable load failures.

use std::collections::HashMap;
use std::fmt;
use std::path::Path;
use std::sync::{Arc, Mutex};

use crate::image::{Rgba8Image, load_image, load_mip_chain};
use crate::md3::{self, Md3Model};
use crate::shader::{Shader, ShaderLib};
use crate::vfs::{Vfs, VfsError};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum AssetKind {
    Model,
    Shader,
    Sound,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct AssetReference {
    pub kind: AssetKind,
    pub path: String,
    pub optional: bool,
}

impl AssetReference {
    pub fn required(kind: AssetKind, path: impl Into<String>) -> Self {
        Self {
            kind,
            path: path.into(),
            optional: false,
        }
    }

    pub fn optional(kind: AssetKind, path: impl Into<String>) -> Self {
        Self {
            kind,
            path: path.into(),
            optional: true,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EntityModelReference {
    pub model: String,
    pub attach_to_tag: Option<(String, &'static str)>,
    pub animated: bool,
}

pub fn stock_asset_references() -> Vec<AssetReference> {
    let mut references = Vec::new();
    let models = [
        paths::models::BOMB,
        paths::models::BOMB_ACTIVE,
        paths::models::PROJECTILE_GUNBLADE,
        paths::models::PROJECTILE_GRENADE,
        paths::models::PROJECTILE_ROCKET,
        paths::models::PROJECTILE_PLASMA,
        paths::models::HIT_BULLET,
        paths::models::HIT_GUNBLADE,
        paths::models::HIT_PLASMA,
        paths::models::HIT_LASER,
        paths::models::HIT_ELECTROBOLT,
        paths::models::HIT_INSTAGUN,
    ];
    references.extend(
        models
            .into_iter()
            .map(|path| AssetReference::required(AssetKind::Model, path)),
    );
    references.push(AssetReference::optional(
        AssetKind::Model,
        paths::models::PROJECTILE_SHOCKWAVE,
    ));
    references.extend(
        [
            paths::shaders::ROCKET_EXPLOSION,
            paths::shaders::EXPLOSION_RING,
            paths::shaders::SMOKE_PUFF,
            paths::shaders::ROCKET_SMOKE,
            paths::shaders::ROCKET_FIRE,
            paths::shaders::GRENADE_SMOKE,
            paths::shaders::FLARE,
            paths::shaders::BEAM_RING,
            paths::shaders::BULLET_TRACER,
            paths::shaders::LASER_BEAM,
            paths::shaders::ELECTRO_BEAM,
            paths::shaders::INSTA_BEAM,
        ]
        .into_iter()
        .map(|path| AssetReference::required(AssetKind::Shader, path)),
    );
    references.extend(
        paths::sounds::BUILTIN
            .into_iter()
            .map(|path| AssetReference::required(AssetKind::Sound, path)),
    );
    for variants in [
        paths::sounds::GUNBLADE_HIT.as_slice(),
        paths::sounds::BULLET_RICOCHET.as_slice(),
        paths::sounds::GRENADE_BOUNCE.as_slice(),
        paths::sounds::GRENADE_EXPLOSION.as_slice(),
        paths::sounds::PLASMA_FIRE.as_slice(),
        paths::sounds::LASERGUN_HIT.as_slice(),
        paths::sounds::WEAPON_HIT.as_slice(),
    ] {
        references.extend(
            variants
                .iter()
                .copied()
                .map(|path| AssetReference::required(AssetKind::Sound, path)),
        );
    }
    for file in [
        "jump_1", "jump_2", "dash_1", "dash_2", "wj_1", "wj_2", "fall_0", "fall_1", "fall_2",
    ] {
        references.push(AssetReference::required(
            AssetKind::Sound,
            paths::player_sound("padpork", file),
        ));
    }
    references.sort();
    references.dedup();
    references
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AssetError {
    NotFound(String),
    Image(String),
    Model(String),
}

impl fmt::Display for AssetError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotFound(name) => write!(f, "{name}: asset not found"),
            Self::Image(error) => write!(f, "image load failed: {error}"),
            Self::Model(error) => write!(f, "model load failed: {error}"),
        }
    }
}

impl std::error::Error for AssetError {}

#[derive(Default)]
pub struct AssetManager {
    vfs: Vfs,
    shaders: ShaderLib,
    images: Mutex<HashMap<String, Result<Arc<Rgba8Image>, AssetError>>>,
    mip_chains: Mutex<HashMap<String, Result<Arc<[Rgba8Image]>, AssetError>>>,
    models: Mutex<HashMap<String, Result<Arc<Md3Model>, AssetError>>>,
}

impl AssetManager {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn mount_pk3(&mut self, path: &Path) -> Result<usize, VfsError> {
        let result = self.vfs.mount_pk3(path);
        if result.is_ok() {
            self.invalidate_loaded_content();
        }
        result
    }

    pub fn mount_pk3_dir(&mut self, path: &Path) -> Result<usize, VfsError> {
        let result = self.vfs.mount_pk3_dir(path);
        self.invalidate_loaded_content();
        result
    }

    pub fn mount_dir(&mut self, path: &Path) {
        self.vfs.mount_dir(path);
        self.invalidate_loaded_content();
    }

    /// Loads all mounted shader scripts. Call this after the final content mount.
    pub fn load_shaders(&mut self) -> usize {
        self.shaders = ShaderLib::new();
        self.shaders.load_vfs(&self.vfs)
    }

    pub fn shader_warnings(&self) -> &[String] {
        &self.shaders.warnings
    }

    pub fn shader(&self, name: &str) -> Option<&crate::shader::Shader> {
        self.shaders.get(name)
    }

    pub fn load_hud(&self, name: &str) -> Result<crate::hud::HudProgram, crate::hud::HudError> {
        crate::hud::load_hud_script(&self.vfs, name)
    }

    pub fn list_huds(&self) -> Vec<String> {
        crate::hud::list_hud_scripts(&self.vfs)
    }

    pub fn has_image(&self, name: &str) -> bool {
        crate::image::find_image(&self.vfs, name).is_some()
            || crate::image::builtin_image(name).is_some()
            || self.shader(name).is_some()
    }

    pub fn resolve_shader(&self, name: &str) -> Shader {
        self.shaders.resolve(name)
    }

    pub fn exists(&self, name: &str) -> bool {
        self.vfs.exists(name)
    }

    pub fn read(&self, name: &str) -> Result<Vec<u8>, VfsError> {
        self.vfs.read(name)
    }

    pub fn list(&self, prefix: &str) -> Vec<String> {
        self.vfs.list(prefix)
    }

    pub fn image(&self, name: &str) -> Result<Arc<Rgba8Image>, AssetError> {
        let key = normalize_key(name);
        let mut cache = self.images.lock().expect("asset image cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                load_image(&self.vfs, name)
                    .map(Arc::new)
                    .map_err(image_error)
            })
            .clone()
    }

    pub fn mip_chain(&self, name: &str) -> Result<Arc<[Rgba8Image]>, AssetError> {
        let key = normalize_key(name);
        let mut cache = self.mip_chains.lock().expect("asset mip cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                load_mip_chain(&self.vfs, name)
                    .map(Arc::from)
                    .map_err(image_error)
            })
            .clone()
    }

    pub fn model(&self, name: &str) -> Result<Arc<Md3Model>, AssetError> {
        let key = normalize_key(name);
        let mut cache = self.models.lock().expect("asset model cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                let data = self
                    .vfs
                    .read(name)
                    .map_err(|error| AssetError::NotFound(format!("{name}: {error}")))?;
                md3::parse(&data)
                    .map(Arc::new)
                    .map_err(|error| AssetError::Model(format!("{name}: {error}")))
            })
            .clone()
    }

    fn invalidate_loaded_content(&mut self) {
        self.shaders = ShaderLib::new();
        self.images
            .get_mut()
            .expect("asset image cache poisoned")
            .clear();
        self.mip_chains
            .get_mut()
            .expect("asset mip cache poisoned")
            .clear();
        self.models
            .get_mut()
            .expect("asset model cache poisoned")
            .clear();
    }
}

fn normalize_key(name: &str) -> String {
    name.trim()
        .trim_start_matches('/')
        .replace('\\', "/")
        .to_ascii_lowercase()
}

fn image_error(error: crate::image::ImageError) -> AssetError {
    AssetError::Image(error.to_string())
}

/// Canonical stock-content paths. These functions preserve the values used by the
/// legacy client while replacing repeated formatting at call sites.
pub mod paths {
    pub fn map_bsp(name: &str) -> String {
        let name = name.trim_start_matches('/').trim_end_matches(".bsp");
        if name.starts_with("maps/") {
            format!("{name}.bsp")
        } else {
            format!("maps/{name}.bsp")
        }
    }

    pub fn weapon_model(directory: &str) -> String {
        format!("models/weapons/{directory}/{directory}.md3")
    }

    pub fn armor_model(tier: &str) -> String {
        format!("models/items/armor/{tier}/{tier}.md3")
    }

    pub fn health_model(size: &str) -> String {
        format!("models/items/health/{size}/{size}_health.md3")
    }

    pub fn capture_model(letter: &str) -> String {
        format!("models/objects/capture_{letter}/capture_{letter}.md3")
    }

    pub fn player_sound(model: &str, file: &str) -> String {
        format!("sounds/players/{model}/{file}")
    }

    pub fn sound_candidates(name: &str) -> Vec<String> {
        let name = normalize(name);
        let stem = name
            .strip_suffix(".ogg")
            .or_else(|| name.strip_suffix(".wav"));
        match stem {
            Some(stem) => {
                let first = if name.ends_with(".wav") { "wav" } else { "ogg" };
                let second = if first == "wav" { "ogg" } else { "wav" };
                vec![format!("{stem}.{first}"), format!("{stem}.{second}")]
            }
            None => vec![format!("{name}.ogg"), format!("{name}.wav")],
        }
    }

    pub fn normalize(name: &str) -> String {
        name.trim()
            .trim_start_matches('/')
            .replace('\\', "/")
            .to_ascii_lowercase()
    }

    pub mod models {
        pub const AMMO_BOX: &str = "models/items/ammo/ammobox/ammobox.md3";
        pub const AMMO_PACK: &str = "models/items/ammo/pack/pack.md3";
        pub const FLAG_BASE: &str = "models/objects/flag/flag_base.md3";
        pub const FLAG: &str = "models/objects/flag/flag.md3";
        pub const CAPTURE_INDICATOR: &str = "models/objects/capture_area/indicator.md3";
        pub const BOMB: &str = "models/objects/misc/bomb_centered.md3";
        pub const BOMB_ACTIVE: &str = "models/objects/misc/bomb_centered_active.md3";
        pub const WEAPON_GUNBLADE_BARREL: &str = "models/weapons/gunblade/gunblade_barrel.md3";
        pub const WEAPON_INSTAGUN_BARREL: &str = "models/weapons/instagun/instagun_barrel.md3";
        pub const WEAPON_SHOCKWAVE_BARREL: &str = "models/weapons/shockwave/shockwave_barrel.md3";
        pub const QUAD: &str = "models/powerups/instant/quad.md3";
        pub const QUAD_LIGHT: &str = "models/powerups/instant/quad_light.md3";
        pub const WARSHELL_BELT: &str = "models/powerups/instant/warshell_belt.md3";
        pub const WARSHELL_SPHERE: &str = "models/powerups/instant/warshell_sphere.md3";
        pub const REGEN: &str = "models/powerups/instant/regen.md3";
        pub const PROJECTILE_GUNBLADE: &str =
            "models/objects/projectile/gunblade/proj_gunbladeblast.md3";
        pub const PROJECTILE_GRENADE: &str =
            "models/objects/projectile/glauncher/grenadestrong.md3";
        pub const PROJECTILE_ROCKET: &str = "models/objects/projectile/rlauncher/rocket_strong.md3";
        pub const PROJECTILE_PLASMA: &str =
            "models/objects/projectile/plasmagun/proj_plasmagun.md3";
        pub const PROJECTILE_SHOCKWAVE: &str =
            "models/objects/projectile/shockwave/proj_shockwave.md3";
        pub const HIT_BULLET: &str = "models/weapon_hits/bullet/hit_bullet.md3";
        pub const HIT_GUNBLADE: &str = "models/weapon_hits/gunblade/hit_blastexp.md3";
        pub const HIT_PLASMA: &str = "models/weapon_hits/plasmagun/hit_plasmagun.md3";
        pub const HIT_LASER: &str = "models/weapon_hits/lasergun/hit_blastexp.md3";
        pub const HIT_ELECTROBOLT: &str = "models/weapon_hits/electrobolt/hit_electrobolt.md3";
        pub const HIT_INSTAGUN: &str = "models/weapon_hits/instagun/hit_instagun.md3";
    }

    pub mod shaders {
        pub const ROCKET_EXPLOSION: &str = "gfx/rocket_explosion";
        pub const EXPLOSION_RING: &str = "gfx/misc/rlexplo_ring";
        pub const SMOKE_PUFF: &str = "gfx/misc/smokepuff";
        pub const ROCKET_SMOKE: &str = "gfx/misc/rocketsmokepuff";
        pub const ROCKET_FIRE: &str = "gfx/misc/strong_rocket_fire";
        pub const GRENADE_SMOKE: &str = "gfx/grenadetrail_smoke_puf";
        pub const FLARE: &str = "flareShader";
        pub const BEAM_RING: &str = "gfx/misc/beamring";
        pub const BULLET_TRACER: &str = "gfx/misc/laser";
        pub const LASER_BEAM: &str = "gfx/misc/laserbeam";
        pub const ELECTRO_BEAM: &str = "gfx/misc/electro";
        pub const INSTA_BEAM: &str = "gfx/misc/instagun";
    }

    pub mod sounds {
        pub const TELEPORT_IN: &str = "sounds/world/tele_in";
        pub const TELEPORT_OUT: &str = "sounds/world/tele_out";
        pub const JUMPPAD: &str = "sounds/world/jumppad";
        pub const LAUNCHPAD: &str = "sounds/world/launchpad";
        pub const WALLJUMP_FAILED: &str = "sounds/world/ft_walljump_failed";
        pub const DOOR_START: &str = "sounds/movers/door_start";
        pub const DOOR_STOP: &str = "sounds/movers/door_stop";
        pub const PLAT_MOVE: &str = "sounds/movers/elevator_move";
        pub const WEAPON_SWITCH: &str = "sounds/weapons/weapon_switch";
        pub const WEAPON_NOAMMO: &str = "sounds/weapons/weapon_noammo";
        pub const GUNBLADE_FIRE: &str = "sounds/weapons/bladegun_strong_fire";
        pub const GUNBLADE_HIT: [&str; 3] = [
            "sounds/weapons/bladegun_strong_hit_1",
            "sounds/weapons/bladegun_strong_hit_2",
            "sounds/weapons/bladegun_strong_hit_3",
        ];
        pub const MACHINEGUN_FIRE: &str = "sounds/weapons/machinegun_fire";
        pub const BULLET_RICOCHET: [&str; 2] = ["sounds/weapons/ric1", "sounds/weapons/ric2"];
        pub const RIOTGUN_FIRE: &str = "sounds/weapons/riotgun_fire_strong";
        pub const RIOTGUN_HIT: &str = "sounds/weapons/riotgun_strong_hit";
        pub const GRENADE_FIRE: &str = "sounds/weapons/grenlaunch_strong";
        pub const GRENADE_BOUNCE: [&str; 2] = [
            "sounds/weapons/gren_strong_bounce1",
            "sounds/weapons/gren_strong_bounce2",
        ];
        pub const GRENADE_EXPLOSION: [&str; 2] = [
            "sounds/weapons/gren_strong_explosion1",
            "sounds/weapons/gren_strong_explosion2",
        ];
        pub const ROCKET_FIRE: &str = "sounds/weapons/rocket_fire_strong";
        pub const ROCKET_FLY: &str = "sounds/weapons/rocket_fly_strong";
        pub const ROCKET_EXPLOSION: &str = "sounds/weapons/rocket_strong_explosion";
        pub const PLASMA_FIRE: [&str; 3] = [
            "sounds/weapons/plasmagun_strong1",
            "sounds/weapons/plasmagun_strong2",
            "sounds/weapons/plasmagun_strong3",
        ];
        pub const PLASMA_FLY: &str = "sounds/weapons/plasmagun_strong_fly";
        pub const PLASMA_EXPLOSION: &str = "sounds/weapons/plasmagun_strong_explosion";
        pub const LASERGUN_FIRE: &str = "sounds/weapons/laser_strong_fire";
        pub const LASERGUN_HUM: &str = "sounds/weapons/laser_strong_hum";
        pub const LASERGUN_STOP: &str = "sounds/weapons/laser_strong_stop";
        pub const LASERGUN_HIT: [&str; 3] = [
            "sounds/weapons/laser_hit0",
            "sounds/weapons/laser_hit1",
            "sounds/weapons/laser_hit2",
        ];
        pub const ELECTROBOLT_FIRE: &str = "sounds/weapons/electrobolt_strong";
        pub const ELECTROBOLT_HIT: &str = "sounds/weapons/electrobolt_hit";
        pub const INSTAGUN_FIRE: &str = "sounds/weapons/instagun_strong";
        pub const WEAPON_HIT: [&str; 4] = [
            "sounds/misc/hit_0",
            "sounds/misc/hit_1",
            "sounds/misc/hit_2",
            "sounds/misc/hit_3",
        ];
        pub const PICKUP_WEAPON: &str = "sounds/items/weapon_pickup";
        pub const PICKUP_AMMO: &str = "sounds/items/ammo_pickup";
        pub const PICKUP_ARMOR_SHARD: &str = "sounds/items/armor_shard";
        pub const PICKUP_ARMOR_GA: &str = "sounds/items/armor_green";
        pub const PICKUP_ARMOR_YA: &str = "sounds/items/armor_yellow";
        pub const PICKUP_ARMOR_RA: &str = "sounds/items/armor_red";
        pub const PICKUP_HEALTH_5: &str = "sounds/items/health_5";
        pub const PICKUP_HEALTH_25: &str = "sounds/items/health_25";
        pub const PICKUP_HEALTH_50: &str = "sounds/items/health_50";
        pub const PICKUP_HEALTH_MEGA: &str = "sounds/items/megahealth";
        pub const PICKUP_QUAD: &str = "sounds/items/quad_pickup";
        pub const PICKUP_SHELL: &str = "sounds/items/shell_pickup";
        pub const PICKUP_REGEN: &str = "sounds/items/regen_pickup";
        pub const RESPAWN_ITEM: &str = "sounds/items/item_spawn";
        pub const RESPAWN_QUAD: &str = "sounds/items/quad_spawn";
        pub const RESPAWN_SHELL: &str = "sounds/items/shell_spawn";
        pub const RESPAWN_REGEN: &str = "sounds/items/regen_spawn";
        pub const MENU_OK: &str = "sounds/menu/ok";
        pub const BUILTIN: [&str; 44] = [
            TELEPORT_IN,
            TELEPORT_OUT,
            JUMPPAD,
            LAUNCHPAD,
            WALLJUMP_FAILED,
            DOOR_START,
            DOOR_STOP,
            PLAT_MOVE,
            WEAPON_SWITCH,
            WEAPON_NOAMMO,
            GUNBLADE_FIRE,
            MACHINEGUN_FIRE,
            RIOTGUN_FIRE,
            RIOTGUN_HIT,
            GRENADE_FIRE,
            ROCKET_FIRE,
            ROCKET_FLY,
            ROCKET_EXPLOSION,
            PLASMA_FLY,
            PLASMA_EXPLOSION,
            LASERGUN_FIRE,
            LASERGUN_HUM,
            LASERGUN_STOP,
            ELECTROBOLT_FIRE,
            ELECTROBOLT_HIT,
            INSTAGUN_FIRE,
            PICKUP_WEAPON,
            PICKUP_AMMO,
            PICKUP_ARMOR_SHARD,
            PICKUP_ARMOR_GA,
            PICKUP_ARMOR_YA,
            PICKUP_ARMOR_RA,
            PICKUP_HEALTH_5,
            PICKUP_HEALTH_25,
            PICKUP_HEALTH_50,
            PICKUP_HEALTH_MEGA,
            PICKUP_QUAD,
            PICKUP_SHELL,
            PICKUP_REGEN,
            RESPAWN_ITEM,
            RESPAWN_QUAD,
            RESPAWN_SHELL,
            RESPAWN_REGEN,
            MENU_OK,
        ];
    }
}

pub mod entity_models {
    use super::EntityModelReference;
    use super::paths::{self, models};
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
            if weapon_dir(weapon.trim_end_matches("_weak")).is_some()
                || is_legacy_ammo_suffix(weapon)
            {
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
            "team_ctf_alphaflag" | "team_ctf_betaflag" | "team_ctf_redflag"
            | "team_ctf_blueflag" | "item_flag_team1" | "item_flag_team2" => vec![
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
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn canonical_paths_preserve_legacy_values() {
        assert_eq!(paths::map_bsp("wbomb1"), "maps/wbomb1.bsp");
        assert_eq!(paths::map_bsp("maps/wbomb1.bsp"), "maps/wbomb1.bsp");
        assert_eq!(paths::map_bsp("wbomb1.bsp"), "maps/wbomb1.bsp");
        assert_eq!(
            paths::weapon_model("rlauncher"),
            "models/weapons/rlauncher/rlauncher.md3"
        );
        assert_eq!(
            paths::capture_model("b"),
            "models/objects/capture_b/capture_b.md3"
        );
        assert_eq!(
            paths::sound_candidates("Sounds/B"),
            ["sounds/b.ogg", "sounds/b.wav"]
        );
        assert_eq!(
            paths::player_sound("padpork", "jump_1"),
            "sounds/players/padpork/jump_1"
        );
    }

    #[test]
    fn manager_caches_models_and_failures() {
        let dir =
            std::env::temp_dir().join(format!("qf-assets-model-cache-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(dir.join("models")).unwrap();
        fs::write(dir.join("models/bad.md3"), b"bad").unwrap();
        let mut assets = AssetManager::new();
        assets.mount_dir(&dir);

        let first = assets.model("models/bad.md3").unwrap_err();
        let second = assets.model("MODELS\\bad.md3").unwrap_err();
        assert_eq!(first, second);
        let missing = assets.model("models/missing.md3").unwrap_err();
        fs::write(dir.join("models/missing.md3"), b"new data").unwrap();
        assert_eq!(missing, assets.model("models/missing.md3").unwrap_err());

        let _ = fs::remove_dir_all(dir);
    }

    #[test]
    fn manager_preserves_loose_mount_precedence() {
        let dir =
            std::env::temp_dir().join(format!("qf-assets-mount-precedence-{}", std::process::id()));
        let first = dir.join("first");
        let second = dir.join("second");
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(first.join("test")).unwrap();
        fs::create_dir_all(second.join("test")).unwrap();
        fs::write(first.join("test/value.txt"), b"first").unwrap();
        fs::write(second.join("test/value.txt"), b"second").unwrap();

        let mut assets = AssetManager::new();
        assets.mount_dir(&first);
        assets.mount_dir(&second);
        assert_eq!(assets.read("test/value.txt").unwrap(), b"second");

        let _ = fs::remove_dir_all(dir);
    }

    #[test]
    fn static_references_are_typed_complete_and_unique() {
        let references = stock_asset_references();
        assert!(references.windows(2).all(|pair| pair[0] < pair[1]));
        assert!(references.iter().any(|reference| reference.path
            == paths::models::PROJECTILE_ROCKET
            && reference.kind == AssetKind::Model));
        assert!(
            references
                .iter()
                .any(|reference| reference.path == paths::shaders::INSTA_BEAM
                    && reference.kind == AssetKind::Shader)
        );
        assert!(
            references
                .iter()
                .any(|reference| reference.path == paths::sounds::GUNBLADE_HIT[2]
                    && reference.kind == AssetKind::Sound)
        );
        assert!(
            references
                .iter()
                .find(|reference| reference.path == paths::models::PROJECTILE_SHOCKWAVE)
                .is_some_and(|reference| reference.optional)
        );
    }

    #[test]
    fn entity_model_references_preserve_stock_placement_rules() {
        assert_eq!(
            entity_models::models_for_classname("ITEM_ARMOR_RA")[0].model,
            paths::armor_model("ra")
        );
        assert_eq!(
            entity_models::models_for_classname("item_health_bogus").len(),
            0
        );
        let flag = entity_models::models_for_classname("team_ctf_alphaflag");
        assert_eq!(flag.len(), 2);
        assert_eq!(
            flag[1].attach_to_tag.as_ref().map(|(_, tag)| *tag),
            Some("tag_flag1")
        );

        let entity = crate::bsp::entities::Entity {
            properties: vec![
                ("classname".into(), "capture_area_indicator".into()),
                ("arealetter".into(), "b".into()),
            ],
        };
        assert_eq!(
            entity_models::models_for_entity(&entity)[0].model,
            paths::capture_model("b")
        );
    }
}
