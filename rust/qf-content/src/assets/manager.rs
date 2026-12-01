use std::collections::HashMap;
use std::fmt;
use std::path::Path;
use std::sync::{Arc, Mutex};

use super::paths;
use crate::image::{Rgba8Image, load_image, load_mip_chain};
use crate::iqm::{self, BakedIqmModel, IqmModel};
use crate::md3::{self, Md3Model};
use crate::shader::{Shader, ShaderLib};
use crate::skin::{self, SkinMap};
use crate::vfs::{Vfs, VfsError};

type MipChainCache = Mutex<HashMap<String, Result<Arc<[Rgba8Image]>, AssetError>>>;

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

#[derive(Clone, Debug, PartialEq)]
pub enum StaticModel {
    Md3(Arc<Md3Model>),
    Iqm(Arc<BakedIqmModel>),
}

#[derive(Default)]
pub struct AssetManager {
    vfs: Vfs,
    shaders: ShaderLib,
    images: Mutex<HashMap<String, Result<Arc<Rgba8Image>, AssetError>>>,
    mip_chains: MipChainCache,
    models: Mutex<HashMap<String, Result<Arc<Md3Model>, AssetError>>>,
    iqms: Mutex<HashMap<String, Result<Arc<IqmModel>, AssetError>>>,
    skins: Mutex<HashMap<String, Result<Arc<SkinMap>, AssetError>>>,
    static_models: Mutex<HashMap<String, Result<Arc<StaticModel>, AssetError>>>,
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

    /// Parses and caches an IQM source model without baking it.
    pub fn iqm(&self, name: &str) -> Result<Arc<IqmModel>, AssetError> {
        let key = normalize_key(name);
        let mut cache = self.iqms.lock().expect("asset IQM cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                let data = self
                    .vfs
                    .read(name)
                    .map_err(|error| AssetError::NotFound(format!("{name}: {error}")))?;
                iqm::parse(&data)
                    .map(Arc::new)
                    .map_err(|error| AssetError::Model(format!("{name}: {error}")))
            })
            .clone()
    }

    /// Parses and caches a legacy `.skin` mesh/material map.
    pub fn skin(&self, name: &str) -> Result<Arc<SkinMap>, AssetError> {
        let key = normalize_key(name);
        let mut cache = self.skins.lock().expect("asset skin cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                let data = self
                    .vfs
                    .read(name)
                    .map_err(|error| AssetError::NotFound(format!("{name}: {error}")))?;
                skin::parse(&data)
                    .map(Arc::new)
                    .map_err(|error| AssetError::Model(format!("{name}: {error}")))
            })
            .clone()
    }

    /// Loads an MD3 or CPU-bakes an IQM standing pose.
    ///
    /// For the default IQM player model, `skin` may be `None`: the legacy
    /// `models/players/viciious/default.skin` is selected automatically.
    pub fn static_model(
        &self,
        name: &str,
        skin: Option<&str>,
    ) -> Result<Arc<StaticModel>, AssetError> {
        let normalized = normalize_key(name);
        let effective_skin = skin.map(normalize_key).or_else(|| {
            normalized
                .eq_ignore_ascii_case(paths::models::DEFAULT_PLAYER_MODEL)
                .then(|| normalize_key(paths::models::DEFAULT_PLAYER_SKIN))
        });
        let key = match effective_skin.as_deref() {
            Some(skin) => format!("{normalized}|{skin}"),
            None => normalized.clone(),
        };
        let mut cache = self
            .static_models
            .lock()
            .expect("asset static model cache poisoned");
        cache
            .entry(key)
            .or_insert_with(|| {
                if normalized.ends_with(".iqm") {
                    let source = self.iqm(name)?;
                    let baked = if normalized
                        .eq_ignore_ascii_case(paths::models::DEFAULT_PLAYER_MODEL)
                    {
                        let config = self
                            .vfs
                            .read(paths::models::DEFAULT_PLAYER_ANIMATION)
                            .map_err(|error| {
                                AssetError::NotFound(format!(
                                    "{}: {error}",
                                    paths::models::DEFAULT_PLAYER_ANIMATION
                                ))
                            })?;
                        let frame = iqm::standing_frame_from_config(&config).map_err(|error| {
                            AssetError::Model(format!(
                                "{}: {error}",
                                paths::models::DEFAULT_PLAYER_ANIMATION
                            ))
                        })?;
                        let frame = frame.min(source.frames.len().saturating_sub(1));
                        source.bake_frame(frame)
                    } else {
                        source.bake_standing_pose()
                    };
                    let mut baked =
                        baked.map_err(|error| AssetError::Model(format!("{name}: {error}")))?;
                    if let Some(skin_name) = effective_skin.as_deref() {
                        let skin = self
                            .skin(skin_name)
                            .map_err(|error| AssetError::Model(format!("{skin_name}: {error}")))?;
                        baked.apply_skin(&skin);
                    }
                    Ok(Arc::new(StaticModel::Iqm(Arc::new(baked))))
                } else if normalized.ends_with(".md3") {
                    if effective_skin.is_some() {
                        return Err(AssetError::Model(format!(
                            "{name}: skins are only supported for IQM models"
                        )));
                    }
                    self.model(name)
                        .map(|model| Arc::new(StaticModel::Md3(model)))
                } else {
                    Err(AssetError::Model(format!(
                        "{name}: unsupported static model extension"
                    )))
                }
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
        self.iqms
            .get_mut()
            .expect("asset IQM cache poisoned")
            .clear();
        self.skins
            .get_mut()
            .expect("asset skin cache poisoned")
            .clear();
        self.static_models
            .get_mut()
            .expect("asset static model cache poisoned")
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
