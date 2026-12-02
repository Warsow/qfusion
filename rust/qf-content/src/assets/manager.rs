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

/// Error category returned by `AssetManager` loaders.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AssetError {
    /// A named model or required content file could not be found through the
    /// VFS. The payload includes the requested name and/or VFS context.
    NotFound(String),
    /// Image lookup or decoding failed.
    Image(String),
    /// Model, skin, or static-model parsing/baking failed.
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

/// CPU static-model representation selected from an MD3 or baked IQM source.
#[derive(Clone, Debug, PartialEq)]
pub enum StaticModel {
    /// A parsed legacy MD3 model shared by a reference-counted pointer.
    Md3(Arc<Md3Model>),
    /// A CPU-baked IQM frame shared by a reference-counted pointer.
    Iqm(Arc<BakedIqmModel>),
}

/// Shared VFS and CPU asset cache for images, models, skins, shaders, and HUDs.
///
/// Mounting content appends sources to the underlying [`crate::vfs::Vfs`] and invalidates
/// already loaded CPU assets and shader state when applicable. Successful,
/// failed, and parsed values are cached per normalized name until the next
/// mount invalidates the relevant cache.
///
/// GPU resources are not stored here. Methods return CPU `Arc` values that
/// renderers or other systems may share and upload as needed.
///
/// Cache mutexes use `expect`; if an internal panic poisons one of them, later
/// cache access panics rather than silently returning stale or partial data.
///
/// # Example
/// ```rust
/// use qf_content::assets::AssetManager;
///
/// let manager = AssetManager::new();
/// assert!(!manager.exists("missing.txt"));
/// assert!(manager.read("missing.txt").is_err());
/// ```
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
    /// Creates an empty asset manager with no mounted content and empty caches.
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns the underlying virtual filesystem.
    pub fn vfs(&self) -> &Vfs {
        &self.vfs
    }

    /// Invalidates loaded assets and shaders, then returns the VFS for mutation.
    ///
    /// Call [AssetManager::load_shaders] again after changing mounts or pure
    /// settings through this reference.
    pub fn vfs_mut(&mut self) -> &mut Vfs {
        self.invalidate_loaded_content();
        &mut self.vfs
    }

    /// Returns metadata for mounted PK3 archives in mount order.
    pub fn mounted_paks(&self) -> &[crate::vfs::MountedPak] {
        self.vfs.mounted_paks()
    }

    /// Sets the allowed pure-mode PK3 digests, or disables pure mode with None.
    ///
    /// Cache and shader invalidation ensures cached successful and failed
    /// lookups cannot outlive a change in content eligibility.
    pub fn set_pure_paks(&mut self, allowed_sha256: Option<&[[u8; 32]]>) {
        self.vfs.set_pure_paks(allowed_sha256);
        self.invalidate_loaded_content();
    }

    /// Mounts one PK3 archive and invalidates loaded CPU content on success.
    ///
    /// The archive uses the underlying [`crate::vfs::Vfs`] mount order and
    /// entries replace earlier normalized names from older mounts. The returned
    /// count is the number of non-directory ZIP entries successfully indexed.
    /// A mount failure leaves existing caches unchanged.
    ///
    /// # Errors
    /// Propagates [`VfsError`] from opening or indexing the archive.
    pub fn mount_pk3(&mut self, path: &Path) -> Result<usize, VfsError> {
        let result = self.vfs.mount_pk3(path);
        if result.is_ok() {
            self.invalidate_loaded_content();
        }
        result
    }

    /// Mounts direct `*.pk3` children in alphabetical order and invalidates caches.
    ///
    /// Matching and mount order are handled by
    /// [`crate::vfs::Vfs::mount_pk3_dir`]. The shader library and CPU caches are
    /// reset whether or not the directory or an archive mount succeeds.
    ///
    /// # Errors
    /// Propagates the directory-read or first archive-mount [`VfsError`].
    pub fn mount_pk3_dir(&mut self, path: &Path) -> Result<usize, VfsError> {
        let result = self.vfs.mount_pk3_dir(path);
        self.invalidate_loaded_content();
        result
    }

    /// Mounts a loose directory and invalidates all loaded CPU content.
    ///
    /// Loose files are resolved at lookup time under the directory root and
    /// can override archive entries mounted earlier. Mounting a later loose
    /// directory invalidates cached values before subsequent lookups.
    pub fn mount_dir(&mut self, path: &Path) {
        self.vfs.mount_dir(path);
        self.invalidate_loaded_content();
    }

    /// Loads every directly nested `scripts/*.shader` script in the VFS.
    ///
    /// Call this after the final content mount. The library is reset first,
    /// matching names keep the first loaded definition, and the returned count
    /// is the number of new shader names added.
    pub fn load_shaders(&mut self) -> usize {
        self.shaders = ShaderLib::new();
        self.shaders.load_vfs(&self.vfs)
    }

    /// Returns shader parse and VFS warnings from the latest library load.
    ///
    /// Entries are owned warning strings. A successful PK3 mount, any PK3
    /// directory mount, or a loose-directory mount resets the library before
    /// the next shader load; call [`AssetManager::load_shaders`] after the
    /// final mount to collect warnings for mounted scripts.
    pub fn shader_warnings(&self) -> &[String] {
        &self.shaders.warnings
    }

    /// Looks up a parsed script shader by name.
    ///
    /// Names are normalized to forward slashes and ASCII-lowercase by the shader
    /// library. Returns `None` until a matching shader has been loaded.
    pub fn shader(&self, name: &str) -> Option<&crate::shader::Shader> {
        self.shaders.get(name)
    }

    /// Parses and preprocesses a HUD script through the mounted VFS.
    ///
    /// `name` is normalized and includes are resolved from the same VFS sources.
    /// Parser diagnostics are generally represented in
    /// [`crate::hud::HudProgram::warnings`]
    /// rather than returned as loader errors.
    ///
    /// # Errors
    /// Returns [`crate::hud::HudError::NotFound`] or
    /// [`crate::hud::HudError::Io`] for root-script lookup/read failures.
    pub fn load_hud(&self, name: &str) -> Result<crate::hud::HudProgram, crate::hud::HudError> {
        crate::hud::load_hud_script(&self.vfs, name)
    }

    /// Lists normalized HUD script names available in the mounted VFS.
    pub fn list_huds(&self) -> Vec<String> {
        crate::hud::list_hud_scripts(&self.vfs)
    }

    /// Reports whether `name` can resolve as a stock image, loaded shader, or VFS image.
    ///
    /// This checks engine builtin names, already loaded shader names, and
    /// [`crate::image::find_image`] against the VFS. It does not decode the
    /// candidate or populate the image cache.
    pub fn has_image(&self, name: &str) -> bool {
        crate::image::find_image(&self.vfs, name).is_some()
            || crate::image::builtin_image(name).is_some()
            || self.shader(name).is_some()
    }

    /// Resolves a shader name to a parsed shader or implicit texture shader.
    ///
    /// The shader library clones the parsed value or creates an implicit plain
    /// texture shader when no script block defines `name`.
    pub fn resolve_shader(&self, name: &str) -> Shader {
        self.shaders.resolve(name)
    }

    /// Reports whether the VFS contains a normalized loose or PK3 entry.
    pub fn exists(&self, name: &str) -> bool {
        self.vfs.exists(name)
    }

    /// Reads one raw entry from the mounted VFS.
    ///
    /// This bypasses asset parsing and cache structures and returns the bytes
    /// selected by VFS precedence.
    ///
    /// # Errors
    /// Propagates [`VfsError`] for missing entries, loose I/O failures, or PK3
    /// ZIP read failures.
    pub fn read(&self, name: &str) -> Result<Vec<u8>, VfsError> {
        self.vfs.read(name)
    }

    /// Lists normalized names below a prefix across all mounted sources.
    ///
    /// The result is sorted and deduplicated; it does not indicate which mount
    /// would win for each name.
    pub fn list(&self, prefix: &str) -> Vec<String> {
        self.vfs.list(prefix)
    }

    /// Resolves and caches an image as a shared CPU RGBA value.
    ///
    /// Cache keys normalize whitespace, leading `/`, backslashes, and ASCII case.
    /// Successful and failed image results are cached until a mount invalidates
    /// the image cache. [`Arc`] allows renderer code to share ownership.
    ///
    /// # Errors
    /// Returns [`AssetError::Image`] for missing names, VFS read failures, or
    /// decode failures.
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

    /// Resolves and caches a complete image mip chain as shared CPU RGBA values.
    ///
    /// Cache keys normalize whitespace, leading `/`, backslashes, and ASCII case.
    /// A complete stored KTX chain is preferred; otherwise incomplete KTX data
    /// or decoded TGA/JPG/PNG data is reduced on the CPU. Successful and failed
    /// results are cached until a mount invalidates the mip cache.
    ///
    /// # Errors
    /// Returns [`AssetError::Image`] for missing names, VFS read failures, or
    /// image/KTX decode failures.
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

    /// Reads and caches a parsed MD3 model.
    ///
    /// The normalized name is used as the cache key. On a cache miss the raw VFS
    /// bytes are passed to [`crate::md3::parse`] and the returned model is shared
    /// through [`Arc`]. Parsing successes and failures are cached until a mount
    /// invalidates the model cache.
    ///
    /// # Errors
    /// Returns [`AssetError::NotFound`] for VFS lookup/read failures and
    /// [`AssetError::Model`] for an invalid MD3 model.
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
    ///
    /// The normalized name is the cache key. A cache miss reads raw bytes from
    /// the VFS and passes them to [`crate::iqm::parse`]; both parse successes
    /// and failures are retained until a mount invalidates the IQM cache.
    ///
    /// # Errors
    /// Returns [`AssetError::NotFound`] for VFS lookup/read failures and
    /// [`AssetError::Model`] for an invalid IQM source.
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
    ///
    /// The normalized name is the cache key. A cache miss reads the VFS bytes
    /// and passes them to [`crate::skin::parse`]. The resulting
    /// [`crate::skin::SkinMap`] is shared by [`Arc`], and parse failures are
    /// cached until a mount invalidates the skin cache.
    ///
    /// # Errors
    /// Returns [`AssetError::NotFound`] for VFS lookup/read failures and
    /// [`AssetError::Model`] for malformed, oversized, or duplicate-entry skins.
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
    /// The normalized model name and normalized effective skin name form the
    /// cache key. An `.md3` name loads the MD3 model unless a skin was supplied,
    /// because skins are supported only for IQM static models. An `.iqm` name
    /// parses and bakes a source model, then applies the effective skin when
    /// present.
    ///
    /// For the default IQM player model, `skin` may be `None`: the legacy
    /// `models/players/viciious/default.skin` is selected automatically.
    /// The default model also reads
    /// `models/players/viciious/animation.cfg` and clamps the configured standing
    /// frame to the parsed frame count. Other IQM models use their standing-pose
    /// bake.
    ///
    /// # Errors
    /// Returns [`AssetError::NotFound`] for missing source/config/skin VFS entries,
    /// [`AssetError::Model`] for parse/bake failures, unsupported extensions,
    /// or attempts to apply a skin to MD3 content.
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

#[cfg(test)]
mod pure_mode_tests {
    use super::*;

    fn populate_caches(manager: &mut AssetManager) {
        manager.images.get_mut().unwrap().insert(
            "image".to_owned(),
            Err(AssetError::Image("cached".to_owned())),
        );
        manager.mip_chains.get_mut().unwrap().insert(
            "mip".to_owned(),
            Err(AssetError::Image("cached".to_owned())),
        );
        manager.models.get_mut().unwrap().insert(
            "model".to_owned(),
            Err(AssetError::Model("cached".to_owned())),
        );
        manager.iqms.get_mut().unwrap().insert(
            "iqm".to_owned(),
            Err(AssetError::Model("cached".to_owned())),
        );
        manager.skins.get_mut().unwrap().insert(
            "skin".to_owned(),
            Err(AssetError::Model("cached".to_owned())),
        );
        manager.static_models.get_mut().unwrap().insert(
            "static".to_owned(),
            Err(AssetError::Model("cached".to_owned())),
        );
        manager
            .shaders
            .warnings
            .push("cached shader state".to_owned());
    }

    fn assert_caches_empty(manager: &AssetManager) {
        assert!(manager.images.lock().unwrap().is_empty());
        assert!(manager.mip_chains.lock().unwrap().is_empty());
        assert!(manager.models.lock().unwrap().is_empty());
        assert!(manager.iqms.lock().unwrap().is_empty());
        assert!(manager.skins.lock().unwrap().is_empty());
        assert!(manager.static_models.lock().unwrap().is_empty());
        assert!(manager.shader_warnings().is_empty());
    }

    #[test]
    fn pure_changes_and_mutable_vfs_access_invalidate_cached_content() {
        let mut manager = AssetManager::new();
        assert!(manager.vfs().mounted_paks().is_empty());
        assert!(manager.mounted_paks().is_empty());

        populate_caches(&mut manager);
        manager.set_pure_paks(Some(&[]));
        assert!(manager.vfs().is_pure());
        assert_caches_empty(&manager);

        populate_caches(&mut manager);
        manager.vfs_mut().set_pure_paks(None);
        assert!(!manager.vfs().is_pure());
        assert_caches_empty(&manager);
    }
}
