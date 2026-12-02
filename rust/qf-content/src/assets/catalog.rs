//! Typed asset references and stock catalogue construction.

use super::paths;

/// Kind of a named content asset.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum AssetKind {
    /// A static 3D model or source model.
    Model,
    /// A legacy mesh-to-material skin map.
    Skin,
    /// A shader script name or shader-library entry.
    Shader,
    /// A sound stem or resolved sound asset.
    Sound,
}

/// One named asset and whether absence is tolerated.
///
/// `path` is a VFS-style asset name, not an absolute host-system path.
/// `optional` is catalogue metadata; loaders still decide how to handle a
/// missing reference.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct AssetReference {
    /// Asset category used to select loading behavior.
    pub kind: AssetKind,
    /// VFS-style asset name or stem.
    pub path: String,
    /// Whether the catalogue marks this asset as optional.
    pub optional: bool,
}

impl AssetReference {
    /// Creates a required asset reference.
    ///
    /// The kind and path are retained exactly; `optional` is set to `false`.
    /// `path` accepts any `Into<String>` value.
    pub fn required(kind: AssetKind, path: impl Into<String>) -> Self {
        Self {
            kind,
            path: path.into(),
            optional: false,
        }
    }

    /// Creates an optional asset reference.
    ///
    /// The kind and path are retained exactly; `optional` is set to `true`.
    /// This flag describes catalogue intent and does not suppress loader errors
    /// unless callers handle the missing asset explicitly.
    pub fn optional(kind: AssetKind, path: impl Into<String>) -> Self {
        Self {
            kind,
            path: path.into(),
            optional: true,
        }
    }
}

/// Model placement metadata for an entity or item.
///
/// A reference can name a primary model or an attached barrel/flag model.
/// `attach_to_tag` stores the primary model path and the attachment tag name;
/// `animated` indicates that the placement uses an animated/transformable item
/// representation rather than a fixed stationary placement.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EntityModelReference {
    /// VFS-style MD3 model path.
    pub model: String,
    /// Optional `(parent_model, tag_name)` attachment pair.
    pub attach_to_tag: Option<(String, &'static str)>,
    /// Whether the model is for an animated item representation.
    pub animated: bool,
}

/// Builds the sorted, deduplicated set of stock asset references.
///
/// The result includes required models, the required default player skin,
/// stock shaders and built-in sounds, player footstep/jump sounds for
/// `padpork`, and built-in sound variant arrays. The Shockwave projectile
/// model is the only stock model marked optional. References are sorted by
/// `(kind, path, optional)` as defined by [`AssetReference`]'s derived order,
/// and duplicate `(kind, path, optional)` values are removed.
///
/// This function only constructs metadata; it does not access the VFS or load
/// images, models, skins, or sounds.
///
/// # Example
/// ```rust
/// use qf_content::assets::{
///     AssetKind, stock_asset_references,
/// };
/// use qf_content::assets::paths::models;
///
/// let refs = stock_asset_references();
/// assert!(refs.iter().any(|reference|
///     reference.kind == AssetKind::Model
///         && reference.path == models::DEFAULT_PLAYER_MODEL
///         && !reference.optional
/// ));
/// ```
pub fn stock_asset_references() -> Vec<AssetReference> {
    let mut references = Vec::new();
    let models = [
        paths::models::DEFAULT_PLAYER_MODEL,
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
    references.push(AssetReference::required(
        AssetKind::Skin,
        paths::models::DEFAULT_PLAYER_SKIN,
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
