use super::paths;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum AssetKind {
    Model,
    Skin,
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
