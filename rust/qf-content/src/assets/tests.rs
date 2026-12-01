use super::*;
use std::fs;
use std::path::PathBuf;

#[test]
fn canonical_paths_preserve_legacy_values() {
    assert_eq!(paths::map_bsp("wbomb1"), "maps/wbomb1.bsp");
    assert_eq!(paths::map_bsp("maps/wbomb1.bsp"), "maps/wbomb1.bsp");
    assert_eq!(
        paths::models::DEFAULT_PLAYER_MODEL,
        "models/players/viciious/tris.iqm"
    );
    assert_eq!(
        paths::models::DEFAULT_PLAYER_SKIN,
        "models/players/viciious/default.skin"
    );
    assert_eq!(
        paths::models::DEFAULT_PLAYER_ANIMATION,
        "models/players/viciious/animation.cfg"
    );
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
    let dir = std::env::temp_dir().join(format!("qf-assets-model-cache-{}", std::process::id()));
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
fn static_model_loader_rejects_malformed_iqm_and_unknown_extensions() {
    let dir = std::env::temp_dir().join(format!("qf-assets-static-model-{}", std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(dir.join("models")).unwrap();
    fs::write(dir.join("models/bad.iqm"), b"bad").unwrap();

    let mut assets = AssetManager::new();
    assets.mount_dir(&dir);

    let first = assets
        .static_model("models/bad.iqm", Some("models/bad.skin"))
        .unwrap_err();
    let second = assets
        .static_model("MODELS\\BAD.IQM", Some("models/bad.skin"))
        .unwrap_err();
    assert_eq!(first, second);
    assert!(matches!(
        first,
        AssetError::Model(_) | AssetError::NotFound(_)
    ));

    let unsupported = assets.static_model("models/bad.bin", None).unwrap_err();
    assert!(matches!(
        unsupported,
        AssetError::Model(message) if message.contains("unsupported static model extension")
    ));
    let md3_skin = assets
        .static_model("models/bad.md3", Some("models/bad.skin"))
        .unwrap_err();
    assert!(matches!(
        md3_skin,
        AssetError::Model(message) if message.contains("skins are only supported for IQM models")
    ));

    let _ = fs::remove_dir_all(dir);
}

#[test]
fn default_player_iqm_bakes_with_real_content_when_available() {
    let dir: PathBuf = std::env::var("QF_BASEWSW")
        .or_else(|_| std::env::var("WARSOW_BASEWSW"))
        .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
        .into();
    if !dir.is_dir() {
        eprintln!("skipped: {} not found", dir.display());
        return;
    }

    let mut assets = AssetManager::new();
    assets.mount_pk3_dir(&dir).unwrap();
    let baked = assets
        .static_model(paths::models::DEFAULT_PLAYER_MODEL, None)
        .unwrap();
    let StaticModel::Iqm(baked) = baked.as_ref() else {
        panic!("default player model did not load as IQM");
    };
    assert!(!baked.surfaces.is_empty());
    assert!(
        baked
            .surfaces
            .iter()
            .all(|surface| !surface.positions.is_empty())
    );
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
    assert!(references.iter().any(
        |reference| reference.path == paths::models::PROJECTILE_ROCKET
            && reference.kind == AssetKind::Model
    ));
    assert!(references.iter().any(|reference| reference.path
        == paths::models::DEFAULT_PLAYER_MODEL
        && reference.kind == AssetKind::Model
        && !reference.optional));
    assert!(references.iter().any(|reference| reference.path
        == paths::models::DEFAULT_PLAYER_SKIN
        && reference.kind == AssetKind::Skin
        && !reference.optional));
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
