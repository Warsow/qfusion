use super::*;
use crate::model::helpers::{prop_instance_uniform, prop_matrix};

#[test]
fn static_props_do_not_move() {
    let p = Prop::for_classname("team_ctf_alphaflag", [1.0, 2.0, 3.0], 90.0).unwrap();
    assert!(!p.animated);
    assert_eq!(prop_matrix(&p, 0.0), prop_matrix(&p, 5.0));
    let item = Prop::for_classname("item_armor_ra", [0.0; 3], 0.0).unwrap();
    assert!(item.animated);
    assert_ne!(prop_matrix(&item, 0.0), prop_matrix(&item, 1.0));
}

#[test]
fn player_iqm_props_remain_fixed_and_authoritative_visibility_is_preserved() {
    let player = DynamicProp::player(
        4,
        qf_content::assets::paths::models::DEFAULT_PLAYER_MODEL.to_owned(),
        Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN.to_owned()),
        Vec3::new(100.0, 200.0, 24.0),
        135.0,
        true,
        GridLight::default(),
    );
    let prop = player.as_prop();
    assert_eq!(
        prop.skin.as_deref(),
        Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN)
    );
    assert!(prop.visible);
    assert_eq!(prop_matrix(&prop, 0.0), prop_matrix(&prop, 12.0));
    let mut hidden = player.clone();
    hidden.visible = false;
    assert!(!hidden.as_prop().visible);
}

#[test]
fn dynamic_player_props_sort_by_stable_id() {
    let mut props = vec![
        DynamicProp::player(
            9,
            "models/player.iqm".into(),
            None,
            Vec3::ZERO,
            0.0,
            true,
            GridLight::default(),
        ),
        DynamicProp::player(
            2,
            "models/player.iqm".into(),
            None,
            Vec3::ZERO,
            0.0,
            true,
            GridLight::default(),
        ),
    ];
    sort_dynamic_props(&mut props);
    assert_eq!(
        props.iter().map(|p| p.stable_id).collect::<Vec<_>>(),
        vec![2, 9]
    );
}

#[test]
fn dynamic_prop_matrix_and_attachment_placement() {
    let dynamic = DynamicProp {
        stable_id: 7,
        model: "models/dynamic.md3".into(),
        skin: None,
        attach_to_tag: Some(("models/parent.md3".into(), "tag_item")),
        origin: Vec3::new(10.0, 20.0, 30.0),
        yaw_degrees: 90.0,
        animated: false,
        visible: true,
        light: GridLight::default(),
    };
    let prop = dynamic.as_prop();
    let local = Mat4::from_translation(Vec3::new(2.0, 3.0, 4.0));
    let placed = PlacedProp {
        model: None,
        prop,
        local,
    };
    assert_eq!(placed.prop.attach_to_tag, dynamic.attach_to_tag);
    assert_eq!(placed.prop.origin, dynamic.origin);
    assert_eq!(
        prop_instance_uniform(&placed, 5.0).model,
        prop_matrix(&placed.prop, 0.0) * local
    );
}

#[test]
fn entity_visibility_changes_update_all_matching_props() {
    let prop = |entity| PlacedProp {
        model: None,
        prop: Prop {
            model: "models/test.md3".into(),
            skin: None,
            attach_to_tag: None,
            entity,
            origin: Vec3::ZERO,
            yaw_degrees: 0.0,
            animated: false,
            visible: true,
            light: GridLight::default(),
        },
        local: Mat4::IDENTITY,
    };
    let props = [prop(2), prop(7), prop(2)];
    let mut visible = vec![true; props.len()];
    update_entity_visibility(&props, &mut visible, &[(2, false), (7, false)]);
    assert_eq!(visible, vec![false, false, false]);
    update_entity_visibility(&props, &mut visible, &[(2, true)]);
    assert_eq!(visible, vec![true, false, true]);
}

#[test]
fn props_apply_minlight_and_expand_multipart_entities() {
    let requirements = [qf_sim::entities::EntityAssetRequirements {
        lump_index: 0,
        origin: Some(Vec3::new(10.0, 20.0, 30.0)),
        angles: Vec3::new(0.0, 45.0, 0.0),
        models: models_for_classname("item_quad"),
        visible: false,
    }];
    let dark_grid = LightGrid::parse(&[0u8; 8], [0.0; 3], [64.0; 3], None);
    let props = props_from_asset_requirements(&requirements, &dark_grid);
    assert_eq!(props.len(), 2);
    assert_eq!(props[0].entity, 0);
    assert_eq!(props[1].entity, 0);
    assert!(props.iter().all(|prop| !prop.visible));
    assert!(props[0].light.ambient.x >= MIN_ITEM_AMBIENT);
}
