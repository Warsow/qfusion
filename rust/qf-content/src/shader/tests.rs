use super::*;

const SCRIPT: &str = r#"
// comment
textures/a/wall
{
    qer_editorimage textures/a/wall.tga
    surfaceparm nonsolid
    cull none
    {
        map $lightmap
        rgbgen identity
    }
    {
        map textures/a/wall.tga   // trailing
        blendfunc filter
        tcmod scroll 0.5 -0.25
        tcmod rotate 30
        tcgen environment
    }
}

textures/a/glass { surfaceparm trans
{
clampmap textures/g.tga
blendfunc GL_SRC_ALPHA GL_ONE_MINUS_SRC_ALPHA
alphafunc GE128
rgbgen const ( 1 0.5 0 )
} }

textures/sky/s
{
    skyparms env/s 512 -
    surfaceparm sky
}

textures/a/anim { {
animmap 8 a.tga b.tga c.tga
rgbgen wave sin 0.5 0.5 0 2
} }
textures/a/wall { { map dupe.tga } }
textures/a/hidden { surfaceparm nodraw }
/* block
comment */
textures/a/after { { map after.tga } }
"#;

fn lib() -> ShaderLib {
    let mut lib = ShaderLib::new();
    lib.parse_script(SCRIPT, "test");
    lib
}

#[test]
fn parses_stages_and_globals() {
    let lib = lib();
    let wall = lib.get("Textures/A/Wall").unwrap();
    assert_eq!(wall.cull, Cull::None);
    assert!(wall.parms.nonsolid);
    assert_eq!(wall.stages.len(), 2);
    assert_eq!(wall.stages[0].map, MapSource::Lightmap);
    assert!(wall.stages[0].blend.is_none());
    assert!(wall.stages[0].depth_write);
    let s = &wall.stages[1];
    assert_eq!(s.map, MapSource::Image("textures/a/wall.tga".into()));
    assert_eq!(
        s.blend,
        Some(Blend {
            src: BlendFactor::DstColor,
            dst: BlendFactor::Zero
        })
    );
    assert!(!s.depth_write);
    assert_eq!(s.tc_gen, TcGen::Environment);
    assert_eq!(
        s.tc_mods,
        vec![TcMod::Scroll(0.5, -0.25), TcMod::Rotate(30.0)]
    );
}

#[test]
fn material_stage_expands_to_lightmap_plus_diffuse() {
    let mut lib = ShaderLib::new();
    lib.parse_script(
        "textures/m/stucco\n{\n{\nmaterial textures/m/stucco.tga textures/m/stucco_norm.tga\n}\n}\n",
        "test",
    );
    let s = lib.get("textures/m/stucco").unwrap();
    assert_eq!(s.stages.len(), 2);
    assert_eq!(s.stages[0].map, MapSource::Lightmap);
    assert_eq!(
        s.stages[1].map,
        MapSource::Image("textures/m/stucco.tga".into())
    );
    assert!(s.stages[1].blend.is_some() && !s.stages[1].depth_write);
}

#[test]
fn parses_single_line_shader_with_alpha_and_const_rgb() {
    let lib = lib();
    let glass = lib.get("textures/a/glass").unwrap();
    assert!(glass.parms.trans);
    assert!(glass.is_translucent());
    let s = &glass.stages[0];
    assert!(s.clamp);
    assert_eq!(s.alpha_func, Some(AlphaFunc::Ge128));
    assert_eq!(s.rgb_gen, RgbGen::Const([1.0, 0.5, 0.0]));
    assert_eq!(
        s.blend,
        Some(Blend {
            src: BlendFactor::SrcAlpha,
            dst: BlendFactor::OneMinusSrcAlpha
        })
    );
}

#[test]
fn parses_sky_anim_and_nodraw() {
    let lib = lib();
    let sky = lib.get("textures/sky/s").unwrap();
    assert!(sky.is_sky());
    let p = sky.sky.as_ref().unwrap();
    assert_eq!(p.far_box.as_deref(), Some("env/s"));
    assert_eq!(p.cloud_height, 512.0);
    assert_eq!(p.near_box, None);

    let anim = lib.get("textures/a/anim").unwrap();
    match &anim.stages[0].map {
        MapSource::Anim { fps, frames } => {
            assert_eq!(*fps, 8.0);
            assert_eq!(frames, &["a.tga", "b.tga", "c.tga"]);
        }
        other => panic!("unexpected {other:?}"),
    }
    let RgbGen::Wave(w) = &anim.stages[0].rgb_gen else {
        panic!("expected wave");
    };
    assert!((w.eval(0.125) - 1.0).abs() < 1e-5);

    assert!(lib.get("textures/a/hidden").unwrap().is_hidden());
}

#[test]
fn first_definition_wins_and_comments_are_skipped() {
    let lib = lib();
    let wall = lib.get("textures/a/wall").unwrap();
    assert_eq!(wall.stages.len(), 2, "duplicate must not override");
    assert!(lib.get("textures/a/after").is_some());
    assert_eq!(lib.len(), 6);
}

#[test]
fn unknown_shader_resolves_to_implicit_texture() {
    let lib = lib();
    let s = lib.resolve("textures/none/missing");
    assert!(s.implicit);
    assert_eq!(s.stages.len(), 2);
    assert_eq!(s.stages[0].map, MapSource::Lightmap);
    assert_eq!(
        s.stages[1].map,
        MapSource::Image("textures/none/missing".into())
    );
}

#[test]
fn malformed_directives_warn_without_failing() {
    let mut lib = ShaderLib::new();
    lib.parse_script(
        "x {\n{\nmap\nblendfunc bogus\nrgbgen const\ntcmod nope\n}\n}",
        "t",
    );
    assert!(lib.get("x").is_some());
    assert!(!lib.warnings.is_empty());
}

fn stage_of(script: &str, name: &str) -> (ShaderLib, Vec<Stage>) {
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "t");
    let stages = lib.get(name).unwrap().stages.clone();
    (lib, stages)
}

#[test]
fn rgbgen_teamcolor_and_lightingidentity() {
    let (lib, st) = stage_of(
        "a {\n{\nmap a.tga\nrgbgen teamcolor 2\n}\n{\nmap b.tga\nrgbgen lightingidentity\n}\n{\nmap c.tga\nrgbgen teamcolorwave 3 sin 0.5 0.5 0 1\n}\n}",
        "a",
    );
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
    assert!(matches!(st[0].rgb_gen, RgbGen::TeamColor(_)));
    assert_eq!(st[1].rgb_gen, RgbGen::IdentityLighting);
}

#[test]
fn distanceramp_and_extra_waveforms_parse() {
    let (lib, st) = stage_of(
        "a {\n{\nmap a.tga\nalphagen distanceramp 0 1 100 200\n}\n{\nmap b.tga\nrgbgen wave invsawtooth 0 1 0 1\n}\n{\nmap c.tga\nrgbgen wave noize 0 1 0 1\n}\n}",
        "a",
    );
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
    assert_eq!(st.len(), 3);
}

#[test]
fn material_without_args_uses_shader_name() {
    let (_, st) = stage_of("textures/m/x {\n{\nmaterial\n}\n}", "textures/m/x");
    assert!(
        st.iter()
            .any(|s| s.map == MapSource::Image("textures/m/x".into()))
    );
}

#[test]
fn decal_blendfunc_is_accepted() {
    let (lib, st) = stage_of("a {\n{\nmap a.tga\nblendfunc decal\n}\n}", "a");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
    assert!(st[0].blend.is_some());
}

#[test]
fn polygonoffset_marks_stages_and_defaults_sort_to_decal() {
    let (lib, st) = stage_of("a {\npolygonoffset\n{\nmap a.tga\n}\n}", "a");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
    assert!(st[0].polygon_offset);
    assert_eq!(lib.resolve("a").sort, Some(4.0));
    let (_, plain) = stage_of("b {\n{\nmap b.tga\n}\n}", "b");
    assert!(!plain[0].polygon_offset);
}

#[test]
fn conditionals_select_branches() {
    let script = "a {\nif ( maxtexturesize > 8192 )\n{\nmap big.tga\n}\nendif\nif deluxe\n{\nmap deluxe.tga\n}\nendif\n{\nmap tail.tga\n}\n}\nb {\ncull none\n}\n";
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "t");
    let maps: Vec<_> = lib
        .get("a")
        .unwrap()
        .stages
        .iter()
        .map(|s| s.map.clone())
        .collect();
    assert!(maps.contains(&MapSource::Image("big.tga".into())));
    assert!(!maps.contains(&MapSource::Image("deluxe.tga".into())));
    assert!(maps.contains(&MapSource::Image("tail.tga".into())));
    assert!(lib.get("b").is_some());
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
}

#[test]
fn bom_is_stripped() {
    let mut lib = ShaderLib::new();
    lib.parse_script("\u{feff}a { cull none }", "t");
    assert!(lib.get("a").is_some());
}

#[test]
fn ignored_directives_are_silent_and_unknown_ones_warn() {
    let mut lib = ShaderLib::new();
    lib.parse_script(
        "a {\nforceoverlays\nnoshadow\nq3map_foo 1\n{\nmap a.tga\nvideomap x\nq3map_bar\n$2\n}\n}\nb {\nbogusdirective\n{\nmap a.tga\nbogusstage\n}\n}",
        "t",
    );
    assert_eq!(lib.warnings.len(), 2, "{:?}", lib.warnings);
    assert!(lib.warnings[0].contains("bogusdirective"));
    assert!(lib.warnings[1].contains("bogusstage"));
}

#[test]
fn templated_arguments_do_not_warn() {
    let mut lib = ShaderLib::new();
    lib.parse_script("a {\n{\nmap $1\nrgbgen $2\n}\n}", "t");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
}

#[test]
fn expands_templates_and_celshade_diffuse_maps() {
    let script = r#"
weapon_Hit_Template
{
    cull none
    {
        map models/weapon_hits/$1/$2.tga
        rgbgen entity
        alphagen entity
        blendfunc GL_SRC_ALPHA GL_ONE
    }
}
models/weapon_hits/gunblade/hit_blastexp
{
    template weapon_Hit_Template gunblade hit_blastexp
}
models/objects/projectile/glauncher/grenade
{
    {
        celshade models/objects/projectile/glauncher/grenade.tga env/cell
    }
    {
        map models/objects/projectile/glauncher/grenade_pulse.tga
        blendfunc add
    }
}
recursive_tpl
{
    template recursive_tpl
}
"#;
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "t");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);

    let hit = lib.get("models/weapon_hits/gunblade/hit_blastexp").unwrap();
    assert_eq!(hit.cull, Cull::None);
    assert_eq!(hit.stages.len(), 1);
    assert_eq!(
        hit.stages[0].map,
        MapSource::Image("models/weapon_hits/gunblade/hit_blastexp.tga".into())
    );
    assert_eq!(hit.stages[0].rgb_gen, RgbGen::Entity);
    assert_eq!(hit.stages[0].alpha_gen, AlphaGen::Entity);
    assert_eq!(
        hit.stages[0].blend,
        Some(Blend {
            src: BlendFactor::SrcAlpha,
            dst: BlendFactor::One,
        })
    );

    let grenade = lib
        .get("models/objects/projectile/glauncher/grenade")
        .unwrap();
    assert_eq!(grenade.stages.len(), 2);
    assert_eq!(
        grenade.stages[0].map,
        MapSource::Image("models/objects/projectile/glauncher/grenade.tga".into())
    );
    assert!(grenade.stages[0].blend.is_none());
    assert!(lib.get("recursive_tpl").unwrap().stages.is_empty());
}

#[test]
fn skips_cubemap_only_stages_and_preserves_blended_or_cutout_materials() {
    let script = r#"
models/mapobjects/teleporter/teleporter_01_b
{
    surfaceparm nolightmap
    if textureCubeMap
    {
        surroundmap env/televoid/void
        rgbgen identity
    }
    endif
    {
        rgbgen vertex
        material models/mapobjects/teleporter/teleporter_01_b.tga
        blendfunc blend
    }
}
textures/wsw_city1/townsign01
{
    surfaceparm nolightmap
    {
        rgbgen vertex
        material textures/wsw_city1/townsign01.tga
        alphafunc GE128
        depthwrite
    }
}
"#;
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "t");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);

    let tele = lib
        .get("models/mapobjects/teleporter/teleporter_01_b")
        .unwrap();
    assert_eq!(tele.stages.len(), 1);
    assert_eq!(
        tele.stages[0].map,
        MapSource::Image("models/mapobjects/teleporter/teleporter_01_b.tga".into())
    );
    assert_eq!(
        tele.stages[0].blend,
        Some(Blend {
            src: BlendFactor::SrcAlpha,
            dst: BlendFactor::OneMinusSrcAlpha,
        })
    );

    let sign = lib.get("textures/wsw_city1/townsign01").unwrap();
    assert_eq!(sign.stages.len(), 1);
    assert_eq!(sign.stages[0].alpha_func, Some(AlphaFunc::Ge128));
    assert!(sign.stages[0].blend.is_none());
}

#[test]
fn nested_templates_expand_and_cycles_are_guarded() {
    let script = r#"
inner_tpl { { map gfx/hud/$1.tga blendfunc blend } }
outer_tpl { template inner_tpl $1 }
test/nested { template outer_tpl icons }
a_tpl { template b_tpl }
b_tpl { template a_tpl }
test/cycle { template a_tpl }
"#;
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "nested");
    let nested = lib.get("test/nested").unwrap();
    assert_eq!(
        nested.stages[0].map,
        MapSource::Image("gfx/hud/icons.tga".into())
    );
    assert!(lib.get("test/cycle").unwrap().stages.is_empty());
    assert!(
        lib.warnings
            .iter()
            .any(|warning| warning.contains("template cycle")),
        "{:?}",
        lib.warnings
    );
}

#[test]
fn warsow_hud_shader_template_patterns_expand() {
    let script = r#"
weaponIcon_HUD_Template { { map gfx/hud/icons/$1.tga blendfunc blend alphagen vertex } }
simpleIcon_HUD_Template { { map gfx/hud/icons/$1.tga blendfunc blend } }
number_HUD_Template { { clampmap gfx/hud/$1.tga blendFunc GL_SRC_ALPHA GL_ONE_MINUS_SRC_ALPHA rgbgen vertex alphagen vertex } }
key_HUD_Template { { clampmap gfx/hud/keys/$1.tga blendfunc blend alphaGen vertex } }
template_HUD_Iconflag_Teamed {
{
clampmap gfx/hud/icons/flags/iconflag
blendFunc GL_SRC_ALPHA GL_ONE_MINUS_SRC_ALPHA
rgbgen teamcolor $1
}
}
template_HUD_Iconflag_State {
{ clampmap gfx/hud/icons/flags/iconflag
}
{ clampmap gfx/hud/icons/$1
}
}
gfx/wtest { template weaponIcon_HUD_Template weapon/rocket }
gfx/stest { template simpleIcon_HUD_Template ammo/pack }
gfx/ntest { template number_HUD_Template sbnums }
gfx/ktest { template key_HUD_Template key_forward }
gfx/fa { template template_HUD_Iconflag_Teamed 2 }
gfx/fb { template template_HUD_Iconflag_Teamed 3 }
gfx/fp { template template_HUD_Iconflag_State pmark }
gfx/fq { template template_HUD_Iconflag_State qmarkuh }
gfx/fr { template template_HUD_Iconflag_State arrowmark }
"#;
    let mut lib = ShaderLib::new();
    lib.parse_script(script, "hud-template-test");
    assert!(lib.warnings.is_empty(), "{:?}", lib.warnings);
    assert!(matches!(
        lib.get("gfx/fa").unwrap().stages[0].rgb_gen,
        RgbGen::TeamColor(2)
    ));
    assert!(matches!(
        lib.get("gfx/fb").unwrap().stages[0].rgb_gen,
        RgbGen::TeamColor(3)
    ));
    assert_eq!(lib.get("gfx/fp").unwrap().stages.len(), 2);
    assert_eq!(
        lib.get("gfx/fq").unwrap().stages[1].map,
        MapSource::Image("gfx/hud/icons/qmarkuh".into())
    );
    assert_eq!(
        lib.get("gfx/fr").unwrap().stages[1].map,
        MapSource::Image("gfx/hud/icons/arrowmark".into())
    );
    assert_eq!(
        lib.get("gfx/ntest").unwrap().stages[0].map,
        MapSource::Image("gfx/hud/sbnums.tga".into())
    );
}
