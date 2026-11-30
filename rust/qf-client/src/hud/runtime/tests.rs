use std::path::Path;

use qf_content::hud::{HudStat, HudStatProvider, HudStmt, load_hud_script, parse_hud_script};
use qf_content::vfs::Vfs;
use qf_sim::combat::{Team, WeaponId};

use crate::hud::weapon::WeaponSnapshot;
use qf_render::canvas::{Canvas, HudDrawCmd};

use super::{BombState, HudEnv, HudExecutor, IMG_BOMB_CARRYING, IMG_BOMB_DROP, ItemTimer};

fn realistic_env() -> HudEnv {
    let mut env = HudEnv::new(1920.0, 1080.0);
    env.health = 100;
    env.armor = 125;
    env.armor_item = qf_content::items::ARMOR_RA;
    env.set_weapon_snapshot(WeaponSnapshot {
        selected: Some(WeaponId::RocketLauncher),
        slots: vec![
            (WeaponId::Gunblade, 0),
            (WeaponId::RocketLauncher, 2),
            (WeaponId::Electrobolt, 8),
        ],
    });
    env.apply_bomb_state(&BombState {
        match_state: "playing".into(),
        team: Some(Team::Alpha),
        score_alpha: 4,
        score_beta: 3,
        clock_ms: 95_000,
        alpha_alive: 4,
        beta_alive: 3,
        is_attacker: true,
        alive: true,
        carrying: true,
        bomb: "planting".into(),
        progress: 0.65,
    });
    env.fps = 144.0;
    env.time_secs = 15.0;
    env.tracker.item_timers.push(ItemTimer {
        item_tag: qf_content::items::ARMOR_RA,
        remaining_secs: 12.0,
        location_id: 400,
        team: 0,
    });
    env
}

fn shaders(canvas: &Canvas) -> Vec<&str> {
    canvas
        .commands
        .iter()
        .filter_map(|command| match command {
            HudDrawCmd::Pic(pic) => Some(pic.shader.as_str()),
            _ => None,
        })
        .collect()
}

fn contains_model_draw(statements: &[HudStmt]) -> bool {
    statements.iter().any(|statement| match statement {
        HudStmt::DrawModelByIndex(_)
        | HudStmt::DrawModelByItemIndex(_)
        | HudStmt::DrawModelByName { .. } => true,
        HudStmt::If { body, .. } => contains_model_draw(body),
        _ => false,
    })
}

fn texts(canvas: &Canvas) -> Vec<&str> {
    canvas
        .commands
        .iter()
        .filter_map(|command| match command {
            HudDrawCmd::Text(text) => Some(text.text.as_str()),
            _ => None,
        })
        .collect()
}

#[test]
fn bomb_state_populates_core_stats_and_transient_tracking() {
    let mut env = realistic_env();
    assert_eq!(env.stat(HudStat::ProgressSelf), 65.0);
    assert_eq!(env.config_strings.get(100), "4");
    assert_eq!(env.config_strings.get(101), "3");
    assert!(env.images.get(env.image_self).is_none());
    env.apply_bomb_state(&BombState {
        bomb: "carried".into(),
        carrying: true,
        ..BombState {
            match_state: "playing".into(),
            team: Some(Team::Alpha),
            score_alpha: 0,
            score_beta: 0,
            clock_ms: 10_000,
            alpha_alive: 1,
            beta_alive: 1,
            is_attacker: true,
            alive: true,
            carrying: true,
            bomb: "carried".into(),
            progress: 0.0,
        }
    });
    assert_eq!(env.stat(HudStat::ImageSelf), IMG_BOMB_CARRYING as f32);
    assert_eq!(env.stat(HudStat::ImageDropItem), IMG_BOMB_DROP as f32);
    assert_eq!(
        env.images.get(IMG_BOMB_CARRYING),
        Some("gfx/bomb/carriericon")
    );

    env.tracker
        .record_pickup(qf_content::items::WEAP_ROCKETLAUNCHER, 10.0);
    assert_eq!(env.tracker.pickup_clock, "00:10");
    env.update_frame(12.9, 0.1);
    assert_ne!(env.stat(HudStat::PickupItem), 0.0);
    env.update_frame(13.0, 0.1);
    assert_eq!(env.stat(HudStat::PickupItem), 0.0);
}

#[test]
fn synthetic_hud_tests_scaling_conditions_lists_tint_and_pic_var() {
    let script = r#"
setScale #NOSCALE
setCursor 100 100
moveCursor -0.5 -0.5
moveCursor 0.5 0.5
setSize 1 1
drawPicByName cursor
if 0.4
drawPicByName bad
endif
ifnot 0.4
drawPicByName good
endif
setScale #DEFAULTSCALE
setCursor 400 300
setAlign #LEFT #TOP
setSize 32 32
drawWeaponIcons 20 0 32 32
setCursor 400 300
setSize 50 20
drawPicVar 50 0 100 1 3 pic_##
if %PICKUP_ITEM
setColor 1 0 0 1
setSize 10 10
drawPicByName pickup
endif
"#;
    let program = parse_hud_script("synthetic", script);
    assert!(program.warnings.is_empty(), "{:?}", program.warnings);
    let mut env = realistic_env();
    env.tracker
        .record_pickup(qf_content::items::WEAP_ROCKETLAUNCHER, env.time_secs);
    let mut canvas = Canvas::default();
    HudExecutor::execute_program(&program, &env, &mut canvas);
    let pictures = shaders(&canvas);
    assert!(pictures.contains(&"cursor"));
    assert!(pictures.contains(&"good"));
    assert!(!pictures.contains(&"bad"));
    assert!(pictures.contains(&"pic_2"));
    assert!(pictures.contains(&"pickup"));
    let cursor = canvas
        .commands
        .iter()
        .find_map(|command| match command {
            HudDrawCmd::Pic(pic) if pic.shader == "cursor" => Some(pic),
            _ => None,
        })
        .unwrap();
    assert_eq!([cursor.x, cursor.y], [100.0, 100.0]);
    let weapon_pics: Vec<_> = canvas
        .commands
        .iter()
        .filter_map(|command| match command {
            HudDrawCmd::Pic(pic) if pic.shader.contains("weapon/") => Some(pic),
            _ => None,
        })
        .collect();
    assert_eq!(weapon_pics.len(), 3);
    assert_eq!(weapon_pics[0].x, 888.0);
    assert_eq!(weapon_pics[1].x, 936.0);
    assert_eq!(weapon_pics[2].x, 984.0);
}

#[test]
fn low_ammo_stat_respects_selection_and_weapon_icons() {
    let mut env = realistic_env();
    assert!(env.low_ammo());
    env.set_weapon_snapshot(WeaponSnapshot {
        selected: Some(WeaponId::Gunblade),
        slots: vec![(WeaponId::Gunblade, 0), (WeaponId::RocketLauncher, 2)],
    });
    assert!(!env.low_ammo());

    let script = parse_hud_script(
        "weapons",
        "setCursor 400 300\nsetSize 32 32\ndrawWeaponIcon\n",
    );
    let mut canvas = Canvas::default();
    HudExecutor::execute_program(&script, &env, &mut canvas);
    assert!(
        shaders(&canvas)
            .iter()
            .any(|name| name.contains("gunblade"))
    );
}

#[test]
fn adem_ammo_warning_compares_numeric_low_ammo_threshold_to_ammo() {
    let warning = parse_hud_script(
        "adem/ammo_warning",
        "if %LOW_AMMO > %AMMO\ndrawPicByName ammo_warning\nendif\n",
    );
    assert!(warning.warnings.is_empty(), "{:?}", warning.warnings);
    let mut env = realistic_env();
    assert_eq!(env.stat(HudStat::LowAmmo), 5.0);

    env.set_weapon_snapshot(WeaponSnapshot {
        selected: Some(WeaponId::RocketLauncher),
        slots: vec![(WeaponId::RocketLauncher, 2)],
    });
    let mut low_canvas = Canvas::default();
    HudExecutor::execute_program(&warning, &env, &mut low_canvas);
    assert!(shaders(&low_canvas).contains(&"ammo_warning"));

    env.set_weapon_snapshot(WeaponSnapshot {
        selected: Some(WeaponId::RocketLauncher),
        slots: vec![(WeaponId::RocketLauncher, 10)],
    });
    let mut full_canvas = Canvas::default();
    HudExecutor::execute_program(&warning, &env, &mut full_canvas);
    assert!(!shaders(&full_canvas).contains(&"ammo_warning"));
}

#[test]
fn unset_race_and_chase_stats_do_not_draw_classic_timers() {
    let env = HudEnv::default();
    assert_eq!(
        env.stat(HudStat::TimeSelf),
        qf_content::hud::constants::NOTSET as f32
    );
    assert_eq!(
        env.stat(HudStat::Chasing),
        qf_content::hud::constants::NOTSET as f32
    );

    let times = parse_hud_script(
        "classic/times",
        r#"if %TIME_SELF != #NOTSET
drawString "00:00.0"
endif
if %TIME_ALPHA != #NOTSET
drawString "00:00.0"
endif
if %TIME_BETA != #NOTSET
drawString "00:00.0"
endif
if %TIME_BEST != #NOTSET
drawString "00:00.0"
endif
if %TIME_RECORD != #NOTSET
drawString "00:00.0"
endif
"#,
    );
    assert!(times.warnings.is_empty(), "{:?}", times.warnings);
    let mut canvas = Canvas::default();
    HudExecutor::execute_program(&times, &env, &mut canvas);
    assert!(!texts(&canvas).contains(&"00:00.0"));
}

#[test]
fn set_vitals_handles_dead_health_and_armor_item() {
    let mut env = HudEnv::default();
    env.set_vitals(false, 0, 0);
    assert_eq!(
        env.stat(HudStat::Health),
        qf_content::hud::constants::NOTSET as f32
    );

    env.set_vitals(true, 100, 100);
    assert_eq!(
        env.stat(HudStat::ArmorItem),
        qf_content::items::ARMOR_YA as f32
    );
}
#[test]
fn weapon_cross_and_3d_models_become_canvas_commands() {
    let mut env = realistic_env();
    env.tracker.trigger_weapon_cross();
    let program = parse_hud_script(
        "models",
        "setCursor 400 300\nsetSize 80 80\ndrawWeaponCross 10 12\ndrawModelByItemIndex 5\n",
    );
    let mut canvas = Canvas::default();
    HudExecutor::execute_program(&program, &env, &mut canvas);
    assert!(!shaders(&canvas).is_empty());
    assert!(!canvas.models_3d.is_empty());
}

#[test]
fn stock_warsow_huds_execute_when_available() {
    let root = Path::new(r"C:\Program Files (x86)\Warsow 2.1\basewsw");
    if !root.is_dir() {
        return;
    }
    let mut vfs = Vfs::new();
    vfs.mount_dir(root);
    if vfs.mount_pk3_dir(root).is_err() {
        return;
    }
    let mut env = realistic_env();
    env.image_self = IMG_BOMB_CARRYING;
    env.image_drop_item = IMG_BOMB_DROP;
    for name in ["adem", "default", "classic", "spec"] {
        let Ok(program) = load_hud_script(&vfs, name) else {
            continue;
        };
        let mut canvas = Canvas::default();
        HudExecutor::execute_program(&program, &env, &mut canvas);
        assert!(
            !canvas.commands.is_empty() || !canvas.models_3d.is_empty(),
            "{name}"
        );
        if name == "adem" {
            let pics = shaders(&canvas);
            assert!(pics.iter().any(|name| name.contains("top_bar")));
            assert!(pics.iter().any(|name| name.contains("weapbox")));
            assert!(pics.iter().any(|name| name.contains("x_timerpanel")));
            assert!(pics.iter().any(|name| name.contains("ammo_bar")));
            assert!(pics.iter().any(|name| name.contains("carriericon")));
            assert!(pics.iter().any(|name| name.contains("weapon/rocket")));
            assert!(pics.iter().any(|name| name.contains("weapon/electro")));
            assert!(pics.iter().any(|name| name.contains("armor/ra")));
            assert!(canvas.commands.iter().any(|command| matches!(command, HudDrawCmd::SbNums(nums) if [100, 125, 2, 8].contains(&nums.value))));
            assert!(canvas.commands.iter().any(
                |command| matches!(command, HudDrawCmd::ProportionalBar(bar) if bar.value == 65)
            ));
            assert!(
                texts(&canvas)
                    .iter()
                    .any(|text| text.contains("01:35") || text.contains("1:35"))
            );
            assert!(
                texts(&canvas)
                    .iter()
                    .any(|text| *text == "4" || *text == "3")
            );
        }
        if name == "classic" {
            assert!(!texts(&canvas).contains(&"00:00.0"));
            if contains_model_draw(&program.statements) {
                assert!(!canvas.models_3d.is_empty());
            }
        }
    }
}
