use std::path::PathBuf;

use qf_content::hud::list_hud_scripts;
use qf_content::hud::load_hud_script;
use qf_content::shader::ShaderLib;
use qf_content::vfs::Vfs;

#[test]
fn warsow_huds_and_shader_templates_load() {
    let root = std::env::var("WARSOW_BASEWSW")
        .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into());
    let root = PathBuf::from(root);
    if !root.is_dir() {
        return;
    }
    let mut vfs = Vfs::new();
    vfs.mount_pk3_dir(&root).expect("mount basewsw");
    let names = list_hud_scripts(&vfs);
    for required in ["adem", "classic", "default", "default_touch", "spec"] {
        assert!(
            names.iter().any(|name| name == required),
            "missing {required}: {names:?}"
        );
    }
    for name in ["adem", "classic", "default", "default_touch", "spec"] {
        let program = load_hud_script(&vfs, name).expect(name);
        assert!(
            program.warnings.is_empty(),
            "{name}: {:?}",
            program.warnings
        );
    }
    let adem = load_hud_script(&vfs, "adem").unwrap();
    for path in [
        "gfx/hud/adem/weapbox",
        "gfx/hud/x_timerpanel",
        "gfx/hud/default/top_bar",
        "gfx/hud/default/ammo_bar",
    ] {
        assert!(
            adem.precached_images.iter().any(|asset| asset == path),
            "missing {path}"
        );
    }
    let mut shaders = ShaderLib::new();
    shaders.load_vfs(&vfs);
    for name in [
        "gfx/hud/icons/weapon/rocket",
        "gfx/hud/icons/armor/ra",
        "gfx/hud/icons/health/100",
        "gfx/hud/icons/flags/iconflag_alpha",
        "gfx/hud/icons/flags/iconflag_stolen",
        "gfx/hud/sbnums",
    ] {
        let shader = shaders
            .get(name)
            .unwrap_or_else(|| panic!("missing shader {name}; warnings: {:?}", shaders.warnings));
        assert!(!shader.stages.is_empty(), "empty shader {name}");
    }
}
