use qf_content::assets::AssetManager;
use qf_content::sha256::sha256_bytes;
use qf_content::vfs::{Vfs, VfsError};
use std::fs::{self, File};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};

static NEXT_FIXTURE: AtomicU64 = AtomicU64::new(0);

struct Fixture {
    path: PathBuf,
}

impl Fixture {
    fn new(tag: &str) -> Self {
        let target = std::env::var_os("CARGO_TARGET_DIR")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../target"));
        let id = NEXT_FIXTURE.fetch_add(1, Ordering::Relaxed);
        let path = target
            .join("pure-vfs-fixtures")
            .join(format!("{tag}-{}-{id}", std::process::id()));
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).unwrap();
        Self { path }
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

fn write_pk3(path: &Path, files: &[(&str, &[u8])]) {
    let mut zip = zip::ZipWriter::new(File::create(path).unwrap());
    for (name, data) in files {
        zip.start_file(*name, zip::write::SimpleFileOptions::default())
            .unwrap();
        zip.write_all(data).unwrap();
    }
    zip.finish().unwrap();
}

fn tga_1x1(bgr: [u8; 3]) -> Vec<u8> {
    let mut data = vec![0u8; 21];
    data[2] = 2;
    data[12..14].copy_from_slice(&1u16.to_le_bytes());
    data[14..16].copy_from_slice(&1u16.to_le_bytes());
    data[16] = 24;
    data[17] = 0x20;
    data[18..21].copy_from_slice(&bgr);
    data
}

#[test]
fn metadata_streamed_hash_size_basename_and_digest_lookup() {
    let fixture = Fixture::new("metadata-stream");
    let a_path = fixture.path.join("A_allowed.pk3");
    let b_path = fixture.path.join("B_disallowed.pk3");
    write_pk3(&a_path, &[("maps/shared.bsp", b"allowed")]);
    write_pk3(&b_path, &[("maps/shared.bsp", b"disallowed")]);

    let a_bytes = fs::read(&a_path).unwrap();
    let b_bytes = fs::read(&b_path).unwrap();
    let mut vfs = Vfs::new();
    assert_eq!(vfs.mount_pk3(&a_path).unwrap(), 1);
    assert_eq!(vfs.mount_pk3(&b_path).unwrap(), 1);

    let a_digest = sha256_bytes(&a_bytes);
    let b_digest = sha256_bytes(&b_bytes);
    assert_eq!(vfs.mounted_paks().len(), 2);

    let a = &vfs.mounted_paks()[0];
    assert_eq!(a.pak_name, "A_allowed.pk3");
    assert_eq!(a.path, a_path.canonicalize().unwrap());
    assert_eq!(a.size_bytes, a_bytes.len() as u64);
    assert_eq!(a.sha256, a_digest);

    let b = &vfs.mounted_paks()[1];
    assert_eq!(b.pak_name, "B_disallowed.pk3");
    assert_eq!(b.path, b_path.canonicalize().unwrap());
    assert_eq!(b.size_bytes, b_bytes.len() as u64);
    assert_eq!(b.sha256, b_digest);

    assert_eq!(vfs.pak_by_sha256(&a_digest), Some(a));
    assert_eq!(vfs.pak_by_sha256(&b_digest), Some(b));
    assert_eq!(vfs.pak_by_sha256(&[0xA5; 32]), None);
    assert_eq!(vfs.read("MAPS\\SHARED.BSP").unwrap(), b"disallowed");
}

#[test]
fn pure_allowed_b_disallowed_loose_last_and_reverse_mount_order() {
    let fixture = Fixture::new("pure-mount-order");
    let allowed_path = fixture.path.join("allowed.pk3");
    let blocked_path = fixture.path.join("blocked.pk3");
    write_pk3(&allowed_path, &[("maps/arena.bsp", b"A")]);
    write_pk3(&blocked_path, &[("MAPS\\ARENA.BSP", b"B")]);

    let loose = fixture.path.join("loose");
    fs::create_dir_all(loose.join("maps")).unwrap();
    fs::write(loose.join("maps/arena.bsp"), b"loose").unwrap();

    let allowed_digest = sha256_bytes(&fs::read(&allowed_path).unwrap());
    let blocked_digest = sha256_bytes(&fs::read(&blocked_path).unwrap());

    let mut vfs = Vfs::new();
    vfs.mount_pk3(&allowed_path).unwrap();
    vfs.mount_dir(&loose);
    vfs.mount_pk3(&blocked_path).unwrap();
    vfs.set_pure_paks(Some(&[allowed_digest]));

    assert!(vfs.is_pure());
    assert!(vfs.exists("\\MAPS\\ARENA.BSP"));
    assert_eq!(vfs.read("/Maps/Arena.bsp").unwrap(), b"A");
    assert_eq!(vfs.list("MAPS/"), vec!["maps/arena.bsp"]);

    vfs.set_pure_paks(Some(&[blocked_digest]));
    assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"B");

    vfs.set_pure_paks(Some(&[]));
    assert!(vfs.is_pure());
    assert!(!vfs.exists("maps/arena.bsp"));
    assert!(matches!(
        vfs.read("maps/arena.bsp"),
        Err(VfsError::NotFound(_))
    ));
    assert!(vfs.list("maps/").is_empty());

    vfs.set_pure_paks(None);
    assert!(!vfs.is_pure());
    assert_eq!(vfs.read("maps/arena.bsp").unwrap(), b"B");

    let mut reverse = Vfs::new();
    reverse.mount_pk3(&blocked_path).unwrap();
    reverse.mount_dir(&loose);
    reverse.mount_pk3(&allowed_path).unwrap();
    reverse.set_pure_paks(Some(&[allowed_digest]));
    assert_eq!(reverse.read("maps/arena.bsp").unwrap(), b"A");

    reverse.set_pure_paks(Some(&[blocked_digest]));
    assert_eq!(reverse.read("maps/arena.bsp").unwrap(), b"B");
}

#[test]
fn exists_read_list_agree_for_restricted_categories_and_client_exceptions() {
    let fixture = Fixture::new("pure-categories");
    let loose = fixture.path.join("loose");
    let names = [
        "maps/a.bsp",
        "models/a.md3",
        "scripts/a.shader",
        "textures/a.tga",
        "sounds/a.ogg",
        "sound/a.ogg",
        "gfx/a.tga",
        "gfx/hud_extra/a.tga",
        "gfx/hud/a.tga",
        "huds/a.hud",
    ];
    for name in names {
        let path = loose.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, b"loose").unwrap();
    }

    let mut vfs = Vfs::new();
    vfs.mount_dir(&loose);
    vfs.set_pure_paks(Some(&[]));

    for name in [
        "Maps\\A.BSP",
        "models/a.md3",
        "scripts/a.shader",
        "textures/a.tga",
        "SOUNDS/A.OGG",
        "Sound/A.OGG",
        "gfx/a.tga",
        "gfx/hud_extra/a.tga",
    ] {
        assert!(!vfs.exists(name), "{name} must be pure-restricted");
        assert!(matches!(vfs.read(name), Err(VfsError::NotFound(_))));
    }

    for name in ["gfx/hud/a.tga", "huds/a.hud"] {
        assert!(vfs.exists(name), "{name} must remain available");
        assert_eq!(vfs.read(name).unwrap(), b"loose");
    }

    assert_eq!(vfs.list(""), vec!["gfx/hud/a.tga", "huds/a.hud"]);
    assert_eq!(vfs.list("gfx/"), vec!["gfx/hud/a.tga"]);
    assert!(vfs.list("maps/").is_empty());

    vfs.set_pure_paks(None);
    assert_eq!(vfs.read("/Maps\\A.BSP").unwrap(), b"loose");
    assert_eq!(vfs.read("SOUNDS/A.OGG").unwrap(), b"loose");
}

#[test]
fn duplicate_normalized_names_keep_latest_entry_and_prefix_is_deduplicated() {
    let fixture = Fixture::new("duplicates");
    let path = fixture.path.join("duplicates.pk3");
    write_pk3(
        &path,
        &[
            ("Maps\\Arena.BSP", b"first"),
            ("maps/arena.bsp", b"second"),
            ("maps/other.bsp", b"other"),
        ],
    );

    let mut vfs = Vfs::new();
    assert_eq!(vfs.mount_pk3(&path).unwrap(), 3);
    assert_eq!(vfs.read("/MAPS\\ARENA.BSP").unwrap(), b"second");
    assert_eq!(vfs.list("maps/"), vec!["maps/arena.bsp", "maps/other.bsp"]);
}

#[test]
fn missing_and_bad_archive_mount_leave_no_partial_state() {
    let fixture = Fixture::new("bad-mount");
    let missing = fixture.path.join("missing.pk3");
    let bad = fixture.path.join("bad.pk3");
    fs::write(&bad, b"this is not a zip archive").unwrap();

    let mut vfs = Vfs::new();
    assert!(matches!(vfs.mount_pk3(&missing), Err(VfsError::Io(_))));
    assert!(vfs.mounted_paks().is_empty());
    assert!(!vfs.exists("maps/arena.bsp"));

    assert!(matches!(vfs.mount_pk3(&bad), Err(VfsError::Zip(_))));
    assert!(vfs.mounted_paks().is_empty());
    assert!(vfs.list("").is_empty());

    let good = fixture.path.join("good.pk3");
    write_pk3(&good, &[("maps/good.bsp", b"good")]);
    vfs.mount_pk3(&good).unwrap();
    assert_eq!(vfs.mounted_paks().len(), 1);
    assert!(matches!(vfs.mount_pk3(&bad), Err(VfsError::Zip(_))));
    assert_eq!(vfs.mounted_paks().len(), 1);
    assert_eq!(vfs.read("maps/good.bsp").unwrap(), b"good");
}

#[test]
fn asset_manager_invalidates_failed_and_success_cache_and_resets_shaders() {
    let fixture = Fixture::new("asset-manager-cache");
    let first = fixture.path.join("first.pk3");
    let later = fixture.path.join("later.pk3");
    let red = tga_1x1([10, 20, 30]);
    let blue = tga_1x1([200, 100, 50]);
    write_pk3(
        &first,
        &[
            ("textures/cache.tga", &red),
            (
                "scripts/test.shader",
                b"test/one { { map textures/cache.tga } }",
            ),
        ],
    );
    write_pk3(&later, &[("textures/later.tga", &blue)]);

    let mut manager = AssetManager::new();

    assert!(manager.image("textures/later").is_err());
    assert!(manager.image("textures/later").is_err());
    manager.mount_pk3(&later).unwrap();
    let recovered = manager.image("textures/later").unwrap();
    assert_eq!(recovered.width, 1);
    assert_eq!(recovered.height, 1);

    manager.mount_pk3(&first).unwrap();
    let cached = manager.image("textures/cache").unwrap();
    assert_eq!(cached.pixels, vec![30, 20, 10, 255]);
    let cached_again = manager.image("textures/cache").unwrap();
    assert_eq!(cached_again.pixels, cached.pixels);

    assert_eq!(manager.load_shaders(), 1);
    assert!(manager.shader("test/one").is_some());

    manager.set_pure_paks(Some(&[]));
    assert!(manager.vfs().is_pure());
    assert!(manager.image("textures/cache").is_err());
    assert!(manager.shader("test/one").is_none());

    manager.set_pure_paks(None);
    assert!(!manager.vfs().is_pure());
    assert_eq!(
        manager.image("textures/cache").unwrap().pixels,
        vec![30, 20, 10, 255]
    );
    assert_eq!(manager.load_shaders(), 1);
    assert!(manager.shader("test/one").is_some());
}

#[test]
fn asset_manager_vfs_mut_access_and_mount_metadata_match_public_api() {
    let fixture = Fixture::new("asset-manager-vfs");
    let path = fixture.path.join("public-api.pk3");
    write_pk3(&path, &[("gfx/hud/status.tga", b"not-an-image")]);

    let mut manager = AssetManager::new();
    manager.mount_pk3(&path).unwrap();
    assert_eq!(manager.mounted_paks().len(), 1);
    assert_eq!(manager.vfs().mounted_paks(), manager.mounted_paks());
    assert!(manager.exists("GFX\\HUD\\STATUS.TGA"));
    assert_eq!(manager.read("gfx/hud/status.tga").unwrap(), b"not-an-image");

    manager.vfs_mut().set_pure_paks(Some(&[]));
    assert!(manager.vfs().is_pure());
    assert!(manager.exists("gfx/hud/status.tga"));
    manager.vfs_mut().set_pure_paks(None);
    assert!(!manager.vfs().is_pure());
}
