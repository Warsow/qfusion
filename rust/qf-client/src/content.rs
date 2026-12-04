//! BSP/PK3 map loading and Warsow content mounting.
//!
//! [`crate::content::LoadedMap`] owns the parsed BSP, generated world mesh, stable map identity, initial
//! noclip spawn, and optional source PK3 path.  The standalone helpers mount content packs,
//! load shader scripts, and expose minimap/light/tracing/spawn utilities for the application
//! and headless screenshot paths.
//!
//! # Example
//!
//! ```
//! use qf_client::content::default_game_dirs;
//!
//! let dirs = default_game_dirs();
//! assert!(!dirs.is_empty());
//! ```

use std::path::{Path, PathBuf};
use std::sync::Arc;

use qf_content::assets::AssetManager;
use qf_content::assets::paths;
use qf_content::bsp::lightgrid::GridLight;
use qf_content::bsp::{Bsp, WorldMesh, read_pk3_bsp};
use qf_math::Vec3;
use qf_sim::entities::{EntityAssetRequirements, MapEntities, MapSpawnFilter, MoverPose};
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{CONTENTS_SOLID, PmoveWorld};
use qf_sim::recording::MapIdentity;

/// Return ordered Warsow content roots and the managed QFusion download cache.
///
/// Search order is the stock install root(s), user Warsow roots, then the managed
/// QFusion cache. Paths are candidates only; this function never creates directories.
pub fn default_game_dirs() -> Vec<PathBuf> {
    default_game_dirs_for(
        cfg!(windows),
        std::env::var_os("APPDATA").as_deref(),
        std::env::var_os("HOME").as_deref(),
        crate::config::paths::downloads_dir(),
    )
}

fn default_game_dirs_for(
    is_windows: bool,
    appdata: Option<&std::ffi::OsStr>,
    home: Option<&std::ffi::OsStr>,
    managed_cache: Option<PathBuf>,
) -> Vec<PathBuf> {
    let mut dirs = if is_windows {
        vec![PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw")]
    } else {
        vec![
            PathBuf::from("/usr/share/games/warsow/basewsw"),
            PathBuf::from("/usr/local/share/games/warsow/basewsw"),
        ]
    };

    if let Some(appdata) = appdata {
        let user_warsow = PathBuf::from(appdata).join("Warsow 2.1");
        dirs.push(user_warsow.join("basewsw"));
        dirs.push(user_warsow.join("downloads").join("basewsw"));
    }

    if !is_windows && let Some(home) = home {
        let user_warsow = PathBuf::from(home)
            .join(".local")
            .join("share")
            .join("warsow-2.1");
        dirs.push(user_warsow.join("basewsw"));
        dirs.push(user_warsow.join("downloads").join("basewsw"));
    }

    if let Some(managed_cache) = managed_cache {
        dirs.push(managed_cache);
    }
    dirs
}

/// Mount existing default roots, explicit game directories, and an optional map PK3.
///
/// Defaults are always mounted first, even when game_dirs is non-empty. Explicit roots
/// follow in caller order and therefore override defaults; the map PK3 is mounted last and
/// has highest precedence. Only existing directories are mounted. Directory/pack errors are
/// logged and do not produce a Result. Duplicate roots are intentionally mounted again
/// at their later position to preserve VFS precedence.
pub fn mount_content(game_dirs: &[PathBuf], map_pk3: Option<&Path>) -> AssetManager {
    let defaults = default_game_dirs();
    mount_content_with_dirs(&defaults, game_dirs, map_pk3)
}

fn mount_content_with_dirs(
    defaults: &[PathBuf],
    game_dirs: &[PathBuf],
    map_pk3: Option<&Path>,
) -> AssetManager {
    let mut assets = AssetManager::new();
    for dir in defaults.iter().chain(game_dirs).filter(|dir| dir.is_dir()) {
        match assets.mount_pk3_dir(dir) {
            Ok(packs) => tracing::info!(packs, directory = %dir.display(), "content packs mounted"),
            Err(error) => {
                tracing::warn!(directory = %dir.display(), %error, "cannot mount content directory")
            }
        }
    }
    if let Some(pk3) = map_pk3
        && let Err(error) = assets.mount_pk3(pk3)
    {
        tracing::warn!(path = %pk3.display(), %error, "cannot mount map pack");
    }
    assets
}

/// Mount content and load shader scripts into a new asset manager.
///
/// This calls [`mount_content`] and then `AssetManager::load_shaders`.  Shader script counts
/// and warnings are logged; `QF_SHADER_WARNINGS` additionally prints every shader warning.
pub fn load_content(game_dirs: &[PathBuf], map_pk3: Option<&Path>) -> AssetManager {
    let mut assets = mount_content(game_dirs, map_pk3);
    let scripts = assets.load_shaders();
    tracing::info!(
        scripts,
        warnings = assets.shader_warnings().len(),
        "shader scripts loaded"
    );
    if std::env::var_os("QF_SHADER_WARNINGS").is_some() {
        for warning in assets.shader_warnings() {
            tracing::warn!(%warning, "shader script warning");
        }
    }
    assets
}

/// Capture-site icon data extracted for a map minimap.
#[derive(Clone, Debug, PartialEq)]
pub struct MapSiteIcon {
    /// Entity origin in world space.
    pub origin: Vec3,
    /// Minimap icon shader path.
    pub shader: String,
    /// Icon size in HUD pixels.
    pub size: f32,
    /// RGBA tint in the range typically used by canvas rendering.
    pub color: [f32; 4],
}

/// Visible world item marker data for a map minimap.
#[derive(Clone, Debug, PartialEq)]
pub struct MapItemMarker {
    /// Entity/item origin in world space.
    pub origin: Vec3,
    /// Stable item asset tag.
    pub item_tag: i32,
}

/// A fully prepared map for session creation and rendering.
pub struct LoadedMap {
    /// Parsed BSP shared by simulation and renderer.
    pub bsp: Arc<Bsp>,
    /// Generated mesh for model 0 and world rendering.
    pub world_mesh: WorldMesh,
    /// Stable BSP identity used for recordings and content lookup.
    pub identity: MapIdentity,
    /// Initial noclip-friendly player position and angles.
    pub initial_spawn: NoclipPlayer,
    /// Source PK3 path when the input was a PK3, otherwise `None`.
    pub map_pk3: Option<PathBuf>,
}

impl LoadedMap {
    /// Load a BSP file or PK3 entry and prepare it for rendering and simulation.
    ///
    /// PK3 inputs use entry when supplied; otherwise PK3 loading may auto-detect an entry.
    /// Filesystem-independent map identity and BSP parsing are followed by initial spawn
    /// extraction and model-0 world mesh generation.
    ///
    /// # Errors
    ///
    /// Returns a string describing PK3 entry/input failures, filesystem read failures, invalid
    /// BSP data, missing initial spawn, or missing model-0 mesh data.
    pub fn load(input: &Path, entry: Option<&str>) -> Result<Self, String> {
        let is_pk3 = input
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"));
        let (map_entry, data) = if is_pk3 {
            read_pk3_bsp(input, entry)?
        } else {
            let stem = input
                .file_stem()
                .and_then(|stem| stem.to_str())
                .unwrap_or("map");
            (
                paths::map_bsp(stem),
                std::fs::read(input).map_err(|error| format!("{}: {error}", input.display()))?,
            )
        };
        let map_pk3 = is_pk3.then(|| input.to_path_buf());
        Self::prepare(&map_entry, data, map_pk3, &input.display().to_string())
    }

    /// Read and prepare a BSP entry from an already-mounted virtual filesystem.
    ///
    /// map_pk3 records optional source provenance only; it does not change VFS lookup or
    /// mount the archive again. The exact entry name and bytes selected by VFS precedence are
    /// used to compute the map identity.
    ///
    /// # Errors
    ///
    /// Returns a descriptive VFS read error, or a string describing invalid BSP data, a
    /// missing initial spawn, or missing model-0 mesh data.
    pub fn from_vfs(
        vfs: &qf_content::vfs::Vfs,
        map_entry: &str,
        map_pk3: Option<PathBuf>,
    ) -> Result<Self, String> {
        let data = vfs
            .read(map_entry)
            .map_err(|error| format!("failed to read map entry '{map_entry}' from VFS: {error}"))?;
        let input = format!("VFS entry {map_entry}");
        Self::prepare(map_entry, data, map_pk3, &input)
    }

    fn prepare(
        map_entry: &str,
        data: Vec<u8>,
        map_pk3: Option<PathBuf>,
        input: &str,
    ) -> Result<Self, String> {
        let bsp = Bsp::parse(&data).map_err(|error| error.to_string())?;
        let map_name = Path::new(map_entry)
            .file_stem()
            .and_then(|stem| stem.to_str())
            .unwrap_or("map")
            .to_owned();
        let identity = MapIdentity::of_bsp(&map_name, map_entry, &data);
        let initial_spawn =
            NoclipPlayer::spawn(&bsp.parsed_entities).map_err(|error| error.to_string())?;
        let world_mesh = bsp.model_mesh(0).map_err(|error| error.to_string())?;
        tracing::info!(
            input,
            vertices = world_mesh.positions.len(),
            triangles = world_mesh.indices.len() / 3,
            skipped_faces = world_mesh.skipped_faces,
            "map loaded"
        );
        if let Some((mins, maxs)) = world_mesh.bounds() {
            tracing::info!(?mins, ?maxs, "world bounds");
        }
        for diagnostic in &bsp.diagnostics {
            tracing::warn!(%diagnostic, "BSP diagnostic");
        }
        Ok(Self {
            bsp: Arc::new(bsp),
            world_mesh,
            identity,
            initial_spawn,
            map_pk3,
        })
    }

    /// Return the stable map identity.
    pub fn identity(&self) -> &MapIdentity {
        &self.identity
    }
    /// Return the source PK3 path if this map was loaded from one.
    pub fn map_pk3(&self) -> Option<&Path> {
        self.map_pk3.as_deref()
    }
    /// Return the initial noclip spawn used before or for session setup.
    pub fn initial_spawn(&self) -> &NoclipPlayer {
        &self.initial_spawn
    }

    /// Return the first BSP model's `(mins, maxs)` bounds, if present.
    pub fn world_bounds(&self) -> Option<(Vec3, Vec3)> {
        self.bsp
            .models
            .first()
            .map(|model| (Vec3::from_array(model.mins), Vec3::from_array(model.maxs)))
    }

    /// Return generated world-mesh bounds as arrays, if the mesh has bounds.
    pub fn mesh_bounds(&self) -> Option<([f32; 3], [f32; 3])> {
        self.world_mesh.bounds()
    }

    /// Return whether an image exists at `minimaps/<map identity name>`.
    pub fn has_minimap_texture(&self, assets: &AssetManager) -> bool {
        assets.has_image(&format!("minimaps/{}", self.identity.name))
    }

    /// Extract configured capture-area indicator icons for map UI/minimaps.
    ///
    /// Entity classes `misc_capture_area_indicator` and `capture_area_indicator` are considered.
    /// Explicit letter/indicator keys select A-D shaders; otherwise fallback A-D letters are
    /// assigned in entity iteration order up to D.
    pub fn minimap_sites(&self) -> Vec<MapSiteIcon> {
        let mut site_index = 0;
        self.bsp
            .parsed_entities
            .iter()
            .filter_map(|entity| {
                let class = entity.get("classname")?;
                if !class.eq_ignore_ascii_case("misc_capture_area_indicator")
                    && !class.eq_ignore_ascii_case("capture_area_indicator")
                {
                    return None;
                }
                let fallback = match site_index {
                    0 => "a",
                    1 => "b",
                    2 => "c",
                    3 => "d",
                    _ => return None,
                };
                site_index += 1;
                let explicit = ["indicator", "letter", "targetname", "target"]
                    .iter()
                    .find_map(|key| entity.get(key))
                    .map(|value| value.trim().to_ascii_lowercase());
                let shader = match explicit.as_deref().unwrap_or(fallback) {
                    "a" => "gfx/bomb/minimap_a",
                    "b" => "gfx/bomb/minimap_b",
                    "c" => "gfx/hud/capture_c",
                    "d" => "gfx/hud/capture_d",
                    _ => return None,
                };
                Some(MapSiteIcon {
                    origin: entity
                        .get("origin")
                        .and_then(Vec3::parse)
                        .unwrap_or(Vec3::ZERO),
                    shader: shader.to_owned(),
                    size: 18.0,
                    color: [1.0; 4],
                })
            })
            .collect()
    }

    /// Match visible entity asset requirements to BSP entities and yield minimap item markers.
    ///
    /// Invisible requirements and requirements without an entity lump index/origin, or whose
    /// classname is not recognized as an item, are omitted.
    pub fn minimap_items(&self, requirements: &[EntityAssetRequirements]) -> Vec<MapItemMarker> {
        requirements
            .iter()
            .filter(|requirement| requirement.visible)
            .filter_map(|requirement| {
                let entity = self.bsp.parsed_entities.get(requirement.lump_index)?;
                let item = qf_content::items::item_by_classname(entity.get("classname")?)?;
                Some(MapItemMarker {
                    origin: requirement.origin?,
                    item_tag: item.tag,
                })
            })
            .collect()
    }

    /// Sample the BSP light grid at a dynamic-prop origin.
    pub fn sample_prop_light(&self, origin: Vec3) -> GridLight {
        qf_render::map::sample_prop_light(&self.bsp.lightgrid, origin)
    }

    /// Return whether a zero-sized BSP trace from `from` to `to` intersects solid geometry.
    ///
    /// This uses the solid contents mask and reports true only when the trace fraction is
    /// less than `1.0` (a collision occurred before the destination).
    pub fn trace_solid(&self, from: Vec3, to: Vec3) -> bool {
        BspWorld::new(&self.bsp)
            .trace(from, Vec3::ZERO, Vec3::ZERO, to, CONTENTS_SOLID)
            .fraction
            < 1.0
    }

    /// Build renderer map data for the current BSP, mesh, and mover poses.
    pub fn render_map_data<'a>(
        &'a self,
        mover_poses: &[MoverPose],
    ) -> qf_render::map::RenderMapData<'a> {
        qf_render::map::RenderMapData::from_bsp(&self.bsp, &self.world_mesh, mover_poses)
    }

    /// Spawn map entities with a caller-provided, transient filter.
    pub fn spawn_filter_entities(&self, filter: &MapSpawnFilter) -> MapEntities {
        log_spawn_warnings(MapEntities::spawn_with_filter(
            &self.bsp.parsed_entities,
            &*self.bsp,
            filter,
        ))
    }

    /// Spawn a presentation-only superset for a custom server gametype.
    ///
    /// The server does not replicate the custom script's map-spawn filter. Remove
    /// the map's mode/team exclusion keys and enable generic pickups to build
    /// candidates, then leave visibility decisions to the authoritative server.
    pub fn spawn_custom_candidate_entities(&self) -> MapEntities {
        let candidates = custom_candidate_entity_lump(&self.bsp.parsed_entities);
        let filter = MapSpawnFilter::free_for_all();
        log_spawn_warnings(MapEntities::spawn_with_filter(
            &candidates,
            &*self.bsp,
            &filter,
        ))
    }
    /// Return a clone of the shared BSP `Arc`.
    pub fn bsp_arc(&self) -> Arc<Bsp> {
        Arc::clone(&self.bsp)
    }
    /// Borrow the parsed BSP.
    pub fn bsp(&self) -> &Bsp {
        &self.bsp
    }
    /// Borrow the generated world mesh.
    pub fn world_mesh(&self) -> &WorldMesh {
        &self.world_mesh
    }
}

fn custom_candidate_entity_lump(
    source: &[qf_content::bsp::entities::Entity],
) -> Vec<qf_content::bsp::entities::Entity> {
    let mut candidates = source.to_vec();
    for entity in &mut candidates {
        entity.properties.retain(|(key, _)| {
            !["gametype", "not_gametype", "notfree", "notduel", "notteam"]
                .iter()
                .any(|excluded| key.eq_ignore_ascii_case(excluded))
        });
    }
    candidates
}
fn log_spawn_warnings(map: MapEntities) -> MapEntities {
    for warning in map.warnings() {
        tracing::warn!(entity = warning.entity, classname = %warning.classname, reason = warning.reason, "map entity spawn warning");
    }
    map
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::vfs::Vfs;
    use std::fs;
    use std::sync::atomic::{AtomicU64, Ordering};

    static FIXTURE_SEQUENCE: AtomicU64 = AtomicU64::new(0);

    struct FixtureDirectory(PathBuf);

    impl FixtureDirectory {
        fn new(label: &str) -> Self {
            let target = std::env::var_os("CARGO_TARGET_DIR")
                .map(PathBuf::from)
                .or_else(|| {
                    std::env::current_exe()
                        .ok()?
                        .parent()
                        .map(Path::to_path_buf)
                })
                .unwrap_or_else(|| PathBuf::from("target"));
            let sequence = FIXTURE_SEQUENCE.fetch_add(1, Ordering::Relaxed);
            let path = target
                .join("qf-client-content-tests")
                .join(format!("{label}-{}-{sequence}", std::process::id()));
            fs::create_dir_all(&path).expect("create content fixture directory");
            Self(path)
        }

        fn path(&self) -> &Path {
            &self.0
        }
    }

    impl Drop for FixtureDirectory {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn custom_candidate_lump_strips_only_mode_and_team_exclusions() {
        let source = vec![qf_content::bsp::entities::Entity {
            properties: vec![
                ("classname".into(), "func_door".into()),
                ("GAMETYPE".into(), "bomb".into()),
                ("not_gametype".into(), "freeplay".into()),
                ("notfree".into(), "1".into()),
                ("notduel".into(), "1".into()),
                ("notteam".into(), "1".into()),
                ("origin".into(), "1 2 3".into()),
            ],
        }];

        let candidates = custom_candidate_entity_lump(&source);
        assert_eq!(
            candidates[0].properties,
            vec![
                ("classname".into(), "func_door".into()),
                ("origin".into(), "1 2 3".into()),
            ]
        );
        assert_eq!(source[0].properties.len(), 7);
    }
    #[test]
    fn default_roots_follow_platform_and_environment_order_without_mutating_env() {
        let managed = PathBuf::from(r"C:\fixtures\managed-cache");
        let windows_appdata = PathBuf::from(r"C:\Users\Tester\AppData\Roaming");
        let windows_home = PathBuf::from(r"C:\Users\Tester");
        let windows = default_game_dirs_for(
            true,
            Some(windows_appdata.as_os_str()),
            Some(windows_home.as_os_str()),
            Some(managed.clone()),
        );
        assert_eq!(
            windows,
            vec![
                PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw"),
                windows_appdata.join("Warsow 2.1").join("basewsw"),
                windows_appdata
                    .join("Warsow 2.1")
                    .join("downloads")
                    .join("basewsw"),
                managed.clone(),
            ]
        );

        let appdata = windows_appdata;
        let home = PathBuf::from(r"/home/tester");
        let unix = default_game_dirs_for(
            false,
            Some(appdata.as_os_str()),
            Some(home.as_os_str()),
            Some(managed.clone()),
        );
        assert_eq!(
            unix,
            vec![
                PathBuf::from("/usr/share/games/warsow/basewsw"),
                PathBuf::from("/usr/local/share/games/warsow/basewsw"),
                appdata.join("Warsow 2.1").join("basewsw"),
                appdata.join("Warsow 2.1").join("downloads").join("basewsw"),
                home.join(".local/share/warsow-2.1/basewsw"),
                home.join(".local/share/warsow-2.1/downloads/basewsw"),
                managed.clone(),
            ]
        );

        assert_eq!(
            default_game_dirs_for(false, None, None, None),
            vec![
                PathBuf::from("/usr/share/games/warsow/basewsw"),
                PathBuf::from("/usr/local/share/games/warsow/basewsw"),
            ]
        );
        assert_eq!(
            default_game_dirs_for(true, None, None, Some(managed.clone())),
            vec![
                PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw"),
                managed,
            ]
        );
    }

    #[test]
    fn explicit_roots_add_to_defaults_and_map_pack_wins_last() {
        let fixture = FixtureDirectory::new("mount-order");
        let cache = fixture.path().join("managed-downloads").join("basewsw");
        let explicit = fixture.path().join("explicit");
        fs::create_dir_all(&cache).unwrap();
        fs::create_dir_all(&explicit).unwrap();

        let default_pack = cache.join("defaults.pk3");
        let explicit_pack = explicit.join("explicit.pk3");
        let map_pack = fixture.path().join("map.pk3");
        write_pk3(
            &default_pack,
            &[
                ("priority.txt", b"managed-cache"),
                ("cache-only.txt", b"cached"),
            ],
        );
        write_pk3(
            &explicit_pack,
            &[
                ("priority.txt", b"explicit"),
                ("explicit-only.txt", b"explicit"),
            ],
        );
        write_pk3(&map_pack, &[("priority.txt", b"map-pack")]);

        let defaults = default_game_dirs_for(false, None, None, Some(cache));
        let assets =
            mount_content_with_dirs(&defaults, std::slice::from_ref(&explicit), Some(&map_pack));
        let without_map = mount_content_with_dirs(&defaults, std::slice::from_ref(&explicit), None);
        assert_eq!(without_map.read("priority.txt").unwrap(), b"explicit");
        assert_eq!(assets.read("cache-only.txt").unwrap(), b"cached");
        assert_eq!(assets.read("explicit-only.txt").unwrap(), b"explicit");
        assert_eq!(assets.read("priority.txt").unwrap(), b"map-pack");

        let missing = fixture.path().join("does-not-exist");
        let map_only = mount_content_with_dirs(
            std::slice::from_ref(&missing),
            std::slice::from_ref(&missing),
            Some(&map_pack),
        );
        assert_eq!(map_only.read("priority.txt").unwrap(), b"map-pack");
        assert!(map_only.read("cache-only.txt").is_err());
    }

    #[test]
    fn loaded_map_from_vfs_matches_file_preparation_and_preserves_provenance() {
        let fixture = FixtureDirectory::new("from-vfs");
        let maps = fixture.path().join("maps");
        fs::create_dir_all(&maps).unwrap();
        let map_path = maps.join("tiny.bsp");
        fs::write(&map_path, tiny_bsp("1 2 3")).unwrap();

        let loaded_from_file = LoadedMap::load(&map_path, None).unwrap();
        let mut vfs = Vfs::new();
        vfs.mount_dir(fixture.path());
        let provenance = PathBuf::from("downloaded/tiny.pk3");
        let loaded_from_vfs =
            LoadedMap::from_vfs(&vfs, "maps/tiny.bsp", Some(provenance.clone())).unwrap();

        assert_eq!(loaded_from_vfs.identity, loaded_from_file.identity);
        assert_eq!(
            loaded_from_vfs.initial_spawn,
            loaded_from_file.initial_spawn
        );
        assert_eq!(
            loaded_from_vfs.world_mesh.positions,
            loaded_from_file.world_mesh.positions
        );
        assert_eq!(
            loaded_from_vfs.world_mesh.indices,
            loaded_from_file.world_mesh.indices
        );
        assert_eq!(
            loaded_from_vfs.world_mesh.skipped_faces,
            loaded_from_file.world_mesh.skipped_faces
        );
        assert_eq!(loaded_from_vfs.map_pk3, Some(provenance));
        assert_eq!(loaded_from_file.map_pk3, None);

        let pk3_path = fixture.path().join("loaded.pk3");
        let pk3_bytes = tiny_bsp("4 5 6");
        write_pk3(&pk3_path, &[("maps/tiny.bsp", &pk3_bytes)]);
        let loaded_from_pk3 = LoadedMap::load(&pk3_path, None).unwrap();
        assert_eq!(loaded_from_pk3.identity.entry, "maps/tiny.bsp");
        assert_eq!(loaded_from_pk3.map_pk3(), Some(pk3_path.as_path()));

        let mut archive_vfs = Vfs::new();
        archive_vfs.mount_pk3(&pk3_path).unwrap();
        let loaded_pk3_from_vfs =
            LoadedMap::from_vfs(&archive_vfs, "maps/tiny.bsp", Some(pk3_path.clone())).unwrap();
        assert_eq!(loaded_pk3_from_vfs.identity, loaded_from_pk3.identity);
        assert_eq!(
            loaded_pk3_from_vfs.initial_spawn,
            loaded_from_pk3.initial_spawn
        );

        let missing = LoadedMap::from_vfs(&vfs, "maps/missing.bsp", None)
            .err()
            .expect("missing entry must fail");
        assert!(missing.contains("maps/missing.bsp"));
        assert!(missing.contains("not found"));

        let invalid_path = maps.join("invalid.bsp");
        fs::write(&invalid_path, b"not a BSP").unwrap();
        let invalid = LoadedMap::from_vfs(&vfs, "maps/invalid.bsp", None)
            .err()
            .expect("invalid BSP must fail");
        assert!(invalid.contains("BadMagic"));
    }

    #[test]
    fn loaded_map_from_vfs_uses_latest_mount_for_override() {
        let fixture = FixtureDirectory::new("vfs-override");
        let earlier = fixture.path().join("earlier");
        let later = fixture.path().join("later");
        for root in [&earlier, &later] {
            fs::create_dir_all(root.join("maps")).unwrap();
        }
        fs::write(earlier.join("maps").join("override.bsp"), tiny_bsp("1 2 3")).unwrap();
        let later_map = later.join("maps").join("override.bsp");
        fs::write(&later_map, tiny_bsp("9 8 7")).unwrap();

        let mut vfs = Vfs::new();
        vfs.mount_dir(&earlier);
        vfs.mount_dir(&later);
        let from_vfs = LoadedMap::from_vfs(&vfs, "maps/override.bsp", None).unwrap();
        let from_later_file = LoadedMap::load(&later_map, None).unwrap();
        assert_eq!(from_vfs.identity, from_later_file.identity);
        assert_eq!(from_vfs.initial_spawn, from_later_file.initial_spawn);
        assert_eq!(from_vfs.initial_spawn.position, Vec3::new(9.0, 8.0, 7.0));
    }

    fn tiny_bsp(spawn_origin: &str) -> Vec<u8> {
        let entities = format!(
            "{{\n\"classname\" \"worldspawn\"\n}}\n{{\n\"classname\" \"info_player_start\"\n\"origin\" \"{spawn_origin}\"\n}}\n\0"
        );
        let mut model = Vec::new();
        for value in [0.0_f32, 0.0, 0.0, 1.0, 1.0, 1.0] {
            model.extend_from_slice(&value.to_le_bytes());
        }
        for _ in 0..4 {
            model.extend_from_slice(&0_i32.to_le_bytes());
        }
        let mut lumps = vec![Vec::<u8>::new(); 18];
        lumps[0] = entities.into_bytes();
        lumps[7] = model;

        let header_len = 8 + 18 * 8;
        let mut body = Vec::new();
        let mut records = Vec::with_capacity(lumps.len());
        for lump in lumps {
            let offset = header_len + body.len();
            records.push((offset as i32, lump.len() as i32));
            body.extend_from_slice(&lump);
        }

        let mut bsp = b"FBSP".to_vec();
        bsp.extend_from_slice(&1_i32.to_le_bytes());
        for (offset, length) in records {
            bsp.extend_from_slice(&offset.to_le_bytes());
            bsp.extend_from_slice(&length.to_le_bytes());
        }
        bsp.extend(body);
        bsp
    }

    fn write_pk3(path: &Path, entries: &[(&str, &[u8])]) {
        let mut archive = Vec::new();
        let mut central_directory = Vec::new();

        for (name, data) in entries {
            let name = name.as_bytes();
            let checksum = crc32(data);
            let offset = archive.len() as u32;
            push_u32(&mut archive, 0x0403_4b50);
            push_u16(&mut archive, 20);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u16(&mut archive, 0);
            push_u32(&mut archive, checksum);
            push_u32(&mut archive, data.len() as u32);
            push_u32(&mut archive, data.len() as u32);
            push_u16(&mut archive, name.len() as u16);
            push_u16(&mut archive, 0);
            archive.extend_from_slice(name);
            archive.extend_from_slice(data);

            push_u32(&mut central_directory, 0x0201_4b50);
            push_u16(&mut central_directory, 20);
            push_u16(&mut central_directory, 20);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u32(&mut central_directory, checksum);
            push_u32(&mut central_directory, data.len() as u32);
            push_u32(&mut central_directory, data.len() as u32);
            push_u16(&mut central_directory, name.len() as u16);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u16(&mut central_directory, 0);
            push_u32(&mut central_directory, 0);
            push_u32(&mut central_directory, offset);
            central_directory.extend_from_slice(name);
        }

        let central_offset = archive.len() as u32;
        let central_size = central_directory.len() as u32;
        archive.extend_from_slice(&central_directory);
        push_u32(&mut archive, 0x0605_4b50);
        push_u16(&mut archive, 0);
        push_u16(&mut archive, 0);
        push_u16(&mut archive, entries.len() as u16);
        push_u16(&mut archive, entries.len() as u16);
        push_u32(&mut archive, central_size);
        push_u32(&mut archive, central_offset);
        push_u16(&mut archive, 0);
        fs::write(path, archive).expect("write PK3 fixture");
    }

    fn push_u16(bytes: &mut Vec<u8>, value: u16) {
        bytes.extend_from_slice(&value.to_le_bytes());
    }

    fn push_u32(bytes: &mut Vec<u8>, value: u32) {
        bytes.extend_from_slice(&value.to_le_bytes());
    }

    fn crc32(bytes: &[u8]) -> u32 {
        let mut crc = !0_u32;
        for byte in bytes {
            crc ^= u32::from(*byte);
            for _ in 0..8 {
                crc = (crc >> 1) ^ (0xedb8_8320 & 0_u32.wrapping_sub(crc & 1));
            }
        }
        !crc
    }
}
