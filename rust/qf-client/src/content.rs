use std::path::{Path, PathBuf};
use std::sync::Arc;

use qf_content::assets::AssetManager;
use qf_content::assets::paths;
use qf_content::bsp::lightgrid::GridLight;
use qf_content::bsp::{Bsp, WorldMesh, read_pk3_bsp};
use qf_math::Vec3;
use qf_sim::entities::{EntityAssetRequirements, Gametype, MapEntities, MoverPose};
use qf_sim::movement::bsp_world::BspWorld;
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::{CONTENTS_SOLID, PmoveWorld};
use qf_sim::recording::MapIdentity;

pub fn default_game_dirs() -> Vec<PathBuf> {
    let mut dirs = vec![PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw")];
    if let Some(appdata) = std::env::var_os("APPDATA") {
        dirs.push(Path::new(&appdata).join("Warsow 2.1").join("basewsw"));
    }
    dirs
}

pub fn mount_content(game_dirs: &[PathBuf], map_pk3: Option<&Path>) -> AssetManager {
    let mut assets = AssetManager::new();
    let defaults;
    let dirs = if game_dirs.is_empty() {
        defaults = default_game_dirs();
        &defaults[..]
    } else {
        game_dirs
    };
    for dir in dirs.iter().filter(|dir| dir.is_dir()) {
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

#[derive(Clone, Debug, PartialEq)]
pub struct MapSiteIcon {
    pub origin: Vec3,
    pub shader: String,
    pub size: f32,
    pub color: [f32; 4],
}

#[derive(Clone, Debug, PartialEq)]
pub struct MapItemMarker {
    pub origin: Vec3,
    pub item_tag: i32,
}

pub struct LoadedMap {
    pub bsp: Arc<Bsp>,
    pub world_mesh: WorldMesh,
    pub identity: MapIdentity,
    pub initial_spawn: NoclipPlayer,
    pub map_pk3: Option<PathBuf>,
}

impl LoadedMap {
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
        let bsp = Bsp::parse(&data).map_err(|error| error.to_string())?;
        let map_name = Path::new(&map_entry)
            .file_stem()
            .and_then(|stem| stem.to_str())
            .unwrap_or("map")
            .to_owned();
        let identity = MapIdentity::of_bsp(&map_name, &map_entry, &data);
        let initial_spawn =
            NoclipPlayer::spawn(&bsp.parsed_entities).map_err(|error| error.to_string())?;
        let world_mesh = bsp.model_mesh(0).map_err(|error| error.to_string())?;
        tracing::info!(
            input = %input.display(),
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
            map_pk3: is_pk3.then(|| input.to_path_buf()),
        })
    }

    pub fn identity(&self) -> &MapIdentity {
        &self.identity
    }
    pub fn map_pk3(&self) -> Option<&Path> {
        self.map_pk3.as_deref()
    }
    pub fn initial_spawn(&self) -> &NoclipPlayer {
        &self.initial_spawn
    }

    pub fn world_bounds(&self) -> Option<(Vec3, Vec3)> {
        self.bsp
            .models
            .first()
            .map(|model| (Vec3::from_array(model.mins), Vec3::from_array(model.maxs)))
    }

    pub fn mesh_bounds(&self) -> Option<([f32; 3], [f32; 3])> {
        self.world_mesh.bounds()
    }

    pub fn has_minimap_texture(&self, assets: &AssetManager) -> bool {
        assets.has_image(&format!("minimaps/{}", self.identity.name))
    }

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

    pub fn sample_prop_light(&self, origin: Vec3) -> GridLight {
        qf_render::map::sample_prop_light(&self.bsp.lightgrid, origin)
    }

    pub fn trace_solid(&self, from: Vec3, to: Vec3) -> bool {
        BspWorld::new(&self.bsp)
            .trace(from, Vec3::ZERO, Vec3::ZERO, to, CONTENTS_SOLID)
            .fraction
            < 1.0
    }

    pub fn render_map_data<'a>(
        &'a self,
        mover_poses: &[MoverPose],
    ) -> qf_render::map::RenderMapData<'a> {
        qf_render::map::RenderMapData::from_bsp(&self.bsp, &self.world_mesh, mover_poses)
    }

    pub fn spawn_freeplay_entities(&self) -> MapEntities {
        log_spawn_warnings(MapEntities::spawn_for_gametype(
            &self.bsp.parsed_entities,
            &*self.bsp,
            &Gametype::free_for_all(),
        ))
    }

    pub fn spawn_gametype_entities(&self, gametype: &Gametype) -> MapEntities {
        log_spawn_warnings(MapEntities::spawn_for_gametype(
            &self.bsp.parsed_entities,
            &*self.bsp,
            gametype,
        ))
    }

    pub fn bsp_arc(&self) -> Arc<Bsp> {
        Arc::clone(&self.bsp)
    }
    pub fn bsp(&self) -> &Bsp {
        &self.bsp
    }
    pub fn world_mesh(&self) -> &WorldMesh {
        &self.world_mesh
    }
}

fn log_spawn_warnings(map: MapEntities) -> MapEntities {
    for warning in map.warnings() {
        tracing::warn!(entity = warning.entity, classname = %warning.classname, reason = warning.reason, "map entity spawn warning");
    }
    map
}
