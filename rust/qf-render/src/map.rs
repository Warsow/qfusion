use qf_content::bsp::lightgrid::{GridLight, LightGrid};
use qf_content::bsp::{Bsp, WorldMesh};
use qf_math::Vec3;
use qf_sim::entities::MoverPose;

pub const LIGHT_SAMPLE_HEIGHT: f32 = 16.0;
pub const MIN_ITEM_AMBIENT: f32 = 0.1;

pub struct RenderMapData<'a> {
    pub bsp: &'a Bsp,
    pub world_mesh: &'a WorldMesh,
    pub submodels: Vec<(usize, WorldMesh)>,
    pub lightgrid: &'a LightGrid,
    pub world_bounds: Option<(Vec3, Vec3)>,
}

impl<'a> RenderMapData<'a> {
    pub fn from_bsp(bsp: &'a Bsp, world_mesh: &'a WorldMesh, mover_poses: &[MoverPose]) -> Self {
        let mut submodels = Vec::new();
        for pose in mover_poses {
            if submodels.iter().any(|(model, _)| *model == pose.model) {
                continue;
            }
            match bsp.model_mesh(pose.model) {
                Ok(mesh) => submodels.push((pose.model, mesh)),
                Err(error) => {
                    tracing::warn!(model = pose.model, %error, "mover model failed to load")
                }
            }
        }
        let world_bounds = bsp
            .models
            .first()
            .map(|model| (Vec3::from_array(model.mins), Vec3::from_array(model.maxs)));
        Self {
            bsp,
            world_mesh,
            submodels,
            lightgrid: &bsp.lightgrid,
            world_bounds,
        }
    }

    pub fn sample_prop_light(&self, origin: Vec3) -> GridLight {
        sample_prop_light(self.lightgrid, origin)
    }
}

pub fn sample_prop_light(grid: &LightGrid, origin: Vec3) -> GridLight {
    let mut light = grid.sample(origin + Vec3::Z * LIGHT_SAMPLE_HEIGHT);
    light.ambient = Vec3::new(
        light.ambient.x.max(MIN_ITEM_AMBIENT),
        light.ambient.y.max(MIN_ITEM_AMBIENT),
        light.ambient.z.max(MIN_ITEM_AMBIENT),
    );
    light
}
