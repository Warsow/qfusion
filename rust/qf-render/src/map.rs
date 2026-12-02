//! BSP render data and map-specific light sampling.
//!
//! [`crate::map::RenderMapData`] groups the static world mesh, mover submeshes, BSP, and
//! light grid needed by the scene renderer.  The sampling helpers make map
//! lighting useful for props and items while keeping the static, Z-up world
//! coordinates consistent with [`crate::camera`].

use qf_content::bsp::lightgrid::{GridLight, LightGrid};
use qf_content::bsp::{Bsp, WorldMesh};
use qf_math::Vec3;
use qf_sim::entities::MoverPose;

/// Z offset, in world units, used when sampling light for props and items.
pub const LIGHT_SAMPLE_HEIGHT: f32 = 16.0;
/// Lowest per-channel item ambient value returned by [`sample_prop_light`].
pub const MIN_ITEM_AMBIENT: f32 = 0.1;

/// Borrowed and derived render inputs for one BSP map.
///
/// This structure keeps references to the BSP and static mesh while owning
/// separately loaded mover submeshes.  It also stores the map bounds taken
/// from BSP model zero, if that model exists.
pub struct RenderMapData<'a> {
    /// Parsed map structure containing entities, models, and the light grid.
    pub bsp: &'a Bsp,
    /// Render mesh for the static world/main BSP model.
    pub world_mesh: &'a WorldMesh,
    /// `(BSP model index, mesh)` pairs for unique mover models referenced in
    /// the snapshot.  Duplicate mover model indices are represented once.
    pub submodels: Vec<(usize, WorldMesh)>,
    /// Light grid borrowed from [`Bsp`].
    pub lightgrid: &'a LightGrid,
    /// Minimum and maximum world corners of BSP model zero, when available.
    pub world_bounds: Option<(Vec3, Vec3)>,
}

impl<'a> RenderMapData<'a> {
    /// Builds map render data and loads one mesh for each unique mover model.
    ///
    /// For every mover pose, the BSP model index is de-duplicated and loaded
    /// through [`Bsp::model_mesh`].  A failed mover mesh is omitted and logged;
    /// it does not invalidate the static world or the rest of the submesh list.
    /// `world_bounds` is copied from BSP model zero's `mins` and `maxs`, with
    /// both arrays converted to Z-up [`Vec3`] values.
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

    /// Samples the map light grid for a prop origin, with the crate's item height.
    ///
    /// Delegates to [`sample_prop_light`] using this map's borrowed light grid.
    /// The returned ambient is clamped to at least [`MIN_ITEM_AMBIENT`] per
    /// channel.
    pub fn sample_prop_light(&self, origin: Vec3) -> GridLight {
        sample_prop_light(self.lightgrid, origin)
    }
}

/// Samples a light grid above `origin` and guarantees a minimum item ambient.
///
/// The sample position is `origin + (0, 0, LIGHT_SAMPLE_HEIGHT)` in world
/// units.  After sampling, each ambient RGB channel is raised to
/// [`MIN_ITEM_AMBIENT`] if it is lower, preventing nearly dark props or items
/// from disappearing completely.
pub fn sample_prop_light(grid: &LightGrid, origin: Vec3) -> GridLight {
    let mut light = grid.sample(origin + Vec3::Z * LIGHT_SAMPLE_HEIGHT);
    light.ambient = Vec3::new(
        light.ambient.x.max(MIN_ITEM_AMBIENT),
        light.ambient.y.max(MIN_ITEM_AMBIENT),
        light.ambient.z.max(MIN_ITEM_AMBIENT),
    );
    light
}
