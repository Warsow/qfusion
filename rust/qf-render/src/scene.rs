//! Composition of world, model, and weapon-effect rendering for one scene.
//!
//! A [`crate::scene::SceneFrame`] is a GPU-neutral description of one camera and simulation
//! snapshot.  [`crate::scene::SceneRenderer::prepare`] creates or updates GPU buffers and
//! pipelines, and [`crate::scene::SceneRenderer::draw`] emits draw calls into a caller-owned
//! render pass.  The crate coordinates world, translucent, model, and effect
//! passes in this module but leaves surface acquisition and presentation to
//! [`crate::Renderer`] or the headless renderer.

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::Projectile;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};

use crate::camera::CameraView;
use crate::fx::{Fx, FxRenderer};
use crate::map::RenderMapData;
use crate::model::{DynamicProp, ModelRenderer, props_from_asset_requirements};
use crate::seams::{DynamicLight, PlayerModelDraw, ViewWeaponDraw};
use crate::world::{WorldRenderer, material::Content};

/// GPU-neutral per-frame inputs used to prepare and draw a complete scene.
pub struct SceneFrame<'a> {
    /// Camera position, angles, viewport aspect, field of view, and zoom state.
    pub camera: CameraView,
    /// Scene/animation time in seconds.
    pub time: f32,
    /// Current mover poses to apply to BSP submodels.
    pub movers: &'a [MoverPose],
    /// Active projectiles sent to the effects renderer.
    pub projectiles: &'a [Projectile],
    /// Transient effects and weapon events used for this frame.
    pub fx: &'a Fx,
    /// Optional local-player entity index used for view-dependent effect passes.
    pub local_player: Option<usize>,
    /// Dynamic point lights to pack into world and model shaders.
    pub dynamic_lights: &'a [DynamicLight],
    /// Optional first-person view-weapon draw retained as a seam input; the
    /// scene renderer's current prepare/draw path does not consume it.
    pub view_weapon: Option<&'a ViewWeaponDraw>,
    /// World-space player-model draws retained as seam inputs; the scene
    /// renderer's current prepare/draw path does not consume this slice.
    pub player_models: &'a [PlayerModelDraw],
}

impl<'a> SceneFrame<'a> {
    /// Creates a frame with no local-player, dynamic-light, view-weapon, or
    /// player-model extensions.
    ///
    /// Callers may then set the public optional/slice fields to add those
    /// extensions.  The camera supplies the MVP and zoom state, while
    /// `projectiles` and `fx` remain borrowed for the lifetime of `self`.
    #[allow(clippy::too_many_arguments)]
    pub fn new(
        camera: CameraView,
        time: f32,
        movers: &'a [MoverPose],
        projectiles: &'a [Projectile],
        fx: &'a Fx,
    ) -> Self {
        Self {
            camera,
            time,
            movers,
            projectiles,
            fx,
            local_player: None,
            dynamic_lights: &[],
            view_weapon: None,
            player_models: &[],
        }
    }
}

/// Composed scene renderer containing world, model, and effects stages.
///
/// Construction allocates GPU resources and, when requested, preloads static
/// models.  A successful instance assumes that `world_format` is compatible
/// with every target view used by subsequent prepare and draw calls.
pub struct SceneRenderer {
    /// BSP world and translucent map surface renderer.
    pub world: WorldRenderer,
    /// Dynamic props and entity model renderer.
    pub models: ModelRenderer,
    /// Projectiles, beams, impact sprites, and other combat effects.
    pub fx: FxRenderer,
}

impl SceneRenderer {
    /// Creates the world, model, and effect renderers and their GPU resources.
    ///
    /// `world_format` is the `wgpu::TextureFormat` used for scene render targets.
    /// `entity_assets` seeds dynamic props, while
    /// `static_assets` may be preloaded into the model/effect systems when
    /// `preload_static_models` is true.  Resource setup is batched through
    /// [`crate::upload::with_texture_upload_batch`].
    ///
    /// # Errors
    ///
    /// Returns the underlying world-renderer or resource creation error without
    /// exposing a partially constructed scene.
    #[allow(clippy::too_many_arguments)]
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        world_format: wgpu::TextureFormat,
        content: &AssetManager,
        map: &RenderMapData<'_>,
        entity_assets: &[EntityAssetRequirements],
        static_assets: &[AssetReference],
        preload_static_models: bool,
    ) -> Result<Self, Box<dyn std::error::Error>> {
        crate::upload::with_texture_upload_batch(device, queue, || {
            let world = WorldRenderer::from_map(device, queue, world_format, content, map)
                .map_err(|error| -> Box<dyn std::error::Error> { error.into() })?;
            let mut models = ModelRenderer::new(
                device,
                queue,
                world_format,
                content,
                props_from_asset_requirements(entity_assets, &map.bsp.lightgrid),
            );
            if preload_static_models {
                models.preload_models(device, queue, content, static_assets);
            }
            let fx = FxRenderer::new(device, queue, world_format, content, static_assets);
            Ok(Self { world, models, fx })
        })
    }

    /// Applies entity visibility changes to the model stage.
    ///
    /// Each tuple is `(stable entity slot, visible)`.  Unknown slots are handled
    /// by the model renderer according to its existing visibility map.
    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        self.models.set_entities_visible(changes);
    }

    /// Replaces or updates dynamic model props for the model stage.
    ///
    /// GPU resources are created/uploaded immediately using `device` and
    /// `queue`; `content` supplies asset and material lookup for `props`.
    pub fn set_dynamic_props(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        props: &[DynamicProp],
    ) {
        self.models.set_dynamic_props(device, queue, content, props);
    }

    /// Stages GPU data for all scene stages before recording draw calls.
    ///
    /// The camera creates one view-projection matrix shared by the world,
    /// model, and effects stages.  The function records uploads through
    /// `uploads`/`encoder`, and passes frame time, mover poses, camera position,
    /// effects, projectiles, dynamic lights, and zoom state to the appropriate
    /// stage.  It does not consume `SceneFrame::view_weapon` or
    /// `SceneFrame::player_models`; those remain seam inputs for other integration.
    /// Call it once after acquiring a frame and before [`Self::draw`].
    pub fn prepare(
        &mut self,
        device: &wgpu::Device,
        uploads: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        frame: &SceneFrame<'_>,
    ) {
        let mvp = frame.camera.view_projection();
        let eye = frame.camera.eye;
        let view_angles = frame.camera.view_angles;
        self.world.prepare(
            uploads,
            encoder,
            mvp,
            eye,
            frame.time,
            frame.movers,
            frame.dynamic_lights,
        );
        self.models
            .prepare(uploads, encoder, mvp, eye, frame.time, frame.dynamic_lights);
        self.fx.prepare(
            device,
            uploads,
            encoder,
            mvp,
            eye,
            view_angles,
            frame.local_player,
            frame.camera.aspect,
            frame.camera.effective_fov_x(),
            frame.camera.zoom_time > 0,
            frame.time,
            frame.projectiles,
            frame.fx,
        );
    }

    /// Emits scene draw calls into an already-open `wgpu` render pass.
    ///
    /// Drawing is intentionally ordered as: opaque world, opaque models,
    /// translucent world, blended models, then effects.  `pass` must target the
    /// same format and compatible depth attachment used by this scene and must
    /// remain alive for the lifetime of the method call.
    pub fn draw<'a>(&'a self, pass: &mut wgpu::RenderPass<'a>) {
        self.world.draw_opaque(pass);
        self.models.draw_opaque(pass);
        self.world.draw_translucent(pass);
        self.models.draw_blended(pass);
        self.fx.draw(pass);
    }
}
