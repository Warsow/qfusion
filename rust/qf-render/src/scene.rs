use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::Projectile;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};

use crate::camera::CameraView;
use crate::fx::{Fx, FxRenderer};
use crate::map::RenderMapData;
use crate::model::{DynamicProp, ModelRenderer, props_from_asset_requirements};
use crate::seams::{DynamicLight, PlayerModelDraw, ViewWeaponDraw};
use crate::world::{WorldRenderer, material::Content};

pub struct SceneFrame<'a> {
    pub camera: CameraView,
    pub time: f32,
    pub movers: &'a [MoverPose],
    pub projectiles: &'a [Projectile],
    pub fx: &'a Fx,
    pub local_player: Option<usize>,
    pub dynamic_lights: &'a [DynamicLight],
    pub view_weapon: Option<&'a ViewWeaponDraw>,
    pub player_models: &'a [PlayerModelDraw],
}

impl<'a> SceneFrame<'a> {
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

pub struct SceneRenderer {
    pub world: WorldRenderer,
    pub models: ModelRenderer,
    pub fx: FxRenderer,
}

impl SceneRenderer {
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

    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        self.models.set_entities_visible(changes);
    }

    pub fn set_dynamic_props(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        props: &[DynamicProp],
    ) {
        self.models.set_dynamic_props(device, queue, content, props);
    }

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

    pub fn draw<'a>(&'a self, pass: &mut wgpu::RenderPass<'a>) {
        self.world.draw_opaque(pass);
        self.models.draw_opaque(pass);
        self.world.draw_translucent(pass);
        self.models.draw_blended(pass);
        self.fx.draw(pass);
    }
}
