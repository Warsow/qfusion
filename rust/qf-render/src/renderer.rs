use std::sync::Arc;
use std::time::Instant;

use qf_content::assets::{AssetManager, AssetReference};
use qf_sim::combat::Projectile;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};

use crate::camera::{CameraView, begin_world_pass_with_timestamps, create_depth_view};
use crate::fx::Fx;
#[cfg(feature = "profile")]
use crate::gpu_profile::GpuProfiler;
use crate::map::RenderMapData;
use crate::model::DynamicProp;
use crate::overlay::OverlayRenderer;
use crate::scene::{SceneFrame, SceneRenderer};
use crate::seams::OverlayExtension;

pub struct Renderer {
    surface: wgpu::Surface<'static>,
    context: crate::context::GpuContext,
    scene: SceneRenderer,
    overlay: OverlayRenderer,
    config: wgpu::SurfaceConfiguration,
    world_format: wgpu::TextureFormat,
    depth_view: wgpu::TextureView,
    start: Instant,
    fov_x: f32,
    #[cfg(feature = "profile")]
    gpu_profile: Option<GpuProfiler>,
}

impl Renderer {
    pub fn new<T: Into<wgpu::SurfaceTarget<'static>> + Clone>(
        fov_x: f32,
        target: T,
        initial_size: (u32, u32),
        content: &Arc<AssetManager>,
        map: &RenderMapData<'_>,
        entity_assets: &[EntityAssetRequirements],
        static_assets: &[AssetReference],
    ) -> Result<Self, Box<dyn std::error::Error>> {
        profiling::scope!("render::new");
        if map.world_mesh.positions.is_empty() || map.world_mesh.indices.is_empty() {
            return Err("parsed BSP world mesh contains no renderable triangles".into());
        }
        let (context, surface, adapter) = crate::context::GpuContext::new_with_surface(target)?;
        let mut config = surface
            .get_default_config(&adapter, initial_size.0.max(1), initial_size.1.max(1))
            .ok_or("surface is not supported by the selected adapter")?;
        config.present_mode = wgpu::PresentMode::AutoVsync;
        let world_format = config.format.remove_srgb_suffix();
        if world_format != config.format {
            config.view_formats.push(world_format);
        }
        surface.configure(&context.device, &config);
        let scene = SceneRenderer::new(
            &context.device,
            &context.queue,
            world_format,
            content.as_ref(),
            map,
            entity_assets,
            static_assets,
            true,
        )?;
        let overlay = OverlayRenderer::new(
            &context.device,
            &context.queue,
            config.format,
            Arc::clone(content),
        );
        let depth_view = create_depth_view(&context.device, config.width, config.height);
        #[cfg(feature = "profile")]
        let gpu_profile =
            GpuProfiler::new(&context.device, &context.queue, context.supported_features);
        Ok(Self {
            surface,
            context,
            scene,
            overlay,
            config,
            world_format,
            depth_view,
            start: Instant::now(),
            fov_x,
            #[cfg(feature = "profile")]
            gpu_profile,
        })
    }

    pub fn resize(&mut self, width: u32, height: u32) {
        if width == 0 || height == 0 {
            return;
        }
        self.config.width = width;
        self.config.height = height;
        self.surface.configure(&self.context.device, &self.config);
        self.depth_view = create_depth_view(&self.context.device, width, height);
        self.overlay.resize(&self.context.device, width, height);
    }

    pub fn size(&self) -> [f32; 2] {
        [self.config.width as f32, self.config.height as f32]
    }
    pub fn fov_x(&self) -> f32 {
        self.fov_x
    }
    pub fn set_fov_x(&mut self, fov_x: f32) {
        self.fov_x = fov_x;
    }

    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        self.scene.set_entities_visible(changes);
    }
    pub fn set_dynamic_props(&mut self, content: &AssetManager, props: &[DynamicProp]) {
        self.scene
            .set_dynamic_props(&self.context.device, &self.context.queue, content, props);
    }
    pub fn add_overlay_extension(&mut self, extension: Box<dyn OverlayExtension>) {
        self.overlay.add_extension(extension);
    }

    pub fn render(
        &mut self,
        frame: &SceneFrame<'_>,
        hud: &crate::canvas::Canvas,
        scale_factor: f32,
    ) {
        profiling::scope!("render::frame");
        let frame_texture = {
            profiling::scope!("render::acquire_surface");
            match self.surface.get_current_texture() {
                wgpu::CurrentSurfaceTexture::Success(t)
                | wgpu::CurrentSurfaceTexture::Suboptimal(t) => t,
                wgpu::CurrentSurfaceTexture::Outdated | wgpu::CurrentSurfaceTexture::Lost => {
                    self.surface.configure(&self.context.device, &self.config);
                    return;
                }
                _ => return,
            }
        };
        let frame = SceneFrame {
            camera: CameraView {
                fov_x: self.fov_x,
                ..frame.camera
            },
            time: frame.time,
            movers: frame.movers,
            projectiles: frame.projectiles,
            fx: frame.fx,
            local_player: frame.local_player,
            dynamic_lights: frame.dynamic_lights,
            view_weapon: frame.view_weapon,
            player_models: frame.player_models,
        };
        #[cfg(feature = "profile")]
        let gpu_slot = self
            .gpu_profile
            .as_mut()
            .and_then(|profile| profile.begin_frame(&self.context.device));
        let mut encoder = self
            .context
            .device
            .create_command_encoder(&Default::default());
        {
            profiling::scope!("render::prepare");
            self.scene.prepare(
                &self.context.device,
                &mut self.context.uploads,
                &mut encoder,
                &frame,
            );
        }
        let world_view = frame_texture
            .texture
            .create_view(&wgpu::TextureViewDescriptor {
                format: Some(self.world_format),
                ..Default::default()
            });
        let color_view = frame_texture.texture.create_view(&Default::default());
        {
            #[cfg(feature = "profile")]
            let timestamps = gpu_slot.and_then(|slot| {
                self.gpu_profile
                    .as_ref()
                    .map(|profile| profile.world_timestamps(slot))
            });
            #[cfg(not(feature = "profile"))]
            let timestamps = None;
            let mut pass = begin_world_pass_with_timestamps(
                &mut encoder,
                &world_view,
                &self.depth_view,
                timestamps,
            );
            self.scene.draw(&mut pass);
        }
        let size = self.size();
        self.overlay.prepare_and_render_scaled(
            &self.context.device,
            &self.context.queue,
            self.config.format,
            &mut self.context.uploads,
            &mut encoder,
            &color_view,
            hud,
            size,
            frame.time,
            scale_factor,
        );
        #[cfg(feature = "profile")]
        if let Some(slot) = gpu_slot
            && let Some(profile) = &mut self.gpu_profile
        {
            profile.resolve_and_copy(&mut encoder, slot);
        }
        {
            profiling::scope!("render::submit");
            self.context.uploads.finish_and_recall_on_submit(&encoder);
            self.context.queue.submit([encoder.finish()]);
            #[cfg(feature = "profile")]
            if let Some(slot) = gpu_slot
                && let Some(profile) = &self.gpu_profile
            {
                profile.map_after_submit(slot);
            }
        }
        {
            profiling::scope!("render::present");
            self.context.queue.present(frame_texture);
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub fn render_legacy(
        &mut self,
        eye: [f32; 3],
        view_angles: [f32; 3],
        zoom_time: i32,
        movers: &[MoverPose],
        projectiles: &[Projectile],
        fx: &Fx,
        hud: &crate::canvas::Canvas,
    ) {
        let aspect = self.config.width as f32 / self.config.height as f32;
        let camera = CameraView {
            eye,
            view_angles,
            aspect,
            fov_x: self.fov_x,
            zoom_time,
        };
        let dynamic_lights = fx.dynamic_lights();
        let mut frame = SceneFrame::new(
            camera,
            self.start.elapsed().as_secs_f32(),
            movers,
            projectiles,
            fx,
        );
        frame.dynamic_lights = &dynamic_lights;
        self.render(&frame, hud, 1.0);
    }
}
