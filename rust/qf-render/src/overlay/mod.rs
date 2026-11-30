#![allow(clippy::too_many_arguments)]

pub mod hud_pass;
pub mod material;
pub mod models;

pub use hud_pass::HudPass;
pub use models::{HudModelFraming, HudModelPass};

pub struct OverlayRenderer {
    pub hud: HudPass,
    pub models: HudModelPass,
    pub extensions: Vec<Box<dyn crate::seams::OverlayExtension>>,
}

impl OverlayRenderer {
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        content: std::sync::Arc<qf_content::assets::AssetManager>,
    ) -> Self {
        let mut models = HudModelPass::new(device, format, std::sync::Arc::clone(&content));
        models.resize(device, 1, 1);
        Self {
            hud: HudPass::new(device, queue, format, content),
            models,
            extensions: Vec::new(),
        }
    }

    pub fn resize(&mut self, device: &wgpu::Device, width: u32, height: u32) {
        self.models.resize(device, width, height);
    }

    pub fn add_extension(&mut self, extension: Box<dyn crate::seams::OverlayExtension>) {
        self.extensions.push(extension);
    }

    pub fn prepare_and_render(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        uploads: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        target: &wgpu::TextureView,
        canvas: &crate::canvas::Canvas,
        size: [f32; 2],
        time: f32,
    ) {
        self.prepare_and_render_scaled(
            device, queue, format, uploads, encoder, target, canvas, size, time, 1.0,
        );
    }

    pub fn prepare_and_render_scaled(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        uploads: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        target: &wgpu::TextureView,
        canvas: &crate::canvas::Canvas,
        size: [f32; 2],
        time: f32,
        scale_factor: f32,
    ) {
        self.models
            .render_onto(device, queue, encoder, target, canvas);
        let ready = self
            .hud
            .prepare(device, queue, format, uploads, encoder, canvas, size, time);
        if ready {
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("HUD"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: target,
                    depth_slice: None,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Load,
                        store: wgpu::StoreOp::Store,
                    },
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            self.hud.draw(&mut pass);
        }
        let screen = crate::canvas::Screen {
            width: size[0],
            height: size[1],
            scale: scale_factor,
        };
        for extension in &mut self.extensions {
            extension.render(device, queue, encoder, target, screen);
        }
    }

    pub fn render_offscreen(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        uploads: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        target: &wgpu::TextureView,
        canvas: &crate::canvas::Canvas,
        size: [f32; 2],
        time: f32,
    ) {
        self.prepare_and_render(
            device, queue, format, uploads, encoder, target, canvas, size, time,
        );
    }
}
