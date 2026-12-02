//! Composed 2D and 3D HUD overlay rendering.
//!
//! [`crate::overlay::OverlayRenderer`] owns the HUD quad pass, the 3D HUD-model pass, and optional
//! external [`crate::seams::OverlayExtension`] implementations.
//! The normal compose sequence renders 3D HUD models onto the target first, draws HUD
//! quads/text on top, and finally gives each extension a chance to render.
//!
//! Canvas coordinates and `size` are in target pixels. `scale_factor` is separate and
//! is passed to extensions for DPI-aware screen metadata. Calls require a device/queue
//! pair, a staging belt and command encoder compatible with the target texture format,
//! and a target view whose pixels should remain consistent with `size` unless an
//! extension intentionally handles a scaled layout.

#![allow(clippy::too_many_arguments)]

pub mod hud_pass;
pub mod material;
pub mod models;

pub use hud_pass::HudPass;
pub use models::{HudModelFraming, HudModelPass};

/// Aggregates the 2D HUD, 3D HUD models, and extension render passes.
///
/// Fields are public so callers can resize or inspect the passes and add extensions.
/// Resources are owned by this value and remain valid for the lifetime of the supplied
/// wgpu device/queue.  The target color format should match the format supplied to
/// [`crate::overlay::OverlayRenderer::new`] and every prepare/draw call.
pub struct OverlayRenderer {
    /// Batched 2D HUD quads, rectangles, text, and font/material textures.
    pub hud: HudPass,
    /// Scissored 3D MD3 pass used for HUD model canvases.
    pub models: HudModelPass,
    /// Ordered external overlay extensions rendered after the built-in passes.
    pub extensions: Vec<Box<dyn crate::seams::OverlayExtension>>,
}

impl OverlayRenderer {
    /// Creates HUD quad and 3D model passes with shared VFS assets.
    ///
    /// `format` must be the color format of all overlay targets.  The model pass is
    /// initially resized to 1x1 and is updated by [`crate::overlay::OverlayRenderer::resize`] or by
    /// the caller's target layout.  No extension is registered until
    /// [`crate::overlay::OverlayRenderer::add_extension`] is called.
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

    /// Resizes the 3D HUD-model depth target.
    ///
    /// Width and height are in pixels.  Zero dimensions are ignored by the model pass;
    /// the 2D HUD pass receives target `size` again during prepare.
    pub fn resize(&mut self, device: &wgpu::Device, width: u32, height: u32) {
        self.models.resize(device, width, height);
    }

    /// Appends an external overlay extension.
    ///
    /// Extensions render after both built-in passes, in insertion order.  Ownership and
    /// lifetime stay with this renderer.
    pub fn add_extension(&mut self, extension: Box<dyn crate::seams::OverlayExtension>) {
        self.extensions.push(extension);
    }

    /// Prepares and renders one normal-scale overlay frame.
    ///
    /// `size` is `[width, height]` in target pixels, `time` is shader animation time in
    /// seconds, and `canvas` supplies HUD quads/text/models.  This convenience method
    /// forwards a scale factor of `1.0` to
    /// [`crate::overlay::OverlayRenderer::prepare_and_render_scaled`].
    /// It does not submit `encoder`; the caller retains/stages and submits it normally.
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

    /// Prepares and renders overlay content with a caller-supplied screen scale.
    ///
    /// The 3D model pass renders/load-scissor-clipped first, followed by the 2D HUD pass
    /// only if it has visible vertices.  Extensions receive `size` and `scale_factor`
    /// through [`crate::canvas::Screen`] after the built-in passes.  Existing 3D/2D
    /// resources can grow in place; no GPU work is submitted automatically.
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

    /// Renders overlay content to an offscreen target using normal scale.
    ///
    /// This is an alias-style convenience wrapper around
    /// [`crate::overlay::OverlayRenderer::prepare_and_render`] and has the same
    /// prepare/upload/lifetime
    /// requirements.  It leaves command submission to the caller.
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
