//! Batched GPU rendering for 2D HUD quads, text, rectangles, and shader materials.
//!
//! [`crate::overlay::HudPass`] prepares a [`crate::canvas::Canvas`] into contiguous vertex
//! ranges grouped by blend mode and texture.  Repeated/unchanged frames reuse the previous
//! uploads and screen-size uniform; changed canvas commands rebuild the batch list.
//! Material shaders are resolved for the current `time`, and missing images are
//! represented only by the HUD pass fallback paths.
//!
//! Vertex positions and screen sizes are in logical canvas pixels.  The pass owns a
//! white 1x1 texture, a font atlas, material texture caches, pipelines, and a growable
//! dynamic vertex buffer.  Call [`crate::overlay::HudPass::prepare`] first, then
//! [`crate::overlay::HudPass::render_onto`] or [`crate::overlay::HudPass::draw`] inside a
//! compatible render pass.

#![allow(dead_code, clippy::too_many_arguments)]

use bytemuck::{Pod, Zeroable};
use std::sync::Arc;

use crate::canvas::Canvas;
use crate::upload;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct HudVertex {
    position: [f32; 2],
    uv: [f32; 2],
    color: [f32; 4],
}

fn upload_is_dirty(uploaded: &[u8], current: &[u8]) -> bool {
    uploaded != current
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash, Ord, PartialOrd)]
struct BlendKey(u8, u8);

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
enum HudTextureKey {
    White,
    Font,
    Image(String, bool),
}

struct HudBatch {
    start: u32,
    end: u32,
    blend: BlendKey,
    texture: HudTextureKey,
}

/// GPU pass for batched 2D HUD content.
///
/// The pass owns a white texture, font atlas, shader-material cache, blend-keyed
/// pipelines, and a growable vertex buffer.  It does not own the canvas or target
/// texture.  Preparation is incremental and avoids re-uploading identical vertex bytes
/// or unchanged logical screen size.
///
/// `prepare` resolves pictures/text/shader stages and writes staging-belt uploads.
/// `draw` assumes the prepared vertex buffer and bind groups are current and emits the
/// batched ranges; it does not begin a render pass or submit commands.
pub struct HudPass {
    module: wgpu::ShaderModule,
    layout: wgpu::PipelineLayout,
    texture_layout: wgpu::BindGroupLayout,
    pipelines: std::collections::HashMap<BlendKey, wgpu::RenderPipeline>,
    uniform_buf: wgpu::Buffer,
    bind_group: wgpu::BindGroup,
    vertex_buf: wgpu::Buffer,
    capacity: usize,
    vertices: Vec<HudVertex>,
    uploaded_bytes: Vec<u8>,
    last_size: Option<[f32; 2]>,
    last_rects: Vec<crate::canvas::Rect>,
    last_commands_empty: bool,
    batches: Vec<HudBatch>,
    white_texture: wgpu::Texture,
    font_texture: wgpu::Texture,
    texture_views: std::collections::HashMap<String, wgpu::Texture>,
    texture_groups: std::collections::HashMap<HudTextureKey, wgpu::BindGroup>,
    clamp_sampler: wgpu::Sampler,
    repeat_sampler: wgpu::Sampler,
    materials: super::material::HudMaterialCache,
    fonts: crate::canvas::font::FontSystem,
}

impl HudPass {
    const INITIAL_CAPACITY: usize = 4096;

    /// Creates the HUD shader, screen uniform, font/white textures, and material cache.
    ///
    /// `format` must be the color format used for later overlay targets.  `assets`
    /// supplies shader scripts and image resolution.  The pass begins with capacity for
    /// 4096 vertices and grows its vertex buffer to the next power of two when a frame
    /// exceeds that count.
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        assets: Arc<qf_content::assets::AssetManager>,
    ) -> Self {
        profiling::scope!("render::hud_new");
        let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("HUD"),
            source: wgpu::ShaderSource::Wgsl(include_str!("hud.wgsl").into()),
        });
        let screen_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("HUD screen"),
            entries: &[wgpu::BindGroupLayoutEntry {
                binding: 0,
                visibility: wgpu::ShaderStages::VERTEX,
                ty: wgpu::BindingType::Buffer {
                    ty: wgpu::BufferBindingType::Uniform,
                    has_dynamic_offset: false,
                    min_binding_size: None,
                },
                count: None,
            }],
        });
        let texture_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("HUD texture"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: true },
                        view_dimension: wgpu::TextureViewDimension::D2,
                        multisampled: false,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                    count: None,
                },
            ],
        });
        let layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("HUD"),
            bind_group_layouts: &[Some(&screen_layout), Some(&texture_layout)],
            immediate_size: 0,
        });
        let uniform_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("HUD screen"),
            size: 16,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("HUD screen"),
            layout: &screen_layout,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: uniform_buf.as_entire_binding(),
            }],
        });
        let texture = |label, width, height| {
            device.create_texture(&wgpu::TextureDescriptor {
                label: Some(label),
                size: wgpu::Extent3d {
                    width,
                    height,
                    depth_or_array_layers: 1,
                },
                mip_level_count: 1,
                sample_count: 1,
                dimension: wgpu::TextureDimension::D2,
                format: wgpu::TextureFormat::Rgba8Unorm,
                usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
                view_formats: &[],
            })
        };
        let white_texture = texture("HUD white", 1, 1);
        queue.write_texture(
            wgpu::TexelCopyTextureInfo {
                texture: &white_texture,
                mip_level: 0,
                origin: wgpu::Origin3d::ZERO,
                aspect: wgpu::TextureAspect::All,
            },
            &[255, 255, 255, 255],
            wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(4),
                rows_per_image: Some(1),
            },
            wgpu::Extent3d {
                width: 1,
                height: 1,
                depth_or_array_layers: 1,
            },
        );
        let fonts = crate::canvas::font::FontSystem::new();
        let (fw, fh) = fonts.dimensions();
        let font_texture = texture("HUD font atlas", fw, fh);
        let sampler = |mode| {
            device.create_sampler(&wgpu::SamplerDescriptor {
                address_mode_u: mode,
                address_mode_v: mode,
                mag_filter: wgpu::FilterMode::Linear,
                min_filter: wgpu::FilterMode::Linear,
                mipmap_filter: wgpu::MipmapFilterMode::Linear,
                ..Default::default()
            })
        };
        let clamp_sampler = sampler(wgpu::AddressMode::ClampToEdge);
        let repeat_sampler = sampler(wgpu::AddressMode::Repeat);
        let mut pass = Self {
            module,
            layout,
            texture_layout,
            pipelines: Default::default(),
            uniform_buf,
            bind_group,
            vertex_buf: Self::vertex_buffer(device, Self::INITIAL_CAPACITY),
            capacity: Self::INITIAL_CAPACITY,
            vertices: Vec::with_capacity(Self::INITIAL_CAPACITY),
            uploaded_bytes: Vec::new(),
            last_size: None,
            last_rects: Vec::new(),
            last_commands_empty: false,
            batches: Vec::new(),
            white_texture,
            font_texture,
            texture_views: Default::default(),
            texture_groups: Default::default(),
            clamp_sampler,
            repeat_sampler,
            materials: super::material::HudMaterialCache::new(assets),
            fonts,
        };
        pass.ensure_builtin_groups(device);
        let _ = format;
        pass
    }

    fn vertex_buffer(device: &wgpu::Device, vertices: usize) -> wgpu::Buffer {
        device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("HUD vertices"),
            size: (vertices.max(1) * std::mem::size_of::<HudVertex>()) as u64,
            usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        })
    }

    fn make_texture_group(
        device: &wgpu::Device,
        layout: &wgpu::BindGroupLayout,
        texture: &wgpu::Texture,
        sampler: &wgpu::Sampler,
    ) -> wgpu::BindGroup {
        let view = texture.create_view(&Default::default());
        device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("HUD texture"),
            layout,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(&view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::Sampler(sampler),
                },
            ],
        })
    }

    fn ensure_builtin_groups(&mut self, device: &wgpu::Device) {
        self.texture_groups.insert(
            HudTextureKey::White,
            Self::make_texture_group(
                device,
                &self.texture_layout,
                &self.white_texture,
                &self.clamp_sampler,
            ),
        );
        self.texture_groups.insert(
            HudTextureKey::Font,
            Self::make_texture_group(
                device,
                &self.texture_layout,
                &self.font_texture,
                &self.clamp_sampler,
            ),
        );
    }

    fn pipeline(
        &self,
        device: &wgpu::Device,
        format: wgpu::TextureFormat,
        key: BlendKey,
    ) -> wgpu::RenderPipeline {
        let src = blend_factor_from_id(key.0);
        let dst = blend_factor_from_id(key.1);
        device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("HUD"), layout: Some(&self.layout),
            vertex: wgpu::VertexState { module: &self.module, entry_point: Some("vs_main"),
                compilation_options: Default::default(), buffers: &[Some(wgpu::VertexBufferLayout {
                    array_stride: std::mem::size_of::<HudVertex>() as u64,
                    step_mode: wgpu::VertexStepMode::Vertex,
                    attributes: &wgpu::vertex_attr_array![0 => Float32x2, 1 => Float32x2, 2 => Float32x4],
                })] },
            fragment: Some(wgpu::FragmentState { module: &self.module, entry_point: Some("fs_main"),
                compilation_options: Default::default(), targets: &[Some(wgpu::ColorTargetState {
                    format, blend: Some(wgpu::BlendState { color: wgpu::BlendComponent {
                        src_factor: src, dst_factor: dst, operation: wgpu::BlendOperation::Add }, alpha: wgpu::BlendComponent {
                        src_factor: src, dst_factor: dst,
                        operation: wgpu::BlendOperation::Add } }), write_mask: wgpu::ColorWrites::ALL,
                })] }), primitive: Default::default(), depth_stencil: None, multisample: Default::default(),
            multiview_mask: None, cache: None,
        })
    }

    fn ensure_pipeline(
        &mut self,
        device: &wgpu::Device,
        format: wgpu::TextureFormat,
        key: BlendKey,
    ) {
        if !self.pipelines.contains_key(&key) {
            let pipeline = self.pipeline(device, format, key);
            self.pipelines.insert(key, pipeline);
        }
    }

    fn ensure_image(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        stage: &super::material::ResolvedHudStage,
    ) -> HudTextureKey {
        if stage.cache_key == "$whiteimage" {
            return HudTextureKey::White;
        }
        if !self.texture_views.contains_key(&stage.cache_key) {
            let texture = device.create_texture(&wgpu::TextureDescriptor {
                label: Some("HUD material image"),
                size: wgpu::Extent3d {
                    width: stage.image.width,
                    height: stage.image.height,
                    depth_or_array_layers: 1,
                },
                mip_level_count: 1,
                sample_count: 1,
                dimension: wgpu::TextureDimension::D2,
                format: wgpu::TextureFormat::Rgba8Unorm,
                usage: wgpu::TextureUsages::TEXTURE_BINDING | wgpu::TextureUsages::COPY_DST,
                view_formats: &[],
            });
            queue.write_texture(
                wgpu::TexelCopyTextureInfo {
                    texture: &texture,
                    mip_level: 0,
                    origin: wgpu::Origin3d::ZERO,
                    aspect: wgpu::TextureAspect::All,
                },
                &stage.image.pixels,
                wgpu::TexelCopyBufferLayout {
                    offset: 0,
                    bytes_per_row: Some(stage.image.width * 4),
                    rows_per_image: Some(stage.image.height),
                },
                wgpu::Extent3d {
                    width: stage.image.width,
                    height: stage.image.height,
                    depth_or_array_layers: 1,
                },
            );
            self.texture_views.insert(stage.cache_key.clone(), texture);
        }
        let key = HudTextureKey::Image(stage.cache_key.clone(), stage.clamp);
        if !self.texture_groups.contains_key(&key) {
            let texture = &self.texture_views[&stage.cache_key];
            let sampler = if stage.clamp {
                &self.clamp_sampler
            } else {
                &self.repeat_sampler
            };
            let group = Self::make_texture_group(device, &self.texture_layout, texture, sampler);
            self.texture_groups.insert(key.clone(), group);
        }
        key
    }

    /// Builds and optionally uploads one frame of HUD batches.
    ///
    /// `canvas` supplies pictures, proportional bars, scoreboard numbers, text, and
    /// rectangles.  `size` is the logical `[width, height]` of the HUD and `time` is used
    /// for shader UV/animation evaluation in seconds.  `device`/`queue` create or upload
    /// material/font textures, while `belt`/`encoder` stage vertex and screen uploads.
    ///
    /// Returns `false` when there are no drawable vertices.  Returns `true` when the
    /// prepared vertex buffer and current pipelines/batches are ready for `draw`.
    /// Unchanged command lists and rectangles can reuse vertices unless the logical size
    /// changed.  This method does not begin or submit a render pass.
    pub fn prepare(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        belt: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        canvas: &Canvas,
        size: [f32; 2],
        time: f32,
    ) -> bool {
        profiling::scope!("render::hud_prepare");
        if self.last_commands_empty && canvas.commands.is_empty() && self.last_rects == canvas.rects
        {
            if self.vertices.is_empty() {
                return false;
            }
            if self.last_size != Some(size) {
                upload::write_buffer(
                    belt,
                    encoder,
                    &self.uniform_buf,
                    0,
                    bytemuck::cast_slice(&[size[0], size[1], 0.0, 0.0]),
                );
                self.last_size = Some(size);
            }
            return true;
        }
        self.vertices.clear();
        self.batches.clear();

        for command in &canvas.commands {
            match command {
                crate::canvas::HudDrawCmd::Pic(pic) => self.emit_pic(device, queue, pic, time),
                crate::canvas::HudDrawCmd::ProportionalBar(bar) => {
                    let Some((x, y, uv)) = crate::canvas::proportional_bar_slice(bar) else {
                        continue;
                    };
                    let frac = (bar.value as f32 / bar.max_value as f32).min(1.0);
                    let (w, h) = if bar.h > bar.w {
                        (bar.w, bar.h * frac)
                    } else {
                        (bar.w * frac, bar.h)
                    };
                    self.emit_pic(
                        device,
                        queue,
                        &crate::canvas::HudQuad {
                            shader: bar.shader.clone().unwrap_or_else(|| "$whiteimage".into()),
                            x,
                            y,
                            w,
                            h,
                            uv,
                            rotation: 0.0,
                            color: bar.color,
                            team_colors: None,
                            blend: crate::canvas::HudBlend::Alpha,
                        },
                        time,
                    );
                }
                crate::canvas::HudDrawCmd::SbNums(nums) => {
                    let text = nums.value.to_string();
                    let w = text.chars().count() as f32 * nums.char_w;
                    let [mut x, y] = nums.align.place(nums.x, nums.y, w, nums.char_h);
                    for ch in text.chars() {
                        if let Some(frame) = crate::canvas::sbnums_frame(ch) {
                            self.emit_pic(
                                device,
                                queue,
                                &crate::canvas::HudQuad {
                                    shader: "gfx/hud/sbnums".into(),
                                    x,
                                    y,
                                    w: nums.char_w,
                                    h: nums.char_h,
                                    uv: crate::canvas::sbnums_uv(frame),
                                    rotation: 0.0,
                                    color: nums.color,
                                    team_colors: None,
                                    blend: crate::canvas::HudBlend::Alpha,
                                },
                                time,
                            );
                        }
                        x += nums.char_w;
                    }
                }
                crate::canvas::HudDrawCmd::Text(text) => self.emit_text(device, queue, text),
            }
        }
        for r in &canvas.rects {
            self.push_quad(
                [
                    [r.x, r.y],
                    [r.x + r.w, r.y],
                    [r.x + r.w, r.y + r.h],
                    [r.x, r.y + r.h],
                ],
                [[0.0, 0.0], [1.0, 0.0], [1.0, 1.0], [0.0, 1.0]],
                r.color,
                BlendKey(6, 7),
                HudTextureKey::White,
            );
        }
        self.fonts.upload(queue, &self.font_texture);
        let pipeline_keys: Vec<_> = self.batches.iter().map(|batch| batch.blend).collect();
        for key in pipeline_keys {
            self.ensure_pipeline(device, format, key);
        }
        self.last_rects.clone_from(&canvas.rects);
        self.last_commands_empty = canvas.commands.is_empty();
        if self.vertices.is_empty() {
            self.uploaded_bytes.clear();
            return false;
        }
        let mut buffer_replaced = false;
        if self.vertices.len() > self.capacity {
            self.capacity = self.vertices.len().next_power_of_two();
            self.vertex_buf = Self::vertex_buffer(device, self.capacity);
            buffer_replaced = true;
        }
        if self.last_size != Some(size) {
            upload::write_buffer(
                belt,
                encoder,
                &self.uniform_buf,
                0,
                bytemuck::cast_slice(&[size[0], size[1], 0.0, 0.0]),
            );
            self.last_size = Some(size);
        }
        let vertex_bytes: &[u8] = bytemuck::cast_slice(&self.vertices);
        if buffer_replaced || upload_is_dirty(&self.uploaded_bytes, vertex_bytes) {
            upload::write_buffer(belt, encoder, &self.vertex_buf, 0, vertex_bytes);
            self.uploaded_bytes.clear();
            self.uploaded_bytes.extend_from_slice(vertex_bytes);
        }
        true
    }

    fn emit_pic(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        pic: &crate::canvas::HudQuad,
        time: f32,
    ) {
        let stages = self.materials.resolve(
            &pic.shader,
            pic.uv,
            pic.color,
            pic.team_colors,
            time,
            pic.blend,
        );
        let corners = pic.corners();
        for stage in stages {
            let blend = blend_key(stage.blend);
            let texture = self.ensure_image(device, queue, &stage);
            self.push_quad(corners, stage.uv, stage.color, blend, texture);
        }
    }

    fn emit_text(
        &mut self,
        _device: &wgpu::Device,
        _queue: &wgpu::Queue,
        text: &crate::canvas::StyledText,
    ) {
        let assets = self.materials.assets();
        if let Some(layout) = self.fonts.layout(
            assets,
            &text.font,
            text.align,
            text.pos,
            text.color,
            text.parse_color_tokens,
            text.max_width,
            &text.text,
        ) {
            for glyph in layout.glyphs {
                let uv = super::material::uv_corners(glyph.uv);
                self.push_quad(
                    [
                        [glyph.x, glyph.y],
                        [glyph.x + glyph.w, glyph.y],
                        [glyph.x + glyph.w, glyph.y + glyph.h],
                        [glyph.x, glyph.y + glyph.h],
                    ],
                    uv,
                    glyph.color,
                    BlendKey(6, 7),
                    HudTextureKey::Font,
                );
            }
        } else {
            let pixel = (text.font.size_px / 7.0).max(0.5);
            let fallback_text = crate::canvas::font::strip_color_tokens(&text.text);
            let mut fallback = Canvas::default();
            let [x, y] = text.align.place(
                text.pos[0],
                text.pos[1],
                fallback_text.chars().count() as f32 * 6.0 * pixel,
                7.0 * pixel,
            );
            fallback.text(&fallback_text, [x, y], pixel, text.color);
            for r in fallback.rects {
                self.push_quad(
                    [
                        [r.x, r.y],
                        [r.x + r.w, r.y],
                        [r.x + r.w, r.y + r.h],
                        [r.x, r.y + r.h],
                    ],
                    [[0.0, 0.0], [1.0, 0.0], [1.0, 1.0], [0.0, 1.0]],
                    r.color,
                    BlendKey(6, 7),
                    HudTextureKey::White,
                );
            }
        }
    }

    fn push_quad(
        &mut self,
        corners: [[f32; 2]; 4],
        uv: [[f32; 2]; 4],
        color: [f32; 4],
        blend: BlendKey,
        texture: HudTextureKey,
    ) {
        let start = self.vertices.len() as u32;
        for i in [0, 1, 2, 0, 2, 3] {
            self.vertices.push(HudVertex {
                position: corners[i],
                uv: uv[i],
                color,
            });
        }
        let end = self.vertices.len() as u32;
        if let Some(last) = self.batches.last_mut()
            && last.end == start
            && last.blend == blend
            && last.texture == texture
        {
            last.end = end;
        } else {
            self.batches.push(HudBatch {
                start,
                end,
                blend,
                texture,
            });
        }
    }

    #[allow(dead_code)]
    #[allow(clippy::too_many_arguments)]
    /// Prepares and draws the HUD into `target`.
    ///
    /// It calls [`crate::overlay::HudPass::prepare`] with `canvas`, `size`, and `time`, then opens a
    /// load/store render pass with no depth attachment if there are visible vertices.
    /// `format` must match `target`, and `belt`/`encoder` follow the staging submission
    /// rules of the caller.  The method does not submit `encoder`.
    pub fn render_onto(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        belt: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        target: &wgpu::TextureView,
        canvas: &Canvas,
        size: [f32; 2],
        time: f32,
    ) {
        if !self.prepare(device, queue, format, belt, encoder, canvas, size, time) {
            return;
        }
        let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("HUD overlay"),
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
        self.draw(&mut pass);
    }
    /// Emits all prepared HUD batches into `pass`.
    ///
    /// Call only after a successful [`crate::overlay::HudPass::prepare`] or
    /// [`crate::overlay::HudPass::render_onto`] has
    /// prepared the batch list.  The pass must match the target format and allow the
    /// screen bind group, vertex layout, blend pipelines, and texture bind groups used
    /// by this pass.
    pub fn draw<'a>(&'a self, pass: &mut wgpu::RenderPass<'a>) {
        pass.set_bind_group(0, &self.bind_group, &[]);
        pass.set_vertex_buffer(0, self.vertex_buf.slice(..));
        for batch in &self.batches {
            let Some(pipeline) = self.pipelines.get(&batch.blend) else {
                continue;
            };
            let Some(texture) = self.texture_groups.get(&batch.texture) else {
                continue;
            };
            pass.set_pipeline(pipeline);
            pass.set_bind_group(1, texture, &[]);
            pass.draw(batch.start..batch.end, 0..1);
        }
    }
}

fn blend_factor_from_id(value: u8) -> wgpu::BlendFactor {
    match value {
        0 => wgpu::BlendFactor::Zero,
        1 => wgpu::BlendFactor::One,
        2 => wgpu::BlendFactor::Src,
        3 => wgpu::BlendFactor::OneMinusSrc,
        4 => wgpu::BlendFactor::Dst,
        5 => wgpu::BlendFactor::OneMinusDst,
        6 => wgpu::BlendFactor::SrcAlpha,
        7 => wgpu::BlendFactor::OneMinusSrcAlpha,
        8 => wgpu::BlendFactor::DstAlpha,
        _ => wgpu::BlendFactor::OneMinusDstAlpha,
    }
}

fn blend_key(blend: qf_content::shader::Blend) -> BlendKey {
    let id = |f: qf_content::shader::BlendFactor| match f {
        qf_content::shader::BlendFactor::Zero => 0,
        qf_content::shader::BlendFactor::One => 1,
        qf_content::shader::BlendFactor::SrcColor => 2,
        qf_content::shader::BlendFactor::OneMinusSrcColor => 3,
        qf_content::shader::BlendFactor::DstColor => 4,
        qf_content::shader::BlendFactor::OneMinusDstColor => 5,
        qf_content::shader::BlendFactor::SrcAlpha => 6,
        qf_content::shader::BlendFactor::OneMinusSrcAlpha => 7,
        qf_content::shader::BlendFactor::DstAlpha => 8,
        qf_content::shader::BlendFactor::OneMinusDstAlpha => 9,
    };
    BlendKey(id(blend.src), id(blend.dst))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identical_upload_bytes_are_clean() {
        let bytes = [1_u8, 2, 3, 4];
        assert!(!upload_is_dirty(&bytes, &bytes));
        assert!(upload_is_dirty(&bytes, &[1, 2, 4, 4]));
        assert!(upload_is_dirty(&[], &[1]));
    }

    #[test]
    fn hud_commands_are_uploaded_before_top_rectangles() {
        use qf_content::assets::AssetManager;
        use std::sync::Arc;
        let mut selected = None;
        for backends in crate::upload::backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            if let Ok(adapter) = pollster::block_on(
                instance.request_adapter(&wgpu::RequestAdapterOptions::default()),
            ) && let Ok(pair) =
                pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            {
                selected = Some(pair);
                break;
            }
        }
        let Some((device, queue)) = selected else {
            eprintln!("skipped: no wgpu adapter available");
            return;
        };
        let format = wgpu::TextureFormat::Rgba8Unorm;
        let mut pass = HudPass::new(&device, &queue, format, Arc::new(AssetManager::new()));
        let mut belt = crate::upload::create_staging_belt(&device);
        let mut encoder = device.create_command_encoder(&Default::default());
        let mut canvas = Canvas::default();
        canvas.draw_pic("$whiteimage", 10.0, 10.0, 5.0, 5.0, [1.0, 0.0, 0.0, 1.0]);
        canvas.rects.push(crate::canvas::Rect {
            x: 30.0,
            y: 10.0,
            w: 5.0,
            h: 5.0,
            color: [0.0, 0.0, 1.0, 1.0],
        });
        assert!(pass.prepare(
            &device,
            &queue,
            format,
            &mut belt,
            &mut encoder,
            &canvas,
            [64.0, 64.0],
            0.0
        ));
        assert_eq!(pass.vertices.first().unwrap().position, [10.0, 10.0]);
        assert_eq!(pass.vertices[6].position, [30.0, 10.0]);
        belt.finish_and_recall_on_submit(&encoder);
        queue.submit([encoder.finish()]);
    }
}
