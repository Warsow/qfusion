//! wgpu renderer for the BSP reader's parsed world mesh.

use std::sync::Arc;
use std::time::Instant;

use bytemuck::{Pod, Zeroable};
use winit::window::Window;

use qf_content::bsp::{Bsp, WorldMesh};
use qf_math::{Mat4, Vec3, ViewAngles, fov_y_from_x};
use qf_sim::combat::Projectile;
use qf_sim::entities::MoverPose;
use qf_sim::movement::pmove::ZOOM_TIME;

use crate::fx::Fx;
use crate::fx_render::FxRenderer;
#[cfg(feature = "profile")]
use crate::gpu_profile::GpuProfiler;
use crate::hud::Canvas;
use crate::hud_model_pass::HudModelPass;
use crate::model_render::{DynamicProp, ModelRenderer, props_from_asset_requirements};
use crate::upload;
use crate::world::{Content, DEPTH_FORMAT, WorldRenderer};

/// Default horizontal field of view in degrees (Warsow's `fov` convention).
pub const DEFAULT_FOV_X: f32 = 100.0;
/// Fully zoomed horizontal field of view (`DEFAULT_ZOOMFOV` in the C++ client).
const ZOOM_FOV_X: f32 = 30.0;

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

pub(crate) struct HudPass {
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
    last_rects: Vec<crate::hud::Rect>,
    last_commands_empty: bool,
    batches: Vec<HudBatch>,
    white_texture: wgpu::Texture,
    font_texture: wgpu::Texture,
    texture_views: std::collections::HashMap<String, wgpu::Texture>,
    texture_groups: std::collections::HashMap<HudTextureKey, wgpu::BindGroup>,
    clamp_sampler: wgpu::Sampler,
    repeat_sampler: wgpu::Sampler,
    materials: crate::hud_material::HudMaterialCache,
    fonts: crate::font::FontSystem,
}

impl HudPass {
    const INITIAL_CAPACITY: usize = 4096;

    pub(crate) fn new(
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
        let fonts = crate::font::FontSystem::new();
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
            materials: crate::hud_material::HudMaterialCache::new(assets),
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
        stage: &crate::hud_material::ResolvedHudStage,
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

    pub(crate) fn prepare(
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
                crate::hud::HudDrawCmd::Pic(pic) => self.emit_pic(device, queue, pic, time),
                crate::hud::HudDrawCmd::ProportionalBar(bar) => {
                    let Some((x, y, uv)) = crate::hud::proportional_bar_slice(bar) else {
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
                        &crate::hud::HudQuad {
                            shader: bar.shader.clone().unwrap_or_else(|| "$whiteimage".into()),
                            x,
                            y,
                            w,
                            h,
                            uv,
                            rotation: 0.0,
                            color: bar.color,
                            team_colors: None,
                            blend: crate::hud::HudBlend::Alpha,
                        },
                        time,
                    );
                }
                crate::hud::HudDrawCmd::SbNums(nums) => {
                    let text = nums.value.to_string();
                    let w = text.chars().count() as f32 * nums.char_w;
                    let [mut x, y] = nums.align.place(nums.x, nums.y, w, nums.char_h);
                    for ch in text.chars() {
                        if let Some(frame) = crate::hud::sbnums_frame(ch) {
                            self.emit_pic(
                                device,
                                queue,
                                &crate::hud::HudQuad {
                                    shader: "gfx/hud/sbnums".into(),
                                    x,
                                    y,
                                    w: nums.char_w,
                                    h: nums.char_h,
                                    uv: crate::hud::sbnums_uv(frame),
                                    rotation: 0.0,
                                    color: nums.color,
                                    team_colors: None,
                                    blend: crate::hud::HudBlend::Alpha,
                                },
                                time,
                            );
                        }
                        x += nums.char_w;
                    }
                }
                crate::hud::HudDrawCmd::Text(text) => self.emit_text(device, queue, text),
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
        pic: &crate::hud::HudQuad,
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
        text: &crate::hud::StyledText,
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
                let uv = crate::hud_material::uv_corners(glyph.uv);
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
            let fallback_text = crate::font::strip_color_tokens(&text.text);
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
    pub(crate) fn render_onto(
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
    pub(crate) fn draw<'a>(&'a self, pass: &mut wgpu::RenderPass<'a>) {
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
pub struct Renderer {
    hud: HudPass,
    hud_models: HudModelPass,
    world: WorldRenderer,
    models: ModelRenderer,
    fx: FxRenderer,
    surface: wgpu::Surface<'static>,
    device: wgpu::Device,
    queue: wgpu::Queue,
    uploads: wgpu::util::StagingBelt,
    config: wgpu::SurfaceConfiguration,
    /// Non-sRGB view format: the legacy renderer blends in gamma space.
    world_format: wgpu::TextureFormat,
    depth_view: wgpu::TextureView,
    start: Instant,
    /// Horizontal field of view in degrees.
    fov_x: f32,
    #[cfg(feature = "profile")]
    gpu_profile: Option<GpuProfiler>,
}

impl Renderer {
    pub fn new(
        fov_x: f32,
        window: Arc<Window>,
        content: &Arc<Content>,
        bsp: &Bsp,
        mesh: &WorldMesh,
        submodels: Vec<(usize, WorldMesh)>,
        entity_assets: &[qf_sim::entities::EntityAssetRequirements],
        static_assets: &[qf_content::assets::AssetReference],
    ) -> Result<Self, Box<dyn std::error::Error>> {
        profiling::scope!("render::new");
        if mesh.positions.is_empty() || mesh.indices.is_empty() {
            return Err("parsed BSP world mesh contains no renderable triangles".into());
        }
        let size = window.inner_size();
        let mut initialized = None;
        let mut last_backend_error = String::new();
        for backends in upload::backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            let surface = match instance.create_surface(Arc::clone(&window)) {
                Ok(surface) => surface,
                Err(error) => {
                    last_backend_error = error.to_string();
                    continue;
                }
            };
            match pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions {
                compatible_surface: Some(&surface),
                ..Default::default()
            })) {
                Ok(adapter) => {
                    initialized = Some((surface, adapter));
                    break;
                }
                Err(error) => last_backend_error = error.to_string(),
            }
        }
        let (surface, adapter) = initialized.ok_or_else(|| {
            format!("no compatible wgpu adapter (last backend error: {last_backend_error})")
        })?;
        #[cfg(feature = "profile")]
        let supported_timestamp_queries =
            adapter.features().contains(wgpu::Features::TIMESTAMP_QUERY);
        let required_features = if cfg!(feature = "profile") {
            #[cfg(feature = "profile")]
            {
                wgpu::Features::TIMESTAMP_QUERY & adapter.features()
            }
            #[cfg(not(feature = "profile"))]
            {
                wgpu::Features::empty()
            }
        } else {
            wgpu::Features::empty()
        };
        let (device, queue) =
            pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor {
                required_features,
                ..Default::default()
            }))?;

        let mut config = surface
            .get_default_config(&adapter, size.width.max(1), size.height.max(1))
            .ok_or("surface is not supported by the selected adapter")?;
        config.present_mode = wgpu::PresentMode::AutoVsync;
        let world_format = config.format.remove_srgb_suffix();
        if world_format != config.format {
            config.view_formats.push(world_format);
        }
        surface.configure(&device, &config);

        let (world, models, fx) = upload::with_texture_upload_batch(&device, &queue, || {
            let world = WorldRenderer::new(
                &device,
                &queue,
                world_format,
                content.as_ref(),
                bsp,
                mesh,
                &submodels,
            )?;
            let mut models = ModelRenderer::new(
                &device,
                &queue,
                world_format,
                content.as_ref(),
                props_from_asset_requirements(entity_assets, &bsp.lightgrid),
            );
            models.preload_models(&device, &queue, content.as_ref(), static_assets);
            let fx = FxRenderer::new(
                &device,
                &queue,
                world_format,
                content.as_ref(),
                static_assets,
            );
            Ok::<_, Box<dyn std::error::Error>>((world, models, fx))
        })?;
        let depth_view = create_depth_view(&device, config.width, config.height);
        let hud = HudPass::new(&device, &queue, config.format, Arc::clone(content));
        let mut hud_models = HudModelPass::new(&device, config.format, Arc::clone(content));
        hud_models.resize(&device, config.width, config.height);
        #[cfg(feature = "profile")]
        let gpu_profile = if supported_timestamp_queries {
            GpuProfiler::new(&device, &queue, wgpu::Features::TIMESTAMP_QUERY)
        } else {
            tracing::info!(
                target: "qf_client::gpu",
                "GPU timestamp profiling unavailable: adapter lacks TIMESTAMP_QUERY"
            );
            None
        };
        let uploads = upload::create_staging_belt(&device);
        Ok(Self {
            hud,
            hud_models,
            world,
            models,
            fx,
            surface,
            device,
            queue,
            uploads,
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
        self.surface.configure(&self.device, &self.config);
        self.depth_view = create_depth_view(&self.device, width, height);
        self.hud_models.resize(&self.device, width, height);
    }

    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        self.models.set_entities_visible(changes);
    }

    pub fn set_dynamic_props(&mut self, content: &Content, props: &[DynamicProp]) {
        self.models
            .set_dynamic_props(&self.device, &self.queue, content, props);
    }

    pub fn size(&self) -> [f32; 2] {
        [self.config.width as f32, self.config.height as f32]
    }

    pub fn render(
        &mut self,
        eye: [f32; 3],
        view_angles: [f32; 3],
        zoom_time: i32,
        movers: &[MoverPose],
        projectiles: &[Projectile],
        fx: &Fx,
        hud: &Canvas,
    ) {
        profiling::scope!("render::frame");
        let frame = {
            profiling::scope!("render::acquire_surface");
            match self.surface.get_current_texture() {
                wgpu::CurrentSurfaceTexture::Success(t)
                | wgpu::CurrentSurfaceTexture::Suboptimal(t) => t,
                wgpu::CurrentSurfaceTexture::Outdated | wgpu::CurrentSurfaceTexture::Lost => {
                    self.surface.configure(&self.device, &self.config);
                    return;
                }
                // Timeout/occluded/etc.: skip this frame.
                _ => return,
            }
        };
        #[cfg(feature = "profile")]
        let gpu_slot = self
            .gpu_profile
            .as_mut()
            .and_then(|profile| profile.begin_frame(&self.device));

        let aspect = self.config.width as f32 / self.config.height as f32;
        let fov_x = zoomed_fov(self.fov_x, zoom_time);
        let mvp = view_projection(eye, view_angles, aspect, fov_x);
        let time = self.start.elapsed().as_secs_f32();
        let mut encoder = self.device.create_command_encoder(&Default::default());
        {
            profiling::scope!("render::prepare");
            self.world
                .prepare(&mut self.uploads, &mut encoder, mvp, eye, time, movers);
            self.models
                .prepare(&mut self.uploads, &mut encoder, mvp, eye, time);
            self.fx.prepare(
                &self.device,
                &mut self.uploads,
                &mut encoder,
                mvp,
                eye,
                view_angles,
                time,
                projectiles,
                fx,
            );
        }

        let world_view = frame.texture.create_view(&wgpu::TextureViewDescriptor {
            format: Some(self.world_format),
            ..Default::default()
        });
        let color_view = frame.texture.create_view(&Default::default());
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
            self.world.draw_opaque(&mut pass);
            self.models.draw_opaque(&mut pass);
            self.world.draw_translucent(&mut pass);
            self.models.draw_blended(&mut pass);
            self.fx.draw(&mut pass);
        }
        self.hud_models
            .render_onto(&self.device, &self.queue, &mut encoder, &color_view, hud);
        let size = self.size();
        let hud_ready = self.hud.prepare(
            &self.device,
            &self.queue,
            self.config.format,
            &mut self.uploads,
            &mut encoder,
            hud,
            size,
            time,
        );
        if hud_ready {
            #[cfg(feature = "profile")]
            let timestamps = gpu_slot.and_then(|slot| {
                self.gpu_profile
                    .as_mut()
                    .map(|profile| profile.hud_timestamps(slot))
            });
            #[cfg(not(feature = "profile"))]
            let timestamps = None;
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("HUD"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: &color_view,
                    depth_slice: None,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Load,
                        store: wgpu::StoreOp::Store,
                    },
                })],
                depth_stencil_attachment: None,
                timestamp_writes: timestamps,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            self.hud.draw(&mut pass);
        }
        #[cfg(feature = "profile")]
        if let Some(slot) = gpu_slot
            && let Some(profile) = &self.gpu_profile
        {
            profile.resolve_and_copy(&mut encoder, slot);
        }
        {
            profiling::scope!("render::submit");
            self.uploads.finish_and_recall_on_submit(&encoder);
            self.queue.submit([encoder.finish()]);
            #[cfg(feature = "profile")]
            if let Some(slot) = gpu_slot
                && let Some(profile) = &self.gpu_profile
            {
                profile.map_after_submit(slot);
            }
        }
        {
            profiling::scope!("render::present");
            self.queue.present(frame);
        }
    }
}

pub(crate) fn zoomed_fov(fov_x: f32, zoom_time: i32) -> f32 {
    let amount = zoom_time.clamp(0, ZOOM_TIME) as f32 / ZOOM_TIME as f32;
    fov_x + (ZOOM_FOV_X - fov_x) * amount
}

/// Perspective view-projection for the persistent client view angles (pitch, yaw, roll).
pub fn view_projection(
    eye: [f32; 3],
    view_angles: [f32; 3],
    aspect: f32,
    fov_x_degrees: f32,
) -> Mat4 {
    let fov_y = fov_y_from_x(fov_x_degrees, aspect);
    let eye = Vec3::from_array(eye);
    let forward = ViewAngles::from_array(view_angles).forward();
    let target = eye + forward;
    let view = Mat4::look_at_rh(eye, target, Vec3::Z);
    let proj = Mat4::perspective_rh_reversed_z(fov_y, aspect, 1.0, 16_384.0);
    proj * view
}

#[cfg(test)]
pub fn begin_world_pass<'e>(
    encoder: &'e mut wgpu::CommandEncoder,
    color: &wgpu::TextureView,
    depth: &wgpu::TextureView,
) -> wgpu::RenderPass<'e> {
    begin_world_pass_with_timestamps(encoder, color, depth, None)
}

pub(crate) fn begin_world_pass_with_timestamps<'e>(
    encoder: &'e mut wgpu::CommandEncoder,
    color: &wgpu::TextureView,
    depth: &wgpu::TextureView,
    timestamp_writes: Option<wgpu::RenderPassTimestampWrites<'_>>,
) -> wgpu::RenderPass<'e> {
    encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
        label: Some("BSP world"),
        color_attachments: &[Some(wgpu::RenderPassColorAttachment {
            view: color,
            depth_slice: None,
            resolve_target: None,
            ops: wgpu::Operations {
                load: wgpu::LoadOp::Clear(wgpu::Color {
                    r: 0.05,
                    g: 0.06,
                    b: 0.09,
                    a: 1.0,
                }),
                store: wgpu::StoreOp::Store,
            },
        })],
        depth_stencil_attachment: Some(wgpu::RenderPassDepthStencilAttachment {
            view: depth,
            depth_ops: Some(wgpu::Operations {
                load: wgpu::LoadOp::Clear(0.0),
                store: wgpu::StoreOp::Discard,
            }),
            stencil_ops: None,
        }),
        timestamp_writes,
        occlusion_query_set: None,
        multiview_mask: None,
    })
}

pub fn create_depth_view(device: &wgpu::Device, width: u32, height: u32) -> wgpu::TextureView {
    device
        .create_texture(&wgpu::TextureDescriptor {
            label: Some("depth"),
            size: wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: DEPTH_FORMAT,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            view_formats: &[],
        })
        .create_view(&Default::default())
}

#[cfg(test)]
mod tests {
    use super::{DEFAULT_FOV_X, ZOOM_FOV_X, ZOOM_TIME, upload_is_dirty, zoomed_fov};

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
            ) && let Ok(device) =
                pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            {
                selected = Some(device);
                break;
            }
        }
        let Some((device, queue)) = selected else {
            eprintln!("skipped: no wgpu adapter available");
            return;
        };
        let format = wgpu::TextureFormat::Rgba8Unorm;
        let mut pass = super::HudPass::new(&device, &queue, format, Arc::new(AssetManager::new()));
        let mut belt = crate::upload::create_staging_belt(&device);
        let mut encoder = device.create_command_encoder(&Default::default());
        let mut canvas = crate::hud::Canvas::default();
        canvas.draw_pic("$whiteimage", 10.0, 10.0, 5.0, 5.0, [1.0, 0.0, 0.0, 1.0]);
        canvas.rects.push(crate::hud::Rect {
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

    #[test]
    fn zoom_fov_matches_legacy_transition() {
        assert_eq!(zoomed_fov(DEFAULT_FOV_X, 0), DEFAULT_FOV_X);
        assert_eq!(
            zoomed_fov(DEFAULT_FOV_X, ZOOM_TIME / 2),
            (DEFAULT_FOV_X + ZOOM_FOV_X) * 0.5
        );
        assert_eq!(zoomed_fov(DEFAULT_FOV_X, ZOOM_TIME), ZOOM_FOV_X);
        assert_eq!(zoomed_fov(DEFAULT_FOV_X, ZOOM_TIME * 2), ZOOM_FOV_X);
    }
}
