//! Scissored, fullbright MD3 models drawn as part of the 2D HUD overlay.

#![allow(dead_code)]

use std::collections::HashMap;
use std::sync::Arc;

use bytemuck::{Pod, Zeroable};
use wgpu::util::DeviceExt;

use qf_content::assets::AssetManager;
use qf_content::md3::Md3Model;
use qf_content::shader::{Blend, Shader};
use qf_math::{Mat4, Vec3, Vec4, fov_y_from_x};

use crate::canvas::{Canvas, HudModelDraw};
use crate::model::{strip_extension, surface_looks, tag_matrix};
use crate::seams::PackedDynamicLights;
use crate::world::{DEPTH_FORMAT, blend_factor, upload_texture};

const HUD_MODEL_FOV_X: f32 = 30.0;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct Vertex {
    position: [f32; 3],
    normal: [f32; 3],
    uv: [f32; 2],
    color: [f32; 4],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct ViewUniform {
    mvp: Mat4,
    eye: [f32; 4],
    light_count: [f32; 4],
    lights: PackedDynamicLights,
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct InstanceUniform {
    model: Mat4,
    tint: [f32; 4],
    light_dir: Vec4,
    ambient: Vec4,
    diffuse: Vec4,
}

#[derive(Clone, Copy, PartialEq)]
struct PipelineKey {
    blend: Option<Blend>,
    alpha_test: bool,
    depth_write: bool,
    lit: bool,
}

struct Surface {
    vertices: wgpu::Buffer,
    indices: wgpu::Buffer,
    index_count: u32,
    texture: wgpu::BindGroup,
    pipeline: usize,
    blended: bool,
}

struct LoadedModel {
    parsed: Arc<Md3Model>,
    surfaces: Vec<Surface>,
    mins: Vec3,
    maxs: Vec3,
}

struct PreparedPart {
    model: usize,
    instance: wgpu::BindGroup,
}

struct PreparedDraw {
    viewport: [f32; 4],
    scissor: [u32; 4],
    view: wgpu::BindGroup,
    parts: Vec<PreparedPart>,
}

/// Camera-distance and center offsets derived from an MD3 HUD model's bounds.
///
/// The framing is independent of a viewport until [`HudModelFraming::mvp`] receives an
/// aspect ratio.  It translates and rotates the model so combined bounds fit the fixed
/// 30-degree HUD-model FOV.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct HudModelFraming {
    /// Forward camera distance from the model origin in world units.
    pub dist_x: f32,
    /// Y offset that centers the model bounds in the HUD camera Y direction.
    pub center_y: f32,
    /// Z offset that centers the model bounds in the HUD camera Z direction.
    pub center_z: f32,
}

impl HudModelFraming {
    /// Computes framing offsets from an MD3 model's first-frame bounds.
    ///
    /// The height is the maximum of Z height and Y height, with a minimum of 8 world
    /// units.  `dist_x` places the model 0.5 * height / 0.179 forward; `center_y` and
    /// `center_z` translate the model bounds to around the HUD camera origin.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_math::Vec3;
    /// use qf_render::overlay::HudModelFraming;
    ///
    /// let framing = HudModelFraming::new(
    ///     Vec3::new(-4.0, -10.0, -20.0),
    ///     Vec3::new(4.0, 10.0, 20.0),
    /// );
    /// assert_eq!([framing.center_y, framing.center_z], [0.0, 0.0]);
    /// assert!((framing.dist_x - 0.5 * 40.0 / 0.179).abs() < 1e-5);
    /// ```
    pub fn new(mins: Vec3, maxs: Vec3) -> Self {
        let height_z = (maxs.z - mins.z).max(maxs.y - mins.y).max(8.0);
        Self {
            dist_x: 0.5 * height_z / 0.179,
            center_y: -0.5 * (mins.y + maxs.y),
            center_z: -0.5 * (mins.z + maxs.z),
        }
    }

    /// Builds the model-to-HUD-camera matrix.
    ///
    /// It first centers the bounds locally, rotates around positive Z by `yaw_degrees`,
    /// and finally moves forward along positive X by `dist_x`.  The return value is in
    /// world/model units and is multiplied by the model attachment local transform before
    /// being passed to the vertex shader.
    pub fn model_matrix(self, yaw_degrees: f32) -> Mat4 {
        Mat4::from_translation(Vec3::new(self.dist_x, 0.0, 0.0))
            * Mat4::from_rotation_z(yaw_degrees.to_radians())
            * Mat4::from_translation(Vec3::new(0.0, self.center_y, self.center_z))
    }

    /// Builds the right-handed HUD view/projection matrix.
    ///
    /// The fixed horizontal FOV is 30 degrees.  `aspect` is target width divided by height
    /// and is clamped to at least 0.01.  The result uses reversed Z with near 1 and far
    /// 4096 and views along positive X.
    pub fn view_projection(aspect: f32) -> Mat4 {
        let view = Mat4::look_at_rh(Vec3::ZERO, Vec3::X, Vec3::Z);
        let projection = Mat4::perspective_rh_reversed_z(
            fov_y_from_x(HUD_MODEL_FOV_X, aspect.max(0.01)),
            aspect.max(0.01),
            1.0,
            4096.0,
        );
        projection * view
    }

    /// Builds the complete view-projection-model matrix for this framing.
    ///
    /// `yaw_degrees` rotates the model around positive Z and `aspect` is the viewport
    /// width divided by height.
    pub fn mvp(self, yaw_degrees: f32, aspect: f32) -> Mat4 {
        Self::view_projection(aspect) * self.model_matrix(yaw_degrees)
    }
}

/// GPU pass for scissored, fullbright MD3 models rendered as HUD canvas elements.
///
/// The pass owns shader modules/pipelines, model and texture caches, a sampler, and a
/// private depth texture matching the configured HUD viewport.  Models are resolved
/// lazily by VFS path plus optional shader override.  Attached parts are placed from the
/// base MD3's first-frame tag and the pass renders opaque then blended surfaces.
///
/// Construction is device-specific.  Call [`HudModelPass::resize`] before a target size
/// changes, then [`HudModelPass::render_onto`] with the same target color format and a
/// compatible command encoder.
pub struct HudModelPass {
    assets: Arc<AssetManager>,
    format: wgpu::TextureFormat,
    module: wgpu::ShaderModule,
    layout: wgpu::PipelineLayout,
    view_layout: wgpu::BindGroupLayout,
    instance_layout: wgpu::BindGroupLayout,
    texture_layout: wgpu::BindGroupLayout,
    sampler: wgpu::Sampler,
    pipelines: Vec<(PipelineKey, wgpu::RenderPipeline)>,
    models: Vec<LoadedModel>,
    model_ids: HashMap<String, usize>,
    textures: HashMap<String, wgpu::TextureView>,
    depth: wgpu::TextureView,
    width: u32,
    height: u32,
}

impl HudModelPass {
    /// Creates GPU resources and an initially 1x1 HUD-model depth target.
    ///
    /// `format` must match the target texture format for later model render passes.
    /// `assets` supplies MD3 models, shaders, and textures.  Pipelines and models are
    /// allocated lazily during `render_onto`; missing models simply omit that model part.
    pub fn new(
        device: &wgpu::Device,
        format: wgpu::TextureFormat,
        assets: Arc<AssetManager>,
    ) -> Self {
        let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("HUD MD3"),
            source: wgpu::ShaderSource::Wgsl(include_str!("../model/model.wgsl").into()),
        });
        let uniform_layout = |label| {
            device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
                label: Some(label),
                entries: &[wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::VERTEX | wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Buffer {
                        ty: wgpu::BufferBindingType::Uniform,
                        has_dynamic_offset: false,
                        min_binding_size: None,
                    },
                    count: None,
                }],
            })
        };
        let view_layout = uniform_layout("HUD MD3 view");
        let instance_layout = uniform_layout("HUD MD3 instance");
        let texture_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("HUD MD3 texture"),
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
            label: Some("HUD MD3"),
            bind_group_layouts: &[
                Some(&view_layout),
                Some(&instance_layout),
                Some(&texture_layout),
            ],
            immediate_size: 0,
        });
        let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            address_mode_u: wgpu::AddressMode::Repeat,
            address_mode_v: wgpu::AddressMode::Repeat,
            mag_filter: wgpu::FilterMode::Linear,
            min_filter: wgpu::FilterMode::Linear,
            mipmap_filter: wgpu::MipmapFilterMode::Linear,
            ..Default::default()
        });
        let depth = create_hud_depth(device, 1, 1);
        Self {
            assets,
            format,
            module,
            layout,
            view_layout,
            instance_layout,
            texture_layout,
            sampler,
            pipelines: Vec::new(),
            models: Vec::new(),
            model_ids: HashMap::new(),
            textures: HashMap::new(),
            depth,
            width: 1,
            height: 1,
        }
    }

    /// Replaces the private depth target at pixel dimensions `width` by `height`.
    ///
    /// Width or height zero is ignored and preserves the existing 1x1-or-current depth
    /// target.  Non-zero dimensions create a `DEPTH_FORMAT` render attachment and should
    /// match the output target view dimensions.
    pub fn resize(&mut self, device: &wgpu::Device, width: u32, height: u32) {
        if width == 0 || height == 0 {
            return;
        }
        self.width = width;
        self.height = height;
        self.depth = create_hud_depth(device, width, height);
    }

    #[allow(clippy::too_many_arguments)]
    /// Resolves and renders `canvas.models_3d` onto `color`.
    ///
    /// Each HUD model rectangle is clipped to the pass target and converted to a viewport
    /// and integer scissor.  Models outside or smaller than 1 pixel are skipped.  Loaded
    /// parts use first-frame vertices, optional shader override, combined bounds framing,
    /// a fixed 30-degree horizontal FOV, and opaque-before-blended surface drawing.
    ///
    /// This method opens its own render pass, so it must not be called while the caller
    /// already has an active pass targeting `color`.  It does not submit `encoder`.
    pub fn render_onto(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        encoder: &mut wgpu::CommandEncoder,
        color: &wgpu::TextureView,
        canvas: &Canvas,
    ) {
        let prepared = self.prepare_draws(device, queue, &canvas.models_3d);
        if prepared.is_empty() {
            return;
        }
        {
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("HUD MD3 overlay"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: color,
                    depth_slice: None,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Load,
                        store: wgpu::StoreOp::Store,
                    },
                })],
                depth_stencil_attachment: Some(wgpu::RenderPassDepthStencilAttachment {
                    view: &self.depth,
                    depth_ops: Some(wgpu::Operations {
                        load: wgpu::LoadOp::Clear(0.0),
                        store: wgpu::StoreOp::Discard,
                    }),
                    stencil_ops: None,
                }),
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
            for draw in prepared {
                let [vx, vy, vw, vh] = draw.viewport;
                let [sx, sy, sw, sh] = draw.scissor;
                pass.set_viewport(vx, vy, vw, vh, 0.0, 1.0);
                pass.set_scissor_rect(sx, sy, sw, sh);
                pass.set_bind_group(0, &draw.view, &[]);
                for blended in [false, true] {
                    for part in &draw.parts {
                        pass.set_bind_group(1, &part.instance, &[]);
                        for surface in self.models[part.model]
                            .surfaces
                            .iter()
                            .filter(|s| s.blended == blended)
                        {
                            pass.set_pipeline(&self.pipelines[surface.pipeline].1);
                            pass.set_bind_group(2, &surface.texture, &[]);
                            pass.set_vertex_buffer(0, surface.vertices.slice(..));
                            pass.set_index_buffer(
                                surface.indices.slice(..),
                                wgpu::IndexFormat::Uint32,
                            );
                            pass.draw_indexed(0..surface.index_count, 0, 0..1);
                        }
                    }
                }
            }
        }
    }

    fn prepare_draws(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        draws: &[HudModelDraw],
    ) -> Vec<PreparedDraw> {
        let mut prepared = Vec::new();
        for draw in draws {
            let Some((viewport, scissor)) = clipped_rect(draw, self.width, self.height) else {
                continue;
            };
            if draw.models.is_empty() {
                continue;
            }
            let override_name = draw
                .shader_override
                .as_deref()
                .filter(|s| !s.eq_ignore_ascii_case("null"));
            let mut parts = Vec::new();
            for path in &draw.models {
                let Some(id) = self.ensure_model(device, queue, path, override_name) else {
                    continue;
                };
                parts.push((id, path.clone()));
            }
            if parts.is_empty() {
                continue;
            }
            let base = self.models[parts[0].0].parsed.clone();
            let base_path = parts[0].1.clone();
            let locals: Vec<_> = parts
                .iter()
                .enumerate()
                .map(|(index, (_id, path))| {
                    if index == 0 {
                        Mat4::IDENTITY
                    } else {
                        attachment_matrix(&base, &base_path, path)
                    }
                })
                .collect();
            let mut mins = Vec3::splat(f32::MAX);
            let mut maxs = Vec3::splat(f32::MIN);
            for ((id, _), local) in parts.iter().zip(&locals) {
                let model = &self.models[*id];
                for point in bounds_corners(model.mins, model.maxs) {
                    let p = local.transform_point(point);
                    expand_bounds(&mut mins, &mut maxs, Vec3::new(p.x, p.y, p.z));
                }
            }
            if !mins.x.is_finite() {
                continue;
            }
            let framing = HudModelFraming::new(mins, maxs);
            let aspect = viewport[2] / viewport[3];
            let view = ViewUniform {
                mvp: HudModelFraming::view_projection(aspect),
                eye: [0.0; 4],
                light_count: [0.0; 4],
                lights: Default::default(),
            };
            let view = self.uniform_group(
                device,
                queue,
                &self.view_layout,
                bytemuck::bytes_of(&view),
                "HUD MD3 view",
            );
            let mut prepared_parts = Vec::new();
            for ((id, _), local) in parts.into_iter().zip(locals) {
                let instance = InstanceUniform {
                    model: framing.model_matrix(draw.yaw_degrees) * local,
                    tint: [1.0; 4],
                    light_dir: Vec4::ZERO,
                    ambient: Vec4::splat(1.0),
                    diffuse: Vec4::ZERO,
                };
                prepared_parts.push(PreparedPart {
                    model: id,
                    instance: self.uniform_group(
                        device,
                        queue,
                        &self.instance_layout,
                        bytemuck::bytes_of(&instance),
                        "HUD MD3 instance",
                    ),
                });
            }
            prepared.push(PreparedDraw {
                viewport,
                scissor,
                view,
                parts: prepared_parts,
            });
        }
        prepared
    }

    fn ensure_model(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        path: &str,
        shader_override: Option<&str>,
    ) -> Option<usize> {
        let key = format!(
            "{}\0{}",
            path.to_ascii_lowercase(),
            shader_override.unwrap_or("").to_ascii_lowercase()
        );
        if let Some(index) = self.model_ids.get(&key) {
            return Some(*index);
        }
        let parsed = self.assets.model(path).ok()?;
        let mut surfaces = Vec::new();
        for surface in &parsed.surfaces {
            let shader_name = shader_override
                .or_else(|| surface.shaders.first().map(String::as_str))
                .map(strip_extension)
                .unwrap_or("");
            let shader = self.assets.resolve_shader(shader_name);
            self.build_surface(device, queue, surface, &shader, shader_name, &mut surfaces);
        }
        let mins = parsed.frames.first()?.mins;
        let maxs = parsed.frames.first()?.maxs;
        let index = self.models.len();
        self.models.push(LoadedModel {
            parsed,
            surfaces,
            mins,
            maxs,
        });
        self.model_ids.insert(key, index);
        Some(index)
    }

    #[allow(clippy::too_many_arguments)]
    fn build_surface(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        surface: &qf_content::md3::Md3Surface,
        shader: &Shader,
        fallback: &str,
        out: &mut Vec<Surface>,
    ) {
        let indices: Vec<u32> = surface.triangles.iter().flatten().copied().collect();
        let indices = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("HUD MD3 indices"),
            contents: bytemuck::cast_slice(&indices),
            usage: wgpu::BufferUsages::INDEX,
        });
        for look in surface_looks(shader, fallback) {
            let image_key = look.image.replace('\\', "/").to_ascii_lowercase();
            if !self.textures.contains_key(&image_key) {
                let images = self.assets.mip_chain(&look.image).unwrap_or_else(|_| {
                    Arc::from(qf_content::image::Rgba8Image::checker(64, 8).mip_chain())
                });
                self.textures.insert(
                    image_key.clone(),
                    upload_texture(device, queue, &look.image, &images),
                );
            }
            let texture = device.create_bind_group(&wgpu::BindGroupDescriptor {
                label: Some("HUD MD3 texture"),
                layout: &self.texture_layout,
                entries: &[
                    wgpu::BindGroupEntry {
                        binding: 0,
                        resource: wgpu::BindingResource::TextureView(&self.textures[&image_key]),
                    },
                    wgpu::BindGroupEntry {
                        binding: 1,
                        resource: wgpu::BindingResource::Sampler(&self.sampler),
                    },
                ],
            });
            let vertices: Vec<_> = surface
                .frame_positions(0)
                .iter()
                .zip(surface.frame_normals(0))
                .zip(&surface.uvs)
                .map(|((&position, &normal), &uv)| Vertex {
                    position: position.to_array(),
                    normal: normal.to_array(),
                    uv,
                    color: look.color,
                })
                .collect();
            let vertices = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
                label: Some("HUD MD3 vertices"),
                contents: bytemuck::cast_slice(&vertices),
                usage: wgpu::BufferUsages::VERTEX,
            });
            let key = PipelineKey {
                blend: look.blend,
                alpha_test: look.alpha_test,
                depth_write: look.depth_write,
                lit: look.lit,
            };
            let pipeline = match self
                .pipelines
                .iter()
                .position(|(candidate, _)| *candidate == key)
            {
                Some(index) => index,
                None => {
                    let pipeline =
                        make_pipeline(device, self.format, &self.module, &self.layout, key);
                    self.pipelines.push((key, pipeline));
                    self.pipelines.len() - 1
                }
            };
            out.push(Surface {
                vertices,
                indices: indices.clone(),
                index_count: indices.size() as u32 / 4,
                texture,
                pipeline,
                blended: look.blend.is_some(),
            });
        }
    }

    fn uniform_group(
        &self,
        device: &wgpu::Device,
        _queue: &wgpu::Queue,
        layout: &wgpu::BindGroupLayout,
        contents: &[u8],
        label: &str,
    ) -> wgpu::BindGroup {
        let buffer = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some(label),
            contents,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
        });
        device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some(label),
            layout,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: buffer.as_entire_binding(),
            }],
        })
    }
}

fn create_hud_depth(device: &wgpu::Device, width: u32, height: u32) -> wgpu::TextureView {
    device
        .create_texture(&wgpu::TextureDescriptor {
            label: Some("HUD MD3 depth"),
            size: wgpu::Extent3d {
                width: width.max(1),
                height: height.max(1),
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

fn clipped_rect(
    draw: &HudModelDraw,
    target_width: u32,
    target_height: u32,
) -> Option<([f32; 4], [u32; 4])> {
    let x0 = draw.x.max(0.0);
    let y0 = draw.y.max(0.0);
    let x1 = (draw.x + draw.w).min(target_width as f32);
    let y1 = (draw.y + draw.h).min(target_height as f32);
    if x1 - x0 < 1.0 || y1 - y0 < 1.0 {
        return None;
    }
    let sx = x0.floor() as u32;
    let sy = y0.floor() as u32;
    let ex = x1.ceil().min(target_width as f32) as u32;
    let ey = y1.ceil().min(target_height as f32) as u32;
    Some((
        [x0, y0, x1 - x0, y1 - y0],
        [sx, sy, ex.saturating_sub(sx), ey.saturating_sub(sy)],
    ))
}

fn attachment_matrix(base: &Md3Model, base_path: &str, path: &str) -> Mat4 {
    let base_name = strip_extension(
        base_path
            .trim_start_matches(['/', '\\'])
            .split(['/', '\\'])
            .next_back()
            .unwrap_or(""),
    );
    let file = strip_extension(
        path.trim_start_matches(['/', '\\'])
            .split(['/', '\\'])
            .next_back()
            .unwrap_or(""),
    );
    let suffix = file.strip_prefix(&format!("{base_name}_")).unwrap_or(file);
    base.tag(0, &format!("tag_{suffix}"))
        .map(tag_matrix)
        .unwrap_or(Mat4::IDENTITY)
}

fn bounds_corners(mins: Vec3, maxs: Vec3) -> [Vec3; 8] {
    [
        Vec3::new(mins.x, mins.y, mins.z),
        Vec3::new(maxs.x, mins.y, mins.z),
        Vec3::new(mins.x, maxs.y, mins.z),
        Vec3::new(maxs.x, maxs.y, mins.z),
        Vec3::new(mins.x, mins.y, maxs.z),
        Vec3::new(maxs.x, mins.y, maxs.z),
        Vec3::new(mins.x, maxs.y, maxs.z),
        Vec3::new(maxs.x, maxs.y, maxs.z),
    ]
}

fn expand_bounds(mins: &mut Vec3, maxs: &mut Vec3, p: Vec3) {
    mins.x = mins.x.min(p.x);
    mins.y = mins.y.min(p.y);
    mins.z = mins.z.min(p.z);
    maxs.x = maxs.x.max(p.x);
    maxs.y = maxs.y.max(p.y);
    maxs.z = maxs.z.max(p.z);
}

fn make_pipeline(
    device: &wgpu::Device,
    format: wgpu::TextureFormat,
    module: &wgpu::ShaderModule,
    layout: &wgpu::PipelineLayout,
    key: PipelineKey,
) -> wgpu::RenderPipeline {
    let blend_component = |blend: Blend| wgpu::BlendComponent {
        src_factor: blend_factor(blend.src),
        dst_factor: blend_factor(blend.dst),
        operation: wgpu::BlendOperation::Add,
    };
    let entry = match (key.blend.is_some(), key.alpha_test, key.lit) {
        (true, _, true) => "fs_blend",
        (true, _, false) => "fs_blend_unlit",
        (false, true, true) => "fs_test",
        (false, true, false) => "fs_test_unlit",
        (false, false, true) => "fs_opaque",
        (false, false, false) => "fs_opaque_unlit",
    };
    device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
        label: Some("HUD MD3"),
        layout: Some(layout),
        vertex: wgpu::VertexState {
            module,
            entry_point: Some("vs_main"),
            compilation_options: Default::default(),
            buffers: &[Some(wgpu::VertexBufferLayout {
                array_stride: std::mem::size_of::<Vertex>() as u64,
                step_mode: wgpu::VertexStepMode::Vertex,
                attributes: &wgpu::vertex_attr_array![0 => Float32x3, 1 => Float32x3, 2 => Float32x2, 3 => Float32x4],
            })],
        },
        fragment: Some(wgpu::FragmentState {
            module,
            entry_point: Some(entry),
            compilation_options: Default::default(),
            targets: &[Some(wgpu::ColorTargetState {
                format,
                blend: key.blend.map(|blend| wgpu::BlendState { color: blend_component(blend), alpha: blend_component(blend) }),
                write_mask: wgpu::ColorWrites::ALL,
            })],
        }),
        primitive: wgpu::PrimitiveState { cull_mode: None, ..Default::default() },
        depth_stencil: Some(wgpu::DepthStencilState {
            format: DEPTH_FORMAT,
            depth_write_enabled: Some(key.depth_write),
            depth_compare: Some(wgpu::CompareFunction::GreaterEqual),
            stencil: Default::default(),
            bias: Default::default(),
        }),
        multisample: Default::default(),
        multiview_mask: None,
        cache: None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::assets::AssetManager;
    use std::path::PathBuf;

    #[test]
    fn framing_centers_and_yaws_the_model() {
        let frame = HudModelFraming::new(Vec3::new(-4.0, -10.0, -20.0), Vec3::new(4.0, 10.0, 20.0));
        assert!((frame.dist_x - 0.5 * 40.0 / 0.179).abs() < 1e-5);
        assert_eq!([frame.center_y, frame.center_z], [0.0, 0.0]);
        let center = frame
            .model_matrix(90.0)
            .transform_point(Vec3::new(0.0, 0.0, 0.0));
        assert!((center.x - frame.dist_x).abs() < 1e-4);
        assert!(center.y.abs() < 1e-4 && center.z.abs() < 1e-4);
        let point = HudModelFraming {
            dist_x: 100.0,
            center_y: 0.0,
            center_z: 0.0,
        }
        .model_matrix(90.0)
        .transform_point(Vec3::X);
        assert!((point.y - 1.0).abs() < 1e-4);
    }

    #[test]
    fn clipped_viewport_stays_inside_target() {
        let draw = HudModelDraw {
            models: vec!["x".into()],
            shader_override: None,
            x: -2.0,
            y: 5.0,
            w: 20.0,
            h: 10.0,
            yaw_degrees: 0.0,
        };
        assert_eq!(
            clipped_rect(&draw, 10, 20),
            Some(([0.0, 5.0, 10.0, 10.0], [0, 5, 10, 10]))
        );
    }

    #[test]
    fn stock_md3_renders_offscreen_when_gpu_and_content_exist() {
        let dir: PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            eprintln!("skipped: {} not found", dir.display());
            return;
        }
        let mut assets = AssetManager::new();
        assets.mount_pk3_dir(&dir).unwrap();
        assets.load_shaders();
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
        let target = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("HUD model test"),
            size: wgpu::Extent3d {
                width: 128,
                height: 128,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            view_formats: &[],
        });
        let view = target.create_view(&Default::default());
        let mut pass = HudModelPass::new(&device, format, Arc::new(assets));
        pass.resize(&device, 128, 128);
        let mut canvas = Canvas::default();
        canvas.draw_model(HudModelDraw {
            models: vec!["models/items/armor/ra/ra.md3".into()],
            shader_override: None,
            x: 8.0,
            y: 8.0,
            w: 112.0,
            h: 112.0,
            yaw_degrees: 30.0,
        });
        let mut encoder = device.create_command_encoder(&Default::default());
        pass.render_onto(&device, &queue, &mut encoder, &view, &canvas);
        queue.submit([encoder.finish()]);
        device.poll(wgpu::PollType::wait_indefinitely()).unwrap();
    }
}
