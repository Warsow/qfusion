//! GPU renderer for 3D weapon projectiles, impact models, billboard sprites, and beams.

use std::collections::HashMap;
use std::num::NonZeroU64;

use bytemuck::{Pod, Zeroable};
use wgpu::util::DeviceExt;

use qf_content::assets::{AssetKind, AssetReference};
use qf_content::image::Rgba8Image;
use qf_content::md3::Md3Surface;
use qf_content::shader::{AlphaFunc, AlphaGen, Blend, BlendFactor, MapSource, RgbGen, Stage};
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::{Projectile, WeaponId};

use crate::fx::assets::{
    BeamKind, Fx, HitModel, ProjectileModel, SpriteKind, WeaponProjectionRig, beam_start,
    load_weapon_projection_rigs, oriented_matrix, projectile_visible,
};
use crate::model::strip_extension;
use crate::upload;
use crate::world::material::Content;
use crate::world::{DEPTH_FORMAT, blend_factor, tc_affine, upload_texture};

const MAX_STAGES: usize = 4;
const INITIAL_DYN_VERTS: usize = 2048;
const INITIAL_DYN_INDICES: usize = 3072;
const INITIAL_DRAWS: usize = 512;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct FxVertex {
    position: [f32; 3],
    uv: [f32; 2],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct ViewUniform {
    mvp: Mat4,
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct DrawUniform {
    model: Mat4,
    tc0: [f32; 4],
    tc1: [f32; 4],
    color: [f32; 4],
    alpha_test: [u32; 4],
}

#[derive(Clone, Copy, Eq, PartialEq)]
struct PipelineKey {
    blend: Option<Blend>,
    depth_write: bool,
}

struct FxStage {
    frames: Vec<wgpu::BindGroup>,
    fps: f32,
    def: Stage,
    pipeline: usize,
    blended: bool,
}

struct FxShader {
    stages: Vec<FxStage>,
}

struct FxSurface {
    vertex_buf: wgpu::Buffer,
    index_buf: wgpu::Buffer,
    index_count: u32,
    shader: FxShader,
}

struct FxModel {
    surfaces: Vec<FxSurface>,
}

#[derive(Clone, Copy)]
enum MeshRef {
    Model { model: usize, surface: usize },
    Hit { model: usize, surface: usize },
    Dynamic { first_index: u32, index_count: u32 },
}

struct PreparedDraw {
    slot: u32,
    pipeline: usize,
    texture_bg: wgpu::BindGroup,
    mesh: MeshRef,
}

pub struct FxRenderer {
    format: wgpu::TextureFormat,
    draw_bgl: wgpu::BindGroupLayout,
    pipelines: Vec<wgpu::RenderPipeline>,
    view_buf: wgpu::Buffer,
    view_bg: wgpu::BindGroup,
    draw_buf: wgpu::Buffer,
    draw_bg: wgpu::BindGroup,
    draw_stride: u64,
    draw_capacity: usize,
    dyn_vertex_buf: wgpu::Buffer,
    dyn_vertex_cap: usize,
    dyn_index_buf: wgpu::Buffer,
    dyn_index_cap: usize,
    projectile_models: [Option<FxModel>; ProjectileModel::ALL.len()],
    hit_models: [Option<FxModel>; HitModel::ALL.len()],
    sprite_shaders: [FxShader; SpriteKind::ALL.len()],
    beam_shaders: [FxShader; BeamKind::ALL.len()],
    weapon_projection_rigs: HashMap<WeaponId, WeaponProjectionRig>,
    first_person_beam_starts: HashMap<u64, Vec3>,
    dyn_vertices: Vec<FxVertex>,
    dyn_indices: Vec<u32>,
    uniform_bytes: Vec<u8>,
    opaque_draws: Vec<PreparedDraw>,
    blended_draws: Vec<PreparedDraw>,
}

struct Loader<'a> {
    device: &'a wgpu::Device,
    queue: &'a wgpu::Queue,
    format: wgpu::TextureFormat,
    module: &'a wgpu::ShaderModule,
    layout: &'a wgpu::PipelineLayout,
    texture_bgl: &'a wgpu::BindGroupLayout,
    repeat: &'a wgpu::Sampler,
    clamp: &'a wgpu::Sampler,
    beam_sampler: &'a wgpu::Sampler,
    white: wgpu::TextureView,
    content: &'a Content,
    textures: HashMap<String, wgpu::TextureView>,
    pipelines: Vec<(PipelineKey, wgpu::RenderPipeline)>,
}

impl Loader<'_> {
    fn texture(&mut self, name: &str) -> wgpu::TextureView {
        let normalized = name.replace('\\', "/");
        let key = normalized.to_ascii_lowercase();
        if let Some(view) = self.textures.get(&key) {
            return view.clone();
        }
        let mips = match self.content.mip_chain(&normalized) {
            Ok(mips) => mips,
            Err(e) => {
                eprintln!(
                    "fx texture: '{normalized}' missing or unreadable ({e:?}); using checker"
                );
                std::sync::Arc::<[Rgba8Image]>::from(Rgba8Image::checker(64, 8).mip_chain())
            }
        };
        let view = upload_texture(self.device, self.queue, &normalized, &mips);
        self.textures.insert(key, view.clone());
        view
    }

    fn bind_texture(&self, view: &wgpu::TextureView, clamp: bool, beam: bool) -> wgpu::BindGroup {
        let sampler = if beam {
            self.beam_sampler
        } else if clamp {
            self.clamp
        } else {
            self.repeat
        };
        self.device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("fx texture"),
            layout: self.texture_bgl,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: wgpu::BindingResource::TextureView(view),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::Sampler(sampler),
                },
            ],
        })
    }

    fn pipeline(&mut self, key: PipelineKey) -> usize {
        if let Some(id) = self.pipelines.iter().position(|(k, _)| *k == key) {
            return id;
        }
        let color_blend = key.blend.map(|b| wgpu::BlendState {
            color: wgpu::BlendComponent {
                src_factor: blend_factor(b.src),
                dst_factor: blend_factor(b.dst),
                operation: wgpu::BlendOperation::Add,
            },
            // Preserve opaque destination alpha on the swapchain / screenshot target.
            alpha: wgpu::BlendComponent {
                src_factor: wgpu::BlendFactor::Zero,
                dst_factor: wgpu::BlendFactor::One,
                operation: wgpu::BlendOperation::Add,
            },
        });
        let pipeline = self
            .device
            .create_render_pipeline(&wgpu::RenderPipelineDescriptor {
                label: Some("weapon fx"),
                layout: Some(self.layout),
                vertex: wgpu::VertexState {
                    module: self.module,
                    entry_point: Some("vs_main"),
                    compilation_options: Default::default(),
                    buffers: &[Some(wgpu::VertexBufferLayout {
                        array_stride: std::mem::size_of::<FxVertex>() as u64,
                        step_mode: wgpu::VertexStepMode::Vertex,
                        attributes: &wgpu::vertex_attr_array![0 => Float32x3, 1 => Float32x2],
                    })],
                },
                fragment: Some(wgpu::FragmentState {
                    module: self.module,
                    entry_point: Some("fs_main"),
                    compilation_options: Default::default(),
                    targets: &[Some(wgpu::ColorTargetState {
                        format: self.format,
                        blend: color_blend,
                        write_mask: wgpu::ColorWrites::ALL,
                    })],
                }),
                primitive: wgpu::PrimitiveState {
                    cull_mode: None,
                    ..Default::default()
                },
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
            });
        self.pipelines.push((key, pipeline));
        self.pipelines.len() - 1
    }

    fn build_shader(&mut self, raw_name: &str, beam: bool) -> FxShader {
        let normalized = raw_name.replace('\\', "/");
        let name = strip_extension(&normalized);
        let raw_stages: Vec<Stage> = match self.content.shader(name) {
            Some(scripted) if !scripted.stages.is_empty() => scripted
                .stages
                .iter()
                .filter(|s| s.map != MapSource::Lightmap)
                .map(|s| {
                    let mut s = s.clone();
                    if s.material {
                        s.blend = None;
                        s.depth_write = true;
                    } else if s.blend
                        == Some(Blend {
                            src: BlendFactor::SrcAlpha,
                            dst: BlendFactor::DstColor,
                        })
                    {
                        // Upstream `polybeams.shader` `gfx/misc/instagun` states
                        // `// blendfunc add the alphamasked part only` next to `GL_DST_COLOR`.
                        s.blend = Some(Blend {
                            src: BlendFactor::SrcAlpha,
                            dst: BlendFactor::One,
                        });
                    }
                    s
                })
                .collect(),
            _ => vec![Stage::new(MapSource::Image(name.to_string()))],
        };

        let mut stages = Vec::new();
        for def in raw_stages.into_iter().take(MAX_STAGES) {
            let frames: Vec<wgpu::BindGroup> = match &def.map {
                MapSource::Image(img) => {
                    let view = self.texture(img);
                    vec![self.bind_texture(&view, def.clamp, beam)]
                }
                MapSource::Anim { frames, .. } if !frames.is_empty() => frames
                    .iter()
                    .map(|img| {
                        let view = self.texture(img);
                        self.bind_texture(&view, def.clamp, beam)
                    })
                    .collect(),
                _ => vec![self.bind_texture(&self.white, def.clamp, beam)],
            };
            let fps = match &def.map {
                MapSource::Anim { fps, .. } => *fps,
                _ => 0.0,
            };
            let blended = def.blend.is_some();
            let key = PipelineKey {
                blend: def.blend,
                depth_write: !blended,
            };
            let pipeline = self.pipeline(key);
            stages.push(FxStage {
                frames,
                fps,
                def,
                pipeline,
                blended,
            });
        }
        FxShader { stages }
    }

    fn build_surface(&mut self, surface: &Md3Surface) -> FxSurface {
        let shader_name = surface.shaders.first().map_or("", String::as_str);
        let shader = self.build_shader(shader_name, false);
        let verts: Vec<FxVertex> = surface
            .frame_positions(0)
            .iter()
            .zip(&surface.uvs)
            .map(|(&pos, &uv)| FxVertex {
                position: pos.to_array(),
                uv,
            })
            .collect();
        let indices: Vec<u32> = surface.triangles.iter().flatten().copied().collect();
        let vertex_buf = self
            .device
            .create_buffer_init(&wgpu::util::BufferInitDescriptor {
                label: Some("fx md3 vertices"),
                contents: bytemuck::cast_slice(&verts),
                usage: wgpu::BufferUsages::VERTEX,
            });
        let index_buf = self
            .device
            .create_buffer_init(&wgpu::util::BufferInitDescriptor {
                label: Some("fx md3 indices"),
                contents: bytemuck::cast_slice(&indices),
                usage: wgpu::BufferUsages::INDEX,
            });
        FxSurface {
            vertex_buf,
            index_buf,
            index_count: indices.len() as u32,
            shader,
        }
    }

    fn build_model(&mut self, path: &str, optional: bool) -> Option<FxModel> {
        if optional && !self.content.exists(path) {
            return None;
        }
        let parsed = match self.content.model(path) {
            Ok(model) => model,
            Err(e) => {
                eprintln!("fx model: '{path}' unreadable ({e:?})");
                return None;
            }
        };
        let surfaces = parsed
            .surfaces
            .iter()
            .map(|s| self.build_surface(s))
            .collect();
        Some(FxModel { surfaces })
    }
}

fn create_draw_buffer(
    device: &wgpu::Device,
    draw_bgl: &wgpu::BindGroupLayout,
    stride: u64,
    capacity: usize,
) -> (wgpu::Buffer, wgpu::BindGroup) {
    let buf = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("fx draw uniforms"),
        size: stride * capacity.max(1) as u64,
        usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
        mapped_at_creation: false,
    });
    let bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
        label: Some("fx draw"),
        layout: draw_bgl,
        entries: &[wgpu::BindGroupEntry {
            binding: 0,
            resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding {
                buffer: &buf,
                offset: 0,
                size: NonZeroU64::new(std::mem::size_of::<DrawUniform>() as u64),
            }),
        }],
    });
    (buf, bg)
}

impl FxRenderer {
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        content: &Content,
        static_assets: &[AssetReference],
    ) -> Self {
        profiling::scope!("render::fx_new");
        let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("weapon fx"),
            source: wgpu::ShaderSource::Wgsl(include_str!("fx.wgsl").into()),
        });
        let uniform_bgl = |dynamic, label| {
            device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
                label: Some(label),
                entries: &[wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::VERTEX | wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Buffer {
                        ty: wgpu::BufferBindingType::Uniform,
                        has_dynamic_offset: dynamic,
                        min_binding_size: None,
                    },
                    count: None,
                }],
            })
        };
        let view_bgl = uniform_bgl(false, "fx view");
        let draw_bgl = uniform_bgl(true, "fx draw");
        let texture_bgl = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("fx texture"),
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
            label: Some("weapon fx"),
            bind_group_layouts: &[Some(&view_bgl), Some(&draw_bgl), Some(&texture_bgl)],
            immediate_size: 0,
        });
        let sampler = |u, v| {
            device.create_sampler(&wgpu::SamplerDescriptor {
                address_mode_u: u,
                address_mode_v: v,
                mag_filter: wgpu::FilterMode::Linear,
                min_filter: wgpu::FilterMode::Linear,
                mipmap_filter: wgpu::MipmapFilterMode::Linear,
                anisotropy_clamp: 8,
                ..Default::default()
            })
        };
        let repeat = sampler(wgpu::AddressMode::Repeat, wgpu::AddressMode::Repeat);
        let clamp = sampler(
            wgpu::AddressMode::ClampToEdge,
            wgpu::AddressMode::ClampToEdge,
        );
        let beam_sampler = sampler(wgpu::AddressMode::Repeat, wgpu::AddressMode::ClampToEdge);
        let white = upload_texture(
            device,
            queue,
            "fx white",
            &Rgba8Image::solid([255; 4]).mip_chain(),
        );

        let mut loader = Loader {
            device,
            queue,
            format,
            module: &module,
            layout: &layout,
            texture_bgl: &texture_bgl,
            repeat: &repeat,
            clamp: &clamp,
            beam_sampler: &beam_sampler,
            white,
            content,
            textures: HashMap::new(),
            pipelines: Vec::new(),
        };

        let registered = |kind, path: &str| {
            static_assets
                .iter()
                .find(|asset| asset.kind == kind && asset.path == path)
        };
        let projectile_models = ProjectileModel::ALL.map(|model| {
            let reference = registered(AssetKind::Model, model.path());
            if reference.is_none() {
                tracing::warn!(path = model.path(), "projectile model is not registered");
                return None;
            }
            loader.build_model(model.path(), reference.is_some_and(|asset| asset.optional))
        });
        let hit_models = HitModel::ALL.map(|model| {
            if registered(AssetKind::Model, model.path()).is_none() {
                tracing::warn!(path = model.path(), "impact model is not registered");
                return None;
            }
            loader.build_model(model.path(), false)
        });
        let sprite_shaders = SpriteKind::ALL.map(|shader| {
            if registered(AssetKind::Shader, shader.shader()).is_none() {
                tracing::warn!(path = shader.shader(), "sprite shader is not registered");
            }
            loader.build_shader(shader.shader(), false)
        });
        let beam_shaders = BeamKind::ALL.map(|shader| {
            if registered(AssetKind::Shader, shader.shader()).is_none() {
                tracing::warn!(path = shader.shader(), "beam shader is not registered");
            }
            loader.build_shader(shader.shader(), true)
        });
        let weapon_projection_rigs = load_weapon_projection_rigs(content);
        let pipelines = loader.pipelines.into_iter().map(|(_, p)| p).collect();

        let view_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx view"),
            size: std::mem::size_of::<ViewUniform>() as u64,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let view_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("fx view"),
            layout: &view_bgl,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: view_buf.as_entire_binding(),
            }],
        });

        let draw_stride = u64::from(device.limits().min_uniform_buffer_offset_alignment)
            .max(std::mem::size_of::<DrawUniform>() as u64);
        let (draw_buf, draw_bg) = create_draw_buffer(device, &draw_bgl, draw_stride, INITIAL_DRAWS);
        let dyn_vertex_buf = Self::vertex_buffer(device, INITIAL_DYN_VERTS);
        let dyn_index_buf = Self::index_buffer(device, INITIAL_DYN_INDICES);

        Self {
            format,
            draw_bgl,
            pipelines,
            view_buf,
            view_bg,
            draw_buf,
            draw_bg,
            draw_stride,
            draw_capacity: INITIAL_DRAWS,
            dyn_vertex_buf,
            dyn_vertex_cap: INITIAL_DYN_VERTS,
            dyn_index_buf,
            dyn_index_cap: INITIAL_DYN_INDICES,
            projectile_models,
            hit_models,
            sprite_shaders,
            beam_shaders,
            weapon_projection_rigs,
            first_person_beam_starts: HashMap::new(),
            dyn_vertices: Vec::with_capacity(INITIAL_DYN_VERTS),
            dyn_indices: Vec::with_capacity(INITIAL_DYN_INDICES),
            uniform_bytes: Vec::new(),
            opaque_draws: Vec::new(),
            blended_draws: Vec::new(),
        }
    }

    fn vertex_buffer(device: &wgpu::Device, count: usize) -> wgpu::Buffer {
        device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx dynamic vertices"),
            size: (count.max(1) * std::mem::size_of::<FxVertex>()) as u64,
            usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        })
    }

    fn index_buffer(device: &wgpu::Device, count: usize) -> wgpu::Buffer {
        device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx dynamic indices"),
            size: (count.max(1) * std::mem::size_of::<u32>()) as u64,
            usage: wgpu::BufferUsages::INDEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        })
    }

    #[allow(clippy::too_many_arguments)]
    pub fn prepare(
        &mut self,
        device: &wgpu::Device,
        belt: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        mvp: Mat4,
        eye: [f32; 3],
        view_angles: [f32; 3],
        local_player: Option<usize>,
        aspect: f32,
        view_fov_x: f32,
        zoomed: bool,
        time: f32,
        projectiles: &[Projectile],
        fx: &Fx,
    ) {
        profiling::scope!("render::fx_prepare");
        let _ = self.format;
        self.dyn_vertices.clear();
        self.dyn_indices.clear();
        self.uniform_bytes.clear();
        self.opaque_draws.clear();
        self.blended_draws.clear();

        let eye_v = Vec3::from_array(eye);
        let cam = ViewAngles::from_array(view_angles).to_vectors();
        let mut next_slot = 0u32;

        // 1. In-flight projectiles (3D MD3 models + signature flares / corona sprites).
        for p in projectiles {
            if !projectile_visible(p, eye_v) {
                continue;
            }
            let age = p.age_ms as f32 * 0.001;
            let roll = if p.weapon == WeaponId::GrenadeLauncher {
                age * 6.5
            } else {
                age * 2.5
            };
            let mat = oriented_matrix(p.origin, p.velocity, roll, 1.0);
            let mut drew_model = false;
            if let Some(pm) = ProjectileModel::for_weapon(p.weapon) {
                let model_idx = pm.index();
                if let Some(surf_count) = self.projectile_models[model_idx]
                    .as_ref()
                    .map(|m| m.surfaces.len())
                {
                    drew_model = true;
                    for s_idx in 0..surf_count {
                        self.emit_model_surface(
                            true,
                            model_idx,
                            s_idx,
                            mat,
                            time,
                            [1.0; 4],
                            &mut next_slot,
                        );
                    }
                }
            }

            let dir = p.velocity.normalized_or(Vec3::X);
            match p.weapon {
                WeaponId::RocketLauncher => {
                    self.emit_billboard(
                        SpriteKind::Flare,
                        p.origin - dir * 24.0,
                        16.0,
                        0.0,
                        cam.right,
                        cam.up,
                        time,
                        [1.0, 0.7, 0.3, 0.85],
                        &mut next_slot,
                    );
                }
                WeaponId::Plasmagun => {
                    self.emit_billboard(
                        SpriteKind::Flare,
                        p.origin,
                        14.0,
                        0.0,
                        cam.right,
                        cam.up,
                        time,
                        [0.3, 1.0, 0.5, 0.75],
                        &mut next_slot,
                    );
                }
                WeaponId::Shockwave => {
                    self.emit_billboard(
                        SpriteKind::BeamRing,
                        p.origin,
                        24.0,
                        time * 4.5,
                        cam.right,
                        cam.up,
                        time,
                        [0.35, 0.8, 1.0, 0.95],
                        &mut next_slot,
                    );
                    self.emit_billboard(
                        SpriteKind::Flare,
                        p.origin,
                        if drew_model { 16.0 } else { 22.0 },
                        0.0,
                        cam.right,
                        cam.up,
                        time,
                        [0.75, 0.92, 1.0, 0.95],
                        &mut next_slot,
                    );
                }
                _ => {}
            }
        }

        // 2. Impact / explosion MD3 models (`models/weapon_hits/...`).
        for h in &fx.hits {
            let alpha = h.alpha();
            if alpha <= 0.001 {
                continue;
            }
            let mat = oriented_matrix(h.origin, h.normal, h.roll, h.scale());
            let model_idx = h.model.index();
            if let Some(surf_count) = self.hit_models[model_idx]
                .as_ref()
                .map(|m| m.surfaces.len())
            {
                for s_idx in 0..surf_count {
                    self.emit_model_surface(
                        false,
                        model_idx,
                        s_idx,
                        mat,
                        h.age,
                        [h.color[0], h.color[1], h.color[2], alpha],
                        &mut next_slot,
                    );
                }
            }
        }

        // 3. 3D weapon beams & tracers.
        self.first_person_beam_starts
            .retain(|id, _| fx.beams.iter().any(|beam| beam.id == *id));
        for b in &fx.beams {
            let alpha = b.alpha();
            if alpha <= 0.001 {
                continue;
            }
            let is_local = local_player == Some(b.player);
            let visual_start = if is_local && b.kind == BeamKind::LaserBeam {
                beam_start(
                    self.weapon_projection_rigs.get(&b.weapon),
                    b.from,
                    b.from,
                    b.view_angles,
                    b.animation_age,
                    aspect,
                    view_fov_x,
                    zoomed,
                )
            } else if is_local {
                if let Some(start) = self.first_person_beam_starts.get(&b.id) {
                    *start
                } else {
                    let start = beam_start(
                        self.weapon_projection_rigs.get(&b.weapon),
                        b.from,
                        b.from,
                        b.view_angles,
                        b.animation_age,
                        aspect,
                        view_fov_x,
                        zoomed,
                    );
                    self.first_person_beam_starts.insert(b.id, start);
                    start
                }
            } else {
                b.from
            };
            let Some((start, end)) = b.visible_segment(visual_start) else {
                continue;
            };
            let visible_length = (end - start).length();
            let Some(mesh) = push_beam_geometry(
                &mut self.dyn_vertices,
                &mut self.dyn_indices,
                start,
                end,
                eye_v,
                b.width(),
                b.tile_length(visible_length),
                b.num_planes(),
            ) else {
                continue;
            };
            self.emit_shader_stages(
                false,
                b.kind.index(),
                mesh,
                Mat4::IDENTITY,
                time,
                false,
                false,
                [b.color[0], b.color[1], b.color[2], alpha],
                &mut next_slot,
            );
        }

        // 4. 3D billboard explosion, ring, flare, and smoke sprites (sorted back-to-front).
        let mut sprite_order: Vec<usize> = (0..fx.sprites.len()).collect();
        sprite_order.sort_by(|&a, &b| {
            let da = (fx.sprites[a].origin - eye_v).length_squared();
            let db = (fx.sprites[b].origin - eye_v).length_squared();
            db.total_cmp(&da)
        });
        for idx in sprite_order {
            let s = &fx.sprites[idx];
            let alpha = s.alpha();
            let radius = s.radius();
            if alpha <= 0.001 || radius <= 0.01 {
                continue;
            }
            self.emit_billboard(
                s.kind,
                s.origin,
                radius,
                s.angle(),
                cam.right,
                cam.up,
                s.age,
                [s.color[0], s.color[1], s.color[2], alpha],
                &mut next_slot,
            );
        }

        let total_draws = next_slot as usize;
        if total_draws == 0 {
            return;
        }
        if total_draws > self.draw_capacity {
            self.draw_capacity = total_draws.next_power_of_two();
            let (buf, bg) =
                create_draw_buffer(device, &self.draw_bgl, self.draw_stride, self.draw_capacity);
            self.draw_buf = buf;
            self.draw_bg = bg;
        }
        upload::write_buffer(belt, encoder, &self.draw_buf, 0, &self.uniform_bytes);

        if !self.dyn_vertices.is_empty() {
            if self.dyn_vertices.len() > self.dyn_vertex_cap {
                self.dyn_vertex_cap = self.dyn_vertices.len().next_power_of_two();
                self.dyn_vertex_buf = Self::vertex_buffer(device, self.dyn_vertex_cap);
            }
            if self.dyn_indices.len() > self.dyn_index_cap {
                self.dyn_index_cap = self.dyn_indices.len().next_power_of_two();
                self.dyn_index_buf = Self::index_buffer(device, self.dyn_index_cap);
            }
            upload::write_buffer(
                belt,
                encoder,
                &self.dyn_vertex_buf,
                0,
                bytemuck::cast_slice(&self.dyn_vertices),
            );
            upload::write_buffer(
                belt,
                encoder,
                &self.dyn_index_buf,
                0,
                bytemuck::cast_slice(&self.dyn_indices),
            );
        }
        upload::write_buffer(
            belt,
            encoder,
            &self.view_buf,
            0,
            bytemuck::bytes_of(&ViewUniform { mvp }),
        );
    }

    #[allow(clippy::too_many_arguments)]
    fn emit_model_surface(
        &mut self,
        is_projectile: bool,
        model_idx: usize,
        surface_idx: usize,
        model_mat: Mat4,
        local_time: f32,
        entity_color: [f32; 4],
        next_slot: &mut u32,
    ) {
        let stage_count = {
            let model = if is_projectile {
                self.projectile_models[model_idx].as_ref()
            } else {
                self.hit_models[model_idx].as_ref()
            };
            let Some(m) = model else { return };
            m.surfaces[surface_idx].shader.stages.len()
        };
        let mesh = if is_projectile {
            MeshRef::Model {
                model: model_idx,
                surface: surface_idx,
            }
        } else {
            MeshRef::Hit {
                model: model_idx,
                surface: surface_idx,
            }
        };
        for stage_idx in 0..stage_count {
            let (pipeline, blended, texture_bg, uniform) = {
                let m = if is_projectile {
                    self.projectile_models[model_idx].as_ref().unwrap()
                } else {
                    self.hit_models[model_idx].as_ref().unwrap()
                };
                let st = &m.surfaces[surface_idx].shader.stages[stage_idx];
                let frame = stage_frame(st, local_time, false);
                let u = eval_stage_uniform(&st.def, model_mat, local_time, entity_color, true);
                (st.pipeline, st.blended, st.frames[frame].clone(), u)
            };
            let slot = self.push_uniform(&uniform, next_slot);
            let call = PreparedDraw {
                slot,
                pipeline,
                texture_bg,
                mesh,
            };
            if blended {
                self.blended_draws.push(call);
            } else {
                self.opaque_draws.push(call);
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn emit_billboard(
        &mut self,
        kind: SpriteKind,
        origin: Vec3,
        radius: f32,
        angle_rad: f32,
        cam_right: Vec3,
        cam_up: Vec3,
        local_time: f32,
        color: [f32; 4],
        next_slot: &mut u32,
    ) {
        let (sr, cr) = angle_rad.sin_cos();
        let rx = (cam_right * cr + cam_up * sr) * radius;
        let ry = (-cam_right * sr + cam_up * cr) * radius;
        let mesh = push_quad(
            &mut self.dyn_vertices,
            &mut self.dyn_indices,
            [
                (origin - rx + ry, [0.0, 0.0]),
                (origin + rx + ry, [1.0, 0.0]),
                (origin + rx - ry, [1.0, 1.0]),
                (origin - rx - ry, [0.0, 1.0]),
            ],
        );
        self.emit_shader_stages(
            true,
            kind.index(),
            mesh,
            Mat4::IDENTITY,
            local_time,
            kind.clamp_anim(),
            false,
            color,
            next_slot,
        );
    }

    #[allow(clippy::too_many_arguments)]
    fn emit_shader_stages(
        &mut self,
        is_sprite: bool,
        shader_idx: usize,
        mesh: MeshRef,
        model_mat: Mat4,
        local_time: f32,
        clamp_anim: bool,
        is_model: bool,
        entity_color: [f32; 4],
        next_slot: &mut u32,
    ) {
        let stage_count = if is_sprite {
            self.sprite_shaders[shader_idx].stages.len()
        } else {
            self.beam_shaders[shader_idx].stages.len()
        };
        for stage_idx in 0..stage_count {
            let (pipeline, blended, texture_bg, uniform) = {
                let shader = if is_sprite {
                    &self.sprite_shaders[shader_idx]
                } else {
                    &self.beam_shaders[shader_idx]
                };
                let st = &shader.stages[stage_idx];
                let frame = stage_frame(st, local_time, clamp_anim);
                let u = eval_stage_uniform(&st.def, model_mat, local_time, entity_color, is_model);
                (st.pipeline, st.blended, st.frames[frame].clone(), u)
            };
            let slot = self.push_uniform(&uniform, next_slot);
            let call = PreparedDraw {
                slot,
                pipeline,
                texture_bg,
                mesh,
            };
            if blended {
                self.blended_draws.push(call);
            } else {
                self.opaque_draws.push(call);
            }
        }
    }

    fn push_uniform(&mut self, uniform: &DrawUniform, next_slot: &mut u32) -> u32 {
        let slot = *next_slot;
        *next_slot += 1;
        let stride = self.draw_stride as usize;
        let start = slot as usize * stride;
        self.uniform_bytes.resize(start + stride, 0);
        self.uniform_bytes[start..start + std::mem::size_of::<DrawUniform>()]
            .copy_from_slice(bytemuck::bytes_of(uniform));
        slot
    }

    pub fn draw(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::fx_draw");
        if self.opaque_draws.is_empty() && self.blended_draws.is_empty() {
            return;
        }
        pass.set_bind_group(0, &self.view_bg, &[]);
        let mut last_pipeline = None;
        for list in [&self.opaque_draws, &self.blended_draws] {
            for call in list {
                if last_pipeline != Some(call.pipeline) {
                    pass.set_pipeline(&self.pipelines[call.pipeline]);
                    last_pipeline = Some(call.pipeline);
                }
                let offset = (u64::from(call.slot) * self.draw_stride) as u32;
                pass.set_bind_group(1, &self.draw_bg, &[offset]);
                pass.set_bind_group(2, &call.texture_bg, &[]);
                match call.mesh {
                    MeshRef::Model { model, surface } => {
                        let s = &self.projectile_models[model].as_ref().unwrap().surfaces[surface];
                        pass.set_vertex_buffer(0, s.vertex_buf.slice(..));
                        pass.set_index_buffer(s.index_buf.slice(..), wgpu::IndexFormat::Uint32);
                        pass.draw_indexed(0..s.index_count, 0, 0..1);
                    }
                    MeshRef::Hit { model, surface } => {
                        let s = &self.hit_models[model].as_ref().unwrap().surfaces[surface];
                        pass.set_vertex_buffer(0, s.vertex_buf.slice(..));
                        pass.set_index_buffer(s.index_buf.slice(..), wgpu::IndexFormat::Uint32);
                        pass.draw_indexed(0..s.index_count, 0, 0..1);
                    }
                    MeshRef::Dynamic {
                        first_index,
                        index_count,
                    } => {
                        pass.set_vertex_buffer(0, self.dyn_vertex_buf.slice(..));
                        pass.set_index_buffer(
                            self.dyn_index_buf.slice(..),
                            wgpu::IndexFormat::Uint32,
                        );
                        pass.draw_indexed(first_index..first_index + index_count, 0, 0..1);
                    }
                }
            }
        }
    }
}

fn stage_frame(stage: &FxStage, local_time: f32, clamp_anim: bool) -> usize {
    if stage.frames.len() <= 1 {
        return 0;
    }
    let raw = (local_time * stage.fps).max(0.0) as usize;
    if clamp_anim {
        raw.min(stage.frames.len() - 1)
    } else {
        raw % stage.frames.len()
    }
}

fn eval_stage_uniform(
    stage: &Stage,
    model: Mat4,
    local_time: f32,
    entity_color: [f32; 4],
    is_model: bool,
) -> DrawUniform {
    let base_rgb = if is_model {
        [1.0, 1.0, 1.0]
    } else {
        [entity_color[0], entity_color[1], entity_color[2]]
    };
    let mut rgb = match &stage.rgb_gen {
        RgbGen::Const(c) => *c,
        RgbGen::Entity | RgbGen::TeamColor(_) => {
            [entity_color[0], entity_color[1], entity_color[2]]
        }
        RgbGen::Wave(w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [base_rgb[0] * v, base_rgb[1] * v, base_rgb[2] * v]
        }
        RgbGen::ColorWave(c, w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [c[0] * v, c[1] * v, c[2] * v]
        }
        RgbGen::TeamColorWave(_, w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [
                entity_color[0] * v,
                entity_color[1] * v,
                entity_color[2] * v,
            ]
        }
        _ => base_rgb,
    };
    let alpha = match &stage.alpha_gen {
        AlphaGen::Const(a) => *a * entity_color[3],
        AlphaGen::Wave(w) => w.eval(local_time).clamp(0.0, 1.0) * entity_color[3],
        AlphaGen::Entity | AlphaGen::Vertex | AlphaGen::Identity => entity_color[3],
    };
    // Stages with `src_factor = One` (`blendfunc add`, `GL_ONE GL_ONE_MINUS_SRC_COLOR`) ignore
    // fragment alpha in hardware blending, so pre-scale RGB by `entity_color[3]` to fade smoothly.
    if stage.blend.is_some_and(|b| b.src == BlendFactor::One) {
        let fade = entity_color[3];
        rgb = [rgb[0] * fade, rgb[1] * fade, rgb[2] * fade];
    }

    let m = tc_affine(&stage.tc_mods, local_time).to_array();
    let alpha_func = match stage.alpha_func {
        None => 0,
        Some(AlphaFunc::Gt0) => 1,
        Some(AlphaFunc::Lt128) => 2,
        Some(AlphaFunc::Ge128) => 3,
    };
    let force_opaque_alpha = u32::from(stage.blend.is_none());
    DrawUniform {
        model,
        tc0: [m[0], m[2], m[4], 0.0],
        tc1: [m[1], m[3], m[5], 0.0],
        color: [rgb[0], rgb[1], rgb[2], alpha],
        alpha_test: [alpha_func, force_opaque_alpha, 0, 0],
    }
}

fn push_quad(
    vertices: &mut Vec<FxVertex>,
    indices: &mut Vec<u32>,
    corners: [(Vec3, [f32; 2]); 4],
) -> MeshRef {
    let base = vertices.len() as u32;
    let first_index = indices.len() as u32;
    for (pos, uv) in corners {
        vertices.push(FxVertex {
            position: pos.to_array(),
            uv,
        });
    }
    indices.extend_from_slice(&[base, base + 1, base + 2, base, base + 2, base + 3]);
    MeshRef::Dynamic {
        first_index,
        index_count: 6,
    }
}

#[allow(clippy::too_many_arguments)]
fn push_beam_geometry(
    vertices: &mut Vec<FxVertex>,
    indices: &mut Vec<u32>,
    start: Vec3,
    end: Vec3,
    eye: Vec3,
    width: f32,
    tile_length: f32,
    num_planes: usize,
) -> Option<MeshRef> {
    let seg = end - start;
    let len = seg.length();
    if len < 1.0 {
        return None;
    }
    let dir = seg * (1.0 / len);
    let half_w = width * 0.5;
    let u_max = (len / tile_length).max(1.0);
    let center = start.lerp(end, 0.5);
    let mut base_side = (center - eye).cross(dir);
    if base_side.length_squared() < 1e-6 {
        let fallback = if dir.z.abs() < 0.99 { Vec3::Z } else { Vec3::X };
        base_side = fallback.cross(dir);
    }
    base_side = base_side.normalized_or(Vec3::Y);

    let first_index = indices.len() as u32;
    let num_planes = num_planes.max(1);
    let degrees_per_step = 180.0 / num_planes as f32;
    for plane in 0..num_planes {
        let degrees = if num_planes % 2 == 1 {
            if plane == 0 {
                0.0
            } else {
                let extra = plane - 1;
                let sign = if extra % 2 == 1 { -1.0 } else { 1.0 };
                sign * degrees_per_step * (1 + extra / 2) as f32
            }
        } else {
            degrees_per_step * (plane as f32 + 0.5)
        };
        let (sin, cos) = degrees.to_radians().sin_cos();
        let side = (base_side * cos + dir.cross(base_side) * sin) * half_w;
        let base = vertices.len() as u32;
        vertices.extend([
            FxVertex {
                position: (start - side).to_array(),
                uv: [0.0, 0.0],
            },
            FxVertex {
                position: (end - side).to_array(),
                uv: [u_max, 0.0],
            },
            FxVertex {
                position: (end + side).to_array(),
                uv: [u_max, 1.0],
            },
            FxVertex {
                position: (start + side).to_array(),
                uv: [0.0, 1.0],
            },
        ]);
        indices.extend_from_slice(&[base, base + 1, base + 2, base, base + 2, base + 3]);
    }
    Some(MeshRef::Dynamic {
        first_index,
        index_count: 6 * num_planes as u32,
    })
}
