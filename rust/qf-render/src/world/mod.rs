//! Textured world drawing: turns the parsed BSP, shader scripts and VFS content into GPU
//! batches and draws them stage by stage (legacy `R_DrawSurfaces` semantics, simplified).

pub mod material;
pub mod sky;

use std::collections::{BTreeMap, HashMap};
use std::num::NonZeroU64;

use bytemuck::{Pod, Zeroable};
use wgpu::util::DeviceExt;

use qf_content::assets::AssetManager;
use qf_content::bsp::{Bsp, WorldMesh};
use qf_content::image::Rgba8Image;
use qf_content::map::flags;
use qf_content::shader::{
    AlphaFunc, AlphaGen, Blend, BlendFactor, MapSource, RgbGen, Shader, Stage, TcGen, TcMod,
};
use qf_math::{Affine2D, Mat4, Vec3};
use qf_sim::entities::MoverPose;

use crate::upload;

pub const DEPTH_FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Depth32Float;

const SURF_SKY: i32 = flags::SURF_SKY as i32;
const SURF_NODRAW: i32 = flags::SURF_NODRAW as i32;
const SURF_SKIP: i32 = flags::SURF_SKIP as i32;
const MAX_STAGES: usize = 8;
/// Multiplier applied to lightmap and vertex-lit colours (legacy overbright).
const LIGHT_SCALE: f32 = 1.0;
/// Half extent of the skybox cube, inside the far plane.
pub const SKY_SIZE: f32 = 4096.0;

/// Skybox faces (image suffix, corners at u0v0, u1v0, u1v1, u0v1) in Quake axes.
pub const SKY_FACES: [(&str, [[f32; 3]; 4]); 6] = [
    (
        "px",
        [[1., 1., 1.], [1., -1., 1.], [1., -1., -1.], [1., 1., -1.]],
    ),
    (
        "nx",
        [
            [-1., -1., 1.],
            [-1., 1., 1.],
            [-1., 1., -1.],
            [-1., -1., -1.],
        ],
    ),
    (
        "py",
        [[-1., 1., 1.], [1., 1., 1.], [1., 1., -1.], [-1., 1., -1.]],
    ),
    (
        "ny",
        [
            [1., -1., 1.],
            [-1., -1., 1.],
            [-1., -1., -1.],
            [1., -1., -1.],
        ],
    ),
    (
        "pz",
        [[1., 1., 1.], [-1., 1., 1.], [-1., -1., 1.], [1., -1., 1.]],
    ),
    (
        "nz",
        [
            [1., -1., -1.],
            [-1., -1., -1.],
            [-1., 1., -1.],
            [1., 1., -1.],
        ],
    ),
];

pub fn waveform_varies_with_time(wave: &qf_content::shader::Waveform) -> bool {
    wave.func != qf_content::shader::WaveFunc::DistanceRamp
        && wave.func != qf_content::shader::WaveFunc::Noise
        && wave.amp != 0.0
        && wave.freq != 0.0
}

pub fn stage_is_animated(def: &Stage) -> bool {
    let rgb_animated = match &def.rgb_gen {
        RgbGen::Wave(wave) | RgbGen::ColorWave(_, wave) => waveform_varies_with_time(wave),
        _ => false,
    };
    let alpha_animated = matches!(
        &def.alpha_gen,
        AlphaGen::Wave(wave) if waveform_varies_with_time(wave)
    );
    let tc_animated = def.tc_mods.iter().any(|modifier| match modifier {
        TcMod::Scroll(x, y) => *x != 0.0 || *y != 0.0,
        TcMod::Rotate(degrees) => *degrees != 0.0,
        TcMod::Stretch(wave) => waveform_varies_with_time(wave),
        TcMod::Turb { freq, .. } => *freq != 0.0,
        TcMod::Scale(..) | TcMod::Transform(..) => false,
    });
    rgb_animated || alpha_animated || tc_animated
}

pub struct Sky {
    pipeline: wgpu::RenderPipeline,
    bind_group: wgpu::BindGroup,
    vertex_buf: wgpu::Buffer,
    index_buf: wgpu::Buffer,
}

pub type Content = AssetManager;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct Vertex {
    position: [f32; 3],
    normal: [f32; 3],
    uv: [f32; 2],
    lm_uv: [f32; 2],
    color: [u8; 4],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct SkyVertex {
    position: [f32; 3],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
struct ViewUniform {
    mvp: Mat4,
    eye_time: [f32; 4],
    params: [f32; 4],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable, Default)]
struct StageUniform {
    tc0: [f32; 4],
    tc1: [f32; 4],
    vec_s: [f32; 4],
    vec_t: [f32; 4],
    color: [f32; 4],
    modes: [u32; 4],
    test: [u32; 4],
    turb: [f32; 4],
}

fn build_vertices(mesh: &WorldMesh) -> Vec<Vertex> {
    (0..mesh.positions.len())
        .map(|i| Vertex {
            position: mesh.positions[i],
            normal: mesh.normals[i],
            uv: mesh.uvs[i],
            lm_uv: mesh.lm_uvs[i],
            color: mesh.colors[i],
        })
        .collect()
}

fn check_mesh(mesh: &WorldMesh) -> Result<(), String> {
    let n = mesh.positions.len();
    if mesh.normals.len() != n
        || mesh.uvs.len() != n
        || mesh.lm_uvs.len() != n
        || mesh.colors.len() != n
        || !mesh.indices.len().is_multiple_of(3)
    {
        return Err("parsed BSP mesh has inconsistent vertex or index data".into());
    }
    Ok(())
}

pub fn tc_affine(mods: &[TcMod], time: f32) -> Affine2D {
    let mut m = Affine2D::IDENTITY;
    for tc in mods {
        let step = match tc {
            TcMod::Scroll(x, y) => {
                Affine2D::translation((x * time).rem_euclid(1.0), (y * time).rem_euclid(1.0))
            }
            TcMod::Scale(x, y) => Affine2D::scale(*x, *y),
            TcMod::Rotate(deg_per_sec) => Affine2D::rotation_around_center(deg_per_sec * time),
            TcMod::Stretch(w) => {
                let v = w.eval(time);
                let p = if v.abs() > 1e-4 { 1.0 / v } else { 1.0 };
                Affine2D::stretch_around_center(p)
            }
            TcMod::Transform(t) => Affine2D::from_array(*t),
            TcMod::Turb { .. } => continue,
        };
        m = m.then(step);
    }
    m
}

fn stage_uniform(stage: &Stage, time: f32) -> StageUniform {
    let mut u = StageUniform {
        color: [1.0; 4],
        ..Default::default()
    };
    u.modes[0] = match stage.map {
        MapSource::Lightmap => 1,
        MapSource::White => 2,
        _ => 0,
    };
    match &stage.rgb_gen {
        RgbGen::Vertex | RgbGen::ExactVertex => u.modes[1] = 1,
        RgbGen::OneMinusVertex => u.modes[1] = 2,
        RgbGen::Const(c) => u.color[..3].copy_from_slice(c),
        RgbGen::Wave(w) => {
            let v = w.eval(time).clamp(0.0, 1.0);
            u.color[..3].copy_from_slice(&[v; 3]);
        }
        RgbGen::ColorWave(c, w) => {
            let v = w.eval(time).clamp(0.0, 1.0);
            u.color[..3].copy_from_slice(&[c[0] * v, c[1] * v, c[2] * v]);
        }
        _ => {}
    }
    match &stage.alpha_gen {
        AlphaGen::Vertex => u.modes[2] = 1,
        AlphaGen::Const(a) => u.color[3] = *a,
        AlphaGen::Wave(w) => u.color[3] = w.eval(time).clamp(0.0, 1.0),
        AlphaGen::Identity | AlphaGen::Entity => {}
    }
    match &stage.tc_gen {
        TcGen::Base => {}
        TcGen::Lightmap => u.modes[3] = 1,
        TcGen::Environment => u.modes[3] = 2,
        TcGen::Vector(s, t) => {
            u.modes[3] = 3;
            u.vec_s[..3].copy_from_slice(s);
            u.vec_t[..3].copy_from_slice(t);
        }
    }
    u.test[0] = match stage.alpha_func {
        None => 0,
        Some(AlphaFunc::Gt0) => 1,
        Some(AlphaFunc::Lt128) => 2,
        Some(AlphaFunc::Ge128) => 3,
    };
    let m = tc_affine(&stage.tc_mods, time).to_array();
    u.tc0 = [m[0], m[2], m[4], 0.0];
    u.tc1 = [m[1], m[3], m[5], 0.0];
    for tc in &stage.tc_mods {
        if let TcMod::Turb {
            amp, phase, freq, ..
        } = tc
        {
            u.turb = [*amp, phase + time * freq, 0.0, 0.0];
        }
    }
    u
}

pub fn blend_factor(f: BlendFactor) -> wgpu::BlendFactor {
    match f {
        BlendFactor::Zero => wgpu::BlendFactor::Zero,
        BlendFactor::One => wgpu::BlendFactor::One,
        BlendFactor::SrcColor => wgpu::BlendFactor::Src,
        BlendFactor::OneMinusSrcColor => wgpu::BlendFactor::OneMinusSrc,
        BlendFactor::DstColor => wgpu::BlendFactor::Dst,
        BlendFactor::OneMinusDstColor => wgpu::BlendFactor::OneMinusDst,
        BlendFactor::SrcAlpha => wgpu::BlendFactor::SrcAlpha,
        BlendFactor::OneMinusSrcAlpha => wgpu::BlendFactor::OneMinusSrcAlpha,
        BlendFactor::DstAlpha => wgpu::BlendFactor::DstAlpha,
        BlendFactor::OneMinusDstAlpha => wgpu::BlendFactor::OneMinusDstAlpha,
    }
}

type PipelineKey = (
    Option<(wgpu::BlendFactor, wgpu::BlendFactor)>,
    bool,
    bool,
    bool,
);

struct StageDraw {
    slot: u32,
    pipeline: usize,
    /// One bind group per animation frame.
    frames: Vec<wgpu::BindGroup>,
    fps: f32,
    def: Stage,
}

struct PreparedShader {
    translucent: bool,
    stages: Vec<StageDraw>,
}

struct Batch {
    shader: usize,
    first: u32,
    count: u32,
}

fn sort_opaque_batches(batches: &mut [Batch], shaders: &[PreparedShader]) {
    batches.sort_by_key(|batch| {
        if shaders[batch.shader].translucent {
            (1, 0, 0, 0)
        } else {
            (
                0,
                shaders[batch.shader].stages[0].pipeline,
                batch.shader,
                batch.first as usize,
            )
        }
    });
}

fn builder_slot_count(shaders: &[PreparedShader]) -> usize {
    shaders
        .iter()
        .flat_map(|shader| &shader.stages)
        .map(|stage| stage.slot as usize + 1)
        .max()
        .unwrap_or(0)
}

struct MoverModel {
    model: usize,
    vertices: Vec<Vertex>,
    batches: Vec<Batch>,
}

pub struct WorldRenderer {
    pipelines: Vec<wgpu::RenderPipeline>,
    shaders: Vec<PreparedShader>,
    view_buf: wgpu::Buffer,
    view_bg: wgpu::BindGroup,
    stage_buf: wgpu::Buffer,
    stage_stride: u64,
    vertex_buf: wgpu::Buffer,
    index_buf: wgpu::Buffer,
    batches: Vec<Batch>,
    movers: Vec<MoverModel>,
    mover_vertex_buf: wgpu::Buffer,
    mover_index_buf: wgpu::Buffer,
    mover_capacity: usize,
    mover_vertices: Vec<Vertex>,
    mover_draws: Vec<(usize, u32)>,
    last_mover_poses: Option<Vec<MoverPose>>,
    stage_bytes: Vec<u8>,
    animated_stage_slots: Vec<usize>,
    sky_vertices: Vec<SkyVertex>,
    last_sky_eye: Option<[f32; 3]>,
    time: f32,
    sky: Option<Sky>,
}

struct Builder<'a> {
    device: &'a wgpu::Device,
    queue: &'a wgpu::Queue,
    content: &'a Content,
    bsp: &'a Bsp,
    module: wgpu::ShaderModule,
    layout: wgpu::PipelineLayout,
    stage_bgl: wgpu::BindGroupLayout,
    format: wgpu::TextureFormat,
    repeat: wgpu::Sampler,
    clamp: wgpu::Sampler,
    white: wgpu::TextureView,
    stage_buf: &'a wgpu::Buffer,
    textures: HashMap<String, wgpu::TextureView>,
    pipelines: Vec<wgpu::RenderPipeline>,
    pipeline_ids: HashMap<PipelineKey, usize>,
    shaders: Vec<PreparedShader>,
    by_ref: HashMap<u32, Option<usize>>,
    next_slot: u32,
}

pub fn upload_texture(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    label: &str,
    mips: &[Rgba8Image],
) -> wgpu::TextureView {
    crate::upload::upload_texture(device, queue, label, mips)
}

impl Builder<'_> {
    fn texture(&mut self, name: &str) -> wgpu::TextureView {
        let key = name.to_ascii_lowercase();
        if let Some(v) = self.textures.get(&key) {
            return v.clone();
        }
        let mips = match self.content.mip_chain(name) {
            Ok(mips) => mips,
            Err(e) => {
                tracing::warn!(texture = %name, error = ?e, "texture unavailable; using checker");
                std::sync::Arc::<[Rgba8Image]>::from(Rgba8Image::checker(64, 8).mip_chain())
            }
        };
        let view = upload_texture(self.device, self.queue, name, &mips);
        self.textures.insert(key, view.clone());
        view
    }

    fn pipeline(&mut self, stage: &Stage) -> usize {
        let blend = stage
            .blend
            .map(|Blend { src, dst }| (blend_factor(src), blend_factor(dst)));
        let key = (
            blend,
            stage.depth_write,
            stage.depth_equal,
            stage.polygon_offset,
        );
        if let Some(&id) = self.pipeline_ids.get(&key) {
            return id;
        }
        let component = |(src_factor, dst_factor)| wgpu::BlendComponent {
            src_factor,
            dst_factor,
            operation: wgpu::BlendOperation::Add,
        };
        let pipeline = self
            .device
            .create_render_pipeline(&wgpu::RenderPipelineDescriptor {
                label: Some("BSP stage"),
                layout: Some(&self.layout),
                vertex: wgpu::VertexState {
                    module: &self.module,
                    entry_point: Some("vs_main"),
                    compilation_options: Default::default(),
                    buffers: &[Some(wgpu::VertexBufferLayout {
                        array_stride: std::mem::size_of::<Vertex>() as u64,
                        step_mode: wgpu::VertexStepMode::Vertex,
                        attributes: &wgpu::vertex_attr_array![
                            0 => Float32x3, 1 => Float32x3, 2 => Float32x2, 3 => Float32x2,
                            4 => Unorm8x4
                        ],
                    })],
                },
                fragment: Some(wgpu::FragmentState {
                    module: &self.module,
                    entry_point: Some("fs_main"),
                    compilation_options: Default::default(),
                    targets: &[Some(wgpu::ColorTargetState {
                        format: self.format,
                        blend: blend.map(|b| wgpu::BlendState {
                            color: component(b),
                            alpha: component(b),
                        }),
                        write_mask: wgpu::ColorWrites::ALL,
                    })],
                }),
                // Surface winding is not trusted yet, so every surface is double sided.
                primitive: wgpu::PrimitiveState {
                    cull_mode: None,
                    ..Default::default()
                },
                depth_stencil: Some(wgpu::DepthStencilState {
                    format: DEPTH_FORMAT,
                    depth_write_enabled: Some(stage.depth_write),
                    depth_compare: Some(if stage.depth_equal {
                        wgpu::CompareFunction::Equal
                    } else {
                        wgpu::CompareFunction::GreaterEqual
                    }),
                    stencil: Default::default(),
                    // Reversed-Z: larger depth is nearer, so a positive bias pulls toward the viewer.
                    bias: if stage.polygon_offset {
                        wgpu::DepthBiasState {
                            constant: 16,
                            slope_scale: 2.0,
                            clamp: 0.0,
                        }
                    } else {
                        Default::default()
                    },
                }),
                multisample: Default::default(),
                multiview_mask: None,
                cache: None,
            });
        self.pipelines.push(pipeline);
        let id = self.pipelines.len() - 1;
        self.pipeline_ids.insert(key, id);
        id
    }

    /// Prepared shader for a BSP shader reference; `None` when the surface is not drawn
    /// by the world pass (nodraw/skip/sky or no stages).
    fn shader_for_ref(&mut self, r: u32) -> Option<usize> {
        if let Some(&cached) = self.by_ref.get(&r) {
            return cached;
        }
        let prepared = self.prepare_ref(r);
        self.by_ref.insert(r, prepared);
        prepared
    }

    fn prepare_ref(&mut self, r: u32) -> Option<usize> {
        let (name, flags) = match self.bsp.shaders.get(r as usize) {
            Some(s) => (s.name.clone(), s.surface_flags),
            None => {
                tracing::warn!(shader_ref = r, "surface references missing shader");
                (format!("*missing-shader-{r}"), 0)
            }
        };
        let shader: Shader = self.content.resolve_shader(&name);
        if flags & (SURF_NODRAW | SURF_SKIP) != 0 || shader.is_hidden() {
            return None;
        }
        if flags & SURF_SKY != 0 || shader.is_sky() {
            return None;
        }
        self.build_shader(&shader.stages, shader.is_translucent(), &name)
    }

    /// Uploads textures and bind groups for `defs`; `None` when there is nothing to draw.
    fn build_shader(&mut self, defs: &[Stage], translucent: bool, name: &str) -> Option<usize> {
        if defs.len() > MAX_STAGES {
            tracing::warn!(
                shader = %name,
                stages = defs.len(),
                max_stages = MAX_STAGES,
                "shader exceeds stage limit; extra stages ignored"
            );
        }
        let mut stages = Vec::new();
        for def in defs.iter().take(MAX_STAGES) {
            let names: Vec<String> = match &def.map {
                MapSource::Image(n) => vec![n.clone()],
                MapSource::Anim { frames, .. } => frames.clone(),
                _ => Vec::new(),
            };
            let views: Vec<wgpu::TextureView> = if names.is_empty() {
                vec![self.white.clone()]
            } else {
                names.iter().map(|n| self.texture(n)).collect()
            };
            let sampler = if def.clamp { &self.clamp } else { &self.repeat };
            let frames = views
                .iter()
                .map(|view| {
                    self.device.create_bind_group(&wgpu::BindGroupDescriptor {
                        label: Some("BSP stage"),
                        layout: &self.stage_bgl,
                        entries: &[
                            wgpu::BindGroupEntry {
                                binding: 0,
                                resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding {
                                    buffer: self.stage_buf,
                                    offset: 0,
                                    size: NonZeroU64::new(
                                        std::mem::size_of::<StageUniform>() as u64
                                    ),
                                }),
                            },
                            wgpu::BindGroupEntry {
                                binding: 1,
                                resource: wgpu::BindingResource::TextureView(view),
                            },
                            wgpu::BindGroupEntry {
                                binding: 2,
                                resource: wgpu::BindingResource::Sampler(sampler),
                            },
                        ],
                    })
                })
                .collect();
            let fps = match &def.map {
                MapSource::Anim { fps, .. } => *fps,
                _ => 0.0,
            };
            let pipeline = self.pipeline(def);
            stages.push(StageDraw {
                slot: self.next_slot,
                pipeline,
                frames,
                fps,
                def: def.clone(),
            });
            self.next_slot += 1;
        }
        if stages.is_empty() {
            return None;
        }
        self.shaders.push(PreparedShader {
            translucent,
            stages,
        });
        Some(self.shaders.len() - 1)
    }

    /// First skybox declared by a sky surface of the map.
    fn skybox(&mut self) -> Option<wgpu::TextureView> {
        let far_box = (0..self.bsp.shaders.len()).find_map(|r| {
            let s = &self.bsp.shaders[r];
            let shader = self.content.resolve_shader(&s.name);
            if s.surface_flags & SURF_SKY == 0 && !shader.is_sky() {
                return None;
            }
            shader.sky.and_then(|p| p.far_box)
        })?;
        let faces = std::array::from_fn(|i| {
            let suffix = ["px", "nx", "py", "ny", "pz", "nz"][i];
            let name = format!("{far_box}_{suffix}");
            match self.content.mip_chain(&name) {
                Ok(mips) => mips[0].clone(),
                Err(error) => {
                    tracing::warn!(texture = %name, error = ?error, "sky face unavailable; using checker");
                    Rgba8Image::checker(64, 8)
                }
            }
        });
        Some(upload::upload_cubemap(
            self.device,
            self.queue,
            &far_box,
            &faces,
        ))
    }

    /// Groups the mesh triangles by shader and appends them to `indices`.
    fn batch_mesh(&mut self, mesh: &WorldMesh, indices: &mut Vec<u32>) -> Vec<Batch> {
        let mut by_ref: BTreeMap<u32, Vec<u32>> = BTreeMap::new();
        for (t, tri) in mesh.indices.as_chunks::<3>().0.iter().enumerate() {
            let r = mesh.triangle_shaders.get(t).copied().unwrap_or(u32::MAX);
            by_ref.entry(r).or_default().extend_from_slice(tri);
        }
        let mut batches = Vec::new();
        for (r, tris) in by_ref {
            let Some(shader) = self.shader_for_ref(r) else {
                continue;
            };
            let name = self.bsp.shaders.get(r as usize).map_or("?", |s| &s.name);
            tracing::debug!(
                target: "qf_client::world",
                shader = %name,
                triangles = tris.len() / 3,
                "world shader batch"
            );
            batches.push(Batch {
                shader,
                first: indices.len() as u32,
                count: tris.len() as u32,
            });
            indices.extend(tris);
        }
        batches
    }
}

impl WorldRenderer {
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        content: &Content,
        bsp: &Bsp,
        world: &WorldMesh,
        submodels: &[(usize, WorldMesh)],
    ) -> Result<Self, String> {
        profiling::scope!("render::world_new");
        check_mesh(world)?;
        for (_, m) in submodels {
            check_mesh(m)?;
        }
        let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("BSP world"),
            source: wgpu::ShaderSource::Wgsl(include_str!("bsp.wgsl").into()),
        });
        let uniform_entry = |binding, dynamic| wgpu::BindGroupLayoutEntry {
            binding,
            visibility: wgpu::ShaderStages::VERTEX | wgpu::ShaderStages::FRAGMENT,
            ty: wgpu::BindingType::Buffer {
                ty: wgpu::BufferBindingType::Uniform,
                has_dynamic_offset: dynamic,
                min_binding_size: None,
            },
            count: None,
        };
        let texture_entry = |binding| wgpu::BindGroupLayoutEntry {
            binding,
            visibility: wgpu::ShaderStages::FRAGMENT,
            ty: wgpu::BindingType::Texture {
                sample_type: wgpu::TextureSampleType::Float { filterable: true },
                view_dimension: wgpu::TextureViewDimension::D2,
                multisampled: false,
            },
            count: None,
        };
        let sampler_entry = |binding| wgpu::BindGroupLayoutEntry {
            binding,
            visibility: wgpu::ShaderStages::FRAGMENT,
            ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
            count: None,
        };
        let view_bgl = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("BSP view"),
            entries: &[uniform_entry(0, false), texture_entry(1), sampler_entry(2)],
        });
        let stage_bgl = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("BSP stage"),
            entries: &[uniform_entry(0, true), texture_entry(1), sampler_entry(2)],
        });
        let layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("BSP world"),
            bind_group_layouts: &[Some(&view_bgl), Some(&stage_bgl)],
            immediate_size: 0,
        });
        let sampler = |address| {
            device.create_sampler(&wgpu::SamplerDescriptor {
                address_mode_u: address,
                address_mode_v: address,
                mag_filter: wgpu::FilterMode::Linear,
                min_filter: wgpu::FilterMode::Linear,
                mipmap_filter: wgpu::MipmapFilterMode::Linear,
                anisotropy_clamp: 8,
                ..Default::default()
            })
        };
        let repeat = sampler(wgpu::AddressMode::Repeat);
        let clamp = sampler(wgpu::AddressMode::ClampToEdge);
        let white = upload_texture(
            device,
            queue,
            "white",
            &Rgba8Image::solid([255; 4]).mip_chain(),
        );

        let stage_stride = u64::from(device.limits().min_uniform_buffer_offset_alignment)
            .max(std::mem::size_of::<StageUniform>() as u64);
        let slot_capacity = (bsp.shaders.len().max(1) * MAX_STAGES + MAX_STAGES) as u64;
        let stage_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("BSP stage uniforms"),
            size: slot_capacity * stage_stride,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });

        let mut builder = Builder {
            device,
            queue,
            content,
            bsp,
            module,
            layout,
            stage_bgl,
            format,
            repeat,
            clamp,
            white: white.clone(),
            stage_buf: &stage_buf,
            textures: HashMap::new(),
            pipelines: Vec::new(),
            pipeline_ids: HashMap::new(),
            shaders: Vec::new(),
            by_ref: HashMap::new(),
            next_slot: 0,
        };

        let mut world_indices = Vec::new();
        let batches = builder.batch_mesh(world, &mut world_indices);
        let mut mover_indices = Vec::new();
        let mut movers = Vec::new();
        for (model, mesh) in submodels {
            movers.push(MoverModel {
                model: *model,
                vertices: build_vertices(mesh),
                batches: builder.batch_mesh(mesh, &mut mover_indices),
            });
        }
        let sky_texture = builder.skybox();
        let Builder {
            pipelines, shaders, ..
        } = builder;
        let mut batches = batches;
        sort_opaque_batches(&mut batches, &shaders);
        for mover in &mut movers {
            sort_opaque_batches(&mut mover.batches, &shaders);
        }
        let mut stage_bytes = vec![0; stage_stride as usize * builder_slot_count(&shaders)];
        let animated_stage_slots = shaders
            .iter()
            .flat_map(|shader| &shader.stages)
            .filter(|stage| stage_is_animated(&stage.def))
            .map(|stage| stage.slot as usize)
            .collect();
        for stage in shaders.iter().flat_map(|shader| &shader.stages) {
            let at = stage.slot as usize * stage_stride as usize;
            stage_bytes[at..at + std::mem::size_of::<StageUniform>()]
                .copy_from_slice(bytemuck::bytes_of(&stage_uniform(&stage.def, 0.0)));
        }
        if !stage_bytes.is_empty() {
            queue.write_buffer(&stage_buf, 0, &stage_bytes);
        }

        let lightmap = lightmap_view(device, queue, bsp, &white);
        let lm_sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            address_mode_u: wgpu::AddressMode::ClampToEdge,
            address_mode_v: wgpu::AddressMode::ClampToEdge,
            mag_filter: wgpu::FilterMode::Linear,
            min_filter: wgpu::FilterMode::Linear,
            ..Default::default()
        });
        let view_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("BSP view uniforms"),
            size: std::mem::size_of::<ViewUniform>() as u64,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let view_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("BSP view"),
            layout: &view_bgl,
            entries: &[
                wgpu::BindGroupEntry {
                    binding: 0,
                    resource: view_buf.as_entire_binding(),
                },
                wgpu::BindGroupEntry {
                    binding: 1,
                    resource: wgpu::BindingResource::TextureView(&lightmap),
                },
                wgpu::BindGroupEntry {
                    binding: 2,
                    resource: wgpu::BindingResource::Sampler(&lm_sampler),
                },
            ],
        });

        let sky_module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("sky cubemap"),
            source: wgpu::ShaderSource::Wgsl(include_str!("sky.wgsl").into()),
        });
        let sky_bgl = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("sky cubemap"),
            entries: &[
                wgpu::BindGroupLayoutEntry {
                    binding: 0,
                    visibility: wgpu::ShaderStages::VERTEX | wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Buffer {
                        ty: wgpu::BufferBindingType::Uniform,
                        has_dynamic_offset: false,
                        min_binding_size: None,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 1,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Texture {
                        sample_type: wgpu::TextureSampleType::Float { filterable: true },
                        view_dimension: wgpu::TextureViewDimension::Cube,
                        multisampled: false,
                    },
                    count: None,
                },
                wgpu::BindGroupLayoutEntry {
                    binding: 2,
                    visibility: wgpu::ShaderStages::FRAGMENT,
                    ty: wgpu::BindingType::Sampler(wgpu::SamplerBindingType::Filtering),
                    count: None,
                },
            ],
        });
        let sky_layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
            label: Some("sky cubemap"),
            bind_group_layouts: &[Some(&sky_bgl)],
            immediate_size: 0,
        });
        let sky_pipeline = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("sky cubemap"),
            layout: Some(&sky_layout),
            vertex: wgpu::VertexState {
                module: &sky_module,
                entry_point: Some("vs_main"),
                compilation_options: Default::default(),
                buffers: &[Some(wgpu::VertexBufferLayout {
                    array_stride: std::mem::size_of::<SkyVertex>() as u64,
                    step_mode: wgpu::VertexStepMode::Vertex,
                    attributes: &wgpu::vertex_attr_array![0 => Float32x3],
                })],
            },
            fragment: Some(wgpu::FragmentState {
                module: &sky_module,
                entry_point: Some("fs_main"),
                compilation_options: Default::default(),
                targets: &[Some(wgpu::ColorTargetState {
                    format,
                    blend: None,
                    write_mask: wgpu::ColorWrites::ALL,
                })],
            }),
            primitive: wgpu::PrimitiveState {
                cull_mode: None,
                ..Default::default()
            },
            depth_stencil: Some(wgpu::DepthStencilState {
                format: DEPTH_FORMAT,
                depth_write_enabled: Some(false),
                depth_compare: Some(wgpu::CompareFunction::GreaterEqual),
                stencil: Default::default(),
                bias: Default::default(),
            }),
            multisample: Default::default(),
            multiview_mask: None,
            cache: None,
        });
        let sky_sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            address_mode_u: wgpu::AddressMode::ClampToEdge,
            address_mode_v: wgpu::AddressMode::ClampToEdge,
            address_mode_w: wgpu::AddressMode::ClampToEdge,
            mag_filter: wgpu::FilterMode::Linear,
            min_filter: wgpu::FilterMode::Linear,
            mipmap_filter: wgpu::MipmapFilterMode::Linear,
            ..Default::default()
        });
        let sky = sky_texture.map(|texture| {
            let bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
                label: Some("sky cubemap"),
                layout: &sky_bgl,
                entries: &[
                    wgpu::BindGroupEntry {
                        binding: 0,
                        resource: view_buf.as_entire_binding(),
                    },
                    wgpu::BindGroupEntry {
                        binding: 1,
                        resource: wgpu::BindingResource::TextureView(&texture),
                    },
                    wgpu::BindGroupEntry {
                        binding: 2,
                        resource: wgpu::BindingResource::Sampler(&sky_sampler),
                    },
                ],
            });
            Sky {
                pipeline: sky_pipeline,
                bind_group,
                vertex_buf: device.create_buffer(&wgpu::BufferDescriptor {
                    label: Some("sky cubemap vertices"),
                    size: (24 * std::mem::size_of::<SkyVertex>()) as u64,
                    usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
                    mapped_at_creation: false,
                }),
                index_buf: device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
                    label: Some("sky cubemap indices"),
                    contents: bytemuck::cast_slice(
                        &(0..6u32)
                            .flat_map(|face| [0, 1, 2, 0, 2, 3].map(|i| face * 4 + i))
                            .collect::<Vec<_>>(),
                    ),
                    usage: wgpu::BufferUsages::INDEX,
                }),
            }
        });

        let vertex_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("BSP world vertices"),
            contents: bytemuck::cast_slice(&build_vertices(world)),
            usage: wgpu::BufferUsages::VERTEX,
        });
        let index_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("BSP world indices"),
            contents: bytemuck::cast_slice(&world_indices),
            usage: wgpu::BufferUsages::INDEX,
        });
        let mover_capacity: usize = movers.iter().map(|m| m.vertices.len()).sum();
        let mover_vertex_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("BSP mover vertices"),
            size: (mover_capacity.max(1) * std::mem::size_of::<Vertex>()) as u64,
            usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let mover_index_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("BSP mover indices"),
            contents: &if mover_indices.is_empty() {
                vec![0u8; 4]
            } else {
                bytemuck::cast_slice(&mover_indices).to_vec()
            },
            usage: wgpu::BufferUsages::INDEX,
        });

        Ok(Self {
            pipelines,
            shaders,
            view_buf,
            view_bg,
            stage_buf,
            stage_stride,
            vertex_buf,
            index_buf,
            batches,
            movers,
            mover_vertex_buf,
            mover_index_buf,
            mover_capacity,
            mover_vertices: Vec::new(),
            mover_draws: Vec::new(),
            last_mover_poses: None,
            stage_bytes,
            animated_stage_slots,
            sky_vertices: Vec::with_capacity(24),
            last_sky_eye: None,
            time: 0.0,
            sky,
        })
    }

    /// Uploads per-frame data: view, shader-stage parameters at `time` and posed movers.
    pub fn prepare(
        &mut self,
        belt: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        mvp: Mat4,
        eye: [f32; 3],
        time: f32,
        movers: &[MoverPose],
    ) {
        profiling::scope!("render::world_prepare");
        self.time = time;
        upload::write_buffer(
            belt,
            encoder,
            &self.view_buf,
            0,
            bytemuck::bytes_of(&ViewUniform {
                mvp,
                eye_time: [eye[0], eye[1], eye[2], time],
                params: [LIGHT_SCALE, 0.0, 0.0, 0.0],
            }),
        );

        let stride = self.stage_stride as usize;
        if let (Some(&first_slot), Some(&last_slot)) = (
            self.animated_stage_slots.first(),
            self.animated_stage_slots.last(),
        ) {
            for stage in self.shaders.iter().flat_map(|shader| &shader.stages) {
                if self
                    .animated_stage_slots
                    .binary_search(&(stage.slot as usize))
                    .is_ok()
                {
                    let at = stage.slot as usize * stride;
                    self.stage_bytes[at..at + std::mem::size_of::<StageUniform>()]
                        .copy_from_slice(bytemuck::bytes_of(&stage_uniform(&stage.def, time)));
                }
            }
            let start = first_slot * stride;
            let end = (last_slot + 1) * stride;
            upload::write_buffer(
                belt,
                encoder,
                &self.stage_buf,
                start as u64,
                &self.stage_bytes[start..end],
            );
        }

        if self.last_sky_eye != Some(eye) {
            if let Some(sky) = &self.sky {
                self.sky_vertices.clear();
                self.sky_vertices
                    .extend(SKY_FACES.iter().flat_map(|(_, corners)| {
                        corners.iter().map(|c| SkyVertex {
                            position: std::array::from_fn(|i| eye[i] + c[i] * SKY_SIZE),
                        })
                    }));
                upload::write_buffer(
                    belt,
                    encoder,
                    &sky.vertex_buf,
                    0,
                    bytemuck::cast_slice(&self.sky_vertices),
                );
            }
            self.last_sky_eye = Some(eye);
        }

        if self.last_mover_poses.as_deref() != Some(movers) {
            self.mover_vertices.clear();
            self.mover_draws.clear();
            for pose in movers {
                let Some(idx) = self.movers.iter().position(|m| m.model == pose.model) else {
                    continue;
                };
                let model = &self.movers[idx];
                if self.mover_vertices.len() + model.vertices.len() > self.mover_capacity {
                    continue;
                }
                self.mover_draws
                    .push((idx, self.mover_vertices.len() as u32));
                for v in &model.vertices {
                    let rotated = pose.local_to_world(Vec3::from_array(v.normal));
                    self.mover_vertices.push(Vertex {
                        position: pose.local_to_world(Vec3::from_array(v.position)).to_array(),
                        normal: (rotated - pose.origin).to_array(),
                        ..*v
                    });
                }
            }
            if !self.mover_vertices.is_empty() {
                upload::write_buffer(
                    belt,
                    encoder,
                    &self.mover_vertex_buf,
                    0,
                    bytemuck::cast_slice(&self.mover_vertices),
                );
            }
            self.last_mover_poses = Some(movers.to_vec());
        }
    }

    fn draw_batch(
        &self,
        pass: &mut wgpu::RenderPass<'_>,
        batch: &Batch,
        base_vertex: i32,
        last_pipeline: &mut Option<usize>,
    ) {
        let shader = &self.shaders[batch.shader];
        for stage in &shader.stages {
            let frame = if stage.frames.len() > 1 {
                (self.time * stage.fps).max(0.0) as usize % stage.frames.len()
            } else {
                0
            };
            if *last_pipeline != Some(stage.pipeline) {
                pass.set_pipeline(&self.pipelines[stage.pipeline]);
                *last_pipeline = Some(stage.pipeline);
            }
            pass.set_bind_group(
                1,
                &stage.frames[frame],
                &[(u64::from(stage.slot) * self.stage_stride) as u32],
            );
            pass.draw_indexed(batch.first..batch.first + batch.count, base_vertex, 0..1);
        }
    }

    /// Draws sky, opaque world surfaces, and opaque movers.
    pub fn draw_opaque(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::world_draw_opaque");
        pass.set_bind_group(0, &self.view_bg, &[]);
        let mut last_pipeline = None;
        if let Some(sky) = &self.sky {
            pass.set_pipeline(&sky.pipeline);
            pass.set_vertex_buffer(0, sky.vertex_buf.slice(..));
            pass.set_index_buffer(sky.index_buf.slice(..), wgpu::IndexFormat::Uint32);
            pass.set_bind_group(0, &sky.bind_group, &[]);
            pass.draw_indexed(0..36, 0, 0..1);
            pass.set_bind_group(0, &self.view_bg, &[]);
        }
        self.draw_layer(pass, false, &mut last_pipeline);
    }

    /// Draws translucent world surfaces and translucent movers.
    pub fn draw_translucent(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::world_draw_translucent");
        pass.set_bind_group(0, &self.view_bg, &[]);
        self.draw_layer(pass, true, &mut None);
    }

    fn draw_layer(
        &self,
        pass: &mut wgpu::RenderPass<'_>,
        translucent: bool,
        last_pipeline: &mut Option<usize>,
    ) {
        pass.set_vertex_buffer(0, self.vertex_buf.slice(..));
        pass.set_index_buffer(self.index_buf.slice(..), wgpu::IndexFormat::Uint32);
        for b in self
            .batches
            .iter()
            .filter(|b| self.shaders[b.shader].translucent == translucent)
        {
            self.draw_batch(pass, b, 0, last_pipeline);
        }
        if self.mover_draws.is_empty() {
            return;
        }
        pass.set_vertex_buffer(0, self.mover_vertex_buf.slice(..));
        pass.set_index_buffer(self.mover_index_buf.slice(..), wgpu::IndexFormat::Uint32);
        for &(idx, base) in &self.mover_draws {
            for b in self.movers[idx]
                .batches
                .iter()
                .filter(|b| self.shaders[b.shader].translucent == translucent)
            {
                self.draw_batch(pass, b, base as i32, last_pipeline);
            }
        }
    }
}

fn lightmap_view(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    bsp: &Bsp,
    white: &wgpu::TextureView,
) -> wgpu::TextureView {
    let atlas = &bsp.lightmaps;
    if atlas.rgba.is_empty() || atlas.width == 0 || atlas.height == 0 {
        tracing::warn!("map has no usable lightmaps; surfaces use vertex colours");
        return white.clone();
    }
    device
        .create_texture_with_data(
            queue,
            &wgpu::TextureDescriptor {
                label: Some("lightmap atlas"),
                size: wgpu::Extent3d {
                    width: atlas.width,
                    height: atlas.height,
                    depth_or_array_layers: 1,
                },
                mip_level_count: 1,
                sample_count: 1,
                dimension: wgpu::TextureDimension::D2,
                format: wgpu::TextureFormat::Rgba8Unorm,
                usage: wgpu::TextureUsages::TEXTURE_BINDING,
                view_formats: &[],
            },
            wgpu::util::TextureDataOrder::LayerMajor,
            &atlas.rgba,
        )
        .create_view(&Default::default())
}

impl WorldRenderer {
    pub fn from_map(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        content: &Content,
        map: &crate::map::RenderMapData<'_>,
    ) -> Result<Self, String> {
        Self::new(
            device,
            queue,
            format,
            content,
            map.bsp,
            map.world_mesh,
            &map.submodels,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::shader::{WaveFunc, Waveform};

    #[test]
    fn stage_animation_matches_uniform_time_dependencies() {
        let mut stage = Stage::new(MapSource::Image("base".into()));
        assert!(!stage_is_animated(&stage));

        stage.tc_mods.push(TcMod::Scroll(0.0, 0.0));
        assert!(!stage_is_animated(&stage));
        stage.tc_mods.push(TcMod::Scroll(0.5, 0.0));
        assert!(stage_is_animated(&stage));

        stage.tc_mods.clear();
        stage.rgb_gen = RgbGen::Wave(Waveform {
            func: WaveFunc::Sin,
            base: 0.5,
            amp: 0.25,
            phase: 0.0,
            freq: 0.0,
        });
        assert!(!stage_is_animated(&stage));
        if let RgbGen::Wave(wave) = &mut stage.rgb_gen {
            wave.freq = 2.0;
        }
        assert!(stage_is_animated(&stage));

        stage.rgb_gen = RgbGen::Identity;
        stage.alpha_gen = AlphaGen::Wave(Waveform {
            func: WaveFunc::Noise,
            base: 0.5,
            amp: 0.5,
            phase: 0.0,
            freq: 1.0,
        });
        assert!(!stage_is_animated(&stage));
        stage.tc_mods.push(TcMod::Turb {
            base: 0.0,
            amp: 0.1,
            phase: 0.0,
            freq: 0.25,
        });
        assert!(stage_is_animated(&stage));
    }

    #[test]
    fn scroll_and_scale_compose_in_order() {
        let m = tc_affine(&[TcMod::Scale(2.0, 2.0), TcMod::Scroll(0.5, 0.0)], 1.0);
        assert_eq!(m.to_array(), [2.0, 0.0, 0.0, 2.0, 0.5, 0.0]);
    }

    #[test]
    fn rotate_keeps_center_fixed() {
        let m = tc_affine(&[TcMod::Rotate(90.0)], 1.0).to_array();
        let (s, t) = (0.5f32, 0.5f32);
        let s2 = s * m[0] + t * m[2] + m[4];
        let t2 = s * m[1] + t * m[3] + m[5];
        assert!((s2 - 0.5).abs() < 1e-5 && (t2 - 0.5).abs() < 1e-5);
    }
}
