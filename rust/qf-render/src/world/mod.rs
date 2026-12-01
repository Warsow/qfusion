//! Textured world drawing: turns the parsed BSP, shader scripts and VFS content into GPU
//! batches and draws them stage by stage (legacy `R_DrawSurfaces` semantics, simplified).

mod builder;
pub mod material;
pub mod sky;
pub(crate) use material::{StageUniform, stage_uniform};
pub use material::{
    blend_factor, stage_is_animated, tc_affine, upload_texture, waveform_varies_with_time,
};
pub(crate) use sky::{SKY_FACES, SKY_SIZE, Sky, SkyVertex};

use std::collections::{BTreeMap, HashMap};
use std::num::NonZeroU64;

use bytemuck::{Pod, Zeroable};
use wgpu::util::DeviceExt;

use qf_content::assets::AssetManager;
use qf_content::bsp::{Bsp, WorldMesh};
use qf_content::image::Rgba8Image;
use qf_content::map::flags;
use qf_content::shader::{Blend, MapSource, Shader, Stage};
use qf_math::{Mat4, Vec3};
use qf_sim::entities::MoverPose;

use crate::seams::{DynamicLight, PackedDynamicLights, pack_dynamic_lights};
use crate::upload;

pub const DEPTH_FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Depth32Float;

const SURF_SKY: i32 = flags::SURF_SKY as i32;
const SURF_NODRAW: i32 = flags::SURF_NODRAW as i32;
const SURF_SKIP: i32 = flags::SURF_SKIP as i32;
const MAX_STAGES: usize = 8;
/// Multiplier applied to lightmap and vertex-lit colours (legacy overbright).
const LIGHT_SCALE: f32 = 1.0;

pub type Content = AssetManager;

use builder::{
    Batch, Builder, MoverModel, PreparedShader, StageDraw, Vertex, ViewUniform, build_vertices,
    builder_slot_count, check_mesh, lightmap_view, sort_opaque_batches,
};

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
        let sky_texture = sky::load_cubemap_texture(device, queue, content, bsp);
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

        let sky =
            sky_texture.map(|texture| sky::create_sky(device, queue, format, &view_buf, texture));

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
        dynamic_lights: &[DynamicLight],
    ) {
        profiling::scope!("render::world_prepare");
        self.time = time;
        let (lights, light_count) = pack_dynamic_lights(dynamic_lights);
        upload::write_buffer(
            belt,
            encoder,
            &self.view_buf,
            0,
            bytemuck::bytes_of(&ViewUniform {
                mvp,
                eye_time: [eye[0], eye[1], eye[2], time],
                params: [LIGHT_SCALE, light_count as f32, 0.0, 0.0],
                lights,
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
