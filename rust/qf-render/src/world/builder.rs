//! World mesh batch construction and BSP shader preparation.

use std::collections::{BTreeMap, HashMap};
use std::num::NonZeroU64;

use bytemuck::{Pod, Zeroable};
use wgpu::util::DeviceExt;

use qf_content::assets::AssetManager;
use qf_content::bsp::{Bsp, WorldMesh};
use qf_content::image::Rgba8Image;
use qf_content::shader::{Blend, MapSource, Shader, Stage};
use qf_math::{Mat4, Vec3};
use qf_sim::entities::MoverPose;

use super::material::{StageUniform, stage_uniform};
use super::{Content, MAX_STAGES, SURF_NODRAW, SURF_SKIP, SURF_SKY};
use super::{
    DEPTH_FORMAT, SKY_FACES, SKY_SIZE, Sky, SkyVertex, blend_factor, tc_affine, upload_texture,
    waveform_varies_with_time,
};
use crate::seams::{DynamicLight, PackedDynamicLights, pack_dynamic_lights};
use crate::upload;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct Vertex {
    pub(crate) position: [f32; 3],
    pub(crate) normal: [f32; 3],
    pub(crate) uv: [f32; 2],
    pub(crate) lm_uv: [f32; 2],
    pub(crate) color: [u8; 4],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct ViewUniform {
    pub(crate) mvp: Mat4,
    pub(crate) eye_time: [f32; 4],
    pub(crate) params: [f32; 4],
    pub(crate) lights: PackedDynamicLights,
}

pub(crate) fn build_vertices(mesh: &WorldMesh) -> Vec<Vertex> {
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

pub(crate) fn check_mesh(mesh: &WorldMesh) -> Result<(), String> {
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

type PipelineKey = (
    Option<(wgpu::BlendFactor, wgpu::BlendFactor)>,
    bool,
    bool,
    bool,
);

pub(crate) struct StageDraw {
    pub(crate) slot: u32,
    pub(crate) pipeline: usize,
    /// One bind group per animation frame.
    pub(crate) frames: Vec<wgpu::BindGroup>,
    pub(crate) fps: f32,
    pub(crate) def: Stage,
}

pub(crate) struct PreparedShader {
    pub(crate) translucent: bool,
    pub(crate) stages: Vec<StageDraw>,
}

pub(crate) struct Batch {
    pub(crate) shader: usize,
    pub(crate) first: u32,
    pub(crate) count: u32,
}

pub(crate) fn sort_opaque_batches(batches: &mut [Batch], shaders: &[PreparedShader]) {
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

pub(crate) fn builder_slot_count(shaders: &[PreparedShader]) -> usize {
    shaders
        .iter()
        .flat_map(|shader| &shader.stages)
        .map(|stage| stage.slot as usize + 1)
        .max()
        .unwrap_or(0)
}

pub(crate) struct MoverModel {
    pub(crate) model: usize,
    pub(crate) vertices: Vec<Vertex>,
    pub(crate) batches: Vec<Batch>,
}

pub(crate) struct Builder<'a> {
    pub(crate) device: &'a wgpu::Device,
    pub(crate) queue: &'a wgpu::Queue,
    pub(crate) content: &'a Content,
    pub(crate) bsp: &'a Bsp,
    pub(crate) module: wgpu::ShaderModule,
    pub(crate) layout: wgpu::PipelineLayout,
    pub(crate) stage_bgl: wgpu::BindGroupLayout,
    pub(crate) format: wgpu::TextureFormat,
    pub(crate) repeat: wgpu::Sampler,
    pub(crate) clamp: wgpu::Sampler,
    pub(crate) white: wgpu::TextureView,
    pub(crate) stage_buf: &'a wgpu::Buffer,
    pub(crate) textures: HashMap<String, wgpu::TextureView>,
    pub(crate) pipelines: Vec<wgpu::RenderPipeline>,
    pub(crate) pipeline_ids: HashMap<PipelineKey, usize>,
    pub(crate) shaders: Vec<PreparedShader>,
    pub(crate) by_ref: HashMap<u32, Option<usize>>,
    pub(crate) next_slot: u32,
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

    /// Groups the mesh triangles by shader and appends them to `indices`.
    pub(super) fn batch_mesh(&mut self, mesh: &WorldMesh, indices: &mut Vec<u32>) -> Vec<Batch> {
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

pub(crate) fn lightmap_view(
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
