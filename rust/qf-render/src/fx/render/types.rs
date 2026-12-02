//! Shared FX GPU types and resource buffers.

use std::collections::HashMap;
use std::num::NonZeroU64;

use bytemuck::{Pod, Zeroable};
use qf_content::shader::{Blend, Stage};
use qf_math::{Mat4, Vec3};
use qf_sim::combat::WeaponId;

use crate::fx::assets::{BeamKind, HitModel, ProjectileModel, SpriteKind, WeaponProjectionRig};
use crate::world::material::Content;

pub(crate) const MAX_STAGES: usize = 4;
pub(crate) const INITIAL_DYN_VERTS: usize = 2048;
pub(crate) const INITIAL_DYN_INDICES: usize = 3072;
pub(crate) const INITIAL_DRAWS: usize = 512;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct FxVertex {
    pub(crate) position: [f32; 3],
    pub(crate) uv: [f32; 2],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct ViewUniform {
    pub(crate) mvp: Mat4,
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct DrawUniform {
    pub(crate) model: Mat4,
    pub(crate) tc0: [f32; 4],
    pub(crate) tc1: [f32; 4],
    pub(crate) color: [f32; 4],
    pub(crate) alpha_test: [u32; 4],
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(crate) struct PipelineKey {
    pub(crate) blend: Option<Blend>,
    pub(crate) depth_write: bool,
}

pub(crate) struct FxStage {
    pub(crate) frames: Vec<wgpu::BindGroup>,
    pub(crate) fps: f32,
    pub(crate) def: Stage,
    pub(crate) pipeline: usize,
    pub(crate) blended: bool,
}

pub(crate) struct FxShader {
    pub(crate) stages: Vec<FxStage>,
}

pub(crate) struct FxSurface {
    pub(crate) vertex_buf: wgpu::Buffer,
    pub(crate) index_buf: wgpu::Buffer,
    pub(crate) index_count: u32,
    pub(crate) shader: FxShader,
}

pub(crate) struct FxModel {
    pub(crate) surfaces: Vec<FxSurface>,
}

#[derive(Clone, Copy)]
pub(crate) enum MeshRef {
    Model { model: usize, surface: usize },
    Hit { model: usize, surface: usize },
    Dynamic { first_index: u32, index_count: u32 },
}

pub(crate) struct PreparedDraw {
    pub(crate) slot: u32,
    pub(crate) pipeline: usize,
    pub(crate) texture_bg: wgpu::BindGroup,
    pub(crate) mesh: MeshRef,
}

/// GPU renderer and resource cache for transient weapon effects.
///
/// `FxRenderer` owns the stock projectile/hit MD3 surfaces, sprite/beam shader pipelines,
/// view and per-draw uniforms, dynamic vertex/index buffers, texture bind groups, and
/// weapon projection rigs.  It does not own simulation/effect state; that state lives in
/// [`crate::fx::Fx`].
///
/// Call [`crate::fx::FxRenderer::new`] once with the target format and registered assets.
/// Repeated calls to [`crate::fx::FxRenderer::prepare`] replace the frame's dynamic
/// buffers and prepared draw lists.  [`crate::fx::FxRenderer::draw`] must only be called
/// inside a compatible active
/// `wgpu::RenderPass` after prepare; it does not upload resources.  Dynamic vertex/index
/// and per-draw buffers grow to the next power of two, while their old allocations are
/// replaced when capacity is exceeded.
pub struct FxRenderer {
    pub(crate) format: wgpu::TextureFormat,
    pub(crate) draw_bgl: wgpu::BindGroupLayout,
    pub(crate) pipelines: Vec<wgpu::RenderPipeline>,
    pub(crate) view_buf: wgpu::Buffer,
    pub(crate) view_bg: wgpu::BindGroup,
    pub(crate) draw_buf: wgpu::Buffer,
    pub(crate) draw_bg: wgpu::BindGroup,
    pub(crate) draw_stride: u64,
    pub(crate) draw_capacity: usize,
    pub(crate) dyn_vertex_buf: wgpu::Buffer,
    pub(crate) dyn_vertex_cap: usize,
    pub(crate) dyn_index_buf: wgpu::Buffer,
    pub(crate) dyn_index_cap: usize,
    pub(crate) projectile_models: [Option<FxModel>; ProjectileModel::ALL.len()],
    pub(crate) hit_models: [Option<FxModel>; HitModel::ALL.len()],
    pub(crate) sprite_shaders: [FxShader; SpriteKind::ALL.len()],
    pub(crate) beam_shaders: [FxShader; BeamKind::ALL.len()],
    pub(crate) weapon_projection_rigs: HashMap<WeaponId, WeaponProjectionRig>,
    pub(crate) first_person_beam_starts: HashMap<u64, Vec3>,
    pub(crate) dyn_vertices: Vec<FxVertex>,
    pub(crate) dyn_indices: Vec<u32>,
    pub(crate) uniform_bytes: Vec<u8>,
    pub(crate) opaque_draws: Vec<PreparedDraw>,
    pub(crate) blended_draws: Vec<PreparedDraw>,
}

pub(crate) struct Loader<'a> {
    pub(crate) device: &'a wgpu::Device,
    pub(crate) queue: &'a wgpu::Queue,
    pub(crate) format: wgpu::TextureFormat,
    pub(crate) module: &'a wgpu::ShaderModule,
    pub(crate) layout: &'a wgpu::PipelineLayout,
    pub(crate) texture_bgl: &'a wgpu::BindGroupLayout,
    pub(crate) repeat: &'a wgpu::Sampler,
    pub(crate) clamp: &'a wgpu::Sampler,
    pub(crate) beam_sampler: &'a wgpu::Sampler,
    pub(crate) white: wgpu::TextureView,
    pub(crate) content: &'a Content,
    pub(crate) textures: HashMap<String, wgpu::TextureView>,
    pub(crate) pipelines: Vec<(PipelineKey, wgpu::RenderPipeline)>,
}

pub(crate) fn create_draw_buffer(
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
