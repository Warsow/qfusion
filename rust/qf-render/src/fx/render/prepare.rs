//! FX renderer preparation helpers.

use qf_content::shader::{AlphaFunc, AlphaGen, BlendFactor, RgbGen, Stage};
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::WeaponId;

use super::geometry::{eval_stage_uniform, push_beam_geometry, push_quad, stage_frame};
use super::types::{DrawUniform, FxRenderer, FxVertex, MeshRef, PreparedDraw};
use crate::fx::assets::{BeamKind, Fx, HitModel, ProjectileModel, SpriteKind};

impl FxRenderer {
    pub(super) fn vertex_buffer(device: &wgpu::Device, count: usize) -> wgpu::Buffer {
        device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx dynamic vertices"),
            size: (count.max(1) * std::mem::size_of::<FxVertex>()) as u64,
            usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        })
    }

    pub(super) fn index_buffer(device: &wgpu::Device, count: usize) -> wgpu::Buffer {
        device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx dynamic indices"),
            size: (count.max(1) * std::mem::size_of::<u32>()) as u64,
            usage: wgpu::BufferUsages::INDEX | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        })
    }

    #[allow(clippy::too_many_arguments)]

    pub(super) fn emit_model_surface(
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
    pub(super) fn emit_billboard(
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
    pub(super) fn emit_shader_stages(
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

    pub(super) fn push_uniform(&mut self, uniform: &DrawUniform, next_slot: &mut u32) -> u32 {
        let slot = *next_slot;
        *next_slot += 1;
        let stride = self.draw_stride as usize;
        let start = slot as usize * stride;
        self.uniform_bytes.resize(start + stride, 0);
        self.uniform_bytes[start..start + std::mem::size_of::<DrawUniform>()]
            .copy_from_slice(bytemuck::bytes_of(uniform));
        slot
    }
}
