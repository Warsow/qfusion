//! GPU renderer for 3D weapon projectiles, impact models, billboard sprites, and beams.
//!
//! [`crate::fx::FxRenderer`] is the GPU-facing stage of the effects pipeline.  It consumes the
//! CPU-only [`crate::fx::Fx`] state, stock asset metadata, and the current camera
//! matrices to prepare a frame:
//!
//! 1. world-space projectiles are checked against the first-person minimum draw distance;
//! 2. impact models, first-person beams, and billboards are converted to GPU draws;
//! 3. dynamic vertices/indices and draw/view uniforms are uploaded through the supplied
//!    staging belt and command encoder;
//! 4. [`crate::fx::FxRenderer::draw`] binds the view and per-draw resources and emits indexed draws.
//!
//! Positions and orientations for projectiles and effects remain in world units.
//! `mvp` is the caller-provided world-to-clip matrix and `eye`/`view_angles` are in
//! world coordinates/degrees.  The renderer assumes a reversed-Z depth attachment using
//! [`crate::world::DEPTH_FORMAT`].  It owns persistent model,
//! shader, sampler, bind-group, and dynamic buffer resources; those resources remain
//! valid until the renderer is dropped or the device is destroyed.
//!
//! Construct with a device/queue and registered asset references.  Missing optional
//! models or textures are skipped or replaced with a checker texture and warnings; this
//! constructor is infallible.  Call [`crate::fx::FxRenderer::prepare`] after advancing
//! [`crate::fx::Fx`] and before recording [`crate::fx::FxRenderer::draw`] for that frame.

use std::collections::HashMap;

use qf_content::assets::{AssetKind, AssetReference};
use qf_content::image::Rgba8Image;
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::{Projectile, WeaponId};

use crate::fx::assets::{
    BeamKind, Fx, HitModel, ProjectileModel, SpriteKind, beam_start, load_weapon_projection_rigs,
    oriented_matrix, projectile_visible,
};
use crate::upload;
use crate::world::material::Content;
use crate::world::upload_texture;

mod geometry;
mod loader;
mod prepare;
mod types;

use geometry::push_beam_geometry;
use loader::Loader;
pub use types::FxRenderer;
use types::{
    DrawUniform, INITIAL_DRAWS, INITIAL_DYN_INDICES, INITIAL_DYN_VERTS, MeshRef, ViewUniform,
    create_draw_buffer,
};

impl FxRenderer {
    /// Creates the effect GPU resources and loads stock assets.
    ///
    /// `device` and `queue` must belong to the same wgpu instance/device, and `format`
    /// must be the color format used by later render passes.  `static_assets` is the
    /// renderer's asset-registration manifest; missing registrations are warned about
    /// and rendered with best available fallbacks.  The constructor creates shader
    /// modules, pipelines, samplers, view/draw buffers, and initial dynamic geometry
    /// buffers, so it is intended to run after wgpu initialization rather than on every
    /// frame.
    ///
    /// The method is infallible from the Rust API: unreadable models/textures and missing
    /// hand projection rigs are omitted or logged instead of returning an error.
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
            source: wgpu::ShaderSource::Wgsl(include_str!("../fx.wgsl").into()),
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

    #[allow(clippy::too_many_arguments)]
    /// Builds one frame of effect draws and uploads its GPU data.
    ///
    /// `mvp` is the current world-to-clip matrix.  `eye` is the camera position in world
    /// units and `view_angles` is `[pitch, yaw, roll]` in degrees.  `local_player` is used
    /// to project held/local beams through the weapon rig.  `aspect` is target width/height
    /// and `view_fov_x` is the horizontal field of view in degrees; `zoomed` chooses the
    /// weapon rig's zoom scale.  `time` is used for shader animation and stage UV uniforms.
    ///
    /// `projectiles` and `fx` supply render input.  The method clears prior prepared draws,
    /// filters invisible/projectile-clipped effects, emits model/beacon/beam/billboard draws
    /// in stable categories, grows persistent dynamic buffers if needed, and uses `belt`/
    /// `encoder` to upload view, draw, vertex, and index data.  It does not begin a render
    /// pass or submit commands.
    ///
    /// Call this before [`crate::fx::FxRenderer::draw`].  Reusing `belt` and `encoder` across the
    /// frame, and finishing the staging belt in submission order, is the caller's
    /// responsibility.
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
    /// Emits all prepared effect draws into `pass`.
    ///
    /// Opaque draws are issued before blended draws.  Projectiles and hits use prepared
    /// MD3 buffers, beams and billboards use dynamic buffers, and model indices are
    /// preserved.  The pass must use the same color format/depth convention supplied to
    /// [`crate::fx::FxRenderer::new`], and must have a compatible view bind point.  The method binds
    /// the renderer's view, per-draw, and texture resources; callers should not replace
    /// the first three bind groups or pipeline state expected by the FX shaders.
    ///
    /// If [`crate::fx::FxRenderer::prepare`] produced no visible draws, this method emits nothing.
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
