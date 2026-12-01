//! FX shader and texture loading.

use std::collections::HashMap;
use wgpu::util::DeviceExt;

use qf_content::assets::{AssetKind, AssetReference};
use qf_content::image::Rgba8Image;
use qf_content::md3::Md3Surface;
use qf_content::shader::{AlphaFunc, AlphaGen, Blend, BlendFactor, MapSource, RgbGen, Stage};
use qf_math::{Mat4, Vec3};
use qf_sim::combat::WeaponId;

pub(crate) use super::types::Loader;
use super::types::*;
use crate::fx::assets::{
    BeamKind, HitModel, ProjectileModel, SpriteKind, WeaponProjectionRig, beam_start,
    load_weapon_projection_rigs, oriented_matrix, projectile_visible,
};
use crate::model::strip_extension;
use crate::upload;
use crate::world::material::Content;
use crate::world::{DEPTH_FORMAT, blend_factor, tc_affine, upload_texture};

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

    pub(super) fn build_shader(&mut self, raw_name: &str, beam: bool) -> FxShader {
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

    pub(super) fn build_model(&mut self, path: &str, optional: bool) -> Option<FxModel> {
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
