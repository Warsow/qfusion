//! MD3/IQM GPU surface and skin loading helpers.
//!
//! This module converts static model surfaces into GPU vertex/index buffers and chooses
//! equivalent opaque, alpha-test, blended, lit, and unlit pipelines.
//! [`crate::model::strip_extension`] is used for shader names,
//! [`crate::model::surface_looks`] resolves a shader into render stages, and
//! [`crate::model::tag_matrix`] converts an MD3 tag into a world/attachment matrix.
//!
//! MD3 frame 0 supplies model vertices/normals in model-local coordinates.  IQM baked
//! surfaces supply one static vertex set.  Missing images use checker fallbacks and are
//! logged.  Pipelines are cached by blend/alpha/depth/lighting keys, while textures are
//! cached by normalized lowercase path.

use crate::world::Content;
use crate::world::{DEPTH_FORMAT, blend_factor, upload_texture};
use bytemuck::{Pod, Zeroable};
use qf_content::image::Rgba8Image;
use qf_content::iqm::IqmBakedSurface;
use qf_content::md3::{Md3Surface, Md3Tag};
use qf_content::shader::{AlphaGen, Blend, BlendFactor, MapSource, RgbGen, Shader, TcGen};
#[cfg(test)]
use qf_math::Vec3;
use qf_math::{Mat4, Vec4};
use std::collections::HashMap;
use wgpu::util::DeviceExt;

use crate::seams::PackedDynamicLights;

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct ModelVertex {
    position: [f32; 3],
    normal: [f32; 3],
    uv: [f32; 2],
    color: [f32; 4],
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct ViewUniform {
    pub(crate) mvp: Mat4,
    pub(crate) eye: [f32; 4],
    pub(crate) light_count: [f32; 4],
    pub(crate) lights: PackedDynamicLights,
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct InstanceUniform {
    pub(crate) model: Mat4,
    pub(crate) tint: [f32; 4],
    pub(crate) light_dir: Vec4,
    pub(crate) ambient: Vec4,
    pub(crate) diffuse: Vec4,
}

#[derive(Clone, Copy, PartialEq)]
pub(crate) struct PipelineKey {
    blend: Option<Blend>,
    alpha_test: bool,
    depth_write: bool,
    lit: bool,
}

pub(crate) struct Surface {
    pub(crate) vertex_buf: wgpu::Buffer,
    pub(crate) index_buf: wgpu::Buffer,
    pub(crate) index_count: u32,
    pub(crate) texture_bg: wgpu::BindGroup,
    pub(crate) pipeline: usize,
    pub(crate) blended: bool,
}

pub(crate) struct Model {
    pub(crate) surfaces: Vec<Surface>,
}

/// Removes the final extension from a virtual path or shader name.
///
/// A dot is considered an extension separator only when it occurs after the final `/`
/// or `\\`.  Paths with dots in a directory component keep their directory dots:
/// `models/a.b/c` remains unchanged.
///
/// # Example
///
/// ```
/// use qf_render::model::strip_extension;
///
/// assert_eq!(strip_extension("models/a/b.tga"), "models/a/b");
/// assert_eq!(strip_extension("models/a.b/c"), "models/a.b/c");
/// ```
pub fn strip_extension(name: &str) -> &str {
    match name.rfind('.') {
        Some(dot) if !name[dot..].contains(['/', '\\']) => &name[..dot],
        _ => name,
    }
}

/// Resolved render properties for one drawable model surface stage.
///
/// This is the intermediate description shared by MD3 and IQM surface builders.  It
/// combines the image path, blend/alpha/depth state, lighting mode, and constant RGBA
/// tint without yet allocating a wgpu texture or pipeline.
#[derive(Clone, Debug, PartialEq)]
pub struct SurfaceLook {
    /// Texture/image VFS path for this stage.
    pub image: String,
    /// Optional source/destination blend pair.  `None` is an opaque stage.
    pub blend: Option<Blend>,
    /// Whether the shader declares an alpha-test function.
    pub alpha_test: bool,
    /// Whether opaque/explicit stages write depth; blended stages follow stage state.
    pub depth_write: bool,
    /// Whether the stage uses model diffuse lighting or remains fullbright.
    pub lit: bool,
    /// RGBA constant tint from the shader; defaults to `[1.0; 4]`.
    pub color: [f32; 4],
}

/// Resolves a surface shader into the image stages and pipeline properties used by a model.
///
/// The first image animation frame is used for the static surface cache.  Lightmap and
/// environment celshade passes are filtered where they are not meaningful on models.
/// The first lightmap-modulate filter is converted to plain opaque, blended effect stages
/// are classified as lit or unlit, and alpha-test/depth-write properties are retained.
/// If the shader yields no drawable image stage, `fallback` is returned as one opaque,
/// lit, depth-writing surface.
pub fn surface_looks(shader: &Shader, fallback: &str) -> Vec<SurfaceLook> {
    let mut looks = Vec::new();
    for stage in &shader.stages {
        let image = match &stage.map {
            MapSource::Image(name) => name.clone(),
            MapSource::Anim { frames, .. } if !frames.is_empty() => frames[0].clone(),
            _ => continue,
        };
        let is_filter = stage.blend
            == Some(Blend {
                src: BlendFactor::DstColor,
                dst: BlendFactor::Zero,
            });
        // Skip spherical celshade filter passes (`tcGen environment` is not evaluated on models).
        if is_filter && stage.tc_gen == TcGen::Environment {
            continue;
        }
        // Lightmap-modulate blends (`dst_color zero`) on the base pass are plain opaque on a model.
        let blend = if looks.is_empty() && is_filter {
            None
        } else {
            stage.blend
        };
        // Blended effect stages (`health/*/ball`, `*_fx`, `flag_holo`, `warshell_sphere`)
        // without `material` or `rgbGen lightingDiffuse`/`entity` are self-illuminated.
        let lit = blend.is_none()
            || stage.material
            || matches!(stage.rgb_gen, RgbGen::LightingDiffuse | RgbGen::Entity);
        let mut color = [1.0f32; 4];
        if let RgbGen::Const(rgb) = stage.rgb_gen {
            color[..3].copy_from_slice(&rgb);
        }
        if let AlphaGen::Const(a) = stage.alpha_gen {
            color[3] = a;
        }
        let depth_write = blend.is_none() || stage.depth_write;
        looks.push(SurfaceLook {
            image,
            blend,
            alpha_test: stage.alpha_func.is_some(),
            depth_write,
            lit,
            color,
        });
    }
    if looks.is_empty() {
        looks.push(SurfaceLook {
            image: fallback.to_string(),
            blend: None,
            alpha_test: false,
            depth_write: true,
            lit: true,
            color: [1.0; 4],
        });
    }
    looks
}

/// Converts an MD3 tag's axis and origin into a model-space transform.
///
/// The tag columns become the three basis axes and the tag origin becomes the
/// translation column.  The result is suitable for multiplying by a local prop
/// transform or for constructing an attached child model matrix.
pub fn tag_matrix(tag: &Md3Tag) -> Mat4 {
    let [x, y, z] = tag.axis.rows;
    let t = tag.origin;
    Mat4::from_cols([
        [x.x, x.y, x.z, 0.0],
        [y.x, y.y, y.z, 0.0],
        [z.x, z.y, z.z, 0.0],
        [t.x, t.y, t.z, 1.0],
    ])
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn build_surfaces(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    format: wgpu::TextureFormat,
    module: &wgpu::ShaderModule,
    layout: &wgpu::PipelineLayout,
    texture_bgl: &wgpu::BindGroupLayout,
    sampler: &wgpu::Sampler,
    content: &Content,
    textures: &mut HashMap<String, wgpu::TextureView>,
    pipelines: &mut Vec<(PipelineKey, wgpu::RenderPipeline)>,
    surface: &Md3Surface,
    out: &mut Vec<Surface>,
) {
    let raw_shader = surface
        .shaders
        .first()
        .map_or("", String::as_str)
        .trim_start_matches(['/', '\\']);
    let shader_name = strip_extension(raw_shader);
    let looks = surface_looks(&content.resolve_shader(shader_name), shader_name);
    let indices: Vec<u32> = surface.triangles.iter().flatten().copied().collect();
    let index_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
        label: Some("md3 indices"),
        contents: bytemuck::cast_slice(&indices),
        usage: wgpu::BufferUsages::INDEX,
    });

    for look in looks {
        let view = textures
            .entry(look.image.replace('\\', "/").to_ascii_lowercase())
            .or_insert_with(|| {
                let mips = content.mip_chain(&look.image).unwrap_or_else(|e| {
                    eprintln!(
                        "texture: '{}' missing or unreadable ({e:?}); using checker",
                        look.image
                    );
                    std::sync::Arc::<[Rgba8Image]>::from(Rgba8Image::checker(64, 8).mip_chain())
                });
                upload_texture(device, queue, &look.image, &mips)
            })
            .clone();
        let texture_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("md3 texture"),
            layout: texture_bgl,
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
        });
        let verts: Vec<ModelVertex> = surface
            .frame_positions(0)
            .iter()
            .zip(surface.frame_normals(0))
            .zip(&surface.uvs)
            .map(|((&position, &normal), &uv)| ModelVertex {
                position: position.to_array(),
                normal: normal.to_array(),
                uv,
                color: look.color,
            })
            .collect();
        let vertex_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("md3 vertices"),
            contents: bytemuck::cast_slice(&verts),
            usage: wgpu::BufferUsages::VERTEX,
        });
        let key = PipelineKey {
            blend: look.blend,
            alpha_test: look.alpha_test,
            depth_write: look.depth_write,
            lit: look.lit,
        };
        let pipeline = match pipelines.iter().position(|(k, _)| *k == key) {
            Some(i) => i,
            None => {
                pipelines.push((key, make_pipeline(device, format, module, layout, key)));
                pipelines.len() - 1
            }
        };
        out.push(Surface {
            vertex_buf,
            index_buf: index_buf.clone(),
            index_count: indices.len() as u32,
            texture_bg,
            pipeline,
            blended: look.blend.is_some(),
        });
    }
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn build_iqm_surfaces(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    format: wgpu::TextureFormat,
    module: &wgpu::ShaderModule,
    layout: &wgpu::PipelineLayout,
    texture_bgl: &wgpu::BindGroupLayout,
    sampler: &wgpu::Sampler,
    content: &Content,
    textures: &mut HashMap<String, wgpu::TextureView>,
    pipelines: &mut Vec<(PipelineKey, wgpu::RenderPipeline)>,
    surface: &IqmBakedSurface,
    out: &mut Vec<Surface>,
) {
    let raw_shader = surface.material.trim_start_matches(['/', '\\']);
    let shader_name = strip_extension(raw_shader);
    let looks = surface_looks(&content.resolve_shader(shader_name), shader_name);
    let indices: Vec<u32> = surface.triangles.iter().flatten().copied().collect();
    let index_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
        label: Some("IQM indices"),
        contents: bytemuck::cast_slice(&indices),
        usage: wgpu::BufferUsages::INDEX,
    });

    for look in looks {
        let view = textures
            .entry(look.image.replace('\\', "/").to_ascii_lowercase())
            .or_insert_with(|| {
                let mips = content.mip_chain(&look.image).unwrap_or_else(|e| {
                    eprintln!(
                        "texture: '{}' missing or unreadable ({e:?}); using checker",
                        look.image
                    );
                    std::sync::Arc::<[Rgba8Image]>::from(Rgba8Image::checker(64, 8).mip_chain())
                });
                upload_texture(device, queue, &look.image, &mips)
            })
            .clone();
        let texture_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("IQM texture"),
            layout: texture_bgl,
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
        });
        let verts: Vec<ModelVertex> = surface
            .positions
            .iter()
            .zip(&surface.normals)
            .zip(&surface.uvs)
            .map(|((&position, &normal), &uv)| ModelVertex {
                position: position.to_array(),
                normal: normal.to_array(),
                uv,
                color: look.color,
            })
            .collect();
        let vertex_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
            label: Some("IQM vertices"),
            contents: bytemuck::cast_slice(&verts),
            usage: wgpu::BufferUsages::VERTEX,
        });
        let key = PipelineKey {
            blend: look.blend,
            alpha_test: look.alpha_test,
            depth_write: look.depth_write,
            lit: look.lit,
        };
        let pipeline = match pipelines.iter().position(|(k, _)| *k == key) {
            Some(i) => i,
            None => {
                pipelines.push((key, make_pipeline(device, format, module, layout, key)));
                pipelines.len() - 1
            }
        };
        out.push(Surface {
            vertex_buf,
            index_buf: index_buf.clone(),
            index_count: indices.len() as u32,
            texture_bg,
            pipeline,
            blended: look.blend.is_some(),
        });
    }
}

pub(crate) fn make_pipeline(
    device: &wgpu::Device,
    format: wgpu::TextureFormat,
    module: &wgpu::ShaderModule,
    layout: &wgpu::PipelineLayout,
    key: PipelineKey,
) -> wgpu::RenderPipeline {
    let component = |b: Blend| wgpu::BlendComponent {
        src_factor: blend_factor(b.src),
        dst_factor: blend_factor(b.dst),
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
        label: Some("md3 props"),
        layout: Some(layout),
        vertex: wgpu::VertexState {
            module,
            entry_point: Some("vs_main"),
            compilation_options: Default::default(),
            buffers: &[Some(wgpu::VertexBufferLayout {
                array_stride: std::mem::size_of::<ModelVertex>() as u64,
                step_mode: wgpu::VertexStepMode::Vertex,
                attributes: &wgpu::vertex_attr_array![
                    0 => Float32x3,
                    1 => Float32x3,
                    2 => Float32x2,
                    3 => Float32x4
                ],
            })],
        },
        fragment: Some(wgpu::FragmentState {
            module,
            entry_point: Some(entry),
            compilation_options: Default::default(),
            targets: &[Some(wgpu::ColorTargetState {
                format,
                blend: key.blend.map(|b| wgpu::BlendState {
                    color: component(b),
                    alpha: component(b),
                }),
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
    })
}

pub(crate) fn model_cache_key(path: &str, skin: Option<&str>) -> String {
    match skin {
        Some(skin) => format!(
            "{}|{}",
            path.replace("\\", "/").to_ascii_lowercase(),
            skin.replace("\\", "/").to_ascii_lowercase()
        ),
        None => path.replace("\\", "/").to_ascii_lowercase(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::shader::ShaderLib;
    use qf_math::Mat3;

    #[test]
    fn extension_stripping() {
        assert_eq!(strip_extension("models/a/b.tga"), "models/a/b");
        assert_eq!(strip_extension("models/a.b/c"), "models/a.b/c");
        assert_eq!(strip_extension("models\\a.b\\c"), "models\\a.b\\c");
    }

    #[test]
    fn surface_look_distinguishes_lit_items_from_self_lit_glows() {
        let mut lib = ShaderLib::new();
        lib.parse_script(
            r#"
            models/items/health/mega/ball
            {
                {
                    map models/items/health/mega/ball3
                    blendfunc GL_ONE GL_ONE
                }
            }
            models/weapons/rlauncher/rlauncher
            {
                {
                    material models/weapons/rlauncher/rlauncher.tga
                    rgbgen entity
                }
            }
            models/objects/flag/flag_holo
            {
                {
                    map models/objects/flag/flag_holo.tga
                    blendFunc blend
                    alphaGen const 0.6
                    depthWrite
                }
            }
            "#,
            "test",
        );
        let health = surface_looks(
            &lib.resolve("models/items/health/mega/ball"),
            "models/items/health/mega/ball",
        );
        assert!(!health[0].lit);
        assert!(health[0].blend.is_some());
        let weapon = surface_looks(
            &lib.resolve("models/weapons/rlauncher/rlauncher"),
            "models/weapons/rlauncher/rlauncher",
        );
        assert!(weapon[0].lit);
        assert!(weapon[0].blend.is_none());
        let holo = surface_looks(
            &lib.resolve("models/objects/flag/flag_holo"),
            "models/objects/flag/flag_holo",
        );
        assert!(!holo[0].lit);
        assert!((holo[0].color[3] - 0.6).abs() < 1e-5);
    }

    #[test]
    fn tag_transform_rotates_flag_pole_upright() {
        let tag = Md3Tag {
            name: "tag_flag1".into(),
            origin: Vec3::new(0.0, 0.0, 24.0),
            axis: Mat3::from_rows(
                Vec3::new(0.0, 0.0, 1.0),
                Vec3::new(0.0, -1.0, 0.0),
                Vec3::new(1.0, 0.0, 0.0),
            ),
        };
        let p = tag_matrix(&tag).transform_point(Vec3::new(40.0, 0.0, 0.0));
        assert!((p.x).abs() < 1e-5 && (p.y).abs() < 1e-5);
    }
}
