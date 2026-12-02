//! Static md3 props (items, weapons, flags): render-only, driven by placements and time.
//!
//! Props describe VFS model placements and baked light in world coordinates.  A
//! [`crate::model::ModelRenderer`] loads MD3/IQM surfaces lazily, caches textures and pipelines, and
//! writes model and lighting data to dynamic instance uniforms.  Static props are loaded
//! when the renderer is constructed; dynamic props can be replaced in order by stable
//! entity ID and become the extra instances following static props.
//!
//! Map entity positions, orientations, and attachment tag matrices remain in world units.
//! Animated props spin 90 degrees per second and bob vertically by 3 units at 0.5 Hz.
//! Drawing is split into opaque and blended passes, and entity visibility can be changed
//! without rebuilding model resources.

pub mod mesh;
use mesh::{
    InstanceUniform, Model, PipelineKey, ViewUniform, build_iqm_surfaces, build_surfaces,
    model_cache_key,
};
pub use mesh::{strip_extension, surface_looks, tag_matrix};

use crate::seams::{DynamicLight, PackedDynamicLights, pack_dynamic_lights};
use crate::upload;
use crate::world::Content;
#[cfg(test)]
use qf_content::assets::entity_models::models_for_classname;
use qf_content::assets::{AssetKind, AssetReference, StaticModel};
use qf_content::bsp::lightgrid::{GridLight, LightGrid};
use qf_math::{Mat4, Vec3, Vec4};
use std::collections::HashMap;

const SPIN_DEG_PER_SEC: f32 = 90.0;
const BOB_AMPLITUDE: f32 = 3.0;
const BOB_HZ: f32 = 0.5;
#[cfg(test)]
const MIN_ITEM_AMBIENT: f32 = 0.1;

/// A render-only model instance associated with a mutable or entity-driven prop.
///
/// `stable_id` controls deterministic sorting before dynamic instances are placed.
/// `model` and optional `skin` are VFS paths, `origin` is world space, and `yaw_degrees`
/// is a positive-Z rotation in degrees.  Attachment tags are resolved when the
/// instance is placed.
#[derive(Clone, Debug)]
pub struct DynamicProp {
    /// Stable sorting key used when replacing the dynamic-prop list.
    pub stable_id: u32,
    /// VFS path of the MD3/IQM static model.
    pub model: String,
    /// Optional skin path passed to static-model loading.
    pub skin: Option<String>,
    /// Optional `(parent model, tag name)` attachment in parent-model frame.
    pub attach_to_tag: Option<(String, &'static str)>,
    /// World-space prop origin.
    pub origin: Vec3,
    /// Initial yaw around positive Z in degrees.
    pub yaw_degrees: f32,
    /// Whether the prop uses the shared item spin/bob transform.
    pub animated: bool,
    /// Initial or current draw visibility.
    pub visible: bool,
    /// Baked and/or sampled light used by the model instance.
    pub light: GridLight,
}

impl DynamicProp {
    /// Constructs a non-attached, non-animated player model instance.
    ///
    /// Player props do not spin or bob. Attachments can be represented through
    /// [`Prop::attach_to_tag`] but this convenience constructor intentionally leaves
    /// attachment unset.
    pub fn player(
        stable_id: u32,
        model: String,
        skin: Option<String>,
        origin: Vec3,
        yaw_degrees: f32,
        visible: bool,
        light: GridLight,
    ) -> Self {
        Self {
            stable_id,
            model,
            skin,
            attach_to_tag: None,
            origin,
            yaw_degrees,
            animated: false,
            visible,
            light,
        }
    }

    fn as_prop(&self) -> Prop {
        Prop {
            model: self.model.clone(),
            skin: self.skin.clone(),
            attach_to_tag: self.attach_to_tag.clone(),
            entity: usize::MAX,
            origin: self.origin,
            yaw_degrees: self.yaw_degrees,
            animated: self.animated,
            visible: self.visible,
            light: self.light,
        }
    }
}

/// A static or dynamic MD3/IQM prop placement.
///
/// `entity` identifies a simulation entity lump for visibility changes; `usize::MAX`
/// denotes a prop not backed by an entity.  `origin` is world space and `yaw_degrees`
/// is around positive Z.  Animated placements use shared item spin/bob behavior.
#[derive(Clone, Debug)]
pub struct Prop {
    /// VFS path of the MD3/IQM static model.
    pub model: String,
    /// Optional skin path.
    pub skin: Option<String>,
    /// Optional `(parent_model, tag_name)` attachment in parent model space.
    pub attach_to_tag: Option<(String, &'static str)>,
    /// Position of the entity in the map's entity lump (usize::MAX when not from a lump).
    pub entity: usize,
    /// World-space origin used as the translation of the model.
    pub origin: Vec3,
    /// Initial yaw around positive Z in degrees.
    pub yaw_degrees: f32,
    /// Items spin and bob; flags and indicators stand still.
    pub animated: bool,
    /// Whether this prop is currently emitted in the opaque or blended draw pass.
    pub visible: bool,
    /// Baked light at the prop, from the map's light grid.
    pub light: GridLight,
}

#[cfg(test)]
impl Prop {
    /// Constructs a test-only prop from a registered entity classname.
    ///
    /// The returned prop uses the model from `models_for_classname`, zero skin, an optional
    /// attachment tag, and default light.  It is not available in
    /// normal library builds.
    pub fn for_classname(classname: &str, origin: [f32; 3], yaw_degrees: f32) -> Option<Self> {
        let wm = models_for_classname(classname).into_iter().next()?;
        Some(Self {
            model: wm.model,
            skin: None,
            attach_to_tag: wm.attach_to_tag,
            entity: usize::MAX,
            origin: Vec3::from_array(origin),
            yaw_degrees,
            animated: wm.animated,
            visible: true,
            light: GridLight::default(),
        })
    }
}

/// Samples baked light for a prop at a world-space `origin`.
///
/// The implementation delegates to the map renderer and applies the legacy
/// `RF_MINLIGHT` floor used for placed entities.
pub fn sample_prop_light(grid: &LightGrid, origin: Vec3) -> GridLight {
    crate::map::sample_prop_light(grid, origin)
}

/// Converts map-entity asset requirements into render props.
///
/// Requirements without an origin are skipped.  Every declared model attachment in a
/// requirement is emitted with the requirement's lump index, angle (yaw), visibility,
/// and a light-grid sample.  The result is suitable for [`crate::model::ModelRenderer::new`].
pub fn props_from_asset_requirements(
    requirements: &[qf_sim::entities::EntityAssetRequirements],
    grid: &LightGrid,
) -> Vec<Prop> {
    let mut out = Vec::new();
    for requirement in requirements {
        let Some(origin) = requirement.origin else {
            continue;
        };
        let light = sample_prop_light(grid, origin);
        for model in &requirement.models {
            out.push(Prop {
                model: model.model.clone(),
                skin: None,
                attach_to_tag: model.attach_to_tag.clone(),
                entity: requirement.lump_index,
                origin,
                yaw_degrees: requirement.angles.y,
                animated: model.animated,
                visible: requirement.visible,
                light,
            });
        }
    }
    out
}

fn point4(v: Vec3) -> Vec4 {
    Vec4::from_vec3(v, 0.0)
}

struct PlacedProp {
    model: Option<usize>,
    prop: Prop,
    local: Mat4,
}

/// GPU renderer for static, entity, attached, and dynamic MD3/IQM props.
///
/// The renderer owns model/pipeline caches, view and instance uniform buffers, textures,
/// and sampler state.  Static props occupy instance slots first; dynamic props follow
/// and are replaced by [`crate::model::ModelRenderer::set_dynamic_props`].  Visibility changes only
/// affect draw filtering and do not require buffer rebuilding.
///
/// Call [`crate::model::ModelRenderer::prepare`] after updating the view/time/dynamic lights and before
/// issuing [`crate::model::ModelRenderer::draw_opaque`] or
/// [`crate::model::ModelRenderer::draw_blended`].  The pass
/// must use [`crate::world::DEPTH_FORMAT`] and the color format supplied to
/// [`crate::model::ModelRenderer::new`].
pub struct ModelRenderer {
    module: wgpu::ShaderModule,
    layout: wgpu::PipelineLayout,
    texture_bgl: wgpu::BindGroupLayout,
    instance_bgl: wgpu::BindGroupLayout,
    sampler: wgpu::Sampler,
    format: wgpu::TextureFormat,
    textures: HashMap<String, wgpu::TextureView>,
    model_ids: HashMap<String, Option<usize>>,
    pipelines: Vec<(PipelineKey, wgpu::RenderPipeline)>,
    view_buf: wgpu::Buffer,
    view_bg: wgpu::BindGroup,
    instance_buf: wgpu::Buffer,
    instance_bg: wgpu::BindGroup,
    instance_stride: u64,
    models: Vec<Model>,
    props: Vec<PlacedProp>,
    dynamic_props: Vec<PlacedProp>,
    visible: Vec<bool>,
    instance_capacity: usize,
    instance_bytes: Vec<u8>,
    animated_indices: Vec<usize>,
    dynamic_dirty: bool,
    last_view_mvp: Option<Mat4>,
    last_view_lights: Option<(PackedDynamicLights, u32)>,
}

impl ModelRenderer {
    /// Builds the prop renderer, loading all static placements and their first-frame data.
    ///
    /// `format` is the render-target color format.  `content` resolves models, skins,
    /// textures, and shaders.  Static `props` determine initial instance count and visibility.
    /// Missing models print a loader error and leave the corresponding prop non-drawable;
    /// missing textures are replaced with checker images by the surface builder.
    ///
    /// The instance buffer capacity starts at `props.len().max(1)` and grows to the next
    /// power of two when dynamic props require more slots.
    pub fn new(
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        format: wgpu::TextureFormat,
        content: &Content,
        props: Vec<Prop>,
    ) -> Self {
        profiling::scope!("render::models_new");
        let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
            label: Some("md3 props"),
            source: wgpu::ShaderSource::Wgsl(include_str!("model.wgsl").into()),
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
        let view_bgl = uniform_bgl(false, "md3 view");
        let instance_bgl = uniform_bgl(true, "md3 instance");
        let texture_bgl = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
            label: Some("md3 texture"),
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
            label: Some("md3 props"),
            bind_group_layouts: &[Some(&view_bgl), Some(&instance_bgl), Some(&texture_bgl)],
            immediate_size: 0,
        });
        let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
            address_mode_u: wgpu::AddressMode::Repeat,
            address_mode_v: wgpu::AddressMode::Repeat,
            mag_filter: wgpu::FilterMode::Linear,
            min_filter: wgpu::FilterMode::Linear,
            mipmap_filter: wgpu::MipmapFilterMode::Linear,
            anisotropy_clamp: 8,
            ..Default::default()
        });
        let view_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("md3 view"),
            size: std::mem::size_of::<ViewUniform>() as u64,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let view_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("md3 view"),
            layout: &view_bgl,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: view_buf.as_entire_binding(),
            }],
        });
        let instance_stride = u64::from(device.limits().min_uniform_buffer_offset_alignment)
            .max(std::mem::size_of::<InstanceUniform>() as u64);
        let instance_capacity = props.len().max(1);
        let instance_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("md3 instances"),
            size: instance_stride * instance_capacity as u64,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let instance_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("md3 instance"),
            layout: &instance_bgl,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding {
                    buffer: &instance_buf,
                    offset: 0,
                    size: wgpu::BufferSize::new(std::mem::size_of::<InstanceUniform>() as u64),
                }),
            }],
        });

        let mut renderer = Self {
            module,
            layout,
            texture_bgl,
            instance_bgl,
            sampler,
            format,
            textures: HashMap::new(),
            model_ids: HashMap::new(),
            pipelines: Vec::new(),
            view_buf,
            view_bg,
            instance_buf,
            instance_bg,
            instance_stride,
            models: Vec::new(),
            props: Vec::with_capacity(props.len()),
            dynamic_props: Vec::new(),
            visible: props.iter().map(|prop| prop.visible).collect(),
            instance_capacity,
            instance_bytes: vec![0; instance_capacity * instance_stride as usize],
            animated_indices: Vec::new(),
            dynamic_dirty: false,
            last_view_mvp: None,
            last_view_lights: None,
        };
        for prop in props {
            let placed = renderer.place_prop(device, queue, content, prop);
            if placed.prop.animated {
                renderer.animated_indices.push(renderer.props.len());
            }
            renderer.props.push(placed);
        }
        for (index, placed) in renderer.props.iter().enumerate() {
            write_instance_uniform(
                &mut renderer.instance_bytes,
                renderer.instance_stride as usize,
                index,
                placed,
                0.0,
            );
        }
        queue.write_buffer(&renderer.instance_buf, 0, &renderer.instance_bytes);
        renderer
    }

    /// Preloads registered MD3/IQM model assets into this renderer's model cache.
    ///
    /// Only assets with `AssetKind::Model` are considered.  Already cached paths are
    /// reused, and unreadable assets are recorded with the same loader fallback behavior
    /// as [`crate::model::ModelRenderer::new`].  This method creates GPU resources and should be called
    /// with the renderer's owning device and queue.
    pub fn preload_models(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        assets: &[AssetReference],
    ) {
        for asset in assets {
            if asset.kind == AssetKind::Model {
                self.ensure_model(device, queue, content, &asset.path, None);
            }
        }
    }

    fn ensure_model(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        path: &str,
        skin: Option<&str>,
    ) -> Option<usize> {
        let key = model_cache_key(path, skin);
        if let Some(&cached) = self.model_ids.get(&key) {
            return cached;
        }
        let built = match content.static_model(path, skin) {
            Ok(model) => {
                let mut surfaces = Vec::new();
                match model.as_ref() {
                    StaticModel::Md3(parsed) => {
                        for surface in &parsed.surfaces {
                            build_surfaces(
                                device,
                                queue,
                                self.format,
                                &self.module,
                                &self.layout,
                                &self.texture_bgl,
                                &self.sampler,
                                content,
                                &mut self.textures,
                                &mut self.pipelines,
                                surface,
                                &mut surfaces,
                            );
                        }
                    }
                    StaticModel::Iqm(parsed) => {
                        for surface in &parsed.surfaces {
                            build_iqm_surfaces(
                                device,
                                queue,
                                self.format,
                                &self.module,
                                &self.layout,
                                &self.texture_bgl,
                                &self.sampler,
                                content,
                                &mut self.textures,
                                &mut self.pipelines,
                                surface,
                                &mut surfaces,
                            );
                        }
                    }
                }
                self.models.push(Model { surfaces });
                Some(self.models.len() - 1)
            }
            Err(error) => {
                eprintln!("model: '{path}' unreadable ({error})");
                None
            }
        };
        self.model_ids.insert(key, built);
        built
    }

    fn place_prop(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        prop: Prop,
    ) -> PlacedProp {
        let model = self.ensure_model(device, queue, content, &prop.model, prop.skin.as_deref());
        let local = prop
            .attach_to_tag
            .as_ref()
            .and_then(|(parent, tag_name)| {
                content
                    .static_model(parent, None)
                    .ok()
                    .and_then(|model| match model.as_ref() {
                        StaticModel::Md3(model) => model.tag(0, tag_name).map(tag_matrix),
                        StaticModel::Iqm(_) => None,
                    })
            })
            .unwrap_or(Mat4::IDENTITY);
        PlacedProp { model, prop, local }
    }

    /// Replaces the dynamic-prop list and marks instance data dirty.
    ///
    /// Dynamic props are sorted by `stable_id` for deterministic placement, resolved
    /// against `content`, and appended after static props in the instance buffer.
    /// Existing static props and visibility entries are unchanged.  A call can increase
    /// instance capacity but does not upload data until [`crate::model::ModelRenderer::prepare`].
    pub fn set_dynamic_props(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        content: &Content,
        dynamic: &[DynamicProp],
    ) {
        let mut sorted = dynamic.to_vec();
        sort_dynamic_props(&mut sorted);
        let placed = sorted
            .iter()
            .map(|dynamic| self.place_prop(device, queue, content, dynamic.as_prop()))
            .collect();
        self.replace_dynamic_props(device, queue, placed);
    }

    fn replace_dynamic_props(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        placed: Vec<PlacedProp>,
    ) {
        let required = self.props.len() + placed.len();
        self.ensure_instance_capacity(device, queue, required);
        self.dynamic_props = placed;
        self.dynamic_dirty = true;
    }

    fn ensure_instance_capacity(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        required: usize,
    ) {
        if required <= self.instance_capacity {
            return;
        }
        let capacity = required.max(1).next_power_of_two();
        let instance_buf = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("md3 instances"),
            size: self.instance_stride * capacity as u64,
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let instance_bg = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("md3 instance"),
            layout: &self.instance_bgl,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding {
                    buffer: &instance_buf,
                    offset: 0,
                    size: wgpu::BufferSize::new(std::mem::size_of::<InstanceUniform>() as u64),
                }),
            }],
        });
        self.instance_bytes
            .resize(capacity * self.instance_stride as usize, 0);
        queue.write_buffer(&instance_buf, 0, &self.instance_bytes);
        self.instance_buf = instance_buf;
        self.instance_bg = instance_bg;
        self.instance_capacity = capacity;
    }

    /// Sets visibility for every static prop whose lump `entity` matches `entity`.
    ///
    /// Dynamic props are not matched because their placement entity is
    /// `usize::MAX` and they are controlled by their own `visible` field.
    pub fn set_entity_visible(&mut self, entity: usize, visible: bool) {
        update_entity_visibility(&self.props, &mut self.visible, &[(entity, visible)]);
    }

    /// Applies multiple `(entity, visible)` visibility changes in order.
    ///
    /// Each change updates all matching static props.  The method is a convenience
    /// wrapper around [`crate::model::ModelRenderer::set_entity_visible`] and has no GPU upload side effect.
    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        for &(entity, visible) in changes {
            self.set_entity_visible(entity, visible);
        }
    }

    /// Uploads one frame of view, instance, and dynamic-light data.
    ///
    /// `mvp` is the world-to-clip matrix, `eye` is the world-space camera position,
    /// `time` is used for animated spin/bob transforms, and `dynamic_lights` are packed
    /// into the view uniform.  The method uploads with `belt`/`encoder` and does not begin
    /// or submit a render pass.  Only changed view/lights and the bounded animated/dynamic
    /// instance range are written.
    pub fn prepare(
        &mut self,
        belt: &mut wgpu::util::StagingBelt,
        encoder: &mut wgpu::CommandEncoder,
        mvp: Mat4,
        eye: [f32; 3],
        time: f32,
        dynamic_lights: &[DynamicLight],
    ) {
        profiling::scope!("render::models_prepare");
        let (lights, light_count) = pack_dynamic_lights(dynamic_lights);
        if self.last_view_mvp != Some(mvp) || self.last_view_lights != Some((lights, light_count)) {
            upload::write_buffer(
                belt,
                encoder,
                &self.view_buf,
                0,
                bytemuck::bytes_of(&ViewUniform {
                    mvp,
                    eye: [eye[0], eye[1], eye[2], 0.0],
                    light_count: [light_count as f32, 0.0, 0.0, 0.0],
                    lights,
                }),
            );
            self.last_view_mvp = Some(mvp);
            self.last_view_lights = Some((lights, light_count));
        }

        let stride = self.instance_stride as usize;
        let mut first = None;
        let mut last = None;
        for &index in &self.animated_indices {
            write_instance_uniform(
                &mut self.instance_bytes,
                stride,
                index,
                &self.props[index],
                time,
            );
            include_upload_range(&mut first, &mut last, index);
        }
        let update_dynamic =
            self.dynamic_dirty || self.dynamic_props.iter().any(|placed| placed.prop.animated);
        if update_dynamic {
            let static_count = self.props.len();
            for (dynamic_index, placed) in self.dynamic_props.iter().enumerate() {
                let index = static_count + dynamic_index;
                write_instance_uniform(&mut self.instance_bytes, stride, index, placed, time);
                include_upload_range(&mut first, &mut last, index);
            }
        }
        if let (Some(first), Some(last)) = (first, last) {
            let start = first * stride;
            let end = last * stride + std::mem::size_of::<InstanceUniform>();
            upload::write_buffer(
                belt,
                encoder,
                &self.instance_buf,
                start as u64,
                &self.instance_bytes[start..end],
            );
        }
        self.dynamic_dirty = false;
    }

    /// Draws visible opaque static and dynamic props.
    ///
    /// Call after [`crate::model::ModelRenderer::prepare`] inside a compatible reversed-Z render pass.
    /// Surfaces using alpha or explicit blending are left for
    /// [`crate::model::ModelRenderer::draw_blended`].
    pub fn draw_opaque(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::models_draw_opaque");
        self.draw_layer(pass, false);
    }

    /// Draws visible blended/alpha static and dynamic prop surfaces.
    ///
    /// Call after the opaque pass.  The pass must use the view and instance bind layouts
    /// built by [`crate::model::ModelRenderer::new`] and a compatible color/depth target.
    pub fn draw_blended(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::models_draw_blended");
        self.draw_layer(pass, true);
    }

    fn draw_layer(&self, pass: &mut wgpu::RenderPass<'_>, blended: bool) {
        pass.set_bind_group(0, &self.view_bg, &[]);
        let mut last_pipeline = None;
        for (index, placed) in self.props.iter().enumerate() {
            if self.visible[index] {
                self.draw_prop(pass, index, placed, blended, &mut last_pipeline);
            }
        }
        let static_count = self.props.len();
        for (dynamic_index, placed) in self.dynamic_props.iter().enumerate() {
            if !placed.prop.visible {
                continue;
            }
            self.draw_prop(
                pass,
                static_count + dynamic_index,
                placed,
                blended,
                &mut last_pipeline,
            );
        }
    }

    fn draw_prop(
        &self,
        pass: &mut wgpu::RenderPass<'_>,
        index: usize,
        placed: &PlacedProp,
        blended: bool,
        last_pipeline: &mut Option<usize>,
    ) {
        let Some(model) = placed.model.map(|model| &self.models[model]) else {
            return;
        };
        let offset = (index as u64 * self.instance_stride) as u32;
        pass.set_bind_group(1, &self.instance_bg, &[offset]);
        for surface in model
            .surfaces
            .iter()
            .filter(|surface| surface.blended == blended)
        {
            if *last_pipeline != Some(surface.pipeline) {
                pass.set_pipeline(&self.pipelines[surface.pipeline].1);
                *last_pipeline = Some(surface.pipeline);
            }
            pass.set_bind_group(2, &surface.texture_bg, &[]);
            pass.set_vertex_buffer(0, surface.vertex_buf.slice(..));
            pass.set_index_buffer(surface.index_buf.slice(..), wgpu::IndexFormat::Uint32);
            pass.draw_indexed(0..surface.index_count, 0, 0..1);
        }
    }
}

mod helpers;
use helpers::{
    include_upload_range, sort_dynamic_props, update_entity_visibility, write_instance_uniform,
};

#[cfg(test)]
mod tests;
