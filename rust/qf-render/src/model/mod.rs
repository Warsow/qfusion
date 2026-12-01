//! Static md3 props (items, weapons, flags): render-only, driven by placements and time.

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

#[derive(Clone, Debug)]
pub struct DynamicProp {
    pub stable_id: u32,
    pub model: String,
    pub skin: Option<String>,
    pub attach_to_tag: Option<(String, &'static str)>,
    pub origin: Vec3,
    pub yaw_degrees: f32,
    pub animated: bool,
    pub visible: bool,
    pub light: GridLight,
}

impl DynamicProp {
    pub fn enemy(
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

/// A prop to draw: an md3 at a position.
#[derive(Clone, Debug)]
pub struct Prop {
    pub model: String,
    pub skin: Option<String>,
    /// Optional `(parent_model, tag_name)` attachment in parent model space.
    pub attach_to_tag: Option<(String, &'static str)>,
    /// Position of the entity in the map's entity lump (usize::MAX when not from a lump).
    pub entity: usize,
    pub origin: Vec3,
    pub yaw_degrees: f32,
    /// Items spin and bob; flags and indicators stand still.
    pub animated: bool,
    pub visible: bool,
    /// Baked light at the prop, from the map's light grid.
    pub light: GridLight,
}

#[cfg(test)]
impl Prop {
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

/// Samples baked light for a prop at `origin`, applying the legacy `RF_MINLIGHT` floor.
pub fn sample_prop_light(grid: &LightGrid, origin: Vec3) -> GridLight {
    crate::map::sample_prop_light(grid, origin)
}

/// Props from map-entity asset requirements registered in the simulation ECS.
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

    pub fn set_entity_visible(&mut self, entity: usize, visible: bool) {
        update_entity_visibility(&self.props, &mut self.visible, &[(entity, visible)]);
    }

    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        for &(entity, visible) in changes {
            self.set_entity_visible(entity, visible);
        }
    }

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

    pub fn draw_opaque(&self, pass: &mut wgpu::RenderPass<'_>) {
        profiling::scope!("render::models_draw_opaque");
        self.draw_layer(pass, false);
    }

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

fn update_entity_visibility(props: &[PlacedProp], visible: &mut [bool], changes: &[(usize, bool)]) {
    for (entity, show) in changes {
        for (index, placed) in props.iter().enumerate() {
            if placed.prop.entity == *entity {
                visible[index] = *show;
            }
        }
    }
}

fn sort_dynamic_props(props: &mut [DynamicProp]) {
    props.sort_by_key(|prop| prop.stable_id);
}

fn include_upload_range(first: &mut Option<usize>, last: &mut Option<usize>, index: usize) {
    *first = Some(first.map_or(index, |first| first.min(index)));
    *last = Some(last.map_or(index, |last| last.max(index)));
}

fn write_instance_uniform(
    bytes: &mut [u8],
    stride: usize,
    index: usize,
    placed: &PlacedProp,
    time: f32,
) {
    let uniform = prop_instance_uniform(placed, time);
    let start = index * stride;
    bytes[start..start + std::mem::size_of::<InstanceUniform>()]
        .copy_from_slice(bytemuck::bytes_of(&uniform));
}
fn prop_instance_uniform(placed: &PlacedProp, time: f32) -> InstanceUniform {
    let prop = &placed.prop;
    InstanceUniform {
        model: prop_matrix(prop, time) * placed.local,
        tint: [1.0; 4],
        light_dir: point4(prop.light.direction),
        ambient: point4(prop.light.ambient),
        diffuse: point4(prop.light.diffuse),
    }
}

fn prop_matrix(prop: &Prop, time: f32) -> Mat4 {
    let (yaw, bob) = if prop.animated {
        (
            prop.yaw_degrees + time * SPIN_DEG_PER_SEC,
            (time * BOB_HZ * std::f32::consts::TAU).sin() * BOB_AMPLITUDE,
        )
    } else {
        (prop.yaw_degrees, 0.0)
    };
    Mat4::from_translation_rotation_z(prop.origin + Vec3::Z * bob, yaw.to_radians())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn static_props_do_not_move() {
        let p = Prop::for_classname("team_ctf_alphaflag", [1.0, 2.0, 3.0], 90.0).unwrap();
        assert!(!p.animated);
        assert_eq!(prop_matrix(&p, 0.0), prop_matrix(&p, 5.0));
        let item = Prop::for_classname("item_armor_ra", [0.0; 3], 0.0).unwrap();
        assert!(item.animated);
        assert_ne!(prop_matrix(&item, 0.0), prop_matrix(&item, 1.0));
    }

    #[test]
    fn enemy_iqm_props_remain_fixed_and_authoritative_visibility_is_preserved() {
        let enemy = DynamicProp::enemy(
            4,
            qf_content::assets::paths::models::DEFAULT_PLAYER_MODEL.to_owned(),
            Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN.to_owned()),
            Vec3::new(100.0, 200.0, 24.0),
            135.0,
            true,
            GridLight::default(),
        );
        let prop = enemy.as_prop();
        assert_eq!(
            prop.skin.as_deref(),
            Some(qf_content::assets::paths::models::DEFAULT_PLAYER_SKIN)
        );
        assert!(prop.visible);
        assert_eq!(prop_matrix(&prop, 0.0), prop_matrix(&prop, 12.0));
        let mut hidden = enemy.clone();
        hidden.visible = false;
        assert!(!hidden.as_prop().visible);
    }

    #[test]
    fn dynamic_enemy_props_sort_by_stable_id() {
        let mut props = vec![
            DynamicProp::enemy(
                9,
                "models/enemy.iqm".into(),
                None,
                Vec3::ZERO,
                0.0,
                true,
                GridLight::default(),
            ),
            DynamicProp::enemy(
                2,
                "models/enemy.iqm".into(),
                None,
                Vec3::ZERO,
                0.0,
                true,
                GridLight::default(),
            ),
        ];
        sort_dynamic_props(&mut props);
        assert_eq!(
            props.iter().map(|p| p.stable_id).collect::<Vec<_>>(),
            vec![2, 9]
        );
    }

    #[test]
    fn dynamic_prop_matrix_and_attachment_placement() {
        let dynamic = DynamicProp {
            stable_id: 7,
            model: "models/dynamic.md3".into(),
            skin: None,
            attach_to_tag: Some(("models/parent.md3".into(), "tag_item")),
            origin: Vec3::new(10.0, 20.0, 30.0),
            yaw_degrees: 90.0,
            animated: false,
            visible: true,
            light: GridLight::default(),
        };
        let prop = dynamic.as_prop();
        let local = Mat4::from_translation(Vec3::new(2.0, 3.0, 4.0));
        let placed = PlacedProp {
            model: None,
            prop,
            local,
        };
        assert_eq!(placed.prop.attach_to_tag, dynamic.attach_to_tag);
        assert_eq!(placed.prop.origin, dynamic.origin);
        assert_eq!(
            prop_instance_uniform(&placed, 5.0).model,
            prop_matrix(&placed.prop, 0.0) * local
        );
    }

    #[test]
    fn entity_visibility_changes_update_all_matching_props() {
        let prop = |entity| PlacedProp {
            model: None,
            prop: Prop {
                model: "models/test.md3".into(),
                skin: None,
                attach_to_tag: None,
                entity,
                origin: Vec3::ZERO,
                yaw_degrees: 0.0,
                animated: false,
                visible: true,
                light: GridLight::default(),
            },
            local: Mat4::IDENTITY,
        };
        let props = [prop(2), prop(7), prop(2)];
        let mut visible = vec![true; props.len()];
        update_entity_visibility(&props, &mut visible, &[(2, false), (7, false)]);
        assert_eq!(visible, vec![false, false, false]);
        update_entity_visibility(&props, &mut visible, &[(2, true)]);
        assert_eq!(visible, vec![true, false, true]);
    }

    #[test]
    fn props_apply_minlight_and_expand_multipart_entities() {
        let requirements = [qf_sim::entities::EntityAssetRequirements {
            lump_index: 0,
            origin: Some(Vec3::new(10.0, 20.0, 30.0)),
            angles: Vec3::new(0.0, 45.0, 0.0),
            models: models_for_classname("item_quad"),
            visible: false,
        }];
        let dark_grid = LightGrid::parse(&[0u8; 8], [0.0; 3], [64.0; 3], None);
        let props = props_from_asset_requirements(&requirements, &dark_grid);
        assert_eq!(props.len(), 2);
        assert_eq!(props[0].entity, 0);
        assert_eq!(props[1].entity, 0);
        assert!(props.iter().all(|prop| !prop.visible));
        assert!(props[0].light.ambient.x >= MIN_ITEM_AMBIENT);
    }
}
