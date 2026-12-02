//! Skybox cubemap loading and pipeline construction.

use bytemuck::{Pod, Zeroable};
use qf_content::assets::AssetManager;
use qf_content::bsp::Bsp;
use qf_content::image::Rgba8Image;
use qf_content::map::flags;
use wgpu::util::DeviceExt;

/// Distance from the camera eye to each sky cubemap corner in world units.
///
/// Sky vertices are rebuilt around the current eye with each face corner scaled to this
/// radius.  The depth pass does not write depth, so the far distance does not need to
/// match the view-frustum far plane.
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

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable)]
pub(crate) struct SkyVertex {
    pub(crate) position: [f32; 3],
}

pub(crate) struct Sky {
    pub(crate) pipeline: wgpu::RenderPipeline,
    pub(crate) bind_group: wgpu::BindGroup,
    pub(crate) vertex_buf: wgpu::Buffer,
    pub(crate) index_buf: wgpu::Buffer,
}

pub(crate) fn load_cubemap_texture(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    content: &AssetManager,
    bsp: &Bsp,
) -> Option<wgpu::TextureView> {
    let far_box = (0..bsp.shaders.len()).find_map(|r| {
        let surface = &bsp.shaders[r];
        let shader = content.resolve_shader(&surface.name);
        if surface.surface_flags & flags::SURF_SKY as i32 == 0 && !shader.is_sky() {
            return None;
        }
        shader.sky.and_then(|p| p.far_box)
    })?;
    let faces = std::array::from_fn(|i| {
        let suffix = ["px", "nx", "py", "ny", "pz", "nz"][i];
        let name = format!("{far_box}_{suffix}");
        match content.mip_chain(&name) {
            Ok(mips) => mips[0].clone(),
            Err(error) => {
                tracing::warn!(texture = %name, error = ?error, "sky face unavailable; using checker");
                Rgba8Image::checker(64, 8)
            }
        }
    });
    Some(crate::upload::upload_cubemap(
        device, queue, &far_box, &faces,
    ))
}

pub(crate) fn create_sky(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    format: wgpu::TextureFormat,
    view_buf: &wgpu::Buffer,
    texture: wgpu::TextureView,
) -> Sky {
    let module = device.create_shader_module(wgpu::ShaderModuleDescriptor {
        label: Some("sky cubemap"),
        source: wgpu::ShaderSource::Wgsl(include_str!("sky.wgsl").into()),
    });
    let bind_layout = device.create_bind_group_layout(&wgpu::BindGroupLayoutDescriptor {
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
    let layout = device.create_pipeline_layout(&wgpu::PipelineLayoutDescriptor {
        label: Some("sky cubemap"),
        bind_group_layouts: &[Some(&bind_layout)],
        immediate_size: 0,
    });
    let pipeline = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
        label: Some("sky cubemap"),
        layout: Some(&layout),
        vertex: wgpu::VertexState {
            module: &module,
            entry_point: Some("vs_main"),
            compilation_options: Default::default(),
            buffers: &[Some(wgpu::VertexBufferLayout {
                array_stride: std::mem::size_of::<SkyVertex>() as u64,
                step_mode: wgpu::VertexStepMode::Vertex,
                attributes: &wgpu::vertex_attr_array![0 => Float32x3],
            })],
        },
        fragment: Some(wgpu::FragmentState {
            module: &module,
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
            format: super::DEPTH_FORMAT,
            depth_write_enabled: Some(false),
            depth_compare: Some(wgpu::CompareFunction::GreaterEqual),
            stencil: Default::default(),
            bias: Default::default(),
        }),
        multisample: Default::default(),
        multiview_mask: None,
        cache: None,
    });
    let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
        address_mode_u: wgpu::AddressMode::ClampToEdge,
        address_mode_v: wgpu::AddressMode::ClampToEdge,
        address_mode_w: wgpu::AddressMode::ClampToEdge,
        mag_filter: wgpu::FilterMode::Linear,
        min_filter: wgpu::FilterMode::Linear,
        mipmap_filter: wgpu::MipmapFilterMode::Linear,
        ..Default::default()
    });
    let bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
        label: Some("sky cubemap"),
        layout: &bind_layout,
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
                resource: wgpu::BindingResource::Sampler(&sampler),
            },
        ],
    });
    let vertex_buf = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("sky cubemap vertices"),
        size: (24 * std::mem::size_of::<SkyVertex>()) as u64,
        usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
        mapped_at_creation: false,
    });
    let index_buf = device.create_buffer_init(&wgpu::util::BufferInitDescriptor {
        label: Some("sky cubemap indices"),
        contents: bytemuck::cast_slice(
            &(0..6u32)
                .flat_map(|face| [0, 1, 2, 0, 2, 3].map(|i| face * 4 + i))
                .collect::<Vec<_>>(),
        ),
        usage: wgpu::BufferUsages::INDEX,
    });
    let _ = queue;
    Sky {
        pipeline,
        bind_group,
        vertex_buf,
        index_buf,
    }
}
