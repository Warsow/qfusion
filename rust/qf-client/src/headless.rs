//! Offscreen rendering of the world to a PNG (`--screenshot`), without a window.

use std::path::Path;

use qf_content::bsp::{Bsp, WorldMesh};
use qf_sim::combat::Projectile;
use qf_sim::entities::{Gametype, MapEntities};

use crate::fx::Fx;
use crate::fx_render::FxRenderer;
#[cfg(feature = "profile")]
use crate::gpu_profile::GpuProfiler;
use crate::model_render::{ModelRenderer, props_from_asset_requirements};
#[cfg(test)]
use crate::render::begin_world_pass;
use crate::render::{begin_world_pass_with_timestamps, create_depth_view, view_projection};
use crate::world::{Content, WorldRenderer};

const FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Rgba8Unorm;

pub struct ScreenshotWorld {
    pub mover_poses: Vec<qf_sim::entities::MoverPose>,
    pub entity_assets: Vec<qf_sim::entities::EntityAssetRequirements>,
    pub static_assets: std::sync::Arc<[qf_content::assets::AssetReference]>,
}
#[allow(clippy::too_many_arguments)]
pub(crate) fn render_hud_offscreen(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    format: wgpu::TextureFormat,
    uploads: &mut wgpu::util::StagingBelt,
    encoder: &mut wgpu::CommandEncoder,
    color: &wgpu::TextureView,
    models: &mut crate::hud_model_pass::HudModelPass,
    hud: &mut crate::render::HudPass,
    canvas: &crate::hud::Canvas,
    size: [f32; 2],
    time: f32,
) {
    models.render_onto(device, queue, encoder, color, canvas);
    hud.render_onto(
        device, queue, format, uploads, encoder, color, canvas, size, time,
    );
}

#[allow(clippy::too_many_arguments)]
pub fn screenshot(
    path: &Path,
    content: &Content,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    size: (u32, u32),
    fov_x: f32,
    freeplay: bool,
) -> Result<(), Box<dyn std::error::Error>> {
    profiling::scope!("render::screenshot");
    screenshot_scene_inner(
        path,
        content,
        bsp,
        mesh,
        eye,
        view_angles,
        size,
        fov_x,
        0.0,
        &[],
        &Fx::default(),
        if freeplay {
            Gametype::free_for_all()
        } else {
            Gametype::bomb()
        },
        None,
        None,
    )
}

#[allow(clippy::too_many_arguments)]
pub fn screenshot_with_hud(
    path: &Path,
    content: std::sync::Arc<Content>,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    size: (u32, u32),
    fov_x: f32,
    world: ScreenshotWorld,
    program: qf_content::hud::HudProgram,
    env: crate::hud_runtime::HudEnv,
) -> Result<(), Box<dyn std::error::Error>> {
    screenshot_scene_inner(
        path,
        &content,
        bsp,
        mesh,
        eye,
        view_angles,
        size,
        fov_x,
        0.0,
        &[],
        &Fx::default(),
        Gametype::bomb(),
        Some(world),
        Some((content.clone(), program, env)),
    )
}
#[allow(clippy::too_many_arguments)]
fn screenshot_scene_inner(
    path: &Path,
    content: &Content,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    (width, height): (u32, u32),
    fov_x: f32,
    time: f32,
    projectiles: &[Projectile],
    fx: &Fx,
    gametype: Gametype,
    sim_snapshot: Option<ScreenshotWorld>,
    hud_content: Option<(
        std::sync::Arc<crate::world::Content>,
        qf_content::hud::HudProgram,
        crate::hud_runtime::HudEnv,
    )>,
) -> Result<(), Box<dyn std::error::Error>> {
    let mut adapter = None;
    let mut last_backend_error = String::new();
    for backends in crate::upload::backend_attempts() {
        let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
        descriptor.backends = backends;
        let instance = wgpu::Instance::new(descriptor);
        match pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions::default()))
        {
            Ok(selected) => {
                adapter = Some(selected);
                break;
            }
            Err(error) => last_backend_error = error.to_string(),
        }
    }
    let adapter = adapter.ok_or_else(|| {
        format!("no wgpu adapter available (last backend error: {last_backend_error})")
    })?;
    let timestamp_features = if cfg!(feature = "profile") {
        adapter.features() & wgpu::Features::TIMESTAMP_QUERY
    } else {
        wgpu::Features::empty()
    };
    let (device, queue) = pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor {
        required_features: timestamp_features,
        ..Default::default()
    }))?;
    #[cfg(feature = "profile")]
    let mut gpu_profile = GpuProfiler::new(&device, &queue, timestamp_features);

    let (mover_poses, entity_assets, static_assets) = match sim_snapshot {
        Some(snapshot) => (
            snapshot.mover_poses,
            snapshot.entity_assets,
            snapshot.static_assets,
        ),
        None => {
            let map_entities =
                MapEntities::spawn_for_gametype(&bsp.parsed_entities, bsp, &gametype);
            (
                map_entities.mover_poses(),
                map_entities.entity_asset_requirements(),
                map_entities.static_asset_references().unwrap(),
            )
        }
    };
    let mut submodels = Vec::new();
    for pose in &mover_poses {
        if submodels.iter().all(|(m, _)| *m != pose.model)
            && let Ok(sub_mesh) = bsp.model_mesh(pose.model)
        {
            submodels.push((pose.model, sub_mesh));
        }
    }
    let (mut world, mut models, mut fx_renderer) =
        crate::upload::with_texture_upload_batch(&device, &queue, || {
            let world =
                WorldRenderer::new(&device, &queue, FORMAT, content, bsp, mesh, &submodels)?;
            let models = ModelRenderer::new(
                &device,
                &queue,
                FORMAT,
                content,
                props_from_asset_requirements(&entity_assets, &bsp.lightgrid),
            );
            let fx_renderer = FxRenderer::new(&device, &queue, FORMAT, content, &static_assets);
            Ok::<_, Box<dyn std::error::Error>>((world, models, fx_renderer))
        })?;
    let target = device.create_texture(&wgpu::TextureDescriptor {
        label: Some("screenshot"),
        size: wgpu::Extent3d {
            width,
            height,
            depth_or_array_layers: 1,
        },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format: FORMAT,
        usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
        view_formats: &[],
    });
    let view = target.create_view(&Default::default());
    let depth = create_depth_view(&device, width, height);
    let mvp = view_projection(eye, view_angles, width as f32 / height as f32, fov_x);
    let mut uploads = crate::upload::create_staging_belt(&device);
    let mut encoder = device.create_command_encoder(&Default::default());
    world.prepare(&mut uploads, &mut encoder, mvp, eye, time, &mover_poses);
    models.prepare(&mut uploads, &mut encoder, mvp, eye, time);
    fx_renderer.prepare(
        &device,
        &mut uploads,
        &mut encoder,
        mvp,
        eye,
        view_angles,
        time,
        projectiles,
        fx,
    );

    let row_bytes = width * 4;
    let padded = row_bytes.next_multiple_of(wgpu::COPY_BYTES_PER_ROW_ALIGNMENT);
    let readback = device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("screenshot readback"),
        size: u64::from(padded * height),
        usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
        mapped_at_creation: false,
    });
    #[cfg(feature = "profile")]
    let gpu_slot = gpu_profile
        .as_mut()
        .and_then(|profile| profile.begin_frame(&device));
    {
        #[cfg(feature = "profile")]
        let timestamps = gpu_slot.and_then(|slot| {
            gpu_profile
                .as_ref()
                .map(|profile| profile.world_timestamps(slot))
        });
        #[cfg(not(feature = "profile"))]
        let timestamps = None;
        let mut pass = begin_world_pass_with_timestamps(&mut encoder, &view, &depth, timestamps);
        world.draw_opaque(&mut pass);
        models.draw_opaque(&mut pass);
        world.draw_translucent(&mut pass);
        models.draw_blended(&mut pass);
        fx_renderer.draw(&mut pass);
    }
    if let Some((hud_content, program, env)) = hud_content {
        let mut canvas = crate::hud::Canvas::default();
        crate::hud_runtime::HudExecutor::execute_program(&program, &env, &mut canvas);
        let mut hud_models =
            crate::hud_model_pass::HudModelPass::new(&device, FORMAT, hud_content.clone());
        let mut hud = crate::render::HudPass::new(&device, &queue, FORMAT, hud_content);
        render_hud_offscreen(
            &device,
            &queue,
            FORMAT,
            &mut uploads,
            &mut encoder,
            &view,
            &mut hud_models,
            &mut hud,
            &canvas,
            [width as f32, height as f32],
            time,
        );
    }
    encoder.copy_texture_to_buffer(
        target.as_image_copy(),
        wgpu::TexelCopyBufferInfo {
            buffer: &readback,
            layout: wgpu::TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(padded),
                rows_per_image: Some(height),
            },
        },
        wgpu::Extent3d {
            width,
            height,
            depth_or_array_layers: 1,
        },
    );
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &gpu_profile
    {
        profile.resolve_and_copy(&mut encoder, slot);
    }
    uploads.finish_and_recall_on_submit(&encoder);
    queue.submit([encoder.finish()]);
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &gpu_profile
    {
        profile.map_after_submit(slot);
    }

    let slice = readback.slice(..);
    slice.map_async(wgpu::MapMode::Read, |r| r.expect("map screenshot buffer"));
    device.poll(wgpu::PollType::wait_indefinitely())?;
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &mut gpu_profile
    {
        profile.wait_for_slot(&device, slot);
    }
    let mapped = slice.get_mapped_range()?;
    let mut pixels = Vec::with_capacity((row_bytes * height) as usize);
    for row in mapped.chunks(padded as usize).take(height as usize) {
        pixels.extend_from_slice(&row[..row_bytes as usize]);
    }
    drop(mapped);
    image::save_buffer(path, &pixels, width, height, image::ColorType::Rgba8)?;
    profiling::finish_frame!();
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::assets::AssetManager;
    use qf_math::Vec3;
    use qf_sim::combat::{WeaponEvent, WeaponId};
    use std::path::PathBuf;

    #[test]
    fn renders_projectiles_beams_and_impact_sprites_offscreen() {
        let dir: PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            eprintln!("skipped: {} not found", dir.display());
            return;
        }
        let mut content = AssetManager::new();
        content.mount_pk3_dir(&dir).unwrap();
        content.load_shaders();

        let mut selected_device = None;
        for backends in crate::upload::backend_attempts() {
            let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
            descriptor.backends = backends;
            let instance = wgpu::Instance::new(descriptor);
            if let Ok(adapter) = pollster::block_on(
                instance.request_adapter(&wgpu::RequestAdapterOptions::default()),
            ) && let Ok(device) =
                pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor::default()))
            {
                selected_device = Some(device);
                break;
            }
        }
        let Some((device, queue)) = selected_device else {
            eprintln!("skipped: no wgpu adapter available");
            return;
        };

        let (width, height) = (320u32, 180u32);
        let eye = [0.0, 0.0, 0.0];
        let angles = [0.0, 0.0, 0.0];
        let mut fx_renderer = FxRenderer::new(
            &device,
            &queue,
            FORMAT,
            &content,
            &qf_content::assets::stock_asset_references(),
        );

        let projectiles = vec![
            Projectile {
                id: 1,
                owner: 1,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(160.0, 50.0, 10.0),
                velocity: Vec3::new(900.0, -200.0, 0.0),
                age_ms: 250,
            },
            Projectile {
                id: 2,
                owner: 1,
                weapon: WeaponId::GrenadeLauncher,
                origin: Vec3::new(150.0, 20.0, 10.0),
                velocity: Vec3::new(700.0, -100.0, 0.0),
                age_ms: 300,
            },
            Projectile {
                id: 3,
                owner: 1,
                weapon: WeaponId::Plasmagun,
                origin: Vec3::new(150.0, -15.0, 10.0),
                velocity: Vec3::new(1200.0, 0.0, 0.0),
                age_ms: 200,
            },
            Projectile {
                id: 4,
                owner: 1,
                weapon: WeaponId::Gunblade,
                origin: Vec3::new(150.0, -45.0, 10.0),
                velocity: Vec3::new(1200.0, 0.0, 0.0),
                age_ms: 200,
            },
            Projectile {
                id: 5,
                owner: 1,
                weapon: WeaponId::Shockwave,
                origin: Vec3::new(160.0, 0.0, -20.0),
                velocity: Vec3::new(775.0, 0.0, 0.0),
                age_ms: 250,
            },
        ];

        let mut fx = Fx::default();
        fx.update(
            0.12,
            &[
                WeaponEvent::Tracer {
                    player: 0,
                    weapon: WeaponId::Electrobolt,
                    from: Vec3::ZERO,
                    to: Vec3::new(400.0, 40.0, -10.0),
                },
                WeaponEvent::Tracer {
                    player: 0,
                    weapon: WeaponId::Instagun,
                    from: Vec3::ZERO,
                    to: Vec3::new(400.0, -40.0, -10.0),
                },
                WeaponEvent::Impact {
                    weapon: WeaponId::RocketLauncher,
                    origin: Vec3::new(260.0, 0.0, 0.0),
                    normal: -Vec3::X,
                    victim: None,
                },
                WeaponEvent::Impact {
                    weapon: WeaponId::Instagun,
                    origin: Vec3::new(400.0, -40.0, -10.0),
                    normal: -Vec3::X,
                    victim: None,
                },
            ],
            &projectiles,
        );

        let target = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("fx offscreen"),
            size: wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: FORMAT,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
            view_formats: &[],
        });
        let view = target.create_view(&Default::default());
        let depth = create_depth_view(&device, width, height);
        let mvp = view_projection(eye, angles, width as f32 / height as f32, 110.0);
        let mut uploads = crate::upload::create_staging_belt(&device);
        let mut encoder = device.create_command_encoder(&Default::default());
        fx_renderer.prepare(
            &device,
            &mut uploads,
            &mut encoder,
            mvp,
            eye,
            angles,
            0.25,
            &projectiles,
            &fx,
        );

        let row_bytes = width * 4;
        let padded = row_bytes.next_multiple_of(wgpu::COPY_BYTES_PER_ROW_ALIGNMENT);
        let readback = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("fx readback"),
            size: u64::from(padded * height),
            usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
            mapped_at_creation: false,
        });
        {
            let mut pass = begin_world_pass(&mut encoder, &view, &depth);
            fx_renderer.draw(&mut pass);
        }
        encoder.copy_texture_to_buffer(
            target.as_image_copy(),
            wgpu::TexelCopyBufferInfo {
                buffer: &readback,
                layout: wgpu::TexelCopyBufferLayout {
                    offset: 0,
                    bytes_per_row: Some(padded),
                    rows_per_image: Some(height),
                },
            },
            wgpu::Extent3d {
                width,
                height,
                depth_or_array_layers: 1,
            },
        );
        uploads.finish_and_recall_on_submit(&encoder);
        queue.submit([encoder.finish()]);

        let slice = readback.slice(..);
        slice.map_async(wgpu::MapMode::Read, |r| r.expect("map fx buffer"));
        device.poll(wgpu::PollType::wait_indefinitely()).unwrap();
        let mapped = slice.get_mapped_range().unwrap();
        let lit_pixels = mapped
            .chunks(padded as usize)
            .take(height as usize)
            .flat_map(|row| row[..row_bytes as usize].as_chunks::<4>().0)
            .filter(|px| px[0] > 40 || px[1] > 40 || px[2] > 50)
            .count();
        assert!(
            lit_pixels > 200,
            "expected rendered fx pixels, got {lit_pixels}"
        );
    }
}
