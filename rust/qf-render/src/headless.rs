//! Offscreen rendering of the world to a PNG (`--screenshot`), without a window.
//!
//! These functions create a headless [`crate::context::GpuContext`], render at
//! least a 1 x 1 RGBA8 target, copy the result into a mapped CPU buffer, remove
//! GPU row padding, and pass the pixels to the image encoder.  They require a
//! usable `wgpu` adapter even though no native surface is opened.  World eye
//! positions and view angles use the same Z-up conventions as
//! [`crate::camera::CameraView`]; output dimensions and horizontal field of view
//! are the values supplied by each public screenshot function.

use std::path::Path;
use std::sync::Arc;

use qf_content::assets::{AssetManager, AssetReference};
use qf_content::bsp::{Bsp, WorldMesh};
use qf_sim::combat::Projectile;
use qf_sim::entities::{EntityAssetRequirements, MapEntities, MapSpawnFilter, MoverPose};

use crate::DynamicLight;
use crate::camera::{CameraView, begin_world_pass_with_timestamps, create_depth_view};
use crate::canvas::Canvas;
use crate::fx::Fx;
#[cfg(test)]
use crate::fx::FxRenderer;
#[cfg(feature = "profile")]
use crate::gpu_profile::GpuProfiler;
use crate::map::RenderMapData;
use crate::model::DynamicProp;
use crate::overlay::OverlayRenderer;
use crate::scene::{SceneFrame, SceneRenderer};

const FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Rgba8Unorm;

fn bomb_spawn_filter() -> MapSpawnFilter {
    let mut filter = MapSpawnFilter::new("bomb", true, false);
    filter.max_players_in_team = 5;
    filter
}

/// Simulation snapshot data needed to reproduce the scene for a HUD screenshot.
///
/// Unlike [`crate::headless::screenshot`], which derives map entities for a spawn policy internally,
/// [`crate::headless::screenshot_with_hud`] uses these exact snapshot presentation fields.
///
/// # Example
/// ```
/// use std::sync::Arc;
/// use qf_content::assets::AssetReference;
/// use qf_render::headless::ScreenshotWorld;
///
/// let world = ScreenshotWorld {
///     mover_poses: Vec::new(),
///     entity_assets: Vec::new(),
///     static_assets: Arc::<[AssetReference]>::from(Vec::new()),
///     dynamic_props: Vec::new(),
///     visibility: Vec::new(),
///     projectiles: Vec::new(),
/// };
/// assert!(world.mover_poses.is_empty());
/// assert!(world.projectiles.is_empty());
/// ```
pub struct ScreenshotWorld {
    /// Mover/submodel poses to build and animate in the screenshot scene.
    pub mover_poses: Vec<MoverPose>,
    /// Entity model and asset requirements retained from the simulation snapshot.
    pub entity_assets: Vec<EntityAssetRequirements>,
    /// Static model asset references to preload for the scene.
    pub static_assets: Arc<[AssetReference]>,
    /// Owned dynamic model props retained from the simulation snapshot.
    pub dynamic_props: Vec<DynamicProp>,
    /// Full authoritative entity visibility retained from the simulation snapshot.
    pub visibility: Vec<(usize, bool)>,
    /// Owned in-flight projectiles retained from the simulation snapshot.
    pub projectiles: Vec<Projectile>,
}

/// Renders a world-only PNG at the requested pixel size.
///
/// `eye` is a Z-up world position and `view_angles` are `(pitch, yaw, roll)`
/// degrees.  `size.0` and `size.1` are clamped to at least one pixel.  The
/// function has no zoom state, projectiles, effects snapshot, or HUD.  With
/// `freeplay == true` it derives free-for-all map entities; otherwise it derives
/// bomb-mode map entities.  `dynamic_lights` are copied into the frame.
///
/// # Errors
///
/// Returns an error if no headless GPU adapter/device is available, scene
/// resources cannot be created, GPU readback cannot be mapped, or the PNG path
/// cannot be written.
#[allow(clippy::too_many_arguments)]
pub fn screenshot(
    path: &Path,
    content: &AssetManager,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    size: (u32, u32),
    fov_x: f32,
    freeplay: bool,
    dynamic_lights: &[DynamicLight],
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
        dynamic_lights,
        if freeplay {
            MapSpawnFilter::free_for_all()
        } else {
            bomb_spawn_filter()
        },
        None,
        None,
    )
}

/// Renders an exact snapshot plus a [`crate::canvas::Canvas`] HUD into a PNG.
///
/// `world` supplies mover poses and asset requirements instead of deriving map
/// entities.  The canvas is rendered after the world pass.  The output format
/// is RGBA8 and the dimensions are clamped to at least 1 x 1.  The camera uses
/// the supplied eye, view angles, and horizontal FOV with no zoom.
///
/// # Errors
///
/// Returns an error for missing/incompatible GPU resources, scene/HUD setup,
/// readback failure, or image output failure.
#[allow(clippy::too_many_arguments)]
pub fn screenshot_with_hud(
    path: &Path,
    content: Arc<AssetManager>,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    size: (u32, u32),
    fov_x: f32,
    world: ScreenshotWorld,
    hud_canvas: &Canvas,
    dynamic_lights: &[DynamicLight],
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
        dynamic_lights,
        bomb_spawn_filter(),
        Some(world),
        Some((Arc::clone(&content), hud_canvas)),
    )
}

#[allow(clippy::too_many_arguments)]
fn screenshot_scene_inner(
    path: &Path,
    content: &AssetManager,
    bsp: &Bsp,
    mesh: &WorldMesh,
    eye: [f32; 3],
    view_angles: [f32; 3],
    (width, height): (u32, u32),
    fov_x: f32,
    time: f32,
    projectiles: &[Projectile],
    fx: &Fx,
    dynamic_lights: &[DynamicLight],
    spawn_filter: MapSpawnFilter,
    sim_snapshot: Option<ScreenshotWorld>,
    hud: Option<(Arc<AssetManager>, &Canvas)>,
) -> Result<(), Box<dyn std::error::Error>> {
    let context = crate::context::GpuContext::new_headless()?;
    #[cfg(feature = "profile")]
    let mut gpu_profile =
        GpuProfiler::new(&context.device, &context.queue, context.supported_features);

    let (mover_poses, entity_assets, static_assets, dynamic_props, visibility, projectiles) =
        match sim_snapshot {
            Some(snapshot) => (
                snapshot.mover_poses,
                snapshot.entity_assets,
                snapshot.static_assets,
                snapshot.dynamic_props,
                snapshot.visibility,
                snapshot.projectiles,
            ),
            None => {
                let map_entities =
                    MapEntities::spawn_with_filter(&bsp.parsed_entities, bsp, &spawn_filter);
                (
                    map_entities.mover_poses().to_vec(),
                    map_entities.entity_asset_requirements(),
                    map_entities.static_asset_references().unwrap_or_default(),
                    Vec::new(),
                    Vec::new(),
                    projectiles.to_vec(),
                )
            }
        };

    let map = RenderMapData::from_bsp(bsp, mesh, &mover_poses);
    let mut scene = SceneRenderer::new(
        &context.device,
        &context.queue,
        FORMAT,
        content,
        &map,
        &entity_assets,
        &static_assets,
        true,
    )?;
    scene.set_entities_visible(&visibility);
    scene.set_dynamic_props(&context.device, &context.queue, content, &dynamic_props);

    let target = context.device.create_texture(&wgpu::TextureDescriptor {
        label: Some("screenshot"),
        size: wgpu::Extent3d {
            width: width.max(1),
            height: height.max(1),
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
    let depth = create_depth_view(&context.device, width.max(1), height.max(1));
    let aspect = width.max(1) as f32 / height.max(1) as f32;
    let camera = CameraView {
        eye,
        view_angles,
        aspect,
        fov_x,
        zoom_time: 0,
    };
    let mut frame = SceneFrame::new(camera, time, &mover_poses, &projectiles, fx);
    frame.dynamic_lights = dynamic_lights;
    let mut uploads = crate::upload::create_staging_belt(&context.device);
    let mut encoder = context.device.create_command_encoder(&Default::default());
    scene.prepare(&context.device, &mut uploads, &mut encoder, &frame);

    let row_bytes = width.max(1) * 4;
    let padded = row_bytes.next_multiple_of(wgpu::COPY_BYTES_PER_ROW_ALIGNMENT);
    let readback = context.device.create_buffer(&wgpu::BufferDescriptor {
        label: Some("screenshot readback"),
        size: u64::from(padded * height.max(1)),
        usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ,
        mapped_at_creation: false,
    });
    #[cfg(feature = "profile")]
    let gpu_slot = gpu_profile
        .as_mut()
        .and_then(|profile| profile.begin_frame(&context.device));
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
        scene.draw(&mut pass);
    }
    if let Some((hud_content, canvas)) = hud {
        let mut overlay =
            OverlayRenderer::new(&context.device, &context.queue, FORMAT, hud_content);
        overlay.resize(&context.device, width.max(1), height.max(1));
        overlay.render_offscreen(
            &context.device,
            &context.queue,
            FORMAT,
            &mut uploads,
            &mut encoder,
            &view,
            canvas,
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
                rows_per_image: Some(height.max(1)),
            },
        },
        wgpu::Extent3d {
            width: width.max(1),
            height: height.max(1),
            depth_or_array_layers: 1,
        },
    );
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &mut gpu_profile
    {
        profile.resolve_and_copy(&mut encoder, slot);
    }
    uploads.finish_and_recall_on_submit(&encoder);
    context.queue.submit([encoder.finish()]);
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &gpu_profile
    {
        profile.map_after_submit(slot);
    }

    let slice = readback.slice(..);
    slice.map_async(wgpu::MapMode::Read, |result| {
        result.expect("map screenshot buffer")
    });
    context.device.poll(wgpu::PollType::wait_indefinitely())?;
    #[cfg(feature = "profile")]
    if let Some(slot) = gpu_slot
        && let Some(profile) = &mut gpu_profile
    {
        profile.wait_for_slot(&context.device, slot);
    }
    let mapped = slice.get_mapped_range()?;
    let actual_width = width.max(1);
    let actual_height = height.max(1);
    let mut pixels = Vec::with_capacity((row_bytes * actual_height) as usize);
    for row in mapped.chunks(padded as usize).take(actual_height as usize) {
        pixels.extend_from_slice(&row[..row_bytes as usize]);
    }
    drop(mapped);
    image::save_buffer(
        path,
        &pixels,
        actual_width,
        actual_height,
        image::ColorType::Rgba8,
    )?;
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
        let depth = crate::camera::create_depth_view(&device, width, height);
        let mvp = crate::camera::view_projection(eye, angles, width as f32 / height as f32, 110.0);
        let mut uploads = crate::upload::create_staging_belt(&device);
        let mut encoder = device.create_command_encoder(&Default::default());
        fx_renderer.prepare(
            &device,
            &mut uploads,
            &mut encoder,
            mvp,
            eye,
            angles,
            None,
            width as f32 / height as f32,
            110.0,
            false,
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
            let mut pass = crate::camera::begin_world_pass(&mut encoder, &view, &depth);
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
