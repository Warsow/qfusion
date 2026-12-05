//! One-surface client renderer with an immediate overlay and attachable world scene.
//!
//! The surface and GPU context are created once per window. A scene may be attached
//! only after network activation and replaced on a new server spawn generation; neither
//! operation changes the surface, device, overlay object, or registered extensions.

use std::sync::Arc;
use std::time::Instant;

use qf_content::assets::{AssetManager, AssetReference};
use qf_math::Vec3;
use qf_sim::entities::{EntityAssetRequirements, MoverPose};
use winit::window::Window;

use qf_render::camera::{CameraView, begin_world_pass_with_timestamps, create_depth_view};
use qf_render::context::GpuContext;
use qf_render::model::DynamicProp;
use qf_render::overlay::{HudModelPass, HudPass, OverlayRenderer};
use qf_render::scene::{SceneFrame, SceneRenderer};
use qf_render::seams::OverlayExtension;

#[cfg(feature = "profile")]
use qf_render::gpu_profile::GpuProfiler;

/// Decision made when a live server spawn generation is compared to the attached scene.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum GenerationDecision {
    /// A scene for this generation is already attached.
    Keep,
    /// The first active generation needs a scene.
    Attach(qf_protocol::SpawnCount),
    /// A different active generation replaces the previous scene.
    Replace {
        /// Previously attached generation.
        previous: qf_protocol::SpawnCount,
        /// Newly active generation.
        current: qf_protocol::SpawnCount,
    },
}

/// Compare an attached generation with the currently active network generation.
pub fn generation_decision(
    attached: Option<qf_protocol::SpawnCount>,
    incoming: qf_protocol::SpawnCount,
) -> GenerationDecision {
    match attached {
        None => GenerationDecision::Attach(incoming),
        Some(previous) if previous == incoming => GenerationDecision::Keep,
        Some(previous) => GenerationDecision::Replace {
            previous,
            current: incoming,
        },
    }
}

/// Order visibility writes so projected entity instances begin hidden before the
/// authoritative baseline is applied. Inputs include every candidate lump index,
/// including candidates outside the server's reported bitset.
pub fn initial_visibility_order(baseline: &[(usize, bool)]) -> Vec<(usize, bool)> {
    let mut changes = Vec::with_capacity(baseline.len().saturating_mul(2));
    changes.extend(baseline.iter().map(|(index, _)| (*index, false)));
    changes.extend_from_slice(baseline);
    changes
}

/// Outcome of one surface-acquisition attempt.
///
/// `Acquired` and `Suboptimal` mean that a drawable texture was obtained and
/// presentation can continue. The remaining variants did not produce a drawable
/// frame and are classified for callers that need to coordinate a render pause.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SurfaceAcquireOutcome {
    Acquired,
    Suboptimal,
    SuspendedZeroSize,
    Outdated,
    Lost,
    Timeout,
    Occluded,
    ValidationFailed,
}

impl SurfaceAcquireOutcome {
    /// Whether a surface texture was acquired and presentation completed.
    pub fn is_acquired(self) -> bool {
        matches!(self, Self::Acquired | Self::Suboptimal)
    }

    /// Whether this outcome is a recoverable surface condition.
    pub fn is_recoverable(self) -> bool {
        matches!(
            self,
            Self::Acquired
                | Self::Suboptimal
                | Self::SuspendedZeroSize
                | Self::Outdated
                | Self::Lost
                | Self::Timeout
                | Self::Occluded
        )
    }

    /// Whether acquisition failed in a way that should stop drawable work until
    /// the renderer or its backing context is repaired.
    pub fn is_unrecoverable(self) -> bool {
        matches!(self, Self::ValidationFailed)
    }

    /// Whether the caller should suspend rendering/presenting for this outcome.
    pub fn should_pause_rendering(self) -> bool {
        !self.is_acquired()
    }

    /// Whether this outcome asks the surface to be reconfigured before retry.
    pub fn should_reconfigure(self) -> bool {
        matches!(self, Self::Suboptimal | Self::Outdated)
    }

    /// Whether this outcome should simply retry acquisition later.
    pub fn should_retry_later(self) -> bool {
        matches!(
            self,
            Self::SuspendedZeroSize | Self::Lost | Self::Timeout | Self::Occluded
        )
    }
}

/// Convert a physical window size into a drawable size.
/// A drawable requires both dimensions to be nonzero.
pub fn drawable_surface_size(width: u32, height: u32) -> Option<(u32, u32)> {
    if width == 0 || height == 0 {
        None
    } else {
        Some((width, height))
    }
}

/// Choose a tearing-free presentation mode supported by the surface.
///
/// `Fifo` is the explicit safe fallback. `Mailbox` and `Immediate` are never
/// required by this renderer.
pub fn tearing_free_present_mode(supported: &[wgpu::PresentMode]) -> wgpu::PresentMode {
    if supported.contains(&wgpu::PresentMode::AutoVsync) {
        wgpu::PresentMode::AutoVsync
    } else {
        wgpu::PresentMode::Fifo
    }
}

/// Apply the renderer's deterministic surface configuration policy.
pub fn apply_surface_configuration_policy(
    config: &mut wgpu::SurfaceConfiguration,
    supported_present_modes: &[wgpu::PresentMode],
) {
    config.present_mode = tearing_free_present_mode(supported_present_modes);
    config.desired_maximum_frame_latency = 1;
}

/// Return real mover poses plus pose-free model candidates used only to preload
/// every inline brush mesh that may reactivate in a later authoritative snapshot.
fn mover_mesh_candidates(
    map: &crate::content::LoadedMap,
    visible_movers: &[MoverPose],
) -> Vec<MoverPose> {
    let mut candidates = visible_movers.to_vec();
    for (entity_index, entity) in map.bsp.parsed_entities.iter().enumerate() {
        let Some(classname) = entity.get("classname") else {
            continue;
        };
        if !qf_sim::entities::SUPPORTED_MOVERS
            .iter()
            .any(|supported| classname.eq_ignore_ascii_case(supported))
        {
            continue;
        }
        let Some(model) = entity
            .get("model")
            .and_then(|value| value.strip_prefix('*'))
            .and_then(|value| value.parse::<usize>().ok())
            .filter(|model| *model < map.bsp.models.len())
        else {
            continue;
        };
        if !candidates.iter().any(|pose| pose.model == model) {
            candidates.push(MoverPose {
                entity: entity_index,
                model,
                origin: Vec3::ZERO,
                angles: Vec3::ZERO,
            });
        }
    }
    candidates
}
/// Surface-backed renderer for status-only and active world frames.
pub struct ClientRenderer {
    surface: wgpu::Surface<'static>,
    context: GpuContext,
    overlay: OverlayRenderer,
    scene: Option<SceneRenderer>,
    generation: Option<qf_protocol::SpawnCount>,
    config: wgpu::SurfaceConfiguration,
    drawable_size: Option<(u32, u32)>,
    world_format: wgpu::TextureFormat,
    depth_view: wgpu::TextureView,
    start: Instant,
    fov_x: f32,
    #[cfg(feature = "profile")]
    gpu_profile: Option<GpuProfiler>,
}

impl ClientRenderer {
    /// Create the sole window surface and a ready overlay, without constructing a world scene.
    pub fn new(
        fov_x: f32,
        target: Arc<Window>,
        initial_size: (u32, u32),
        content: Arc<AssetManager>,
    ) -> Result<Self, Box<dyn std::error::Error>> {
        let (context, surface, adapter) = GpuContext::new_with_surface(target)?;
        let drawable_size = drawable_surface_size(initial_size.0, initial_size.1);
        let (config_width, config_height) = drawable_size.unwrap_or((1, 1));
        let mut config = surface
            .get_default_config(&adapter, config_width, config_height)
            .ok_or("surface is not supported by the selected adapter")?;
        let supported_present_modes = surface.get_capabilities(&adapter).present_modes;
        apply_surface_configuration_policy(&mut config, &supported_present_modes);
        let world_format = config.format.remove_srgb_suffix();
        if world_format != config.format {
            config.view_formats.push(world_format);
        }
        if drawable_size.is_some() {
            surface.configure(&context.device, &config);
        }
        let mut overlay =
            OverlayRenderer::new(&context.device, &context.queue, config.format, content);
        overlay.resize(&context.device, config.width, config.height);
        let depth_view = create_depth_view(&context.device, config.width, config.height);
        #[cfg(feature = "profile")]
        let gpu_profile =
            GpuProfiler::new(&context.device, &context.queue, context.supported_features);
        Ok(Self {
            surface,
            context,
            overlay,
            scene: None,
            generation: None,
            config,
            drawable_size,
            world_format,
            depth_view,
            start: Instant::now(),
            fov_x,
            #[cfg(feature = "profile")]
            gpu_profile,
        })
    }

    /// Returns the currently attached server generation, if any.
    pub fn generation(&self) -> Option<qf_protocol::SpawnCount> {
        self.generation
    }

    /// Returns whether an active session needs a new world scene.
    pub fn needs_generation(&self, incoming: qf_protocol::SpawnCount) -> bool {
        !matches!(
            generation_decision(self.generation, incoming),
            GenerationDecision::Keep
        )
    }

    /// Install or replace the world scene on the existing device, surface, and overlay.
    ///
    /// `visibility` is the complete authoritative baseline from `Active::visibility`,
    /// which already includes candidate indices initialized to false.
    #[allow(clippy::too_many_arguments)]
    pub fn attach_scene(
        &mut self,
        generation: qf_protocol::SpawnCount,
        content: &Arc<AssetManager>,
        map: &crate::content::LoadedMap,
        entity_assets: &[EntityAssetRequirements],
        static_assets: &[AssetReference],
        movers: &[MoverPose],
        visibility: &[(usize, bool)],
    ) -> Result<bool, Box<dyn std::error::Error>> {
        if matches!(
            generation_decision(self.generation, generation),
            GenerationDecision::Keep
        ) {
            return Ok(false);
        }
        let mesh_candidates = mover_mesh_candidates(map, movers);
        let map_data = map.render_map_data(&mesh_candidates);
        let mut scene = SceneRenderer::new(
            &self.context.device,
            &self.context.queue,
            self.world_format,
            content.as_ref(),
            &map_data,
            entity_assets,
            static_assets,
            true,
        )?;
        let ordered_visibility = initial_visibility_order(visibility);
        scene.set_entities_visible(&ordered_visibility);

        // The outer overlay (and its registered extensions) stays in place. The
        // built-in passes are rebuilt because their caches retain their old assets.
        self.overlay.hud = HudPass::new(
            &self.context.device,
            &self.context.queue,
            self.config.format,
            Arc::clone(content),
        );
        let mut models = HudModelPass::new(
            &self.context.device,
            self.config.format,
            Arc::clone(content),
        );
        models.resize(&self.context.device, self.config.width, self.config.height);
        self.overlay.models = models;

        self.scene = Some(scene);
        self.generation = Some(generation);
        Ok(true)
    }

    /// Resize the existing surface and its size-dependent targets.
    pub fn resize(&mut self, width: u32, height: u32) {
        let Some((width, height)) = drawable_surface_size(width, height) else {
            self.drawable_size = None;
            return;
        };

        if self.drawable_size == Some((width, height)) {
            return;
        }

        self.drawable_size = Some((width, height));
        self.config.width = width;
        self.config.height = height;
        self.surface.configure(&self.context.device, &self.config);
        self.depth_view = create_depth_view(&self.context.device, width, height);
        self.overlay.resize(&self.context.device, width, height);
    }

    /// Whether the surface currently has a drawable nonzero size.
    pub fn is_drawable(&self) -> bool {
        self.drawable_size.is_some()
    }

    /// Whether surface acquisition and presentation are suspended by a zero size.
    pub fn is_surface_suspended(&self) -> bool {
        self.drawable_size.is_none()
    }

    /// Current drawable surface dimensions in physical pixels.
    /// Returns zero dimensions while drawable work is suspended.
    pub fn size(&self) -> [f32; 2] {
        match self.drawable_size {
            Some((width, height)) => [width as f32, height as f32],
            None => [0.0, 0.0],
        }
    }

    /// Replace the horizontal camera field of view used for world frames.
    pub fn set_fov_x(&mut self, fov_x: f32) {
        self.fov_x = fov_x;
    }

    /// Apply incremental entity visibility to an attached scene.
    pub fn set_entities_visible(&mut self, changes: &[(usize, bool)]) {
        if let Some(scene) = &mut self.scene {
            scene.set_entities_visible(changes);
        }
    }

    /// Replace the attached scene's dynamic-prop list on this renderer's device.
    pub fn set_dynamic_props(&mut self, content: &AssetManager, props: &[DynamicProp]) {
        if let Some(scene) = &mut self.scene {
            scene.set_dynamic_props(&self.context.device, &self.context.queue, content, props);
        }
    }

    /// Register a caller-owned overlay extension; it survives scene generations and asset refresh.
    pub fn add_overlay_extension(&mut self, extension: Box<dyn OverlayExtension>) {
        self.overlay.add_extension(extension);
    }

    /// Render a status canvas without an attached world scene.
    pub fn render_status(
        &mut self,
        canvas: &qf_render::canvas::Canvas,
        scale_factor: f32,
    ) -> SurfaceAcquireOutcome {
        let (outcome, frame_texture) = self.acquire_surface();
        let Some(frame_texture) = frame_texture else {
            return outcome;
        };
        let view = frame_texture.texture.create_view(&Default::default());
        let mut encoder = self
            .context
            .device
            .create_command_encoder(&Default::default());
        {
            let _clear = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("client status clear"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                    view: &view,
                    depth_slice: None,
                    resolve_target: None,
                    ops: wgpu::Operations {
                        load: wgpu::LoadOp::Clear(wgpu::Color {
                            r: 0.025,
                            g: 0.035,
                            b: 0.055,
                            a: 1.0,
                        }),
                        store: wgpu::StoreOp::Store,
                    },
                })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
                multiview_mask: None,
            });
        }
        let size = self.size();
        self.overlay.prepare_and_render_scaled(
            &self.context.device,
            &self.context.queue,
            self.config.format,
            &mut self.context.uploads,
            &mut encoder,
            &view,
            canvas,
            size,
            self.start.elapsed().as_secs_f32(),
            scale_factor,
        );
        self.submit_and_present(encoder, frame_texture);
        outcome
    }

    /// Prepare and render one active world frame and its HUD.
    pub fn render_world(
        &mut self,
        frame: &SceneFrame<'_>,
        hud: &qf_render::canvas::Canvas,
        scale_factor: f32,
    ) -> SurfaceAcquireOutcome {
        let (outcome, frame_texture) = self.acquire_surface();
        let Some(frame_texture) = frame_texture else {
            return outcome;
        };
        let size = self.size();
        let Some(scene) = self.scene.as_mut() else {
            return outcome;
        };
        let frame = SceneFrame {
            camera: CameraView {
                fov_x: self.fov_x,
                ..frame.camera
            },
            time: frame.time,
            movers: frame.movers,
            projectiles: frame.projectiles,
            fx: frame.fx,
            local_player: frame.local_player,
            dynamic_lights: frame.dynamic_lights,
            view_weapon: frame.view_weapon,
            player_models: frame.player_models,
        };
        #[cfg(feature = "profile")]
        let gpu_slot = self
            .gpu_profile
            .as_mut()
            .and_then(|profile| profile.begin_frame(&self.context.device));
        let mut encoder = self
            .context
            .device
            .create_command_encoder(&Default::default());
        scene.prepare(
            &self.context.device,
            &mut self.context.uploads,
            &mut encoder,
            &frame,
        );
        let world_view = frame_texture
            .texture
            .create_view(&wgpu::TextureViewDescriptor {
                format: Some(self.world_format),
                ..Default::default()
            });
        let color_view = frame_texture.texture.create_view(&Default::default());
        {
            #[cfg(feature = "profile")]
            let timestamps = gpu_slot.and_then(|slot| {
                self.gpu_profile
                    .as_ref()
                    .map(|profile| profile.world_timestamps(slot))
            });
            #[cfg(not(feature = "profile"))]
            let timestamps = None;
            let mut pass = begin_world_pass_with_timestamps(
                &mut encoder,
                &world_view,
                &self.depth_view,
                timestamps,
            );
            scene.draw(&mut pass);
        }
        self.overlay.prepare_and_render_scaled(
            &self.context.device,
            &self.context.queue,
            self.config.format,
            &mut self.context.uploads,
            &mut encoder,
            &color_view,
            hud,
            size,
            frame.time,
            scale_factor,
        );
        #[cfg(feature = "profile")]
        if let Some(slot) = gpu_slot
            && let Some(profile) = &mut self.gpu_profile
        {
            profile.resolve_and_copy(&mut encoder, slot);
        }
        self.context.uploads.finish_and_recall_on_submit(&encoder);
        self.context.queue.submit([encoder.finish()]);
        #[cfg(feature = "profile")]
        if let Some(slot) = gpu_slot
            && let Some(profile) = &self.gpu_profile
        {
            profile.map_after_submit(slot);
        }
        self.context.queue.present(frame_texture);
        outcome
    }

    fn acquire_surface(&mut self) -> (SurfaceAcquireOutcome, Option<wgpu::SurfaceTexture>) {
        if self.drawable_size.is_none() {
            return (SurfaceAcquireOutcome::SuspendedZeroSize, None);
        }

        match self.surface.get_current_texture() {
            wgpu::CurrentSurfaceTexture::Success(frame) => {
                (SurfaceAcquireOutcome::Acquired, Some(frame))
            }
            wgpu::CurrentSurfaceTexture::Suboptimal(frame) => {
                self.surface.configure(&self.context.device, &self.config);
                (SurfaceAcquireOutcome::Suboptimal, Some(frame))
            }
            wgpu::CurrentSurfaceTexture::Outdated => {
                self.surface.configure(&self.context.device, &self.config);
                (SurfaceAcquireOutcome::Outdated, None)
            }
            wgpu::CurrentSurfaceTexture::Lost => (SurfaceAcquireOutcome::Lost, None),
            wgpu::CurrentSurfaceTexture::Timeout => (SurfaceAcquireOutcome::Timeout, None),
            wgpu::CurrentSurfaceTexture::Occluded => (SurfaceAcquireOutcome::Occluded, None),
            wgpu::CurrentSurfaceTexture::Validation => {
                (SurfaceAcquireOutcome::ValidationFailed, None)
            }
        }
    }

    fn submit_and_present(
        &mut self,
        encoder: wgpu::CommandEncoder,
        frame_texture: wgpu::SurfaceTexture,
    ) {
        self.context.uploads.finish_and_recall_on_submit(&encoder);
        self.context.queue.submit([encoder.finish()]);
        self.context.queue.present(frame_texture);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::num::NonZeroU32;

    fn generation(value: u32) -> qf_protocol::SpawnCount {
        qf_protocol::SpawnCount(NonZeroU32::new(value).unwrap())
    }

    #[test]
    fn generation_decision_attaches_keeps_and_replaces_without_surface_state() {
        assert_eq!(
            generation_decision(None, generation(1)),
            GenerationDecision::Attach(generation(1))
        );
        assert_eq!(
            generation_decision(Some(generation(1)), generation(1)),
            GenerationDecision::Keep
        );
        assert_eq!(
            generation_decision(Some(generation(1)), generation(2)),
            GenerationDecision::Replace {
                previous: generation(1),
                current: generation(2),
            }
        );
    }

    #[test]
    fn zero_width_or_height_is_not_drawable() {
        assert_eq!(drawable_surface_size(0, 0), None);
        assert_eq!(drawable_surface_size(0, 100), None);
        assert_eq!(drawable_surface_size(100, 0), None);
        assert_eq!(drawable_surface_size(100, 100), Some((100, 100)));
    }

    #[test]
    fn surface_present_mode_policy_prefers_auto_vsync_and_falls_back_safely() {
        assert_eq!(
            tearing_free_present_mode(&[wgpu::PresentMode::Fifo, wgpu::PresentMode::AutoVsync]),
            wgpu::PresentMode::AutoVsync
        );
        assert_eq!(
            tearing_free_present_mode(&[wgpu::PresentMode::Fifo]),
            wgpu::PresentMode::Fifo
        );
        assert_eq!(
            tearing_free_present_mode(&[wgpu::PresentMode::Mailbox, wgpu::PresentMode::Immediate]),
            wgpu::PresentMode::Fifo
        );
    }

    fn surface_config(present_mode: wgpu::PresentMode) -> wgpu::SurfaceConfiguration {
        wgpu::SurfaceConfiguration {
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            format: wgpu::TextureFormat::Bgra8Unorm,
            color_space: wgpu::SurfaceColorSpace::Auto,
            width: 640,
            height: 480,
            present_mode,
            desired_maximum_frame_latency: 2,
            alpha_mode: wgpu::CompositeAlphaMode::Auto,
            view_formats: vec![],
        }
    }

    #[test]
    fn surface_configuration_policy_is_deterministic() {
        let mut config = surface_config(wgpu::PresentMode::Immediate);
        apply_surface_configuration_policy(
            &mut config,
            &[wgpu::PresentMode::Fifo, wgpu::PresentMode::AutoVsync],
        );
        assert_eq!(config.present_mode, wgpu::PresentMode::AutoVsync);
        assert_eq!(config.desired_maximum_frame_latency, 1);

        let mut fallback = surface_config(wgpu::PresentMode::Immediate);
        apply_surface_configuration_policy(&mut fallback, &[wgpu::PresentMode::Mailbox]);
        assert_eq!(fallback.present_mode, wgpu::PresentMode::Fifo);
        assert_eq!(fallback.desired_maximum_frame_latency, 1);
    }

    #[test]
    fn acquisition_outcomes_classify_pause_and_retry_policy() {
        assert!(!SurfaceAcquireOutcome::Acquired.should_pause_rendering());
        assert!(!SurfaceAcquireOutcome::Suboptimal.should_pause_rendering());
        assert!(SurfaceAcquireOutcome::SuspendedZeroSize.should_pause_rendering());
        assert!(SurfaceAcquireOutcome::Timeout.is_recoverable());
        assert!(SurfaceAcquireOutcome::Outdated.is_recoverable());
        assert!(SurfaceAcquireOutcome::Lost.is_recoverable());
        assert!(SurfaceAcquireOutcome::ValidationFailed.is_unrecoverable());
        assert!(SurfaceAcquireOutcome::Outdated.should_reconfigure());
        assert!(SurfaceAcquireOutcome::SuspendedZeroSize.should_retry_later());
    }

    #[test]
    fn baseline_candidates_are_hidden_before_authoritative_values() {
        let ordered = initial_visibility_order(&[(3, true), (9, false), (100, true)]);
        assert_eq!(
            ordered,
            [
                (3, false),
                (9, false),
                (100, false),
                (3, true),
                (9, false),
                (100, true),
            ]
        );
        assert_eq!(ordered[2], (100, false));
        assert_eq!(ordered[5], (100, true));
    }
}
