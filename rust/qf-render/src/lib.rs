//! Windowing-agnostic rendering types and GPU renderers.
//!
//! `qf-render` connects scene descriptions, asset data, cameras, and canvas
//! commands to [`wgpu`] device operations.  It can render into a window surface
//! or, through [`crate::headless::screenshot`] and
//! [`crate::headless::screenshot_with_hud`], into an RGBA PNG without a native window.
//!
//! # Coordinate conventions
//! World-space positions use the engine's right-handed, Z-up coordinate system:
//! `+X`, `+Y`, and `+Z` follow the positions and vectors supplied by
//! `qf_math`.  Camera views take Euler angles in degrees and produce a
//! reversed-Z perspective matrix.  Distances and object bounds are expressed
//! in world units; field of view is horizontal in degrees.
//!
//! Canvas and HUD coordinates use a top-left origin: `+X` points right and `+Y`
//! points down.  They are logical pixel coordinates plus an optional DPI scale.
//! Anchor enums, quad UVs, text layouts, and rendered output follow that
//! screen-space convention.
//!
//! # Rendering lifecycle
//! A surface-backed application normally creates [`context::GpuContext`] or
//! [`Renderer`], constructs a [`scene::SceneRenderer`], and, for each frame:
//!
//! 1. Build a [`crate::scene::SceneFrame`] from the camera and simulation snapshot.
//! 2. Call [`crate::scene::SceneRenderer::prepare`] to stage GPU buffers and textures.
//! 3. Begin an appropriately configured render pass and call
//!    [`crate::scene::SceneRenderer::draw`].
//! 4. Render the [`Canvas`], submit the command encoder, and present the
//!    surface texture.
//!
//! The [`Renderer`] type owns this sequence for a window surface.  Headless
//! rendering follows the same prepare/draw stages, then copies the target into
//! a CPU-readable buffer and writes an image.
//!
//! # GPU and adapter requirements
//! The crate requires a functioning `wgpu` implementation and a compatible
//! adapter.  [`crate::context::GpuContext::new_headless`] tries the configured backend
//! list; [`crate::context::GpuContext::new_with_surface`] additionally checks adapter
//! compatibility with a supplied surface.  `qf-render` does not select or
//! open a window, and no valid context or surface can be used on a platform
//! with no adapter.  The optional `profile` feature additionally enables GPU
//! timestamp queries when the adapter supports [`wgpu::Features::TIMESTAMP_QUERY`].
//!
//! GPU operations report failures through the constructors and headless
//! functions.  Several public draw helpers deliberately operate on intermediate
//! command lists and assume that a caller later submits them through a live
//! `wgpu` device and queue.
//!
//! # Canvas example without a GPU
//! Canvas layout helpers are usable independently of `wgpu`.
//!
//! ```
//! use qf_render::canvas::{Canvas, HAnchor, HudAlign, VAnchor};
//!
//! let align = HudAlign::new(HAnchor::Center, VAnchor::Middle);
//! assert_eq!(align.place(500.0, 300.0, 100.0, 40.0), [450.0, 280.0]);
//!
//! let mut canvas = Canvas::default();
//! canvas.text("A", [10.0, 20.0], 1.0, [1.0, 1.0, 1.0, 1.0]);
//! assert!(!canvas.rects.is_empty());
//! ```

/// Camera matrices, frustum culling, visibility masks, and world render passes.
pub mod camera;
/// Immediate-mode HUD and canvas command representations plus font helpers.
pub mod canvas;
/// Shared `wgpu` device, queue, and staging-belt ownership.
pub mod context;
/// Weapon effects and particle/sprite rendering support.
pub mod fx;
#[cfg(feature = "profile")]
/// Optional GPU timestamp profiling; enabled by the `profile` crate feature.
pub mod gpu_profile;
/// Offscreen world and optional-HUD PNG rendering.
pub mod headless;
/// BSP map render data and light-grid sampling helpers.
pub mod map;
/// Dynamic model and model-renderer support.
pub mod model;
/// Window and offscreen HUD/overlay rendering.
pub mod overlay;
/// Window-surface renderer that owns the scene and overlay.
pub mod renderer;
/// Per-frame scene state and composition of world, model, and effect renderers.
pub mod scene;
/// Boundary data shared by scene, world, model, effect, and overlay renderers.
pub mod seams;
/// `wgpu` staging, texture-copy, and adapter-selection utilities.
pub mod upload;
/// BSP world and material rendering.
pub mod world;

/// A camera state with the crate's default horizontal field of view.
pub use camera::{CameraView, DEFAULT_FOV_X};
/// The immediate-mode draw command collection used for HUD rendering.
pub use canvas::Canvas;
/// The window-surface renderer entry point.
pub use renderer::Renderer;
/// Per-frame scene input and the composed world/model/effect renderer.
pub use scene::{SceneFrame, SceneRenderer};
/// Dynamic lights and draw descriptions shared across scene and overlay renderers.
pub use seams::{DynamicLight, OverlayExtension, PlayerModelDraw, ViewWeaponDraw};
