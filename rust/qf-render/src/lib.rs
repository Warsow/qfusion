//! Windowing-agnostic rendering utilities and draw-intermediate representations.

pub mod camera;
pub mod canvas;
pub mod context;
pub mod fx;
#[cfg(feature = "profile")]
pub mod gpu_profile;
pub mod headless;
pub mod map;
pub mod model;
pub mod overlay;
pub mod renderer;
pub mod scene;
pub mod seams;
pub mod upload;
pub mod world;

pub use camera::{CameraView, DEFAULT_FOV_X};
pub use canvas::Canvas;
pub use renderer::Renderer;
pub use scene::{SceneFrame, SceneRenderer};
pub use seams::{DynamicLight, OverlayExtension, PlayerModelDraw, ViewWeaponDraw};
