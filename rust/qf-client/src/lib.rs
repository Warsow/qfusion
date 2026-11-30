extern crate self as qf_client;

pub mod audio;
pub mod cli;
pub mod command;
pub mod config;
pub mod content;
pub mod hud;
pub mod input;
pub mod session;
pub mod telemetry;
pub mod ui;

#[path = "crosshair.rs"]
pub mod crosshair;

#[path = "hud_layout.rs"]
pub mod hud_layout;

#[path = "weapon_hud.rs"]
pub mod weapon_hud;

#[path = "hud_world_overlays.rs"]
pub mod hud_world_overlays;

pub use crate::hud::runtime as hud_runtime;
pub use qf_render::canvas::font;
