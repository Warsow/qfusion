extern crate self as qf_client;
pub mod command;
pub mod content;
pub mod config {
    pub mod paths;
}
pub mod session {
    pub mod types;
    pub use types::*;
}

pub mod hud;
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
