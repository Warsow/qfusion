//! Pure stateless weapon-firing kernels.

mod ballistics;
mod splash;
#[cfg(test)]
mod tests;
mod trace;
mod types;

pub use ballistics::{ProjectileStepOutcome, advance_shooter_weapon, step_projectile};
pub use splash::{SplashEffect, eval_radius_damage_player, eval_splash_target, knockback_delta};
pub use trace::{
    Hit, is_continuous_beam, muzzle, ray_basis, signed, spread_offsets, sweep_penetrating_targets,
    sweep_targets, sweep_world, visit_target_hits,
};
pub use types::*;
