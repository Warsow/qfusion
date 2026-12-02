//! Short-lived render-only dynamic light effects.
//!
//! Effect lights are CPU-side snapshots derived from [`crate::fx::Fx`] and added to scene/world
//! dynamic-light input.  They have no textures or GPU buffers of their own.

use qf_math::Vec3;

use crate::DynamicLight;

/// RGB color used by stock explosion flash lights.
pub const EXPLOSION_LIGHT_COLOR: [f32; 3] = [1.0, 0.75, 0.4];
/// Default lifetime of a stock explosion flash in seconds.
pub const EXPLOSION_LIGHT_SECONDS: f32 = 0.6;
/// Minimum accepted radius for an explosion flash, in world units.
pub const EXPLOSION_LIGHT_MIN_RADIUS: f32 = 160.0;
/// Default radius of a stock explosion flash, in world units.
pub const EXPLOSION_LIGHT_RADIUS: f32 = 400.0;

#[derive(Clone, Copy, Debug)]
struct FlashLight {
    origin: Vec3,
    radius: f32,
    color: [f32; 3],
    age: f32,
    life: f32,
}

/// Short-lived render-only lights with a linear intensity fade.
#[derive(Debug, Default)]
pub struct EffectLights {
    flashes: Vec<FlashLight>,
}

impl EffectLights {
    /// Adds an explosion flash at a world-space `origin`.
    ///
    /// `radius` is clamped to `EXPLOSION_LIGHT_MIN_RADIUS`.  The flash starts at full
    /// intensity and expires after `EXPLOSION_LIGHT_SECONDS`.
    pub fn explosion(&mut self, origin: Vec3, radius: f32) {
        self.flashes.push(FlashLight {
            origin,
            radius: radius.max(EXPLOSION_LIGHT_MIN_RADIUS),
            color: EXPLOSION_LIGHT_COLOR,
            age: 0.0,
            life: EXPLOSION_LIGHT_SECONDS,
        });
    }

    /// Advances all flashes by `dt` seconds and removes expired flashes.
    ///
    /// Negative or reverse-time values are not clamped; callers should pass elapsed
    /// positive time consistent with [`crate::fx::Fx::update`].
    pub fn advance(&mut self, dt: f32) {
        for flash in &mut self.flashes {
            flash.age += dt;
        }
        self.flashes.retain(|flash| flash.age < flash.life);
    }

    /// Builds a snapshot of active flash lights.
    ///
    /// Intensity is linearly reduced from 1.0 to 0.0 over
    /// `EXPLOSION_LIGHT_SECONDS`.  Returned origins and radii remain in world units.
    pub fn lights(&self) -> Vec<DynamicLight> {
        self.flashes
            .iter()
            .map(|flash| DynamicLight {
                origin: flash.origin,
                radius: flash.radius,
                color: flash.color,
                intensity: (1.0 - flash.age / flash.life).clamp(0.0, 1.0),
            })
            .collect()
    }
}
