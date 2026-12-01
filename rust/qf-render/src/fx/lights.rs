//! Short-lived render-only light effects.

use qf_math::Vec3;

use crate::DynamicLight;

pub const EXPLOSION_LIGHT_COLOR: [f32; 3] = [1.0, 0.75, 0.4];
pub const EXPLOSION_LIGHT_SECONDS: f32 = 0.6;
pub const EXPLOSION_LIGHT_MIN_RADIUS: f32 = 160.0;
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
    pub fn explosion(&mut self, origin: Vec3, radius: f32) {
        self.flashes.push(FlashLight {
            origin,
            radius: radius.max(EXPLOSION_LIGHT_MIN_RADIUS),
            color: EXPLOSION_LIGHT_COLOR,
            age: 0.0,
            life: EXPLOSION_LIGHT_SECONDS,
        });
    }

    pub fn advance(&mut self, dt: f32) {
        for flash in &mut self.flashes {
            flash.age += dt;
        }
        self.flashes.retain(|flash| flash.age < flash.life);
    }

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
