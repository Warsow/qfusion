//! Shared draw descriptions passed between scene, world, model, and overlay stages.
//!
//! Types in this module are deliberately storage-only or small GPU-neutral
//! representations.  They are packed or consumed by the owning renderers later,
//! after a live `wgpu` device and queue are available.

use qf_math::Vec3;

/// Maximum number of dynamic lights packed into scene shaders.
pub const MAX_DYNAMIC_LIGHTS: usize = 4;
pub(crate) type PackedDynamicLights = [[f32; 4]; MAX_DYNAMIC_LIGHTS * 2];

/// One point light in Z-up world coordinates.
///
/// Packing uses only the brightest [`crate::seams::MAX_DYNAMIC_LIGHTS`] lights.  Brightness
/// is derived from radius, intensity, and positive RGB color components.
///
/// # Example
/// ```
/// use qf_render::DynamicLight;
/// use qf_math::Vec3;
///
/// let light = DynamicLight {
///     origin: Vec3::new(100.0, 20.0, 64.0),
///     radius: 300.0,
///     color: [1.0, 0.5, 0.25],
///     intensity: 1.0,
/// };
/// assert_eq!(light.origin, Vec3::new(100.0, 20.0, 64.0));
/// ```
#[derive(Clone, Debug, PartialEq)]
pub struct DynamicLight {
    /// Light center in Z-up world units.
    pub origin: Vec3,
    /// Maximum affected distance.  Brightness scoring clamps negative radii
    /// to zero, but the packed radius value is copied as supplied.
    pub radius: f32,
    /// Linear RGB color components.  Brightness scoring clamps negative
    /// channels to zero, but the packed RGB values are copied through the
    /// intensity without normalizing them.
    pub color: [f32; 3],
    /// Scalar brightness multiplier applied to the packed RGB channels.
    pub intensity: f32,
}

pub(crate) fn pack_dynamic_lights(lights: &[DynamicLight]) -> (PackedDynamicLights, u32) {
    let power = |light: &DynamicLight| {
        light.radius.max(0.0)
            * light.intensity.max(0.0)
            * light.color.iter().map(|color| color.max(0.0)).sum::<f32>()
    };
    let mut sorted: Vec<_> = lights.iter().collect();
    sorted.sort_by(|a, b| power(b).total_cmp(&power(a)));

    let mut packed = [[0.0; 4]; MAX_DYNAMIC_LIGHTS * 2];
    let count = sorted.len().min(MAX_DYNAMIC_LIGHTS);
    for (index, light) in sorted.into_iter().take(MAX_DYNAMIC_LIGHTS).enumerate() {
        packed[index * 2] = [light.origin.x, light.origin.y, light.origin.z, light.radius];
        let intensity = light.intensity;
        packed[index * 2 + 1] = [
            light.color[0] * intensity,
            light.color[1] * intensity,
            light.color[2] * intensity,
            0.0,
        ];
    }
    (packed, count as u32)
}

/// GPU-neutral description of a first-person view weapon.
#[derive(Clone, Debug, PartialEq)]
pub struct ViewWeaponDraw {
    /// Asset/model name or path used to resolve the weapon model.
    pub model: String,
    /// Weapon origin in Z-up engine units.
    pub origin: Vec3,
    /// Euler orientation in degrees.
    pub angles: [f32; 3],
    /// Horizontal field of view in degrees for drawing the weapon.
    pub fov_x: f32,
}

/// GPU-neutral description of a world-player model draw.
#[derive(Clone, Debug, PartialEq)]
pub struct PlayerModelDraw {
    /// Stable player/entity slot used to identify the model instance.
    pub slot: u8,
    /// Asset/model name or path used to resolve the model.
    pub model: String,
    /// Optional skin name or asset override.
    pub skin: Option<String>,
    /// Model origin in Z-up world units.
    pub origin: Vec3,
    /// Horizontal facing angle in degrees.
    pub yaw_degrees: f32,
    /// Vertical pitch angle in degrees.
    pub pitch_degrees: f32,
}

/// Application hook for drawing custom content over the HUD or world target.
///
/// Implementations receive a live device, queue, command encoder, target view,
/// and the current logical [`crate::canvas::Screen`].  They own their GPU
/// resources and must append passes or copies compatible with `encoder` and
/// `target`; the renderer submits `encoder` after invoking extensions.
pub trait OverlayExtension {
    /// Appends this extension's GPU work to `encoder`.
    ///
    /// The implementation must not finish or present `encoder`.  `screen`
    /// contains the target size and DPI scale for the current frame.
    fn render(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        encoder: &mut wgpu::CommandEncoder,
        target: &wgpu::TextureView,
        screen: crate::canvas::Screen,
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn packs_only_the_brightest_dynamic_lights() {
        let lights: Vec<_> = (1..=6)
            .map(|index| DynamicLight {
                origin: Vec3::new(index as f32, 0.0, 0.0),
                radius: index as f32 * 100.0,
                color: [1.0; 3],
                intensity: 1.0,
            })
            .collect();

        let (packed, count) = pack_dynamic_lights(&lights);

        assert_eq!(count, MAX_DYNAMIC_LIGHTS as u32);
        assert_eq!(packed[0][3], 600.0);
        assert_eq!(packed[(MAX_DYNAMIC_LIGHTS - 1) * 2][3], 300.0);
    }

    #[test]
    fn packing_applies_intensity_and_uses_radius_for_brightness() {
        let lights = [
            DynamicLight {
                origin: Vec3::X,
                radius: 1000.0,
                color: [1.0, 1.0, 1.0],
                intensity: 0.2,
            },
            DynamicLight {
                origin: Vec3::Y,
                radius: 200.0,
                color: [1.0, 0.5, 0.25],
                intensity: 1.0,
            },
        ];

        let (packed, count) = pack_dynamic_lights(&lights);

        assert_eq!(count, 2);
        assert_eq!(packed[0][0], 1.0);
        assert_eq!(packed[1], [0.2, 0.2, 0.2, 0.0]);
        assert_eq!(packed[2][1], 1.0);
    }
}
