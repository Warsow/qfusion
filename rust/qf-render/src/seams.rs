use qf_math::Vec3;

pub const MAX_DYNAMIC_LIGHTS: usize = 4;
pub(crate) type PackedDynamicLights = [[f32; 4]; MAX_DYNAMIC_LIGHTS * 2];

#[derive(Clone, Debug, PartialEq)]
pub struct DynamicLight {
    pub origin: Vec3,
    pub radius: f32,
    pub color: [f32; 3],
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

#[derive(Clone, Debug, PartialEq)]
pub struct ViewWeaponDraw {
    pub model: String,
    pub origin: Vec3,
    pub angles: [f32; 3],
    pub fov_x: f32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct PlayerModelDraw {
    pub slot: u8,
    pub model: String,
    pub skin: Option<String>,
    pub origin: Vec3,
    pub yaw_degrees: f32,
    pub pitch_degrees: f32,
}

pub trait OverlayExtension {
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
