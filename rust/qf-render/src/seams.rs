use qf_math::Vec3;

#[derive(Clone, Debug, PartialEq)]
pub struct DynamicLight {
    pub origin: Vec3,
    pub radius: f32,
    pub color: [f32; 3],
    pub intensity: f32,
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
