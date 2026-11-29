pub mod affine2d;
pub mod angles;
pub mod bounds;
pub mod mat3;
pub mod mat4;
pub mod pose;
pub mod vec2;
pub mod vec3;
pub mod vec4;

#[cfg(test)]
mod tests;

pub use affine2d::Affine2D;
pub use angles::{Angles, Basis, ViewAngles, angle_mod, angle_to_short, short_to_angle};
pub use bounds::Bounds;
pub use mat3::Mat3;
pub use mat4::{Mat4, fov_y_from_x};
pub use pose::Pose;
pub use vec2::{Vec2, vec2};
pub use vec3::{Vec3, vec3};
pub use vec4::{Vec4, vec4};

#[inline]
pub fn lerp(a: f32, b: f32, t: f32) -> f32 {
    a + t * (b - a)
}
