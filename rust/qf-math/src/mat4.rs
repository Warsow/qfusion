use std::ops::Mul;

use crate::{Vec2, Vec3, Vec4};

/// Column-major 4x4 matrix.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Mat4(pub [[f32; 4]; 4]);

impl Default for Mat4 {
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Mat4 {
    pub const IDENTITY: Self = Self([
        [1.0, 0.0, 0.0, 0.0],
        [0.0, 1.0, 0.0, 0.0],
        [0.0, 0.0, 1.0, 0.0],
        [0.0, 0.0, 0.0, 1.0],
    ]);

    pub const ZERO: Self = Self([[0.0; 4]; 4]);

    #[inline]
    pub const fn from_cols(cols: [[f32; 4]; 4]) -> Self {
        Self(cols)
    }

    #[inline]
    pub const fn to_cols_array_2d(self) -> [[f32; 4]; 4] {
        self.0
    }

    #[inline]
    pub const fn from_translation(t: Vec3) -> Self {
        Self([
            [1.0, 0.0, 0.0, 0.0],
            [0.0, 1.0, 0.0, 0.0],
            [0.0, 0.0, 1.0, 0.0],
            [t.x, t.y, t.z, 1.0],
        ])
    }

    #[inline]
    pub fn from_rotation_z(angle_rad: f32) -> Self {
        let (s, c) = angle_rad.sin_cos();
        Self([
            [c, s, 0.0, 0.0],
            [-s, c, 0.0, 0.0],
            [0.0, 0.0, 1.0, 0.0],
            [0.0, 0.0, 0.0, 1.0],
        ])
    }

    #[inline]
    pub fn from_translation_rotation_z(translation: Vec3, yaw_rad: f32) -> Self {
        let (s, c) = yaw_rad.sin_cos();
        Self([
            [c, s, 0.0, 0.0],
            [-s, c, 0.0, 0.0],
            [0.0, 0.0, 1.0, 0.0],
            [translation.x, translation.y, translation.z, 1.0],
        ])
    }

    /// `self * rhs` (apply `rhs` first, then `self`).
    #[inline]
    pub fn mul(&self, rhs: &Self) -> Self {
        let mut out = [[0.0; 4]; 4];
        for (c, col) in out.iter_mut().enumerate() {
            for (r, v) in col.iter_mut().enumerate() {
                *v = (0..4).map(|k| self.0[k][r] * rhs.0[c][k]).sum();
            }
        }
        Self(out)
    }

    #[inline]
    pub fn mul_vec4(&self, v: Vec4) -> Vec4 {
        let row = |r: usize| {
            self.0[0][r] * v.x + self.0[1][r] * v.y + self.0[2][r] * v.z + self.0[3][r] * v.w
        };
        Vec4::new(row(0), row(1), row(2), row(3))
    }

    #[inline]
    pub fn transform_point(&self, p: Vec3) -> Vec4 {
        let row =
            |r: usize| self.0[0][r] * p.x + self.0[1][r] * p.y + self.0[2][r] * p.z + self.0[3][r];
        Vec4::new(row(0), row(1), row(2), row(3))
    }

    /// Screen position of a world point, or `None` when behind the camera (`w <= 0.01`).
    #[inline]
    pub fn project_point(&self, p: Vec3, viewport: Vec2) -> Option<Vec2> {
        let clip = self.transform_point(p);
        if clip.w <= 0.01 {
            return None;
        }
        let x = clip.x / clip.w;
        let y = clip.y / clip.w;
        Some(Vec2::new(
            (x * 0.5 + 0.5) * viewport.x,
            (0.5 - y * 0.5) * viewport.y,
        ))
    }

    #[inline]
    pub fn look_at_rh(eye: Vec3, target: Vec3, up: Vec3) -> Self {
        let forward = (target - eye).normalized();
        let right = forward.cross(up).normalized();
        let up = right.cross(forward);
        Self([
            [right.x, up.x, -forward.x, 0.0],
            [right.y, up.y, -forward.y, 0.0],
            [right.z, up.z, -forward.z, 0.0],
            [-right.dot(eye), -up.dot(eye), forward.dot(eye), 1.0],
        ])
    }

    /// Right-handed reversed-Z perspective: the near plane maps to depth 1 and the far plane to 0.
    #[inline]
    pub fn perspective_rh_reversed_z(fov_y: f32, aspect: f32, near: f32, far: f32) -> Self {
        let f = 1.0 / (fov_y * 0.5).tan();
        let mut m = [[0.0; 4]; 4];
        m[0][0] = f / aspect;
        m[1][1] = f;
        m[2][2] = near / (far - near);
        m[2][3] = -1.0;
        m[3][2] = near * far / (far - near);
        Self(m)
    }
}

impl Mul for Mat4 {
    type Output = Self;

    #[inline]
    fn mul(self, rhs: Self) -> Self::Output {
        Self::mul(&self, &rhs)
    }
}

impl From<[[f32; 4]; 4]> for Mat4 {
    #[inline]
    fn from(cols: [[f32; 4]; 4]) -> Self {
        Self(cols)
    }
}

impl From<Mat4> for [[f32; 4]; 4] {
    #[inline]
    fn from(m: Mat4) -> Self {
        m.0
    }
}

/// Vertical field of view in radians for a horizontal one in degrees at the given aspect ratio.
#[inline]
pub fn fov_y_from_x(fov_x_degrees: f32, aspect: f32) -> f32 {
    2.0 * ((fov_x_degrees.to_radians() * 0.5).tan() / aspect).atan()
}
