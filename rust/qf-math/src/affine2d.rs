use std::ops::Mul;

use crate::Vec2;

/// Row-major 2x3 texture matrix `[m00, m01, m10, m11, t0, t1]`: `s' = s*m00 + t*m10 + t0`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Affine2D(pub [f32; 6]);

impl Default for Affine2D {
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Affine2D {
    pub const IDENTITY: Self = Self([1.0, 0.0, 0.0, 1.0, 0.0, 0.0]);

    #[inline]
    pub const fn from_array(a: [f32; 6]) -> Self {
        Self(a)
    }

    #[inline]
    pub const fn to_array(self) -> [f32; 6] {
        self.0
    }

    #[inline]
    pub const fn translation(tx: f32, ty: f32) -> Self {
        Self([1.0, 0.0, 0.0, 1.0, tx, ty])
    }

    #[inline]
    pub const fn scale(sx: f32, sy: f32) -> Self {
        Self([sx, 0.0, 0.0, sy, 0.0, 0.0])
    }

    #[inline]
    pub fn rotation_around_center(deg: f32) -> Self {
        let (s, c) = (-deg).to_radians().sin_cos();
        Self([
            c,
            s,
            -s,
            c,
            0.5 - 0.5 * c + 0.5 * s,
            0.5 - 0.5 * s - 0.5 * c,
        ])
    }

    #[inline]
    pub fn stretch_around_center(factor: f32) -> Self {
        Self([
            factor,
            0.0,
            0.0,
            factor,
            0.5 - 0.5 * factor,
            0.5 - 0.5 * factor,
        ])
    }

    #[inline]
    pub fn then(self, next: Self) -> Self {
        let a = self.0;
        let b = next.0;
        Self([
            a[0] * b[0] + a[1] * b[2],
            a[0] * b[1] + a[1] * b[3],
            a[2] * b[0] + a[3] * b[2],
            a[2] * b[1] + a[3] * b[3],
            a[4] * b[0] + a[5] * b[2] + b[4],
            a[4] * b[1] + a[5] * b[3] + b[5],
        ])
    }

    #[inline]
    pub fn transform_uv(self, uv: Vec2) -> Vec2 {
        let m = self.0;
        Vec2::new(
            uv.x * m[0] + uv.y * m[2] + m[4],
            uv.x * m[1] + uv.y * m[3] + m[5],
        )
    }
}

impl Mul for Affine2D {
    type Output = Self;

    #[inline]
    fn mul(self, rhs: Self) -> Self::Output {
        self.then(rhs)
    }
}
