//! Two-dimensional affine transforms for UV and other normalized 2D
//! coordinates.
//!
//! Matrices use six `f32` values in row-major storage:
//! `[m00, m01, m10, m11, t0, t1]`. These are three two-component rows
//! multiplied by the row vector `(u, v, 1)`. [`Affine2D::transform_uv`] applies
//! the matrix as `u' = u*m00 + v*m10 + t0` and
//! `v' = u*m01 + v*m11 + t1`.  There is no clipping or normalization of the
//! input or output; UV coordinates outside the usual `[0, 1]` range remain
//! valid and are simply transformed.

use std::ops::Mul;

use crate::Vec2;

/// Row-major 3-by-2 affine texture matrix for row vectors.
///
/// Storage is `[m00, m01, m10, m11, t0, t1]`.  The first two rows are the
/// linear terms and the final pair are the translation terms.  For
/// `(u, v)`, the transform is `u' = u*m00 + v*m10 + t0` and
/// `v' = u*m01 + v*m11 + t1`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Affine2D(
    /// Six matrix components in `[m00, m01, m10, m11, t0, t1]` order.
    pub [f32; 6],
);

impl Default for Affine2D {
    /// Returns the identity transform.
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Affine2D {
    /// Identity transform, represented by `[1, 0, 0, 1, 0, 0]`.
    pub const IDENTITY: Self = Self([1.0, 0.0, 0.0, 1.0, 0.0, 0.0]);

    /// Creates a transform from the six components in
    /// `[m00, m01, m10, m11, t0, t1]` order.
    #[inline]
    pub const fn from_array(a: [f32; 6]) -> Self {
        Self(a)
    }

    /// Copies the six stored components into an array.
    #[inline]
    pub const fn to_array(self) -> [f32; 6] {
        self.0
    }

    /// Creates a pure translation by `(tx, ty)`.
    ///
    /// This does not affect the linear scale and rotation terms.
    #[inline]
    pub const fn translation(tx: f32, ty: f32) -> Self {
        Self([1.0, 0.0, 0.0, 1.0, tx, ty])
    }

    /// Creates a scale about the origin with factors `sx` and `sy`.
    ///
    /// Negative factors reflect the corresponding UV axis; no factor is
    /// clamped or validated.
    #[inline]
    pub const fn scale(sx: f32, sy: f32) -> Self {
        Self([sx, 0.0, 0.0, sy, 0.0, 0.0])
    }

    /// Creates a rotation in degrees around the UV-space center `(0.5, 0.5)`.
    ///
    /// The implementation evaluates `-deg` in radians before taking sine and
    /// cosine and leaves coordinates outside `[0, 1]` unaffected apart from
    /// the same affine transformation.  It does not validate `deg` or clamp
    /// non-finite values.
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

    /// Creates a uniform scale around the UV-space center `(0.5, 0.5)`.
    ///
    /// A factor of one is the identity, zero collapses both coordinates to
    /// `0.5`, and a negative factor reflects through the center.  The value is
    /// not clamped or validated.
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

    /// Multiplies this transform by `next`.
    ///
    /// The result applies `self` first and `next` second. Floating-point
    /// rounding can differ from applying the transforms separately.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_math::{Affine2D, vec2};
    ///
    /// let transform = Affine2D::scale(2.0, 3.0)
    ///     .then(Affine2D::translation(4.0, 5.0));
    /// assert_eq!(transform.transform_uv(vec2(1.0, 2.0)), vec2(6.0, 11.0));
    /// ```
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

    /// Applies this affine transform to a UV/vector point.
    ///
    /// The result is:
    ///
    /// ```text
    /// (u*m00 + v*m10 + t0, u*m01 + v*m11 + t1)
    /// ```
    ///
    /// The method performs no special-case or out-of-range handling.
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

    /// Returns [`Affine2D::then`] applied in the same `self * rhs` order.
    #[inline]
    fn mul(self, rhs: Self) -> Self::Output {
        self.then(rhs)
    }
}
