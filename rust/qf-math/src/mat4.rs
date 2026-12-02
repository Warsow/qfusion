//! Column-major 4-by-4 matrices and camera-space projections.
//!
//! [`Mat4`] stores columns in the outer array and row components in the inner
//! array.  Matrix-vector methods use the standard product of a column vector:
//! a point can be supplied to [`Mat4::transform_point`], while an arbitrary
//! 3D direction or homogeneous vector can use [`Mat4::mul_vec4`].
//!
//! Angles passed to the rotation constructors and [`fov_y_from_x`] are radians
//! or degrees respectively as stated by each API.

use std::ops::Mul;

use crate::{Vec2, Vec3, Vec4};

/// Column-major 4-by-4 matrix.
///
/// The outer array is indexed by column and the inner array by row:
/// `m[c][r]` stores the component in column `c`, row `r`.  Multiplication
/// treats vectors as columns and applies `rhs` first, then `self`.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Mat4(
    /// Column-major components, indexed as `cols[column][row]`.
    pub [[f32; 4]; 4],
);

impl Default for Mat4 {
    /// Returns [`Mat4::IDENTITY`].
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Mat4 {
    /// 4-by-4 identity matrix.
    pub const IDENTITY: Self = Self([
        [1.0, 0.0, 0.0, 0.0],
        [0.0, 1.0, 0.0, 0.0],
        [0.0, 0.0, 1.0, 0.0],
        [0.0, 0.0, 0.0, 1.0],
    ]);

    /// 4-by-4 matrix whose components are all zero.
    pub const ZERO: Self = Self([[0.0; 4]; 4]);

    /// Creates a matrix from column-major components.
    ///
    /// `cols[c][r]` becomes the component in column `c`, row `r`.
    #[inline]
    pub const fn from_cols(cols: [[f32; 4]; 4]) -> Self {
        Self(cols)
    }

    /// Copies the column-major components into a 2D array.
    #[inline]
    pub const fn to_cols_array_2d(self) -> [[f32; 4]; 4] {
        self.0
    }

    /// Creates a pure translation matrix.
    ///
    /// The three translation components are stored in the fourth column, so
    /// [`Self::transform_point`] adds `t` to XYZ.
    #[inline]
    pub const fn from_translation(t: Vec3) -> Self {
        Self([
            [1.0, 0.0, 0.0, 0.0],
            [0.0, 1.0, 0.0, 0.0],
            [0.0, 0.0, 1.0, 0.0],
            [t.x, t.y, t.z, 1.0],
        ])
    }

    /// Creates a rotation in radians around the Z axis.
    ///
    /// Positive angles rotate `(1, 0, 0)` toward `(0, 1, 0)`.  The
    /// implementation does not validate the angle or clamp non-finite values.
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

    /// Creates a Z-rotation followed by a translation.
    ///
    /// `yaw_rad` is in radians.  [`Self::transform_point`] returns
    /// `R_z(p) + translation`, with the XY rotation performed before the
    /// translation is added.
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

    /// Multiplies this matrix by `rhs`.
    ///
    /// The product is `self * rhs`, so `rhs` is applied first and `self`
    /// second to a column vector.  Both matrices use this implementation's
    /// column-major storage.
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

    /// Multiplies this matrix by a homogeneous 4-vector.
    ///
    /// The returned `w` component is not divided out or normalized.
    #[inline]
    pub fn mul_vec4(&self, v: Vec4) -> Vec4 {
        let row = |r: usize| {
            self.0[0][r] * v.x + self.0[1][r] * v.y + self.0[2][r] * v.z + self.0[3][r] * v.w
        };
        Vec4::new(row(0), row(1), row(2), row(3))
    }

    /// Transforms an XYZ point as `(x, y, z, 1)`.
    ///
    /// The result is homogeneous: the caller must inspect or divide by `w`
    /// when needed.  This method does not project or perform perspective divide.
    #[inline]
    pub fn transform_point(&self, p: Vec3) -> Vec4 {
        let row =
            |r: usize| self.0[0][r] * p.x + self.0[1][r] * p.y + self.0[2][r] * p.z + self.0[3][r];
        Vec4::new(row(0), row(1), row(2), row(3))
    }

    /// Projects a world or transformed point into viewport pixel coordinates.
    ///
    /// The point is first [`Self::transform_point`]ed.  If its homogeneous
    /// `w` is `<= 0.01`, the method returns `None`.  Otherwise it divides XYZ
    /// by `w`, maps the X NDC coordinate from `[-1, 1]` to `[0, viewport.x]`,
    /// and maps Y from `[-1, 1]` to `[0, viewport.y]` with Y increasing down
    /// the viewport.
    ///
    /// The method does not check whether the projected point is inside the
    /// viewport or whether `w` is finite.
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

    /// Creates a right-handed look-at view matrix.
    ///
    /// `eye` is the camera position, `target` is the point viewed, and `up`
    /// supplies the world up reference.  The implementation normalizes
    /// `(target-eye)` and then `(target-eye).cross(up)`, then derives the
    /// remaining up vector with a cross product.
    ///
    /// Degenerate inputs such as coincident eye/target or a target-up vector
    /// parallel to `up` are not explicitly checked; zero or `NaN` directions
    /// may result.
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

    /// Creates a right-handed, reversed-Z perspective projection.
    ///
    /// `fov_y` is the vertical field of view in radians and `aspect` is
    /// viewport width divided by height.  The near plane maps to depth 1 and
    /// the far plane maps to depth 0.  This method does not validate `fov_y`,
    /// `aspect`, `near`, or `far`; equal near/far values produce division by
    /// zero and degenerate parameters may produce `NaN` or infinities.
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

    /// Applies [`Mat4::mul`] in `self * rhs` order.
    #[inline]
    fn mul(self, rhs: Self) -> Self::Output {
        Self::mul(&self, &rhs)
    }
}

impl From<[[f32; 4]; 4]> for Mat4 {
    /// Creates a column-major matrix from a 2D column-major array.
    #[inline]
    fn from(cols: [[f32; 4]; 4]) -> Self {
        Self(cols)
    }
}

impl From<Mat4> for [[f32; 4]; 4] {
    /// Copies the column-major components into a 2D array.
    #[inline]
    fn from(m: Mat4) -> Self {
        m.0
    }
}

/// Converts a horizontal field of view to a vertical field of view.
///
/// `fov_x_degrees` is the horizontal field of view in degrees and `aspect` is
/// width divided by height.  The returned vertical field of view is in radians.
/// This implementation does not clamp or validate either input; unusual aspect
/// ratios or non-finite values follow f32 trigonometry and arithmetic.
#[inline]
pub fn fov_y_from_x(fov_x_degrees: f32, aspect: f32) -> f32 {
    2.0 * ((fov_x_degrees.to_radians() * 0.5).tan() / aspect).atan()
}
