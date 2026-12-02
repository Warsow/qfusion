//! Four-component `f32` vectors and homogeneous-vector helpers.
//!
//! [`Vec4`] is a general four-component container.  Its `w` field may represent
//! a homogeneous coordinate (as in 4-by-4 matrix operations), a weight, or
//! another caller-defined value; this module does not infer semantics.

use std::fmt;
use std::ops::{
    Add, AddAssign, Div, DivAssign, Index, IndexMut, Mul, MulAssign, Neg, Sub, SubAssign,
};

use crate::Vec3;

/// A four-component vector with `f32` coordinates.
///
/// Components are stored in `[x, y, z, w]` order.  Operations are
/// component-wise unless explicitly named as dot or homogeneous helpers.
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Vec4 {
    /// First component.
    pub x: f32,
    /// Second component.
    pub y: f32,
    /// Third component.
    pub z: f32,
    /// Fourth component.
    pub w: f32,
}

/// Creates a 4D vector from `x`, `y`, `z`, and `w`.
///
/// This is equivalent to [`Vec4::new`].
#[inline]
pub const fn vec4(x: f32, y: f32, z: f32, w: f32) -> Vec4 {
    Vec4::new(x, y, z, w)
}

impl fmt::Debug for Vec4 {
    /// Formats the vector as `[x, y, z, w]`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl Vec4 {
    /// Vector `(0, 0, 0, 0)`.
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0, 0.0);
    /// Vector `(1, 1, 1, 1)`.
    pub const ONE: Self = Self::new(1.0, 1.0, 1.0, 1.0);

    /// Constructs `(x, y, z, w)`.
    #[inline]
    pub const fn new(x: f32, y: f32, z: f32, w: f32) -> Self {
        Self { x, y, z, w }
    }

    /// Constructs a vector whose four components all equal `v`.
    #[inline]
    pub const fn splat(v: f32) -> Self {
        Self {
            x: v,
            y: v,
            z: v,
            w: v,
        }
    }

    /// Constructs `(v.x, v.y, v.z, w)` from a [`Vec3`] and a fourth value.
    #[inline]
    pub const fn from_vec3(v: Vec3, w: f32) -> Self {
        Self {
            x: v.x,
            y: v.y,
            z: v.z,
            w,
        }
    }

    /// Copies the XYZ components into a [`Vec3`], discarding `w`.
    #[inline]
    pub const fn xyz(self) -> Vec3 {
        Vec3::new(self.x, self.y, self.z)
    }

    /// Constructs a vector from `[x, y, z, w]`.
    #[inline]
    pub const fn from_array(a: [f32; 4]) -> Self {
        Self {
            x: a[0],
            y: a[1],
            z: a[2],
            w: a[3],
        }
    }

    /// Copies the vector as `[x, y, z, w]`.
    #[inline]
    pub const fn to_array(self) -> [f32; 4] {
        [self.x, self.y, self.z, self.w]
    }

    /// Returns the four-component dot product with `rhs`.
    ///
    /// It sums `x*x`, `y*y`, `z*z`, and `w*w` corresponding to
    /// `self.x * rhs.x + ...`.
    #[inline]
    pub fn dot(self, rhs: Self) -> f32 {
        self.x * rhs.x + self.y * rhs.y + self.z * rhs.z + self.w * rhs.w
    }

    /// Linearly interpolates component-wise toward `rhs`.
    ///
    /// It evaluates `self + t * (rhs - self)` independently for each
    /// component and does not clamp `t`.
    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(
            self.x + t * (rhs.x - self.x),
            self.y + t * (rhs.y - self.y),
            self.z + t * (rhs.z - self.z),
            self.w + t * (rhs.w - self.w),
        )
    }

    /// Returns `true` when all four components are finite.
    ///
    /// `NaN` and positive or negative infinity make this return `false`.
    #[inline]
    pub fn is_finite(self) -> bool {
        self.x.is_finite() && self.y.is_finite() && self.z.is_finite() && self.w.is_finite()
    }
}

impl Index<usize> for Vec4 {
    type Output = f32;

    /// Returns component `0` for `x`, `1` for `y`, `2` for `z`, or `3` for `w`.
    ///
    /// Panics when the index is outside `0..=3`.
    #[inline]
    fn index(&self, index: usize) -> &Self::Output {
        match index {
            0 => &self.x,
            1 => &self.y,
            2 => &self.z,
            3 => &self.w,
            _ => panic!("Vec4 index out of bounds: {index}"),
        }
    }
}

impl IndexMut<usize> for Vec4 {
    /// Returns a mutable component reference for index `0`, `1`, `2`, or `3`.
    ///
    /// Panics when the index is outside `0..=3`.
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        match index {
            0 => &mut self.x,
            1 => &mut self.y,
            2 => &mut self.z,
            3 => &mut self.w,
            _ => panic!("Vec4 index out of bounds: {index}"),
        }
    }
}

impl Add for Vec4 {
    type Output = Self;
    /// Adds the corresponding components.
    #[inline]
    fn add(self, rhs: Self) -> Self {
        Self::new(
            self.x + rhs.x,
            self.y + rhs.y,
            self.z + rhs.z,
            self.w + rhs.w,
        )
    }
}

impl AddAssign for Vec4 {
    /// Adds `rhs` component-wise to this vector.
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.x += rhs.x;
        self.y += rhs.y;
        self.z += rhs.z;
        self.w += rhs.w;
    }
}

impl Sub for Vec4 {
    type Output = Self;
    /// Subtracts the corresponding components.
    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Self::new(
            self.x - rhs.x,
            self.y - rhs.y,
            self.z - rhs.z,
            self.w - rhs.w,
        )
    }
}

impl SubAssign for Vec4 {
    /// Subtracts `rhs` component-wise from this vector.
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.x -= rhs.x;
        self.y -= rhs.y;
        self.z -= rhs.z;
        self.w -= rhs.w;
    }
}

impl Mul<f32> for Vec4 {
    type Output = Self;
    /// Multiplies all four components by `rhs`.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.x * rhs, self.y * rhs, self.z * rhs, self.w * rhs)
    }
}

impl Mul<Vec4> for f32 {
    type Output = Vec4;
    /// Multiplies all four components of `rhs` by this scalar.
    #[inline]
    fn mul(self, rhs: Vec4) -> Vec4 {
        Vec4::new(self * rhs.x, self * rhs.y, self * rhs.z, self * rhs.w)
    }
}

impl MulAssign<f32> for Vec4 {
    /// Multiplies all four components by `rhs` in place.
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.x *= rhs;
        self.y *= rhs;
        self.z *= rhs;
        self.w *= rhs;
    }
}

impl Div<f32> for Vec4 {
    type Output = Self;
    /// Divides all four components by `rhs`.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div(self, rhs: f32) -> Self {
        Self::new(self.x / rhs, self.y / rhs, self.z / rhs, self.w / rhs)
    }
}

impl DivAssign<f32> for Vec4 {
    /// Divides all four components by `rhs` in place.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div_assign(&mut self, rhs: f32) {
        self.x /= rhs;
        self.y /= rhs;
        self.z /= rhs;
        self.w /= rhs;
    }
}

impl Neg for Vec4 {
    type Output = Self;
    /// Negates all four components.
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.x, -self.y, -self.z, -self.w)
    }
}

impl From<[f32; 4]> for Vec4 {
    /// Converts `[x, y, z, w]` into `Vec4`.
    #[inline]
    fn from(a: [f32; 4]) -> Self {
        Self::from_array(a)
    }
}

impl From<Vec4> for [f32; 4] {
    /// Converts `Vec4` into `[x, y, z, w]`.
    #[inline]
    fn from(v: Vec4) -> Self {
        v.to_array()
    }
}
