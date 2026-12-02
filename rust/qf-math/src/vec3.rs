//! Three-component `f32` vectors.
//!
//! [`Vec3`] represents points, directions, or caller-defined measurements in
//! `(x, y, z)` coordinates.  It does not assign units or distinguish coordinate
//! systems; coordinate conventions are documented by the APIs that produce or
//! consume vectors.

use std::fmt;
use std::ops::{
    Add, AddAssign, Div, DivAssign, Index, IndexMut, Mul, MulAssign, Neg, Sub, SubAssign,
};

use crate::{Vec2, f32_rsqrt, f32_sqrt};

/// A three-component vector with `f32` coordinates.
///
/// `x`, `y`, and `z` have no implicit units and no distinction between points,
/// directions, or texture coordinates.  Component index order is `0`, `1`, `2`.
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Vec3 {
    /// X coordinate or first component.
    pub x: f32,
    /// Y coordinate or second component.
    pub y: f32,
    /// Z coordinate or third component.
    pub z: f32,
}

/// Creates a 3D vector from `x`, `y`, and `z`.
///
/// This is equivalent to [`Vec3::new`].
#[inline]
pub const fn vec3(x: f32, y: f32, z: f32) -> Vec3 {
    Vec3::new(x, y, z)
}

impl fmt::Debug for Vec3 {
    /// Formats the vector as `[x, y, z]`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl Vec3 {
    /// Vector `(0, 0, 0)`.
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0);
    /// Vector `(1, 1, 1)`.
    pub const ONE: Self = Self::new(1.0, 1.0, 1.0);
    /// Unit vector `(1, 0, 0)`.
    pub const X: Self = Self::new(1.0, 0.0, 0.0);
    /// Unit vector `(0, 1, 0)`.
    pub const Y: Self = Self::new(0.0, 1.0, 0.0);
    /// Unit vector `(0, 0, 1)`.
    pub const Z: Self = Self::new(0.0, 0.0, 1.0);

    /// Constructs `(x, y, z)`.
    #[inline]
    pub const fn new(x: f32, y: f32, z: f32) -> Self {
        Self { x, y, z }
    }

    /// Constructs a vector whose three components all equal `v`.
    #[inline]
    pub const fn splat(v: f32) -> Self {
        Self { x: v, y: v, z: v }
    }

    /// Constructs a vector from `[x, y, z]`.
    #[inline]
    pub const fn from_array(a: [f32; 3]) -> Self {
        Self {
            x: a[0],
            y: a[1],
            z: a[2],
        }
    }

    /// Copies the vector as `[x, y, z]`.
    #[inline]
    pub const fn to_array(self) -> [f32; 3] {
        [self.x, self.y, self.z]
    }

    /// Constructs a vector by calling `f` with component indices `0`, `1`, and `2`.
    ///
    /// The closure is called once for each index in ascending order.
    #[inline]
    pub fn from_fn(f: impl FnMut(usize) -> f32) -> Self {
        Self::from_array(std::array::from_fn(f))
    }

    /// Applies `f` separately to `x`, `y`, and `z`.
    #[inline]
    pub fn map(self, mut f: impl FnMut(f32) -> f32) -> Self {
        Self::new(f(self.x), f(self.y), f(self.z))
    }

    /// Returns the XY projection as a [`Vec2`].
    #[inline]
    pub const fn xy(self) -> Vec2 {
        Vec2::new(self.x, self.y)
    }

    /// Creates a 3D vector by appending `z` to `xy`.
    #[inline]
    pub const fn extend(xy: Vec2, z: f32) -> Self {
        Self::new(xy.x, xy.y, z)
    }

    /// Returns the three-dimensional dot product with `rhs`.
    #[inline]
    pub fn dot(self, rhs: Self) -> f32 {
        self.x * rhs.x + self.y * rhs.y + self.z * rhs.z
    }

    /// Returns the dot product of only the XY components.
    ///
    /// `z` components are ignored.
    #[inline]
    pub fn dot2(self, rhs: Self) -> f32 {
        self.x * rhs.x + self.y * rhs.y
    }

    /// Returns the right-hand cross product of `self` and `rhs`.
    ///
    /// The result follows the standard component formula:
    /// `(y1*z2-z1*y2, z1*x2-x1*z2, x1*y2-y1*x2)`.
    #[inline]
    pub fn cross(self, rhs: Self) -> Self {
        Self::new(
            self.y * rhs.z - self.z * rhs.y,
            self.z * rhs.x - self.x * rhs.z,
            self.x * rhs.y - self.y * rhs.x,
        )
    }

    /// Returns the Euclidean length `sqrt(dot(self, self))`.
    ///
    /// Overflow or non-finite components follow f32 arithmetic and may produce
    /// infinity or `NaN`.
    #[inline]
    pub fn length(self) -> f32 {
        self.dot(self).sqrt()
    }

    /// Returns an approximate Euclidean length using [`f32_sqrt`].
    ///
    /// On targets with SSE it follows the reciprocal-square-root path and may
    /// differ from [`Self::length`], which takes the square root directly.
    #[inline]
    pub fn length_fast(self) -> f32 {
        f32_sqrt(self.dot(self))
    }

    /// Returns the squared Euclidean length `dot(self, self)`.
    ///
    /// This avoids a square root and can overflow for large components.
    #[inline]
    pub fn length_squared(self) -> f32 {
        self.dot(self)
    }

    /// Returns the Euclidean length of only the XY components.
    ///
    /// `z` is ignored.
    #[inline]
    pub fn length_xy(self) -> f32 {
        self.dot2(self).sqrt()
    }

    /// Returns an approximate XY length using [`f32_sqrt`].
    ///
    /// `z` is ignored and the result may differ from [`Self::length_xy`] on
    /// targets using the SSE reciprocal-square-root instruction.
    #[inline]
    pub fn length_xy_fast(self) -> f32 {
        f32_sqrt(self.dot2(self))
    }

    /// Returns the Euclidean distance to `rhs`.
    ///
    /// It computes `(self - rhs).length()`.
    #[inline]
    pub fn distance(self, rhs: Self) -> f32 {
        (self - rhs).length()
    }

    /// Returns the squared Euclidean distance to `rhs`.
    ///
    /// It computes `(self - rhs).length_squared()` and avoids a square root.
    #[inline]
    pub fn distance_squared(self, rhs: Self) -> f32 {
        (self - rhs).length_squared()
    }

    /// Moves this vector by `scale * dir`.
    ///
    /// It is equivalent to component-wise `self + scale * dir`.
    #[inline]
    pub fn ma(self, scale: f32, dir: Self) -> Self {
        Self::new(
            self.x + scale * dir.x,
            self.y + scale * dir.y,
            self.z + scale * dir.z,
        )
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
        )
    }

    /// Returns the component-wise midpoint of `self` and `rhs`.
    ///
    /// This computes `((self.x + rhs.x) * 0.5, ...)` directly.
    #[inline]
    pub fn avg(self, rhs: Self) -> Self {
        Self::new(
            (self.x + rhs.x) * 0.5,
            (self.y + rhs.y) * 0.5,
            (self.z + rhs.z) * 0.5,
        )
    }

    /// Normalizes this vector in place and returns its original length.
    ///
    /// If the squared length is not greater than zero, including when it is
    /// `NaN`, the vector is unchanged and the returned length is `0.0`. A
    /// nonzero vector can also be unchanged if its squared length underflows.
    /// Positive squared lengths, including infinity, are scaled.
    #[inline]
    pub fn normalize(&mut self) -> f32 {
        let square = self.dot(*self);
        let mut len = 0.0;
        if square > 0.0 {
            len = square.sqrt();
            let inverse = 1.0 / len;
            self.x *= inverse;
            self.y *= inverse;
            self.z *= inverse;
        }
        len
    }

    /// Normalizes this vector in place using [`f32_rsqrt`].
    ///
    /// This does not check for a zero or negative squared length.  On SSE it
    /// uses the approximate reciprocal-square-root instruction; it may differ
    /// from [`Self::normalize`] and may produce non-finite components for
    /// degenerate inputs.
    #[inline]
    pub fn normalize_fast(&mut self) {
        let inverse_length = f32_rsqrt(self.dot(*self));
        self.x *= inverse_length;
        self.y *= inverse_length;
        self.z *= inverse_length;
    }

    /// Normalizes only the XY components and preserves `z`.
    ///
    /// The XY squared length is computed as `x*x + y*y` and the square root
    /// is computed through `f64` before conversion to `f32`.  It returns the
    /// XY length and leaves `z` unchanged.  If the XY square is exactly zero,
    /// the vector is unchanged and returns `0.0`; `NaN` or infinity follows
    /// f32/f64 arithmetic.
    #[inline]
    pub fn normalize2d(&mut self) -> f32 {
        let square = self.x * self.x + self.y * self.y;
        if square != 0.0 {
            let len = f64::from(square).sqrt() as f32;
            let inverse = 1.0 / len;
            self.x *= inverse;
            self.y *= inverse;
            return len;
        }
        0.0
    }

    /// Returns a normalized copy.
    ///
    /// If the squared length is not greater than zero, the copy is unchanged.
    /// This includes nonzero vectors whose squared length underflows to zero.
    #[inline]
    pub fn normalized(self) -> Self {
        let mut v = self;
        v.normalize();
        v
    }

    /// Returns a normalized copy, or `fallback` for a non-positive length.
    ///
    /// `fallback` is returned unchanged and is not normalized or validated.
    #[inline]
    pub fn normalized_or(self, fallback: Self) -> Self {
        let mut v = self;
        if v.normalize() > 0.0 { v } else { fallback }
    }

    /// Normalizes a copy and returns `(normalized, original_length)`.
    ///
    /// The length is `0.0` if the squared length is not greater than zero,
    /// including when it is `NaN`; in that case the copy remains unchanged.
    #[inline]
    pub fn normalize_with_len(self) -> (Self, f32) {
        let mut v = self;
        let len = v.normalize();
        (v, len)
    }

    /// Returns the component-wise minimum.
    ///
    /// Each output component is `x.min(rhs.x)`, `y.min(rhs.y)`, or
    /// `z.min(rhs.z)`.
    #[inline]
    pub fn min(self, rhs: Self) -> Self {
        Self::new(self.x.min(rhs.x), self.y.min(rhs.y), self.z.min(rhs.z))
    }

    /// Returns the component-wise maximum.
    ///
    /// Each output component is `x.max(rhs.x)`, `y.max(rhs.y)`, or
    /// `z.max(rhs.z)`.
    #[inline]
    pub fn max(self, rhs: Self) -> Self {
        Self::new(self.x.max(rhs.x), self.y.max(rhs.y), self.z.max(rhs.z))
    }

    /// Clamps each component between the corresponding `min` and `max`.
    ///
    /// # Panics
    ///
    /// Panics if a component's minimum is greater than its maximum, or either
    /// bound is `NaN`, matching [`f32::clamp`].
    #[inline]
    pub fn clamp(self, min: Self, max: Self) -> Self {
        Self::new(
            self.x.clamp(min.x, max.x),
            self.y.clamp(min.y, max.y),
            self.z.clamp(min.z, max.z),
        )
    }

    /// Returns a vector containing the absolute value of each component.
    #[inline]
    pub fn abs(self) -> Self {
        Self::new(self.x.abs(), self.y.abs(), self.z.abs())
    }

    /// Returns `true` only when all three components are exactly zero.
    ///
    /// Signed zero is considered zero.  This method uses no tolerance.
    #[inline]
    pub fn is_zero(self) -> bool {
        self.x == 0.0 && self.y == 0.0 && self.z == 0.0
    }

    /// Returns `true` when all three components are finite.
    ///
    /// `NaN` and positive or negative infinity make this return `false`.
    #[inline]
    pub fn is_finite(self) -> bool {
        self.x.is_finite() && self.y.is_finite() && self.z.is_finite()
    }

    /// Reports component-wise absolute differences no larger than `eps`.
    ///
    /// Every component must satisfy
    /// `(self[i] - rhs[i]).abs() <= eps`.  Thus a negative `eps` never matches,
    /// and `NaN` components do not match.
    #[inline]
    pub fn approx_eq(self, rhs: Self, eps: f32) -> bool {
        (self.x - rhs.x).abs() <= eps
            && (self.y - rhs.y).abs() <= eps
            && (self.z - rhs.z).abs() <= eps
    }

    /// Parses exactly three finite components separated by ASCII whitespace.
    ///
    /// Extra tokens, malformed numbers, and non-finite values such as `NaN`
    /// or infinity return `None`.
    pub fn parse(s: &str) -> Option<Self> {
        let mut parts = s.split_ascii_whitespace();
        let x = parts.next()?.parse::<f32>().ok()?;
        let y = parts.next()?.parse::<f32>().ok()?;
        let z = parts.next()?.parse::<f32>().ok()?;
        if parts.next().is_some() {
            return None;
        }
        let v = Self::new(x, y, z);
        v.is_finite().then_some(v)
    }
}

impl Index<usize> for Vec3 {
    type Output = f32;

    /// Returns component `0` for `x`, `1` for `y`, or `2` for `z`.
    ///
    /// Panics when the index is outside `0..=2`.
    #[inline]
    fn index(&self, index: usize) -> &Self::Output {
        match index {
            0 => &self.x,
            1 => &self.y,
            2 => &self.z,
            _ => panic!("Vec3 index out of bounds: {index}"),
        }
    }
}

impl IndexMut<usize> for Vec3 {
    /// Returns a mutable component reference for index `0`, `1`, or `2`.
    ///
    /// Panics when the index is outside `0..=2`.
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        match index {
            0 => &mut self.x,
            1 => &mut self.y,
            2 => &mut self.z,
            _ => panic!("Vec3 index out of bounds: {index}"),
        }
    }
}

impl Add for Vec3 {
    type Output = Self;
    /// Adds the corresponding components.
    #[inline]
    fn add(self, rhs: Self) -> Self {
        Self::new(self.x + rhs.x, self.y + rhs.y, self.z + rhs.z)
    }
}

impl AddAssign for Vec3 {
    /// Adds `rhs` component-wise to this vector.
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.x += rhs.x;
        self.y += rhs.y;
        self.z += rhs.z;
    }
}

impl Sub for Vec3 {
    type Output = Self;
    /// Subtracts the corresponding components.
    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Self::new(self.x - rhs.x, self.y - rhs.y, self.z - rhs.z)
    }
}

impl SubAssign for Vec3 {
    /// Subtracts `rhs` component-wise from this vector.
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.x -= rhs.x;
        self.y -= rhs.y;
        self.z -= rhs.z;
    }
}

impl Mul<f32> for Vec3 {
    type Output = Self;
    /// Multiplies all three components by `rhs`.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.x * rhs, self.y * rhs, self.z * rhs)
    }
}

impl Mul<Vec3> for f32 {
    type Output = Vec3;
    /// Multiplies all three components of `rhs` by this scalar.
    #[inline]
    fn mul(self, rhs: Vec3) -> Vec3 {
        Vec3::new(self * rhs.x, self * rhs.y, self * rhs.z)
    }
}

impl MulAssign<f32> for Vec3 {
    /// Multiplies all three components by `rhs` in place.
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.x *= rhs;
        self.y *= rhs;
        self.z *= rhs;
    }
}

impl Div<f32> for Vec3 {
    type Output = Self;
    /// Divides all three components by `rhs`.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div(self, rhs: f32) -> Self {
        Self::new(self.x / rhs, self.y / rhs, self.z / rhs)
    }
}

impl DivAssign<f32> for Vec3 {
    /// Divides all three components by `rhs` in place.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div_assign(&mut self, rhs: f32) {
        self.x /= rhs;
        self.y /= rhs;
        self.z /= rhs;
    }
}

impl Neg for Vec3 {
    type Output = Self;
    /// Negates all three components.
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.x, -self.y, -self.z)
    }
}

impl From<[f32; 3]> for Vec3 {
    /// Converts `[x, y, z]` into `Vec3`.
    #[inline]
    fn from(a: [f32; 3]) -> Self {
        Self::from_array(a)
    }
}

impl From<Vec3> for [f32; 3] {
    /// Converts `Vec3` into `[x, y, z]`.
    #[inline]
    fn from(v: Vec3) -> Self {
        v.to_array()
    }
}
