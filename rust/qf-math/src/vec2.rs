//! Two-component `f32` vectors.
//!
//! [`Vec2`] provides component-wise construction and arithmetic for points,
//! directions, UV coordinates, or other caller-defined 2D values.  It does not
//! assign units or distinguish points from vectors.

use std::fmt;
use std::ops::{
    Add, AddAssign, Div, DivAssign, Index, IndexMut, Mul, MulAssign, Neg, Sub, SubAssign,
};

/// A two-component vector with `f32` coordinates.
///
/// `x` is component zero and `y` component one.  The type supports component
/// indexing, scalar and vector arithmetic, interpolation, and parsing.
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Vec2 {
    /// First component.
    pub x: f32,
    /// Second component.
    pub y: f32,
}

/// Creates a 2D vector from `x` and `y`.
///
/// This is a concise convenience constructor equivalent to
/// [`Vec2::new`].
#[inline]
pub const fn vec2(x: f32, y: f32) -> Vec2 {
    Vec2::new(x, y)
}

impl fmt::Debug for Vec2 {
    /// Formats the vector as `[x, y]`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl Vec2 {
    /// Vector `(0, 0)`.
    pub const ZERO: Self = Self::new(0.0, 0.0);
    /// Vector `(1, 1)`.
    pub const ONE: Self = Self::new(1.0, 1.0);
    /// Unit vector `(1, 0)`.
    pub const X: Self = Self::new(1.0, 0.0);
    /// Unit vector `(0, 1)`.
    pub const Y: Self = Self::new(0.0, 1.0);

    /// Constructs `(x, y)`.
    #[inline]
    pub const fn new(x: f32, y: f32) -> Self {
        Self { x, y }
    }

    /// Constructs a vector whose two components both equal `v`.
    #[inline]
    pub const fn splat(v: f32) -> Self {
        Self { x: v, y: v }
    }

    /// Constructs a vector from `[x, y]`.
    #[inline]
    pub const fn from_array(a: [f32; 2]) -> Self {
        Self { x: a[0], y: a[1] }
    }

    /// Copies the vector as `[x, y]`.
    #[inline]
    pub const fn to_array(self) -> [f32; 2] {
        [self.x, self.y]
    }

    /// Constructs a vector by calling `f` with component indices `0` and `1`.
    ///
    /// The closure is called once for each index in ascending order.
    #[inline]
    pub fn from_fn(f: impl FnMut(usize) -> f32) -> Self {
        Self::from_array(std::array::from_fn(f))
    }

    /// Applies `f` separately to `x` and `y`.
    #[inline]
    pub fn map(self, mut f: impl FnMut(f32) -> f32) -> Self {
        Self::new(f(self.x), f(self.y))
    }

    /// Returns the Euclidean dot product `self.x * rhs.x + self.y * rhs.y`.
    #[inline]
    pub fn dot(self, rhs: Self) -> f32 {
        self.x * rhs.x + self.y * rhs.y
    }

    /// Returns the 2D perpendicular dot product `self.x * rhs.y - self.y * rhs.x`.
    ///
    /// This is also the signed z component of the 3D cross product of the
    /// vectors extended with zero z coordinates.
    #[inline]
    pub fn perp_dot(self, rhs: Self) -> f32 {
        self.x * rhs.y - self.y * rhs.x
    }

    /// Returns the Euclidean length `sqrt(dot(self, self))`.
    ///
    /// Overflow or negative intermediate values follow f32 arithmetic and may
    /// produce infinity or `NaN`.
    #[inline]
    pub fn length(self) -> f32 {
        self.dot(self).sqrt()
    }

    /// Returns the squared Euclidean length `dot(self, self)`.
    ///
    /// This avoids a square root but can overflow for large components.
    #[inline]
    pub fn length_squared(self) -> f32 {
        self.dot(self)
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
        }
        len
    }

    /// Returns a normalized copy.
    ///
    /// If the squared length is not greater than zero, the copy is unchanged.
    /// This includes nonzero vectors whose squared length underflows to zero.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_math::Vec2;
    ///
    /// let tiny = Vec2::new(1.0e-30, 0.0);
    /// assert_eq!(tiny.normalized(), tiny);
    /// ```
    #[inline]
    pub fn normalized(self) -> Self {
        let mut v = self;
        v.normalize();
        v
    }

    /// Returns a normalized copy, or `fallback` for a non-positive length.
    ///
    /// `fallback` is returned unchanged; it is not normalized or validated.
    #[inline]
    pub fn normalized_or(self, fallback: Self) -> Self {
        let mut v = self;
        if v.normalize() > 0.0 { v } else { fallback }
    }

    /// Linearly interpolates component-wise toward `rhs`.
    ///
    /// It evaluates `self + t * (rhs - self)` independently for each
    /// component and does not clamp `t`.
    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(self.x + t * (rhs.x - self.x), self.y + t * (rhs.y - self.y))
    }

    /// Returns the component-wise minimum.
    ///
    /// Each output component is `x.min(rhs.x)` or `y.min(rhs.y)`.
    #[inline]
    pub fn min(self, rhs: Self) -> Self {
        Self::new(self.x.min(rhs.x), self.y.min(rhs.y))
    }

    /// Returns the component-wise maximum.
    ///
    /// Each output component is `x.max(rhs.x)` or `y.max(rhs.y)`.
    #[inline]
    pub fn max(self, rhs: Self) -> Self {
        Self::new(self.x.max(rhs.x), self.y.max(rhs.y))
    }

    /// Clamps each component between the corresponding `min` and `max`.
    ///
    /// # Panics
    ///
    /// Panics if a component's minimum is greater than its maximum, or either
    /// bound is `NaN`, matching [`f32::clamp`].
    #[inline]
    pub fn clamp(self, min: Self, max: Self) -> Self {
        Self::new(self.x.clamp(min.x, max.x), self.y.clamp(min.y, max.y))
    }

    /// Returns a vector containing the absolute value of each component.
    #[inline]
    pub fn abs(self) -> Self {
        Self::new(self.x.abs(), self.y.abs())
    }

    /// Returns `true` only when both components are exactly zero.
    ///
    /// Signed zero is considered zero.  This method uses no tolerance.
    #[inline]
    pub fn is_zero(self) -> bool {
        self.x == 0.0 && self.y == 0.0
    }

    /// Returns `true` when both components are finite.
    ///
    /// `NaN` and positive or negative infinity make this return `false`.
    #[inline]
    pub fn is_finite(self) -> bool {
        self.x.is_finite() && self.y.is_finite()
    }

    /// Parses exactly two finite components separated by ASCII whitespace.
    ///
    /// Extra tokens, malformed numbers, and non-finite values such as `NaN`
    /// or infinity return `None`.
    pub fn parse(s: &str) -> Option<Self> {
        let mut parts = s.split_ascii_whitespace();
        let x = parts.next()?.parse::<f32>().ok()?;
        let y = parts.next()?.parse::<f32>().ok()?;
        if parts.next().is_some() {
            return None;
        }
        let v = Self::new(x, y);
        v.is_finite().then_some(v)
    }
}

impl Index<usize> for Vec2 {
    type Output = f32;

    /// Returns component `0` for `x` and `1` for `y`.
    ///
    /// Panics when the index is not `0` or `1`.
    #[inline]
    fn index(&self, index: usize) -> &Self::Output {
        match index {
            0 => &self.x,
            1 => &self.y,
            _ => panic!("Vec2 index out of bounds: {index}"),
        }
    }
}

impl IndexMut<usize> for Vec2 {
    /// Returns a mutable component reference for index `0` or `1`.
    ///
    /// Panics when the index is not `0` or `1`.
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        match index {
            0 => &mut self.x,
            1 => &mut self.y,
            _ => panic!("Vec2 index out of bounds: {index}"),
        }
    }
}

impl Add for Vec2 {
    type Output = Self;
    /// Adds the corresponding components.
    #[inline]
    fn add(self, rhs: Self) -> Self {
        Self::new(self.x + rhs.x, self.y + rhs.y)
    }
}

impl AddAssign for Vec2 {
    /// Adds `rhs` component-wise to this vector.
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.x += rhs.x;
        self.y += rhs.y;
    }
}

impl Sub for Vec2 {
    type Output = Self;
    /// Subtracts the corresponding components.
    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Self::new(self.x - rhs.x, self.y - rhs.y)
    }
}

impl SubAssign for Vec2 {
    /// Subtracts `rhs` component-wise from this vector.
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.x -= rhs.x;
        self.y -= rhs.y;
    }
}

impl Mul<f32> for Vec2 {
    type Output = Self;
    /// Multiplies both components by `rhs`.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.x * rhs, self.y * rhs)
    }
}

impl Mul<Vec2> for f32 {
    type Output = Vec2;
    /// Multiplies both components of `rhs` by this scalar.
    #[inline]
    fn mul(self, rhs: Vec2) -> Vec2 {
        Vec2::new(self * rhs.x, self * rhs.y)
    }
}

impl MulAssign<f32> for Vec2 {
    /// Multiplies both components by `rhs` in place.
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.x *= rhs;
        self.y *= rhs;
    }
}

impl Div<f32> for Vec2 {
    type Output = Self;
    /// Divides both components by `rhs`.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div(self, rhs: f32) -> Self {
        Self::new(self.x / rhs, self.y / rhs)
    }
}

impl DivAssign<f32> for Vec2 {
    /// Divides both components by `rhs` in place.
    ///
    /// Division follows f32 arithmetic and is not checked for zero or
    /// non-finite divisors.
    #[inline]
    fn div_assign(&mut self, rhs: f32) {
        self.x /= rhs;
        self.y /= rhs;
    }
}

impl Neg for Vec2 {
    type Output = Self;
    /// Negates both components.
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.x, -self.y)
    }
}

impl From<[f32; 2]> for Vec2 {
    /// Converts `[x, y]` into `Vec2`.
    #[inline]
    fn from(a: [f32; 2]) -> Self {
        Self::from_array(a)
    }
}

impl From<Vec2> for [f32; 2] {
    /// Converts `Vec2` into `[x, y]`.
    #[inline]
    fn from(v: Vec2) -> Self {
        v.to_array()
    }
}
