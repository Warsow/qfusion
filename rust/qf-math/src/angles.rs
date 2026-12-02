//! Euler angles and conversion between entity/camera angle conventions.
//!
//! [`Angles`] uses the entity/`pmove`/MD3 convention, where positive pitch
//! looks down (`-Z`) and yaw 0 is `+X`.  [`ViewAngles`] uses the
//! camera/Noclip convention, where positive pitch looks up (`+Z`).  All fields
//! and constructors in this module are in degrees except where a function
//! explicitly says otherwise.  Yaw is not automatically wrapped in every
//! constructor: use [`ViewAngles::normalize`] when a normalized camera angle is
//! required.

use std::fmt;
use std::ops::{Add, AddAssign, Index, IndexMut, Mul, MulAssign, Neg, Sub, SubAssign};

use crate::{Mat3, Vec3};

/// Three orthonormal basis directions produced from Euler angles.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Basis {
    /// Forward direction in world coordinates.
    pub forward: Vec3,
    /// Right direction in world coordinates.
    pub right: Vec3,
    /// Up direction in world coordinates.
    pub up: Vec3,
}

/// Euler angles in degrees using the entity/`pmove`/MD3 convention.
///
/// With zero angles, forward is `+X`, right is `-Y`, and up is `+Z`.  Positive
/// pitch rotates forward toward `-Z`, positive yaw advances toward `+Y`, and
/// roll rotates around the forward direction.  The components are not
/// automatically normalized or clamped.
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Angles {
    /// Pitch in degrees; positive looks down toward `-Z`.
    pub pitch: f32,
    /// Yaw in degrees; zero points along `+X` and positive yaw advances toward `+Y`.
    pub yaw: f32,
    /// Roll in degrees around the forward direction.
    pub roll: f32,
}

/// Euler angles in degrees using the camera/Noclip convention.
///
/// Positive pitch looks up toward `+Z`; yaw 0 points along `+X`, positive yaw
/// advances toward `+Y`, and roll is stored but [`ViewAngles::to_vectors`]
/// does not apply a roll rotation.
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct ViewAngles {
    /// Pitch in degrees; positive looks up toward `+Z`.
    pub pitch: f32,
    /// Yaw in degrees; zero points along `+X` and positive yaw advances toward `+Y`.
    pub yaw: f32,
    /// Roll in degrees; [`Self::normalize`] discards it and sets it to zero.
    pub roll: f32,
}

impl fmt::Debug for Angles {
    /// Formats the angles as `[pitch, yaw, roll]`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl fmt::Debug for ViewAngles {
    /// Formats the angles as `[pitch, yaw, roll]`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl Angles {
    /// All-zero entity angles.
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0);

    /// Constructs entity angles from pitch, yaw, and roll, in degrees.
    ///
    /// This stores the values unchanged; it does not normalize or validate them.
    #[inline]
    pub const fn new(pitch: f32, yaw: f32, roll: f32) -> Self {
        Self { pitch, yaw, roll }
    }

    /// Constructs entity angles with the supplied yaw and zero pitch and roll.
    #[inline]
    pub const fn from_yaw(yaw: f32) -> Self {
        Self {
            pitch: 0.0,
            yaw,
            roll: 0.0,
        }
    }

    /// Constructs entity angles from `[pitch, yaw, roll]`, in degrees.
    #[inline]
    pub const fn from_array(a: [f32; 3]) -> Self {
        Self {
            pitch: a[0],
            yaw: a[1],
            roll: a[2],
        }
    }

    /// Copies pitch, yaw, and roll into an array in that order.
    #[inline]
    pub const fn to_array(self) -> [f32; 3] {
        [self.pitch, self.yaw, self.roll]
    }

    /// Returns `true` only when pitch, yaw, and roll are all exactly zero.
    ///
    /// This comparison does not use a tolerance and treats `-0.0` as zero.
    #[inline]
    pub fn is_zero(self) -> bool {
        self.pitch == 0.0 && self.yaw == 0.0 && self.roll == 0.0
    }

    /// Returns `true` when all three components are finite.
    ///
    /// It returns `false` for `NaN` and positive or negative infinity.
    #[inline]
    pub fn is_finite(self) -> bool {
        self.pitch.is_finite() && self.yaw.is_finite() && self.roll.is_finite()
    }

    /// Linearly interpolates each component independently.
    ///
    /// This does not use shortest-angle wrapping or clamp `t`; values outside
    /// `[0, 1]` extrapolate and non-finite inputs propagate through component
    /// arithmetic.
    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(
            self.pitch + t * (rhs.pitch - self.pitch),
            self.yaw + t * (rhs.yaw - self.yaw),
            self.roll + t * (rhs.roll - self.roll),
        )
    }

    /// Converts these entity angles to the opposite-pitch camera convention.
    ///
    /// Pitch is negated and yaw and roll are copied unchanged.
    #[inline]
    pub const fn to_view(self) -> ViewAngles {
        ViewAngles::new(-self.pitch, self.yaw, self.roll)
    }

    /// Builds forward, right, and up basis vectors for these entity angles.
    ///
    /// At zero angles the basis is `(+X, -Y, +Z)`.  Roll is included; for
    /// finite angles, positive pitch points the forward vector down toward
    /// `-Z`.  Non-finite components follow the underlying trigonometric and
    /// floating-point behavior.
    pub fn to_vectors(self) -> Basis {
        let deg2rad = std::f32::consts::PI / 180.0;
        let (sin_yaw, cos_yaw) = (deg2rad * self.yaw).sin_cos();
        let (sin_pitch, cos_pitch) = (deg2rad * self.pitch).sin_cos();
        let (sin_roll, cos_roll) = if self.roll != 0.0 {
            (deg2rad * self.roll).sin_cos()
        } else {
            (0.0, 1.0)
        };
        let forward = Vec3::new(cos_pitch * cos_yaw, cos_pitch * sin_yaw, -sin_pitch);
        let t = sin_roll * sin_pitch;
        let right = Vec3::new(
            -t * cos_yaw + -cos_roll * -sin_yaw,
            -t * sin_yaw + -cos_roll * cos_yaw,
            -sin_roll * cos_pitch,
        );
        let t = cos_roll * sin_pitch;
        let up = Vec3::new(
            t * cos_yaw + -sin_roll * -sin_yaw,
            t * sin_yaw + -sin_roll * cos_yaw,
            cos_roll * cos_pitch,
        );
        Basis { forward, right, up }
    }

    /// Builds a 3-by-3 axis matrix for these entity angles.
    ///
    /// The rows are `forward`, `-right`, and `up`.  A default zero-angle axis
    /// therefore has row 0 `+X`, row 1 `+Y`, and row 2 `+Z`.
    #[inline]
    pub fn to_axis(self) -> Mat3 {
        let Basis { forward, right, up } = self.to_vectors();
        Mat3::from_rows(forward, -right, up)
    }
}

impl ViewAngles {
    /// All-zero camera angles.
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0);

    /// Constructs camera angles from pitch, yaw, and roll, in degrees.
    ///
    /// Positive pitch looks up toward `+Z`.  This stores all components
    /// unchanged and does not normalize or validate them.
    #[inline]
    pub const fn new(pitch: f32, yaw: f32, roll: f32) -> Self {
        Self { pitch, yaw, roll }
    }

    /// Constructs camera angles with the supplied yaw and zero pitch and roll.
    #[inline]
    pub const fn from_yaw(yaw: f32) -> Self {
        Self {
            pitch: 0.0,
            yaw,
            roll: 0.0,
        }
    }

    /// Constructs camera angles from `[pitch, yaw, roll]`, in degrees.
    #[inline]
    pub const fn from_array(a: [f32; 3]) -> Self {
        Self {
            pitch: a[0],
            yaw: a[1],
            roll: a[2],
        }
    }

    /// Copies pitch, yaw, and roll into an array in that order.
    #[inline]
    pub const fn to_array(self) -> [f32; 3] {
        [self.pitch, self.yaw, self.roll]
    }

    /// Returns `true` only when pitch, yaw, and roll are all exactly zero.
    ///
    /// This comparison does not use a tolerance and treats `-0.0` as zero.
    #[inline]
    pub fn is_zero(self) -> bool {
        self.pitch == 0.0 && self.yaw == 0.0 && self.roll == 0.0
    }

    /// Returns `true` when all three components are finite.
    ///
    /// It returns `false` for `NaN` and positive or negative infinity.
    #[inline]
    pub fn is_finite(self) -> bool {
        self.pitch.is_finite() && self.yaw.is_finite() && self.roll.is_finite()
    }

    /// Linearly interpolates each component independently.
    ///
    /// It does not wrap angles or clamp `t`; values outside `[0, 1]`
    /// extrapolate and non-finite inputs propagate through component
    /// arithmetic.
    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(
            self.pitch + t * (rhs.pitch - self.pitch),
            self.yaw + t * (rhs.yaw - self.yaw),
            self.roll + t * (rhs.roll - self.roll),
        )
    }

    /// Converts these camera angles to the entity-angle convention.
    ///
    /// Pitch is negated and yaw and roll are copied unchanged.
    #[inline]
    pub const fn to_entity(self) -> Angles {
        Angles::new(-self.pitch, self.yaw, self.roll)
    }

    /// Builds forward, right, and up basis vectors for these camera angles.
    ///
    /// Roll is not included in this basis.  At zero angles, forward is `+X`,
    /// right is `-Y`, and up is `+Z`; positive pitch rotates forward toward
    /// `+Z`.
    pub fn to_vectors(self) -> Basis {
        let pitch = self.pitch.to_radians();
        let yaw = self.yaw.to_radians();
        let (sin_pitch, cos_pitch) = pitch.sin_cos();
        let (sin_yaw, cos_yaw) = yaw.sin_cos();
        let forward = Vec3::new(cos_pitch * cos_yaw, cos_pitch * sin_yaw, sin_pitch);
        let right = Vec3::new(sin_yaw, -cos_yaw, 0.0);
        let up = Vec3::new(-sin_pitch * cos_yaw, -sin_pitch * sin_yaw, cos_pitch);
        Basis { forward, right, up }
    }

    /// Returns only the forward direction for these camera angles.
    ///
    /// Positive pitch points toward `+Z`; yaw 0 points along `+X`, and yaw
    /// 90 points along `+Y`.
    #[inline]
    pub fn forward(self) -> Vec3 {
        let (sin_pitch, cos_pitch) = self.pitch.to_radians().sin_cos();
        let (sin_yaw, cos_yaw) = self.yaw.to_radians().sin_cos();
        Vec3::new(cos_pitch * cos_yaw, cos_pitch * sin_yaw, sin_pitch)
    }

    /// Clamps pitch and wraps yaw for a conventional camera angle.
    ///
    /// Pitch is clamped to `[-89, 89]`, yaw is reduced with
    /// `rem_euclid(360.0)`, and roll is set to zero.  For `NaN` or infinity,
    /// the individual f32 and remainder operations follow their floating-point
    /// behavior rather than producing a guaranteed finite angle.
    #[inline]
    pub fn normalize(self) -> Self {
        Self::new(
            self.pitch.clamp(-89.0, 89.0),
            self.yaw.rem_euclid(360.0),
            0.0,
        )
    }
}

/// Encodes an angle in degrees into the low 16 bits of an integer.
///
/// The implementation scales by `65536 / 360`, casts to `i32`, and masks to
/// 16 bits.  The result is therefore in `0..=65535`.  Casting non-finite or
/// out-of-range float values follows Rust's saturating float-to-int cast
/// behavior.
#[inline]
pub fn angle_to_short(angle: f32) -> i32 {
    ((angle * 65536.0 / 360.0) as i32) & 65535
}

/// Decodes a signed 16-bit angle encoding into degrees.
///
/// A value of `-32768` decodes to `-180` degrees, `32767` is just below
/// `180` degrees, and all values use the scale `360 / 65536`.  The result is
/// converted through `f64` and then cast to `f32`.
#[inline]
pub fn short_to_angle(value: i16) -> f32 {
    (f64::from(value) * (360.0 / 65536.0)) as f32
}

/// Quantizes an angle to the crate's 16-bit degree encoding and returns it.
///
/// This first calls [`angle_to_short`] and then decodes the resulting 16-bit
/// value.  Finite ordinary values are reduced into the range `[0, 360)`;
/// non-finite inputs follow the encoding implementation's float-to-int
/// behavior and may not produce a meaningful degree value.
#[inline]
pub fn angle_mod(angle: f32) -> f32 {
    (f64::from(angle_to_short(angle)) * (360.0 / 65536.0)) as f32
}

impl Index<usize> for Angles {
    type Output = f32;
    /// Returns pitch at `0`, yaw at `1`, or roll at `2`.
    ///
    /// Panics with an out-of-bounds message for any larger index.
    #[inline]
    fn index(&self, index: usize) -> &Self::Output {
        match index {
            0 => &self.pitch,
            1 => &self.yaw,
            2 => &self.roll,
            _ => panic!("Angles index out of bounds: {index}"),
        }
    }
}

impl IndexMut<usize> for Angles {
    /// Returns a mutable pitch, yaw, or roll component reference.
    ///
    /// Panics with an out-of-bounds message for any index outside `0..=2`.
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        match index {
            0 => &mut self.pitch,
            1 => &mut self.yaw,
            2 => &mut self.roll,
            _ => panic!("Angles index out of bounds: {index}"),
        }
    }
}

impl Add for Angles {
    type Output = Self;
    /// Adds the corresponding pitch, yaw, and roll components.
    #[inline]
    fn add(self, rhs: Self) -> Self {
        Self::new(
            self.pitch + rhs.pitch,
            self.yaw + rhs.yaw,
            self.roll + rhs.roll,
        )
    }
}

impl AddAssign for Angles {
    /// Adds `rhs` component-wise to these angles.
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.pitch += rhs.pitch;
        self.yaw += rhs.yaw;
        self.roll += rhs.roll;
    }
}

impl Sub for Angles {
    type Output = Self;
    /// Subtracts the corresponding pitch, yaw, and roll components.
    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Self::new(
            self.pitch - rhs.pitch,
            self.yaw - rhs.yaw,
            self.roll - rhs.roll,
        )
    }
}

impl SubAssign for Angles {
    /// Subtracts `rhs` component-wise from these angles.
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.pitch -= rhs.pitch;
        self.yaw -= rhs.yaw;
        self.roll -= rhs.roll;
    }
}

impl Mul<f32> for Angles {
    type Output = Self;
    /// Multiplies pitch, yaw, and roll by `rhs`.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.pitch * rhs, self.yaw * rhs, self.roll * rhs)
    }
}

impl Mul<Angles> for f32 {
    type Output = Angles;
    /// Multiplies all three components of `rhs` by this scalar.
    #[inline]
    fn mul(self, rhs: Angles) -> Angles {
        Angles::new(self * rhs.pitch, self * rhs.yaw, self * rhs.roll)
    }
}

impl MulAssign<f32> for Angles {
    /// Multiplies pitch, yaw, and roll by `rhs` in place.
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.pitch *= rhs;
        self.yaw *= rhs;
        self.roll *= rhs;
    }
}

impl Neg for Angles {
    type Output = Self;
    /// Negates pitch, yaw, and roll.
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.pitch, -self.yaw, -self.roll)
    }
}

impl From<[f32; 3]> for Angles {
    /// Converts `[pitch, yaw, roll]` into `Angles`.
    #[inline]
    fn from(a: [f32; 3]) -> Self {
        Self::from_array(a)
    }
}

impl From<Angles> for [f32; 3] {
    /// Converts `Angles` into `[pitch, yaw, roll]`.
    #[inline]
    fn from(a: Angles) -> Self {
        a.to_array()
    }
}

impl Index<usize> for ViewAngles {
    type Output = f32;
    /// Returns pitch at `0`, yaw at `1`, or roll at `2`.
    ///
    /// Panics with an out-of-bounds message for any larger index.
    #[inline]
    fn index(&self, index: usize) -> &Self::Output {
        match index {
            0 => &self.pitch,
            1 => &self.yaw,
            2 => &self.roll,
            _ => panic!("ViewAngles index out of bounds: {index}"),
        }
    }
}

impl IndexMut<usize> for ViewAngles {
    /// Returns a mutable pitch, yaw, or roll component reference.
    ///
    /// Panics with an out-of-bounds message for any index outside `0..=2`.
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut Self::Output {
        match index {
            0 => &mut self.pitch,
            1 => &mut self.yaw,
            2 => &mut self.roll,
            _ => panic!("ViewAngles index out of bounds: {index}"),
        }
    }
}

impl Add for ViewAngles {
    type Output = Self;
    /// Adds the corresponding pitch, yaw, and roll components.
    #[inline]
    fn add(self, rhs: Self) -> Self {
        Self::new(
            self.pitch + rhs.pitch,
            self.yaw + rhs.yaw,
            self.roll + rhs.roll,
        )
    }
}

impl AddAssign for ViewAngles {
    /// Adds `rhs` component-wise to these angles.
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.pitch += rhs.pitch;
        self.yaw += rhs.yaw;
        self.roll += rhs.roll;
    }
}

impl Sub for ViewAngles {
    type Output = Self;
    /// Subtracts the corresponding pitch, yaw, and roll components.
    #[inline]
    fn sub(self, rhs: Self) -> Self {
        Self::new(
            self.pitch - rhs.pitch,
            self.yaw - rhs.yaw,
            self.roll - rhs.roll,
        )
    }
}

impl SubAssign for ViewAngles {
    /// Subtracts `rhs` component-wise from these angles.
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.pitch -= rhs.pitch;
        self.yaw -= rhs.yaw;
        self.roll -= rhs.roll;
    }
}

impl Mul<f32> for ViewAngles {
    type Output = Self;
    /// Multiplies pitch, yaw, and roll by `rhs`.
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.pitch * rhs, self.yaw * rhs, self.roll * rhs)
    }
}

impl Mul<ViewAngles> for f32 {
    type Output = ViewAngles;
    /// Multiplies all three components of `rhs` by this scalar.
    #[inline]
    fn mul(self, rhs: ViewAngles) -> ViewAngles {
        ViewAngles::new(self * rhs.pitch, self * rhs.yaw, self * rhs.roll)
    }
}

impl MulAssign<f32> for ViewAngles {
    /// Multiplies pitch, yaw, and roll by `rhs` in place.
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.pitch *= rhs;
        self.yaw *= rhs;
        self.roll *= rhs;
    }
}

impl Neg for ViewAngles {
    type Output = Self;
    /// Negates pitch, yaw, and roll.
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.pitch, -self.yaw, -self.roll)
    }
}

impl From<[f32; 3]> for ViewAngles {
    /// Converts `[pitch, yaw, roll]` into `ViewAngles`.
    #[inline]
    fn from(a: [f32; 3]) -> Self {
        Self::from_array(a)
    }
}

impl From<ViewAngles> for [f32; 3] {
    /// Converts `ViewAngles` into `[pitch, yaw, roll]`.
    #[inline]
    fn from(a: ViewAngles) -> Self {
        a.to_array()
    }
}
