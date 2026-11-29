use std::fmt;
use std::ops::{Add, AddAssign, Index, IndexMut, Mul, MulAssign, Neg, Sub, SubAssign};

use crate::{Mat3, Vec3};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Basis {
    pub forward: Vec3,
    pub right: Vec3,
    pub up: Vec3,
}

/// Euler angles in degrees where positive pitch looks down (`pmove` / entity / MD3 convention).
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Angles {
    pub pitch: f32,
    pub yaw: f32,
    pub roll: f32,
}

/// Euler angles in degrees where positive pitch looks up (camera / `NoclipPlayer` convention).
#[repr(C)]
#[derive(Clone, Copy, Default, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct ViewAngles {
    pub pitch: f32,
    pub yaw: f32,
    pub roll: f32,
}

impl fmt::Debug for Angles {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl fmt::Debug for ViewAngles {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_array(), f)
    }
}

impl Angles {
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0);

    #[inline]
    pub const fn new(pitch: f32, yaw: f32, roll: f32) -> Self {
        Self { pitch, yaw, roll }
    }

    #[inline]
    pub const fn from_yaw(yaw: f32) -> Self {
        Self {
            pitch: 0.0,
            yaw,
            roll: 0.0,
        }
    }

    #[inline]
    pub const fn from_array(a: [f32; 3]) -> Self {
        Self {
            pitch: a[0],
            yaw: a[1],
            roll: a[2],
        }
    }

    #[inline]
    pub const fn to_array(self) -> [f32; 3] {
        [self.pitch, self.yaw, self.roll]
    }

    #[inline]
    pub fn is_zero(self) -> bool {
        self.pitch == 0.0 && self.yaw == 0.0 && self.roll == 0.0
    }

    #[inline]
    pub fn is_finite(self) -> bool {
        self.pitch.is_finite() && self.yaw.is_finite() && self.roll.is_finite()
    }

    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(
            self.pitch + t * (rhs.pitch - self.pitch),
            self.yaw + t * (rhs.yaw - self.yaw),
            self.roll + t * (rhs.roll - self.roll),
        )
    }

    #[inline]
    pub const fn to_view(self) -> ViewAngles {
        ViewAngles::new(-self.pitch, self.yaw, self.roll)
    }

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

    #[inline]
    pub fn to_axis(self) -> Mat3 {
        let Basis { forward, right, up } = self.to_vectors();
        Mat3::from_rows(forward, -right, up)
    }
}

impl ViewAngles {
    pub const ZERO: Self = Self::new(0.0, 0.0, 0.0);

    #[inline]
    pub const fn new(pitch: f32, yaw: f32, roll: f32) -> Self {
        Self { pitch, yaw, roll }
    }

    #[inline]
    pub const fn from_yaw(yaw: f32) -> Self {
        Self {
            pitch: 0.0,
            yaw,
            roll: 0.0,
        }
    }

    #[inline]
    pub const fn from_array(a: [f32; 3]) -> Self {
        Self {
            pitch: a[0],
            yaw: a[1],
            roll: a[2],
        }
    }

    #[inline]
    pub const fn to_array(self) -> [f32; 3] {
        [self.pitch, self.yaw, self.roll]
    }

    #[inline]
    pub fn is_zero(self) -> bool {
        self.pitch == 0.0 && self.yaw == 0.0 && self.roll == 0.0
    }

    #[inline]
    pub fn is_finite(self) -> bool {
        self.pitch.is_finite() && self.yaw.is_finite() && self.roll.is_finite()
    }

    #[inline]
    pub fn lerp(self, rhs: Self, t: f32) -> Self {
        Self::new(
            self.pitch + t * (rhs.pitch - self.pitch),
            self.yaw + t * (rhs.yaw - self.yaw),
            self.roll + t * (rhs.roll - self.roll),
        )
    }

    #[inline]
    pub const fn to_entity(self) -> Angles {
        Angles::new(-self.pitch, self.yaw, self.roll)
    }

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

    #[inline]
    pub fn forward(self) -> Vec3 {
        let (sin_pitch, cos_pitch) = self.pitch.to_radians().sin_cos();
        let (sin_yaw, cos_yaw) = self.yaw.to_radians().sin_cos();
        Vec3::new(cos_pitch * cos_yaw, cos_pitch * sin_yaw, sin_pitch)
    }

    #[inline]
    pub fn normalize(self) -> Self {
        Self::new(
            self.pitch.clamp(-89.0, 89.0),
            self.yaw.rem_euclid(360.0),
            0.0,
        )
    }
}

#[inline]
pub fn angle_to_short(angle: f32) -> i32 {
    ((angle * 65536.0 / 360.0) as i32) & 65535
}

#[inline]
pub fn short_to_angle(value: i16) -> f32 {
    (f64::from(value) * (360.0 / 65536.0)) as f32
}

#[inline]
pub fn angle_mod(angle: f32) -> f32 {
    (f64::from(angle_to_short(angle)) * (360.0 / 65536.0)) as f32
}

impl Index<usize> for Angles {
    type Output = f32;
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
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.pitch += rhs.pitch;
        self.yaw += rhs.yaw;
        self.roll += rhs.roll;
    }
}

impl Sub for Angles {
    type Output = Self;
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
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.pitch -= rhs.pitch;
        self.yaw -= rhs.yaw;
        self.roll -= rhs.roll;
    }
}

impl Mul<f32> for Angles {
    type Output = Self;
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.pitch * rhs, self.yaw * rhs, self.roll * rhs)
    }
}

impl Mul<Angles> for f32 {
    type Output = Angles;
    #[inline]
    fn mul(self, rhs: Angles) -> Angles {
        Angles::new(self * rhs.pitch, self * rhs.yaw, self * rhs.roll)
    }
}

impl MulAssign<f32> for Angles {
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.pitch *= rhs;
        self.yaw *= rhs;
        self.roll *= rhs;
    }
}

impl Neg for Angles {
    type Output = Self;
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.pitch, -self.yaw, -self.roll)
    }
}

impl From<[f32; 3]> for Angles {
    #[inline]
    fn from(a: [f32; 3]) -> Self {
        Self::from_array(a)
    }
}

impl From<Angles> for [f32; 3] {
    #[inline]
    fn from(a: Angles) -> Self {
        a.to_array()
    }
}

impl Index<usize> for ViewAngles {
    type Output = f32;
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
    #[inline]
    fn add_assign(&mut self, rhs: Self) {
        self.pitch += rhs.pitch;
        self.yaw += rhs.yaw;
        self.roll += rhs.roll;
    }
}

impl Sub for ViewAngles {
    type Output = Self;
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
    #[inline]
    fn sub_assign(&mut self, rhs: Self) {
        self.pitch -= rhs.pitch;
        self.yaw -= rhs.yaw;
        self.roll -= rhs.roll;
    }
}

impl Mul<f32> for ViewAngles {
    type Output = Self;
    #[inline]
    fn mul(self, rhs: f32) -> Self {
        Self::new(self.pitch * rhs, self.yaw * rhs, self.roll * rhs)
    }
}

impl Mul<ViewAngles> for f32 {
    type Output = ViewAngles;
    #[inline]
    fn mul(self, rhs: ViewAngles) -> ViewAngles {
        ViewAngles::new(self * rhs.pitch, self * rhs.yaw, self * rhs.roll)
    }
}

impl MulAssign<f32> for ViewAngles {
    #[inline]
    fn mul_assign(&mut self, rhs: f32) {
        self.pitch *= rhs;
        self.yaw *= rhs;
        self.roll *= rhs;
    }
}

impl Neg for ViewAngles {
    type Output = Self;
    #[inline]
    fn neg(self) -> Self {
        Self::new(-self.pitch, -self.yaw, -self.roll)
    }
}

impl From<[f32; 3]> for ViewAngles {
    #[inline]
    fn from(a: [f32; 3]) -> Self {
        Self::from_array(a)
    }
}

impl From<ViewAngles> for [f32; 3] {
    #[inline]
    fn from(a: ViewAngles) -> Self {
        a.to_array()
    }
}
