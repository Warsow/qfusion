use crate::{Angles, Mat3, Vec3};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Pose {
    pub origin: Vec3,
    pub axis: Option<Mat3>,
}

impl Default for Pose {
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Pose {
    pub const IDENTITY: Self = Self {
        origin: Vec3::ZERO,
        axis: None,
    };

    #[inline]
    pub const fn translated(origin: Vec3) -> Self {
        Self { origin, axis: None }
    }

    #[inline]
    pub fn from_origin_angles(origin: Vec3, angles: Angles) -> Self {
        Self {
            origin,
            axis: (!angles.is_zero()).then(|| angles.to_axis()),
        }
    }

    #[inline]
    pub fn world_to_local_point(&self, point: Vec3) -> Vec3 {
        self.world_to_local_dir(point - self.origin)
    }

    #[inline]
    pub fn local_to_world_point(&self, point: Vec3) -> Vec3 {
        self.origin + self.local_to_world_dir(point)
    }

    #[inline]
    pub fn world_to_local_dir(&self, dir: Vec3) -> Vec3 {
        match self.axis {
            Some(axis) => axis.mul_vec3(dir),
            None => dir,
        }
    }

    #[inline]
    pub fn local_to_world_dir(&self, dir: Vec3) -> Vec3 {
        match self.axis {
            Some(axis) => axis.transpose_mul_vec3(dir),
            None => dir,
        }
    }
}
