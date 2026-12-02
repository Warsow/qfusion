//! Origin-and-orientation poses.
//!
//! A [`Pose`] combines a world-space origin with an optional orthonormal
//! orientation basis.  Points receive the translation; directions do not.
//! [`Pose::axis`] is stored as a 3-by-3 matrix whose rows are the local basis
//! axes used by the point and direction conversion methods.

use crate::{Angles, Mat3, Vec3};

/// A rigid pose consisting of an origin and an optional orientation axis.
///
/// `axis` is not required for a translated pose.  For a pose made from
/// [`Angles`], the matrix is present except when the angles are exactly zero.
/// This type performs no matrix inversion: [`Self::world_to_local_dir`] applies
/// `axis` directly and [`Self::local_to_world_dir`] applies its transpose,
/// which is the inverse only for an orthonormal basis.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Pose {
    /// World-space position of the pose origin.
    pub origin: Vec3,
    /// Optional orientation matrix; `None` represents no rotation.
    pub axis: Option<Mat3>,
}

impl Default for Pose {
    /// Returns [`Pose::IDENTITY`].
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Pose {
    /// Identity pose at the origin with no orientation.
    pub const IDENTITY: Self = Self {
        origin: Vec3::ZERO,
        axis: None,
    };

    /// Creates a pose with the supplied origin and no orientation.
    ///
    /// This is equivalent to an identity pose with `origin` replaced.
    #[inline]
    pub const fn translated(origin: Vec3) -> Self {
        Self { origin, axis: None }
    }

    /// Creates a pose from a world-space origin and entity [`Angles`].
    ///
    /// Exactly zero angles leave [`Self::axis`] as `None`; otherwise it stores
    /// `angles.to_axis()`.  The comparison for zero is exact, not tolerant.
    #[inline]
    pub fn from_origin_angles(origin: Vec3, angles: Angles) -> Self {
        Self {
            origin,
            axis: (!angles.is_zero()).then(|| angles.to_axis()),
        }
    }

    /// Converts a world-space point to local coordinates.
    ///
    /// The origin is subtracted first, and the optional axis is then applied
    /// as [`Mat3::mul_vec3`].  With no axis this is simply `point - origin`.
    #[inline]
    pub fn world_to_local_point(&self, point: Vec3) -> Vec3 {
        self.world_to_local_dir(point - self.origin)
    }

    /// Converts a local-space point to world coordinates.
    ///
    /// The optional axis is applied by [`Mat3::transpose_mul_vec3`] before the
    /// origin is added.
    #[inline]
    pub fn local_to_world_point(&self, point: Vec3) -> Vec3 {
        self.origin + self.local_to_world_dir(point)
    }

    /// Converts a world-space direction to local coordinates.
    ///
    /// This ignores the pose origin and applies `axis.mul_vec3(dir)` when an
    /// axis is present.  For an orthonormal basis this is the inverse
    /// orientation; no orthogonality validation is performed.
    #[inline]
    pub fn world_to_local_dir(&self, dir: Vec3) -> Vec3 {
        match self.axis {
            Some(axis) => axis.mul_vec3(dir),
            None => dir,
        }
    }

    /// Converts a local-space direction to world coordinates.
    ///
    /// This ignores the pose origin and applies
    /// `axis.transpose_mul_vec3(dir)` when an axis is present.  For an
    /// orthonormal axis this reverses [`Self::world_to_local_dir`].
    #[inline]
    pub fn local_to_world_dir(&self, dir: Vec3) -> Vec3 {
        match self.axis {
            Some(axis) => axis.transpose_mul_vec3(dir),
            None => dir,
        }
    }
}
