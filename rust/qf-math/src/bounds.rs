//! Axis-aligned 3D bounds and segment tests.
//!
//! [`Bounds`] stores inclusive minimum and maximum corners in the same
//! coordinate system as the vectors passed to it.  Units are caller-defined;
//! construction and padding do not perform unit conversion.

use crate::Vec3;

/// Axis-aligned bounding box in 3D space.
///
/// `mins` and `maxs` are lower and upper corner coordinates respectively.
/// The methods assume that each `mins` component is no greater than the
/// corresponding `maxs` component, but constructors do not validate or repair
/// inverted boxes.  Units are inherited from `Vec3` values.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Bounds {
    /// Minimum coordinate on each axis.
    pub mins: Vec3,
    /// Maximum coordinate on each axis.
    pub maxs: Vec3,
}

impl Default for Bounds {
    /// Returns [`Bounds::ZERO`].
    #[inline]
    fn default() -> Self {
        Self::ZERO
    }
}

impl Bounds {
    /// Box with both corners at the origin.
    pub const ZERO: Self = Self {
        mins: Vec3::ZERO,
        maxs: Vec3::ZERO,
    };

    /// Empty bounds that contain no points.
    ///
    /// `mins` is positive infinity and `maxs` is negative infinity on every
    /// axis.  [`Self::encapsulate_point`] and [`Self::encapsulate_bounds`] are
    /// intended to replace these sentinels with a real box; ordinary queries
    /// on `EMPTY` itself may return values that are inconsistent with a normal
    /// bound.
    pub const EMPTY: Self = Self {
        mins: Vec3::splat(f32::INFINITY),
        maxs: Vec3::splat(f32::NEG_INFINITY),
    };

    /// Creates a box from explicit minimum and maximum corners.
    ///
    /// Components are stored unchanged.  There is no check that `mins <= maxs`
    /// on every axis.
    #[inline]
    pub const fn new(mins: Vec3, maxs: Vec3) -> Self {
        Self { mins, maxs }
    }

    /// Creates a box by adding origin-relative `mins` and `maxs` offsets.
    ///
    /// The result has corners `origin + mins` and `origin + maxs`; offsets are
    /// not rotated or transformed.
    #[inline]
    pub fn at(origin: Vec3, mins: Vec3, maxs: Vec3) -> Self {
        Self {
            mins: origin + mins,
            maxs: origin + maxs,
        }
    }

    /// Returns the component-wise midpoint of the two corners.
    #[inline]
    pub fn center(&self) -> Vec3 {
        (self.mins + self.maxs) * 0.5
    }

    /// Returns `maxs - mins`, the signed size along each axis.
    ///
    /// A normally oriented box has non-negative components; an inverted box
    /// may have negative components.
    #[inline]
    pub fn size(&self) -> Vec3 {
        self.maxs - self.mins
    }

    /// Returns half of [`Self::size`].
    ///
    /// This is the signed half-size from the center toward each maximum
    /// corner.
    #[inline]
    pub fn extents(&self) -> Vec3 {
        (self.maxs - self.mins) * 0.5
    }

    /// Expands both sides of the box component-wise.
    ///
    /// The minimum corner is moved down by `pad` and the maximum corner is
    /// moved up by `pad`.  Negative padding contracts the box.
    #[inline]
    pub fn expanded(&self, pad: Vec3) -> Self {
        Self {
            mins: self.mins - pad,
            maxs: self.maxs + pad,
        }
    }

    /// Expands both sides of the box by the same scalar `pad`.
    ///
    /// Negative padding contracts the box on every axis.
    #[inline]
    pub fn expanded_scalar(&self, pad: f32) -> Self {
        self.expanded(Vec3::splat(pad))
    }

    /// Extends this box to include `point`.
    ///
    /// Both corners are updated component-wise with minimum and maximum
    /// values.  This can initialize [`Self::EMPTY`] or grow an existing bound.
    #[inline]
    pub fn encapsulate_point(&mut self, point: Vec3) {
        self.mins = self.mins.min(point);
        self.maxs = self.maxs.max(point);
    }

    /// Extends this box to include `other`.
    ///
    /// It computes the component-wise union of the two bounds and returns no
    /// result: the current box is updated in place.
    #[inline]
    pub fn encapsulate_bounds(&mut self, other: Self) {
        self.mins = self.mins.min(other.mins);
        self.maxs = self.maxs.max(other.maxs);
    }

    /// Reports whether this box and `other` overlap or merely touch.
    ///
    /// The test is inclusive on every axis, so boxes sharing a face, edge, or
    /// point are considered intersecting.
    #[inline]
    pub fn intersects(&self, other: &Self) -> bool {
        (0..3)
            .all(|axis| self.mins[axis] <= other.maxs[axis] && self.maxs[axis] >= other.mins[axis])
    }

    /// Reports whether the interiors of this box and `other` overlap.
    ///
    /// The test is strict on every axis, so touching at a face, edge, or point
    /// is not an overlap.
    #[inline]
    pub fn overlaps_open(&self, other: &Self) -> bool {
        (0..3).all(|axis| self.mins[axis] < other.maxs[axis] && self.maxs[axis] > other.mins[axis])
    }

    /// Reports whether `point` lies on or inside the box.
    ///
    /// This inclusive test uses `>=` for `mins` and `<=` for `maxs` on every
    /// axis.
    #[inline]
    pub fn contains(&self, point: Vec3) -> bool {
        (0..3).all(|axis| point[axis] >= self.mins[axis] && point[axis] <= self.maxs[axis])
    }

    /// Reports whether `point` lies strictly inside the box.
    ///
    /// Points on any minimum or maximum face are excluded.
    #[inline]
    pub fn contains_open(&self, point: Vec3) -> bool {
        (0..3).all(|axis| point[axis] > self.mins[axis] && point[axis] < self.maxs[axis])
    }

    /// Finds the entry fraction of a segment into the box.
    ///
    /// The returned value is in `[0, 1]` and parameterizes `start + t*(end -
    /// start)`.  A segment already inside the box can return `0.0` rather than
    /// a fraction based on a physical distance.  An axis with a segment
    /// component whose absolute delta is less than `1e-9` is treated as
    /// parallel; it misses if `start` is outside that axis.
    ///
    /// The box is inclusive, so endpoints on a face count as hits.  Returns
    /// `None` if the segment misses or if the slab intervals become
    /// disjoint.  No distance, exit fraction, or surface normal is returned.
    pub fn intersect_segment(&self, start: Vec3, end: Vec3) -> Option<f32> {
        let (mut near, mut far) = (0.0_f32, 1.0_f32);
        for axis in 0..3 {
            let delta = end[axis] - start[axis];
            if delta.abs() < 1e-9 {
                if start[axis] < self.mins[axis] || start[axis] > self.maxs[axis] {
                    return None;
                }
                continue;
            }
            let mut t0 = (self.mins[axis] - start[axis]) / delta;
            let mut t1 = (self.maxs[axis] - start[axis]) / delta;
            if t0 > t1 {
                std::mem::swap(&mut t0, &mut t1);
            }
            near = near.max(t0);
            far = far.min(t1);
            if near > far {
                return None;
            }
        }
        Some(near)
    }
}
