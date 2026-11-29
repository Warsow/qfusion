use crate::Vec3;

/// Axis-aligned bounding box in 3D space.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Bounds {
    pub mins: Vec3,
    pub maxs: Vec3,
}

impl Default for Bounds {
    #[inline]
    fn default() -> Self {
        Self::ZERO
    }
}

impl Bounds {
    pub const ZERO: Self = Self {
        mins: Vec3::ZERO,
        maxs: Vec3::ZERO,
    };

    pub const EMPTY: Self = Self {
        mins: Vec3::splat(f32::INFINITY),
        maxs: Vec3::splat(f32::NEG_INFINITY),
    };

    #[inline]
    pub const fn new(mins: Vec3, maxs: Vec3) -> Self {
        Self { mins, maxs }
    }

    #[inline]
    pub fn at(origin: Vec3, mins: Vec3, maxs: Vec3) -> Self {
        Self {
            mins: origin + mins,
            maxs: origin + maxs,
        }
    }

    #[inline]
    pub fn center(&self) -> Vec3 {
        (self.mins + self.maxs) * 0.5
    }

    #[inline]
    pub fn size(&self) -> Vec3 {
        self.maxs - self.mins
    }

    #[inline]
    pub fn extents(&self) -> Vec3 {
        (self.maxs - self.mins) * 0.5
    }

    #[inline]
    pub fn expanded(&self, pad: Vec3) -> Self {
        Self {
            mins: self.mins - pad,
            maxs: self.maxs + pad,
        }
    }

    #[inline]
    pub fn expanded_scalar(&self, pad: f32) -> Self {
        self.expanded(Vec3::splat(pad))
    }

    #[inline]
    pub fn encapsulate_point(&mut self, point: Vec3) {
        self.mins = self.mins.min(point);
        self.maxs = self.maxs.max(point);
    }

    #[inline]
    pub fn encapsulate_bounds(&mut self, other: Self) {
        self.mins = self.mins.min(other.mins);
        self.maxs = self.maxs.max(other.maxs);
    }

    #[inline]
    pub fn intersects(&self, other: &Self) -> bool {
        (0..3)
            .all(|axis| self.mins[axis] <= other.maxs[axis] && self.maxs[axis] >= other.mins[axis])
    }

    #[inline]
    pub fn overlaps_open(&self, other: &Self) -> bool {
        (0..3).all(|axis| self.mins[axis] < other.maxs[axis] && self.maxs[axis] > other.mins[axis])
    }

    #[inline]
    pub fn contains(&self, point: Vec3) -> bool {
        (0..3).all(|axis| point[axis] >= self.mins[axis] && point[axis] <= self.maxs[axis])
    }

    #[inline]
    pub fn contains_open(&self, point: Vec3) -> bool {
        (0..3).all(|axis| point[axis] > self.mins[axis] && point[axis] < self.maxs[axis])
    }

    /// Entry fraction of the segment into the box, or `None` if it misses.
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
