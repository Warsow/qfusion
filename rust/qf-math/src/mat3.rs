use crate::Vec3;

#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Mat3 {
    pub rows: [Vec3; 3],
}

impl Default for Mat3 {
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Mat3 {
    pub const IDENTITY: Self = Self {
        rows: [Vec3::X, Vec3::Y, Vec3::Z],
    };
    pub const ZERO: Self = Self {
        rows: [Vec3::ZERO, Vec3::ZERO, Vec3::ZERO],
    };

    #[inline]
    pub const fn from_rows(r0: Vec3, r1: Vec3, r2: Vec3) -> Self {
        Self { rows: [r0, r1, r2] }
    }

    #[inline]
    pub const fn from_cols(c0: Vec3, c1: Vec3, c2: Vec3) -> Self {
        Self {
            rows: [
                Vec3::new(c0.x, c1.x, c2.x),
                Vec3::new(c0.y, c1.y, c2.y),
                Vec3::new(c0.z, c1.z, c2.z),
            ],
        }
    }

    #[inline]
    pub const fn row(self, index: usize) -> Vec3 {
        self.rows[index]
    }

    #[inline]
    pub const fn col(self, index: usize) -> Vec3 {
        match index {
            0 => Vec3::new(self.rows[0].x, self.rows[1].x, self.rows[2].x),
            1 => Vec3::new(self.rows[0].y, self.rows[1].y, self.rows[2].y),
            2 => Vec3::new(self.rows[0].z, self.rows[1].z, self.rows[2].z),
            _ => panic!("Mat3 column index out of bounds"),
        }
    }

    #[inline]
    pub fn mul_vec3(self, v: Vec3) -> Vec3 {
        Vec3::new(
            self.rows[0].dot(v),
            self.rows[1].dot(v),
            self.rows[2].dot(v),
        )
    }

    #[inline]
    pub fn transpose_mul_vec3(self, v: Vec3) -> Vec3 {
        self.rows[0] * v.x + self.rows[1] * v.y + self.rows[2] * v.z
    }

    #[inline]
    pub const fn transpose(self) -> Self {
        Self::from_cols(self.rows[0], self.rows[1], self.rows[2])
    }
}

impl From<[[f32; 3]; 3]> for Mat3 {
    #[inline]
    fn from(rows: [[f32; 3]; 3]) -> Self {
        Self::from_rows(
            Vec3::from_array(rows[0]),
            Vec3::from_array(rows[1]),
            Vec3::from_array(rows[2]),
        )
    }
}

impl From<Mat3> for [[f32; 3]; 3] {
    #[inline]
    fn from(m: Mat3) -> Self {
        [
            m.rows[0].to_array(),
            m.rows[1].to_array(),
            m.rows[2].to_array(),
        ]
    }
}
