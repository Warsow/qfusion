//! Row-major 3-by-3 matrices.
//!
//! [`Mat3`] stores three [`Vec3`] rows and implements multiplication of a
//! column vector by dotting each row with that vector.

use crate::Vec3;

/// A 3-by-3 matrix stored as three row vectors.
///
/// Rows are in outer-array order: `rows[0]` is the top row, `rows[1]` the
/// middle row, and `rows[2]` the bottom row.  [`Mat3::mul_vec3`] uses this
/// row-major layout directly.
#[repr(C)]
#[derive(Clone, Copy, Debug, PartialEq)]
#[cfg_attr(feature = "bytemuck", derive(bytemuck::Pod, bytemuck::Zeroable))]
pub struct Mat3 {
    /// The three matrix rows.
    pub rows: [Vec3; 3],
}

impl Default for Mat3 {
    /// Returns [`Mat3::IDENTITY`].
    #[inline]
    fn default() -> Self {
        Self::IDENTITY
    }
}

impl Mat3 {
    /// Identity matrix with rows `(+X, +Y, +Z)`.
    pub const IDENTITY: Self = Self {
        rows: [Vec3::X, Vec3::Y, Vec3::Z],
    };
    /// Matrix whose nine components are all zero.
    pub const ZERO: Self = Self {
        rows: [Vec3::ZERO, Vec3::ZERO, Vec3::ZERO],
    };

    /// Creates a matrix from three rows.
    ///
    /// `r0`, `r1`, and `r2` become rows zero, one, and two respectively.
    #[inline]
    pub const fn from_rows(r0: Vec3, r1: Vec3, r2: Vec3) -> Self {
        Self { rows: [r0, r1, r2] }
    }

    /// Creates a matrix from three columns.
    ///
    /// The supplied vectors are placed into columns zero, one, and two.  No
    /// orthogonality or determinant check is performed.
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

    /// Returns one of the three row vectors.
    ///
    /// Valid indices are `0`, `1`, and `2`.  `rows[index]` panics for any
    /// larger index.
    #[inline]
    pub const fn row(self, index: usize) -> Vec3 {
        self.rows[index]
    }

    /// Returns one of the three column vectors.
    ///
    /// Valid indices are `0`, `1`, and `2`.  An index outside that range causes
    /// a panic with the message `"Mat3 column index out of bounds"`.
    #[inline]
    pub const fn col(self, index: usize) -> Vec3 {
        match index {
            0 => Vec3::new(self.rows[0].x, self.rows[1].x, self.rows[2].x),
            1 => Vec3::new(self.rows[0].y, self.rows[1].y, self.rows[2].y),
            2 => Vec3::new(self.rows[0].z, self.rows[1].z, self.rows[2].z),
            _ => panic!("Mat3 column index out of bounds"),
        }
    }

    /// Multiplies this matrix by a column vector.
    ///
    /// The result is `(row0.dot(v), row1.dot(v), row2.dot(v))`; the method
    /// does not change `v`.
    #[inline]
    pub fn mul_vec3(self, v: Vec3) -> Vec3 {
        Vec3::new(
            self.rows[0].dot(v),
            self.rows[1].dot(v),
            self.rows[2].dot(v),
        )
    }

    /// Multiplies the transpose of this matrix by a column vector.
    ///
    /// This computes `col0*v.x + col1*v.y + col2*v.z`.  It is not a matrix
    /// inverse unless this matrix is orthonormal.
    #[inline]
    pub fn transpose_mul_vec3(self, v: Vec3) -> Vec3 {
        self.rows[0] * v.x + self.rows[1] * v.y + self.rows[2] * v.z
    }

    /// Returns the matrix transpose.
    ///
    /// The transpose swaps each component across the main diagonal.
    #[inline]
    pub const fn transpose(self) -> Self {
        Self::from_cols(self.rows[0], self.rows[1], self.rows[2])
    }
}

impl From<[[f32; 3]; 3]> for Mat3 {
    /// Copies row-major 3-by-3 components into this matrix.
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
    /// Copies this matrix into a row-major 3-by-3 array.
    #[inline]
    fn from(m: Mat3) -> Self {
        [
            m.rows[0].to_array(),
            m.rows[1].to_array(),
            m.rows[2].to_array(),
        ]
    }
}
