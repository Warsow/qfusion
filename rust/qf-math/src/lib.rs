//! Compact, `f32`-based geometry and linear-algebra primitives.
//!
//! `qf-math` is a small, dependency-light API for points, directions, bounds,
//! Euler angles, and affine transforms.  Components have no implicit scale:
//! values used for coordinates and lengths use the same coordinate units as
//! the caller, and a [`Vec2`], [`Vec3`], or [`Vec4`] does not convert units.
//! UV coordinates in [`affine2d::Affine2D`] are conventionally normalized
//! texture coordinates.
//!
//! # Coordinate conventions
//!
//! Three-dimensional coordinates store `(x, y, z)`.  [`angles::Angles`] uses
//! the entity/`pmove` convention: yaw 0 points along `+X`, yaw 90 along `+Y`,
//! and positive pitch looks down toward `-Z`.  [`angles::ViewAngles`] reverses
//! pitch so positive pitch looks up toward `+Z`; its yaw convention is otherwise
//! the same.  [`mat4::Mat4`] is column-major, while [`mat3::Mat3::rows`] is
//! row-major.
//!
//! Most angle-taking APIs explicitly name radians or degrees.  Euler-angle
//! fields and conversions in [`angles`] are in degrees.  [`mat4::Mat4`] rotation
//! constructors and projection functions use radians.
//!
//! # Examples
//!
//! Normalize a 3D vector and check its length:
//!
//! ```
//! use qf_math::{vec3, Vec3};
//!
//! let mut direction = vec3(3.0, 4.0, 0.0);
//! let length = direction.normalize();
//! assert_eq!(length, 5.0);
//! assert!(direction.approx_eq(Vec3::new(0.6, 0.8, 0.0), 1e-6));
//! ```
//!
//! Find where a segment enters an axis-aligned box:
//!
//! ```
//! use qf_math::{Bounds, vec3};
//!
//! let bounds = Bounds::new(vec3(0.0, 0.0, 0.0), vec3(2.0, 2.0, 2.0));
//! let entry = bounds
//!     .intersect_segment(vec3(-2.0, 1.0, 1.0), vec3(6.0, 1.0, 1.0))
//!     .unwrap();
//! assert!((entry - 0.25).abs() < 1e-6);
//! ```

/// Two-dimensional affine/UV-coordinate transforms.
pub mod affine2d;
/// Euler-angle types and degrees/short-angle conversions.
pub mod angles;
/// Axis-aligned 3D bounds and segment-intersection helpers.
pub mod bounds;
/// Row-major 3-by-3 matrices.
pub mod mat3;
/// Column-major 4-by-4 matrices and projection helpers.
pub mod mat4;
/// Origin-and-orientation poses for point and direction transforms.
pub mod pose;
/// Two-component `f32` vectors.
pub mod vec2;
/// Three-component `f32` vectors.
pub mod vec3;
/// Four-component `f32` vectors.
pub mod vec4;

#[cfg(test)]
mod tests;

pub use affine2d::Affine2D;
pub use angles::{Angles, Basis, ViewAngles, angle_mod, angle_to_short, short_to_angle};
pub use bounds::Bounds;
pub use mat3::Mat3;
pub use mat4::{Mat4, fov_y_from_x};
pub use pose::Pose;
pub use vec2::{Vec2, vec2};
pub use vec3::{Vec3, vec3};
pub use vec4::{Vec4, vec4};

/// Computes a square root in a `const` context.
///
/// The implementation performs a small Newton iteration after scaling the
/// value into the range `[1, 4)`.  It returns `NaN` for negative values and
/// `NaN`, and preserves positive infinity and both zero signs.  It is intended
/// for scalar values in a const expression where `value.sqrt()` cannot be used;
/// the result is approximate for `value != 0.0` and `value != 1.0`.
#[inline]
pub const fn f32_sqrt_const(value: f32) -> f32 {
    if value.is_nan() || value < 0.0 {
        return f32::NAN;
    }
    if value == 0.0 || value == f32::INFINITY {
        return value;
    }

    let mut scaled_value = value;
    let mut scale = 1.0;
    while scaled_value >= 4.0 {
        scaled_value *= 0.25;
        scale *= 2.0;
    }
    while scaled_value < 1.0 {
        scaled_value *= 4.0;
        scale *= 0.5;
    }

    let mut result = 1.5;
    let mut iteration = 0;
    while iteration < 6 {
        result = 0.5 * (result + scaled_value / result);
        iteration += 1;
    }
    result * scale
}

/// Computes a reciprocal square root in a `const` context.
///
/// Positive zero returns positive infinity and negative zero returns negative
/// infinity, matching division by a signed zero.  For other values this
/// delegates to [`f32_sqrt_const`], so negative values and `NaN` do not produce
/// a real reciprocal square root.
#[inline]
pub const fn f32_rsqrt_const(value: f32) -> f32 {
    if value == 0.0 {
        return if value.to_bits() >> 31 != 0 {
            f32::NEG_INFINITY
        } else {
            f32::INFINITY
        };
    }
    1.0 / f32_sqrt_const(value)
}

/// Computes an approximate reciprocal square root.
///
/// On x86/x86-64 targets with SSE enabled, this uses the SSE scalar reciprocal-
/// square-root instruction.  Otherwise it evaluates `1.0 / value.sqrt()`.
/// Consequently the result may differ from a correctly rounded reciprocal
/// square root on SSE targets.  Positive zero yields infinity and negative zero
/// yields negative infinity.
#[inline]
pub fn f32_rsqrt(value: f32) -> f32 {
    #[cfg(all(
        any(target_arch = "x86", target_arch = "x86_64"),
        target_feature = "sse"
    ))]
    {
        #[cfg(target_arch = "x86")]
        use std::arch::x86::{_mm_cvtss_f32, _mm_rsqrt_ss, _mm_set_ss};
        #[cfg(target_arch = "x86_64")]
        use std::arch::x86_64::{_mm_cvtss_f32, _mm_rsqrt_ss, _mm_set_ss};

        unsafe { _mm_cvtss_f32(_mm_rsqrt_ss(_mm_set_ss(value))) }
    }
    #[cfg(not(all(
        any(target_arch = "x86", target_arch = "x86_64"),
        target_feature = "sse"
    )))]
    {
        1.0 / value.sqrt()
    }
}

/// Computes a square root using the reciprocal-square-root path.
///
/// Zero and positive infinity are returned unchanged, including the sign of
/// zero.  Other values use [`f32_rsqrt`] and multiply by `value`; on SSE this
/// is generally approximate, while the portable fallback is
/// `1.0 / value.sqrt()` followed by multiplication.  Negative values therefore
/// do not produce a real result.
#[inline]
pub fn f32_sqrt(value: f32) -> f32 {
    if value == 0.0 || value == f32::INFINITY {
        value
    } else {
        value * f32_rsqrt(value)
    }
}

/// Linearly interpolates two scalar values.
///
/// This evaluates `a + t * (b - a)` directly; it does not clamp `t` and does
/// not special-case `NaN` or infinities.  With finite values and `t` between
/// zero and one, the result lies between `a` and `b` in ordinary arithmetic.
#[inline]
pub fn lerp(a: f32, b: f32, t: f32) -> f32 {
    a + t * (b - a)
}
