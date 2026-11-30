pub mod affine2d;
pub mod angles;
pub mod bounds;
pub mod mat3;
pub mod mat4;
pub mod pose;
pub mod vec2;
pub mod vec3;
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

/// Computes a square root in constant expressions with a scalar fallback.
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

/// Computes a reciprocal square root in constant expressions with a scalar fallback.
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

/// Computes an approximate reciprocal square root using the x86 SSE instruction
/// when available.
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

/// Computes an approximate square root using the reciprocal-square-root path.
#[inline]
pub fn f32_sqrt(value: f32) -> f32 {
    if value == 0.0 || value == f32::INFINITY {
        value
    } else {
        value * f32_rsqrt(value)
    }
}

#[inline]
pub fn lerp(a: f32, b: f32, t: f32) -> f32 {
    a + t * (b - a)
}
