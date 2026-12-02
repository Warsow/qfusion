//! Dynamically typed values for public script and diagnostic boundaries.
//!
//! [`crate::value::Value`] preserves an integer, double-precision float, boolean, string, or
//! `qf_math::Vec3` without adding conversion rules. Callers decide how to validate,
//! coerce, or compare a value for their API.

use qf_math::Vec3;

/// A dynamically typed value used to carry script-facing and diagnostic data.
///
/// `Float` is deliberately retained as an `f64` even though the engine movement and rendering
/// types commonly use `f32`; conversion and exactness checks are left to the receiving API.
#[derive(Clone, Debug, PartialEq)]
pub enum Value {
    /// A signed integer value.
    Int(i64),
    /// An IEEE 754 double-precision floating-point value.
    Float(f64),
    /// A boolean value.
    Bool(bool),
    /// An owned UTF-8 string.
    Str(String),
    /// A three-component engine-space vector.
    Vec3(Vec3),
}
