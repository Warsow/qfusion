//! Format-agnostic map representation (see `rust/docs/content-and-map-ir.md`).
//!
//! This module contains bit flags shared by BSP decoding and simulation code.
//! The values are kept compatible with Q3/FBSP records: the numeric content
//! bits describe what occupies a volume, while surface bits describe properties
//! of a rendering or collision surface.
//!
//! Combine content or surface constants with bitwise OR and test them with
//! bitwise AND.  The predefined masks in [`crate::map::flags`] are common `u32` sets used
//! for player, dead-player, and liquid collision queries.

/// Canonical content, collision-mask, and surface flags.
pub mod flags;
