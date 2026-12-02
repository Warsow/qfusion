//! Box and point collision against decoded world and inline BSP models.
//!
//! Traces use BSP world units and three-axis-relative box bounds.  A box is
//! described by a start/end position and inclusive `mins`/`maxs` offsets.  The
//! `contents_mask` is a bitwise OR of map content values; geometry whose
//! `contents` has no matching bit is ignored.
//!
//! [`crate::bsp::Bsp::trace`] walks the world collision tree and returns the nearest
//! contact.  [`crate::bsp::Bsp::trace_model`] sweeps a box through an inline model with an
//! optional rotation and translation.  Both APIs preserve legacy start-solid
//! and touching-contact behavior.

use qf_math::{Pose, Vec3};

use super::patch::PatchCollide;
use super::{Brush, Bsp, Plane};

const DIST_EPSILON: f32 = 1.0 / 32.0;

/// Result of a swept box or point collision query.
///
/// For an unobstructed trace, `fraction` is `1.0`, `plane` is `None`, and
/// `end_position` is the requested end point.  For a hit, `fraction` is in
/// `[0.0, 1.0]` and `end_position` is interpolated along the original sweep.
#[derive(Debug, Clone, PartialEq)]
pub struct Trace {
    /// Parametric distance of the first contact along the sweep, from `0.0`
    /// (start) through `1.0` (unobstructed end).
    pub fraction: f32,
    /// World-space position reached by the trace: end point if unobstructed,
    /// otherwise the point at [`crate::bsp::Trace::fraction`] between start and end.
    pub end_position: Vec3,
    /// Contact plane in world space, or `None` when no plane stopped the trace.
    pub plane: Option<TracePlane>,
    /// Content bits of the solid geometry that stopped or contains the box.
    ///
    /// Zero means no matching solid content was found.
    pub contents: u32,
    /// Surface flags from the shader at the contact, or zero for no contact.
    pub surface_flags: u32,
    /// Index of the contact shader in [`crate::bsp::Bsp::shaders`], or `None` for no hit.
    pub shader: Option<usize>,
    /// Whether the trace began inside or touching matching solid geometry.
    ///
    /// A zero-length position test treats a box flush against a surface as
    /// start-solid, matching the legacy collision behavior.
    pub start_solid: bool,
    /// Whether the swept box began entirely inside matching solid geometry.
    ///
    /// This is distinct from [`crate::bsp::Trace::start_solid`]: a box merely touching a
    /// surface can be start-solid while not being entirely enclosed.
    pub all_solid: bool,
}

/// A plane associated with a collision hit.
///
/// The plane equation is `normal.dot(position) == dist`.  For world traces the
/// normal is in BSP world coordinates.  Inline-model normals are rotated back
/// to world coordinates by [`crate::bsp::Bsp::trace_model`].
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct TracePlane {
    /// Unit-facing or near-unit surface normal supplied by the BSP record.
    ///
    /// The exact orientation comes from the decoded face or brush plane.
    pub normal: Vec3,
    /// Plane distance along the normal in BSP world units.
    pub dist: f32,
}

/// Invalid input rejected before a collision trace is evaluated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TraceError {
    /// A sweep point, box bound, or inline-model origin contains NaN or infinity.
    NonFiniteInput,
    /// One of the box bounds has a negative axis range (`mins[axis] > maxs[axis]`).
    InvertedBounds,
}

impl std::fmt::Display for TraceError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

impl std::error::Error for TraceError {}

/// Placement of an inline model: translation plus an optional rotation.
///
/// `origin` is the inline model's world-space origin in BSP units.  `axis`,
/// when present, holds the forward/left/up matrix used by
/// `qf_math::Pose::world_to_local_point` and
/// `qf_math::Pose::local_to_world_dir`.  `None` means an unrotated model
/// whose sweep bounds are simply offset by `origin`.
pub type ModelPose = Pose;

#[derive(Clone, Copy)]
struct Segment {
    node: i32,
    start_fraction: f32,
    end_fraction: f32,
    start: [f32; 3],
    end: [f32; 3],
}

mod model;
#[cfg(test)]
mod tests;
mod world;
