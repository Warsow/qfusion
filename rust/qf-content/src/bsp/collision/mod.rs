use qf_math::{Pose, Vec3};

use super::patch::PatchCollide;
use super::{Brush, Bsp, Plane};

const DIST_EPSILON: f32 = 1.0 / 32.0;

#[derive(Debug, Clone, PartialEq)]
pub struct Trace {
    pub fraction: f32,
    pub end_position: Vec3,
    pub plane: Option<TracePlane>,
    pub contents: u32,
    pub surface_flags: u32,
    pub shader: Option<usize>,
    pub start_solid: bool,
    pub all_solid: bool,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct TracePlane {
    pub normal: Vec3,
    pub dist: f32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TraceError {
    NonFiniteInput,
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
/// `axis` holds the rows of the world-to-model rotation (`AnglesToAxis`:
/// forward, left, up). `None` means unrotated.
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
