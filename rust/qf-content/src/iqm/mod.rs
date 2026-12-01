//! Bounded IQM v2 parsing and CPU baking for fixed player poses.
//!
//! This module intentionally supports the static subset needed by Qfusion's Rust
//! renderer. It does not provide a runtime skeletal animation or GPU skinning API.

mod bake;
mod parse;
mod parse_impl;
mod types;

pub(crate) use bake::normalize_quaternion;
pub use parse::{parse, standing_frame_from_config};
pub use types::{
    BakedIqmModel, IqmAnimation, IqmBakedSurface, IqmBounds, IqmError, IqmJoint, IqmMesh, IqmModel,
    IqmPose, IqmVertex,
};

pub(crate) use types::{
    ANIMATION_LEN, BOUNDS_LEN, EXTENSION_LEN, HEADER_LEN, IQM_BLEND_INDEXES, IQM_BLEND_WEIGHTS,
    IQM_BYTE, IQM_DOUBLE, IQM_FLOAT, IQM_HALF, IQM_INT, IQM_MAGIC, IQM_NORMAL, IQM_POSITION,
    IQM_SHORT, IQM_TEXCOORD, IQM_UBYTE, IQM_UINT, IQM_USHORT, IQM_VERSION, JOINT_LEN,
    MAX_ANIMATION_CONFIG_BYTES, MAX_ANIMATIONS, MAX_EXTENSIONS, MAX_FRAMES, MAX_JOINTS, MAX_MESHES,
    MAX_TEXT, MAX_TRIANGLES, MAX_VERTEX_ARRAYS, MAX_VERTICES, MESH_LEN, POSE_LEN,
    STANDING_ANIMATION_INDEX, TRIANGLE_LEN, VERTEX_ARRAY_LEN,
};

#[cfg(test)]
mod tests;
