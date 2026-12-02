//! Parsing and CPU posing support for the IQM (Inter-Quake Model) format.
//!
//! [`parse`](crate::iqm::parse) reads IQM version 2 files using little-endian table and array values.  The
//! implementation validates the header and all geometry, hierarchy, frame, and extension
//! offsets before constructing an [`IqmModel`](crate::iqm::IqmModel).  It deliberately requires position and
//! texture-coordinate vertex arrays, but supplies a `+Z` normal and the default blend
//! indices/weights when optional normal or blend arrays are absent.  Text names are taken
//! from the file's shared text block.
//!
//! IQM values are preserved in their original coordinates; this module does not convert
//! handedness, apply a root transform, or change triangle winding.  Vertex positions,
//! normals, UV pairs, and joints use the arrays and channel layout exposed on
//! [`IqmVertex`](crate::iqm::IqmVertex), [`IqmJoint`](crate::iqm::IqmJoint), and [`IqmPose`](crate::iqm::IqmPose).  Translation channels contain three
//! values, rotation channels contain four quaternion components in `x, y, z, w` order,
//! and scale channels contain three values.  Parsed quaternions are normalized and
//! canonicalized to a non-positive scalar component.
//!
//! [`IqmModel::bake_frame`](crate::iqm::IqmModel::bake_frame) evaluates one zero-based frame by combining base-joint
//! transforms, pose channels, and blend weights.  Frame channels are stored as `u16`
//! values; [`IqmPose::channel_offset`](crate::iqm::IqmPose::channel_offset) and [`IqmPose::channel_scale`](crate::iqm::IqmPose::channel_scale) convert each selected
//! channel with `offset + (channel as f32) * scale`.  [`IqmModel::bake_standing_pose`](crate::iqm::IqmModel::bake_standing_pose) uses
//! [`IqmModel::standing_frame`](crate::iqm::IqmModel::standing_frame), with [`standing_frame_from_config`](crate::iqm::standing_frame_from_config) available for legacy
//! animation configuration text.  `IqmAnimation::framerate` is frames per second, but baking
//! APIs accept frame indices rather than elapsed time or animation names.
//!
//! This is a bounded, static subset rather than a runtime animation graph: it has no
//! interpolation API, GPU skinning API, or comment/adjoining-format traversal.  The parser
//! rejects malformed counts and offsets, non-finite floats, invalid parents, unsupported
//! required vertex formats, and files outside the documented size and table limits.
//!
//! # Examples
//!
//! Parse a standing-frame index from legacy Warsow-style animation configuration:
//!
//! ```
//! use qf_content::iqm::standing_frame_from_config;
//!
//! let config = b"0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27\n";
//! let standing = standing_frame_from_config(config)?;
//! assert_eq!(standing, 24);
//! # Ok::<(), qf_content::iqm::IqmError>(())
//! ```
//!
//! A too-short input is reported as a parsing error:
//!
//! ```
//! use qf_content::iqm::{IqmError, parse};
//!
//! assert_eq!(parse(&[]) , Err(IqmError::Truncated("header")));
//! ```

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
