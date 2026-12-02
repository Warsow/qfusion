use std::fmt;

use qf_math::Vec3;

pub(crate) const IQM_MAGIC: &[u8; 16] = b"INTERQUAKEMODEL\0";
pub(crate) const IQM_VERSION: u32 = 2;
pub(crate) const HEADER_LEN: usize = 124;
pub(crate) const MESH_LEN: usize = 24;
pub(crate) const VERTEX_ARRAY_LEN: usize = 20;
pub(crate) const TRIANGLE_LEN: usize = 12;
pub(crate) const JOINT_LEN: usize = 48;
pub(crate) const POSE_LEN: usize = 88;
pub(crate) const ANIMATION_LEN: usize = 20;
pub(crate) const BOUNDS_LEN: usize = 32;
pub(crate) const EXTENSION_LEN: usize = 16;

pub(crate) const MAX_TEXT: usize = 4 * 1024 * 1024;
pub(crate) const MAX_MESHES: usize = 4096;
pub(crate) const MAX_VERTEX_ARRAYS: usize = 256;
pub(crate) const MAX_VERTICES: usize = 1_000_000;
pub(crate) const MAX_TRIANGLES: usize = 1_000_000;
pub(crate) const MAX_JOINTS: usize = 1024;
pub(crate) const MAX_ANIMATIONS: usize = 4096;
pub(crate) const MAX_FRAMES: usize = 4096;
pub(crate) const MAX_EXTENSIONS: usize = 4096;
pub(crate) const MAX_ANIMATION_CONFIG_BYTES: usize = 1024 * 1024;
pub(crate) const STANDING_ANIMATION_INDEX: usize = 6;

pub(crate) const IQM_POSITION: u32 = 0;
pub(crate) const IQM_TEXCOORD: u32 = 1;
pub(crate) const IQM_NORMAL: u32 = 2;
pub(crate) const IQM_BLEND_INDEXES: u32 = 4;
pub(crate) const IQM_BLEND_WEIGHTS: u32 = 5;

pub(crate) const IQM_BYTE: u32 = 0;
pub(crate) const IQM_UBYTE: u32 = 1;
pub(crate) const IQM_SHORT: u32 = 2;
pub(crate) const IQM_USHORT: u32 = 3;
pub(crate) const IQM_INT: u32 = 4;
pub(crate) const IQM_UINT: u32 = 5;
pub(crate) const IQM_HALF: u32 = 6;
pub(crate) const IQM_FLOAT: u32 = 7;
pub(crate) const IQM_DOUBLE: u32 = 8;

/// Error reported by bounded IQM parsing and CPU frame baking.
///
/// Each variant carries a static field label where applicable, allowing callers to match
/// the failing table or value kind without parsing the human-readable message.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IqmError {
    /// The file does not begin with the 16-byte `INTERQUAKEMODEL\0` signature.
    BadIdent,
    /// The IQM major format version is not the supported version 2.
    ///
    /// The contained value is the version read from the file.
    BadVersion(u32),
    /// A required table or byte range ends before the requested value is available.
    ///
    /// The contained label identifies the structure or field being read.
    Truncated(&'static str),
    /// An arithmetic or file-size invariant is violated.
    ///
    /// The contained label identifies the structure, such as `"file"` or `"vertex array"`.
    BadSize(&'static str),
    /// A count is zero, inconsistent with another table, or outside an implementation limit.
    ///
    /// The contained label identifies the count's table or constraint.
    BadCount(&'static str),
    /// A table offset is absent, impossible to calculate, or outside the file.
    ///
    /// The contained label identifies the offset that failed validation.
    BadOffset(&'static str),
    /// An array, mesh, frame, triangle, or blend index points outside its table.
    ///
    /// The contained label identifies the index kind.
    BadIndex(&'static str),
    /// Shared text is unterminated or not valid UTF-8.
    ///
    /// The contained label identifies the text value being read.
    BadText(&'static str),
    /// A floating-point value is non-finite or a computed pose/vertex value is invalid.
    ///
    /// This also covers negative blend-weight components, negative frame radius/bounds
    /// values, negative animation framerates, singular/invalid transforms, and invalid
    /// normalized quaternions.  The contained label identifies the field or computed value.
    BadFloat(&'static str),
    /// A joint or pose parent is not `-1` or an earlier, matching hierarchy index.
    ///
    /// The contained label identifies whether the invalid parent belongs to `"joint"` or
    /// `"pose"`.
    BadParent(&'static str),
    /// A vertex-array format or component layout is not supported.
    ///
    /// The contained label identifies the array, such as `"position"` or `"blend weights"`.
    UnsupportedVertexFormat(&'static str),
}

impl fmt::Display for IqmError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::BadIdent => write!(f, "not an Inter-Quake Model"),
            Self::BadVersion(v) => write!(f, "unsupported IQM version {v}"),
            Self::Truncated(what) => write!(f, "IQM truncated while reading {what}"),
            Self::BadSize(what) => write!(f, "IQM has invalid {what} size"),
            Self::BadCount(what) => write!(f, "IQM has invalid {what} count"),
            Self::BadOffset(what) => write!(f, "IQM has invalid {what} offset"),
            Self::BadIndex(what) => write!(f, "IQM has out-of-range {what} index"),
            Self::BadText(what) => write!(f, "IQM has invalid {what} text"),
            Self::BadFloat(what) => write!(f, "IQM has non-finite {what}"),
            Self::BadParent(what) => write!(f, "IQM has invalid {what} parent"),
            Self::UnsupportedVertexFormat(what) => {
                write!(f, "IQM has unsupported {what} vertex format")
            }
        }
    }
}

impl std::error::Error for IqmError {}

/// A single skeletal joint in an IQM model.
///
/// Joints form an index-ordered hierarchy.  Their transforms describe the bind pose in
/// local joint space, in the model's original coordinate system.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmJoint {
    /// Joint name resolved from the IQM shared text block.
    pub name: String,
    /// Parent joint index, or `-1` for a root joint.
    ///
    /// Parsed models require every parent to refer to an earlier joint.
    pub parent: i32,
    /// Base local translation as `[x, y, z]`.
    pub translate: [f32; 3],
    /// Base local rotation as normalized `[x, y, z, w]` quaternion components.
    ///
    /// Parsed quaternions are canonicalized so their scalar `w` component is not positive.
    pub rotate: [f32; 4],
    /// Base local scale as `[x, y, z]`.
    pub scale: [f32; 3],
}

/// The animation channel layout and defaults for one joint.
///
/// A pose has ten possible transform channels but consumes `u16` frame values only for
/// channels selected by [`IqmPose::mask`](crate::iqm::IqmPose::mask).
#[derive(Debug, Clone, PartialEq)]
pub struct IqmPose {
    /// Pose parent joint index, or `-1` for a root pose.
    ///
    /// The parser requires this to equal the corresponding [`IqmJoint::parent`](crate::iqm::IqmJoint::parent).
    pub parent: i32,
    /// Ten-bit channel mask; only bits 0 through 9 are accepted.
    ///
    /// Masked channels consume `u16` frame values.  Channels are in the IQM layout:
    /// 0-2 translation, 3-6 rotation, and 7-9 scale.
    pub mask: u32,
    /// Base value for each of the ten transform channels.
    ///
    /// For a posed frame, channels absent from [`IqmPose::mask`](crate::iqm::IqmPose::mask) retain these values.
    /// Channels present in the mask use `channel_offset[channel] +
    /// (frame_u16 as f32) * channel_scale[channel]`.
    pub channel_offset: [f32; 10],
    /// Scale applied to `u16` frame values for each transform channel.
    pub channel_scale: [f32; 10],
}

/// A named range of consecutive IQM animation frames.
///
/// Frame and playback values use zero-based frame indexes and frames per second,
/// respectively.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmAnimation {
    /// Animation name resolved from the IQM shared text block.
    pub name: String,
    /// Zero-based index of the first frame in [`IqmModel::frames`](crate::iqm::IqmModel::frames).
    pub first_frame: u32,
    /// Number of consecutive frames belonging to this animation.
    pub num_frames: u32,
    /// Playback rate in frames per second.
    ///
    /// Parsed values must be finite and non-negative; zero is permitted.
    pub framerate: f32,
    /// Raw IQM animation flags.
    ///
    /// This parser stores the bit field without assigning renderer-specific semantics.
    pub flags: u32,
}

/// A named range of global vertices and triangles.
///
/// Mesh ranges are preserved separately from the global arrays and later remapped into
/// [`IqmBakedSurface`](crate::iqm::IqmBakedSurface) local arrays during baking.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmMesh {
    /// Mesh name resolved from the shared text block.
    ///
    /// It must be non-empty and is the name used to match skin entries.
    pub name: String,
    /// Material name resolved from the shared text block.
    pub material: String,
    /// Zero-based index of this mesh's first global vertex.
    pub first_vertex: u32,
    /// Number of global vertices belonging to this mesh.
    pub num_vertices: u32,
    /// Zero-based index of this mesh's first global triangle.
    pub first_triangle: u32,
    /// Number of global triangles belonging to this mesh.
    pub num_triangles: u32,
}

/// Parsed vertex attributes used by IQM surfaces and CPU skinning.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmVertex {
    /// Vertex position in the model's original IQM coordinate system.
    pub position: Vec3,
    /// Unit normal, or `Vec3::Z` when IQM data supplies no usable normal.
    pub normal: Vec3,
    /// Texture coordinates as `[u, v]`.
    ///
    /// Their V direction and wrapping behavior are not changed by this parser.
    pub uv: [f32; 2],
    /// Up to four joint indices used for skinning.
    ///
    /// Missing blend-index data defaults to `[0, 0, 0, 0]`.
    pub blend_indices: [u32; 4],
    /// Four skinning weights corresponding positionally to [`IqmVertex::blend_indices`](crate::iqm::IqmVertex::blend_indices).
    ///
    /// Parsed weight arrays are normalized to sum to one; missing weight data defaults to
    /// `[1.0, 0.0, 0.0, 0.0]`.
    pub blend_weights: [f32; 4],
}

/// Minimum/maximum coordinates and two radius measurements for an IQM frame or bake.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmBounds {
    /// Minimum coordinate on each axis.
    pub mins: Vec3,
    /// Maximum coordinate on each axis.
    pub maxs: Vec3,
    /// Radius of the bounds projected onto the XY plane.
    ///
    /// Parsed frame bounds store the IQM value directly; baked models with no frame bound
    /// calculate it as half the diagonal length of the projected XY extents.
    pub xy_radius: f32,
    /// Radius of the full three-dimensional bounds.
    ///
    /// Parsed frame bounds store the IQM value directly; baked models with no frame bound
    /// calculate it as half the bounds diagonal length.
    pub radius: f32,
}

/// Bounded, static representation of an IQM version 2 model.
///
/// The representation separates global geometry tables from mesh ranges and frame/pose
/// tables.  It provides no playback clock or interpolation state; callers select frame
/// indexes and use [`IqmModel::bake_frame`](crate::iqm::IqmModel::bake_frame) or [`IqmModel::bake_standing_pose`](crate::iqm::IqmModel::bake_standing_pose) for CPU output.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmModel {
    /// Model name field exposed by the in-memory representation.
    ///
    /// The bounded parser in this module currently leaves this field empty.
    pub name: String,
    /// Surface meshes and their ranges into the global vertex and triangle arrays.
    pub meshes: Vec<IqmMesh>,
    /// All model vertices in file order.
    pub vertices: Vec<IqmVertex>,
    /// All triangles as three global vertex indices.
    ///
    /// The parser does not alter winding or vertex order.
    pub triangles: Vec<[u32; 3]>,
    /// Base joint hierarchy and transforms.
    pub joints: Vec<IqmJoint>,
    /// Pose definitions paired by index with [`IqmModel::joints`](crate::iqm::IqmModel::joints).
    pub poses: Vec<IqmPose>,
    /// Named animation ranges within [`IqmModel::frames`](crate::iqm::IqmModel::frames).
    pub animations: Vec<IqmAnimation>,
    /// Packed `u16` channel values for each frame.
    ///
    /// An outer frame index selects a vector; channels are consumed in pose and mask order.
    pub frames: Vec<Vec<u16>>,
    /// Number of channels in each [`IqmModel::frames`](crate::iqm::IqmModel::frames) vector.
    pub frame_channels: u32,
    /// Per-frame bounds, aligned with [`IqmModel::frames`](crate::iqm::IqmModel::frames) by index.
    pub frame_bounds: Vec<IqmBounds>,
}

/// One CPU-baked IQM mesh surface.
///
/// Positions, normals, UVs, and triangles are local to this surface; the triangle indices
/// refer to the returned position vectors rather than the model's global arrays.
#[derive(Debug, Clone, PartialEq)]
pub struct IqmBakedSurface {
    /// Mesh name preserved from [`IqmMesh::name`](crate::iqm::IqmMesh::name).
    pub name: String,
    /// Material name for this surface, subject to later skin replacement.
    pub material: String,
    /// Baked positions in this surface's local vertex range.
    pub positions: Vec<Vec3>,
    /// Baked normals corresponding positionally to [`IqmBakedSurface::positions`](crate::iqm::IqmBakedSurface::positions).
    pub normals: Vec<Vec3>,
    /// UV pairs copied from the corresponding global vertices.
    pub uvs: Vec<[f32; 2]>,
    /// Triangle indices relative to the beginning of this baked surface.
    ///
    /// Global IQM triangle indices are remapped by subtracting the mesh's first vertex.
    pub triangles: Vec<[u32; 3]>,
}

/// CPU-baked geometry and bounds for a selected IQM frame.
#[derive(Debug, Clone, PartialEq)]
pub struct BakedIqmModel {
    /// Baked meshes in the same order as [`IqmModel::meshes`](crate::iqm::IqmModel::meshes).
    pub surfaces: Vec<IqmBakedSurface>,
    /// Bounds for the selected frame.
    ///
    /// A parsed frame bound is copied when available; otherwise CPU baking derives bounds
    /// from all baked surface positions.
    pub bounds: IqmBounds,
}
