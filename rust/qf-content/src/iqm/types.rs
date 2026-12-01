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

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IqmError {
    BadIdent,
    BadVersion(u32),
    Truncated(&'static str),
    BadSize(&'static str),
    BadCount(&'static str),
    BadOffset(&'static str),
    BadIndex(&'static str),
    BadText(&'static str),
    BadFloat(&'static str),
    BadParent(&'static str),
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

#[derive(Debug, Clone, PartialEq)]
pub struct IqmJoint {
    pub name: String,
    pub parent: i32,
    pub translate: [f32; 3],
    pub rotate: [f32; 4],
    pub scale: [f32; 3],
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmPose {
    pub parent: i32,
    pub mask: u32,
    pub channel_offset: [f32; 10],
    pub channel_scale: [f32; 10],
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmAnimation {
    pub name: String,
    pub first_frame: u32,
    pub num_frames: u32,
    pub framerate: f32,
    pub flags: u32,
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmMesh {
    pub name: String,
    pub material: String,
    pub first_vertex: u32,
    pub num_vertices: u32,
    pub first_triangle: u32,
    pub num_triangles: u32,
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmVertex {
    pub position: Vec3,
    pub normal: Vec3,
    pub uv: [f32; 2],
    pub blend_indices: [u32; 4],
    pub blend_weights: [f32; 4],
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmBounds {
    pub mins: Vec3,
    pub maxs: Vec3,
    pub xy_radius: f32,
    pub radius: f32,
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmModel {
    pub name: String,
    pub meshes: Vec<IqmMesh>,
    pub vertices: Vec<IqmVertex>,
    pub triangles: Vec<[u32; 3]>,
    pub joints: Vec<IqmJoint>,
    pub poses: Vec<IqmPose>,
    pub animations: Vec<IqmAnimation>,
    pub frames: Vec<Vec<u16>>,
    pub frame_channels: u32,
    pub frame_bounds: Vec<IqmBounds>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct IqmBakedSurface {
    pub name: String,
    pub material: String,
    pub positions: Vec<Vec3>,
    pub normals: Vec<Vec3>,
    pub uvs: Vec<[f32; 2]>,
    pub triangles: Vec<[u32; 3]>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BakedIqmModel {
    pub surfaces: Vec<IqmBakedSurface>,
    pub bounds: IqmBounds,
}
