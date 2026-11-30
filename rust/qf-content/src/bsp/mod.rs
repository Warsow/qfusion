//! Bounded BSP reader for Warsow/qfusion maps.
//!
//! Layouts follow `source/common/facilities/qfiles.h`. Supported: `FBSP` v1
//! (qfusion, 18 lumps; what `wbomb1` uses) and `IBSP` v46/47 (17 lumps).
//! `RBSP` is recognised but its layout is not decoded.

pub mod collision;
pub mod entities;
pub mod lightgrid;
pub mod lightmap;
pub mod patch;

mod error;
mod format;
mod mesh;
mod parse;
mod pk3;

pub use collision::{ModelPose, Trace, TraceError, TracePlane};
pub use error::BspError;
pub use format::{
    Brush, BrushSide, Bsp, Counts, FACETYPE_FLARE, FACETYPE_FOLIAGE, FACETYPE_PATCH,
    FACETYPE_PLANAR, FACETYPE_TRISURF, Face, Format, LUMP_NAMES, Leaf, Lump, Model, Node, Plane,
    SURF_NONSOLID, ShaderRef, Vertex,
};
pub use lightmap::LightmapAtlas;
pub use mesh::WorldMesh;
pub use pk3::{read_pk3_bsp, read_pk3_entry};
