//! BSP loading, geometry, lighting, entities, patch tessellation, and collision.
//!
//! The readers in this module accept the little-endian `IBSP` and `FBSP` layouts
//! used by Warsow and related engines.  `IBSP` versions 46 and 47 have 17 lumps;
//! `FBSP` version 1 has 18 lumps (including a light-array lump). The header
//! records each lump's byte offset and length in the file, as described by
//! `source/common/facilities/qfiles.h`. `RBSP` is recognised as unsupported
//! and is not layout-decoded.
//!
//! Positions use three-dimensional `(x, y, z)` coordinates in BSP units.
//! Trace box bounds are offsets from an origin: `mins` and `maxs` describe the
//! lower and upper corners. Plane records use the equation
//! `normal.dot(point) == dist`.
//!
//! Start with [`crate::bsp::Bsp::parse`] or [`crate::bsp::read_pk3_bsp`].
//! [`crate::bsp::Bsp::model_mesh`] builds a renderable model, while
//! [`crate::bsp::Bsp::trace`] and [`crate::bsp::Bsp::trace_model`] sweep boxes
//! through world and inline-model geometry.  The [`crate::bsp::collision`],
//! [`crate::bsp::entities`], [`crate::bsp::lightgrid`],
//! [`crate::bsp::lightmap`], and [`crate::bsp::patch`] modules expose
//! lower-level pieces. The offsets and lengths of all lumps are recorded in
//! [`crate::bsp::Bsp::lumps`]; some unsupported data is also reported through
//! [`crate::bsp::Bsp::diagnostics`].

/// Collision traces, inline-model placement, and content-mask helpers.
pub mod collision;
/// Quoted entity-lump parsing and entity property lookup.
pub mod entities;
/// Baked dynamic-model light-grid sampling.
pub mod lightgrid;
/// RGB lightmap lump packing and lightmap-to-atlas UV mapping.
pub mod lightmap;
/// Quadratic Bezier patch tessellation and collision-facet construction.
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
