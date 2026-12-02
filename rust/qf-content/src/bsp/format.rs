//! Decoded on-disk BSP lumps and their Rust representations.
//!
//! The structures in this private module are public API through re-exports in
//! [`crate::bsp`].  Offsets and lengths use the little-endian BSP header;
//! positions and plane distances use BSP world units.

use super::lightmap::LightmapAtlas;
use super::{entities, lightgrid, patch};

/// Ordered lump names for the 18-record FBSP lump table.
///
/// IBSP files use the first 17 names.  The additional FBSP-only entry at index
/// 17 is `lightarray`; visibility at index 16 and that index are retained for
/// format layout even when their contents are not decoded.
pub const LUMP_NAMES: [&str; 18] = [
    "entities",
    "shaderrefs",
    "planes",
    "nodes",
    "leafs",
    "leaffaces",
    "leafbrushes",
    "models",
    "brushes",
    "brushsides",
    "vertexes",
    "elements",
    "fogs",
    "faces",
    "lighting",
    "lightgrid",
    "visibility",
    "lightarray",
];
pub(super) const L_ENTITIES: usize = 0;
pub(super) const L_SHADERS: usize = 1;
pub(super) const L_PLANES: usize = 2;
pub(super) const L_NODES: usize = 3;
pub(super) const L_LEAFS: usize = 4;
pub(super) const L_MODELS: usize = 7;
pub(super) const L_BRUSHES: usize = 8;
pub(super) const L_BRUSHSIDES: usize = 9;
pub(super) const L_VERTEXES: usize = 10;
pub(super) const L_ELEMENTS: usize = 11;
pub(super) const L_FOGS: usize = 12;
pub(super) const L_FACES: usize = 13;
pub(super) const L_LIGHTGRID: usize = 15;
pub(super) const L_LIGHTARRAY: usize = 17;

/// Face record is one or more planar triangles.
pub const FACETYPE_PLANAR: i32 = 1;

/// Face record contains a quadratic Bezier control grid.
pub const FACETYPE_PATCH: i32 = 2;

/// Surface flag alias: patch or curve faces with this flag are non-solid.
///
/// This is the BSP-side `i32` form of
/// [`crate::map::flags::SURF_NONSOLID`].
pub const SURF_NONSOLID: i32 = super::super::map::flags::SURF_NONSOLID as i32;

/// Face record is a triangle-surface mesh.
pub const FACETYPE_TRISURF: i32 = 3;

/// Flare face; this parser preserves the face record but does not emit geometry.
pub const FACETYPE_FLARE: i32 = 4;

/// Foliage face; this parser does not turn it into render geometry.
pub const FACETYPE_FOLIAGE: i32 = 5;

/// BSP header and lump-table layout recognized by [`crate::bsp::Bsp::parse`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Format {
    /// Quake-style `IBSP`, versions 46 or 47, with a 17-lump table.
    ///
    /// Lighting blocks are 128 by 128 texels and each vertex has a 44-byte record.
    Ibsp,
    /// qfusion `FBSP`, version 1, with an 18-lump table.
    ///
    /// Lighting blocks are 512 by 512 texels and face/vertex records carry the
    /// expanded FBSP layouts, including a 30-byte light-grid cell.
    Fbsp,
}

/// Offset and byte length of one lump in a decoded BSP file.
#[derive(Debug, Clone, Copy)]
pub struct Lump {
    /// Byte offset of the lump from the start of the file.
    pub offset: usize,
    /// Byte length of the lump. A zero-length lump is valid when its offset is
    /// within the input.
    pub len: usize,
}

/// Decoded vertex record shared by planar, triangle-surface, and patch faces.
#[derive(Debug, Clone)]
pub struct Vertex {
    /// Position in BSP world units as `[x, y, z]`.
    pub pos: [f32; 3],
    /// Texture coordinates in the shader's ordinary UV convention.
    pub uv: [f32; 2],
    /// Normal vector in BSP coordinates; patch normals are interpolated.
    pub normal: [f32; 3],
    /// Lightmap coordinates within the surface's first style block.
    ///
    /// Use [`crate::bsp::LightmapAtlas::map_uv`] to convert these into atlas UVs.
    pub lm_uv: [f32; 2],
    /// Packed vertex RGBA8 color in `[r, g, b, a]` order.
    pub color: [u8; 4],
}

/// Decoded face record.
///
/// Vertex and element fields are half-open ranges: `first + count` is the first
/// index outside the range.  Negative/invalid indices are rejected for supported
/// face types during [`crate::bsp::Bsp::parse`].
#[derive(Debug, Clone)]
pub struct Face {
    /// Index into [`crate::bsp::Bsp::shaders`] for this face's shader.
    pub shader: i32,
    /// Fog record index from the face lump, or `-1`/format-specific sentinel
    /// when absent.  Fog records are size-checked but not decoded.
    pub fog: i32,
    /// Face type.  Common values are `FACETYPE_PLANAR`, `FACETYPE_PATCH`,
    /// `FACETYPE_TRISURF`, `FACETYPE_FLARE`, and `FACETYPE_FOLIAGE`.
    pub facetype: i32,
    /// Index of the first vertex in [`crate::bsp::Bsp::vertices`].
    pub first_vert: i32,
    /// Number of consecutive vertices used by this face.
    pub num_verts: i32,
    /// Index of the first triangle element in [`crate::bsp::Bsp::elements`].
    pub first_elem: i32,
    /// Number of consecutive element indices.
    pub num_elems: i32,
    /// Patch control-grid dimensions `[u, v]`.
    ///
    /// They are meaningful only for `FACETYPE_PATCH`: both dimensions are odd
    /// and at least 3 for the legacy Bezier evaluator.
    pub patch_cp: [i32; 2],
    /// Lightmap block of the first light style, or `-1` if the face has none.
    pub lm_texnum: i32,
    /// Compiler-provided lower LOD bound for a patch face.
    ///
    /// Patches with identical bounds are grouped to choose matching subdivision
    /// levels and avoid cracks.
    pub lod_mins: [f32; 3],
    /// Compiler-provided upper LOD bound for a patch face.
    pub lod_maxs: [f32; 3],
}

/// Half-open model-submodel ranges and axis-aligned bounds.
///
/// Model 0 is the world; positive model indices describe inline brush/patch
/// geometry.  Face and brush ranges are offsets into the BSP-wide arrays.
#[derive(Debug, Clone)]
pub struct Model {
    /// Inclusive model lower corner in BSP world units.
    pub mins: [f32; 3],
    /// Inclusive model upper corner in BSP world units.
    pub maxs: [f32; 3],
    /// First face in [`crate::bsp::Bsp::faces`].
    pub first_face: i32,
    /// Number of faces owned by this model.
    pub num_faces: i32,
    /// First brush in [`crate::bsp::Bsp::brushes`].
    pub first_brush: i32,
    /// Number of brushes owned by this model.
    pub num_brushes: i32,
}

/// Shader/material lump record.
#[derive(Debug, Clone)]
pub struct ShaderRef {
    /// Null-padded shader name decoded to a UTF-8 string.
    pub name: String,
    /// Surface behavior bitmask (for example [`crate::map::flags::SURF_SKY`]).
    pub surface_flags: i32,
    /// Volume/brush content bitmask (for example
    /// [`crate::map::flags::CONTENTS_SOLID`]).
    pub contents: i32,
}

/// Infinite plane equation `normal.dot(position) == dist`.
#[derive(Debug, Clone, Copy)]
pub struct Plane {
    /// Plane normal in BSP coordinates.
    pub normal: [f32; 3],
    /// Plane constant in the equation `normal.dot(point) == dist`.
    pub dist: f32,
}

/// Collision BSP node.
#[derive(Debug, Clone)]
pub struct Node {
    /// Index into [`crate::bsp::Bsp::planes`].
    pub plane: usize,
    /// Child nodes, one per split side.
    ///
    /// A non-negative value is a node index; a negative value is an encoded leaf
    /// index (`leaf = -child - 1`).
    pub children: [i32; 2],
    /// Integer node lower bounds in BSP units.
    pub mins: [i32; 3],
    /// Integer node upper bounds in BSP units.
    pub maxs: [i32; 3],
}

/// A leaf reached through negative child indices in the collision node tree.
#[derive(Debug, Clone)]
pub struct Leaf {
    /// Visibility cluster, or a format-sentinel negative value when not available.
    pub cluster: i32,
    /// Area index used by the source engine, preserved from the lump.
    pub area: i32,
    /// Integer leaf lower bounds in BSP units.
    pub mins: [i32; 3],
    /// Integer leaf upper bounds in BSP units.
    pub maxs: [i32; 3],
    /// First entry in [`crate::bsp::Bsp::leaf_faces`].
    pub first_leaf_face: usize,
    /// Number of face indices in this leaf.
    pub num_leaf_faces: usize,
    /// First entry in [`crate::bsp::Bsp::leaf_brushes`].
    pub first_leaf_brush: usize,
    /// Number of brush indices in this leaf.
    pub num_leaf_brushes: usize,
}

/// A plane-and-shader pair that bounds a brush.
#[derive(Debug, Clone)]
pub struct BrushSide {
    /// Index into [`crate::bsp::Bsp::planes`].
    pub plane: usize,
    /// Index into [`crate::bsp::Bsp::shaders`].
    pub shader: usize,
    /// FBSP side surface/index field; `None` for IBSP records.
    pub surface: Option<i32>,
}

/// Convex brush geometry and its inherited shader content.
#[derive(Debug, Clone)]
pub struct Brush {
    /// First entry in [`crate::bsp::Bsp::brush_sides`].
    pub first_side: usize,
    /// Number of consecutive brush-side records.
    pub num_sides: usize,
    /// Index into [`crate::bsp::Bsp::shaders`].
    pub shader: usize,
    /// Shader content bits copied from `shaders[shader]` during parsing.
    pub contents: i32,
}

/// Fully decoded BSP data and retained lump/diagnostic metadata.
///
/// Constructed values should normally come from [`crate::bsp::Bsp::parse`],
/// which validates ranges, planes, models, collision nodes, and node cycles.
/// Public arrays and ranges use indices in the same BSP-wide arrays as the
/// file format.
#[derive(Debug, Clone)]
pub struct Bsp {
    /// Detected header format.
    pub format: Format,
    /// Four-byte header magic decoded lossily as UTF-8.
    pub magic: String,
    /// Little-endian BSP header version.
    pub version: i32,
    /// Lump-table offsets and lengths in file order.
    pub lumps: Vec<Lump>,
    /// Raw entity lump as a lossless-where-possible UTF-8 string.
    pub entities: String,
    /// Quoted entities parsed from `entities`.
    pub parsed_entities: Vec<entities::Entity>,
    /// Decoded shader-reference records.
    pub shaders: Vec<ShaderRef>,
    /// Decoded plane records.
    pub planes: Vec<Plane>,
    /// Decoded collision BSP nodes.
    pub nodes: Vec<Node>,
    /// Decoded leaves.
    pub leafs: Vec<Leaf>,
    /// BSP-wide leaf face-index array.
    pub leaf_faces: Vec<usize>,
    /// BSP-wide leaf brush-index array.
    pub leaf_brushes: Vec<usize>,
    /// Decoded collision brushes.
    pub brushes: Vec<Brush>,
    /// Decoded brush-side records.
    pub brush_sides: Vec<BrushSide>,
    /// Decoded model/submodel bounds and ranges.
    pub models: Vec<Model>,
    /// Decoded vertex records.
    pub vertices: Vec<Vertex>,
    /// Triangle element indices, including indices relative to each face.
    pub elements: Vec<u32>,
    /// Decoded face records.
    pub faces: Vec<Face>,
    /// Packed style-0 lightmaps (empty when the map has none).
    pub lightmaps: LightmapAtlas,
    /// Baked light grid for lighting models (empty when the map has none).
    pub lightgrid: lightgrid::LightGrid,
    /// Collision facets of solid patch faces (legacy `CM_CreatePatch`).
    pub patches: Vec<patch::PatchCollide>,
    /// Patch-collision index for each face, or `None` if a face has no solid patch.
    pub face_patch: Vec<Option<usize>>,
    /// Record counts for decoded collision lumps and size-checked fogs.
    pub counts: Counts,
    /// Human-readable notes for unsupported, unconsumed, or skipped face/lump data.
    pub diagnostics: Vec<String>,
}

/// Record counts populated while decoding and validating a BSP.
#[derive(Debug, Clone, Default)]
pub struct Counts {
    /// Number of collision nodes decoded.
    pub nodes: usize,
    /// Number of leaves decoded.
    pub leafs: usize,
    /// Number of brushes decoded.
    pub brushes: usize,
    /// Number of brush sides decoded.
    pub brushsides: usize,
    /// Number of fog records size-checked but not decoded.
    pub fogs: usize,
}
