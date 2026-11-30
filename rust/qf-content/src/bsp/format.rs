use super::lightmap::LightmapAtlas;
use super::{entities, lightgrid, patch};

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

pub const FACETYPE_PLANAR: i32 = 1;
pub const FACETYPE_PATCH: i32 = 2;
/// Surface flag: don't collide against curves with this set.
pub const SURF_NONSOLID: i32 = super::super::map::flags::SURF_NONSOLID as i32;
pub const FACETYPE_TRISURF: i32 = 3;
pub const FACETYPE_FLARE: i32 = 4;
pub const FACETYPE_FOLIAGE: i32 = 5;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Format {
    /// "IBSP" (Quake 3 / RTCW), 17 lumps.
    Ibsp,
    /// "FBSP" (qfusion), 18 lumps, 4 lightmap styles per face/vertex.
    Fbsp,
}

#[derive(Debug, Clone, Copy)]
pub struct Lump {
    pub offset: usize,
    pub len: usize,
}

#[derive(Debug, Clone)]
pub struct Vertex {
    pub pos: [f32; 3],
    pub uv: [f32; 2],
    pub normal: [f32; 3],
    /// Lightmap coordinates within the surface's lightmap block (first style only).
    pub lm_uv: [f32; 2],
    pub color: [u8; 4],
}

#[derive(Debug, Clone)]
pub struct Face {
    pub shader: i32,
    pub fog: i32,
    pub facetype: i32,
    pub first_vert: i32,
    pub num_verts: i32,
    pub first_elem: i32,
    pub num_elems: i32,
    pub patch_cp: [i32; 2],
    /// Lightmap block of the first light style, or -1 if the face has none.
    pub lm_texnum: i32,
    /// Compiler-provided bounds; patches sharing them subdivide identically (LOD group).
    pub lod_mins: [f32; 3],
    pub lod_maxs: [f32; 3],
}

#[derive(Debug, Clone)]
pub struct Model {
    pub mins: [f32; 3],
    pub maxs: [f32; 3],
    pub first_face: i32,
    pub num_faces: i32,
    pub first_brush: i32,
    pub num_brushes: i32,
}

#[derive(Debug, Clone)]
pub struct ShaderRef {
    pub name: String,
    pub surface_flags: i32,
    pub contents: i32,
}

#[derive(Debug, Clone, Copy)]
pub struct Plane {
    pub normal: [f32; 3],
    pub dist: f32,
}

#[derive(Debug, Clone)]
pub struct Node {
    pub plane: usize,
    pub children: [i32; 2],
    pub mins: [i32; 3],
    pub maxs: [i32; 3],
}

#[derive(Debug, Clone)]
pub struct Leaf {
    pub cluster: i32,
    pub area: i32,
    pub mins: [i32; 3],
    pub maxs: [i32; 3],
    pub first_leaf_face: usize,
    pub num_leaf_faces: usize,
    pub first_leaf_brush: usize,
    pub num_leaf_brushes: usize,
}

#[derive(Debug, Clone)]
pub struct BrushSide {
    pub plane: usize,
    pub shader: usize,
    pub surface: Option<i32>,
}

#[derive(Debug, Clone)]
pub struct Brush {
    pub first_side: usize,
    pub num_sides: usize,
    pub shader: usize,
    pub contents: i32,
}

#[derive(Debug, Clone)]
pub struct Bsp {
    pub format: Format,
    pub magic: String,
    pub version: i32,
    pub lumps: Vec<Lump>,
    pub entities: String,
    pub parsed_entities: Vec<entities::Entity>,
    pub shaders: Vec<ShaderRef>,
    pub planes: Vec<Plane>,
    pub nodes: Vec<Node>,
    pub leafs: Vec<Leaf>,
    pub leaf_faces: Vec<usize>,
    pub leaf_brushes: Vec<usize>,
    pub brushes: Vec<Brush>,
    pub brush_sides: Vec<BrushSide>,
    pub models: Vec<Model>,
    pub vertices: Vec<Vertex>,
    pub elements: Vec<u32>,
    pub faces: Vec<Face>,
    /// Packed style-0 lightmaps (empty when the map has none).
    pub lightmaps: LightmapAtlas,
    /// Baked light grid for lighting models (empty when the map has none).
    pub lightgrid: lightgrid::LightGrid,
    /// Collision facets of solid patch faces (legacy `CM_CreatePatch`).
    pub patches: Vec<patch::PatchCollide>,
    /// Index into `patches` for each face, if it has collision data.
    pub face_patch: Vec<Option<usize>>,
    /// Record counts for decoded collision lumps and size-checked fogs.
    pub counts: Counts,
    pub diagnostics: Vec<String>,
}

#[derive(Debug, Clone, Default)]
pub struct Counts {
    pub nodes: usize,
    pub leafs: usize,
    pub brushes: usize,
    pub brushsides: usize,
    pub fogs: usize,
}
