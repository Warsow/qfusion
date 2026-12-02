use super::error::BspError;
use super::format::*;
use super::format::{
    L_BRUSHES, L_BRUSHSIDES, L_ELEMENTS, L_ENTITIES, L_FACES, L_FOGS, L_LIGHTARRAY, L_LIGHTGRID,
    L_MODELS, L_NODES, L_PLANES, L_SHADERS, L_VERTEXES,
};
use super::lightmap::LightmapAtlas;
use super::{entities, lightgrid, patch};

struct Rd<'a>(&'a [u8]);
impl Rd<'_> {
    fn i32(&self, o: usize) -> i32 {
        i32::from_le_bytes(self.0[o..o + 4].try_into().unwrap())
    }
    fn f32(&self, o: usize) -> f32 {
        f32::from_le_bytes(self.0[o..o + 4].try_into().unwrap())
    }
    fn f3(&self, o: usize) -> [f32; 3] {
        [self.f32(o), self.f32(o + 4), self.f32(o + 8)]
    }
}

fn cstr(b: &[u8]) -> String {
    let end = b.iter().position(|&c| c == 0).unwrap_or(b.len());
    String::from_utf8_lossy(&b[..end]).into_owned()
}

impl Bsp {
    /// Decodes a little-endian BSP byte buffer into the public CPU-side representation.
    ///
    /// Supported layouts are `IBSP` versions 46 and 47 (17 lump records) and
    /// `FBSP` version 1 (18 lump records).  The header must contain the complete
    /// lump table, and every lump range must lie inside the input.  Lump lengths
    /// used by this implementation must be exact multiples of their record size.
    ///
    /// This parser decodes entities, shader refs, planes, nodes, leaves, brushes,
    /// models, vertices, elements, faces, style-0 lightmaps, light-grid/luminous
    /// data, and solid Bezier patch collision.  Visibility, fog data, and other
    /// unsupported lumps are retained by offset/length or reported in
    /// [`crate::bsp::Bsp::diagnostics`]; they are not converted into public
    /// geometry structures.
    ///
    /// Before returning, the function validates face, model, brush, leaf, and
    /// node ranges, plane finiteness, the presence of a collision tree when
    /// collision records exist, and collision-node cycles.
    ///
    /// All returned world positions, plane distances, and box bounds use the
    /// source BSP coordinate system and its units.  There is no automatic scale
    /// or axis conversion.
    ///
    /// # Errors
    ///
    /// Returns [`crate::bsp::BspError::Truncated`] for short headers/lump tables,
    /// [`crate::bsp::BspError::BadMagic`] for an unknown magic,
    /// [`crate::bsp::BspError::UnsupportedVersion`] or
    /// [`crate::bsp::BspError::UnsupportedLayout`] for unsupported formats,
    /// lump range/size errors for malformed lump tables, and structural validation
    /// errors for corrupt collision or face records.
    ///
    /// # Example
    ///
    /// ```rust
    /// use qf_content::bsp::{Bsp, BspError};
    ///
    /// match Bsp::parse(&[]) {
    ///     Err(BspError::Truncated { needed, actual }) => {
    ///         assert_eq!(needed, 8);
    ///         assert_eq!(actual, 0);
    ///     }
    ///     _ => panic!("empty input must report the 8-byte header requirement"),
    /// }
    /// ```
    pub fn parse(data: &[u8]) -> Result<Bsp, BspError> {
        profiling::scope!("Bsp::parse");
        tracing::debug!(bytes = data.len(), "parsing BSP");
        if data.len() < 8 {
            return Err(BspError::Truncated {
                needed: 8,
                actual: data.len(),
            });
        }
        let magic: [u8; 4] = data[0..4].try_into().unwrap();
        let version = i32::from_le_bytes(data[4..8].try_into().unwrap());
        let magic_s = String::from_utf8_lossy(&magic).into_owned();
        let (format, nlumps) = match (&magic, version) {
            (b"FBSP", 1) => (Format::Fbsp, 18),
            (b"IBSP", 46 | 47) => (Format::Ibsp, 17),
            (b"RBSP", _) => {
                return Err(BspError::UnsupportedLayout(
                    "RBSP layout is not decoded".into(),
                ));
            }
            (b"FBSP" | b"IBSP", v) => {
                return Err(BspError::UnsupportedVersion {
                    magic: magic_s,
                    version: v,
                });
            }
            _ => return Err(BspError::BadMagic(magic)),
        };
        let header_len = 8 + nlumps * 8;
        if data.len() < header_len {
            return Err(BspError::Truncated {
                needed: header_len,
                actual: data.len(),
            });
        }
        let h = Rd(data);
        let mut lumps = Vec::new();
        for (i, &lump_name) in LUMP_NAMES.iter().take(nlumps).enumerate() {
            let (o, l) = (h.i32(8 + i * 8) as i64, h.i32(12 + i * 8) as i64);
            if o < 0 || l < 0 || o + l > data.len() as i64 {
                return Err(BspError::LumpOutOfBounds {
                    lump: lump_name,
                    offset: o,
                    len: l,
                    file_len: data.len(),
                });
            }
            lumps.push(Lump {
                offset: o as usize,
                len: l as usize,
            });
        }
        let slice = |i: usize| &data[lumps[i].offset..lumps[i].offset + lumps[i].len];
        let sized = |i: usize, size: usize| -> Result<usize, BspError> {
            if lumps[i].len % size != 0 {
                Err(BspError::BadLumpSize {
                    lump: LUMP_NAMES[i],
                    len: lumps[i].len,
                    item_size: size,
                })
            } else {
                Ok(lumps[i].len / size)
            }
        };
        // (vertex size, normal offset, face size, brushside size)
        let (vsize, voff_n, fsize, bssize) = match format {
            Format::Fbsp => (80, 52, 148, 12),
            Format::Ibsp => (44, 28, 104, 8),
        };
        // Offsets of the first lightmap coordinate pair and colour within a vertex.
        let (voff_lm, voff_color) = match format {
            Format::Fbsp => (20, 64),
            Format::Ibsp => (20, 40),
        };

        let entities = cstr(slice(L_ENTITIES));
        let parsed_entities = entities::parse_entities(&entities)
            .map_err(|e| BspError::InvalidEntities(e.to_string()))?;
        let n = sized(L_SHADERS, 72)?;
        let r = Rd(slice(L_SHADERS));
        let shaders: Vec<ShaderRef> = (0..n)
            .map(|i| ShaderRef {
                name: cstr(&r.0[i * 72..i * 72 + 64]),
                surface_flags: r.i32(i * 72 + 64),
                contents: r.i32(i * 72 + 68),
            })
            .collect();
        let n = sized(L_PLANES, 16)?;
        let r = Rd(slice(L_PLANES));
        let planes = (0..n)
            .map(|i| Plane {
                normal: r.f3(i * 16),
                dist: r.f32(i * 16 + 12),
            })
            .collect();
        let n = sized(L_NODES, 36)?;
        let r = Rd(slice(L_NODES));
        let nodes: Vec<Node> = (0..n)
            .map(|i| {
                let o = i * 36;
                Node {
                    plane: r.i32(o) as usize,
                    children: [r.i32(o + 4), r.i32(o + 8)],
                    mins: [r.i32(o + 12), r.i32(o + 16), r.i32(o + 20)],
                    maxs: [r.i32(o + 24), r.i32(o + 28), r.i32(o + 32)],
                }
            })
            .collect();
        let n = sized(L_LEAFS, 48)?;
        let r = Rd(slice(L_LEAFS));
        let leafs: Vec<Leaf> = (0..n)
            .map(|i| {
                let o = i * 48;
                Leaf {
                    cluster: r.i32(o),
                    area: r.i32(o + 4),
                    mins: [r.i32(o + 8), r.i32(o + 12), r.i32(o + 16)],
                    maxs: [r.i32(o + 20), r.i32(o + 24), r.i32(o + 28)],
                    first_leaf_face: r.i32(o + 32) as usize,
                    num_leaf_faces: r.i32(o + 36) as usize,
                    first_leaf_brush: r.i32(o + 40) as usize,
                    num_leaf_brushes: r.i32(o + 44) as usize,
                }
            })
            .collect();
        let n = sized(5, 4)?;
        let r = Rd(slice(5));
        let leaf_faces: Vec<usize> = (0..n).map(|i| r.i32(i * 4) as usize).collect();
        let n = sized(6, 4)?;
        let r = Rd(slice(6));
        let leaf_brushes: Vec<usize> = (0..n).map(|i| r.i32(i * 4) as usize).collect();
        let n = sized(L_BRUSHES, 12)?;
        let r = Rd(slice(L_BRUSHES));
        let brushes = (0..n)
            .map(|i| {
                let o = i * 12;
                Brush {
                    first_side: r.i32(o) as usize,
                    num_sides: r.i32(o + 4) as usize,
                    shader: r.i32(o + 8) as usize,
                    contents: 0,
                }
            })
            .collect::<Vec<_>>();
        let n = sized(L_BRUSHSIDES, bssize)?;
        let r = Rd(slice(L_BRUSHSIDES));
        let brush_sides: Vec<BrushSide> = (0..n)
            .map(|i| {
                let o = i * bssize;
                BrushSide {
                    plane: r.i32(o) as usize,
                    shader: r.i32(o + 4) as usize,
                    surface: (bssize == 12).then(|| r.i32(o + 8)),
                }
            })
            .collect::<Vec<_>>();
        let mut brushes = brushes;
        for brush in &mut brushes {
            if let Some(shader) = shaders.get(brush.shader) {
                brush.contents = shader.contents;
            }
        }
        let n = sized(L_MODELS, 40)?;
        let r = Rd(slice(L_MODELS));
        let models: Vec<Model> = (0..n)
            .map(|i| {
                let o = i * 40;
                Model {
                    mins: r.f3(o),
                    maxs: r.f3(o + 12),
                    first_face: r.i32(o + 24),
                    num_faces: r.i32(o + 28),
                    first_brush: r.i32(o + 32),
                    num_brushes: r.i32(o + 36),
                }
            })
            .collect();
        let n = sized(L_VERTEXES, vsize)?;
        let r = Rd(slice(L_VERTEXES));
        let vertices = (0..n)
            .map(|i| {
                let o = i * vsize;
                Vertex {
                    pos: r.f3(o),
                    uv: [r.f32(o + 12), r.f32(o + 16)],
                    normal: r.f3(o + voff_n),
                    lm_uv: [r.f32(o + voff_lm), r.f32(o + voff_lm + 4)],
                    color: r.0[o + voff_color..o + voff_color + 4].try_into().unwrap(),
                }
            })
            .collect::<Vec<_>>();
        let n = sized(L_ELEMENTS, 4)?;
        let r = Rd(slice(L_ELEMENTS));
        let elements = (0..n).map(|i| r.i32(i * 4) as u32).collect();
        let n = sized(L_FACES, fsize)?;
        let r = Rd(slice(L_FACES));
        let pc = fsize - 8;
        let faces: Vec<Face> = (0..n)
            .map(|i| {
                let o = i * fsize;
                Face {
                    shader: r.i32(o),
                    fog: r.i32(o + 4),
                    facetype: r.i32(o + 8),
                    first_vert: r.i32(o + 12),
                    num_verts: r.i32(o + 16),
                    first_elem: r.i32(o + 20),
                    num_elems: r.i32(o + 24),
                    patch_cp: [r.i32(o + pc), r.i32(o + pc + 4)],
                    lm_texnum: match format {
                        Format::Fbsp if r.0[o + 28] == 255 => -1,
                        Format::Fbsp => r.i32(o + 36),
                        Format::Ibsp => r.i32(o + 28),
                    },
                    lod_mins: r.f3(o + pc - 36),
                    lod_maxs: r.f3(o + pc - 24),
                }
            })
            .collect();
        let counts = Counts {
            nodes: nodes.len(),
            leafs: leafs.len(),
            brushes: brushes.len(),
            brushsides: brush_sides.len(),
            fogs: sized(L_FOGS, 72)?,
        };

        let lightmaps = LightmapAtlas::build(
            slice(14),
            match format {
                Format::Fbsp => 512,
                Format::Ibsp => 128,
            },
            faces.iter().map(|f: &Face| f.lm_texnum),
        );
        let lightgrid = {
            let (mins, maxs) = models
                .first()
                .map_or(([0.0; 3], [0.0; 3]), |m| (m.mins, m.maxs));
            let grid_size = parsed_entities
                .iter()
                .find(|e| e.get("classname") == Some("worldspawn"))
                .and_then(|e| e.get("gridsize"))
                .and_then(|text| {
                    let v: Vec<f32> = text
                        .split_ascii_whitespace()
                        .map(str::parse)
                        .collect::<Result<_, _>>()
                        .ok()?;
                    <[f32; 3]>::try_from(v).ok()
                });
            match format {
                Format::Fbsp => lightgrid::LightGrid::parse_fbsp(
                    slice(L_LIGHTGRID),
                    slice(L_LIGHTARRAY),
                    mins,
                    maxs,
                    grid_size,
                ),
                Format::Ibsp => {
                    lightgrid::LightGrid::parse(slice(L_LIGHTGRID), mins, maxs, grid_size)
                }
            }
        };
        let mut bsp = Bsp {
            format,
            magic: magic_s,
            version,
            lumps,
            entities,
            parsed_entities,
            shaders,
            planes,
            nodes,
            leafs,
            leaf_faces,
            leaf_brushes,
            brushes,
            brush_sides,
            models,
            vertices,
            elements,
            faces,
            lightmaps,
            lightgrid,
            patches: Vec::new(),
            face_patch: Vec::new(),
            counts,
            diagnostics: Vec::new(),
        };
        bsp.validate()?;
        bsp.build_patch_collision();
        for (i, &lump_name) in LUMP_NAMES.iter().take(nlumps).enumerate().skip(16) {
            if i == L_LIGHTARRAY {
                continue;
            }
            if bsp.lumps[i].len > 0 {
                bsp.diagnostics.push(format!(
                    "lump {} ({}) present ({} bytes): preserved as offset/len only, not decoded",
                    i, lump_name, bsp.lumps[i].len
                ));
            }
        }
        if bsp.counts.fogs > 0 {
            bsp.diagnostics.push(format!(
                "{} fog records are size-checked but not decoded",
                bsp.counts.fogs
            ));
        }
        let mut by_type = [0usize; 6];
        for f in &bsp.faces {
            by_type[f.facetype.clamp(0, 5) as usize] += 1;
        }
        if by_type[FACETYPE_PATCH as usize] > 0 {
            bsp.diagnostics.push(format!(
                "{} patch faces (bezier): tessellated for rendering, {} collidable",
                by_type[2],
                bsp.patches.len()
            ));
        }
        for (t, n) in [
            (FACETYPE_FLARE, "flare"),
            (FACETYPE_FOLIAGE, "foliage"),
            (0, "bad-type"),
        ] {
            if by_type[t as usize] > 0 {
                bsp.diagnostics
                    .push(format!("{} {n} faces are skipped", by_type[t as usize]));
            }
        }
        tracing::debug!(
            format = ?bsp.format,
            vertices = bsp.vertices.len(),
            faces = bsp.faces.len(),
            models = bsp.models.len(),
            patches = bsp.patches.len(),
            diagnostics = bsp.diagnostics.len(),
            "parsed BSP"
        );
        Ok(bsp)
    }

    fn validate(&self) -> Result<(), BspError> {
        if self.nodes.is_empty()
            && (!self.leafs.is_empty()
                || !self.leaf_faces.is_empty()
                || !self.leaf_brushes.is_empty()
                || !self.brushes.is_empty()
                || !self.brush_sides.is_empty())
        {
            return Err(BspError::MissingCollisionTree);
        }
        for f in &self.faces {
            if f.shader < 0 || f.shader as usize >= self.shaders.len() {
                return Err(BspError::IndexOutOfRange {
                    what: "face.shader".into(),
                    index: f.shader as i64,
                    limit: self.shaders.len(),
                });
            }
            if matches!(
                f.facetype,
                FACETYPE_PLANAR | FACETYPE_TRISURF | FACETYPE_PATCH
            ) {
                check_range("face verts", f.first_vert, f.num_verts, self.vertices.len())?;
                check_range(
                    "face elements",
                    f.first_elem,
                    f.num_elems,
                    self.elements.len(),
                )?;
            }
            if matches!(f.facetype, FACETYPE_PLANAR | FACETYPE_TRISURF) && f.num_elems % 3 != 0 {
                return Err(BspError::IndexOutOfRange {
                    what: "face elements (not a multiple of 3)".into(),
                    index: f.num_elems as i64,
                    limit: 3,
                });
            }
            if matches!(f.facetype, FACETYPE_PLANAR | FACETYPE_TRISURF) {
                let s = f.first_elem as usize;
                for &e in &self.elements[s..s + f.num_elems as usize] {
                    if e >= f.num_verts as u32 {
                        return Err(BspError::IndexOutOfRange {
                            what: "element".into(),
                            index: e as i64,
                            limit: f.num_verts as usize,
                        });
                    }
                }
            }
        }
        for m in &self.models {
            check_range("model faces", m.first_face, m.num_faces, self.faces.len())?;
            check_range(
                "model brushes",
                m.first_brush,
                m.num_brushes,
                self.brushes.len(),
            )?;
        }
        for (index, p) in self.planes.iter().enumerate() {
            if !p.dist.is_finite()
                || p.normal.iter().any(|c| !c.is_finite())
                || p.normal.iter().all(|c| *c == 0.0)
            {
                return Err(BspError::InvalidPlane { index });
            }
        }
        for node in &self.nodes {
            if node.plane >= self.planes.len() {
                return Err(BspError::IndexOutOfRange {
                    what: "node.plane".into(),
                    index: node.plane as i64,
                    limit: self.planes.len(),
                });
            }
            for &child in &node.children {
                if child >= 0 {
                    if child as usize >= self.nodes.len() {
                        return Err(BspError::IndexOutOfRange {
                            what: "node.child".into(),
                            index: child as i64,
                            limit: self.nodes.len(),
                        });
                    }
                } else {
                    let leaf = -(child as i64) - 1;
                    if leaf < 0 || leaf as usize >= self.leafs.len() {
                        return Err(BspError::IndexOutOfRange {
                            what: "node.leaf".into(),
                            index: leaf,
                            limit: self.leafs.len(),
                        });
                    }
                }
            }
        }
        let mut node_state = vec![0u8; self.nodes.len()];
        for root in 0..self.nodes.len() {
            if node_state[root] != 0 {
                continue;
            }
            let mut stack = vec![(root, false)];
            while let Some((index, leaving)) = stack.pop() {
                if leaving {
                    node_state[index] = 2;
                    continue;
                }
                if node_state[index] == 2 {
                    continue;
                }
                if node_state[index] == 1 {
                    return Err(BspError::NodeCycle { index });
                }
                node_state[index] = 1;
                stack.push((index, true));
                for &child in self.nodes[index].children.iter().rev() {
                    if child >= 0 {
                        let child = child as usize;
                        if node_state[child] == 1 {
                            return Err(BspError::NodeCycle { index: child });
                        }
                        if node_state[child] == 0 {
                            stack.push((child, false));
                        }
                    }
                }
            }
        }
        for leaf in &self.leafs {
            check_range(
                "leaf faces",
                leaf.first_leaf_face as i32,
                leaf.num_leaf_faces as i32,
                self.leaf_faces.len(),
            )?;
            check_range(
                "leaf brushes",
                leaf.first_leaf_brush as i32,
                leaf.num_leaf_brushes as i32,
                self.leaf_brushes.len(),
            )?;
            for &face in
                &self.leaf_faces[leaf.first_leaf_face..leaf.first_leaf_face + leaf.num_leaf_faces]
            {
                if face >= self.faces.len() {
                    return Err(BspError::IndexOutOfRange {
                        what: "leaf.face".into(),
                        index: face as i64,
                        limit: self.faces.len(),
                    });
                }
            }
            for &brush in &self.leaf_brushes
                [leaf.first_leaf_brush..leaf.first_leaf_brush + leaf.num_leaf_brushes]
            {
                if brush >= self.brushes.len() {
                    return Err(BspError::IndexOutOfRange {
                        what: "leaf.brush".into(),
                        index: brush as i64,
                        limit: self.brushes.len(),
                    });
                }
            }
        }
        for brush in &self.brushes {
            check_range(
                "brush sides",
                brush.first_side as i32,
                brush.num_sides as i32,
                self.brush_sides.len(),
            )?;
            if brush.shader >= self.shaders.len() {
                return Err(BspError::IndexOutOfRange {
                    what: "brush.shader".into(),
                    index: brush.shader as i64,
                    limit: self.shaders.len(),
                });
            }
        }
        for side in &self.brush_sides {
            if side.plane >= self.planes.len() {
                return Err(BspError::IndexOutOfRange {
                    what: "brushside.plane".into(),
                    index: side.plane as i64,
                    limit: self.planes.len(),
                });
            }
            if side.shader >= self.shaders.len() {
                return Err(BspError::IndexOutOfRange {
                    what: "brushside.shader".into(),
                    index: side.shader as i64,
                    limit: self.shaders.len(),
                });
            }
        }
        Ok(())
    }

    /// Builds collision facets for every solid patch face (legacy `CMod_LoadFace`).
    fn build_patch_collision(&mut self) {
        let mut patches = Vec::new();
        let mut face_patch = vec![None; self.faces.len()];
        for (index, f) in self.faces.iter().enumerate() {
            if f.facetype != FACETYPE_PATCH || !patch::valid_control_points(f.patch_cp, f.num_verts)
            {
                continue;
            }
            let shader = &self.shaders[f.shader as usize];
            if shader.contents == 0 || shader.surface_flags & SURF_NONSOLID != 0 {
                continue;
            }
            let verts =
                &self.vertices[f.first_vert as usize..(f.first_vert + f.num_verts) as usize];
            let points: Vec<[f32; 3]> = verts.iter().map(|v| v.pos).collect();
            let cp = [f.patch_cp[0] as usize, f.patch_cp[1] as usize];
            if let Some((mins, maxs, facets)) = patch::build_facets(&points, cp) {
                face_patch[index] = Some(patches.len());
                patches.push(patch::PatchCollide {
                    face: index,
                    shader: f.shader as usize,
                    contents: shader.contents,
                    bounds: qf_math::Bounds::new(mins.into(), maxs.into()),
                    facets,
                });
            }
        }
        self.patches = patches;
        self.face_patch = face_patch;
    }

    /// Subdivision exponents per patch face. Patches with identical LOD bounds
    /// share the maximum flatness so neighbouring curves do not crack.
    pub(super) fn patch_flatness(&self, level: f32) -> Vec<Option<[u32; 2]>> {
        use std::collections::HashMap;
        let key = |f: &Face| -> [u32; 6] {
            let b = [
                f.lod_mins[0],
                f.lod_mins[1],
                f.lod_mins[2],
                f.lod_maxs[0],
                f.lod_maxs[1],
                f.lod_maxs[2],
            ];
            b.map(f32::to_bits)
        };
        let mut own = vec![None; self.faces.len()];
        let mut groups: HashMap<[u32; 6], [u32; 2]> = HashMap::new();
        for (i, f) in self.faces.iter().enumerate() {
            if f.facetype != FACETYPE_PATCH || !patch::valid_control_points(f.patch_cp, f.num_verts)
            {
                continue;
            }
            let points: Vec<[f32; 3]> = self.vertices
                [f.first_vert as usize..(f.first_vert + f.num_verts) as usize]
                .iter()
                .map(|v| v.pos)
                .collect();
            let cp = [f.patch_cp[0] as usize, f.patch_cp[1] as usize];
            let flat = patch::flatness(level, &points, cp);
            let group = groups.entry(key(f)).or_insert(flat);
            group[0] = group[0].max(flat[0]);
            group[1] = group[1].max(flat[1]);
            own[i] = Some(key(f));
        }
        own.iter()
            .map(|k: &Option<[u32; 6]>| k.map(|k| groups[&k]))
            .collect()
    }
}

fn check_range(what: &str, first: i32, num: i32, limit: usize) -> Result<(), BspError> {
    if first < 0 || num < 0 || (first as i64 + num as i64) > limit as i64 {
        return Err(BspError::IndexOutOfRange {
            what: what.into(),
            index: first as i64 + num as i64,
            limit,
        });
    }
    Ok(())
}
