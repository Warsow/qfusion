use super::error::BspError;
use super::format::*;
use super::patch;

impl Bsp {
    /// Triangle mesh of a model (0 = world): planar and trisurf faces, plus
    /// patches tessellated at the legacy default `r_subdivisions`.
    pub fn model_mesh(&self, model: usize) -> Result<WorldMesh, BspError> {
        profiling::scope!("Bsp::model_mesh");
        tracing::debug!(model, "building BSP model mesh");
        let m = self.models.get(model).ok_or(BspError::IndexOutOfRange {
            what: "model".into(),
            index: model as i64,
            limit: self.models.len(),
        })?;
        let mut mesh = WorldMesh::default();
        let mut flatness = None;
        for (face_index, f) in self.faces
            [m.first_face as usize..(m.first_face + m.num_faces) as usize]
            .iter()
            .enumerate()
        {
            if f.facetype == FACETYPE_PATCH {
                let face_index = m.first_face as usize + face_index;
                let flat = flatness
                    .get_or_insert_with(|| self.patch_flatness(patch::RENDER_SUBDIVISIONS))
                    [face_index];
                let Some(flat) = flat else {
                    mesh.skipped_faces += 1;
                    continue;
                };
                let verts =
                    &self.vertices[f.first_vert as usize..(f.first_vert + f.num_verts) as usize];
                let positions: Vec<_> = verts.iter().map(|v| v.pos).collect();
                let normals: Vec<_> = verts.iter().map(|v| v.normal).collect();
                let uvs: Vec<_> = verts.iter().map(|v| v.uv).collect();
                let lm_uvs: Vec<_> = verts
                    .iter()
                    .map(|v| self.lightmaps.map_uv(f.lm_texnum, v.lm_uv))
                    .collect();
                let colors: Vec<_> = verts.iter().map(|v| v.color.map(f32::from)).collect();
                let cp = [f.patch_cp[0] as usize, f.patch_cp[1] as usize];
                let grid =
                    patch::tessellate_lit(&positions, &normals, &uvs, &lm_uvs, &colors, cp, flat);
                let base = mesh.positions.len() as u32;
                mesh.positions.extend(grid.positions);
                mesh.normals.extend(grid.normals);
                mesh.uvs.extend(grid.uvs);
                mesh.lm_uvs.extend(grid.lm_uvs);
                mesh.colors.extend(
                    grid.colors
                        .iter()
                        .map(|c| c.map(|x| x.round().clamp(0.0, 255.0) as u8)),
                );
                let indices = patch::grid_indices(grid.size);
                mesh.triangle_shaders
                    .extend(std::iter::repeat_n(f.shader as u32, indices.len() / 3));
                mesh.indices.extend(indices.iter().map(|i| base + i));
                mesh.patch_triangles += indices.len() / 3;
                continue;
            }
            if !matches!(f.facetype, FACETYPE_PLANAR | FACETYPE_TRISURF) {
                mesh.skipped_faces += 1;
                continue;
            }
            let base = mesh.positions.len() as u32;
            for v in &self.vertices[f.first_vert as usize..(f.first_vert + f.num_verts) as usize] {
                mesh.positions.push(v.pos);
                mesh.normals.push(v.normal);
                mesh.uvs.push(v.uv);
                mesh.lm_uvs
                    .push(self.lightmaps.map_uv(f.lm_texnum, v.lm_uv));
                mesh.colors.push(v.color);
            }
            let e = &self.elements[f.first_elem as usize..(f.first_elem + f.num_elems) as usize];
            for tri in e.as_chunks::<3>().0 {
                mesh.indices.extend(tri.iter().map(|i| base + i));
                mesh.triangle_shaders.push(f.shader as u32);
            }
        }
        tracing::debug!(
            model,
            vertices = mesh.positions.len(),
            triangles = mesh.indices.len() / 3,
            patch_triangles = mesh.patch_triangles,
            skipped_faces = mesh.skipped_faces,
            "built BSP model mesh"
        );
        Ok(mesh)
    }
}
#[derive(Debug, Default, Clone)]
pub struct WorldMesh {
    pub positions: Vec<[f32; 3]>,
    pub normals: Vec<[f32; 3]>,
    pub uvs: Vec<[f32; 2]>,
    /// Atlas lightmap coordinates; `[-1, -1]` where the surface has no lightmap.
    pub lm_uvs: Vec<[f32; 2]>,
    pub colors: Vec<[u8; 4]>,
    pub indices: Vec<u32>,
    /// Shader reference index per triangle.
    pub triangle_shaders: Vec<u32>,
    pub skipped_faces: usize,
    /// Triangles that came from tessellated patches.
    pub patch_triangles: usize,
}

impl WorldMesh {
    pub fn bounds(&self) -> Option<([f32; 3], [f32; 3])> {
        let mut it = self.positions.iter();
        let first = *it.next()?;
        Some(it.fold((first, first), |(mut lo, mut hi), p| {
            for k in 0..3 {
                lo[k] = lo[k].min(p[k]);
                hi[k] = hi[k].max(p[k]);
            }
            (lo, hi)
        }))
    }

    pub fn to_obj(&self) -> String {
        use std::fmt::Write;
        let mut s = String::new();
        for p in &self.positions {
            let _ = writeln!(s, "v {} {} {}", p[0], p[1], p[2]);
        }
        for t in self.indices.as_chunks::<3>().0 {
            let _ = writeln!(s, "f {} {} {}", t[0] + 1, t[1] + 1, t[2] + 1);
        }
        s
    }
}
