use qf_math::Vec3;

use super::*;
use crate::skin::SkinMap;

pub(crate) fn normalize_quaternion(mut rotate: [f32; 4]) -> Option<[f32; 4]> {
    if !rotate.iter().all(|value| value.is_finite()) {
        return None;
    }
    let mut length = rotate.iter().map(|value| value * value).sum::<f32>().sqrt();
    if !length.is_finite() || length <= 1e-8 {
        return None;
    }
    for value in &mut rotate {
        *value /= length;
    }
    if rotate[3] > 0.0 {
        for value in &mut rotate {
            *value = -*value;
        }
    }
    length = rotate.iter().map(|value| value * value).sum::<f32>().sqrt();
    if !length.is_finite() || length <= 1e-8 {
        None
    } else {
        Some(rotate)
    }
}

#[derive(Clone, Copy)]
struct Mat4 {
    rows: [[f32; 4]; 4],
}

impl Mat4 {
    fn identity() -> Self {
        Self {
            rows: [
                [1.0, 0.0, 0.0, 0.0],
                [0.0, 1.0, 0.0, 0.0],
                [0.0, 0.0, 1.0, 0.0],
                [0.0, 0.0, 0.0, 1.0],
            ],
        }
    }

    fn from_transform(translate: [f32; 3], q: [f32; 4], scale: [f32; 3]) -> Self {
        let [x, y, z, w] = q;
        let xx = x * x;
        let yy = y * y;
        let zz = z * z;
        let xy = x * y;
        let xz = x * z;
        let yz = y * z;
        let wx = w * x;
        let wy = w * y;
        let wz = w * z;
        Self {
            rows: [
                [
                    (1.0 - 2.0 * (yy + zz)) * scale[0],
                    2.0 * (xy - wz) * scale[1],
                    2.0 * (xz + wy) * scale[2],
                    translate[0],
                ],
                [
                    2.0 * (xy + wz) * scale[0],
                    (1.0 - 2.0 * (xx + zz)) * scale[1],
                    2.0 * (yz - wx) * scale[2],
                    translate[1],
                ],
                [
                    2.0 * (xz - wy) * scale[0],
                    2.0 * (yz + wx) * scale[1],
                    (1.0 - 2.0 * (xx + yy)) * scale[2],
                    translate[2],
                ],
                [0.0, 0.0, 0.0, 1.0],
            ],
        }
    }

    fn mul(self, rhs: Self) -> Self {
        let mut rows = [[0.0f32; 4]; 4];
        for row in 0..4 {
            for column in 0..4 {
                rows[row][column] = (0..4)
                    .map(|k| self.rows[row][k] * rhs.rows[k][column])
                    .sum();
            }
        }
        Self { rows }
    }

    fn transform_point(self, point: Vec3) -> Vec3 {
        Vec3::new(
            self.rows[0][0] * point.x
                + self.rows[0][1] * point.y
                + self.rows[0][2] * point.z
                + self.rows[0][3],
            self.rows[1][0] * point.x
                + self.rows[1][1] * point.y
                + self.rows[1][2] * point.z
                + self.rows[1][3],
            self.rows[2][0] * point.x
                + self.rows[2][1] * point.y
                + self.rows[2][2] * point.z
                + self.rows[2][3],
        )
    }

    fn transform_normal(self, normal: Vec3) -> Option<Vec3> {
        let inverse = self.inverse()?;
        Some(Vec3::new(
            inverse.rows[0][0] * normal.x
                + inverse.rows[1][0] * normal.y
                + inverse.rows[2][0] * normal.z,
            inverse.rows[0][1] * normal.x
                + inverse.rows[1][1] * normal.y
                + inverse.rows[2][1] * normal.z,
            inverse.rows[0][2] * normal.x
                + inverse.rows[1][2] * normal.y
                + inverse.rows[2][2] * normal.z,
        ))
    }

    fn inverse(self) -> Option<Self> {
        let mut augmented = [[0.0f32; 8]; 4];
        for row in 0..4 {
            augmented[row][..4].copy_from_slice(&self.rows[row]);
            augmented[row][4 + row] = 1.0;
        }
        for column in 0..4 {
            let pivot_row = (column..4).find(|&row| augmented[row][column].abs() > 1e-8)?;
            augmented.swap(column, pivot_row);
            let pivot = augmented[column][column];
            if !pivot.is_finite() || pivot.abs() <= 1e-8 {
                return None;
            }
            for value in &mut augmented[column] {
                *value /= pivot;
            }
            for row in 0..4 {
                if row == column {
                    continue;
                }
                let factor = augmented[row][column];
                for value_index in 0..8 {
                    augmented[row][value_index] -= factor * augmented[column][value_index];
                }
            }
        }
        let mut inverse = [[0.0f32; 4]; 4];
        for row in 0..4 {
            inverse[row].copy_from_slice(&augmented[row][4..8]);
        }
        Some(Self { rows: inverse })
    }
}

impl IqmModel {
    /// Bakes the model at the standing frame chosen by [`IqmModel::standing_frame`](crate::iqm::IqmModel::standing_frame).
    ///
    /// This is a convenience for CPU posing; it does not consult
    /// [`standing_frame_from_config`](crate::iqm::standing_frame_from_config) or animate
    /// over time.  The selected index is used only as a frame index:
    /// [`IqmModel::standing_frame`](crate::iqm::IqmModel::standing_frame) already clamps named matches to the available frame list,
    /// and models with no frames bake from pose offsets.
    ///
    /// # Errors
    ///
    /// Returns [`IqmError`](crate::iqm::IqmError) for invalid joints or poses, malformed
    /// frame channels, out-of-range blend or surface indices, or non-finite computed values.
    ///
    /// # Examples
    ///
    /// An empty pose model is still a valid CPU-baked model with no surfaces:
    ///
    /// ```
    /// use qf_content::iqm::IqmModel;
    ///
    /// let model = IqmModel {
    ///     name: String::new(),
    ///     meshes: Vec::new(),
    ///     vertices: Vec::new(),
    ///     triangles: Vec::new(),
    ///     joints: Vec::new(),
    ///     poses: Vec::new(),
    ///     animations: Vec::new(),
    ///     frames: Vec::new(),
    ///     frame_channels: 0,
    ///     frame_bounds: Vec::new(),
    /// };
    /// let baked = model.bake_standing_pose()?;
    /// assert!(baked.surfaces.is_empty());
    /// assert_eq!(baked.bounds.radius, 0.0);
    /// # Ok::<(), qf_content::iqm::IqmError>(())
    /// ```
    pub fn bake_standing_pose(&self) -> Result<BakedIqmModel, IqmError> {
        self.bake_frame(self.standing_frame())
    }

    /// Evaluates one zero-based frame and produces CPU-ready skinned surfaces.
    ///
    /// For a model with frames, `frame` must select an existing vector in
    /// [`IqmModel::frames`](crate::iqm::IqmModel::frames).  Models with no frames ignore a frame index for data lookup
    /// and bake from each pose's ten channel-offset values.  In either case, no
    /// interpolation is performed.
    ///
    /// Base joint transforms are composed in parent-first hierarchy order.  Each pose starts
    /// from its offset and scale, and each masked frame channel contributes
    /// `offset + frame_u16 * scale`.  Translation is channels 0-2, quaternion rotation is
    /// 3-6 in `[x, y, z, w]` order, and scale is 7-9.  The resulting pose matrices are
    /// multiplied by base inverse matrices, and vertices are blended by positive weights;
    /// weights sum to a normalization factor at bake time.
    ///
    /// Triangle indices in each returned surface are remapped relative to that surface's
    /// vertex range.  If the selected frame has an entry in [`IqmModel::frame_bounds`](crate::iqm::IqmModel::frame_bounds), it
    /// is copied unchanged; otherwise the bounds are calculated from the baked positions.
    ///
    /// # Errors
    ///
    /// Returns [`IqmError::BadIndex`](crate::iqm::IqmError::BadIndex) for a bad frame, blend, mesh, or triangle index;
    /// [`IqmError::BadParent`](crate::iqm::IqmError::BadParent) for a malformed joint/pose hierarchy; [`IqmError::Truncated`](crate::iqm::IqmError::Truncated)
    /// or [`IqmError::BadCount`](crate::iqm::IqmError::BadCount) for missing or extra frame channels; and
    /// [`IqmError::BadFloat`](crate::iqm::IqmError::BadFloat) or [`IqmError::BadSize`](crate::iqm::IqmError::BadSize) for invalid transforms or computed
    /// values.
    pub fn bake_frame(&self, frame: usize) -> Result<BakedIqmModel, IqmError> {
        if frame >= self.frames.len() && !self.frames.is_empty() {
            return Err(IqmError::BadIndex("frame"));
        }

        let frame_index = (!self.frames.is_empty()).then_some(frame);
        let mut base_world = vec![Mat4::identity(); self.joints.len()];
        let mut base_inverse = vec![Mat4::identity(); self.joints.len()];
        let mut pose_world = vec![Mat4::identity(); self.joints.len()];

        for (joint_index, joint) in self.joints.iter().enumerate() {
            let rotate =
                normalize_quaternion(joint.rotate).ok_or(IqmError::BadFloat("joint quaternion"))?;
            let local = Mat4::from_transform(joint.translate, rotate, joint.scale);
            base_world[joint_index] = if joint.parent >= 0 {
                let parent =
                    usize::try_from(joint.parent).map_err(|_| IqmError::BadParent("joint"))?;
                if parent >= joint_index {
                    return Err(IqmError::BadParent("joint"));
                }
                base_world[parent].mul(local)
            } else {
                local
            };
            base_inverse[joint_index] = base_world[joint_index]
                .inverse()
                .ok_or(IqmError::BadSize("inverse joint transform"))?;
        }

        let mut frame_cursor = 0usize;
        let frame_data = frame_index.and_then(|index| self.frames.get(index));
        for (pose_index, pose) in self.poses.iter().enumerate() {
            let mut channels = pose.channel_offset;
            if let Some(data) = frame_data {
                for channel_index in 0..10 {
                    if pose.mask & (1u32 << channel_index) != 0 {
                        let value = data
                            .get(frame_cursor)
                            .copied()
                            .ok_or(IqmError::Truncated("frame channel"))?;
                        frame_cursor += 1;
                        channels[channel_index] = pose.channel_offset[channel_index]
                            + f32::from(value) * pose.channel_scale[channel_index];
                    }
                }
            }

            let joint = self
                .joints
                .get(pose_index)
                .ok_or(IqmError::BadCount("pose"))?;
            let rotate = [channels[3], channels[4], channels[5], channels[6]];
            let rotate =
                normalize_quaternion(rotate).ok_or(IqmError::BadFloat("pose quaternion"))?;
            let local = Mat4::from_transform(
                [channels[0], channels[1], channels[2]],
                rotate,
                [channels[7], channels[8], channels[9]],
            );
            pose_world[pose_index] = if pose.parent >= 0 {
                let parent =
                    usize::try_from(pose.parent).map_err(|_| IqmError::BadParent("pose"))?;
                if parent >= pose_index {
                    return Err(IqmError::BadParent("pose"));
                }
                if joint.parent != pose.parent {
                    return Err(IqmError::BadParent("pose"));
                }
                pose_world[parent].mul(local)
            } else {
                if joint.parent != -1 {
                    return Err(IqmError::BadParent("pose"));
                }
                local
            };
        }
        if let Some(data) = frame_data
            && frame_cursor != data.len()
        {
            return Err(IqmError::BadCount("frame channel"));
        }

        let mut skin_matrices = Vec::with_capacity(self.joints.len());
        for index in 0..self.joints.len() {
            skin_matrices.push(pose_world[index].mul(base_inverse[index]));
        }

        let mut baked_positions = Vec::with_capacity(self.vertices.len());
        let mut baked_normals = Vec::with_capacity(self.vertices.len());
        for vertex in &self.vertices {
            let mut position = Vec3::ZERO;
            let mut normal = Vec3::ZERO;
            let mut weight_sum = 0.0f32;
            if skin_matrices.is_empty() {
                position = vertex.position;
                normal = vertex.normal;
            } else {
                for (weight, index) in vertex.blend_weights.iter().zip(vertex.blend_indices.iter())
                {
                    if *weight <= 0.0 {
                        continue;
                    }
                    let matrix = skin_matrices
                        .get(*index as usize)
                        .ok_or(IqmError::BadIndex("blend"))?;
                    position += matrix.transform_point(vertex.position) * *weight;
                    normal += matrix
                        .transform_normal(vertex.normal)
                        .unwrap_or(vertex.normal)
                        * *weight;
                    weight_sum += *weight;
                }
                if weight_sum > 0.0 {
                    position /= weight_sum;
                    normal = if normal.length_squared() > 0.0 {
                        normal.normalized()
                    } else {
                        Vec3::Z
                    };
                } else {
                    position = vertex.position;
                    normal = vertex.normal;
                }
            }
            if !position.to_array().iter().all(|v| v.is_finite())
                || !normal.to_array().iter().all(|v| v.is_finite())
            {
                return Err(IqmError::BadFloat("baked vertex"));
            }
            baked_positions.push(position);
            baked_normals.push(normal);
        }

        let mut surfaces = Vec::with_capacity(self.meshes.len().min(MAX_MESHES));
        for mesh in &self.meshes {
            let first = mesh.first_vertex as usize;
            let count = mesh.num_vertices as usize;
            let last = first
                .checked_add(count)
                .ok_or(IqmError::BadCount("mesh vertex"))?;
            let positions = baked_positions
                .get(first..last)
                .ok_or(IqmError::BadIndex("mesh vertex"))?;
            let normals = baked_normals
                .get(first..last)
                .ok_or(IqmError::BadIndex("mesh normal"))?;
            let uvs = self
                .vertices
                .get(first..last)
                .ok_or(IqmError::BadIndex("mesh uv"))?
                .iter()
                .map(|vertex| vertex.uv)
                .collect::<Vec<_>>();

            let mut triangles = Vec::new();
            let triangle_first = mesh.first_triangle as usize;
            let triangle_count = mesh.num_triangles as usize;
            let triangle_last = triangle_first
                .checked_add(triangle_count)
                .ok_or(IqmError::BadCount("mesh triangle"))?;
            for triangle in self
                .triangles
                .get(triangle_first..triangle_last)
                .ok_or(IqmError::BadIndex("mesh triangle"))?
            {
                let mut local = [0u32; 3];
                for (target, index) in local.iter_mut().zip(triangle.iter()) {
                    let offset =
                        usize::try_from(*index).map_err(|_| IqmError::BadIndex("triangle"))?;
                    if offset < first || offset >= last {
                        return Err(IqmError::BadIndex("mesh triangle"));
                    }
                    *target = (offset - first) as u32;
                }
                triangles.push(local);
            }
            surfaces.push(IqmBakedSurface {
                name: mesh.name.clone(),
                material: mesh.material.clone(),
                positions: positions.to_vec(),
                normals: normals.to_vec(),
                uvs,
                triangles,
            });
        }

        let bounds = if let Some(frame) = frame_index
            && let Some(bounds) = self.frame_bounds.get(frame)
        {
            bounds.clone()
        } else if let Some(first) = baked_positions.first() {
            let mut mins = *first;
            let mut maxs = *first;
            for position in &baked_positions {
                mins = mins.min(*position);
                maxs = maxs.max(*position);
            }
            IqmBounds {
                mins,
                maxs,
                xy_radius: (maxs.x - mins.x).hypot(maxs.y - mins.y).max(0.0) / 2.0,
                radius: (maxs - mins).length() / 2.0,
            }
        } else {
            IqmBounds {
                mins: Vec3::ZERO,
                maxs: Vec3::ZERO,
                xy_radius: 0.0,
                radius: 0.0,
            }
        };

        Ok(BakedIqmModel { surfaces, bounds })
    }
}

impl BakedIqmModel {
    /// Overrides baked surface materials using entries in a legacy `.skin` map.
    ///
    /// Each surface is matched by its preserved mesh name.
    /// [`SkinMap::material`](crate::skin::SkinMap::material) normalizes the mesh name for
    /// lookup, and only surfaces with a matching entry are changed.
    /// Positions, normals, UVs, triangles, surface names, and model bounds are untouched.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::iqm::IqmModel;
    /// use qf_content::skin::parse;
    ///
    /// let model = IqmModel {
    ///     name: String::new(),
    ///     meshes: Vec::new(),
    ///     vertices: Vec::new(),
    ///     triangles: Vec::new(),
    ///     joints: Vec::new(),
    ///     poses: Vec::new(),
    ///     animations: Vec::new(),
    ///     frames: Vec::new(),
    ///     frame_channels: 0,
    ///     frame_bounds: Vec::new(),
    /// };
    /// let mut baked = model.bake_standing_pose().unwrap();
    /// baked.apply_skin(&parse(b"head, models/players/head.tga").unwrap());
    /// assert!(baked.surfaces.is_empty());
    /// ```
    pub fn apply_skin(&mut self, skin: &SkinMap) {
        for surface in &mut self.surfaces {
            if let Some(material) = skin.material(&surface.name) {
                surface.material = material.to_owned();
            }
        }
    }
}
