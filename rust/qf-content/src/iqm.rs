//! Bounded IQM v2 parsing and CPU baking for fixed player poses.
//!
//! This module intentionally supports the static subset needed by Qfusion's Rust
//! renderer. It does not provide a runtime skeletal animation or GPU skinning API.

use std::collections::HashSet;
use std::fmt;

use qf_math::Vec3;

use crate::skin::SkinMap;

const IQM_MAGIC: &[u8; 16] = b"INTERQUAKEMODEL\0";
const IQM_VERSION: u32 = 2;
const HEADER_LEN: usize = 124;
const MESH_LEN: usize = 24;
const VERTEX_ARRAY_LEN: usize = 20;
const TRIANGLE_LEN: usize = 12;
const JOINT_LEN: usize = 48;
const POSE_LEN: usize = 88;
const ANIMATION_LEN: usize = 20;
const BOUNDS_LEN: usize = 32;
const EXTENSION_LEN: usize = 16;

const MAX_TEXT: usize = 4 * 1024 * 1024;
const MAX_MESHES: usize = 4096;
const MAX_VERTEX_ARRAYS: usize = 256;
const MAX_VERTICES: usize = 1_000_000;
const MAX_TRIANGLES: usize = 1_000_000;
const MAX_JOINTS: usize = 1024;
const MAX_ANIMATIONS: usize = 4096;
const MAX_FRAMES: usize = 4096;
const MAX_EXTENSIONS: usize = 4096;
const MAX_ANIMATION_CONFIG_BYTES: usize = 1024 * 1024;
const STANDING_ANIMATION_INDEX: usize = 6;

const IQM_POSITION: u32 = 0;
const IQM_TEXCOORD: u32 = 1;
const IQM_NORMAL: u32 = 2;
const IQM_BLEND_INDEXES: u32 = 4;
const IQM_BLEND_WEIGHTS: u32 = 5;

const IQM_BYTE: u32 = 0;
const IQM_UBYTE: u32 = 1;
const IQM_SHORT: u32 = 2;
const IQM_USHORT: u32 = 3;
const IQM_INT: u32 = 4;
const IQM_UINT: u32 = 5;
const IQM_HALF: u32 = 6;
const IQM_FLOAT: u32 = 7;
const IQM_DOUBLE: u32 = 8;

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

impl IqmModel {
    pub fn standing_frame(&self) -> usize {
        for anim in &self.animations {
            if anim.name.eq_ignore_ascii_case("legs_stand_idle")
                || anim.name.eq_ignore_ascii_case("stand_idle")
            {
                return usize::try_from(anim.first_frame)
                    .unwrap_or(0)
                    .min(self.frames.len().saturating_sub(1));
            }
        }
        for anim in &self.animations {
            let lower = anim.name.to_ascii_lowercase();
            if lower.contains("stand") && lower.contains("idle") {
                return usize::try_from(anim.first_frame)
                    .unwrap_or(0)
                    .min(self.frames.len().saturating_sub(1));
            }
        }
        0
    }

    pub fn bake_standing_pose(&self) -> Result<BakedIqmModel, IqmError> {
        self.bake_frame(self.standing_frame())
    }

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

impl BakedIqmModel {
    pub fn apply_skin(&mut self, skin: &SkinMap) {
        for surface in &mut self.surfaces {
            if let Some(material) = skin.material(&surface.name) {
                surface.material = material.to_owned();
            }
        }
    }
}

struct Reader<'a> {
    data: &'a [u8],
}

impl<'a> Reader<'a> {
    fn new(data: &'a [u8]) -> Self {
        Self { data }
    }

    fn slice(&self, offset: usize, len: usize, what: &'static str) -> Result<&'a [u8], IqmError> {
        let end = offset.checked_add(len).ok_or(IqmError::BadOffset(what))?;
        self.data.get(offset..end).ok_or(IqmError::Truncated(what))
    }

    fn table(
        &self,
        offset: usize,
        count: usize,
        element_size: usize,
        what: &'static str,
    ) -> Result<(), IqmError> {
        let byte_len = count
            .checked_mul(element_size)
            .ok_or(IqmError::BadSize(what))?;
        let end = offset
            .checked_add(byte_len)
            .ok_or(IqmError::BadOffset(what))?;
        if end > self.data.len() {
            return Err(IqmError::Truncated(what));
        }
        Ok(())
    }

    fn u16(&self, offset: usize, what: &'static str) -> Result<u16, IqmError> {
        let bytes = self.slice(offset, 2, what)?;
        Ok(u16::from_le_bytes([bytes[0], bytes[1]]))
    }

    fn u32(&self, offset: usize, what: &'static str) -> Result<u32, IqmError> {
        let bytes = self.slice(offset, 4, what)?;
        Ok(u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]))
    }

    fn i32(&self, offset: usize, what: &'static str) -> Result<i32, IqmError> {
        Ok(self.u32(offset, what)? as i32)
    }

    fn f32(&self, offset: usize, what: &'static str) -> Result<f32, IqmError> {
        let value = f32::from_bits(self.u32(offset, what)?);
        if value.is_finite() {
            Ok(value)
        } else {
            Err(IqmError::BadFloat(what))
        }
    }
}

fn format_byte_size(format: u32) -> Option<usize> {
    match format {
        IQM_BYTE | IQM_UBYTE => Some(1),
        IQM_SHORT | IQM_USHORT | IQM_HALF => Some(2),
        IQM_INT | IQM_UINT | IQM_FLOAT => Some(4),
        IQM_DOUBLE => Some(8),
        _ => None,
    }
}

fn text_at(text: &[u8], offset: u32, what: &'static str) -> Result<String, IqmError> {
    let offset = usize::try_from(offset).map_err(|_| IqmError::BadOffset(what))?;
    let remaining = text.get(offset..).ok_or(IqmError::BadOffset(what))?;
    let end = remaining
        .iter()
        .position(|byte| *byte == 0)
        .ok_or(IqmError::BadText(what))?;
    let text = std::str::from_utf8(&remaining[..end]).map_err(|_| IqmError::BadText(what))?;
    Ok(text.to_owned())
}

fn normalize_quaternion(mut rotate: [f32; 4]) -> Option<[f32; 4]> {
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

fn validate_extensions(
    reader: &Reader<'_>,
    text: &[u8],
    expected: usize,
    mut offset: usize,
) -> Result<(), IqmError> {
    if expected == 0 {
        return if offset == 0 {
            Ok(())
        } else {
            Err(IqmError::BadCount("extension"))
        };
    }

    let mut visited = HashSet::with_capacity(expected);
    for _ in 0..expected {
        if offset == 0 || !visited.insert(offset) {
            return Err(IqmError::BadOffset("extension"));
        }
        reader.table(offset, 1, EXTENSION_LEN, "extension")?;
        text_at(
            text,
            reader.u32(offset, "extension name")?,
            "extension name",
        )?;
        let data_size = reader.u32(offset + 4, "extension data size")?;
        let data_offset = reader.u32(offset + 8, "extension data offset")?;
        if data_size > 0 && data_offset == 0 {
            return Err(IqmError::BadOffset("extension data"));
        }
        reader.table(
            data_offset as usize,
            data_size as usize,
            1,
            "extension data",
        )?;
        offset = reader.u32(offset + 12, "extension next offset")? as usize;
    }
    if offset != 0 {
        return Err(if visited.contains(&offset) {
            IqmError::BadOffset("extension")
        } else {
            IqmError::BadCount("extension")
        });
    }
    Ok(())
}

pub fn parse(data: &[u8]) -> Result<IqmModel, IqmError> {
    profiling::scope!("iqm::parse");
    let reader = Reader::new(data);
    if data.len() < HEADER_LEN {
        return Err(IqmError::Truncated("header"));
    }
    if reader.slice(0, 16, "header")? != IQM_MAGIC {
        return Err(IqmError::BadIdent);
    }
    let version = reader.u32(16, "header")?;
    if version != IQM_VERSION {
        return Err(IqmError::BadVersion(version));
    }
    let filesize = reader.u32(20, "header")?;
    if usize::try_from(filesize).ok() != Some(data.len()) {
        return Err(IqmError::BadSize("file"));
    }

    let num_text =
        usize::try_from(reader.u32(28, "text")?).map_err(|_| IqmError::BadCount("text"))?;
    let ofs_text =
        usize::try_from(reader.u32(32, "text offset")?).map_err(|_| IqmError::BadOffset("text"))?;
    let num_meshes =
        usize::try_from(reader.u32(36, "mesh")?).map_err(|_| IqmError::BadCount("mesh"))?;
    let ofs_meshes =
        usize::try_from(reader.u32(40, "mesh offset")?).map_err(|_| IqmError::BadOffset("mesh"))?;
    let num_vertex_arrays = usize::try_from(reader.u32(44, "vertex array")?)
        .map_err(|_| IqmError::BadCount("vertex array"))?;
    let num_vertices =
        usize::try_from(reader.u32(48, "vertex")?).map_err(|_| IqmError::BadCount("vertex"))?;
    let ofs_vertex_arrays = usize::try_from(reader.u32(52, "vertex array offset")?)
        .map_err(|_| IqmError::BadOffset("vertex array"))?;
    let num_triangles =
        usize::try_from(reader.u32(56, "triangle")?).map_err(|_| IqmError::BadCount("triangle"))?;
    let ofs_triangles = usize::try_from(reader.u32(60, "triangle offset")?)
        .map_err(|_| IqmError::BadOffset("triangle"))?;
    let ofs_adjacency = usize::try_from(reader.u32(64, "adjacency offset")?)
        .map_err(|_| IqmError::BadOffset("adjacency"))?;
    let num_joints =
        usize::try_from(reader.u32(68, "joint")?).map_err(|_| IqmError::BadCount("joint"))?;
    let ofs_joints = usize::try_from(reader.u32(72, "joint offset")?)
        .map_err(|_| IqmError::BadOffset("joint"))?;
    let num_poses =
        usize::try_from(reader.u32(76, "pose")?).map_err(|_| IqmError::BadCount("pose"))?;
    let ofs_poses =
        usize::try_from(reader.u32(80, "pose offset")?).map_err(|_| IqmError::BadOffset("pose"))?;
    let num_animations = usize::try_from(reader.u32(84, "animation")?)
        .map_err(|_| IqmError::BadCount("animation"))?;
    let ofs_animations = usize::try_from(reader.u32(88, "animation offset")?)
        .map_err(|_| IqmError::BadOffset("animation"))?;
    let num_frames =
        usize::try_from(reader.u32(92, "frame")?).map_err(|_| IqmError::BadCount("frame"))?;
    let num_frame_channels = usize::try_from(reader.u32(96, "frame channel")?)
        .map_err(|_| IqmError::BadCount("frame channel"))?;
    let ofs_frames = usize::try_from(reader.u32(100, "frame offset")?)
        .map_err(|_| IqmError::BadOffset("frame"))?;
    let ofs_bounds = usize::try_from(reader.u32(104, "bounds offset")?)
        .map_err(|_| IqmError::BadOffset("bounds"))?;
    let num_comment =
        usize::try_from(reader.u32(108, "comment")?).map_err(|_| IqmError::BadCount("comment"))?;
    let ofs_comment = usize::try_from(reader.u32(112, "comment offset")?)
        .map_err(|_| IqmError::BadOffset("comment"))?;
    let num_extensions = usize::try_from(reader.u32(116, "extension")?)
        .map_err(|_| IqmError::BadCount("extension"))?;
    let ofs_extensions = usize::try_from(reader.u32(120, "extension offset")?)
        .map_err(|_| IqmError::BadOffset("extension"))?;

    if num_text > MAX_TEXT {
        return Err(IqmError::BadCount("text"));
    }
    if num_meshes > MAX_MESHES
        || num_vertex_arrays > MAX_VERTEX_ARRAYS
        || num_vertices > MAX_VERTICES
        || num_triangles > MAX_TRIANGLES
        || num_joints > MAX_JOINTS
        || num_animations > MAX_ANIMATIONS
        || num_frames > MAX_FRAMES
        || num_extensions > MAX_EXTENSIONS
    {
        return Err(IqmError::BadCount("table"));
    }
    if num_meshes == 0 || num_vertices < 3 || num_triangles == 0 {
        return Err(IqmError::BadCount("geometry"));
    }
    if num_poses != num_joints {
        return Err(IqmError::BadCount("pose"));
    }

    reader.table(ofs_text, num_text, 1, "text")?;
    reader.table(ofs_meshes, num_meshes, MESH_LEN, "mesh")?;
    reader.table(
        ofs_vertex_arrays,
        num_vertex_arrays,
        VERTEX_ARRAY_LEN,
        "vertex array",
    )?;
    reader.table(ofs_triangles, num_triangles, TRIANGLE_LEN, "triangle")?;
    reader.table(ofs_joints, num_joints, JOINT_LEN, "joint")?;
    reader.table(ofs_poses, num_poses, POSE_LEN, "pose")?;
    reader.table(ofs_animations, num_animations, ANIMATION_LEN, "animation")?;
    reader.table(ofs_comment, num_comment, 1, "comment")?;
    if ofs_adjacency != 0 {
        reader.table(ofs_adjacency, num_triangles, TRIANGLE_LEN, "adjacency")?;
    }

    let text = reader.slice(ofs_text, num_text, "text")?;
    validate_extensions(&reader, text, num_extensions, ofs_extensions)?;

    let mut meshes = Vec::with_capacity(num_meshes);
    for mesh_index in 0..num_meshes {
        let offset = ofs_meshes + mesh_index * MESH_LEN;
        let name = reader.u32(offset, "mesh name")?;
        let material = reader.u32(offset + 4, "mesh material")?;
        let first_vertex = reader.u32(offset + 8, "mesh vertex")?;
        let mesh_vertex_count = reader.u32(offset + 12, "mesh vertex count")?;
        let first_triangle = reader.u32(offset + 16, "mesh triangle")?;
        let mesh_triangle_count = reader.u32(offset + 20, "mesh triangle count")?;
        let name = text_at(text, name, "mesh name")?;
        if name.is_empty() {
            return Err(IqmError::BadText("mesh name"));
        }
        let material = text_at(text, material, "mesh material")?;
        let vertex_end = first_vertex
            .checked_add(mesh_vertex_count)
            .ok_or(IqmError::BadCount("mesh vertex"))?;
        let triangle_end = first_triangle
            .checked_add(mesh_triangle_count)
            .ok_or(IqmError::BadCount("mesh triangle"))?;
        if mesh_vertex_count == 0
            || mesh_triangle_count == 0
            || vertex_end > num_vertices as u32
            || triangle_end > num_triangles as u32
        {
            return Err(IqmError::BadCount("mesh"));
        }
        meshes.push(IqmMesh {
            name,
            material,
            first_vertex,
            num_vertices: mesh_vertex_count,
            first_triangle,
            num_triangles: mesh_triangle_count,
        });
    }

    #[derive(Clone)]
    struct VertexArrayDescriptor {
        kind: u32,
        format: u32,
        size: u32,
        offset: u32,
    }
    let mut descriptors = Vec::with_capacity(num_vertex_arrays);
    for array_index in 0..num_vertex_arrays {
        let offset = ofs_vertex_arrays + array_index * VERTEX_ARRAY_LEN;
        descriptors.push(VertexArrayDescriptor {
            kind: reader.u32(offset, "vertex array")?,
            format: reader.u32(offset + 8, "vertex array")?,
            size: reader.u32(offset + 12, "vertex array")?,
            offset: reader.u32(offset + 16, "vertex array")?,
        });
    }

    let mut position_data = None::<Vec<Vec3>>;
    let mut uv_data = None::<Vec<[f32; 2]>>;
    let mut normal_data = None::<Vec<Vec3>>;
    let mut blend_index_data = None::<Vec<[u32; 4]>>;
    let mut blend_weight_data = None::<Vec<[f32; 4]>>;

    for descriptor in &descriptors {
        let format_size = format_byte_size(descriptor.format)
            .ok_or(IqmError::UnsupportedVertexFormat("vertex array"))?;
        let size = usize::try_from(descriptor.size)
            .map_err(|_| IqmError::BadCount("vertex array size"))?;
        if size == 0 || size > 4 {
            return Err(IqmError::BadCount("vertex array size"));
        }
        let byte_len = num_vertices
            .checked_mul(size)
            .and_then(|value| value.checked_mul(format_size))
            .ok_or(IqmError::BadSize("vertex array"))?;
        let start =
            usize::try_from(descriptor.offset).map_err(|_| IqmError::BadOffset("vertex array"))?;
        let end = start
            .checked_add(byte_len)
            .ok_or(IqmError::BadOffset("vertex array"))?;
        if end > data.len() {
            return Err(IqmError::Truncated("vertex array"));
        }

        match descriptor.kind {
            IQM_POSITION => {
                if descriptor.format != IQM_FLOAT || descriptor.size != 3 || position_data.is_some()
                {
                    return Err(IqmError::UnsupportedVertexFormat("position"));
                }
                let mut values = Vec::with_capacity(num_vertices);
                for vertex in 0..num_vertices {
                    let offset = start + vertex * 12;
                    values.push(Vec3::new(
                        reader.f32(offset, "position")?,
                        reader.f32(offset + 4, "position")?,
                        reader.f32(offset + 8, "position")?,
                    ));
                }
                position_data = Some(values);
            }
            IQM_TEXCOORD => {
                if descriptor.format != IQM_FLOAT || descriptor.size != 2 || uv_data.is_some() {
                    return Err(IqmError::UnsupportedVertexFormat("texcoord"));
                }
                let mut values = Vec::with_capacity(num_vertices);
                for vertex in 0..num_vertices {
                    let offset = start + vertex * 8;
                    let u = reader.f32(offset, "texcoord")?;
                    let v = reader.f32(offset + 4, "texcoord")?;
                    values.push([u, v]);
                }
                uv_data = Some(values);
            }
            IQM_NORMAL => {
                if descriptor.format != IQM_FLOAT || descriptor.size != 3 || normal_data.is_some() {
                    return Err(IqmError::UnsupportedVertexFormat("normal"));
                }
                let mut values = Vec::with_capacity(num_vertices);
                for vertex in 0..num_vertices {
                    let offset = start + vertex * 12;
                    let normal = Vec3::new(
                        reader.f32(offset, "normal")?,
                        reader.f32(offset + 4, "normal")?,
                        reader.f32(offset + 8, "normal")?,
                    );
                    values.push(if normal.length_squared() > 1e-12 {
                        normal.normalized()
                    } else {
                        Vec3::Z
                    });
                }
                normal_data = Some(values);
            }
            IQM_BLEND_INDEXES => {
                if descriptor.size != 4 || blend_index_data.is_some() {
                    return Err(IqmError::UnsupportedVertexFormat("blend indexes"));
                }
                let mut values = Vec::with_capacity(num_vertices);
                for vertex in 0..num_vertices {
                    let base = start + vertex * descriptor.size as usize * format_size;
                    let mut indices = [0u32; 4];
                    for (index, target) in indices.iter_mut().enumerate() {
                        let offset = base + index * format_size;
                        *target = match descriptor.format {
                            IQM_BYTE => {
                                let value =
                                    i8::from_le_bytes([reader.slice(offset, 1, "blend index")?[0]]);
                                if value < 0 {
                                    return Err(IqmError::BadIndex("blend"));
                                }
                                value as u32
                            }
                            IQM_UBYTE => u32::from(reader.slice(offset, 1, "blend index")?[0]),
                            IQM_INT => usize::try_from(reader.i32(offset, "blend index")?)
                                .map_err(|_| IqmError::BadIndex("blend"))?
                                as u32,
                            IQM_UINT => reader.u32(offset, "blend index")?,
                            _ => return Err(IqmError::UnsupportedVertexFormat("blend indexes")),
                        };
                    }
                    values.push(indices);
                }
                blend_index_data = Some(values);
            }
            IQM_BLEND_WEIGHTS => {
                if descriptor.size != 4 || blend_weight_data.is_some() {
                    return Err(IqmError::UnsupportedVertexFormat("blend weights"));
                }
                let mut values = Vec::with_capacity(num_vertices);
                for vertex in 0..num_vertices {
                    let base = start + vertex * descriptor.size as usize * format_size;
                    let mut weights = [0.0f32; 4];
                    for (index, target) in weights.iter_mut().enumerate() {
                        let offset = base + index * format_size;
                        *target = match descriptor.format {
                            IQM_UBYTE => {
                                f32::from(reader.slice(offset, 1, "blend weight")?[0]) / 255.0
                            }
                            IQM_FLOAT => reader.f32(offset, "blend weight")?,
                            _ => return Err(IqmError::UnsupportedVertexFormat("blend weights")),
                        };
                        if *target < 0.0 {
                            return Err(IqmError::BadFloat("blend weight"));
                        }
                    }
                    let sum = weights.iter().sum::<f32>();
                    if sum <= 1e-8 {
                        return Err(IqmError::BadFloat("blend weight sum"));
                    }
                    for weight in &mut weights {
                        *weight /= sum;
                    }
                    values.push(weights);
                }
                blend_weight_data = Some(values);
            }
            _ => {}
        }
    }

    let positions = position_data.ok_or(IqmError::Truncated("position vertex array"))?;
    let uvs = uv_data.ok_or(IqmError::Truncated("texcoord vertex array"))?;

    let mut triangles = Vec::with_capacity(num_triangles);
    for triangle_index in 0..num_triangles {
        let offset = ofs_triangles + triangle_index * TRIANGLE_LEN;
        let mut triangle = [0u32; 3];
        for (index, target) in triangle.iter_mut().enumerate() {
            *target = reader.u32(offset + index * 4, "triangle")?;
            if *target as usize >= num_vertices {
                return Err(IqmError::BadIndex("triangle"));
            }
        }
        triangles.push(triangle);
    }

    let mut joints = Vec::with_capacity(num_joints);
    for joint_index in 0..num_joints {
        let offset = ofs_joints + joint_index * JOINT_LEN;
        let name = reader.u32(offset, "joint name")?;
        let parent = reader.i32(offset + 4, "joint parent")?;
        if parent < -1 || (parent >= 0 && parent as usize >= joint_index) {
            return Err(IqmError::BadParent("joint"));
        }
        let mut translate = [0.0f32; 3];
        for (index, value) in translate.iter_mut().enumerate() {
            *value = reader.f32(offset + 8 + index * 4, "joint translate")?;
        }
        let mut rotate = [0.0f32; 4];
        for (index, value) in rotate.iter_mut().enumerate() {
            *value = reader.f32(offset + 20 + index * 4, "joint rotate")?;
        }
        let Some(rotate) = normalize_quaternion(rotate) else {
            return Err(IqmError::BadFloat("joint rotate"));
        };
        let mut scale = [0.0f32; 3];
        for (index, value) in scale.iter_mut().enumerate() {
            *value = reader.f32(offset + 36 + index * 4, "joint scale")?;
        }

        let name = text_at(text, name, "joint name")?;
        joints.push(IqmJoint {
            name,
            parent,
            translate,
            rotate,
            scale,
        });
    }

    let mut poses = Vec::with_capacity(num_poses);
    for pose_index in 0..num_poses {
        let offset = ofs_poses + pose_index * POSE_LEN;
        let parent = reader.i32(offset, "pose parent")?;
        let mask = reader.u32(offset + 4, "pose mask")?;
        if mask & !0x3ff != 0 {
            return Err(IqmError::BadCount("pose mask"));
        }
        if parent < -1 || (parent >= 0 && parent as usize >= pose_index) {
            return Err(IqmError::BadParent("pose"));
        }
        let mut channel_offset = [0.0f32; 10];
        let mut channel_scale = [0.0f32; 10];
        for index in 0..10 {
            channel_offset[index] = reader.f32(offset + 8 + index * 4, "pose channel offset")?;
            channel_scale[index] = reader.f32(offset + 48 + index * 4, "pose channel scale")?;
        }
        poses.push(IqmPose {
            parent,
            mask,
            channel_offset,
            channel_scale,
        });
    }
    for (pose_index, pose) in poses.iter().enumerate() {
        let joint = &joints[pose_index];
        if joint.parent != pose.parent {
            return Err(IqmError::BadParent("pose"));
        }
    }

    let mut animations = Vec::with_capacity(num_animations);
    for animation_index in 0..num_animations {
        let offset = ofs_animations + animation_index * ANIMATION_LEN;
        let name = reader.u32(offset, "animation name")?;
        let first_frame = reader.u32(offset + 4, "animation frame")?;
        let animation_frames = reader.u32(offset + 8, "animation frame count")?;
        let framerate = reader.f32(offset + 12, "animation framerate")?;
        let flags = reader.u32(offset + 16, "animation flags")?;
        if framerate < 0.0 {
            return Err(IqmError::BadFloat("animation framerate"));
        }
        if animation_frames == 0
            || first_frame as usize > num_frames
            || first_frame
                .checked_add(animation_frames)
                .is_none_or(|end| end as usize > num_frames)
        {
            return Err(IqmError::BadCount("animation frame"));
        }
        animations.push(IqmAnimation {
            name: text_at(text, name, "animation name")?,
            first_frame,
            num_frames: animation_frames,
            framerate,
            flags,
        });
    }

    let expected_channels = poses
        .iter()
        .map(|pose| pose.mask.count_ones() as usize)
        .sum::<usize>();
    if num_frames == 0 {
        if num_frame_channels != 0 {
            return Err(IqmError::BadCount("frame channel"));
        }
    } else if num_frame_channels != expected_channels {
        return Err(IqmError::BadCount("frame channel"));
    }

    let mut frames = Vec::with_capacity(num_frames);
    if num_frames > 0 {
        reader.table(ofs_frames, num_frames * num_frame_channels, 2, "frame")?;
        for frame_index in 0..num_frames {
            let offset = ofs_frames + frame_index * num_frame_channels * 2;
            let mut frame = Vec::with_capacity(num_frame_channels);
            for channel in 0..num_frame_channels {
                frame.push(reader.u16(offset + channel * 2, "frame channel")?);
            }
            frames.push(frame);
        }
        reader.table(ofs_bounds, num_frames, BOUNDS_LEN, "bounds")?;
    }

    let mut frame_bounds = Vec::with_capacity(num_frames);
    for frame_index in 0..num_frames {
        let offset = ofs_bounds + frame_index * BOUNDS_LEN;
        let mins = Vec3::new(
            reader.f32(offset, "bounds")?,
            reader.f32(offset + 4, "bounds")?,
            reader.f32(offset + 8, "bounds")?,
        );
        let maxs = Vec3::new(
            reader.f32(offset + 12, "bounds")?,
            reader.f32(offset + 16, "bounds")?,
            reader.f32(offset + 20, "bounds")?,
        );
        let xy_radius = reader.f32(offset + 24, "bounds")?;
        let radius = reader.f32(offset + 28, "bounds")?;
        if xy_radius < 0.0 || radius < 0.0 {
            return Err(IqmError::BadFloat("bounds"));
        }
        frame_bounds.push(IqmBounds {
            mins,
            maxs,
            xy_radius,
            radius,
        });
    }

    let normals = normal_data.unwrap_or_else(|| vec![Vec3::Z; num_vertices]);
    let blend_indices = blend_index_data.unwrap_or_else(|| vec![[0u32; 4]; num_vertices]);
    let blend_weights =
        blend_weight_data.unwrap_or_else(|| vec![[1.0, 0.0, 0.0, 0.0]; num_vertices]);
    for indices in &blend_indices {
        for index in indices {
            if num_joints == 0 {
                if *index != 0 {
                    return Err(IqmError::BadIndex("blend"));
                }
            } else if *index as usize >= num_joints {
                return Err(IqmError::BadIndex("blend"));
            }
        }
    }

    let mut vertices = Vec::with_capacity(num_vertices);
    for index in 0..num_vertices {
        vertices.push(IqmVertex {
            position: positions[index],
            normal: normals[index],
            uv: uvs[index],
            blend_indices: blend_indices[index],
            blend_weights: blend_weights[index],
        });
    }

    let name = String::new();
    tracing::debug!(
        name = name,
        meshes = meshes.len(),
        vertices = vertices.len(),
        "parsed IQM"
    );
    Ok(IqmModel {
        name,
        meshes,
        vertices,
        triangles,
        joints,
        poses,
        animations,
        frames,
        frame_channels: num_frame_channels as u32,
        frame_bounds,
    })
}

pub fn standing_frame_from_config(data: &[u8]) -> Result<usize, IqmError> {
    if data.len() > MAX_ANIMATION_CONFIG_BYTES {
        return Err(IqmError::BadSize("animation config"));
    }
    let text = std::str::from_utf8(data).map_err(|_| IqmError::BadText("animation config"))?;
    let mut animation_values = Vec::with_capacity((STANDING_ANIMATION_INDEX + 1) * 4);
    for raw_line in text.lines() {
        let line = raw_line.split("//").next().unwrap_or("").trim();
        let Some(first) = line.split_whitespace().next() else {
            continue;
        };
        if !first.as_bytes().first().is_some_and(u8::is_ascii_digit) {
            continue;
        }
        for token in line.split_whitespace() {
            let value = token
                .parse::<i64>()
                .map_err(|_| IqmError::BadText("animation config"))?;
            animation_values.push(value);
        }
        if animation_values.len() > (STANDING_ANIMATION_INDEX + 1) * 4 {
            break;
        }
    }
    let offset = STANDING_ANIMATION_INDEX * 4;
    let value = animation_values
        .get(offset)
        .ok_or(IqmError::BadCount("animation config"))?;
    usize::try_from(*value).map_err(|_| IqmError::BadCount("animation config"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn synthetic_iqm(translate: [f32; 3]) -> Vec<u8> {
        let text = b"mesh\0material\0joint\0stand_idle\0";
        let header_len = HEADER_LEN;
        let text_offset = header_len;
        let mesh_offset = text_offset + text.len();
        let va_offset = mesh_offset + MESH_LEN;
        let triangle_offset = va_offset + 5 * VERTEX_ARRAY_LEN;
        let joint_offset = triangle_offset + TRIANGLE_LEN;
        let pose_offset = joint_offset + JOINT_LEN;
        let anim_offset = pose_offset + POSE_LEN;
        let frames_offset = anim_offset + ANIMATION_LEN;
        let bounds_offset = frames_offset;
        let position_offset = bounds_offset + BOUNDS_LEN;
        let uv_offset = position_offset + 3 * 12;
        let normal_offset = uv_offset + 3 * 8;
        let index_offset = normal_offset + 3 * 12;
        let weight_offset = index_offset + 3 * 4;
        let len = weight_offset + 3 * 4;

        let mut bytes = vec![0u8; len];
        bytes[0..16].copy_from_slice(IQM_MAGIC);
        let put = |offset: usize, value: u32, bytes: &mut [u8]| {
            bytes[offset..offset + 4].copy_from_slice(&value.to_le_bytes());
        };
        put(16, IQM_VERSION, &mut bytes);
        put(20, len as u32, &mut bytes);
        put(24, 0, &mut bytes);
        put(28, text.len() as u32, &mut bytes);
        put(32, text_offset as u32, &mut bytes);
        put(36, 1, &mut bytes);
        put(40, mesh_offset as u32, &mut bytes);
        put(44, 5, &mut bytes);
        put(48, 3, &mut bytes);
        put(52, va_offset as u32, &mut bytes);
        put(56, 1, &mut bytes);
        put(60, triangle_offset as u32, &mut bytes);
        put(64, 0, &mut bytes);
        put(68, 1, &mut bytes);
        put(72, joint_offset as u32, &mut bytes);
        put(76, 1, &mut bytes);
        put(80, pose_offset as u32, &mut bytes);
        put(84, 1, &mut bytes);
        put(88, anim_offset as u32, &mut bytes);
        put(92, 1, &mut bytes);
        put(96, 0, &mut bytes);
        put(100, frames_offset as u32, &mut bytes);
        put(104, bounds_offset as u32, &mut bytes);
        put(108, 0, &mut bytes);
        put(112, 0, &mut bytes);
        put(116, 0, &mut bytes);
        put(120, 0, &mut bytes);
        bytes[text_offset..text_offset + text.len()].copy_from_slice(text);

        put(mesh_offset, 0, &mut bytes);
        put(mesh_offset + 4, 5, &mut bytes);
        put(mesh_offset + 8, 0, &mut bytes);
        put(mesh_offset + 12, 3, &mut bytes);
        put(mesh_offset + 16, 0, &mut bytes);
        put(mesh_offset + 20, 1, &mut bytes);

        let arrays = [
            (IQM_POSITION, IQM_FLOAT, 3, position_offset),
            (IQM_TEXCOORD, IQM_FLOAT, 2, uv_offset),
            (IQM_NORMAL, IQM_FLOAT, 3, normal_offset),
            (IQM_BLEND_INDEXES, IQM_UBYTE, 4, index_offset),
            (IQM_BLEND_WEIGHTS, IQM_UBYTE, 4, weight_offset),
        ];
        for (array_index, &(kind, format, size, offset)) in arrays.iter().enumerate() {
            let base = va_offset + array_index * VERTEX_ARRAY_LEN;
            put(base, kind, &mut bytes);
            put(base + 4, 0, &mut bytes);
            put(base + 8, format, &mut bytes);
            put(base + 12, size, &mut bytes);
            put(base + 16, offset as u32, &mut bytes);
        }

        put(triangle_offset, 0, &mut bytes);
        put(triangle_offset + 4, 1, &mut bytes);
        put(triangle_offset + 8, 2, &mut bytes);

        put(joint_offset, 14, &mut bytes);
        put(joint_offset + 4, u32::MAX, &mut bytes);
        for index in 0..3 {
            bytes[joint_offset + 8 + index * 4..joint_offset + 12 + index * 4]
                .copy_from_slice(&0.0f32.to_le_bytes());
        }
        bytes[joint_offset + 20..joint_offset + 36].copy_from_slice(&[0u8; 16]);
        bytes[joint_offset + 36..joint_offset + 48].copy_from_slice(&[0u8; 12]);
        for index in 0..3 {
            bytes[joint_offset + 36 + index * 4..joint_offset + 40 + index * 4]
                .copy_from_slice(&1.0f32.to_le_bytes());
        }
        bytes[joint_offset + 20..joint_offset + 24].copy_from_slice(&0.0f32.to_le_bytes());
        bytes[joint_offset + 24..joint_offset + 28].copy_from_slice(&0.0f32.to_le_bytes());
        bytes[joint_offset + 28..joint_offset + 32].copy_from_slice(&0.0f32.to_le_bytes());
        bytes[joint_offset + 32..joint_offset + 36].copy_from_slice(&1.0f32.to_le_bytes());

        put(pose_offset, u32::MAX, &mut bytes);
        put(pose_offset + 4, 0, &mut bytes);
        let mut channels = [0.0; 10];
        channels[..3].copy_from_slice(&translate);
        channels[6] = 1.0;
        channels[7..].copy_from_slice(&[1.0; 3]);
        for (index, value) in channels.iter().enumerate() {
            let offset = pose_offset + 8 + index * 4;
            bytes[offset..offset + 4].copy_from_slice(&value.to_le_bytes());
        }
        for index in 0..10 {
            let offset = pose_offset + 48 + index * 4;
            bytes[offset..offset + 4].copy_from_slice(&1.0f32.to_le_bytes());
        }

        put(anim_offset, 20, &mut bytes);
        put(anim_offset + 4, 0, &mut bytes);
        put(anim_offset + 8, 1, &mut bytes);
        bytes[anim_offset + 12..anim_offset + 16].copy_from_slice(&30.0f32.to_le_bytes());
        put(anim_offset + 16, 1, &mut bytes);

        let bounds_base = bounds_offset;
        for index in 0..3 {
            bytes[bounds_base + index * 4..bounds_base + (index + 1) * 4]
                .copy_from_slice(&(-10.0f32).to_le_bytes());
            bytes[bounds_base + 12 + index * 4..bounds_base + 16 + index * 4]
                .copy_from_slice(&10.0f32.to_le_bytes());
        }
        bytes[bounds_base + 24..bounds_base + 28].copy_from_slice(&10.0f32.to_le_bytes());
        bytes[bounds_base + 28..bounds_base + 32].copy_from_slice(&10.0f32.to_le_bytes());

        let positions = [[0.0f32, 0.0, 0.0], [1.0f32, 0.0, 0.0], [0.0f32, 1.0, 0.0]];
        for (vertex, position) in positions.iter().enumerate() {
            let base = position_offset + vertex * 12;
            for axis in 0..3 {
                bytes[base + axis * 4..base + (axis + 1) * 4]
                    .copy_from_slice(&position[axis].to_le_bytes());
            }
            let uv_base = uv_offset + vertex * 8;
            bytes[uv_base..uv_base + 4].copy_from_slice(&(vertex as f32).to_le_bytes());
            bytes[uv_base + 4..uv_base + 8].copy_from_slice(&0.0f32.to_le_bytes());
            let normal_base = normal_offset + vertex * 12;
            bytes[normal_base..normal_base + 4].copy_from_slice(&0.0f32.to_le_bytes());
            bytes[normal_base + 4..normal_base + 8].copy_from_slice(&0.0f32.to_le_bytes());
            bytes[normal_base + 8..normal_base + 12].copy_from_slice(&1.0f32.to_le_bytes());
            bytes[index_offset + vertex * 4..index_offset + (vertex + 1) * 4]
                .copy_from_slice(&[0, 0, 0, 0]);
            bytes[weight_offset + vertex * 4..weight_offset + (vertex + 1) * 4]
                .copy_from_slice(&[255, 0, 0, 0]);
        }

        bytes
    }

    #[test]
    fn parses_synthetic_iqm_and_bakes_a_fixed_pose() {
        let bytes = synthetic_iqm([2.0, 3.0, 4.0]);
        let model = parse(&bytes).unwrap();
        assert_eq!(model.meshes.len(), 1);
        assert_eq!(model.vertices.len(), 3);
        assert_eq!(model.joints.len(), 1);
        assert_eq!(model.animations[0].name, "stand_idle");
        let baked = model.bake_standing_pose().unwrap();
        assert_eq!(baked.surfaces.len(), 1);
        assert_eq!(baked.surfaces[0].positions[0], Vec3::new(2.0, 3.0, 4.0));
        assert_eq!(baked.bounds, model.frame_bounds[0]);

        let skin = crate::skin::parse(b"mesh, models/players/viciious/head.tga").unwrap();
        let mut overridden = baked;
        overridden.apply_skin(&skin);
        assert_eq!(
            overridden.surfaces[0].material,
            "models/players/viciious/head.tga"
        );
    }

    #[test]
    fn baking_honors_pose_scale_for_vertices_and_normals() {
        let mut model = parse(&synthetic_iqm([0.0; 3])).unwrap();
        model.poses[0].channel_offset[7..].copy_from_slice(&[2.0, 3.0, 4.0]);

        let baked = model.bake_standing_pose().unwrap();
        assert_eq!(baked.surfaces[0].positions[1], Vec3::new(2.0, 0.0, 0.0));
        assert_eq!(baked.surfaces[0].positions[2], Vec3::new(0.0, 3.0, 0.0));
        assert_eq!(baked.surfaces[0].normals[0], Vec3::Z);
    }

    #[test]
    fn follows_bounded_iqm_extension_linked_lists() {
        let mut bytes = synthetic_iqm([0.0; 3]);
        let extension_offset = bytes.len();
        bytes.resize(extension_offset + EXTENSION_LEN, 0);
        let file_size = bytes.len() as u32;
        bytes[20..24].copy_from_slice(&file_size.to_le_bytes());
        bytes[116..120].copy_from_slice(&1u32.to_le_bytes());
        bytes[120..124].copy_from_slice(&(extension_offset as u32).to_le_bytes());
        parse(&bytes).unwrap();

        bytes[extension_offset + 12..extension_offset + 16]
            .copy_from_slice(&(extension_offset as u32).to_le_bytes());
        assert_eq!(parse(&bytes).unwrap_err(), IqmError::BadOffset("extension"));
    }

    #[test]
    fn rejects_truncated_and_malformed_headers() {
        assert_eq!(
            parse(&[0u8; HEADER_LEN - 1]).unwrap_err(),
            IqmError::Truncated("header")
        );
        let mut bad = synthetic_iqm([0.0; 3]);
        bad[0..16].copy_from_slice(&[b'N'; 16]);
        assert_eq!(parse(&bad).unwrap_err(), IqmError::BadIdent);
        let mut bad_size = synthetic_iqm([0.0; 3]);
        bad_size[20..24].copy_from_slice(&0u32.to_le_bytes());
        assert_eq!(parse(&bad_size).unwrap_err(), IqmError::BadSize("file"));
    }

    #[test]
    fn rejects_bad_mesh_index_and_bad_joint_parent() {
        let mut bad_triangle = synthetic_iqm([0.0; 3]);
        let ofs_triangles = u32::from_le_bytes(bad_triangle[60..64].try_into().unwrap()) as usize;
        bad_triangle[ofs_triangles..ofs_triangles + 4].copy_from_slice(&99u32.to_le_bytes());
        assert_eq!(
            parse(&bad_triangle).unwrap_err(),
            IqmError::BadIndex("triangle")
        );

        let mut bad_parent = synthetic_iqm([0.0; 3]);
        let ofs_joints = u32::from_le_bytes(bad_parent[72..76].try_into().unwrap()) as usize;
        bad_parent[ofs_joints + 4..ofs_joints + 8].copy_from_slice(&0i32.to_le_bytes());
        assert_eq!(
            parse(&bad_parent).unwrap_err(),
            IqmError::BadParent("joint")
        );

        let mut bad_rotation = synthetic_iqm([0.0; 3]);
        let ofs_joints = u32::from_le_bytes(bad_rotation[72..76].try_into().unwrap()) as usize;
        bad_rotation[ofs_joints + 20..ofs_joints + 36].fill(0);
        assert_eq!(
            parse(&bad_rotation).unwrap_err(),
            IqmError::BadFloat("joint rotate")
        );
    }

    #[test]
    fn reads_the_standing_frame_from_legacy_animation_config() {
        let config = br#"
            sex male
            pitch 1.0
            0 5 0 15
            6 6 0 15
            7 7 0 15
            8 8 0 15
            9 9 0 15
            10 10 0 15
            48 72 0 15 // LEGS_STAND_IDLE
            80 92 0 15
        "#;
        assert_eq!(standing_frame_from_config(config).unwrap(), 48);
    }

    #[test]
    fn rejects_bad_offsets_masks_and_frame_channel_counts() {
        let mut bad_offset = synthetic_iqm([0.0; 3]);
        bad_offset[52..56].copy_from_slice(&u32::MAX.to_le_bytes());
        assert_eq!(
            parse(&bad_offset).unwrap_err(),
            IqmError::Truncated("vertex array")
        );

        let mut bad_mask = synthetic_iqm([0.0; 3]);
        let ofs_poses = u32::from_le_bytes(bad_mask[80..84].try_into().unwrap()) as usize;
        bad_mask[ofs_poses + 4..ofs_poses + 8].copy_from_slice(&0x400u32.to_le_bytes());
        assert_eq!(
            parse(&bad_mask).unwrap_err(),
            IqmError::BadCount("pose mask")
        );

        let mut bad_channels = synthetic_iqm([0.0; 3]);
        bad_channels[96..100].copy_from_slice(&1u32.to_le_bytes());
        assert_eq!(
            parse(&bad_channels).unwrap_err(),
            IqmError::BadCount("frame channel")
        );

        let mut bad_adjacency = synthetic_iqm([0.0; 3]);
        let adjacency_offset = (bad_adjacency.len() as u32) - 11;
        bad_adjacency[64..68].copy_from_slice(&adjacency_offset.to_le_bytes());
        assert_eq!(
            parse(&bad_adjacency).unwrap_err(),
            IqmError::Truncated("adjacency")
        );
    }
}
