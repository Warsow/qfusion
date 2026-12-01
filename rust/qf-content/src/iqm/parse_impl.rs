use qf_math::Vec3;

use super::parse::{Reader, format_byte_size, text_at, validate_extensions};
use super::*;

pub(super) fn parse(data: &[u8]) -> Result<IqmModel, IqmError> {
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
