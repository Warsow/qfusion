use super::*;
use qf_math::Vec3;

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
