//! Model placement and instance-buffer helpers.

use qf_math::{Mat4, Vec3, Vec4};

use super::mesh::InstanceUniform;
use super::{BOB_AMPLITUDE, BOB_HZ, DynamicProp, PlacedProp, Prop, SPIN_DEG_PER_SEC, point4};

pub(crate) fn update_entity_visibility(
    props: &[PlacedProp],
    visible: &mut [bool],
    changes: &[(usize, bool)],
) {
    for (entity, show) in changes {
        for (index, placed) in props.iter().enumerate() {
            if placed.prop.entity == *entity {
                visible[index] = *show;
            }
        }
    }
}

pub(crate) fn sort_dynamic_props(props: &mut [DynamicProp]) {
    props.sort_by_key(|prop| prop.stable_id);
}

pub(crate) fn include_upload_range(
    first: &mut Option<usize>,
    last: &mut Option<usize>,
    index: usize,
) {
    *first = Some(first.map_or(index, |first| first.min(index)));
    *last = Some(last.map_or(index, |last| last.max(index)));
}

pub(crate) fn write_instance_uniform(
    bytes: &mut [u8],
    stride: usize,
    index: usize,
    placed: &PlacedProp,
    time: f32,
) {
    let uniform = prop_instance_uniform(placed, time);
    let start = index * stride;
    bytes[start..start + std::mem::size_of::<InstanceUniform>()]
        .copy_from_slice(bytemuck::bytes_of(&uniform));
}
pub(crate) fn prop_instance_uniform(placed: &PlacedProp, time: f32) -> InstanceUniform {
    let prop = &placed.prop;
    InstanceUniform {
        model: prop_matrix(prop, time) * placed.local,
        tint: [1.0; 4],
        light_dir: point4(prop.light.direction),
        ambient: point4(prop.light.ambient),
        diffuse: point4(prop.light.diffuse),
    }
}

pub(crate) fn prop_matrix(prop: &Prop, time: f32) -> Mat4 {
    let (yaw, bob) = if prop.animated {
        (
            prop.yaw_degrees + time * SPIN_DEG_PER_SEC,
            (time * BOB_HZ * std::f32::consts::TAU).sin() * BOB_AMPLITUDE,
        )
    } else {
        (prop.yaw_degrees, 0.0)
    };
    Mat4::from_translation_rotation_z(prop.origin + Vec3::Z * bob, yaw.to_radians())
}
