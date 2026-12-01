//! Dynamic FX geometry and stage-uniform helpers.

use qf_content::shader::{AlphaFunc, AlphaGen, BlendFactor, RgbGen, Stage};
use qf_math::{Mat4, Vec3};

use super::types::{DrawUniform, FxStage, FxVertex, MeshRef};
use crate::world::tc_affine;

pub(crate) fn stage_frame(stage: &FxStage, local_time: f32, clamp_anim: bool) -> usize {
    if stage.frames.len() <= 1 {
        return 0;
    }
    let raw = (local_time * stage.fps).max(0.0) as usize;
    if clamp_anim {
        raw.min(stage.frames.len() - 1)
    } else {
        raw % stage.frames.len()
    }
}

pub(crate) fn eval_stage_uniform(
    stage: &Stage,
    model: Mat4,
    local_time: f32,
    entity_color: [f32; 4],
    is_model: bool,
) -> DrawUniform {
    let base_rgb = if is_model {
        [1.0, 1.0, 1.0]
    } else {
        [entity_color[0], entity_color[1], entity_color[2]]
    };
    let mut rgb = match &stage.rgb_gen {
        RgbGen::Const(c) => *c,
        RgbGen::Entity | RgbGen::TeamColor(_) => {
            [entity_color[0], entity_color[1], entity_color[2]]
        }
        RgbGen::Wave(w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [base_rgb[0] * v, base_rgb[1] * v, base_rgb[2] * v]
        }
        RgbGen::ColorWave(c, w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [c[0] * v, c[1] * v, c[2] * v]
        }
        RgbGen::TeamColorWave(_, w) => {
            let v = w.eval(local_time).clamp(0.0, 1.0);
            [
                entity_color[0] * v,
                entity_color[1] * v,
                entity_color[2] * v,
            ]
        }
        _ => base_rgb,
    };
    let alpha = match &stage.alpha_gen {
        AlphaGen::Const(a) => *a * entity_color[3],
        AlphaGen::Wave(w) => w.eval(local_time).clamp(0.0, 1.0) * entity_color[3],
        AlphaGen::Entity | AlphaGen::Vertex | AlphaGen::Identity => entity_color[3],
    };
    // Stages with `src_factor = One` (`blendfunc add`, `GL_ONE GL_ONE_MINUS_SRC_COLOR`) ignore
    // fragment alpha in hardware blending, so pre-scale RGB by `entity_color[3]` to fade smoothly.
    if stage.blend.is_some_and(|b| b.src == BlendFactor::One) {
        let fade = entity_color[3];
        rgb = [rgb[0] * fade, rgb[1] * fade, rgb[2] * fade];
    }

    let m = tc_affine(&stage.tc_mods, local_time).to_array();
    let alpha_func = match stage.alpha_func {
        None => 0,
        Some(AlphaFunc::Gt0) => 1,
        Some(AlphaFunc::Lt128) => 2,
        Some(AlphaFunc::Ge128) => 3,
    };
    let force_opaque_alpha = u32::from(stage.blend.is_none());
    DrawUniform {
        model,
        tc0: [m[0], m[2], m[4], 0.0],
        tc1: [m[1], m[3], m[5], 0.0],
        color: [rgb[0], rgb[1], rgb[2], alpha],
        alpha_test: [alpha_func, force_opaque_alpha, 0, 0],
    }
}

pub(crate) fn push_quad(
    vertices: &mut Vec<FxVertex>,
    indices: &mut Vec<u32>,
    corners: [(Vec3, [f32; 2]); 4],
) -> MeshRef {
    let base = vertices.len() as u32;
    let first_index = indices.len() as u32;
    for (pos, uv) in corners {
        vertices.push(FxVertex {
            position: pos.to_array(),
            uv,
        });
    }
    indices.extend_from_slice(&[base, base + 1, base + 2, base, base + 2, base + 3]);
    MeshRef::Dynamic {
        first_index,
        index_count: 6,
    }
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn push_beam_geometry(
    vertices: &mut Vec<FxVertex>,
    indices: &mut Vec<u32>,
    start: Vec3,
    end: Vec3,
    eye: Vec3,
    width: f32,
    tile_length: f32,
    num_planes: usize,
) -> Option<MeshRef> {
    let seg = end - start;
    let len = seg.length();
    if len < 1.0 {
        return None;
    }
    let dir = seg * (1.0 / len);
    let half_w = width * 0.5;
    let u_max = (len / tile_length).max(1.0);
    let center = start.lerp(end, 0.5);
    let mut base_side = (center - eye).cross(dir);
    if base_side.length_squared() < 1e-6 {
        let fallback = if dir.z.abs() < 0.99 { Vec3::Z } else { Vec3::X };
        base_side = fallback.cross(dir);
    }
    base_side = base_side.normalized_or(Vec3::Y);

    let first_index = indices.len() as u32;
    let num_planes = num_planes.max(1);
    let degrees_per_step = 180.0 / num_planes as f32;
    for plane in 0..num_planes {
        let degrees = if num_planes % 2 == 1 {
            if plane == 0 {
                0.0
            } else {
                let extra = plane - 1;
                let sign = if extra % 2 == 1 { -1.0 } else { 1.0 };
                sign * degrees_per_step * (1 + extra / 2) as f32
            }
        } else {
            degrees_per_step * (plane as f32 + 0.5)
        };
        let (sin, cos) = degrees.to_radians().sin_cos();
        let side = (base_side * cos + dir.cross(base_side) * sin) * half_w;
        let base = vertices.len() as u32;
        vertices.extend([
            FxVertex {
                position: (start - side).to_array(),
                uv: [0.0, 0.0],
            },
            FxVertex {
                position: (end - side).to_array(),
                uv: [u_max, 0.0],
            },
            FxVertex {
                position: (end + side).to_array(),
                uv: [u_max, 1.0],
            },
            FxVertex {
                position: (start + side).to_array(),
                uv: [0.0, 1.0],
            },
        ]);
        indices.extend_from_slice(&[base, base + 1, base + 2, base, base + 2, base + 3]);
    }
    Some(MeshRef::Dynamic {
        first_index,
        index_count: 6 * num_planes as u32,
    })
}
