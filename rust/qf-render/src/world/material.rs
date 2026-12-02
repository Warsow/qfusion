//! Shader stage evaluation, texture coordinate transforms, and GPU stage uniforms.
//!
//! This module defines the CPU-side rules used to build stage-uniform values for
//! BSP/world and to translate shader stage definitions into wgpu blending and textures.
//! [`crate::world::stage_is_animated`] identifies stages that require per-frame uniform uploads,
//! [`crate::world::tc_affine`] composes shader texture-coordinate modifiers, and
//! [`crate::world::blend_factor`] maps
//! shader factors to wgpu factors.  Texture upload is a thin wrapper over
//! [`crate::upload::upload_texture`].

pub use super::Content;
use bytemuck::{Pod, Zeroable};
use qf_content::image::Rgba8Image;
use qf_content::shader::{AlphaFunc, AlphaGen, MapSource, RgbGen, Stage, TcGen, TcMod};
use qf_math::Affine2D;

/// Returns whether a shader waveform has a meaningful CPU time dependency.
///
/// `DistanceRamp` and `Noise` waveforms, zero amplitudes, and zero frequencies are
/// considered non-varying for the purposes of incremental stage-uniform upload.
pub fn waveform_varies_with_time(wave: &qf_content::shader::Waveform) -> bool {
    wave.func != qf_content::shader::WaveFunc::DistanceRamp
        && wave.func != qf_content::shader::WaveFunc::Noise
        && wave.amp != 0.0
        && wave.freq != 0.0
}

/// Returns whether `def` needs its shader stage uniform recomputed as `time` changes.
///
/// The check covers time-varying RGB/alpha waveforms and scroll, rotation, stretch,
/// and turbulence texture-coordinate modifiers.  Scale and transform modifiers are
/// static and do not require frame-by-frame uniform uploads.
pub fn stage_is_animated(def: &Stage) -> bool {
    let rgb_animated = match &def.rgb_gen {
        RgbGen::Wave(wave) | RgbGen::ColorWave(_, wave) => waveform_varies_with_time(wave),
        _ => false,
    };
    let alpha_animated =
        matches!(&def.alpha_gen, AlphaGen::Wave(wave) if waveform_varies_with_time(wave));
    let tc_animated = def.tc_mods.iter().any(|modifier| match modifier {
        TcMod::Scroll(x, y) => *x != 0.0 || *y != 0.0,
        TcMod::Rotate(degrees) => *degrees != 0.0,
        TcMod::Stretch(wave) => waveform_varies_with_time(wave),
        TcMod::Turb { freq, .. } => *freq != 0.0,
        TcMod::Scale(..) | TcMod::Transform(..) => false,
    });
    rgb_animated || alpha_animated || tc_animated
}

#[repr(C)]
#[derive(Clone, Copy, Pod, Zeroable, Default)]
pub(crate) struct StageUniform {
    tc0: [f32; 4],
    tc1: [f32; 4],
    vec_s: [f32; 4],
    vec_t: [f32; 4],
    color: [f32; 4],
    modes: [u32; 4],
    test: [u32; 4],
    turb: [f32; 4],
}

/// Composes shader texture-coordinate modifiers into one affine UV transform.
///
/// Scroll values are kept in `[0, 1]` with a repeating offset of `x * time`/`y * time`,
/// rotation rotates around UV center `(0.5, 0.5)`, stretch uses the reciprocal of the
/// waveform value when non-zero, and transform data is applied as provided.  Turbulence
/// is handled by the stage uniform and is skipped here.
///
/// # Example
///
/// ```
/// use qf_content::shader::TcMod;
/// use qf_render::world::tc_affine;
///
/// let transform = tc_affine(
///     &[TcMod::Scale(2.0, 2.0), TcMod::Scroll(0.5, 0.0)],
///     1.0,
/// );
/// assert_eq!(transform.to_array(), [2.0, 0.0, 0.0, 2.0, 0.5, 0.0]);
/// ```
pub fn tc_affine(mods: &[TcMod], time: f32) -> Affine2D {
    let mut m = Affine2D::IDENTITY;
    for tc in mods {
        let step = match tc {
            TcMod::Scroll(x, y) => {
                Affine2D::translation((x * time).rem_euclid(1.0), (y * time).rem_euclid(1.0))
            }
            TcMod::Scale(x, y) => Affine2D::scale(*x, *y),
            TcMod::Rotate(degrees) => Affine2D::rotation_around_center(degrees * time),
            TcMod::Stretch(wave) => {
                let v = wave.eval(time);
                let p = if v.abs() > 1e-4 { 1.0 / v } else { 1.0 };
                Affine2D::stretch_around_center(p)
            }
            TcMod::Transform(t) => Affine2D::from_array(*t),
            TcMod::Turb { .. } => continue,
        };
        m = m.then(step);
    }
    m
}

pub(crate) fn stage_uniform(stage: &Stage, time: f32) -> StageUniform {
    let mut u = StageUniform {
        color: [1.0; 4],
        ..Default::default()
    };
    u.modes[0] = match stage.map {
        MapSource::Lightmap => 1,
        MapSource::White => 2,
        _ => 0,
    };
    match &stage.rgb_gen {
        RgbGen::Vertex | RgbGen::ExactVertex => u.modes[1] = 1,
        RgbGen::OneMinusVertex => u.modes[1] = 2,
        RgbGen::Const(c) => u.color[..3].copy_from_slice(c),
        RgbGen::Wave(w) => {
            let v = w.eval(time).clamp(0.0, 1.0);
            u.color[..3].copy_from_slice(&[v; 3]);
        }
        RgbGen::ColorWave(c, w) => {
            let v = w.eval(time).clamp(0.0, 1.0);
            u.color[..3].copy_from_slice(&[c[0] * v, c[1] * v, c[2] * v]);
        }
        _ => {}
    }
    match &stage.alpha_gen {
        AlphaGen::Vertex => u.modes[2] = 1,
        AlphaGen::Const(a) => u.color[3] = *a,
        AlphaGen::Wave(w) => u.color[3] = w.eval(time).clamp(0.0, 1.0),
        AlphaGen::Identity | AlphaGen::Entity => {}
    }
    match &stage.tc_gen {
        TcGen::Base => {}
        TcGen::Lightmap => u.modes[3] = 1,
        TcGen::Environment => u.modes[3] = 2,
        TcGen::Vector(s, t) => {
            u.modes[3] = 3;
            u.vec_s[..3].copy_from_slice(s);
            u.vec_t[..3].copy_from_slice(t);
        }
    }
    u.test[0] = match stage.alpha_func {
        None => 0,
        Some(AlphaFunc::Gt0) => 1,
        Some(AlphaFunc::Lt128) => 2,
        Some(AlphaFunc::Ge128) => 3,
    };
    let m = tc_affine(&stage.tc_mods, time).to_array();
    u.tc0 = [m[0], m[2], m[4], 0.0];
    u.tc1 = [m[1], m[3], m[5], 0.0];
    for tc in &stage.tc_mods {
        if let TcMod::Turb {
            amp, phase, freq, ..
        } = tc
        {
            u.turb = [*amp, phase + time * freq, 0.0, 0.0];
        }
    }
    u
}

/// Maps one shader blend-factor enum to the corresponding wgpu blend factor.
///
/// The mapping is one-to-one and does not validate pipeline state.
pub fn blend_factor(f: qf_content::shader::BlendFactor) -> wgpu::BlendFactor {
    match f {
        qf_content::shader::BlendFactor::Zero => wgpu::BlendFactor::Zero,
        qf_content::shader::BlendFactor::One => wgpu::BlendFactor::One,
        qf_content::shader::BlendFactor::SrcColor => wgpu::BlendFactor::Src,
        qf_content::shader::BlendFactor::OneMinusSrcColor => wgpu::BlendFactor::OneMinusSrc,
        qf_content::shader::BlendFactor::DstColor => wgpu::BlendFactor::Dst,
        qf_content::shader::BlendFactor::OneMinusDstColor => wgpu::BlendFactor::OneMinusDst,
        qf_content::shader::BlendFactor::SrcAlpha => wgpu::BlendFactor::SrcAlpha,
        qf_content::shader::BlendFactor::OneMinusSrcAlpha => wgpu::BlendFactor::OneMinusSrcAlpha,
        qf_content::shader::BlendFactor::DstAlpha => wgpu::BlendFactor::DstAlpha,
        qf_content::shader::BlendFactor::OneMinusDstAlpha => wgpu::BlendFactor::OneMinusDstAlpha,
    }
}

/// Uploads a mip chain to a new 2D wgpu texture and returns its view.
///
/// `mips` is the mip-chain slice supplied by the caller; `label` is used for GPU
/// diagnostics.  This wrapper forwards to [`crate::upload::upload_texture`] and requires a device/queue
/// pair that can create `COPY_DST` texture resources.
pub fn upload_texture(
    device: &wgpu::Device,
    queue: &wgpu::Queue,
    label: &str,
    mips: &[Rgba8Image],
) -> wgpu::TextureView {
    crate::upload::upload_texture(device, queue, label, mips)
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_content::shader::{MapSource, WaveFunc, Waveform};

    #[test]
    fn stage_animation_matches_uniform_time_dependencies() {
        let mut stage = Stage::new(MapSource::Image("base".into()));
        assert!(!stage_is_animated(&stage));
        stage.tc_mods.push(TcMod::Scroll(0.5, 0.0));
        assert!(stage_is_animated(&stage));
        stage.tc_mods.clear();
        stage.rgb_gen = RgbGen::Wave(Waveform {
            func: WaveFunc::Sin,
            base: 0.5,
            amp: 0.25,
            phase: 0.0,
            freq: 0.0,
        });
        assert!(!stage_is_animated(&stage));
        if let RgbGen::Wave(wave) = &mut stage.rgb_gen {
            wave.freq = 2.0;
        }
        assert!(stage_is_animated(&stage));
        stage.rgb_gen = RgbGen::Identity;
        stage.alpha_gen = AlphaGen::Wave(Waveform {
            func: WaveFunc::Noise,
            base: 0.5,
            amp: 0.5,
            phase: 0.0,
            freq: 1.0,
        });
        assert!(!stage_is_animated(&stage));
        stage.tc_mods.push(TcMod::Turb {
            base: 0.0,
            amp: 0.1,
            phase: 0.0,
            freq: 0.25,
        });
        assert!(stage_is_animated(&stage));
    }

    #[test]
    fn scroll_and_scale_compose_in_order() {
        let m = tc_affine(&[TcMod::Scale(2.0, 2.0), TcMod::Scroll(0.5, 0.0)], 1.0);
        assert_eq!(m.to_array(), [2.0, 0.0, 0.0, 2.0, 0.5, 0.0]);
    }

    #[test]
    fn rotate_keeps_center_fixed() {
        let m = tc_affine(&[TcMod::Rotate(90.0)], 1.0).to_array();
        let (s, t) = (0.5f32, 0.5f32);
        let s2 = s * m[0] + t * m[2] + m[4];
        let t2 = s * m[1] + t * m[3] + m[5];
        assert!((s2 - 0.5).abs() < 1e-5 && (t2 - 0.5).abs() < 1e-5);
    }
}
