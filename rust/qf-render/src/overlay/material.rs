//! Resolves HUD shader stages into concrete images, colors, blends, and UVs.
//!
//! [`crate::overlay::material::HudMaterialCache`] is CPU-side resolution state for HUD pictures and text textures.
//! It loads white/image stages, evaluates shader RGB/alpha and UV modifiers at `time`,
//! caches only resolved asset failures, and produces [`crate::overlay::material::ResolvedHudStage`]
//! values that [`crate::overlay::HudPass`] uploads as textures and batches as draw calls.
//!
//! There are no persistent GPU resources in this module.  Resolution returns one entry
//! per drawable shader stage; the HUD pass decides texture upload, samplers, and batching.

#![allow(dead_code)]

use std::collections::HashSet;
use std::sync::Arc;

use qf_content::assets::AssetManager;
use qf_content::image::Rgba8Image;
use qf_content::shader::{AlphaGen, Blend, BlendFactor, MapSource, RgbGen, Stage, TcMod};

use crate::canvas::HudBlend;

const ALPHA: Blend = Blend {
    src: BlendFactor::SrcAlpha,
    dst: BlendFactor::OneMinusSrcAlpha,
};
const OPAQUE: Blend = Blend {
    src: BlendFactor::One,
    dst: BlendFactor::Zero,
};

/// One resolved image stage ready for HUD texture upload and quad batching.
///
/// The value is CPU-only until [`crate::overlay::HudPass`] uploads `image`, selects or
/// creates a texture bind group, and batches `blend`/`uv`/`color` with matching stages.
/// `cache_key` is stable across frames and is used to reuse an uploaded texture.
#[derive(Clone, Debug)]
pub struct ResolvedHudStage {
    /// Decoded RGBA pixels for this stage.
    pub image: Arc<Rgba8Image>,
    /// Stable cache key used by the HUD pass to reuse one uploaded texture.
    pub cache_key: String,
    /// RGBA color result after vertex, RGB-gen, and alpha-gen evaluation.
    pub color: [f32; 4],
    /// Source/destination blend pair used for this stage.
    pub blend: Blend,
    /// Whether the stage should use the clamp-to-edge sampler.
    pub clamp: bool,
    /// Four UV corners in top-left, top-right, bottom-right, bottom-left order.
    pub uv: [[f32; 2]; 4],
}

/// CPU cache for resolving HUD shader names and failed image loads.
///
/// It owns the shared [`AssetManager`] and remembers failed image names once so repeated
/// HUD frames log no more than one warning for each name.  GPU textures are owned by
/// [`crate::overlay::HudPass`], not this cache.
pub struct HudMaterialCache {
    assets: Arc<AssetManager>,
    failed: HashSet<String>,
}

impl HudMaterialCache {
    /// Creates an empty resolver backed by shared HUD assets.
    pub fn new(assets: Arc<AssetManager>) -> Self {
        Self {
            assets,
            failed: HashSet::new(),
        }
    }

    /// Returns the shared asset manager used for shaders and images.
    pub fn assets(&self) -> &AssetManager {
        &self.assets
    }

    /// Resolves a HUD material name into drawable shader stages.
    ///
    /// `uv` is `[u1, v1, u2, v2]` and `vertex` is `[r, g, b, a]` input for shader
    /// RGB/alpha generators.  `team_colors` supplies optional team 0/team 1 colors;
    /// `time` evaluates waves and animated frames, and `requested_blend` is the fallback
    /// blend for names that are not scripted or for recognized white images.
    ///
    /// White names are returned as a solid 1x1 image when no shader script is present.
    /// Raw image names are returned once with the requested blend and clamped UVs.
    /// Scripted lightmap stages are skipped; animated stages choose a frame with
    /// `time * fps` modulo the frame count.  Missing images yield no stage.
    pub fn resolve(
        &mut self,
        name: &str,
        uv: [f32; 4],
        vertex: [f32; 4],
        team_colors: Option<[[f32; 4]; 2]>,
        time: f32,
        requested_blend: HudBlend,
    ) -> Vec<ResolvedHudStage> {
        if is_white(name) && self.assets.shader(name).is_none() {
            return vec![ResolvedHudStage {
                image: Arc::new(Rgba8Image::solid([255; 4])),
                cache_key: "$whiteimage".into(),
                color: vertex,
                blend: requested_blend.factors(),
                clamp: true,
                uv: uv_corners(uv),
            }];
        }
        let Some(shader) = self.assets.shader(name).cloned() else {
            let Ok(image) = self.load_image(name) else {
                return Vec::new();
            };
            return vec![ResolvedHudStage {
                cache_key: name.into(),
                image,
                color: vertex,
                blend: requested_blend.factors(),
                clamp: true,
                uv: uv_corners(uv),
            }];
        };
        let mut result = Vec::new();
        for stage in &shader.stages {
            if matches!(stage.map, MapSource::Lightmap) {
                continue;
            }
            let Some((image, key)) = self.stage_image(&stage.map, time) else {
                continue;
            };
            let blend = stage
                .blend
                .or_else(|| image.has_alpha().then_some(ALPHA))
                .unwrap_or(OPAQUE);
            let rgb = eval_rgb(&stage.rgb_gen, vertex, team_colors, time);
            let alpha = eval_alpha(&stage.alpha_gen, vertex, time);
            let color = [rgb[0], rgb[1], rgb[2], alpha];
            result.push(ResolvedHudStage {
                image,
                cache_key: key,
                color,
                blend,
                clamp: stage.clamp,
                uv: eval_uv(stage, uv_corners(uv), time),
            });
        }
        result
    }

    fn stage_image(&mut self, map: &MapSource, time: f32) -> Option<(Arc<Rgba8Image>, String)> {
        match map {
            MapSource::Lightmap => None,
            MapSource::White => Some((Arc::new(Rgba8Image::solid([255; 4])), "$whiteimage".into())),
            MapSource::Image(name) => self
                .load_image(name)
                .ok()
                .map(|image| (image, name.clone())),
            MapSource::Anim { fps, frames } if !frames.is_empty() => {
                let index = ((time * fps).floor() as i64).rem_euclid(frames.len() as i64) as usize;
                let name = &frames[index];
                self.load_image(name)
                    .ok()
                    .map(|image| (image, name.clone()))
            }
            MapSource::Anim { .. } => None,
        }
    }

    fn load_image(&mut self, name: &str) -> Result<Arc<Rgba8Image>, ()> {
        match self.assets.image(name) {
            Ok(image) => Ok(image),
            Err(error) => {
                if self.failed.insert(name.to_ascii_lowercase()) {
                    tracing::warn!(shader = name, %error, "HUD image failed to load");
                }
                Err(())
            }
        }
    }
}

fn is_white(name: &str) -> bool {
    ["$whiteimage", "*white", "gfx/ui/white", "gfx/colors/white"]
        .iter()
        .any(|candidate| name.eq_ignore_ascii_case(candidate))
}

/// Converts a UV rectangle into four clockwise/counterclockwise-independent corner points.
///
/// The order is top-left, top-right, bottom-right, bottom-left.  These coordinates are
/// used by both the HUD batcher and its shader texture-coordinate modifiers.
///
/// # Example
///
/// ```
/// use qf_render::overlay::material::uv_corners;
///
/// assert_eq!(
///     uv_corners([0.25, 0.5, 0.75, 1.0]),
///     [[0.25, 0.5], [0.75, 0.5], [0.75, 1.0], [0.25, 1.0]],
/// );
/// ```
pub fn uv_corners([u1, v1, u2, v2]: [f32; 4]) -> [[f32; 2]; 4] {
    [[u1, v1], [u2, v1], [u2, v2], [u1, v2]]
}

/// Applies a shader stage's texture-coordinate modifiers to four UV corners.
///
/// Modifiers run in list order.  Scroll is additive in shader UV units, scale and
/// transform are direct coordinate transforms, rotate is around `(0.5, 0.5)`, stretch
/// uses the reciprocal waveform value around center, and turbulence adds a sinusoidal
/// horizontal offset.
///
/// `time` is in seconds.  UV coordinates are ordinary `[u, v]` shader values and are not
/// normalized or clamped by this function.
pub fn eval_uv(stage: &Stage, mut uv: [[f32; 2]; 4], time: f32) -> [[f32; 2]; 4] {
    for modifier in &stage.tc_mods {
        uv = match modifier {
            TcMod::Scroll(s, t) => uv.map(|[u, v]| [u + s * time, v + t * time]),
            TcMod::Scale(s, t) => uv.map(|[u, v]| [u * s, v * t]),
            TcMod::Rotate(degrees) => {
                let (sin, cos) = (degrees * time).to_radians().sin_cos();
                uv.map(|[u, v]| {
                    let (u, v) = (u - 0.5, v - 0.5);
                    [u * cos - v * sin + 0.5, u * sin + v * cos + 0.5]
                })
            }
            TcMod::Stretch(wave) => {
                let value = wave.eval(time);
                let scale = if value.abs() > f32::EPSILON {
                    1.0 / value
                } else {
                    1.0
                };
                uv.map(|[u, v]| [(u - 0.5) * scale + 0.5, (v - 0.5) * scale + 0.5])
            }
            TcMod::Transform(t) => {
                uv.map(|[u, v]| [t[0] * u + t[2] * v + t[4], t[1] * u + t[3] * v + t[5]])
            }
            TcMod::Turb {
                base,
                amp,
                phase,
                freq,
            } => {
                let wave = (time * freq + phase) * std::f32::consts::TAU;
                uv.map(|[u, v]| [u + base + wave.sin() * amp, v])
            }
        };
    }
    uv
}

fn eval_rgb(
    rgb: &RgbGen,
    vertex: [f32; 4],
    team_colors: Option<[[f32; 4]; 2]>,
    time: f32,
) -> [f32; 3] {
    let teams = team_colors.unwrap_or([[1.0, 0.2, 0.2, 1.0], [0.2, 0.8, 0.3, 1.0]]);
    match rgb {
        RgbGen::Vertex | RgbGen::ExactVertex | RgbGen::Entity => [vertex[0], vertex[1], vertex[2]],
        RgbGen::Identity | RgbGen::IdentityLighting | RgbGen::LightingDiffuse => [1.0; 3],
        RgbGen::Const(c) => *c,
        RgbGen::Wave(w) => [w.eval(time); 3],
        RgbGen::TeamColor(n) => {
            let c = teams[usize::from(*n == 3)];
            [c[0], c[1], c[2]]
        }
        RgbGen::TeamColorWave(n, w) => {
            let c = teams[usize::from(*n == 3)];
            let a = w.eval(time);
            [c[0] * a, c[1] * a, c[2] * a]
        }
        RgbGen::ColorWave(c, w) => {
            let a = w.eval(time);
            [c[0] * a, c[1] * a, c[2] * a]
        }
        RgbGen::OneMinusVertex => [1.0 - vertex[0], 1.0 - vertex[1], 1.0 - vertex[2]],
    }
}

fn eval_alpha(alpha: &AlphaGen, vertex: [f32; 4], time: f32) -> f32 {
    match alpha {
        AlphaGen::Vertex | AlphaGen::Entity => vertex[3],
        AlphaGen::Identity => 1.0,
        AlphaGen::Const(a) => *a,
        AlphaGen::Wave(w) => w.eval(time),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    #[test]
    fn real_pack_hud_materials_resolve() {
        let dir: PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            eprintln!("skipped: {} not found", dir.display());
            return;
        }
        let mut assets = AssetManager::new();
        assets.mount_pk3_dir(&dir).unwrap();
        assets.load_shaders();
        let mut cache = HudMaterialCache::new(Arc::new(assets));
        for name in [
            "gfx/hud/adem/weapbox",
            "gfx/hud/sbnums",
            "gfx/hud/icons/flags/iconflag_alpha",
        ] {
            assert!(
                !cache
                    .resolve(
                        name,
                        [0.0, 0.0, 1.0, 1.0],
                        [1.0; 4],
                        None,
                        0.0,
                        HudBlend::Alpha
                    )
                    .is_empty(),
                "{name}"
            );
        }
        let stolen = cache.resolve(
            "gfx/hud/icons/flags/iconflag_stolen",
            [0.0, 0.0, 1.0, 1.0],
            [1.0; 4],
            None,
            0.0,
            HudBlend::Alpha,
        );
        assert_eq!(stolen.len(), 2);
    }
}
