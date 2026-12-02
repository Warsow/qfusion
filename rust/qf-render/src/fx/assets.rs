//! Stock projectile, impact, sprite, and beam assets plus effect math.
//!
//! The enums in this module provide stable indices and canonical virtual paths for the
//! stock content used by [`crate::fx::FxRenderer`].  [`crate::fx::FxRenderer::new`] matches these
//! asset paths against registered assets, loads optional models when available, and
//! warns when required content is missing.  Missing textures and unreadable stock models
//! fall back according to the effect loader; they do not make construction fallible.
//!
//! [`crate::fx::assets::BeamKind`], [`crate::fx::assets::SpriteKind`],
//! [`crate::fx::assets::ProjectileModel`], and [`crate::fx::assets::HitModel`] describe render
//! assets, not simulation weapons.  Their indices are array offsets used in the effect
//! renderer's fixed-size asset tables and must remain in lockstep with
//! [`crate::fx::assets::ProjectileModel::ALL`]
//! and the corresponding arrays for the other kinds.

pub use super::Fx;
use qf_content::assets::paths::{models, shaders};
use qf_content::md3::Md3Tag;
use qf_math::{Angles, Mat3, Mat4, Vec3, ViewAngles};
use qf_sim::combat::{Projectile, WeaponId};
use std::collections::HashMap;

use crate::model::tag_matrix;
use crate::world::Content;

/// Stock projectile `.md3` assets (`source/common/facilities/gs_qrespath.h`).
///
/// Each variant maps to a canonical VFS model path and to a slot in
/// [`crate::fx::FxRenderer`]'s projectile-model table.  Unsupported weapons
/// have no projectile model and are represented by
/// [`ProjectileModel::for_weapon`] returning `None`.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum ProjectileModel {
    /// Gunblade projectile model.
    Gunblade,
    /// Grenade projectile model.
    Grenade,
    /// Rocket projectile model.
    Rocket,
    /// Plasma projectile model.
    Plasma,
    /// Shockwave projectile model.
    Shockwave,
}

impl ProjectileModel {
    /// All stock projectile variants in table-index order.
    pub const ALL: [Self; 5] = [
        Self::Gunblade,
        Self::Grenade,
        Self::Rocket,
        Self::Plasma,
        Self::Shockwave,
    ];

    /// Returns this variant's slot in [`ProjectileModel::ALL`].
    pub const fn index(self) -> usize {
        self as usize
    }

    /// Returns the canonical VFS path of this projectile model.
    pub const fn path(self) -> &'static str {
        match self {
            Self::Gunblade => models::PROJECTILE_GUNBLADE,
            Self::Grenade => models::PROJECTILE_GRENADE,
            Self::Rocket => models::PROJECTILE_ROCKET,
            Self::Plasma => models::PROJECTILE_PLASMA,
            Self::Shockwave => models::PROJECTILE_SHOCKWAVE,
        }
    }

    /// Maps a stock weapon to its projectile model, if one has a `.md3` asset.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_render::fx::assets::ProjectileModel;
    /// use qf_sim::combat::WeaponId;
    ///
    /// assert_eq!(
    ///     ProjectileModel::for_weapon(WeaponId::RocketLauncher),
    ///     Some(ProjectileModel::Rocket)
    /// );
    /// assert_eq!(ProjectileModel::for_weapon(WeaponId::Machinegun), None);
    /// ```
    pub const fn for_weapon(weapon: WeaponId) -> Option<Self> {
        match weapon {
            WeaponId::Gunblade => Some(Self::Gunblade),
            WeaponId::GrenadeLauncher => Some(Self::Grenade),
            WeaponId::RocketLauncher => Some(Self::Rocket),
            WeaponId::Plasmagun => Some(Self::Plasma),
            WeaponId::Shockwave => Some(Self::Shockwave),
            _ => None,
        }
    }
}

/// Stock impact / explosion `.md3` models (`models/weapon_hits/...`).
///
/// These variants are fixed table entries used for transient hit geometry.  Their
/// [`HitModel::path`] values are loaded once and then reused for all hits of that kind.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum HitModel {
    /// Bullet impact model.
    Bullet,
    /// Gunblade blast model.
    GunbladeBlast,
    /// Plasma impact model.
    Plasma,
    /// Lasergun impact model.
    Lasergun,
    /// Electrobolt impact model.
    Electrobolt,
    /// Instagun impact model.
    Instagun,
}

impl HitModel {
    /// All stock impact variants in table-index order.
    pub const ALL: [Self; 6] = [
        Self::Bullet,
        Self::GunbladeBlast,
        Self::Plasma,
        Self::Lasergun,
        Self::Electrobolt,
        Self::Instagun,
    ];

    /// Returns this variant's slot in [`HitModel::ALL`].
    pub const fn index(self) -> usize {
        self as usize
    }

    /// Returns the canonical VFS path of this impact model.
    pub const fn path(self) -> &'static str {
        match self {
            Self::Bullet => models::HIT_BULLET,
            Self::GunbladeBlast => models::HIT_GUNBLADE,
            Self::Plasma => models::HIT_PLASMA,
            Self::Lasergun => models::HIT_LASER,
            Self::Electrobolt => models::HIT_ELECTROBOLT,
            Self::Instagun => models::HIT_INSTAGUN,
        }
    }
}

/// Stock 3D billboard sprite shaders (`scripts/gfx.shader`).
///
/// The variants select a shader table entry and animation behavior.  They do not own
/// textures or GPU state; [`crate::fx::FxRenderer`] caches those resources.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum SpriteKind {
    /// Large rocket-style explosion fireball.
    RocketExplosion,
    /// Ground/area explosion ring.
    ExplosionRing,
    /// Generic smoke puff.
    SmokePuff,
    /// Rocket exhaust smoke.
    RocketSmoke,
    /// Rocket exhaust fire.
    RocketFire,
    /// Grenade smoke.
    GrenadeSmoke,
    /// Small directional light/flare.
    Flare,
    /// Shockwave ring billboard.
    BeamRing,
}

impl SpriteKind {
    /// All stock sprite variants in table-index order.
    pub const ALL: [Self; 8] = [
        Self::RocketExplosion,
        Self::ExplosionRing,
        Self::SmokePuff,
        Self::RocketSmoke,
        Self::RocketFire,
        Self::GrenadeSmoke,
        Self::Flare,
        Self::BeamRing,
    ];

    /// Returns this variant's slot in [`SpriteKind::ALL`].
    pub const fn index(self) -> usize {
        self as usize
    }

    /// Returns the canonical shader name used to render this sprite.
    pub const fn shader(self) -> &'static str {
        match self {
            Self::RocketExplosion => shaders::ROCKET_EXPLOSION,
            Self::ExplosionRing => shaders::EXPLOSION_RING,
            Self::SmokePuff => shaders::SMOKE_PUFF,
            Self::RocketSmoke => shaders::ROCKET_SMOKE,
            Self::RocketFire => shaders::ROCKET_FIRE,
            Self::GrenadeSmoke => shaders::GRENADE_SMOKE,
            Self::Flare => shaders::FLARE,
            Self::BeamRing => shaders::BEAM_RING,
        }
    }

    /// Returns whether animation frame selection should stop at the final frame.
    ///
    /// This is currently true only for rocket explosions.  Other billboard kinds wrap
    /// their shader animation frames according to stage FPS.
    pub const fn clamp_anim(self) -> bool {
        matches!(self, Self::RocketExplosion)
    }
}

/// Stock 3D beam / tracer shaders (`scripts/polybeams.shader`).
///
/// Each variant supplies a shader table entry, default width, and texture tile length.
/// Tracer beams may use weapon-specific narrower widths in [`crate::fx::BeamEffect`].
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum BeamKind {
    /// Short bullet tracer segment.
    BulletTracer,
    /// Held lasergun beam.
    LaserBeam,
    /// Electrobolt beam with multi-plane geometry.
    ElectroBeam,
    /// Instagun beam with stronger early fade and reduced opacity.
    InstaBeam,
}

impl BeamKind {
    /// All stock beam variants in table-index order.
    pub const ALL: [Self; 4] = [
        Self::BulletTracer,
        Self::LaserBeam,
        Self::ElectroBeam,
        Self::InstaBeam,
    ];

    /// Returns this variant's slot in [`BeamKind::ALL`].
    pub const fn index(self) -> usize {
        self as usize
    }

    /// Returns the canonical shader name used to render this beam.
    pub const fn shader(self) -> &'static str {
        match self {
            Self::BulletTracer => shaders::BULLET_TRACER,
            Self::LaserBeam => shaders::LASER_BEAM,
            Self::ElectroBeam => shaders::ELECTRO_BEAM,
            Self::InstaBeam => shaders::INSTA_BEAM,
        }
    }

    /// Returns the default full beam width in world units.
    pub const fn width(self) -> f32 {
        match self {
            Self::BulletTracer => 6.0,
            Self::LaserBeam => 12.0,
            Self::ElectroBeam => 32.0,
            Self::InstaBeam => 48.0,
        }
    }

    /// Returns the shader texture length used to repeat along the beam.
    ///
    /// Bullet tracers use their visible segment length instead, so this value mainly
    /// describes the stock continuous-beam kinds.
    pub const fn tile_length(self) -> f32 {
        match self {
            Self::BulletTracer => 96.0,
            Self::LaserBeam => 64.0,
            Self::ElectroBeam | Self::InstaBeam => 128.0,
        }
    }
}

/// Builds a right-handed model matrix for an oriented world-space effect.
///
/// `forward` defines the effect's local X axis.  It is normalized with a fallback of
/// positive X when it is zero.  `roll_rad` rotates the local Y/Z basis around forward,
/// and `scale` is applied uniformly to all three axes.  The returned matrix is in
/// world units and can be used for MD3 impact/projectile instances.
///
/// The function does not upload anything and has no GPU resource requirements.
pub fn oriented_matrix(origin: Vec3, forward: Vec3, roll_rad: f32, scale: f32) -> Mat4 {
    let f = forward.normalized_or(Vec3::X);
    let ref_up = if f.z.abs() < 0.99 { Vec3::Z } else { Vec3::X };
    let left0 = ref_up.cross(f).normalized_or(Vec3::Y);
    let up0 = f.cross(left0);
    let (sr, cr) = roll_rad.sin_cos();
    let left = left0 * cr + up0 * sr;
    let up = up0 * cr - left0 * sr;
    let fs = f * scale;
    let ls = left * scale;
    let us = up * scale;
    Mat4::from_cols([
        [fs.x, fs.y, fs.z, 0.0],
        [ls.x, ls.y, ls.z, 0.0],
        [us.x, us.y, us.z, 0.0],
        [origin.x, origin.y, origin.z, 1.0],
    ])
}

/// Hides newly-fired projectiles while their tail mesh would clip behind the first-person camera
/// (`MIN_DRAWDISTANCE_FIRSTPERSON` in `source/client/cgame/cg_main.cpp`).
///
/// Projectiles younger than 80 ms use weapon-specific minimum distances; older projectiles
/// are always visible.  `eye` is in world units and the distance threshold is squared
/// internally to avoid a square root.
pub fn projectile_visible(p: &Projectile, eye: Vec3) -> bool {
    if p.age_ms >= 80 {
        return true;
    }
    let min_dist = match p.weapon {
        WeaponId::RocketLauncher => 68.0,
        WeaponId::Gunblade | WeaponId::Plasmagun => 44.0,
        WeaponId::GrenadeLauncher | WeaponId::Shockwave => 22.0,
        _ => 16.0,
    };
    (p.origin - eye).length_squared() >= min_dist * min_dist
}

/// First-person weapon projection data loaded from the hand and weapon MD3 assets.
///
/// A rig combines:
///
/// * interpolated `"tag_weapon"` frames from the stock hand model;
/// * the weapon model's `"tag_flash"` origin;
/// * the hand offset and animation information in the weapon `.cfg`.
///
/// It is used to place first-person beam origins at the muzzle.  The rig owns plain
/// render data and is cacheable: it may be loaded once and reused for every prepare
/// frame.
#[derive(Clone, Debug)]
pub struct WeaponProjectionRig {
    hand_tags: Vec<Md3Tag>,
    weapon_flash: Vec3,
    hand_origin: Vec3,
    hand_angles: [f32; 3],
    strong_first_frame: usize,
    strong_last_frame: usize,
    strong_fps: f32,
}

fn hand_config(config: &[u8]) -> Option<(Vec3, [f32; 3], usize, usize, f32)> {
    let text = std::str::from_utf8(config).ok()?;
    let mut hand_offset = None;
    let mut animations = Vec::new();
    let mut strong = None;

    for line in text.lines() {
        let (code, comment) = line
            .split_once("//")
            .map_or((line, ""), |(code, comment)| (code, comment));
        let tokens: Vec<_> = code.split_whitespace().collect();
        if tokens
            .first()
            .is_some_and(|token| token.eq_ignore_ascii_case("handOffset"))
            && tokens.len() >= 7
        {
            let values: Option<Vec<f32>> = tokens[1..7].iter().map(|v| v.parse().ok()).collect();
            let values = values?;
            hand_offset = Some((
                Vec3::new(values[0], values[1], values[2]),
                [values[3], values[4], values[5]],
            ));
            continue;
        }
        if tokens.len() >= 4 {
            let values: Option<Vec<usize>> = tokens[..3].iter().map(|v| v.parse().ok()).collect();
            let fps = tokens[3].parse::<f32>().ok();
            if let (Some(values), Some(fps)) = (values, fps) {
                let animation = (values[0], values[1], fps);
                if comment.to_ascii_lowercase().contains("attack strong") {
                    strong = Some(animation);
                }
                animations.push(animation);
            }
        }
    }

    let (origin, angles) = hand_offset?;
    let (first, last, fps) = strong.or_else(|| animations.get(2).copied())?;
    (fps > 0.0 && first <= last).then_some((origin, angles, first, last, fps))
}

impl WeaponProjectionRig {
    /// Loads projection data for `weapon` through the VFS-backed `content`.
    ///
    /// The method requires:
    ///
    /// * `models/weapons/<name>/<name>.md3`;
    /// * `models/weapons/<name>/<name>_hand.md3` with a `tag_weapon` tag;
    /// * `models/weapons/<name>/<name>.cfg` with a valid `handOffset` and animation.
    ///
    /// Errors include the virtual path and a human-readable cause.  They are returned
    /// directly for missing/unreadable models and configs or invalid tag/animation data.
    /// This method performs no GPU allocation.
    pub fn load(content: &Content, weapon: WeaponId) -> Result<Self, String> {
        let name = weapon.def().name;
        let weapon_path = format!("models/weapons/{name}/{name}.md3");
        let hand_path = format!("models/weapons/{name}/{name}_hand.md3");
        let config_path = format!("models/weapons/{name}/{name}.cfg");

        let hand = content
            .model(&hand_path)
            .map_err(|error| format!("{hand_path}: {error}"))?;
        let weapon_model = content
            .model(&weapon_path)
            .map_err(|error| format!("{weapon_path}: {error}"))?;
        let config = content
            .read(&config_path)
            .map_err(|error| format!("{config_path}: {error}"))?;
        let (hand_origin, hand_angles, strong_first_frame, strong_last_frame, strong_fps) =
            hand_config(&config).ok_or_else(|| format!("{config_path}: invalid hand animation"))?;

        let mut hand_tags = Vec::with_capacity(hand.frames.len());
        for frame in 0..hand.frames.len() {
            hand_tags.push(
                hand.tag(frame, "tag_weapon")
                    .cloned()
                    .ok_or_else(|| format!("{hand_path}: frame {frame} has no tag_weapon"))?,
            );
        }
        let weapon_flash = weapon_model
            .tag(0, "tag_flash")
            .map(|tag| tag.origin)
            .ok_or_else(|| format!("{weapon_path}: no tag_flash"))?;

        let max_frame = hand_tags.len().saturating_sub(1);
        Ok(Self {
            hand_tags,
            weapon_flash,
            hand_origin,
            hand_angles,
            strong_first_frame: strong_first_frame.min(max_frame),
            strong_last_frame: strong_last_frame.min(max_frame),
            strong_fps,
        })
    }

    fn hand_tag(&self, animation_age: f32) -> Md3Tag {
        let position = (animation_age * self.strong_fps).clamp(
            0.0,
            (self.strong_last_frame - self.strong_first_frame) as f32,
        );
        let frame = position.floor() as usize;
        let fraction = position - frame as f32;
        let from = self.strong_first_frame + frame;
        let to = (from + 1).min(self.strong_last_frame);
        let from_tag = &self.hand_tags[from];
        let to_tag = &self.hand_tags[to];
        let rows: [Vec3; 3] = std::array::from_fn(|row| {
            from_tag.axis.rows[row]
                .lerp(to_tag.axis.rows[row], fraction)
                .normalized_or(from_tag.axis.rows[row])
        });
        Md3Tag {
            name: "tag_weapon".to_owned(),
            origin: from_tag.origin.lerp(to_tag.origin, fraction),
            axis: Mat3::from_rows(rows[0], rows[1], rows[2]),
        }
    }

    /// Projects the stock weapon flash origin into world space for the given view.
    ///
    /// `eye` and the result are world-space positions.  `view_angles` is
    /// `[pitch, yaw, roll]` in degrees.  `animation_age` is seconds since the strong
    /// attack animation began; it is clamped and interpolated across the configured frame
    /// range.  Aspect and zoom corrections are not applied by this overload.
    pub fn projection_source(&self, eye: Vec3, view_angles: [f32; 3], animation_age: f32) -> Vec3 {
        self.projection_source_scaled(eye, view_angles, animation_age, 1.0, 1.0)
    }

    fn projection_source_scaled(
        &self,
        eye: Vec3,
        view_angles: [f32; 3],
        animation_age: f32,
        hand_origin_forward_scale: f32,
        hand_axis_forward_scale: f32,
    ) -> Vec3 {
        let view = ViewAngles::from_array(view_angles);
        let camera = view.to_vectors();
        let hand_origin = eye
            + camera.forward * (self.hand_origin.x * hand_origin_forward_scale)
            + camera.right * self.hand_origin.y
            + camera.up * self.hand_origin.z;
        let hand_view = Angles::new(
            -view.pitch + self.hand_angles[0],
            view.yaw + self.hand_angles[1],
            view.roll + self.hand_angles[2],
        )
        .to_vectors();
        let hand_transform = Mat4::from_cols([
            [
                hand_view.forward.x * hand_axis_forward_scale,
                hand_view.forward.y * hand_axis_forward_scale,
                hand_view.forward.z * hand_axis_forward_scale,
                0.0,
            ],
            [hand_view.right.x, hand_view.right.y, hand_view.right.z, 0.0],
            [hand_view.up.x, hand_view.up.y, hand_view.up.z, 0.0],
            [hand_origin.x, hand_origin.y, hand_origin.z, 1.0],
        ]);
        let weapon_transform = hand_transform.mul(&tag_matrix(&self.hand_tag(animation_age)));
        let projected = weapon_transform.transform_point(self.weapon_flash);
        Vec3::new(projected.x, projected.y, projected.z)
    }

    /// Projects the weapon flash origin with first-person aspect/FOV scaling.
    ///
    /// `eye` is world space and `view_angles` is `[pitch, yaw, roll]` in degrees.
    /// `animation_age` is seconds.  `aspect` is viewport width divided by height,
    /// `view_fov_x` is the horizontal FOV in degrees, and `zoomed` selects the zoomed
    /// weapon-axis scale.  The result is the world-space muzzle position used as a beam
    /// start when rig data is available.
    pub fn projection_source_for_view(
        &self,
        eye: Vec3,
        view_angles: [f32; 3],
        animation_age: f32,
        aspect: f32,
        view_fov_x: f32,
        zoomed: bool,
    ) -> Vec3 {
        let adjusted_view_fov = adjusted_fov_x(view_fov_x, aspect);
        let view_tangent = (0.5 * adjusted_view_fov.to_radians()).tan();
        let origin_scale = aspect / view_tangent.max(1e-4);
        let axis_scale = if zoomed {
            1.0
        } else {
            let gun_fov = adjusted_fov_x(75.0, aspect);
            let gun_tangent = (0.5 * gun_fov.to_radians()).tan();
            gun_tangent / view_tangent.max(1e-4)
        };
        self.projection_source_scaled(eye, view_angles, animation_age, origin_scale, axis_scale)
    }
}

fn calc_fov_y(fov_x: f32, aspect: f32) -> f32 {
    ((0.5 * fov_x.to_radians()).tan() / aspect.max(1e-4))
        .atan()
        .to_degrees()
        * 2.0
}

fn calc_fov_x(fov_y: f32, aspect: f32) -> f32 {
    ((0.5 * fov_y.to_radians()).tan() * aspect.max(1e-4))
        .atan()
        .to_degrees()
        * 2.0
}

fn adjusted_fov_x(fov_x: f32, aspect: f32) -> f32 {
    if (aspect - 4.0 / 3.0).abs() < 1e-4 || (aspect - 5.0 / 4.0).abs() < 1e-4 || aspect < 1.0 {
        return fov_x;
    }
    let four_by_three_y = calc_fov_y(fov_x, 4.0 / 3.0);
    calc_fov_x(four_by_three_y, aspect).max(fov_x)
}

/// Loads projection rigs for the stock weapons that have first-person beam starts.
///
/// The resulting map contains only successful loads.  Each failure is logged and omitted;
/// this function does not return an error or create GPU resources.  Renderers should
/// treat a missing rig for a weapon as an ordinary fallback to the event's `from`
/// position.
pub fn load_weapon_projection_rigs(content: &Content) -> HashMap<WeaponId, WeaponProjectionRig> {
    [
        WeaponId::Machinegun,
        WeaponId::Riotgun,
        WeaponId::Lasergun,
        WeaponId::Electrobolt,
        WeaponId::Instagun,
    ]
    .into_iter()
    .filter_map(|weapon| match WeaponProjectionRig::load(content, weapon) {
        Ok(rig) => Some((weapon, rig)),
        Err(error) => {
            tracing::warn!(?weapon, %error, "weapon projection rig unavailable");
            None
        }
    })
    .collect()
}

#[allow(clippy::too_many_arguments)]
/// Projects a beam origin through the stock hand/weapon tag hierarchy.
///
/// If `rig` is `None`, `from` is returned unchanged.  Otherwise `eye` and `view_angles`
/// define the current first-person view, `animation_age` selects a hand frame,
/// `aspect` and `view_fov_x` apply weapon projection scaling, and `zoomed` selects the
/// zoomed scale.  The result is a world-space beam start position.
pub fn beam_start(
    rig: Option<&WeaponProjectionRig>,
    from: Vec3,
    eye: Vec3,
    view_angles: [f32; 3],
    animation_age: f32,
    aspect: f32,
    view_fov_x: f32,
    zoomed: bool,
) -> Vec3 {
    rig.map_or(from, |rig| {
        rig.projection_source_for_view(eye, view_angles, animation_age, aspect, view_fov_x, zoomed)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn oriented_matrix_along_x_is_identity_rotation() {
        let m = oriented_matrix(Vec3::new(10.0, 20.0, 30.0), Vec3::X, 0.0, 2.0);
        let nose = m.transform_point(Vec3::new(3.0, 0.0, 0.0));
        assert!(
            (nose.x - 16.0).abs() < 1e-5
                && (nose.y - 20.0).abs() < 1e-5
                && (nose.z - 30.0).abs() < 1e-5
        );
        let up = oriented_matrix(Vec3::ZERO, Vec3::Z, 0.0, 1.0);
        let tip = up.transform_point(Vec3::X);
        assert!((tip.z - 1.0).abs() < 1e-5 && tip.x.abs() < 1e-5 && tip.y.abs() < 1e-5);
    }

    #[test]
    fn projectile_models_cover_every_projectile_weapon() {
        for id in WeaponId::ALL {
            assert_eq!(
                ProjectileModel::for_weapon(id).is_some(),
                id.def().is_projectile(),
                "{id:?}"
            );
        }
    }

    #[test]
    fn first_person_clip_guard_hides_only_fresh_close_projectiles() {
        let mut rocket = Projectile {
            id: 1,
            owner: 0,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(16.0, 0.0, 0.0),
            velocity: Vec3::new(1150.0, 0.0, 0.0),
            age_ms: 8,
        };
        assert!(!projectile_visible(&rocket, Vec3::ZERO));
        rocket.origin = Vec3::new(90.0, 0.0, 0.0);
        assert!(projectile_visible(&rocket, Vec3::ZERO));
        rocket.age_ms = 200;
        assert!(projectile_visible(&rocket, Vec3::ZERO));
    }

    #[test]
    fn weapon_projection_composes_hand_and_flash_tags() {
        let rig = WeaponProjectionRig {
            hand_tags: vec![Md3Tag {
                name: "tag_weapon".to_owned(),
                origin: Vec3::new(10.0, 2.0, -3.0),
                axis: Mat3::IDENTITY,
            }],
            weapon_flash: Vec3::new(5.0, 0.0, 1.0),
            hand_origin: Vec3::new(4.0, 1.0, -2.0),
            hand_angles: [0.0; 3],
            strong_first_frame: 0,
            strong_last_frame: 0,
            strong_fps: 30.0,
        };
        let eye = Vec3::new(1.0, 2.0, 3.0);

        let projected = rig.projection_source(eye, [0.0; 3], 0.0);
        assert_eq!(projected, eye + Vec3::new(19.0, -3.0, -4.0));
    }

    #[test]
    fn hand_config_selects_the_strong_attack_animation() {
        let config = br#"
            handOffset 4 5 -6 1 2 3
            0 29 0 15 // IDLE
            31 40 0 30 // ATTACK WEAK
            41 50 0 24 // ATTACK STRONG
        "#;
        assert_eq!(
            hand_config(config),
            Some((Vec3::new(4.0, 5.0, -6.0), [1.0, 2.0, 3.0], 41, 50, 24.0))
        );
    }

    #[test]
    fn missing_weapon_rig_falls_back_to_authoritative_origin() {
        let from = Vec3::new(10.0, 0.0, 0.0);
        assert_eq!(
            beam_start(
                None,
                from,
                Vec3::ZERO,
                [0.0; 3],
                0.0,
                16.0 / 9.0,
                100.0,
                false
            ),
            from
        );
    }

    #[test]
    fn stock_projectile_hit_sprite_and_beam_assets_resolve() {
        use qf_content::image::load_image;
        use qf_content::md3;
        use qf_content::shader::{MapSource, ShaderLib};
        use qf_content::vfs::Vfs;
        let dir: std::path::PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            return;
        }
        let mut vfs = Vfs::new();
        vfs.mount_pk3_dir(&dir).unwrap();
        let mut shaders = ShaderLib::new();
        shaders.load_vfs(&vfs);
        let check_shader = |raw: &str| {
            let normalized = raw.replace("\\", "/");
            let name = crate::model::strip_extension(&normalized);
            match shaders.get(name) {
                Some(s) => {
                    assert!(!s.stages.is_empty(), "shader {name} has no stages");
                    for st in &s.stages {
                        if let MapSource::Image(img) = &st.map {
                            let _ = load_image(&vfs, img).unwrap();
                        }
                    }
                }
                None => {
                    let _ = load_image(&vfs, name).unwrap();
                }
            }
        };
        for pm in ProjectileModel::ALL {
            if pm == ProjectileModel::Shockwave && !vfs.exists(pm.path()) {
                continue;
            }
            let model = md3::parse(&vfs.read(pm.path()).unwrap()).unwrap();
            assert!(!model.surfaces.is_empty());
            for surf in &model.surfaces {
                check_shader(surf.shaders.first().unwrap());
            }
        }
        for hm in HitModel::ALL {
            let model = md3::parse(&vfs.read(hm.path()).unwrap()).unwrap();
            assert!(!model.surfaces.is_empty());
            for surf in &model.surfaces {
                check_shader(surf.shaders.first().unwrap());
            }
        }
        for sk in SpriteKind::ALL {
            check_shader(sk.shader());
        }
        for bk in BeamKind::ALL {
            check_shader(bk.shader());
        }
    }

    #[test]
    fn stock_weapon_rigs_match_qfusion_projection_sources() {
        use qf_content::assets::AssetManager;
        let dir: std::path::PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            return;
        }
        let mut content = AssetManager::new();
        content.mount_pk3_dir(&dir).unwrap();
        let rigs = load_weapon_projection_rigs(&content);
        let expected = [
            (WeaponId::Machinegun, Vec3::new(30.956, -0.138, -13.644)),
            (WeaponId::Riotgun, Vec3::new(17.313, -1.219, -10.924)),
            (WeaponId::Electrobolt, Vec3::new(29.249, -1.397, -11.461)),
            (WeaponId::Lasergun, Vec3::new(24.730, 0.381, -13.375)),
            (WeaponId::Instagun, Vec3::new(31.122, -1.849, -9.008)),
        ];
        for (weapon, reference) in expected {
            let actual = rigs[&weapon].projection_source(Vec3::ZERO, [0.0; 3], 0.0);
            assert!(
                (actual - reference).length() < 0.01,
                "{weapon:?}: {actual:?} != {reference:?}"
            );
        }
    }
}
