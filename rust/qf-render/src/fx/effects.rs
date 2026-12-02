//! Beam, hit, and billboard effect data.
//!
//! These small render-state types are produced by [`crate::fx::Fx`] and consumed by
//! [`crate::fx::FxRenderer`].  Their `age`/`life` fields use seconds; positions and radii use
//! world units.  Their public methods are pure interpolation helpers and do not allocate
//! GPU resources.

use qf_math::Vec3;
use qf_sim::combat::WeaponId;

use super::assets::{BeamKind, HitModel, SpriteKind};

/// A world-space beam or tracer segment.
///
/// `from` and `to` are both in world units.  `view_angles` is used only for a local-player
/// first-person beam to derive the hand/weapon projection start.  A positive `life` is
/// required for meaningful [`crate::fx::BeamEffect::alpha`] interpolation.
#[derive(Clone, Copy, Debug)]
pub struct BeamEffect {
    /// Stable effect identifier; zero in an effect about to be inserted is replaced by
    /// [`crate::fx::Fx`] with a non-zero id.
    pub id: u64,
    /// Owning/simulation player index.  It is used to detect held-fire laser beams.
    pub player: usize,
    /// Weapon that produced this beam.
    pub weapon: WeaponId,
    /// Stock shader and geometry kind.
    pub kind: BeamKind,
    /// World-space segment origin.
    pub from: Vec3,
    /// World-space segment destination.
    pub to: Vec3,
    /// First-person `[pitch, yaw, roll]` view angles in degrees.
    pub view_angles: [f32; 3],
    /// RGB linear tint, normally in the `[0, 1]` range.
    pub color: [f32; 3],
    /// Elapsed lifetime in seconds.
    pub age: f32,
    /// Elapsed shader/weapon animation age in seconds.
    pub animation_age: f32,
    /// Total lifetime in seconds.
    pub life: f32,
}

impl BeamEffect {
    /// Returns an interpolated opacity multiplier in `[0, 1]`.
    ///
    /// Laser beams remain full opacity.  Electro and instagun beams fade after half their
    /// lifetime, and instaguns additionally apply a 0.35 factor.  Bullet tracers remain
    /// full opacity.  `age` and `life` are clamped; a non-positive `life` produces no
    /// meaningful result because the implementation divides by it.
    pub fn alpha(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        let fade = match self.kind {
            BeamKind::LaserBeam => 1.0,
            BeamKind::ElectroBeam | BeamKind::InstaBeam => {
                if t < 0.5 {
                    1.0
                } else {
                    (1.0 - (t - 0.5) / 0.5).clamp(0.0, 1.0)
                }
            }
            BeamKind::BulletTracer => 1.0,
        };
        if self.kind == BeamKind::InstaBeam {
            fade * 0.35
        } else {
            fade
        }
    }

    pub(crate) fn visible_segment(&self, visual_from: Vec3) -> Option<(Vec3, Vec3)> {
        if self.kind != BeamKind::BulletTracer {
            return Some((visual_from, self.to));
        }

        let (prestep, min_length, distance_percentage): (f32, f32, f32) = match self.weapon {
            WeaponId::Machinegun => (16.0, 96.0, 0.24),
            WeaponId::Riotgun => (16.0, 200.0, 0.18),
            _ => return Some((self.from, self.to)),
        };
        let segment = self.to - visual_from;
        let total_distance = segment.length();
        if total_distance <= prestep {
            return None;
        }

        let dir = segment * (1.0 / total_distance);
        let half_length = 0.5
            * min_length
                .max(distance_percentage * total_distance)
                .min(total_distance);
        let speed = (total_distance / self.life).max(3000.0);
        let center = prestep + speed * self.age;
        let near = center - half_length;
        let far = center + half_length;
        if near <= prestep || far >= total_distance {
            return None;
        }
        Some((visual_from + dir * near, visual_from + dir * far))
    }

    pub(crate) fn width(&self) -> f32 {
        match self.weapon {
            WeaponId::Machinegun => 6.0,
            WeaponId::Riotgun => 4.0,
            _ => self.kind.width(),
        }
    }

    pub(crate) fn num_planes(&self) -> usize {
        match self.kind {
            BeamKind::ElectroBeam | BeamKind::InstaBeam => 3,
            BeamKind::LaserBeam | BeamKind::BulletTracer => 1,
        }
    }

    pub(crate) fn tile_length(&self, visible_length: f32) -> f32 {
        if self.kind == BeamKind::BulletTracer {
            visible_length.max(1.0)
        } else {
            self.kind.tile_length()
        }
    }
}

/// A transient oriented MD3 impact or explosion effect.
///
/// All positions and scale values are in world units.  `origin` is the impact position,
/// `normal` defines its forward axis, and `roll` is radians.  `age` and `life` are seconds.
#[derive(Clone, Copy, Debug)]
pub struct HitEffect {
    /// Stock impact model asset.
    pub model: HitModel,
    /// World-space impact origin.
    pub origin: Vec3,
    /// Normalized or fallback-normalized effect forward direction.
    pub normal: Vec3,
    /// Roll angle around the forward axis in radians.
    pub roll: f32,
    /// Uniform model scale at age zero.
    pub scale_start: f32,
    /// Uniform model scale at end of life.
    pub scale_end: f32,
    /// RGB tint, normally in the `[0, 1]` range.
    pub color: [f32; 3],
    /// Elapsed lifetime in seconds.
    pub age: f32,
    /// Total lifetime in seconds.
    pub life: f32,
}

impl HitEffect {
    /// Returns the current uniform model scale.
    ///
    /// The result eases quadratically from `scale_start` toward `scale_end` over the
    /// normalized lifetime.  `age` outside `[0, life]` is clamped for interpolation.
    /// Callers should maintain a positive `life`.
    pub fn scale(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        // Quick expansion over the first 20% of lifetime, then steady expansion.
        let ease = 1.0 - (1.0 - t) * (1.0 - t);
        self.scale_start + (self.scale_end - self.scale_start) * ease
    }

    /// Returns an opacity multiplier that remains 1.0 for the first quarter of life,
    /// then fades to zero over the remaining three quarters.
    ///
    /// The normalized age is clamped to `[0, 1]`; a positive `life` is required.
    pub fn alpha(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        if t < 0.25 {
            1.0
        } else {
            (1.0 - (t - 0.25) / 0.75).clamp(0.0, 1.0)
        }
    }
}

/// A world-space camera-facing billboard or ring effect.
///
/// `origin` and `velocity` are world units and world units per second.  `radius_*` are
/// world-unit radii, `rotation` and `spin` are radians and radians per second, and
/// `age`/`life` are seconds.
#[derive(Clone, Copy, Debug)]
pub struct SpriteEffect {
    /// Stock billboard shader kind.
    pub kind: SpriteKind,
    /// Current world-space billboard origin.
    pub origin: Vec3,
    /// World-space velocity in units per second.
    pub velocity: Vec3,
    /// Billboard radius at age zero.
    pub radius_start: f32,
    /// Billboard radius at end of life.
    pub radius_end: f32,
    /// Initial rotation in radians.
    pub rotation: f32,
    /// Rotation speed in radians per second.
    pub spin: f32,
    /// RGB tint, normally in the `[0, 1]` range.
    pub color: [f32; 3],
    /// Maximum tint/opacity multiplier used by the common sprite fade.
    pub alpha_peak: f32,
    /// Elapsed lifetime in seconds.
    pub age: f32,
    /// Total lifetime in seconds.
    pub life: f32,
}

impl SpriteEffect {
    /// Returns a linearly interpolated billboard radius in world units.
    ///
    /// The normalized age is clamped to `[0, 1]`; a positive `life` is required.
    pub fn radius(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        self.radius_start + (self.radius_end - self.radius_start) * t
    }

    /// Returns the current opacity multiplier.
    ///
    /// Rocket explosion and explosion-ring sprites keep `alpha_peak` for their shader
    /// animation, while ordinary billboards linearly fade from `alpha_peak` to zero.
    /// The normalized age is clamped to `[0, 1]`.
    pub fn alpha(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        // `RocketExplosion` and `ExplosionRing` drive their own waveform ramps via shader `age`;
        // keep `alpha_peak` constant for them except a soft tail guard at expiry.
        if matches!(
            self.kind,
            SpriteKind::RocketExplosion | SpriteKind::ExplosionRing
        ) {
            return self.alpha_peak;
        }
        self.alpha_peak * (1.0 - t)
    }

    /// Returns the current rotation angle in radians.
    ///
    /// The result is `rotation + spin * age`.
    pub fn angle(&self) -> f32 {
        self.rotation + self.spin * self.age
    }
}
