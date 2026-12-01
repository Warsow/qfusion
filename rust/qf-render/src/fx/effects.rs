//! Beam, hit, and sprite effect types and methods.

use qf_math::Vec3;
use qf_sim::combat::WeaponId;

use super::assets::{BeamKind, HitModel, SpriteKind};

#[derive(Clone, Copy, Debug)]
pub struct BeamEffect {
    pub id: u64,
    pub player: usize,
    pub weapon: WeaponId,
    pub kind: BeamKind,
    pub from: Vec3,
    pub to: Vec3,
    pub view_angles: [f32; 3],
    pub color: [f32; 3],
    pub age: f32,
    pub animation_age: f32,
    pub life: f32,
}

impl BeamEffect {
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

#[derive(Clone, Copy, Debug)]
pub struct HitEffect {
    pub model: HitModel,
    pub origin: Vec3,
    pub normal: Vec3,
    pub roll: f32,
    pub scale_start: f32,
    pub scale_end: f32,
    pub color: [f32; 3],
    pub age: f32,
    pub life: f32,
}

impl HitEffect {
    pub fn scale(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        // Quick expansion over the first 20% of lifetime, then steady expansion.
        let ease = 1.0 - (1.0 - t) * (1.0 - t);
        self.scale_start + (self.scale_end - self.scale_start) * ease
    }

    pub fn alpha(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        if t < 0.25 {
            1.0
        } else {
            (1.0 - (t - 0.25) / 0.75).clamp(0.0, 1.0)
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct SpriteEffect {
    pub kind: SpriteKind,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub radius_start: f32,
    pub radius_end: f32,
    pub rotation: f32,
    pub spin: f32,
    pub color: [f32; 3],
    pub alpha_peak: f32,
    pub age: f32,
    pub life: f32,
}

impl SpriteEffect {
    pub fn radius(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        self.radius_start + (self.radius_end - self.radius_start) * t
    }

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

    pub fn angle(&self) -> f32 {
        self.rotation + self.spin * self.age
    }
}
