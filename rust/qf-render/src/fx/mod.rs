//! 3D weapon visual state: transient beams, impact models, and billboard sprites.

pub mod assets;
pub mod render;
pub use assets::*;
pub use render::FxRenderer;

use qf_math::Vec3;
use qf_sim::combat::{Projectile, WeaponEvent, WeaponId};
use std::collections::{HashMap, HashSet};

const MAX_BEAMS: usize = 256;
const MAX_HITS: usize = 256;
const MAX_SPRITES: usize = 512;
const TRAIL_STEP_ROCKET: f32 = 22.0;
const TRAIL_STEP_GRENADE: f32 = 26.0;
const GOLDEN_ANGLE: f32 = 2.399_963_1;

#[derive(Clone, Copy, Debug)]
pub struct BeamEffect {
    pub player: usize,
    pub kind: BeamKind,
    pub from: Vec3,
    pub to: Vec3,
    pub color: [f32; 3],
    pub age: f32,
    pub life: f32,
}

impl BeamEffect {
    pub fn alpha(&self) -> f32 {
        let t = (self.age / self.life).clamp(0.0, 1.0);
        let fade = match self.kind {
            BeamKind::LaserBeam => 1.0 - t * 0.25,
            BeamKind::ElectroBeam | BeamKind::InstaBeam => {
                if t < 0.35 {
                    1.0
                } else {
                    (1.0 - (t - 0.35) / 0.65).clamp(0.0, 1.0)
                }
            }
            BeamKind::BulletTracer => 1.0 - t,
        };
        if self.kind == BeamKind::InstaBeam {
            fade * 0.55
        } else {
            fade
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

#[derive(Default)]
pub struct Fx {
    pub beams: Vec<BeamEffect>,
    pub hits: Vec<HitEffect>,
    pub sprites: Vec<SpriteEffect>,
    trail_heads: HashMap<u32, Vec3>,
    serial: u32,
}

impl Fx {
    fn next_angle(&mut self) -> f32 {
        self.serial = self.serial.wrapping_add(1);
        (self.serial as f32 * GOLDEN_ANGLE).rem_euclid(std::f32::consts::TAU)
    }

    fn push_beam(&mut self, beam: BeamEffect) {
        if beam.kind == BeamKind::LaserBeam {
            self.beams
                .retain(|b| !(b.kind == BeamKind::LaserBeam && b.player == beam.player));
        }
        if self.beams.len() >= MAX_BEAMS {
            self.beams.remove(0);
        }
        self.beams.push(beam);
    }

    fn push_hit(&mut self, hit: HitEffect) {
        if self.hits.len() >= MAX_HITS {
            self.hits.remove(0);
        }
        self.hits.push(hit);
    }

    fn push_sprite(&mut self, sprite: SpriteEffect) {
        if self.sprites.len() >= MAX_SPRITES {
            self.sprites.remove(0);
        }
        self.sprites.push(sprite);
    }

    /// Ages active effects by `dt` seconds, spawns effects for `events`, and emits trail
    /// sprites behind flying projectiles.
    pub fn update(&mut self, dt: f32, events: &[WeaponEvent], projectiles: &[Projectile]) {
        for b in &mut self.beams {
            b.age += dt;
        }
        for h in &mut self.hits {
            h.age += dt;
        }
        for s in &mut self.sprites {
            s.age += dt;
            s.origin += s.velocity * dt;
        }
        self.beams.retain(|b| b.age < b.life);
        self.hits.retain(|h| h.age < h.life);
        self.sprites.retain(|s| s.age < s.life);

        for event in events {
            match *event {
                WeaponEvent::Tracer {
                    player,
                    weapon,
                    from,
                    to,
                } => self.spawn_tracer(player, weapon, from, to),
                WeaponEvent::Impact {
                    weapon,
                    origin,
                    normal,
                    ..
                }
                | WeaponEvent::EnemyImpact {
                    weapon,
                    origin,
                    normal,
                    ..
                } => self.spawn_impact(weapon, origin, normal),
                _ => {}
            }
        }

        self.update_trails(projectiles);
    }

    /// Spawns large explosion fireballs and shockwave rings (e.g. Bomb site detonations).
    pub fn add_explosions(&mut self, origins: &[Vec3]) {
        for &origin in origins {
            let rot = self.next_angle();
            self.push_sprite(SpriteEffect {
                kind: SpriteKind::RocketExplosion,
                origin: origin + Vec3::Z * 16.0,
                velocity: Vec3::ZERO,
                radius_start: 84.0,
                radius_end: 108.0,
                rotation: rot,
                spin: 0.4,
                color: [1.0, 1.0, 1.0],
                alpha_peak: 1.0,
                age: 0.0,
                life: 1.0,
            });
            self.push_sprite(SpriteEffect {
                kind: SpriteKind::ExplosionRing,
                origin: origin + Vec3::Z * 12.0,
                velocity: Vec3::ZERO,
                radius_start: 64.0,
                radius_end: 120.0,
                rotation: rot,
                spin: 0.0,
                color: [1.0, 0.85, 0.5],
                alpha_peak: 1.0,
                age: 0.0,
                life: 0.25,
            });
        }
    }

    fn spawn_tracer(&mut self, player: usize, weapon: WeaponId, from: Vec3, to: Vec3) {
        let (kind, color, life) = match weapon {
            WeaponId::Lasergun => (BeamKind::LaserBeam, [1.0, 0.9, 0.4], 0.065),
            WeaponId::Electrobolt => (BeamKind::ElectroBeam, [0.75, 0.9, 1.0], 0.50),
            WeaponId::Instagun => (BeamKind::InstaBeam, [1.0, 0.15, 0.55], 0.50),
            WeaponId::Machinegun => (BeamKind::BulletTracer, [1.0, 0.85, 0.4], 0.08),
            WeaponId::Riotgun => (BeamKind::BulletTracer, [1.0, 0.8, 0.35], 0.07),
            _ => return,
        };
        self.push_beam(BeamEffect {
            player,
            kind,
            from,
            to,
            color,
            age: 0.0,
            life,
        });
    }

    fn spawn_impact(&mut self, weapon: WeaponId, origin: Vec3, normal: Vec3) {
        let normal = normal.normalized_or(Vec3::Z);
        let roll = self.next_angle();
        match weapon {
            WeaponId::Machinegun | WeaponId::Riotgun => {
                let scale = if weapon == WeaponId::Machinegun {
                    0.55
                } else {
                    0.45
                };
                self.push_hit(HitEffect {
                    model: HitModel::Bullet,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: scale * 0.6,
                    scale_end: scale,
                    color: [1.0, 0.9, 0.6],
                    age: 0.0,
                    life: 0.12,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::SmokePuff,
                    origin: origin + normal * 4.0,
                    velocity: normal * 18.0 + Vec3::Z * 10.0,
                    radius_start: 4.0,
                    radius_end: 11.0,
                    rotation: roll,
                    spin: 1.2,
                    color: [0.75, 0.75, 0.75],
                    alpha_peak: 0.45,
                    age: 0.0,
                    life: 0.32,
                });
            }
            WeaponId::Gunblade => {
                self.push_hit(HitEffect {
                    model: HitModel::GunbladeBlast,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: 0.6,
                    scale_end: 1.5,
                    color: [1.0, 0.85, 0.35],
                    age: 0.0,
                    life: 0.28,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::ExplosionRing,
                    origin: origin + normal * 8.0,
                    velocity: Vec3::ZERO,
                    radius_start: 14.0,
                    radius_end: 30.0,
                    rotation: roll,
                    spin: 0.0,
                    color: [1.0, 0.85, 0.35],
                    alpha_peak: 0.9,
                    age: 0.0,
                    life: 0.25,
                });
            }
            WeaponId::Plasmagun => {
                self.push_hit(HitEffect {
                    model: HitModel::Plasma,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: 0.5,
                    scale_end: 2.2,
                    color: [0.4, 1.0, 0.55],
                    age: 0.0,
                    life: 0.30,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::Flare,
                    origin: origin + normal * 6.0,
                    velocity: Vec3::ZERO,
                    radius_start: 22.0,
                    radius_end: 8.0,
                    rotation: 0.0,
                    spin: 0.0,
                    color: [0.3, 1.0, 0.5],
                    alpha_peak: 0.85,
                    age: 0.0,
                    life: 0.18,
                });
            }
            WeaponId::Lasergun => {
                self.push_hit(HitEffect {
                    model: HitModel::Lasergun,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: 0.75,
                    scale_end: 1.15,
                    color: [1.0, 0.85, 0.4],
                    age: 0.0,
                    life: 0.09,
                });
            }
            WeaponId::Electrobolt => {
                self.push_hit(HitEffect {
                    model: HitModel::Electrobolt,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: 0.85,
                    scale_end: 1.15,
                    color: [0.65, 0.88, 1.0],
                    age: 0.0,
                    life: 0.50,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::Flare,
                    origin: origin + normal * 6.0,
                    velocity: Vec3::ZERO,
                    radius_start: 28.0,
                    radius_end: 10.0,
                    rotation: 0.0,
                    spin: 0.0,
                    color: [0.6, 0.85, 1.0],
                    alpha_peak: 0.9,
                    age: 0.0,
                    life: 0.25,
                });
            }
            WeaponId::Instagun => {
                self.push_hit(HitEffect {
                    model: HitModel::Instagun,
                    origin: origin + normal * 0.5,
                    normal,
                    roll,
                    scale_start: 0.85,
                    scale_end: 1.15,
                    color: [1.0, 0.15, 0.55],
                    age: 0.0,
                    life: 0.50,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::Flare,
                    origin: origin + normal * 6.0,
                    velocity: Vec3::ZERO,
                    radius_start: 28.0,
                    radius_end: 10.0,
                    rotation: 0.0,
                    spin: 0.0,
                    color: [1.0, 0.2, 0.6],
                    alpha_peak: 0.9,
                    age: 0.0,
                    life: 0.25,
                });
            }
            WeaponId::GrenadeLauncher | WeaponId::RocketLauncher => {
                let radius = if weapon == WeaponId::RocketLauncher {
                    54.0
                } else {
                    48.0
                };
                let center = origin + normal * 14.0;
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::RocketExplosion,
                    origin: center,
                    velocity: normal * 8.0,
                    radius_start: radius * 0.85,
                    radius_end: radius * 1.15,
                    rotation: roll,
                    spin: 0.5,
                    color: [1.0, 1.0, 1.0],
                    alpha_peak: 1.0,
                    age: 0.0,
                    life: 1.0,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::ExplosionRing,
                    origin: center,
                    velocity: Vec3::ZERO,
                    radius_start: radius * 0.7,
                    radius_end: radius * 1.25,
                    rotation: roll,
                    spin: 0.0,
                    color: [1.0, 0.85, 0.5],
                    alpha_peak: 1.0,
                    age: 0.0,
                    life: 0.25,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::SmokePuff,
                    origin: center,
                    velocity: normal * 20.0 + Vec3::Z * 18.0,
                    radius_start: 18.0,
                    radius_end: 42.0,
                    rotation: roll + 1.0,
                    spin: 0.8,
                    color: [0.45, 0.42, 0.4],
                    alpha_peak: 0.5,
                    age: 0.0,
                    life: 0.65,
                });
            }
            WeaponId::Shockwave => {
                let center = origin + normal * 14.0;
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::RocketExplosion,
                    origin: center,
                    velocity: Vec3::ZERO,
                    radius_start: 44.0,
                    radius_end: 62.0,
                    rotation: roll,
                    spin: 0.8,
                    color: [0.35, 0.75, 1.0],
                    alpha_peak: 1.0,
                    age: 0.0,
                    life: 1.0,
                });
                self.push_sprite(SpriteEffect {
                    kind: SpriteKind::BeamRing,
                    origin: center,
                    velocity: Vec3::ZERO,
                    radius_start: 20.0,
                    radius_end: 74.0,
                    rotation: roll,
                    spin: 3.0,
                    color: [0.45, 0.85, 1.0],
                    alpha_peak: 1.0,
                    age: 0.0,
                    life: 0.35,
                });
            }
        }
    }

    fn update_trails(&mut self, projectiles: &[Projectile]) {
        let live: HashSet<u32> = projectiles.iter().map(|p| p.id).collect();
        self.trail_heads.retain(|id, _| live.contains(id));

        for p in projectiles {
            let step = match p.weapon {
                WeaponId::RocketLauncher => TRAIL_STEP_ROCKET,
                WeaponId::GrenadeLauncher => TRAIL_STEP_GRENADE,
                _ => continue,
            };
            // Wait briefly so trail puffs do not spawn directly in front of the player's eyes.
            if p.age_ms < 48 {
                self.trail_heads.entry(p.id).or_insert(p.origin);
                continue;
            }
            let prev = *self.trail_heads.entry(p.id).or_insert(p.origin);
            let delta = p.origin - prev;
            let dist = delta.length();
            if dist < step {
                continue;
            }
            let dir = delta * (1.0 / dist);
            let steps = ((dist / step) as usize).min(6);
            let mut cursor = prev;
            for _ in 0..steps {
                cursor += dir * step;
                let rot = self.next_angle();
                match p.weapon {
                    WeaponId::RocketLauncher => {
                        let tail = cursor - dir * 18.0;
                        self.push_sprite(SpriteEffect {
                            kind: SpriteKind::RocketFire,
                            origin: tail,
                            velocity: Vec3::ZERO,
                            radius_start: 7.0,
                            radius_end: 13.0,
                            rotation: rot,
                            spin: 2.0,
                            color: [1.0, 0.75, 0.35],
                            alpha_peak: 0.75,
                            age: 0.0,
                            life: 0.16,
                        });
                        self.push_sprite(SpriteEffect {
                            kind: SpriteKind::RocketSmoke,
                            origin: tail,
                            velocity: Vec3::Z * 8.0,
                            radius_start: 6.0,
                            radius_end: 18.0,
                            rotation: rot + 1.5,
                            spin: 0.9,
                            color: [0.7, 0.7, 0.7],
                            alpha_peak: 0.4,
                            age: 0.0,
                            life: 0.50,
                        });
                    }
                    WeaponId::GrenadeLauncher => {
                        self.push_sprite(SpriteEffect {
                            kind: SpriteKind::GrenadeSmoke,
                            origin: cursor,
                            velocity: Vec3::Z * 6.0,
                            radius_start: 5.0,
                            radius_end: 13.0,
                            rotation: rot,
                            spin: 1.0,
                            color: [0.75, 0.8, 0.9],
                            alpha_peak: 0.38,
                            age: 0.0,
                            life: 0.42,
                        });
                    }
                    _ => {}
                }
            }
            self.trail_heads.insert(p.id, cursor);
        }
    }
}

/// Model-to-world transform mapping local `+X` to `forward`, rolled around `+X` by `roll_rad`
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn effects_spawn_and_expire() {
        let mut fx = Fx::default();
        fx.update(
            0.0,
            &[
                WeaponEvent::Tracer {
                    player: 0,
                    weapon: WeaponId::Electrobolt,
                    from: Vec3::ZERO,
                    to: Vec3::new(500.0, 0.0, 0.0),
                },
                WeaponEvent::Impact {
                    weapon: WeaponId::RocketLauncher,
                    origin: Vec3::new(200.0, 0.0, 0.0),
                    normal: -Vec3::X,
                    victim: None,
                },
                WeaponEvent::Impact {
                    weapon: WeaponId::Plasmagun,
                    origin: Vec3::new(100.0, 0.0, 0.0),
                    normal: Vec3::Z,
                    victim: None,
                },
            ],
            &[],
        );
        assert_eq!(fx.beams.len(), 1);
        assert_eq!(fx.hits.len(), 1);
        assert!(fx.sprites.len() >= 3);
        fx.update(2.0, &[], &[]);
        assert!(fx.beams.is_empty());
        assert!(fx.hits.is_empty());
        assert!(fx.sprites.is_empty());
    }

    #[test]
    fn enemy_impacts_spawn_normal_hit_effects() {
        let mut fx = Fx::default();
        fx.update(
            0.0,
            &[WeaponEvent::EnemyImpact {
                weapon: WeaponId::Electrobolt,
                origin: Vec3::new(100.0, 0.0, 40.0),
                normal: -Vec3::X,
                victim: 7,
            }],
            &[],
        );
        assert_eq!(fx.hits.len(), 1);
        assert!(!fx.sprites.is_empty());
    }

    #[test]
    fn lasergun_replaces_previous_beam_for_same_player() {
        let mut fx = Fx::default();
        for x in [100.0, 200.0] {
            fx.update(
                0.01,
                &[WeaponEvent::Tracer {
                    player: 0,
                    weapon: WeaponId::Lasergun,
                    from: Vec3::ZERO,
                    to: Vec3::new(x, 0.0, 0.0),
                }],
                &[],
            );
        }
        assert_eq!(fx.beams.len(), 1);
        assert_eq!(fx.beams[0].to, Vec3::new(200.0, 0.0, 0.0));
    }
}
