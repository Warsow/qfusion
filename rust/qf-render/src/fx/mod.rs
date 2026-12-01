//! 3D weapon visual state: transient beams, impact models, and billboard sprites.

pub mod assets;
pub mod render;
pub use assets::*;
pub use render::FxRenderer;

use qf_math::Vec3;
use qf_sim::combat::{Projectile, WeaponEvent, WeaponId};
use std::collections::{HashMap, HashSet};

use crate::DynamicLight;

const MAX_BEAMS: usize = 256;
const MAX_HITS: usize = 256;
const MAX_SPRITES: usize = 512;
const LASER_BEAM_LIFE: f32 = 0.065;
const TRAIL_STEP_ROCKET: f32 = 22.0;
const TRAIL_STEP_GRENADE: f32 = 26.0;
const GOLDEN_ANGLE: f32 = 2.399_963_1;
const EXPLOSION_LIGHT_COLOR: [f32; 3] = [1.0, 0.75, 0.4];
const EXPLOSION_LIGHT_SECONDS: f32 = 0.6;
const EXPLOSION_LIGHT_MIN_RADIUS: f32 = 160.0;
pub const EXPLOSION_LIGHT_RADIUS: f32 = 400.0;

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

#[derive(Clone, Copy, Debug)]
struct FlashLight {
    origin: Vec3,
    radius: f32,
    color: [f32; 3],
    age: f32,
    life: f32,
}

/// Short-lived render-only lights with a linear intensity fade.
#[derive(Debug, Default)]
pub struct EffectLights {
    flashes: Vec<FlashLight>,
}

impl EffectLights {
    pub fn explosion(&mut self, origin: Vec3, radius: f32) {
        self.flashes.push(FlashLight {
            origin,
            radius: radius.max(EXPLOSION_LIGHT_MIN_RADIUS),
            color: EXPLOSION_LIGHT_COLOR,
            age: 0.0,
            life: EXPLOSION_LIGHT_SECONDS,
        });
    }

    pub fn advance(&mut self, dt: f32) {
        for flash in &mut self.flashes {
            flash.age += dt;
        }
        self.flashes.retain(|flash| flash.age < flash.life);
    }

    pub fn lights(&self) -> Vec<DynamicLight> {
        self.flashes
            .iter()
            .map(|flash| DynamicLight {
                origin: flash.origin,
                radius: flash.radius,
                color: flash.color,
                intensity: (1.0 - flash.age / flash.life).clamp(0.0, 1.0),
            })
            .collect()
    }
}

#[derive(Default)]
pub struct Fx {
    pub beams: Vec<BeamEffect>,
    pub hits: Vec<HitEffect>,
    pub sprites: Vec<SpriteEffect>,
    trail_heads: HashMap<u32, Vec3>,
    last_fire_directions: HashMap<usize, Vec3>,
    serial: u32,
    next_beam_id: u64,
    effect_lights: EffectLights,
}

impl Fx {
    fn next_angle(&mut self) -> f32 {
        self.serial = self.serial.wrapping_add(1);
        (self.serial as f32 * GOLDEN_ANGLE).rem_euclid(std::f32::consts::TAU)
    }

    fn push_beam(&mut self, mut beam: BeamEffect) {
        if beam.kind == BeamKind::LaserBeam {
            if let Some(existing) = self.beams.iter_mut().find(|existing| {
                existing.kind == BeamKind::LaserBeam && existing.player == beam.player
            }) {
                beam.id = existing.id;
                beam.animation_age = existing.animation_age;
                *existing = beam;
                return;
            }
        }
        if beam.id == 0 {
            self.next_beam_id = self.next_beam_id.wrapping_add(1).max(1);
            beam.id = self.next_beam_id;
        }
        if self.beams.len() >= MAX_BEAMS {
            self.beams.remove(0);
        }
        self.beams.push(beam);
    }

    pub fn has_laser_beam(&self, player: usize) -> bool {
        self.beams
            .iter()
            .any(|beam| beam.kind == BeamKind::LaserBeam && beam.player == player)
    }

    /// Updates the local LG pose. `keep_alive` refreshes its lifetime only while fire is held.
    pub fn track_laser_beam(
        &mut self,
        player: usize,
        from: Vec3,
        to: Vec3,
        view_angles: [f32; 3],
        keep_alive: bool,
    ) -> bool {
        if let Some(beam) = self
            .beams
            .iter_mut()
            .find(|beam| beam.kind == BeamKind::LaserBeam && beam.player == player)
        {
            beam.from = from;
            beam.to = to;
            beam.view_angles = view_angles;
            if keep_alive {
                beam.age = 0.0;
                beam.life = LASER_BEAM_LIFE;
            }
            return true;
        }
        if !keep_alive {
            return false;
        }
        self.push_beam(BeamEffect {
            id: 0,
            player,
            weapon: WeaponId::Lasergun,
            kind: BeamKind::LaserBeam,
            from,
            to,
            view_angles,
            color: [1.0; 3],
            age: 0.0,
            animation_age: 0.0,
            life: LASER_BEAM_LIFE,
        });
        true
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
        self.effect_lights.advance(dt);
        for b in &mut self.beams {
            b.age += dt;
            b.animation_age += dt;
        }
        for h in &mut self.hits {
            h.age += dt;
        }
        for s in &mut self.sprites {
            s.age += dt;
            s.origin += s.velocity * dt;
        }
        for event in events {
            match *event {
                WeaponEvent::Fired {
                    player, direction, ..
                } => {
                    self.last_fire_directions.insert(player, direction);
                }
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

        self.beams.retain(|b| b.age < b.life);
        self.hits.retain(|h| h.age < h.life);
        self.sprites.retain(|s| s.age < s.life);

        self.update_trails(projectiles);
    }

    /// Spawns large explosion fireballs and shockwave rings (e.g. Bomb site detonations).
    pub fn add_explosions(&mut self, origins: &[Vec3]) {
        for &origin in origins {
            self.effect_lights.explosion(origin, EXPLOSION_LIGHT_RADIUS);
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

    pub fn dynamic_lights(&self) -> Vec<DynamicLight> {
        self.effect_lights.lights()
    }

    fn spawn_tracer(&mut self, player: usize, weapon: WeaponId, from: Vec3, to: Vec3) {
        let (kind, color, life) = match weapon {
            WeaponId::Lasergun => (BeamKind::LaserBeam, [1.0; 3], LASER_BEAM_LIFE),
            WeaponId::Electrobolt => (BeamKind::ElectroBeam, [1.0; 3], 0.40),
            WeaponId::Instagun => (BeamKind::InstaBeam, [1.0, 0.0, 0.4], 0.40),
            WeaponId::Machinegun => (BeamKind::BulletTracer, [1.0; 3], 0.20),
            WeaponId::Riotgun => (BeamKind::BulletTracer, [1.0; 3], 0.125),
            _ => return,
        };
        let direction = self
            .last_fire_directions
            .get(&player)
            .copied()
            .unwrap_or((to - from).normalized_or(Vec3::X));
        let view_angles = Self::direction_to_view_angles(direction);
        self.push_beam(BeamEffect {
            id: 0,
            player,
            weapon,
            kind,
            from,
            to,
            view_angles,
            color,
            age: 0.0,
            animation_age: 0.0,
            life,
        });
    }

    fn direction_to_view_angles(direction: Vec3) -> [f32; 3] {
        let direction = direction.normalized_or(Vec3::X);
        [
            direction.z.atan2(direction.length_xy()).to_degrees(),
            direction.y.atan2(direction.x).to_degrees(),
            0.0,
        ]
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
    fn explosion_light_fades_and_expires() {
        let mut lights = EffectLights::default();
        lights.explosion(Vec3::new(1.0, 2.0, 3.0), 100.0);

        let initial = lights.lights();
        assert_eq!(initial[0].origin, Vec3::new(1.0, 2.0, 3.0));
        assert_eq!(initial[0].radius, EXPLOSION_LIGHT_MIN_RADIUS);
        assert_eq!(initial[0].intensity, 1.0);

        lights.advance(EXPLOSION_LIGHT_SECONDS * 0.5);
        assert!((lights.lights()[0].intensity - 0.5).abs() < 1e-4);

        lights.advance(EXPLOSION_LIGHT_SECONDS);
        assert!(lights.lights().is_empty());
    }

    #[test]
    fn explosion_effects_include_render_only_light() {
        let mut fx = Fx::default();
        fx.add_explosions(&[Vec3::ZERO]);
        assert_eq!(fx.dynamic_lights().len(), 1);

        fx.update(EXPLOSION_LIGHT_SECONDS, &[], &[]);
        assert!(fx.dynamic_lights().is_empty());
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
        let id = fx.beams[0].id;
        fx.beams[0].animation_age = 0.2;
        fx.update(
            0.01,
            &[WeaponEvent::Tracer {
                player: 0,
                weapon: WeaponId::Lasergun,
                from: Vec3::ZERO,
                to: Vec3::X * 300.0,
            }],
            &[],
        );
        assert_eq!(fx.beams[0].id, id);
        assert!(
            fx.beams[0].animation_age >= 0.2,
            "smooth refire must not reset the hand animation phase"
        );
    }

    #[test]
    fn tracked_lasergun_updates_in_place_every_frame() {
        let mut fx = Fx::default();
        assert!(fx.track_laser_beam(2, Vec3::ZERO, Vec3::X * 100.0, [0.0; 3], true));
        assert!(fx.track_laser_beam(
            2,
            Vec3::Y,
            Vec3::Y + Vec3::X * 200.0,
            [0.0, 10.0, 0.0],
            true
        ));

        assert_eq!(fx.beams.len(), 1);
        assert_eq!(fx.beams[0].from, Vec3::Y);
        assert_eq!(fx.beams[0].to, Vec3::Y + Vec3::X * 200.0);
        assert_eq!(fx.beams[0].age, 0.0);

        fx.update(0.01, &[], &[]);
        assert!(fx.track_laser_beam(
            2,
            Vec3::Z,
            Vec3::Z + Vec3::X * 250.0,
            [0.0, 20.0, 0.0],
            false
        ));
        assert_eq!(fx.beams[0].to, Vec3::Z + Vec3::X * 250.0);
        assert!(
            fx.beams[0].age > 0.0,
            "release tracking must not restart the linger timer"
        );

        fx.update(1.0, &[], &[]);
        assert!(fx.beams.is_empty());
        assert!(!fx.track_laser_beam(2, Vec3::Z, Vec3::Z + Vec3::X * 300.0, [0.0; 3], false));
        assert!(fx.track_laser_beam(2, Vec3::Z, Vec3::Z + Vec3::X * 300.0, [0.0; 3], true));
        assert_eq!(fx.beams.len(), 1, "held fire recreates a stale-free beam");
    }

    #[test]
    fn transient_beam_remembers_the_fired_view_instead_of_later_camera_motion() {
        let mut fx = Fx::default();
        fx.update(
            0.0,
            &[
                WeaponEvent::Fired {
                    player: 0,
                    weapon: WeaponId::Electrobolt,
                    origin: Vec3::ZERO,
                    direction: Vec3::new(0.0, 1.0, 0.0),
                },
                WeaponEvent::Tracer {
                    player: 0,
                    weapon: WeaponId::Electrobolt,
                    from: Vec3::ZERO,
                    to: Vec3::Y * 500.0,
                },
            ],
            &[],
        );

        assert_eq!(fx.beams[0].view_angles, [0.0, 90.0, 0.0]);
        let frozen_from = fx.beams[0].from;
        fx.update(0.02, &[], &[]);
        assert_eq!(fx.beams[0].from, frozen_from);
        assert_eq!(fx.beams[0].view_angles, [0.0, 90.0, 0.0]);
    }

    #[test]
    fn bullet_tracers_are_moving_segments_not_full_rays() {
        let mut fx = Fx::default();
        fx.update(
            0.0,
            &[WeaponEvent::Tracer {
                player: 0,
                weapon: WeaponId::Machinegun,
                from: Vec3::ZERO,
                to: Vec3::new(1000.0, 0.0, 0.0),
            }],
            &[],
        );
        let beam = fx.beams[0];

        assert!(beam.visible_segment(beam.from).is_none());
        let mut advanced = beam;
        advanced.age = 0.03;
        let visual_muzzle = advanced.from + Vec3::Y * 10.0;
        let (from, to) = advanced.visible_segment(visual_muzzle).unwrap();
        assert!(from.x > 0.0);
        assert!(from.y > 0.0 && from.y < visual_muzzle.y);
        assert!(
            (to - from)
                .normalized_or(Vec3::ZERO)
                .cross((advanced.to - visual_muzzle).normalized_or(Vec3::ZERO))
                .length()
                < 1e-5
        );
        assert!(to.x < 1000.0);
        assert!((to - from).length() < 300.0);
    }

    #[test]
    fn beam_dimensions_match_qfusion_defaults() {
        let mut fx = Fx::default();
        for weapon in [
            WeaponId::Lasergun,
            WeaponId::Electrobolt,
            WeaponId::Instagun,
        ] {
            fx.update(
                0.0,
                &[WeaponEvent::Tracer {
                    player: 0,
                    weapon,
                    from: Vec3::ZERO,
                    to: Vec3::X * 500.0,
                }],
                &[],
            );
            let beam = *fx.beams.last().unwrap();
            let expected = match weapon {
                WeaponId::Lasergun => (12.0, 1),
                WeaponId::Electrobolt => (32.0, 3),
                WeaponId::Instagun => (48.0, 3),
                _ => unreachable!(),
            };
            assert_eq!((beam.width(), beam.num_planes()), expected);
        }
    }
}
