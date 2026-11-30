//! 3D weapon visual state: projectile asset mapping, transient beams, impact models, and
//! billboard explosion/trail sprites. Pure CPU state (no GPU types); `fx_render` uploads and
//! draws it in the 3D world pass.

pub mod assets;
pub mod render;
#[allow(unused_imports)]
pub use assets::*;
pub use render::FxRenderer;

use std::collections::{HashMap, HashSet};

use qf_content::assets::paths::{models, shaders};
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::{Projectile, WeaponEvent, WeaponId};

const MAX_BEAMS: usize = 256;
const MAX_HITS: usize = 256;
const MAX_SPRITES: usize = 512;
const TRAIL_STEP_ROCKET: f32 = 22.0;
const TRAIL_STEP_GRENADE: f32 = 26.0;
const GOLDEN_ANGLE: f32 = 2.399_963_1;

/// Stock projectile `.md3` assets (`source/common/facilities/gs_qrespath.h`).
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum ProjectileModel {
    Gunblade,
    Grenade,
    Rocket,
    Plasma,
    Shockwave,
}

impl ProjectileModel {
    pub const ALL: [Self; 5] = [
        Self::Gunblade,
        Self::Grenade,
        Self::Rocket,
        Self::Plasma,
        Self::Shockwave,
    ];

    pub const fn index(self) -> usize {
        self as usize
    }

    pub const fn path(self) -> &'static str {
        match self {
            Self::Gunblade => models::PROJECTILE_GUNBLADE,
            Self::Grenade => models::PROJECTILE_GRENADE,
            Self::Rocket => models::PROJECTILE_ROCKET,
            Self::Plasma => models::PROJECTILE_PLASMA,
            Self::Shockwave => models::PROJECTILE_SHOCKWAVE,
        }
    }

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
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum HitModel {
    Bullet,
    GunbladeBlast,
    Plasma,
    Lasergun,
    Electrobolt,
    Instagun,
}

impl HitModel {
    pub const ALL: [Self; 6] = [
        Self::Bullet,
        Self::GunbladeBlast,
        Self::Plasma,
        Self::Lasergun,
        Self::Electrobolt,
        Self::Instagun,
    ];

    pub const fn index(self) -> usize {
        self as usize
    }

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
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum SpriteKind {
    RocketExplosion,
    ExplosionRing,
    SmokePuff,
    RocketSmoke,
    RocketFire,
    GrenadeSmoke,
    Flare,
    BeamRing,
}

impl SpriteKind {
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

    pub const fn index(self) -> usize {
        self as usize
    }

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

    pub const fn clamp_anim(self) -> bool {
        matches!(self, Self::RocketExplosion)
    }
}

/// Stock 3D beam / tracer shaders (`scripts/polybeams.shader`).
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum BeamKind {
    BulletTracer,
    LaserBeam,
    ElectroBeam,
    InstaBeam,
}

impl BeamKind {
    pub const ALL: [Self; 4] = [
        Self::BulletTracer,
        Self::LaserBeam,
        Self::ElectroBeam,
        Self::InstaBeam,
    ];

    pub const fn index(self) -> usize {
        self as usize
    }

    pub const fn shader(self) -> &'static str {
        match self {
            Self::BulletTracer => shaders::BULLET_TRACER,
            Self::LaserBeam => shaders::LASER_BEAM,
            Self::ElectroBeam => shaders::ELECTRO_BEAM,
            Self::InstaBeam => shaders::INSTA_BEAM,
        }
    }

    pub const fn width(self) -> f32 {
        match self {
            Self::BulletTracer => 2.0,
            Self::LaserBeam => 6.0,
            Self::ElectroBeam => 12.0,
            Self::InstaBeam => 9.0,
        }
    }

    pub const fn tile_length(self) -> f32 {
        match self {
            Self::BulletTracer | Self::LaserBeam => 96.0,
            Self::ElectroBeam | Self::InstaBeam => 128.0,
        }
    }
}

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
/// and uniformly scaled by `scale`.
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

/// Offsets first-person beams from the exact camera eye to the lower-right weapon muzzle so
/// beams converge cleanly toward the crosshair instead of filling the near plane.
pub fn beam_start(from: Vec3, to: Vec3, eye: Vec3, view_angles: [f32; 3]) -> Vec3 {
    if (from - eye).length_squared() > 9.0 {
        return from;
    }
    let cam = ViewAngles::from_array(view_angles).to_vectors();
    let muzzle = eye + cam.forward * 28.0 + cam.right * 7.0 - cam.up * 7.0;
    let dist = (to - eye).length();
    if dist <= 36.0 {
        from
    } else if dist < 80.0 {
        from.lerp(muzzle, (dist - 36.0) / 44.0)
    } else {
        muzzle
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn oriented_matrix_along_x_is_identity_rotation() {
        let m = oriented_matrix(Vec3::new(10.0, 20.0, 30.0), Vec3::X, 0.0, 2.0);
        let nose = m.transform_point(Vec3::new(3.0, 0.0, 0.0));
        assert!((nose.x - 16.0).abs() < 1e-5);
        assert!((nose.y - 20.0).abs() < 1e-5);
        assert!((nose.z - 30.0).abs() < 1e-5);

        let up_mat = oriented_matrix(Vec3::ZERO, Vec3::Z, 0.0, 1.0);
        let tip = up_mat.transform_point(Vec3::X);
        assert!((tip.z - 1.0).abs() < 1e-5 && tip.x.abs() < 1e-5 && tip.y.abs() < 1e-5);
    }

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
        rocket.origin = Vec3::new(16.0, 0.0, 0.0);
        rocket.age_ms = 200;
        assert!(projectile_visible(&rocket, Vec3::ZERO));
    }

    #[test]
    fn stock_projectile_hit_sprite_and_beam_assets_resolve() {
        use qf_content::image::load_image;
        use qf_content::md3;
        use qf_content::shader::{MapSource, ShaderLib};
        use qf_content::vfs::Vfs;
        use std::path::PathBuf;

        let dir: PathBuf = std::env::var("QF_BASEWSW")
            .or_else(|_| std::env::var("WARSOW_BASEWSW"))
            .unwrap_or_else(|_| r"C:\Program Files (x86)\Warsow 2.1\basewsw".into())
            .into();
        if !dir.is_dir() {
            eprintln!("skipped: {} not found", dir.display());
            return;
        }
        let mut vfs = Vfs::new();
        vfs.mount_pk3_dir(&dir).unwrap();
        let mut shaders = ShaderLib::new();
        shaders.load_vfs(&vfs);

        let check_shader = |raw: &str| {
            let normalized = raw.replace('\\', "/");
            let name = crate::model::strip_extension(&normalized);
            match shaders.get(name) {
                Some(s) => {
                    assert!(!s.stages.is_empty(), "shader `{name}` has no stages");
                    for st in &s.stages {
                        match &st.map {
                            MapSource::Image(img) => {
                                load_image(&vfs, img)
                                    .unwrap_or_else(|e| panic!("shader `{name}` -> `{img}`: {e}"));
                            }
                            MapSource::Anim { frames, .. } => {
                                assert!(!frames.is_empty(), "anim `{name}` empty");
                                for img in frames {
                                    load_image(&vfs, img).unwrap_or_else(|e| {
                                        panic!("shader `{name}` frame `{img}`: {e}")
                                    });
                                }
                            }
                            _ => {}
                        }
                    }
                }
                None => {
                    load_image(&vfs, name)
                        .unwrap_or_else(|e| panic!("unscripted `{name}` image missing: {e}"));
                }
            }
        };

        for pm in ProjectileModel::ALL {
            if pm == ProjectileModel::Shockwave && !vfs.exists(pm.path()) {
                continue;
            }
            let model = md3::parse(&vfs.read(pm.path()).unwrap()).unwrap();
            assert!(!model.surfaces.is_empty(), "{:?}", pm);
            for surf in &model.surfaces {
                check_shader(surf.shaders.first().expect("surface shader"));
            }
        }
        for hm in HitModel::ALL {
            let model = md3::parse(&vfs.read(hm.path()).unwrap()).unwrap();
            assert!(!model.surfaces.is_empty(), "{:?}", hm);
            for surf in &model.surfaces {
                check_shader(surf.shaders.first().expect("surface shader"));
            }
        }
        for sk in SpriteKind::ALL {
            check_shader(sk.shader());
        }
        for bk in BeamKind::ALL {
            check_shader(bk.shader());
        }
    }
}
