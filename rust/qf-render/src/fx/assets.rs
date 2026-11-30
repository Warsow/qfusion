//! Stock projectile, impact, sprite, and beam assets plus effect math.

pub use super::Fx;
use qf_content::assets::paths::{models, shaders};
use qf_math::{Mat4, Vec3, ViewAngles};
use qf_sim::combat::{Projectile, WeaponId};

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
}
