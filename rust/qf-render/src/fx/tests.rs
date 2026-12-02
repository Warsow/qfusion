use super::*;
use crate::fx::lights::{EXPLOSION_LIGHT_MIN_RADIUS, EXPLOSION_LIGHT_SECONDS};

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
fn player_impacts_spawn_normal_hit_effects() {
    let mut fx = Fx::default();
    fx.update(
        0.0,
        &[WeaponEvent::Impact {
            weapon: WeaponId::Electrobolt,
            origin: Vec3::new(100.0, 0.0, 40.0),
            normal: -Vec3::X,
            victim: Some(7),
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
