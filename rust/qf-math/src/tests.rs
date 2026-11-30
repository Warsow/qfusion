use crate::*;

fn close(a: f32, b: f32) -> bool {
    (a - b).abs() < 1e-5
}

fn close_vec3(a: Vec3, b: Vec3) -> bool {
    a.approx_eq(b, 1e-5)
}

#[test]
fn scalar_lerp() {
    assert!(close(lerp(10.0, 20.0, 0.25), 12.5));
}

#[test]
fn scalar_sqrt_helpers() {
    const SQRT_FOUR: f32 = f32_sqrt_const(4.0);
    const RSQRT_FOUR: f32 = f32_rsqrt_const(4.0);

    assert_eq!(SQRT_FOUR, 2.0);
    assert_eq!(RSQRT_FOUR, 0.5);
    assert_eq!(f32_rsqrt(0.0), f32::INFINITY);
    assert_eq!(f32_rsqrt(-0.0), f32::NEG_INFINITY);
    assert_eq!(f32_sqrt(0.0), 0.0);
    assert_eq!(f32_sqrt(-0.0).to_bits(), (-0.0f32).to_bits());
    assert_eq!(f32_sqrt(f32::INFINITY), f32::INFINITY);

    #[cfg(all(
        any(target_arch = "x86", target_arch = "x86_64"),
        target_feature = "sse"
    ))]
    {
        #[cfg(target_arch = "x86")]
        use std::arch::x86::{_mm_cvtss_f32, _mm_rsqrt_ss, _mm_set_ss};
        #[cfg(target_arch = "x86_64")]
        use std::arch::x86_64::{_mm_cvtss_f32, _mm_rsqrt_ss, _mm_set_ss};

        for value in [0.25, 1.0, 2.0, 3.0, 4.0, 12345.0, f32::MAX] {
            let expected = unsafe { _mm_cvtss_f32(_mm_rsqrt_ss(_mm_set_ss(value))) };
            assert_eq!(f32_rsqrt(value).to_bits(), expected.to_bits());
        }
    }

    for value in [
        f32::from_bits(1),
        0.25,
        1.0,
        2.0,
        3.0,
        4.0,
        12345.0,
        f32::MAX,
    ] {
        let expected = value.sqrt();
        let actual = f32_sqrt_const(value);
        let tolerance = 2.0 * f32::EPSILON * expected;
        assert!(
            (actual - expected).abs() <= tolerance,
            "{value}: {actual} != {expected}"
        );
    }
}

#[test]
fn vec2_basics_and_ops() {
    let mut v = vec2(3.0, 4.0);
    assert_eq!(format!("{v:?}"), "[3.0, 4.0]");
    assert_eq!(v.to_array(), [3.0, 4.0]);
    assert_eq!(Vec2::from([1.0, 2.0]), Vec2::new(1.0, 2.0));
    let arr: [f32; 2] = v.into();
    assert_eq!(arr, [3.0, 4.0]);
    assert_eq!(Vec2::splat(2.0), vec2(2.0, 2.0));
    assert_eq!(Vec2::from_fn(|i| i as f32 + 1.0), vec2(1.0, 2.0));
    assert_eq!(v.map(|x| x * 2.0), vec2(6.0, 8.0));
    assert_eq!(v[0], 3.0);
    assert_eq!(v[1], 4.0);
    v[0] = 6.0;
    v[1] = 8.0;
    assert!(close(v.length(), 10.0));
    assert!(close(v.length_squared(), 100.0));
    assert!(close(v.distance(Vec2::ZERO), 10.0));
    assert!(close(v.distance_squared(Vec2::ZERO), 100.0));
    assert!(close(vec2(1.0, 0.0).perp_dot(vec2(0.0, 1.0)), 1.0));
    assert!(close(vec2(2.0, 3.0).dot(vec2(4.0, -1.0)), 5.0));
    let len = v.normalize();
    assert!(close(len, 10.0));
    assert!(close(v.x, 0.6) && close(v.y, 0.8));
    assert_eq!(Vec2::ZERO.normalized(), Vec2::ZERO);
    assert_eq!(Vec2::ZERO.normalized_or(Vec2::X), Vec2::X);
    assert_eq!(vec2(3.0, 0.0).normalized_or(Vec2::Y), Vec2::X);
    assert_eq!(Vec2::X + Vec2::Y, Vec2::ONE);
    assert_eq!(Vec2::ONE - Vec2::Y, Vec2::X);
    assert_eq!(2.0 * Vec2::ONE, Vec2::splat(2.0));
    assert_eq!(Vec2::splat(4.0) / 2.0, Vec2::splat(2.0));
    assert_eq!(-Vec2::X, vec2(-1.0, 0.0));
    let mut a = vec2(1.0, 2.0);
    a += vec2(2.0, 3.0);
    a -= vec2(1.0, 1.0);
    a *= 2.0;
    a /= 2.0;
    assert_eq!(a, vec2(2.0, 4.0));
    assert_eq!(vec2(0.0, 10.0).lerp(vec2(10.0, 0.0), 0.2), vec2(2.0, 8.0));
    assert_eq!(vec2(-1.0, 5.0).min(vec2(2.0, 3.0)), vec2(-1.0, 3.0));
    assert_eq!(vec2(-1.0, 5.0).max(vec2(2.0, 3.0)), vec2(2.0, 5.0));
    assert_eq!(vec2(-5.0, 15.0).clamp(Vec2::ZERO, Vec2::ONE), Vec2::Y);
    assert_eq!(vec2(-3.0, 4.0).abs(), vec2(3.0, 4.0));
    assert!(Vec2::ZERO.is_zero());
    assert!(Vec2::ONE.is_finite());
    assert!(!vec2(f32::NAN, 0.0).is_finite());
    assert_eq!(Vec2::parse(" 1.5 -2.5 "), Some(vec2(1.5, -2.5)));
    assert_eq!(Vec2::parse("1.0 2.0 3.0"), None);
    assert_eq!(Vec2::parse("NaN 1.0"), None);
}

#[test]
fn vec3_debug_normalize_and_pmove_ops() {
    let v = vec3(1.0, -2.5, 3.0);
    assert_eq!(format!("{v:?}"), "[1.0, -2.5, 3.0]");
    assert_eq!(v.xy(), vec2(1.0, -2.5));
    assert_eq!(Vec3::extend(vec2(1.0, 2.0), 3.0), vec3(1.0, 2.0, 3.0));
    assert_eq!(Vec3::from_fn(|i| i as f32), vec3(0.0, 1.0, 2.0));
    assert_eq!(vec3(1.0, 2.0, 3.0).map(|c| c + 1.0), vec3(2.0, 3.0, 4.0));
    assert_eq!(Vec3::X.cross(Vec3::Y), Vec3::Z);
    assert!(close(
        vec3(1.0, 2.0, 99.0).dot2(vec3(3.0, 4.0, -50.0)),
        11.0
    ));
    assert!(close(vec3(3.0, 4.0, 99.0).length_xy(), 5.0));
    assert_eq!(
        vec3(1.0, 2.0, 3.0).ma(2.0, vec3(3.0, 4.0, 5.0)),
        vec3(7.0, 10.0, 13.0)
    );
    assert_eq!(
        vec3(0.0, 2.0, 4.0).avg(vec3(2.0, 4.0, 6.0)),
        vec3(1.0, 3.0, 5.0)
    );
    assert_eq!(
        vec3(0.0, 0.0, 0.0).lerp(vec3(2.0, 4.0, 6.0), 0.5),
        vec3(1.0, 2.0, 3.0)
    );

    let mut n = vec3(3.0, 4.0, 0.0);
    let len = n.normalize();
    assert!(close(len, 5.0));
    assert!(close_vec3(n, vec3(0.6, 0.8, 0.0)));

    let mut z = Vec3::ZERO;
    assert_eq!(z.normalize(), 0.0);
    assert_eq!(z, Vec3::ZERO);
    assert_eq!(Vec3::ZERO.normalized_or(Vec3::Z), Vec3::Z);
    let (nv, nlen) = vec3(0.0, 3.0, 4.0).normalize_with_len();
    assert!(close(nlen, 5.0));
    assert!(close_vec3(nv, vec3(0.0, 0.6, 0.8)));

    let mut fast = vec3(3.0, 4.0, 0.0);
    let inverse_length = f32_rsqrt(fast.length_squared());
    assert_eq!(fast.length_fast().to_bits(), f32_sqrt(25.0).to_bits());
    assert_eq!(fast.length_xy_fast().to_bits(), f32_sqrt(25.0).to_bits());
    fast.normalize_fast();
    assert_eq!(fast, vec3(3.0 * inverse_length, 4.0 * inverse_length, 0.0));

    let mut n2d = vec3(3.0, 4.0, 12.0);
    let len2d = n2d.normalize2d();
    assert!(close(len2d, 5.0));
    assert!(close_vec3(n2d, vec3(0.6, 0.8, 12.0)));
    let mut z2d = vec3(0.0, 0.0, 7.0);
    assert_eq!(z2d.normalize2d(), 0.0);
    assert_eq!(z2d, vec3(0.0, 0.0, 7.0));

    assert_eq!(Vec3::parse("1 2 3"), Some(vec3(1.0, 2.0, 3.0)));
    assert_eq!(Vec3::parse("1 2"), None);
    assert_eq!(Vec3::parse("1 2 inf"), None);
    assert!(vec3(1.0, 2.0, 3.0).approx_eq(vec3(1.0 + 1e-6, 2.0, 3.0), 1e-5));
}

#[test]
fn vec4_basics() {
    let v = vec4(1.0, 2.0, 3.0, 4.0);
    assert_eq!(format!("{v:?}"), "[1.0, 2.0, 3.0, 4.0]");
    assert_eq!(Vec4::from_vec3(vec3(1.0, 2.0, 3.0), 4.0), v);
    assert_eq!(v.xyz(), vec3(1.0, 2.0, 3.0));
    assert!(close(v.dot(Vec4::ONE), 10.0));
    assert_eq!(Vec4::ZERO.lerp(Vec4::ONE, 0.25), Vec4::splat(0.25));
    assert_eq!(2.0 * Vec4::ONE - Vec4::ONE, Vec4::ONE);
}

#[test]
fn angles_and_view_angles() {
    let a = Angles::new(90.0, 0.0, 0.0);
    let b = a.to_vectors();
    // Positive entity pitch looks down (-Z).
    assert!(close_vec3(b.forward, vec3(0.0, 0.0, -1.0)));
    assert!(close_vec3(b.right, vec3(0.0, -1.0, 0.0)));
    assert!(close_vec3(b.up, vec3(1.0, 0.0, 0.0)));

    let yaw90 = Angles::from_yaw(90.0).to_vectors();
    assert!(close_vec3(yaw90.forward, vec3(0.0, 1.0, 0.0)));
    assert!(close_vec3(yaw90.right, vec3(1.0, 0.0, 0.0)));
    assert!(close_vec3(yaw90.up, vec3(0.0, 0.0, 1.0)));

    let axis = Angles::from_yaw(90.0).to_axis();
    assert!(close_vec3(axis.row(0), yaw90.forward));
    assert!(close_vec3(axis.row(1), -yaw90.right));
    assert!(close_vec3(axis.row(2), yaw90.up));
    assert!(close_vec3(Angles::ZERO.to_axis().row(0), Vec3::X));
    assert!(close_vec3(Angles::ZERO.to_axis().row(1), Vec3::Y));
    assert!(close_vec3(Angles::ZERO.to_axis().row(2), Vec3::Z));

    let va = a.to_view();
    assert_eq!(va, ViewAngles::new(-90.0, 0.0, 0.0));
    assert_eq!(va.to_entity(), a);
    // Positive ViewAngles pitch looks up (+Z).
    assert!(close_vec3(
        ViewAngles::new(90.0, 0.0, 0.0).forward(),
        vec3(0.0, 0.0, 1.0)
    ));
    let vb = ViewAngles::ZERO.to_vectors();
    assert!(close_vec3(vb.forward, Vec3::X));
    assert!(close_vec3(vb.right, -Vec3::Y));
    assert!(close_vec3(vb.up, Vec3::Z));
    assert_eq!(
        ViewAngles::new(120.0, -45.0, 15.0).normalize(),
        ViewAngles::new(89.0, 315.0, 0.0)
    );

    assert_eq!(angle_to_short(90.0), 16384);
    assert!(close(short_to_angle(16384), 90.0));
    assert!(close(angle_mod(-90.0), 270.0));
    assert!(close(angle_mod(360.0), 0.0));
}

#[test]
fn mat3_and_pose_roundtrips() {
    let pose = Pose::from_origin_angles(vec3(100.0, -50.0, 25.0), Angles::new(15.0, 90.0, -10.0));
    assert!(pose.axis.is_some());
    let world_pt = vec3(120.0, -10.0, 40.0);
    let local_pt = pose.world_to_local_point(world_pt);
    assert!(close_vec3(pose.local_to_world_point(local_pt), world_pt));

    let world_dir = vec3(1.0, 2.0, -3.0);
    let local_dir = pose.world_to_local_dir(world_dir);
    assert!(close_vec3(pose.local_to_world_dir(local_dir), world_dir));

    let unrotated = Pose::from_origin_angles(vec3(10.0, 20.0, 30.0), Angles::ZERO);
    assert!(unrotated.axis.is_none());
    assert_eq!(
        unrotated.world_to_local_point(vec3(15.0, 25.0, 35.0)),
        vec3(5.0, 5.0, 5.0)
    );
    assert_eq!(
        unrotated.local_to_world_point(vec3(5.0, 5.0, 5.0)),
        vec3(15.0, 25.0, 35.0)
    );
}

#[test]
fn mat4_look_at_perspective_fov_and_project() {
    let view = Mat4::look_at_rh(vec3(0.0, 0.0, 5.0), Vec3::ZERO, Vec3::Y);
    let p = view.transform_point(Vec3::ZERO);
    assert!(close(p.x, 0.0) && close(p.y, 0.0) && close(p.z, -5.0));

    let proj = Mat4::perspective_rh_reversed_z(1.0, 1.0, 0.1, 100.0);
    let depth = |z: f32| {
        let clip = proj.transform_point(vec3(0.0, 0.0, z));
        clip.z / clip.w
    };
    assert!(close(depth(-0.1), 1.0));
    assert!(close(depth(-100.0), 0.0));

    assert!(close(fov_y_from_x(90.0, 1.0), std::f32::consts::FRAC_PI_2));
    let y = fov_y_from_x(90.0, 16.0 / 9.0).to_degrees();
    assert!((y - 58.715).abs() < 0.01, "{y}");
    let aspect = 16.0 / 9.0;
    let recovered = 2.0 * ((fov_y_from_x(110.0, aspect) * 0.5).tan() * aspect).atan();
    assert!((recovered.to_degrees() - 110.0).abs() < 1e-3);

    let vp = proj * view;
    let screen = vp.project_point(Vec3::ZERO, vec2(1280.0, 720.0)).unwrap();
    assert!(close(screen.x, 640.0) && close(screen.y, 360.0));
    assert!(
        vp.project_point(vec3(0.0, 0.0, 10.0), vec2(1280.0, 720.0))
            .is_none()
    );

    let tr = Mat4::from_translation_rotation_z(vec3(10.0, 20.0, 30.0), std::f32::consts::FRAC_PI_2);
    let out = tr.transform_point(vec3(1.0, 0.0, 0.0)).xyz();
    assert!(close_vec3(out, vec3(10.0, 21.0, 30.0)));
}

#[test]
fn affine2d_scroll_scale_and_rotate() {
    let m = Affine2D::scale(2.0, 2.0) * Affine2D::translation(0.5, 0.0);
    assert_eq!(m.to_array(), [2.0, 0.0, 0.0, 2.0, 0.5, 0.0]);

    let rot = Affine2D::rotation_around_center(90.0);
    let center = rot.transform_uv(vec2(0.5, 0.5));
    assert!(close(center.x, 0.5) && close(center.y, 0.5));
    let edge = rot.transform_uv(vec2(1.0, 0.5));
    assert!(close(edge.x, 0.5) && close(edge.y, 0.0));

    let stretch = Affine2D::stretch_around_center(2.0);
    let sc = stretch.transform_uv(vec2(0.5, 0.5));
    assert!(close(sc.x, 0.5) && close(sc.y, 0.5));
    let se = stretch.transform_uv(vec2(1.0, 0.5));
    assert!(close(se.x, 1.5) && close(se.y, 0.5));
}

#[test]
fn bounds_operations_and_segment_intersection() {
    let b = Bounds::at(
        vec3(10.0, 0.0, 0.0),
        vec3(-2.0, -3.0, -4.0),
        vec3(2.0, 3.0, 4.0),
    );
    assert_eq!(b.center(), vec3(10.0, 0.0, 0.0));
    assert_eq!(b.size(), vec3(4.0, 6.0, 8.0));
    assert_eq!(b.extents(), vec3(2.0, 3.0, 4.0));
    assert_eq!(
        b.expanded_scalar(1.0),
        Bounds::new(vec3(7.0, -4.0, -5.0), vec3(13.0, 4.0, 5.0))
    );

    let mut enc = Bounds::EMPTY;
    enc.encapsulate_point(vec3(-1.0, 2.0, 0.0));
    enc.encapsulate_bounds(Bounds::new(vec3(0.0, -3.0, 1.0), vec3(4.0, 1.0, 5.0)));
    assert_eq!(enc, Bounds::new(vec3(-1.0, -3.0, 0.0), vec3(4.0, 2.0, 5.0)));

    let a = Bounds::new(vec3(0.0, 0.0, 0.0), vec3(2.0, 2.0, 2.0));
    let touching = Bounds::new(vec3(2.0, 0.0, 0.0), vec3(4.0, 2.0, 2.0));
    assert!(a.intersects(&touching));
    assert!(!a.overlaps_open(&touching));
    assert!(a.contains(vec3(2.0, 1.0, 1.0)));
    assert!(!a.contains_open(vec3(2.0, 1.0, 1.0)));
    assert!(a.contains_open(vec3(1.0, 1.0, 1.0)));

    let unit = Bounds::new(Vec3::ZERO, vec3(2.0, 2.0, 2.0));
    let t = unit
        .intersect_segment(vec3(-2.0, 1.0, 1.0), vec3(6.0, 1.0, 1.0))
        .unwrap();
    assert!(close(t, 0.25));
    assert_eq!(
        unit.intersect_segment(vec3(1.0, 1.0, 1.0), vec3(5.0, 1.0, 1.0)),
        Some(0.0)
    );
    assert_eq!(
        unit.intersect_segment(vec3(-2.0, 3.0, 1.0), vec3(6.0, 3.0, 1.0)),
        None
    );
    assert_eq!(
        unit.intersect_segment(vec3(-2.0, 1.0, 1.0), vec3(-1.0, 1.0, 1.0)),
        None
    );
}

#[cfg(feature = "bytemuck")]
#[test]
fn bytemuck_pod_and_zeroable() {
    fn assert_pod<T: bytemuck::Pod + bytemuck::Zeroable>(v: &T) {
        assert_eq!(bytemuck::bytes_of(v).len(), std::mem::size_of::<T>());
    }
    assert_pod(&Vec2::ZERO);
    assert_pod(&Vec3::ZERO);
    assert_pod(&Vec4::ZERO);
    assert_pod(&Angles::ZERO);
    assert_pod(&ViewAngles::ZERO);
    assert_pod(&Mat3::IDENTITY);
    assert_pod(&Mat4::IDENTITY);
    assert_pod(&Affine2D::IDENTITY);
}
