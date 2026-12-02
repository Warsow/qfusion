use super::*;
use crate::combat::inventory::Inventory;
use crate::combat::weapons::WeaponId;
use crate::movement::pmove::PmTrace;
use crate::movement::pmove::{PLAYER_CROUCH_MAXS, PLAYER_CROUCH_MINS, PmoveWorld};
use qf_math::{Bounds, Vec3};
use std::cell::Cell;

use WeaponId::*;

struct Wall;

impl PmoveWorld for Wall {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, _: u32) -> PmTrace {
        let blocked = start[0] < 1000.0
            && end[0] >= 1000.0
            && (start[1] + maxs[1] >= 0.0 || end[1] + mins[1] >= 0.0);
        if blocked {
            let fraction = (1000.0 - start[0]) / (end[0] - start[0]);
            let mut trace = PmTrace::miss(end);
            trace.fraction = fraction;
            trace.end_position = start.lerp(end, fraction);
            trace.plane_normal = -Vec3::X;
            return trace;
        }
        PmTrace::miss(end)
    }

    fn point_contents(&self, _: Vec3) -> u32 {
        0
    }
}

#[derive(Default)]
struct RecordingWorld {
    mins: Cell<Vec3>,
    maxs: Cell<Vec3>,
}

impl PmoveWorld for RecordingWorld {
    fn trace(&self, _: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, _: u32) -> PmTrace {
        self.mins.set(mins);
        self.maxs.set(maxs);
        PmTrace::miss(end)
    }

    fn point_contents(&self, _: Vec3) -> u32 {
        0
    }
}

fn target(identity: CombatTarget, origin: Vec3) -> TargetBounds {
    TargetBounds {
        target: identity,
        bounds: Bounds::at(origin, PLAYER_MINS, PLAYER_MAXS),
    }
}

fn ready(weapon: WeaponId, ammo: u32) -> Inventory {
    let mut inventory = Inventory::default();
    inventory.give_weapon(weapon, ammo);
    for _ in 0..10 {
        inventory.tick(8);
    }
    inventory
}

#[test]
fn muzzle_uses_current_view_height() {
    assert_eq!(
        muzzle(Vec3::new(10.0, 20.0, 30.0), 12.0),
        Vec3::new(10.0, 20.0, 42.0)
    );
}

#[test]
fn penetrating_sweep_hits_player_targets_in_input_order() {
    let targets = [
        target(CombatTarget::Player(2), Vec3::new(500.0, 0.0, 0.0)),
        target(CombatTarget::Player(9), Vec3::new(300.0, 0.0, 0.0)),
    ];
    let (_, hits) = sweep_penetrating_targets(
        &targets,
        &Wall,
        CombatTarget::Player(0),
        Vec3::ZERO,
        Vec3::new(900.0, 0.0, 0.0),
        0.0,
    );
    assert_eq!(hits[0].victim, Some(CombatTarget::Player(9)));
    assert_eq!(hits[1].victim, Some(CombatTarget::Player(2)));
}

#[test]
fn lasergun_trace_uses_half_unit_bounds() {
    let world = RecordingWorld::default();
    sweep_penetrating_targets(
        &[],
        &world,
        CombatTarget::Player(0),
        Vec3::ZERO,
        Vec3::X,
        LASERGUN_TRACE_EXTENT,
    );
    assert_eq!(world.mins.get(), Vec3::splat(-LASERGUN_TRACE_EXTENT));
    assert_eq!(world.maxs.get(), Vec3::splat(LASERGUN_TRACE_EXTENT));
}

#[test]
fn crouched_bounds_can_miss_a_standing_height_ray() {
    let target = TargetBounds {
        target: CombatTarget::Player(1),
        bounds: Bounds::at(
            Vec3::new(300.0, 0.0, 0.0),
            PLAYER_CROUCH_MINS,
            PLAYER_CROUCH_MAXS,
        ),
    };
    let hit = sweep_targets(
        &[target],
        &Wall,
        CombatTarget::Player(0),
        Vec3::new(0.0, 0.0, 22.0),
        Vec3::new(9001.0, 0.0, 22.0),
    );
    assert_eq!(hit.victim, None);
}

#[test]
fn advance_weapon_consumes_selection_and_spends_ammo() {
    let mut inventory = ready(RocketLauncher, 5);
    let mut input = PlayerInput {
        fire: true,
        ..Default::default()
    };
    assert_eq!(
        advance_shooter_weapon(&mut inventory, &mut input, 8),
        Some(RocketLauncher)
    );
    assert_eq!(inventory.ammo(RocketLauncher), 4);
    assert!(input.fire);

    let mut input = PlayerInput {
        select: Some(Machinegun),
        ..Default::default()
    };
    inventory.give_weapon(Machinegun, 20);
    assert_eq!(advance_shooter_weapon(&mut inventory, &mut input, 8), None);
    assert_eq!(input.select, None);
    assert_eq!(inventory.target(), Some(Machinegun));
}

#[test]
fn empty_weapon_switches_to_best_available() {
    let mut inventory = ready(RocketLauncher, 0);
    inventory.give_weapon(Machinegun, 50);
    let mut input = PlayerInput {
        fire: true,
        ..Default::default()
    };
    assert_eq!(advance_shooter_weapon(&mut inventory, &mut input, 8), None);
    assert_eq!(inventory.target(), Some(Machinegun));
}

#[test]
fn projectile_prestep_length_is_exact() {
    let forward = Vec3::X;
    let start = Vec3::ZERO;
    let spawn = start + forward * PROJECTILE_PRESTEP;
    assert_eq!(spawn, Vec3::new(72.0, 0.0, 0.0));
}

#[test]
fn grenade_bounces_with_half_restitution() {
    let mut projectile = Projectile {
        id: 1,
        owner: 0,
        weapon: GrenadeLauncher,
        origin: Vec3::new(999.0, 0.0, 22.0),
        velocity: Vec3::new(1000.0, 0.0, 0.0),
        age_ms: 0,
    };
    assert_eq!(
        step_projectile(&mut projectile, &[], &Wall, 8),
        ProjectileStepOutcome::Alive
    );
    assert_eq!(projectile.origin, Vec3::new(999.5, 0.0, 21.993599));
    assert_eq!(projectile.velocity[0], -500.0);
}

#[test]
fn projectile_timeout_and_direct_hits_detonate() {
    let mut timed = Projectile {
        id: 1,
        owner: 0,
        weapon: GrenadeLauncher,
        origin: Vec3::ZERO,
        velocity: Vec3::ZERO,
        age_ms: 1242,
    };
    assert!(matches!(
        step_projectile(&mut timed, &[], &Wall, 8),
        ProjectileStepOutcome::Detonate { victim: None, .. }
    ));

    let mut direct = Projectile {
        id: 2,
        owner: 0,
        weapon: RocketLauncher,
        origin: Vec3::ZERO,
        velocity: Vec3::X * 100.0,
        age_ms: 0,
    };
    let hit = TargetBounds {
        target: CombatTarget::Player(7),
        bounds: Bounds::at(
            Vec3::new(0.4, 0.0, 0.0),
            Vec3::splat(-0.5),
            Vec3::splat(0.5),
        ),
    };
    assert!(matches!(
        step_projectile(&mut direct, &[hit], &Wall, 8),
        ProjectileStepOutcome::Detonate {
            victim: Some(CombatTarget::Player(7)),
            ..
        }
    ));
}

#[test]
fn splash_preserves_distance_falloff_los_self_ratio_and_knockback() {
    let bounds = Bounds::at(Vec3::new(60.0, 0.0, 0.0), PLAYER_MINS, PLAYER_MAXS);
    let effect = eval_splash_target(
        bounds,
        &Wall,
        RocketLauncher,
        0,
        Vec3::new(-30.0, 0.0, 0.0),
        CombatTarget::Player(0),
        None,
    )
    .unwrap();
    assert!(effect.damage > 0.0 && effect.damage < RocketLauncher.def().damage);
    assert_eq!(effect.knockback, 35.0);
    assert!(effect.push_direction.x > 0.0);
    assert_eq!(
        knockback_delta(Vec3::ZERO, Vec3::X, 1000.0),
        Vec3::X * 1000.0
    );

    let player_origin = Vec3::new(25.0, 0.0, 0.0);
    assert_eq!(
        eval_radius_damage_player(Vec3::ZERO, player_origin, 100.0, 80.0, true, &Wall),
        Some(60.0)
    );
}

#[test]
fn hitscan_stops_at_world_geometry_and_occludes_targets() {
    let hit = sweep_targets(
        &[target(CombatTarget::Player(9), Vec3::new(1100.0, 0.0, 0.0))],
        &Wall,
        CombatTarget::Player(0),
        Vec3::new(500.0, 0.0, 22.0),
        Vec3::new(1500.0, 0.0, 22.0),
    );
    assert_eq!(hit.victim, None);
    assert_eq!(hit.point.x, 1000.0);

    let before_wall = sweep_targets(
        &[target(CombatTarget::Player(8), Vec3::new(900.0, 0.0, 0.0))],
        &Wall,
        CombatTarget::Player(0),
        Vec3::new(500.0, 0.0, 22.0),
        Vec3::new(1500.0, 0.0, 22.0),
    );
    assert_eq!(before_wall.victim, Some(CombatTarget::Player(8)));
}

#[test]
fn refire_limits_rate_and_spends_exactly_one_shot() {
    let mut inventory = ready(Machinegun, 100);
    let mut input = PlayerInput {
        fire: true,
        ..Default::default()
    };
    let mut shots = 0;
    for _ in 0..125 {
        shots += usize::from(advance_shooter_weapon(&mut inventory, &mut input, 8).is_some());
    }
    assert!((17..=21).contains(&shots), "{shots}");
    assert_eq!(inventory.ammo(Machinegun), 100 - shots as u32);
}

#[test]
fn cycle_input_is_consumed_once() {
    let mut inventory = ready(RocketLauncher, 5);
    inventory.give_weapon(Plasmagun, 20);
    let mut input = PlayerInput {
        cycle: 1,
        ..Default::default()
    };
    assert_eq!(advance_shooter_weapon(&mut inventory, &mut input, 8), None);
    assert_eq!(input.cycle, 0);
    assert_eq!(inventory.target(), Some(Plasmagun));
}

#[test]
fn splash_can_skip_the_direct_victim_and_respects_los() {
    let bounds = Bounds::at(Vec3::new(1100.0, 0.0, 0.0), PLAYER_MINS, PLAYER_MAXS);
    assert_eq!(
        eval_splash_target(
            bounds,
            &Wall,
            RocketLauncher,
            0,
            Vec3::new(900.0, 0.0, 0.0),
            CombatTarget::Player(1),
            None,
        ),
        None
    );
    assert_eq!(
        eval_splash_target(
            bounds,
            &Wall,
            RocketLauncher,
            0,
            Vec3::new(1090.0, 0.0, 0.0),
            CombatTarget::Player(1),
            Some(CombatTarget::Player(1)),
        ),
        None
    );
}

#[test]
fn knockback_cap_is_applied_per_accumulated_hit() {
    let first = knockback_delta(Vec3::ZERO, Vec3::X, 250.0);
    let second = knockback_delta(first, Vec3::X, 250.0);
    assert_eq!(first, Vec3::X * 1000.0);
    assert_eq!(second, Vec3::X * 2000.0);
}

#[test]
fn spread_draws_replay_in_rng_purpose_order() {
    let draw = || {
        let mut rng = crate::rng::Rng::substream(91, 13, RNG_PURPOSE_FIRE + 4);
        let phase = rng.below(256) as f32;
        (0..Riotgun.def().projectiles_per_shot)
            .map(|pellet| spread_offsets(Riotgun, pellet, Some(phase), &mut rng))
            .collect::<Vec<_>>()
    };
    assert_eq!(draw(), draw());
}

#[test]
fn non_grenade_direct_wall_impact_does_not_bounce() {
    let mut projectile = Projectile {
        id: 3,
        owner: 0,
        weapon: RocketLauncher,
        origin: Vec3::new(999.0, 0.0, 22.0),
        velocity: Vec3::new(1000.0, 0.0, 0.0),
        age_ms: 0,
    };
    assert!(matches!(
        step_projectile(&mut projectile, &[], &Wall, 8),
        ProjectileStepOutcome::Detonate {
            victim: None,
            normal,
            ..
        } if normal == -Vec3::X
    ));
}
