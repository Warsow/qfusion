//! Pure collision sweeps for weapon traces and projectiles.

use qf_math::Vec3;

use super::types::{CombatTarget, TargetBounds};
use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};
use crate::rng::Rng;

#[derive(Clone, Copy, Debug)]
pub struct Hit {
    pub fraction: f32,
    pub point: Vec3,
    pub normal: Vec3,
    pub victim: Option<CombatTarget>,
}

pub fn sweep_world(world: &dyn PmoveWorld, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> Hit {
    let trace = world.trace(start, mins, maxs, end, CONTENTS_SOLID);
    Hit {
        fraction: trace.fraction,
        point: if trace.fraction >= 1.0 {
            end
        } else {
            trace.end_position
        },
        normal: trace.plane_normal,
        victim: None,
    }
}

#[allow(clippy::too_many_arguments)]
pub fn visit_target_hits(
    targets: &[TargetBounds],
    ignore: CombatTarget,
    start: Vec3,
    end: Vec3,
    max_fraction: f32,
    target_pad: f32,
    mut visit: impl FnMut(Hit),
) {
    let normal = (start - end).normalized_or(Vec3::Z);
    for target in targets {
        if target.target == ignore {
            continue;
        }
        if let Some(fraction) = target
            .bounds
            .expanded_scalar(target_pad)
            .intersect_segment(start, end)
            && fraction < max_fraction
        {
            visit(Hit {
                fraction,
                point: start.lerp(end, fraction),
                normal,
                victim: Some(target.target),
            });
        }
    }
}

pub fn sweep_targets(
    targets: &[TargetBounds],
    world: &dyn PmoveWorld,
    ignore: CombatTarget,
    start: Vec3,
    end: Vec3,
) -> Hit {
    let mut hit = sweep_world(world, start, Vec3::ZERO, Vec3::ZERO, end);
    visit_target_hits(
        targets,
        ignore,
        start,
        end,
        hit.fraction,
        0.0,
        |candidate| {
            if candidate.fraction < hit.fraction {
                hit = candidate;
            }
        },
    );
    hit
}

pub fn sweep_penetrating_targets(
    targets: &[TargetBounds],
    world: &dyn PmoveWorld,
    ignore: CombatTarget,
    start: Vec3,
    end: Vec3,
    target_pad: f32,
) -> (Hit, Vec<Hit>) {
    let trace_mins = Vec3::splat(-target_pad);
    let trace_maxs = Vec3::splat(target_pad);
    let terminal = sweep_world(world, start, trace_mins, trace_maxs, end);
    let mut hits = Vec::new();
    visit_target_hits(
        targets,
        ignore,
        start,
        end,
        terminal.fraction,
        target_pad,
        |hit| hits.push(hit),
    );
    hits.sort_by(|a, b| a.fraction.total_cmp(&b.fraction));
    (terminal, hits)
}

pub fn signed(rng: &mut Rng) -> f32 {
    (rng.below(2001) as f32 - 1000.0) / 1000.0
}

pub fn muzzle(origin: Vec3, view_height: f32) -> Vec3 {
    origin + Vec3::new(0.0, 0.0, view_height)
}

pub fn is_continuous_beam(weapon: crate::combat::weapons::WeaponId) -> bool {
    use crate::combat::weapons::WeaponId;
    matches!(
        weapon,
        WeaponId::Lasergun | WeaponId::Electrobolt | WeaponId::Instagun
    )
}

pub fn ray_basis(forward: Vec3) -> (Vec3, Vec3) {
    let right = {
        let right = forward.cross(Vec3::Z);
        if right.length() < 1e-3 {
            Vec3::Y
        } else {
            right.normalized_or(Vec3::Z)
        }
    };
    (right, right.cross(forward))
}

pub fn spread_offsets(
    weapon: crate::combat::weapons::WeaponId,
    pellet: u32,
    riot_phase: Option<f32>,
    rng: &mut Rng,
) -> (f32, f32) {
    use crate::combat::weapons::WeaponId;
    let def = weapon.def();
    match weapon {
        WeaponId::Machinegun => {
            let alpha = std::f32::consts::PI * signed(rng);
            let radius = signed(rng).abs();
            (
                radius * alpha.cos() * def.spread,
                radius * alpha.sin() * def.v_spread,
            )
        }
        WeaponId::Riotgun => {
            let fi = pellet as f32 * 2.4;
            let radius = fi.sqrt();
            let angle = riot_phase.unwrap_or_default() + fi;
            (
                angle.cos() * def.spread * radius,
                angle.sin() * def.v_spread * radius,
            )
        }
        _ => (0.0, 0.0),
    }
}
