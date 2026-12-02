//! Pure collision sweeps and spread/ray helpers for weapon traces.
//!
//! World queries use the caller-provided [`crate::movement::pmove::PmoveWorld`] and `CONTENTS_SOLID`
//! mask.  Target entries are expanded with the caller's bounds padding and are
//! sorted explicitly by fraction only for penetrating sweeps.  Random offsets
//! consume an explicit [`crate::rng::Rng`], so replay depends on stream/purpose ordering
//! rather than system randomness.

use qf_math::Vec3;

use super::types::{CombatTarget, TargetBounds};
use crate::movement::pmove::{CONTENTS_SOLID, PmoveWorld};
use crate::rng::Rng;

/// One world or target collision result.
#[derive(Clone, Copy, Debug)]
pub struct Hit {
    /// Fraction of the start-to-end segment at which this hit occurred.
    ///
    /// A miss that reaches `end` is represented with 1.0; target intersections
    /// are segment fractions computed by the bounds implementation.
    pub fraction: f32,
    /// Point at `fraction` on the swept segment.
    pub point: Vec3,
    /// Plane normal from the world trace or an approximation for target hits.
    pub normal: Vec3,
    /// Player combat target hit directly, or `None` for geometry/a miss.
    pub victim: Option<CombatTarget>,
}

/// Sweeps a box segment through world geometry and reports a miss or solid hit.
///
/// It never checks target bounds.  A full-length trace returns `point == end`;
/// otherwise `point` comes from the Pmove trace and `victim` remains `None`.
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

/// Visits player targets crossed by a segment before a caller-supplied bound.
///
/// Targets equal to `ignore` are skipped.  Each other target bounds may be
/// expanded by `target_pad`, and only intersections strictly below
/// `max_fraction` are visited.  Hits are emitted in input target order; the
/// callback decides whether to keep or replace the closest hit.  The target
/// hit normal is `(start - end).normalized_or(Vec3::Z)`.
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

/// Sweeps world geometry and player target bounds and returns the nearest hit.
///
/// The world segment uses zero-sized bounds.  A target is checked only before
/// the current world fraction and replaces it only when its fraction is lower.
/// `ignore` is not considered a target hit.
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

/// Sweeps a padded world trace and all crossed targets, sorted by fraction.
///
/// World geometry bounds are `-target_pad..=target_pad` for the terminal trace.  The returned
/// `Hit` is that terminal world result, while the returned target list contains
/// padded target intersections with fractions strictly before the terminal
/// fraction.  Target hits are sorted closest to farthest and do not include
/// `ignore`.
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

/// Draws a deterministic symmetric value in the closed range `-1.0..=1.0`.
///
/// It consumes one unsigned value from [`crate::rng::Rng::below`], maps 2000 to 1.0 and
/// 0 to -1.0, and never calls a system clock or global RNG.
pub fn signed(rng: &mut Rng) -> f32 {
    (rng.below(2001) as f32 - 1000.0) / 1000.0
}

/// Computes a muzzle origin by adding the player's view height to origin.z.
pub fn muzzle(origin: Vec3, view_height: f32) -> Vec3 {
    origin + Vec3::new(0.0, 0.0, view_height)
}

/// Returns whether `weapon` is represented by a continuous beam loop.
///
/// The lasergun, electrobolt, and instagun use this classification; machinegun
/// and riotgun still use instant rays without the beam-loop behavior.
pub fn is_continuous_beam(weapon: crate::combat::weapons::WeaponId) -> bool {
    use crate::combat::weapons::WeaponId;
    matches!(
        weapon,
        WeaponId::Lasergun | WeaponId::Electrobolt | WeaponId::Instagun
    )
}

/// Builds a right/up ray basis for a forward vector.
///
/// Right is `forward.cross(Z)`, falling back to `Y` for an almost-vertical
/// forward and normalized when possible.  Up is `right.cross(forward)` and is
/// not separately normalized by this helper.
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

/// Computes a weapon-specific horizontal/vertical pellet offset.
///
/// Machinegun draws use a random polar radius and angle from the explicit RNG.
/// Riotgun pellets use a square-root radial spiral (`pellet * 2.4`) plus
/// optional `riot_phase`; its radius and angle are deterministic for each input
/// pellet sequence.  Other weapon IDs return `(0.0, 0.0)`.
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
