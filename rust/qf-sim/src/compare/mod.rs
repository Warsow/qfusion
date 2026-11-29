//! Per-tick comparison of two movement traces (the Rust engine against the legacy
//! `gs_pmove.cpp` reference), divergence classification and report writers.
//!
//! Exact invariants (grounded state, flags, timers, water level, events, touched entities)
//! are compared separately from the floating-point trajectory (position, velocity, view
//! height, step height), which uses a tolerance. See `rust/docs/movement-and-collision.md`.

use crate::movement::pmove::{CONTENTS_PLAYERCLIP, CONTENTS_SOLID, MASK_WATER};
use crate::recording::TickResult;
use qf_math::Vec3;

/// Content bits a point query can report in the Rust world; movement only reads these.
const POINT_CONTENTS_MASK: u32 = MASK_WATER | CONTENTS_SOLID | CONTENTS_PLAYERCLIP;

/// Tolerances of the trajectory comparison. The default matches the legacy fixtures: the
/// original uses `rsqrtss` for dash normalisation, which leaves ~0.033 of error.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Tolerances {
    pub position: f32,
    pub velocity: f32,
    pub view_height: f32,
    pub step: f32,
    /// Trace plane normals, only used to classify a divergence.
    pub normal: f32,
}

impl Default for Tolerances {
    fn default() -> Self {
        Self {
            position: 0.05,
            velocity: 0.05,
            view_height: 0.05,
            step: 0.05,
            normal: 0.01,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Field {
    Position,
    Velocity,
    ViewHeight,
    MaxsZ,
    Step,
    Grounded,
    Flags,
    PmTime,
    WaterLevel,
    Ladder,
    Events,
    Touches,
}

impl Field {
    pub fn name(self) -> &'static str {
        match self {
            Self::Position => "position",
            Self::Velocity => "velocity",
            Self::ViewHeight => "view_height",
            Self::MaxsZ => "maxs_z",
            Self::Step => "step",
            Self::Grounded => "grounded",
            Self::Flags => "flags",
            Self::PmTime => "pm_time",
            Self::WaterLevel => "water_level",
            Self::Ladder => "ladder",
            Self::Events => "events",
            Self::Touches => "touches",
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct TickDiff {
    pub tick: usize,
    /// Largest absolute component difference.
    pub position_error: f32,
    pub velocity_error: f32,
    /// Fields outside tolerance (trajectory) or unequal (exact invariants).
    pub fields: Vec<Field>,
}

fn max_abs_diff(a: Vec3, b: Vec3) -> f32 {
    (0..3).map(|i| (a[i] - b[i]).abs()).fold(0.0, f32::max)
}

/// Compares one tick. `delta_angles` are not compared: the legacy movement code leaves them
/// to the game module.
pub fn diff_tick(
    tick: usize,
    rust: &TickResult,
    legacy: &TickResult,
    tol: &Tolerances,
) -> TickDiff {
    let position_error = max_abs_diff(rust.origin, legacy.origin);
    let velocity_error = max_abs_diff(rust.velocity, legacy.velocity);
    let mut fields = Vec::new();
    if position_error > tol.position {
        fields.push(Field::Position);
    }
    if velocity_error > tol.velocity {
        fields.push(Field::Velocity);
    }
    if (rust.view_height - legacy.view_height).abs() > tol.view_height {
        fields.push(Field::ViewHeight);
    }
    if rust.maxs_z != legacy.maxs_z {
        fields.push(Field::MaxsZ);
    }
    let step_differs =
        (rust.step - legacy.step).abs() > tol.step || (rust.step == 0.0) != (legacy.step == 0.0);
    if step_differs {
        fields.push(Field::Step);
    }
    if rust.grounded != legacy.grounded {
        fields.push(Field::Grounded);
    }
    if rust.flags != legacy.flags {
        fields.push(Field::Flags);
    }
    if rust.pm_time != legacy.pm_time {
        fields.push(Field::PmTime);
    }
    if rust.water_level != legacy.water_level {
        fields.push(Field::WaterLevel);
    }
    if rust.ladder != legacy.ladder {
        fields.push(Field::Ladder);
    }
    if rust.events != legacy.events {
        fields.push(Field::Events);
    }
    if rust.touches != legacy.touches {
        fields.push(Field::Touches);
    }
    TickDiff {
        tick,
        position_error,
        velocity_error,
        fields,
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Comparison {
    pub diffs: Vec<TickDiff>,
    /// Tick counts differ: the shorter side stopped early.
    pub length_mismatch: Option<(usize, usize)>,
}

impl Comparison {
    pub fn first_divergence(&self) -> Option<&TickDiff> {
        self.diffs.iter().find(|d| !d.fields.is_empty())
    }

    pub fn diverged_ticks(&self) -> usize {
        self.diffs.iter().filter(|d| !d.fields.is_empty()).count()
    }

    pub fn passed(&self) -> bool {
        self.length_mismatch.is_none() && self.first_divergence().is_none()
    }

    pub fn max_position_error(&self) -> f32 {
        self.diffs
            .iter()
            .map(|d| d.position_error)
            .fold(0.0, f32::max)
    }

    pub fn max_velocity_error(&self) -> f32 {
        self.diffs
            .iter()
            .map(|d| d.velocity_error)
            .fold(0.0, f32::max)
    }
}

pub fn compare(rust: &[TickResult], legacy: &[TickResult], tol: &Tolerances) -> Comparison {
    let diffs = rust
        .iter()
        .zip(legacy)
        .enumerate()
        .map(|(tick, (r, l))| diff_tick(tick, r, l, tol))
        .collect();
    Comparison {
        diffs,
        length_mismatch: (rust.len() != legacy.len()).then_some((rust.len(), legacy.len())),
    }
}

/// First tick where two result lists are not bit-for-bit identical.
pub fn first_exact_mismatch(a: &[TickResult], b: &[TickResult]) -> Option<usize> {
    a.iter()
        .zip(b)
        .position(|(x, y)| x != y)
        .or_else(|| (a.len() != b.len()).then_some(a.len().min(b.len())))
}

mod classify;
mod report;
#[cfg(test)]
mod tests;
mod trace_log;

pub use classify::{Cause, classify};
pub use report::Report;
pub use trace_log::{LoggingWorld, TraceCall, parse_trace_log, trace_log_to_text};
