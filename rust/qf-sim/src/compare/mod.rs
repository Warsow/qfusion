//! Per-tick comparison of two movement traces (the Rust engine against the legacy
//! `gs_pmove.cpp` reference), divergence classification and report writers.
//!
//! Exact invariants (grounded state, flags, timers, water level, events, touched entities)
//! are compared separately from the floating-point trajectory (position, velocity, view
//! height, step height), which uses a tolerance. Position and velocity are in legacy
//! world units per second where applicable; view height and step height are world
//! units. Ticks are zero-based in this module, with tick `i` representing the state
//! after the `(i + 1)`th fixed movement command.
//!
//! A comparison is deterministic: it zips the two result slices in index order,
//! never consults wall-clock time or host floating-point settings for control flow,
//! and reports the first mismatching tick plus the complete per-tick error data.
//! The exact-invariant fields are compared with `==`; floating-point trajectory fields
//! use component-wise absolute tolerances. `delta_angles` is intentionally excluded,
//! because the legacy movement code leaves that field to the game module.
//! See `rust/docs/movement-and-collision.md`.

use crate::movement::pmove::{CONTENTS_PLAYERCLIP, CONTENTS_SOLID, MASK_WATER};
use crate::recording::TickResult;
use qf_math::Vec3;

/// Content bits a point query can report in the Rust world; movement only reads these.
const POINT_CONTENTS_MASK: u32 = MASK_WATER | CONTENTS_SOLID | CONTENTS_PLAYERCLIP;

/// Tolerances of the trajectory comparison. The default accommodates floating-point
/// differences on non-SSE fallback targets.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Tolerances {
    /// Maximum allowed absolute component error for origin coordinates, in world units.
    /// Components may differ independently; this value is applied per `x`, `y`, and `z`.
    pub position: f32,
    /// Maximum allowed absolute component error for velocity, in world units per second.
    pub velocity: f32,
    /// Maximum allowed absolute error for eye/view height, in world units.
    pub view_height: f32,
    /// Maximum allowed absolute error for the detected step height, in world units.
    /// A reported step of exactly zero is also required to agree in zero/nonzero status.
    pub step: f32,
    /// Trace plane-normal component tolerance, in normalized direction units.
    /// This field is only used while classifying a divergence; it does not affect
    /// [`diff_tick`] parity results.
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

/// A state or trajectory field that can contribute to a tick divergence.
///
/// Position, velocity, view height, and step use tolerance-based checks.
/// `MaxsZ`, grounded state, flags, timers, water level, ladder state, events,
/// and touched entities are exact invariants.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Field {
    /// Origin differs beyond `Tolerances::position`.
    Position,
    /// Velocity differs beyond `Tolerances::velocity`.
    Velocity,
    /// View height differs beyond `Tolerances::view_height`.
    ViewHeight,
    /// Standing/collision maximum Z differs between sides.
    MaxsZ,
    /// Step height differs beyond tolerance or one side reports no step while the other does.
    Step,
    /// Grounded state differs.
    Grounded,
    /// One or more movement `PMF_*` flags differ exactly.
    Flags,
    /// The movement timer value `pm_time` differs exactly.
    PmTime,
    /// The water level (0 through 3) differs exactly.
    WaterLevel,
    /// Ladder state differs exactly.
    Ladder,
    /// Predicted movement event lists differ exactly and in order.
    Events,
    /// Touched entity lists differ exactly and in order.
    Touches,
}

impl Field {
    /// Returns the stable, snake-case report name for this field.
    ///
    /// The value is suitable for machine-readable formatting and Markdown or CSV
    /// summaries. It is not localized and remains one of: `position`, `velocity`,
    /// `view_height`, `maxs_z`, `step`, `grounded`, `flags`, `pm_time`,
    /// `water_level`, `ladder`, `events`, or `touches`.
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

/// Per-tick error and field summary for one Rust-versus-legacy comparison.
#[derive(Clone, Debug, PartialEq)]
pub struct TickDiff {
    /// Zero-based tick index in the two result slices.
    pub tick: usize,
    /// Largest absolute component difference in origin, in world units.
    /// This is the maximum of `|rust.x - legacy.x|`, `|rust.y - legacy.y|`,
    /// and `|rust.z - legacy.z|`.
    pub position_error: f32,
    /// Largest absolute component difference in velocity, in world units per second.
    pub velocity_error: f32,
    /// Fields outside tolerance (for trajectory values) or unequal exactly
    /// (for invariants). The list is in [`Field`] enum declaration order.
    pub fields: Vec<Field>,
}

fn max_abs_diff(a: Vec3, b: Vec3) -> f32 {
    (0..3).map(|i| (a[i] - b[i]).abs()).fold(0.0, f32::max)
}

/// Compares the Rust and legacy states for one tick.
///
/// Origin and velocity errors are the largest absolute differences across the three
/// vector components. View height and step use absolute tolerances. The
/// `delta_angles` field, trigger resynchronization marker, and any host-specific
/// replay metadata are not movement parity fields and are therefore not compared.
/// Exact fields include grounded state, flags, `pm_time`, water level, ladder,
/// event vectors, touch vectors, and max-Z bounding height.
///
/// `tick` is copied unchanged into the returned [`TickDiff`]; it should normally be
/// the zero-based index of the tick in the source result slices.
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

/// Complete per-tick comparison of two movement result sequences.
///
/// `diffs` contains one entry for each paired tick, even when the sequences are
/// equal, so consumers can calculate maximum error and time-binned statistics.
/// `length_mismatch` is `None` only when both sides contain the same number of ticks.
#[derive(Clone, Debug, PartialEq)]
pub struct Comparison {
    /// Zero-based per-tick differences, in tick order.
    pub diffs: Vec<TickDiff>,
    /// Tick-count mismatch as `(rust_len, legacy_len)`.
    /// `Some` means at least one side stopped before the other; only the paired
    /// prefix is present in `diffs`.
    pub length_mismatch: Option<(usize, usize)>,
}

impl Comparison {
    /// Returns the first tick whose [`TickDiff::fields`] list is not empty.
    ///
    /// The tick index is still valid when the tick lists have unequal lengths,
    /// although a length mismatch alone is reported by [`Self::length_mismatch`]
    /// and does not create a [`TickDiff`] field.
    pub fn first_divergence(&self) -> Option<&TickDiff> {
        self.diffs.iter().find(|d| !d.fields.is_empty())
    }

    /// Counts ticks that contain at least one field outside tolerance or exact mismatch.
    ///
    /// This count excludes a mere sequence-length mismatch.
    pub fn diverged_ticks(&self) -> usize {
        self.diffs.iter().filter(|d| !d.fields.is_empty()).count()
    }

    /// Reports whether the sequences are length-compatible and no paired tick diverges.
    ///
    /// It does not inspect replay determinism or trace-log classification; those
    /// checks are represented separately by [`Report::passed`].
    pub fn passed(&self) -> bool {
        self.length_mismatch.is_none() && self.first_divergence().is_none()
    }

    /// Returns the largest per-tick origin component error, or `0.0` for no paired ticks.
    ///
    /// The result is in world units and is the maximum of all entries in `diffs`,
    /// not a normative bound and not a test of [`Tolerances::position`].
    pub fn max_position_error(&self) -> f32 {
        self.diffs
            .iter()
            .map(|d| d.position_error)
            .fold(0.0, f32::max)
    }

    /// Returns the largest per-tick velocity component error, or `0.0` for no paired ticks.
    ///
    /// The result is in world units per second and is not a norm or tolerance verdict.
    pub fn max_velocity_error(&self) -> f32 {
        self.diffs
            .iter()
            .map(|d| d.velocity_error)
            .fold(0.0, f32::max)
    }
}

/// Compares all paired Rust and legacy ticks using `tol`.
///
/// The Rust and legacy slices are zipped without padding. If their lengths differ,
/// `diffs` covers the shared prefix and `length_mismatch` records
/// `(rust.len(), legacy.len())`. The result is deterministic and has no I/O,
/// allocation of nondeterministic state, or host clock dependence.
///
/// # Example
///
/// A small sub-tolerance origin difference passes; an exact invariant or a large
/// trajectory difference would add a [`Field`] entry.
///
/// ```
/// use qf_math::Vec3;
/// use qf_sim::compare::{compare, Tolerances};
/// use qf_sim::recording::TickResult;
///
/// fn tick(x: f32) -> TickResult {
///     TickResult {
///         origin: Vec3::new(x, 0.0, 24.0),
///         velocity: Vec3::new(320.0, 0.0, 0.0),
///         grounded: true,
///         flags: 4,
///         pm_time: 0,
///         view_height: 22.0,
///         maxs_z: 40.0,
///         delta_angles: [0; 3],
///         water_level: 0,
///         ladder: false,
///         step: 0.0,
///         trigger: false,
///         events: Vec::new(),
///         touches: Vec::new(),
///     }
/// }
///
/// let rust = [tick(100.02)];
/// let legacy = [tick(100.0)];
/// let comparison = compare(&rust, &legacy, &Tolerances::default());
///
/// assert!(comparison.passed());
/// assert_eq!(comparison.first_divergence(), None);
/// ```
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

/// Finds the first tick where two result lists are not bit-for-bit identical.
///
/// The comparison is positional and uses Rust's [`std::cmp::PartialEq`] implementation for
/// [`TickResult`]. It therefore detects differences in every recorded state field,
/// including floating-point values, rather than applying [`Tolerances`].
///
/// If either slice is shorter, the first missing index is reported as a mismatch
/// at `min(a.len(), b.len())`. A shared prefix is examined first, so unequal
/// lengths are not mistaken for an immediate mismatch unless no earlier paired
/// tick differs.
///
/// # Example
///
/// ```
/// use qf_math::Vec3;
/// use qf_sim::compare::first_exact_mismatch;
/// use qf_sim::recording::TickResult;
///
/// fn tick(x: f32) -> TickResult {
///     TickResult {
///         origin: Vec3::new(x, 0.0, 24.0),
///         velocity: Vec3::new(320.0, 0.0, 0.0),
///         grounded: true,
///         flags: 4,
///         pm_time: 0,
///         view_height: 22.0,
///         maxs_z: 40.0,
///         delta_angles: [0; 3],
///         water_level: 0,
///         ladder: false,
///         step: 0.0,
///         trigger: false,
///         events: Vec::new(),
///         touches: Vec::new(),
///     }
/// }
///
/// let a = [tick(1.0), tick(2.0)];
/// let b = [tick(1.0), tick(2.0)];
/// assert_eq!(first_exact_mismatch(&a, &b), None);
///
/// let b = [tick(1.0), tick(2.01)];
/// assert_eq!(first_exact_mismatch(&a, &b), Some(1));
/// ```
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

/// Re-exports divergence classification and stable cause labels.
pub use classify::{Cause, classify};
/// Re-exports the complete report input/output structure.
pub use report::Report;
/// Re-exports trace-log recording, parsing, and text serialization types/functions.
pub use trace_log::{LoggingWorld, TraceCall, parse_trace_log, trace_log_to_text};
