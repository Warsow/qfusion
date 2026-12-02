use std::fmt;

use qf_math::Vec3;

use super::{POINT_CONTENTS_MASK, TickDiff, Tolerances, TraceCall, max_abs_diff};

/// Why two traces first differ.
#[derive(Clone, Debug, PartialEq)]
pub enum Cause {
    /// Both sides asked the same collision question and got different answers.
    Collision {
        /// Zero-based index of the mismatching collision query in this tick.
        call: usize,
        /// Human-readable description of the differing collision answer or fields.
        detail: String,
    },
    /// The collision queries differ, so the movement code took a different path.
    ControlFlow {
        /// Zero-based index of the first differing or extra collision query.
        call: usize,
        /// Human-readable description of the query or control-flow difference.
        detail: String,
    },
    /// Every collision query matched yet the state differs: arithmetic or bookkeeping.
    Integration {
        /// Human-readable summary of the remaining tick-state divergence.
        detail: String,
    },
    /// No trace data available to decide.
    Unknown,
}

impl Cause {
    /// Returns a stable, lowercase category name for reports and machine-readable output.
    ///
    /// The names are `collision`, `integration (control flow)`, `integration`,
    /// and `unknown`. They describe the strongest evidence found, not a guarantee
    /// that another implementation is at fault.
    pub fn kind(&self) -> &'static str {
        match self {
            Self::Collision { .. } => "collision",
            Self::ControlFlow { .. } => "integration (control flow)",
            Self::Integration { .. } => "integration",
            Self::Unknown => "unknown",
        }
    }
}

impl fmt::Display for Cause {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Collision { call, detail } => {
                write!(f, "collision mismatch at trace call #{call}: {detail}")
            }
            Self::ControlFlow { call, detail } => {
                write!(
                    f,
                    "movement took a different path at trace call #{call}: {detail}"
                )
            }
            Self::Integration { detail } => {
                write!(
                    f,
                    "identical collision queries, different integration: {detail}"
                )
            }
            Self::Unknown => write!(f, "no trace data to classify the divergence"),
        }
    }
}

fn near(a: Vec3, b: Vec3, tol: f32) -> bool {
    max_abs_diff(a, b) <= tol
}

/// Compares the collision calls of the divergence tick on both sides, in order.
///
/// Box traces are compared as queries and then as answers. A trace or point-query
/// position that differs more than `tol.position` is interpreted as control-flow
/// divergence. Point contents are compared only after the movement-relevant
/// point-query `POINT_CONTENTS_MASK` bits are selected. Box fractions are checked against
/// a distance-scaled tolerance, endpoints against `tol.position`, and plane normals
/// against `tol.normal`; solid/contents metadata remains exact as appropriate.
///
/// The function is intended for parity diagnosis, not as a proof of engine
/// correctness. It performs deterministic ordered analysis and has no I/O or
/// nondeterministic fallback. If both logs have calls but are query-compatible,
/// it falls back to integration; if logs contain no calls, it returns
/// [`Cause::Unknown`].
pub fn classify(
    rust: &[TraceCall],
    legacy: &[TraceCall],
    diff: &TickDiff,
    tol: &Tolerances,
) -> Cause {
    if rust.is_empty() && legacy.is_empty() {
        return Cause::Unknown;
    }
    for (index, (r, l)) in rust.iter().zip(legacy).enumerate() {
        match (r, l) {
            (
                TraceCall::Box {
                    start: rs,
                    mins: rmin,
                    maxs: rmax,
                    end: re,
                    mask: rm,
                    result: rr,
                },
                TraceCall::Box {
                    start: ls,
                    mins: lmin,
                    maxs: lmax,
                    end: le,
                    mask: lm,
                    result: lr,
                },
            ) => {
                let same_query = near(*rs, *ls, tol.position)
                    && near(*re, *le, tol.position)
                    && near(*rmin, *lmin, tol.position)
                    && near(*rmax, *lmax, tol.position)
                    && rm == lm;
                if !same_query {
                    return Cause::ControlFlow {
                        call: index,
                        detail: format!(
                            "rust trace {rs:?}->{re:?} mask {rm:#x}, legacy {ls:?}->{le:?} mask {lm:#x}"
                        ),
                    };
                }
                let same_answer = rr.start_solid == lr.start_solid
                    && rr.all_solid == lr.all_solid
                    && (rr.fraction - lr.fraction).abs() * rs.distance(*re) <= tol.position
                    && near(rr.end_position, lr.end_position, tol.position)
                    && (rr.fraction >= 1.0 && lr.fraction >= 1.0
                        || near(rr.plane_normal, lr.plane_normal, tol.normal)
                            && rr.surface_flags == lr.surface_flags
                            && rr.contents == lr.contents);
                if !same_answer {
                    return Cause::Collision {
                        call: index,
                        detail: format!(
                            "trace {rs:?}->{re:?}: rust fraction {} end {:?} normal {:?} solid {}/{}, legacy fraction {} end {:?} normal {:?} solid {}/{}",
                            rr.fraction,
                            rr.end_position,
                            rr.plane_normal,
                            rr.start_solid,
                            rr.all_solid,
                            lr.fraction,
                            lr.end_position,
                            lr.plane_normal,
                            lr.start_solid,
                            lr.all_solid
                        ),
                    };
                }
            }
            (
                TraceCall::Point {
                    point: rp,
                    contents: rc,
                },
                TraceCall::Point {
                    point: lp,
                    contents: lc,
                },
            ) => {
                if !near(*rp, *lp, tol.position) {
                    return Cause::ControlFlow {
                        call: index,
                        detail: format!("rust point {rp:?}, legacy point {lp:?}"),
                    };
                }
                if rc & POINT_CONTENTS_MASK != lc & POINT_CONTENTS_MASK {
                    return Cause::Collision {
                        call: index,
                        detail: format!("point contents at {rp:?}: rust {rc:#x}, legacy {lc:#x}"),
                    };
                }
            }
            _ => {
                return Cause::ControlFlow {
                    call: index,
                    detail: "different kinds of collision query".into(),
                };
            }
        }
    }
    if rust.len() != legacy.len() {
        return Cause::ControlFlow {
            call: rust.len().min(legacy.len()),
            detail: format!(
                "rust made {} collision queries, legacy {}",
                rust.len(),
                legacy.len()
            ),
        };
    }
    Cause::Integration {
        detail: diff
            .fields
            .iter()
            .map(|f| f.name())
            .collect::<Vec<_>>()
            .join(", "),
    }
}
