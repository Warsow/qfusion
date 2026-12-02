use std::cell::{Cell, RefCell};
use std::fmt::Write as _;

use crate::movement::pmove::{PmTrace, PmoveWorld};
use qf_math::Vec3;

/// One logged collision query.
#[derive(Clone, Debug, PartialEq)]
pub enum TraceCall {
    /// A swept player box or zero-sized point/box trace.
    ///
    /// `mins` and `maxs` are the box-relative bounds in world units. `mask`
    /// selects the content bits, and `result` is the collision answer returned
    /// by the wrapped world.
    Box {
        /// Trace origin before the sweep.
        start: Vec3,
        /// Box minimum relative to `start`, in world units.
        mins: Vec3,
        /// Box maximum relative to `start`, in world units.
        maxs: Vec3,
        /// Requested trace endpoint in world units.
        end: Vec3,
        /// Content-mask bits supplied to the collision world.
        mask: u32,
        /// Collision fraction, endpoint, plane, flags, contents, entity and solid state.
        result: PmTrace,
    },
    /// A point contents query, expressed at one world-space position.
    Point {
        /// Position of the contents sample in world units.
        point: Vec3,
        /// Content bits reported at `point`.
        contents: u32,
    },
}

/// Collision world wrapper that records selected tick queries for divergence analysis.
///
/// `LoggingWorld` forwards every [`PmoveWorld`] operation unchanged to `inner`
/// and appends a [`TraceCall`] only while the current tick is in the inclusive
/// `first..=last` window. It does not alter fractions, endpoints, contents,
/// entity IDs, or player-entity classification; it is suitable for recording
/// replay traces without changing movement behavior.
pub struct LoggingWorld<'a, W: PmoveWorld> {
    inner: &'a W,
    tick: Cell<usize>,
    log: RefCell<Vec<(usize, TraceCall)>>,
    window: (usize, usize),
}

impl<'a, W: PmoveWorld> LoggingWorld<'a, W> {
    /// Creates a logger over `inner`.
    ///
    /// Only ticks set with [`Self::set_tick`] whose index is in the inclusive
    /// `first..=last` range are retained. Calls outside the range are forwarded
    /// with no allocation to the internal log.
    pub fn new(inner: &'a W, first: usize, last: usize) -> Self {
        Self {
            inner,
            tick: Cell::new(0),
            log: RefCell::new(Vec::new()),
            window: (first, last),
        }
    }

    /// Selects the tick index attached to subsequent collision calls.
    ///
    /// The caller should set this before each replay tick. It does not rescale
    /// the tick or imply that an entire fixed-duration frame is represented.
    pub fn set_tick(&self, tick: usize) {
        self.tick.set(tick);
    }

    /// Stops logging and returns the ordered `(tick, TraceCall)` records.
    ///
    /// The records retain call order within each logged tick and exclude calls
    /// made outside the construction window. Consuming the logger does not modify
    /// or call `inner`.
    pub fn into_log(self) -> Vec<(usize, TraceCall)> {
        self.log.into_inner()
    }

    fn logging(&self) -> bool {
        (self.window.0..=self.window.1).contains(&self.tick.get())
    }
}

impl<W: PmoveWorld> PmoveWorld for LoggingWorld<'_, W> {
    /// Forwards a box trace to `inner` and logs the query/result if current tick is selected.
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let result = self.inner.trace(start, mins, maxs, end, mask);
        if self.logging() {
            self.log.borrow_mut().push((
                self.tick.get(),
                TraceCall::Box {
                    start,
                    mins,
                    maxs,
                    end,
                    mask,
                    result,
                },
            ));
        }
        result
    }

    /// Forwards a point contents query and logs the returned bits if selected.
    fn point_contents(&self, point: Vec3) -> u32 {
        let contents = self.inner.point_contents(point);
        if self.logging() {
            self.log
                .borrow_mut()
                .push((self.tick.get(), TraceCall::Point { point, contents }));
        }
        contents
    }

    /// Delegates player-entity classification to `inner` without logging.
    fn is_player_entity(&self, entity: i32) -> bool {
        self.inner.is_player_entity(entity)
    }
}

/// Text form of the trace log, shared with the legacy `pmove_replay` tool:
///
/// ```text
/// T <tick> <start xyz> <mins xyz> <maxs xyz> <end xyz> <mask> <fraction> <endpos xyz>
///   <normal xyz> <startsolid> <allsolid> <surface flags> <contents> <entity>
/// P <tick> <point xyz> <contents>
/// ```
///
/// Vectors are emitted as three decimal whitespace-separated components and
/// booleans as `0` or `1`. The function is deterministic and does not include
/// headers, comments, or blank lines between calls.
pub fn trace_log_to_text(log: &[(usize, TraceCall)]) -> String {
    let mut out = String::new();
    for (tick, call) in log {
        match call {
            TraceCall::Box {
                start,
                mins,
                maxs,
                end,
                mask,
                result: r,
            } => {
                let _ = writeln!(
                    out,
                    "T {tick} {} {} {} {} {mask} {} {} {} {} {} {} {} {}",
                    join(start),
                    join(mins),
                    join(maxs),
                    join(end),
                    r.fraction,
                    join(&r.end_position),
                    join(&r.plane_normal),
                    u8::from(r.start_solid),
                    u8::from(r.all_solid),
                    r.surface_flags,
                    r.contents,
                    r.entity,
                );
            }
            TraceCall::Point { point, contents } => {
                let _ = writeln!(out, "P {tick} {} {contents}", join(point));
            }
        }
    }
    out
}

fn join(v: &Vec3) -> String {
    format!("{} {} {}", v[0], v[1], v[2])
}

struct Tokens<'a> {
    it: std::str::SplitWhitespace<'a>,
    line: usize,
}

impl Tokens<'_> {
    fn parse<T: std::str::FromStr>(&mut self, what: &str) -> Result<T, String> {
        self.it
            .next()
            .and_then(|token| token.parse().ok())
            .ok_or_else(|| format!("trace log line {}: bad or missing {what}", self.line))
    }

    fn vec3(&mut self, what: &str) -> Result<Vec3, String> {
        Ok(Vec3::new(
            self.parse(what)?,
            self.parse(what)?,
            self.parse(what)?,
        ))
    }
}

/// Parses the text trace format produced by [`trace_log_to_text`].
///
/// Blank lines and lines beginning with `#` are ignored. Each remaining line
/// must begin with `T` (a box trace) or `P` (a point contents query), followed
/// by the tick and fields described by [`trace_log_to_text`]. Numeric parse
/// failures and unknown record kinds return a source-line-specific error string.
///
/// # Example
///
/// A point-query record round-trips without changing tick, position, or contents.
///
/// ```
/// use qf_math::Vec3;
/// use qf_sim::compare::{
///     TraceCall, parse_trace_log, trace_log_to_text,
/// };
///
/// let original = vec![(
///     7,
///     TraceCall::Point {
///         point: Vec3::new(100.0, -20.0, 24.0),
///         contents: 32,
///     },
/// )];
/// let text = trace_log_to_text(&original);
/// let parsed = parse_trace_log(&text).expect("generated text is valid");
/// assert_eq!(parsed, original);
/// ```
pub fn parse_trace_log(text: &str) -> Result<Vec<(usize, TraceCall)>, String> {
    let mut out = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let mut it = line.split_whitespace();
        let kind = it.next().unwrap_or("");
        let mut t = Tokens {
            it,
            line: index + 1,
        };
        let tick: usize = t.parse("tick")?;
        match kind {
            "T" => {
                let start = t.vec3("start")?;
                let mins = t.vec3("mins")?;
                let maxs = t.vec3("maxs")?;
                let end = t.vec3("end")?;
                let mask = t.parse("mask")?;
                let fraction = t.parse("fraction")?;
                let end_position = t.vec3("endpos")?;
                let plane_normal = t.vec3("normal")?;
                let start_solid = t.parse::<u8>("startsolid")? != 0;
                let all_solid = t.parse::<u8>("allsolid")? != 0;
                let surface_flags = t.parse("surface")?;
                let contents = t.parse("contents")?;
                let entity = t.parse("entity")?;
                out.push((
                    tick,
                    TraceCall::Box {
                        start,
                        mins,
                        maxs,
                        end,
                        mask,
                        result: PmTrace {
                            fraction,
                            end_position,
                            plane_normal,
                            surface_flags,
                            contents,
                            entity,
                            start_solid,
                            all_solid,
                        },
                    },
                ));
            }
            "P" => {
                let point = t.vec3("point")?;
                let contents = t.parse("contents")?;
                out.push((tick, TraceCall::Point { point, contents }));
            }
            _ => return Err(format!("trace log line {}: unknown record kind", index + 1)),
        }
    }
    Ok(out)
}
