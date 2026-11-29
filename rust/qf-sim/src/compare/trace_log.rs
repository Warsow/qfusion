use std::cell::{Cell, RefCell};
use std::fmt::Write as _;

use crate::movement::pmove::{PmTrace, PmoveWorld};
use qf_math::Vec3;

/// One logged collision query.
#[derive(Clone, Debug, PartialEq)]
pub enum TraceCall {
    Box {
        start: Vec3,
        mins: Vec3,
        maxs: Vec3,
        end: Vec3,
        mask: u32,
        result: PmTrace,
    },
    Point {
        point: Vec3,
        contents: u32,
    },
}

/// Collision world wrapper that records every query for divergence analysis.
pub struct LoggingWorld<'a, W: PmoveWorld> {
    inner: &'a W,
    tick: Cell<usize>,
    log: RefCell<Vec<(usize, TraceCall)>>,
    window: (usize, usize),
}

impl<'a, W: PmoveWorld> LoggingWorld<'a, W> {
    /// Logs the queries of ticks in `first..=last`.
    pub fn new(inner: &'a W, first: usize, last: usize) -> Self {
        Self {
            inner,
            tick: Cell::new(0),
            log: RefCell::new(Vec::new()),
            window: (first, last),
        }
    }

    pub fn set_tick(&self, tick: usize) {
        self.tick.set(tick);
    }

    pub fn into_log(self) -> Vec<(usize, TraceCall)> {
        self.log.into_inner()
    }

    fn logging(&self) -> bool {
        (self.window.0..=self.window.1).contains(&self.tick.get())
    }
}

impl<W: PmoveWorld> PmoveWorld for LoggingWorld<'_, W> {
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

    fn point_contents(&self, point: Vec3) -> u32 {
        let contents = self.inner.point_contents(point);
        if self.logging() {
            self.log
                .borrow_mut()
                .push((self.tick.get(), TraceCall::Point { point, contents }));
        }
        contents
    }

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
