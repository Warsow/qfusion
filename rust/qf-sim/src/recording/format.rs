//! Text serialization and parsing for version 1 movement recordings.
//!
//! A recording starts with the magic format name and version, followed by map identity,
//! tick rate, touch-hook, generator, initial movement state, statistics, and an exact
//! tick-column header. Tick rows are ordered CSV-like records: the zero-based row index
//! is the tick index, command columns hold the exact legacy command sent to `pmove` (normally
//! `msec = 8` for a 125 Hz recording),
//! and result columns hold the movement-visible state after that command.
//!
//! Text fields use Rust float round-trip formatting and require finite `f32` values in
//! tick rows. Event and touch lists use semicolon separators. The row's serialized
//! leading tick index is written for readability, but the parser does not validate it
//! against the row position.
//! [`crate::recording::Recording::from_text`]
//! rejects unsupported versions, unknown keys, unexpected columns, malformed values,
//! non-finite floats, and a mismatch between the declared and actual tick count.

use std::fmt::{self, Write as _};

use crate::movement::pmove::{PmoveCommand, PmoveState, PmoveStats};
use qf_math::Vec3;

use super::{
    FORMAT_NAME, FORMAT_VERSION, InitialState, MapIdentity, Recording, TickRecord, TickResult,
};

/// Exact ordered CSV header for each tick row in format version 1.
///
/// The text parser requires this string after `tick_columns`; renaming or reordering a column
/// makes a recording unsupported instead of silently shifting fields.
pub const TICK_COLUMNS: &str = "tick,msec,buttons,forward,side,up,angle0,angle1,angle2,x,y,z,vx,vy,vz,grounded,flags,pm_time,view_height,maxs_z,delta0,delta1,delta2,water_level,ladder,step,trigger,events,touches";

/// Error encountered while parsing a movement recording from text.
///
/// `line` identifies the source line when known, and `message` describes the rejected field,
/// row, or format invariant. Header-level tick-count mismatches use line zero because no
/// particular row can be blamed.
#[derive(Debug, PartialEq, Eq)]
pub struct ParseError {
    /// Source line number, or zero for an aggregate header/tick-count mismatch.
    pub line: usize,
    /// Human-readable description of the parse failure.
    pub message: String,
}

impl fmt::Display for ParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "recording line {}: {}", self.line, self.message)
    }
}

impl std::error::Error for ParseError {}

fn join<T: fmt::Display>(values: &[T]) -> String {
    let mut out = String::new();
    for (index, value) in values.iter().enumerate() {
        if index > 0 {
            out.push(' ');
        }
        let _ = write!(out, "{value}");
    }
    out
}

impl Recording {
    /// Serializes this recording to the versioned movement-recording text format.
    ///
    /// Header values are written first, followed by the exact `TICK_COLUMNS` header and one
    /// comma-separated row per tick. `f32` values use Rust's shortest round-trip formatting;
    /// events and touched entity IDs use semicolon-separated `id:parameter` and `id` lists.
    /// This method does not revalidate the tick count or map identity.
    pub fn to_text(&self) -> String {
        let s = &self.initial.state;
        let mut out = String::new();
        let _ = writeln!(out, "{FORMAT_NAME} {FORMAT_VERSION}");
        let _ = writeln!(out, "map_name {}", self.map.name);
        let _ = writeln!(out, "map_entry {}", self.map.entry);
        let _ = writeln!(out, "map_size {}", self.map.size);
        let _ = writeln!(out, "map_fnv1a64 {:016x}", self.map.fnv1a64);
        let _ = writeln!(out, "tick_rate_hz {}", self.tick_rate_hz);
        let _ = writeln!(out, "touch_hook {}", u8::from(self.touch_hook));
        let _ = writeln!(out, "generator {}", self.generator);
        let _ = writeln!(out, "start_origin {}", join(&s.origin.to_array()));
        let _ = writeln!(out, "start_velocity {}", join(&s.velocity.to_array()));
        let _ = writeln!(out, "start_view_angles {}", join(&s.view_angles.to_array()));
        let _ = writeln!(out, "start_view_height {}", s.view_height);
        let _ = writeln!(out, "start_mins {}", join(&s.mins.to_array()));
        let _ = writeln!(out, "start_maxs {}", join(&s.maxs.to_array()));
        let _ = writeln!(out, "start_flags {}", s.flags);
        let _ = writeln!(out, "start_pm_time {}", s.pm_time);
        let _ = writeln!(out, "start_gravity {}", s.gravity);
        let _ = writeln!(out, "start_delta_angles {}", join(&s.delta_angles));
        for (name, value) in stat_fields(&s.stats) {
            let _ = writeln!(out, "stat_{name} {value}");
        }
        let _ = writeln!(out, "ticks {}", self.ticks.len());
        let _ = writeln!(out, "tick_columns {TICK_COLUMNS}");
        for (index, tick) in self.ticks.iter().enumerate() {
            let c = &tick.command;
            let r = &tick.result;
            let events: Vec<String> = r.events.iter().map(|(id, p)| format!("{id}:{p}")).collect();
            let touches: Vec<String> = r.touches.iter().map(i32::to_string).collect();
            let _ = writeln!(
                out,
                "{index},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{},{}",
                c.msec,
                c.buttons,
                c.forward_move,
                c.side_move,
                c.up_move,
                c.angles[0],
                c.angles[1],
                c.angles[2],
                r.origin[0],
                r.origin[1],
                r.origin[2],
                r.velocity[0],
                r.velocity[1],
                r.velocity[2],
                u8::from(r.grounded),
                r.flags,
                r.pm_time,
                r.view_height,
                r.maxs_z,
                r.delta_angles[0],
                r.delta_angles[1],
                r.delta_angles[2],
                r.water_level,
                u8::from(r.ladder),
                r.step,
                u8::from(r.trigger),
                events.join(";"),
                touches.join(";"),
            );
        }
        out
    }

    /// Parses and validates a versioned movement recording from text.
    ///
    /// Empty lines and comments beginning with `#` are ignored anywhere in the text. The first
    /// non-comment line must begin with [`crate::recording::FORMAT_NAME`] and the exact
    /// [`crate::recording::FORMAT_VERSION`].
    /// Header fields and every tick row are parsed according to
    /// [`crate::recording::TICK_COLUMNS`]; unknown keys,
    /// unsupported versions, invalid numbers, non-finite tick-row `f32` values, unexpected
    /// columns, and malformed events or touches are rejected.
    /// `start_view_height` uses an ordinary `f32` parser and is not separately checked for
    /// finiteness; vector header fields use `Vec3::parse`, which rejects non-finite components.
    /// Header `touch_hook` accepts `"1"` as true and every other text value as false; it is
    /// not range-checked. In tick rows, grounded/ladder/trigger values are numeric `u8`
    /// fields where every nonzero value becomes `true`.
    ///
    /// The final invariant is that the `ticks` header count equals the number of parsed rows.
    /// A successful parse has the same public values that
    /// [`crate::recording::Recording::to_text`] emits when
    /// serializing a valid recording.
    ///
    /// # Errors
    ///
    /// Returns [`crate::recording::ParseError`] containing the source line and a specific reason for every
    /// malformed, unsupported, or inconsistent recording.
    pub fn from_text(text: &str) -> Result<Self, ParseError> {
        let mut lines = text.lines().enumerate().map(|(i, l)| (i + 1, l.trim()));
        let err = |line: usize, message: String| ParseError { line, message };
        let (line, magic) = lines
            .find(|(_, l)| !l.is_empty() && !l.starts_with('#'))
            .ok_or_else(|| err(1, "empty recording".into()))?;
        let mut parts = magic.split_whitespace();
        if parts.next() != Some(FORMAT_NAME) {
            return Err(err(line, format!("not a {FORMAT_NAME} file")));
        }
        let version: u32 = parts
            .next()
            .and_then(|v| v.parse().ok())
            .ok_or_else(|| err(line, "missing format version".into()))?;
        if version != FORMAT_VERSION {
            return Err(err(
                line,
                format!("unsupported format version {version}, expected {FORMAT_VERSION}"),
            ));
        }

        let mut state = PmoveState::new(Vec3::ZERO);
        state.stats = PmoveStats::default();
        let mut map = MapIdentity::default();
        let mut tick_rate_hz = 125;
        let mut touch_hook = true;
        let mut generator = String::new();
        let mut expected_ticks = None;
        let mut ticks = Vec::new();
        let mut in_ticks = false;

        for (line, text) in lines {
            if text.is_empty() || text.starts_with('#') {
                continue;
            }
            if in_ticks {
                ticks.push(parse_tick(text).map_err(|m| err(line, m))?);
                continue;
            }
            let (key, value) = text.split_once(' ').unwrap_or((text, ""));
            let value = value.trim();
            let bad = |what: &str| err(line, format!("invalid {what}: {value:?}"));
            match key {
                "map_name" => map.name = value.to_string(),
                "map_entry" => map.entry = value.to_string(),
                "map_size" => map.size = value.parse().map_err(|_| bad(key))?,
                "map_fnv1a64" => {
                    map.fnv1a64 = u64::from_str_radix(value, 16).map_err(|_| bad(key))?;
                }
                "tick_rate_hz" => tick_rate_hz = value.parse().map_err(|_| bad(key))?,
                "touch_hook" => touch_hook = value == "1",
                "generator" => generator = value.to_string(),
                "start_origin" => state.origin = Vec3::parse(value).ok_or_else(|| bad(key))?,
                "start_velocity" => state.velocity = Vec3::parse(value).ok_or_else(|| bad(key))?,
                "start_view_angles" => {
                    state.view_angles = Vec3::parse(value).ok_or_else(|| bad(key))?
                }
                "start_view_height" => state.view_height = value.parse().map_err(|_| bad(key))?,
                "start_mins" => state.mins = Vec3::parse(value).ok_or_else(|| bad(key))?,
                "start_maxs" => state.maxs = Vec3::parse(value).ok_or_else(|| bad(key))?,
                "start_flags" => state.flags = value.parse().map_err(|_| bad(key))?,
                "start_pm_time" => state.pm_time = value.parse().map_err(|_| bad(key))?,
                "start_gravity" => state.gravity = value.parse().map_err(|_| bad(key))?,
                "start_delta_angles" => {
                    let v: Vec<i16> = value
                        .split_whitespace()
                        .map(|p| p.parse().map_err(|_| bad(key)))
                        .collect::<Result<_, _>>()?;
                    state.delta_angles = v.try_into().map_err(|_| bad(key))?;
                }
                "ticks" => expected_ticks = Some(value.parse::<usize>().map_err(|_| bad(key))?),
                "tick_columns" => {
                    if value != TICK_COLUMNS {
                        return Err(err(line, "unexpected tick columns for this version".into()));
                    }
                    in_ticks = true;
                }
                _ => match key.strip_prefix("stat_") {
                    Some(name) => {
                        let parsed: i32 = value.parse().map_err(|_| bad(key))?;
                        if !set_stat(&mut state.stats, name, parsed) {
                            return Err(err(line, format!("unknown stat {name}")));
                        }
                    }
                    None => return Err(err(line, format!("unknown key {key}"))),
                },
            }
        }
        if expected_ticks != Some(ticks.len()) {
            return Err(err(
                0,
                format!(
                    "header declares {expected_ticks:?} ticks but {} rows were found",
                    ticks.len()
                ),
            ));
        }
        Ok(Self {
            map,
            tick_rate_hz,
            touch_hook,
            generator,
            initial: InitialState { state },
            ticks,
        })
    }
}

fn stat_fields(stats: &PmoveStats) -> [(&'static str, i32); 14] {
    [
        ("features", stats.features as i32),
        ("no_user_control", stats.no_user_control),
        ("knockback", stats.knockback),
        ("crouch_time", stats.crouch_time),
        ("zoom_time", stats.zoom_time),
        ("dash_time", stats.dash_time),
        ("wall_jump_time", stats.wall_jump_time),
        ("no_auto_attack", stats.no_auto_attack),
        ("stun", stats.stun),
        ("max_speed", stats.max_speed),
        ("jump_speed", stats.jump_speed),
        ("dash_speed", stats.dash_speed),
        ("forward_time", stats.forward_time),
        ("crouch_slide_time", stats.crouch_slide_time),
    ]
}

fn set_stat(stats: &mut PmoveStats, name: &str, value: i32) -> bool {
    match name {
        "features" => stats.features = value as u32,
        "no_user_control" => stats.no_user_control = value,
        "knockback" => stats.knockback = value,
        "crouch_time" => stats.crouch_time = value,
        "zoom_time" => stats.zoom_time = value,
        "dash_time" => stats.dash_time = value,
        "wall_jump_time" => stats.wall_jump_time = value,
        "no_auto_attack" => stats.no_auto_attack = value,
        "stun" => stats.stun = value,
        "max_speed" => stats.max_speed = value,
        "jump_speed" => stats.jump_speed = value,
        "dash_speed" => stats.dash_speed = value,
        "forward_time" => stats.forward_time = value,
        "crouch_slide_time" => stats.crouch_slide_time = value,
        _ => return false,
    }
    true
}

fn parse_tick(text: &str) -> Result<TickRecord, String> {
    let fields: Vec<&str> = text.split(',').collect();
    if fields.len() != TICK_COLUMNS.split(',').count() {
        return Err(format!("expected 29 columns, found {}", fields.len()));
    }
    fn num<T: std::str::FromStr>(fields: &[&str], index: usize) -> Result<T, String> {
        fields[index]
            .parse()
            .map_err(|_| format!("invalid column {index}: {:?}", fields[index]))
    }
    fn float(fields: &[&str], index: usize) -> Result<f32, String> {
        let value: f32 = num(fields, index)?;
        if value.is_finite() {
            Ok(value)
        } else {
            Err(format!("non-finite column {index}"))
        }
    }
    let pairs = |field: &str| -> Result<Vec<(i32, i32)>, String> {
        if field.is_empty() {
            return Ok(Vec::new());
        }
        field
            .split(';')
            .map(|item| {
                let (id, parameter) = item
                    .split_once(':')
                    .ok_or_else(|| format!("invalid event {item:?}"))?;
                Ok((
                    id.parse().map_err(|_| format!("invalid event {item:?}"))?,
                    parameter
                        .parse()
                        .map_err(|_| format!("invalid event {item:?}"))?,
                ))
            })
            .collect()
    };
    let touches = if fields[28].is_empty() {
        Vec::new()
    } else {
        fields[28]
            .split(';')
            .map(|t| t.parse().map_err(|_| format!("invalid touch {t:?}")))
            .collect::<Result<_, _>>()?
    };
    Ok(TickRecord {
        command: PmoveCommand {
            msec: num(&fields, 1)?,
            buttons: num(&fields, 2)?,
            forward_move: num(&fields, 3)?,
            side_move: num(&fields, 4)?,
            up_move: num(&fields, 5)?,
            angles: [num(&fields, 6)?, num(&fields, 7)?, num(&fields, 8)?],
        },
        result: TickResult {
            origin: Vec3::new(float(&fields, 9)?, float(&fields, 10)?, float(&fields, 11)?),
            velocity: Vec3::new(
                float(&fields, 12)?,
                float(&fields, 13)?,
                float(&fields, 14)?,
            ),
            grounded: num::<u8>(&fields, 15)? != 0,
            flags: num(&fields, 16)?,
            pm_time: num(&fields, 17)?,
            view_height: float(&fields, 18)?,
            maxs_z: float(&fields, 19)?,
            delta_angles: [num(&fields, 20)?, num(&fields, 21)?, num(&fields, 22)?],
            water_level: num(&fields, 23)?,
            ladder: num::<u8>(&fields, 24)? != 0,
            step: float(&fields, 25)?,
            trigger: num::<u8>(&fields, 26)? != 0,
            events: pairs(fields[27])?,
            touches,
        },
    })
}
