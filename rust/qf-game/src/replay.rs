//! Input-log recording and replay of a [`crate::host::GameHost`] match.
//!
//! [`crate::replay::GameLog`] stores only what enters the game from outside: the seed, the script
//! hash, joins, team changes, commands, damage, player motion and tick boundaries,
//! plus a [`crate::host::GameHost::state_hash`] checkpoint every N ticks. No state is stored;
//! [`crate::replay::GameLog::replay`] re-runs the host and checks reached
//! checkpoints, reporting the first differing hash.
//!
//! The text format is line based and versioned (`qfusion-game-recording 1`).
//! Floats use Rust's debug formatting, which round-trips finite values; NaN
//! payload bits are not preserved. Command text is hex encoded. This is an
//! internal test/debug tool, not a player-facing demo format.

use std::fmt::{self, Write as _};

use qf_math::Vec3;

use super::host::{GameError, GameHost, TICK_MS};
use qf_sim::combat::player::Team;

/// Text-format identifier for replay recordings.
///
/// The serializer writes this exact name followed by [`crate::replay::FORMAT_VERSION`] in the first
/// line.
pub const FORMAT_NAME: &str = "qfusion-game-recording";

/// Text-format schema version emitted and accepted by this module.
pub const FORMAT_VERSION: u32 = 1;

/// Compute the FNV-1a 64-bit hash of `bytes`.
///
/// This module uses the offset basis `0xcbf29ce484222325` and prime
/// `0x00000100000001b3`, both with wrapping 64-bit arithmetic. It is used to fingerprint
/// the supplied Rhai source before replay; it is not a cryptographic hash.
pub fn fnv1a64(bytes: &[u8]) -> u64 {
    bytes.iter().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01b3)
    })
}

/// One external input to the game.
#[derive(Clone, Debug, PartialEq)]
pub enum Op {
    /// Add a player to the roster for `Team`.
    Join(Team),
    /// Call the script's optional match-start lifecycle hook.
    StartMatch,
    /// Move an existing player to another team through the host lifecycle hook.
    ChangeTeam {
        /// Existing player slot.
        id: usize,
        /// Requested team index value passed to [`qf_sim::combat::player::Team::index`]-backed script logic.
        team: Team,
    },
    /// Dispatch a player command hook.
    Command {
        /// Existing player slot.
        id: usize,
        /// Command name.
        name: String,
        /// Argument text after the command name.
        args: String,
    },
    /// Apply a damage request to a player.
    Damage {
        /// Player receiving damage.
        victim: usize,
        /// Player source of damage, or `None` for world damage.
        attacker: Option<usize>,
        /// Damage amount as an `f32`, passed unchanged to the host damage dispatch.
        amount: f32,
    },
    /// Replace a player's external motion snapshot.
    Motion {
        /// Existing player slot.
        id: usize,
        /// Position in simulation engine coordinates.
        origin: Vec3,
        /// Velocity vector passed unchanged to player motion state.
        velocity: Vec3,
        /// Yaw passed unchanged to the simulation player motion state.
        yaw: f32,
        /// Pitch passed unchanged to the simulation player motion state.
        pitch: f32,
    },
    /// Advance the host by exactly one [`crate::host::TICK_MS`] millisecond simulation tick.
    Tick,
}

/// A recorded match.
#[derive(Clone, Debug, PartialEq)]
pub struct GameLog {
    /// Deterministic simulation seed used to construct the replay host.
    pub seed: u64,
    /// FNV-1a 64 script-source hash checked before replay.
    pub script_hash: u64,
    /// Recorder checkpoint interval in ticks.
    ///
    /// [`Recorder::new`] clamps this to at least one; parsed or manually
    /// constructed logs are not subject to that clamp.
    pub checkpoint_every: u64,
    /// External operations in replay order.
    pub ops: Vec<Op>,
    /// `(tick, state_hash)` checkpoints; the recorder emits them in tick order.
    pub checkpoints: Vec<(u64, u64)>,
}

/// Failure returned while parsing or replaying a game recording.
///
/// Script mismatch and state divergence identify separate compatibility problems; a
/// `Game` variant wraps an input or hook failure from the live host.
#[derive(Debug)]
pub enum ReplayError {
    /// The supplied script source hashes differently than the recording.
    ScriptMismatch {
        /// Script hash stored in the recording.
        recorded: u64,
        /// Hash of the script supplied to [`crate::replay::GameLog::replay`].
        actual: u64,
    },
    /// The host failed to apply an input.
    Game(GameError),
    /// The state diverged at the first differing checkpoint.
    Diverged {
        /// First replay tick with a checkpoint mismatch.
        tick: u64,
        /// State hash stored in the recording.
        recorded: u64,
        /// State hash produced by the replay host.
        actual: u64,
    },
    /// Text record could not be parsed or contained an unsupported format field.
    Parse(String),
}

impl fmt::Display for ReplayError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ScriptMismatch { recorded, actual } => {
                write!(f, "script hash {actual:016x} != recorded {recorded:016x}")
            }
            Self::Game(error) => write!(f, "{error}"),
            Self::Diverged {
                tick,
                recorded,
                actual,
            } => write!(
                f,
                "state diverged at tick {tick}: {actual:016x} != recorded {recorded:016x}"
            ),
            Self::Parse(message) => write!(f, "bad recording: {message}"),
        }
    }
}

impl std::error::Error for ReplayError {}

impl From<GameError> for ReplayError {
    fn from(error: GameError) -> Self {
        Self::Game(error)
    }
}

fn apply(host: &mut GameHost, op: &Op) -> Result<(), GameError> {
    match op {
        Op::Join(team) => host.add_player(*team).map(drop),
        Op::StartMatch => host.start_match(),
        Op::ChangeTeam { id, team } => host.change_team(*id, *team),
        Op::Command { id, name, args } => host.command(*id, name, args).map(drop),
        Op::Damage {
            victim,
            attacker,
            amount,
        } => host.damage(*victim, *attacker, *amount),
        Op::Motion {
            id,
            origin,
            velocity,
            yaw,
            pitch,
        } => {
            host.set_player_motion(*id, *origin, *velocity, *yaw, *pitch);
            Ok(())
        }
        Op::Tick => host.tick(),
    }
}

impl GameLog {
    /// Re-runs the log on a freshly built `host` with the same script, map and
    /// seed. Script faults while replaying are errors, as recorded inputs were
    /// successful.
    ///
    /// The supplied script source hash is checked before any operation is
    /// applied; callers must ensure it is also the script used by `host`.
    /// Each [`crate::replay::Op::Tick`] increments the replay tick count and
    /// compares the host's [`crate::host::GameHost::state_hash`] with checkpoints
    /// at that tick. Checkpoints are expected in tick order; checkpoints not
    /// reached by the operations are not checked.
    ///
    /// # Errors
    ///
    /// Returns [`crate::replay::ReplayError::ScriptMismatch`] if `script` hashes differently,
    /// [`crate::replay::ReplayError::Game`] if an operation faults or is rejected,
    /// or [`crate::replay::ReplayError::Diverged`] at the first differing checkpoint.
    pub fn replay(&self, host: &mut GameHost, script: &str) -> Result<(), ReplayError> {
        let actual = fnv1a64(script.as_bytes());
        if actual != self.script_hash {
            return Err(ReplayError::ScriptMismatch {
                recorded: self.script_hash,
                actual,
            });
        }
        let mut checkpoints = self.checkpoints.iter().peekable();
        let mut tick = 0_u64;
        for op in &self.ops {
            apply(host, op)?;
            if matches!(op, Op::Tick) {
                tick += 1;
                while let Some(&&(at, recorded)) = checkpoints.peek() {
                    if at > tick {
                        break;
                    }
                    checkpoints.next();
                    let actual = host.state_hash();
                    if at == tick && actual != recorded {
                        return Err(ReplayError::Diverged {
                            tick,
                            recorded,
                            actual,
                        });
                    }
                }
            }
        }
        Ok(())
    }

    /// Serialize this log into the line-oriented replay text format.
    ///
    /// The header includes [`crate::replay::FORMAT_NAME`], [`crate::replay::FORMAT_VERSION`], [`crate::host::TICK_MS`], seed,
    /// script hash, and checkpoint interval. Command names and arguments are hex-encoded;
    /// empty text is represented as `-`. Floats use Rust's debug/round-trip formatting,
    /// and checkpoints are emitted as hexadecimal state hashes.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_game::replay::{GameLog, Op, fnv1a64};
    ///
    /// let log = GameLog {
    ///     seed: 42,
    ///     script_hash: fnv1a64(b"fn init(g) {} fn tick(g) {}"),
    ///     checkpoint_every: 1,
    ///     ops: vec![Op::Tick],
    ///     checkpoints: vec![],
    /// };
    /// assert_eq!(GameLog::from_text(&log.to_text()).unwrap(), log);
    /// ```
    pub fn to_text(&self) -> String {
        let mut out = String::new();
        let _ = writeln!(out, "{FORMAT_NAME} {FORMAT_VERSION}");
        let _ = writeln!(out, "tick_ms {TICK_MS}");
        let _ = writeln!(out, "seed {}", self.seed);
        let _ = writeln!(out, "script {:016x}", self.script_hash);
        let _ = writeln!(out, "checkpoint_every {}", self.checkpoint_every);
        let mut tick = 0_u64;
        let mut checkpoints = self.checkpoints.iter().peekable();
        for op in &self.ops {
            match op {
                Op::Join(team) => {
                    let _ = writeln!(out, "join {}", team.index());
                }
                Op::StartMatch => out.push_str("start\n"),
                Op::ChangeTeam { id, team } => {
                    let _ = writeln!(out, "team {id} {}", team.index());
                }
                Op::Command { id, name, args } => {
                    let _ = writeln!(out, "cmd {id} {} {}", hex(name), hex(args));
                }
                Op::Damage {
                    victim,
                    attacker,
                    amount,
                } => {
                    let attacker = attacker.map_or(-1, |a| a as i64);
                    let _ = writeln!(out, "damage {victim} {attacker} {amount:?}");
                }
                Op::Motion {
                    id,
                    origin,
                    velocity,
                    yaw,
                    pitch,
                } => {
                    let _ = writeln!(
                        out,
                        "motion {id} {:?} {:?} {:?} {:?} {:?} {:?} {yaw:?} {pitch:?}",
                        origin[0], origin[1], origin[2], velocity[0], velocity[1], velocity[2]
                    );
                }
                Op::Tick => {
                    tick += 1;
                    out.push_str("tick\n");
                    while let Some(&&(at, hash)) = checkpoints.peek() {
                        if at > tick {
                            break;
                        }
                        checkpoints.next();
                        let _ = writeln!(out, "check {at} {hash:016x}");
                    }
                }
            }
        }
        out
    }

    /// Parse a replay text record produced by [`Self::to_text`] or compatible writers.
    ///
    /// The parser requires the exact format header and records an
    /// [`crate::replay::ReplayError::Parse`] for an unsupported header, a different `tick_ms`, a
    /// malformed or unknown line, invalid team/hash/index/float values, or invalid hex
    /// command text.
    pub fn from_text(text: &str) -> Result<Self, ReplayError> {
        let bad = |line: &str| ReplayError::Parse(format!("line `{line}`"));
        let mut lines = text.lines();
        let header = lines.next().ok_or_else(|| bad(""))?;
        if header != format!("{FORMAT_NAME} {FORMAT_VERSION}") {
            return Err(ReplayError::Parse(format!("unsupported header `{header}`")));
        }
        let mut log = Self {
            seed: 0,
            script_hash: 0,
            checkpoint_every: 0,
            ops: Vec::new(),
            checkpoints: Vec::new(),
        };
        for line in lines.filter(|l| !l.trim().is_empty()) {
            let parts: Vec<&str> = line.split(' ').collect();
            let int = |i: usize| -> Result<usize, ReplayError> {
                parts
                    .get(i)
                    .and_then(|s| s.parse().ok())
                    .ok_or_else(|| bad(line))
            };
            let float = |i: usize| -> Result<f32, ReplayError> {
                parts
                    .get(i)
                    .and_then(|s| s.parse().ok())
                    .ok_or_else(|| bad(line))
            };
            let team = |i: usize| -> Result<Team, ReplayError> {
                Team::from_index(int(i)? as i64).ok_or_else(|| bad(line))
            };
            let hash = |i: usize| -> Result<u64, ReplayError> {
                parts
                    .get(i)
                    .and_then(|s| u64::from_str_radix(s, 16).ok())
                    .ok_or_else(|| bad(line))
            };
            match parts[0] {
                "tick_ms" => {
                    if int(1)? as u64 != TICK_MS {
                        return Err(ReplayError::Parse("tick length differs".into()));
                    }
                }
                "seed" => log.seed = int(1)? as u64,
                "script" => log.script_hash = hash(1)?,
                "checkpoint_every" => log.checkpoint_every = int(1)? as u64,
                "join" => log.ops.push(Op::Join(team(1)?)),
                "start" => log.ops.push(Op::StartMatch),
                "team" => log.ops.push(Op::ChangeTeam {
                    id: int(1)?,
                    team: team(2)?,
                }),
                "cmd" => log.ops.push(Op::Command {
                    id: int(1)?,
                    name: unhex(parts.get(2).ok_or_else(|| bad(line))?).ok_or_else(|| bad(line))?,
                    args: unhex(parts.get(3).ok_or_else(|| bad(line))?).ok_or_else(|| bad(line))?,
                }),
                "damage" => {
                    let attacker: i64 = parts
                        .get(2)
                        .and_then(|s| s.parse().ok())
                        .ok_or_else(|| bad(line))?;
                    log.ops.push(Op::Damage {
                        victim: int(1)?,
                        attacker: usize::try_from(attacker).ok(),
                        amount: float(3)?,
                    });
                }
                "motion" => log.ops.push(Op::Motion {
                    id: int(1)?,
                    origin: Vec3::new(float(2)?, float(3)?, float(4)?),
                    velocity: Vec3::new(float(5)?, float(6)?, float(7)?),
                    yaw: float(8)?,
                    pitch: float(9)?,
                }),
                "tick" => log.ops.push(Op::Tick),
                "check" => log.checkpoints.push((int(1)? as u64, hash(2)?)),
                _ => return Err(bad(line)),
            }
        }
        Ok(log)
    }
}

fn hex(text: &str) -> String {
    if text.is_empty() {
        return "-".into();
    }
    text.bytes().map(|b| format!("{b:02x}")).collect()
}

fn unhex(text: &str) -> Option<String> {
    if text == "-" {
        return Some(String::new());
    }
    if !text.len().is_multiple_of(2) {
        return None;
    }
    let bytes: Option<Vec<u8>> = (0..text.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&text[i..i + 2], 16).ok())
        .collect();
    String::from_utf8(bytes?).ok()
}

/// Drives a [`crate::host::GameHost`] while logging every input.
pub struct Recorder {
    /// The live host being advanced and mutated by [`Self::input`].
    pub host: GameHost,
    log: GameLog,
    ticks: u64,
}

impl Recorder {
    /// Construct a recorder for a host built with `script`, `seed`, and the same map.
    ///
    /// `checkpoint_every` is clamped to at least one tick. Checkpoints are inserted after
    /// the corresponding successful `Op::Tick` operations in terms of recorder tick
    /// count.
    pub fn new(host: GameHost, script: &str, seed: u64, checkpoint_every: u64) -> Self {
        Self {
            host,
            log: GameLog {
                seed,
                script_hash: fnv1a64(script.as_bytes()),
                checkpoint_every: checkpoint_every.max(1),
                ops: Vec::new(),
                checkpoints: Vec::new(),
            },
            ticks: 0,
        }
    }

    /// Apply `op` to the live host and append it only after the operation succeeds.
    ///
    /// Successful tick operations also advance the recorder tick count and may append a
    /// canonical state checkpoint. Failed joins, team changes, commands, damage, motion
    /// operations, or ticks are returned as [`crate::host::GameError`] and are not appended.
    pub fn input(&mut self, op: Op) -> Result<(), GameError> {
        apply(&mut self.host, &op)?;
        if matches!(op, Op::Tick) {
            self.ticks += 1;
            if self.ticks.is_multiple_of(self.log.checkpoint_every) {
                self.log
                    .checkpoints
                    .push((self.ticks, self.host.state_hash()));
            }
        }
        self.log.ops.push(op);
        Ok(())
    }

    /// Finish recording and return the [`crate::replay::GameLog`].
    ///
    /// Returns `None` if [`crate::host::GameHost::reload_script`] swapped the AST during this
    /// recording, because the original script hash and live script no longer describe
    /// the same replay input and the host cannot currently prove one script for the
    /// entire run.
    pub fn finish(self) -> Option<GameLog> {
        (self.host.reloads() == 0).then_some(self.log)
    }
}
