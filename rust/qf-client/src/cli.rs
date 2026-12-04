//! Command-line parsing for the QFusion client.
//!
//! [`crate::cli::parse_args`] reads the process arguments. [`crate::cli::parse_args_from`] accepts
//! an already-collected argument iterator for tests and embedders. Help is returned as
//! [`crate::cli::CliAction::Help`], while a run request carries a [`crate::cli::CliOptions`] value.
//!
//! A run selects exactly one local BSP/PK3 input or remote `--connect HOST:PORT` endpoint.
//! Local runs start a managed qf-server, and remote runs connect directly to an existing server.
//! `--entry` overrides PK3 BSP entry selection; otherwise PK3 loading auto-selects only an unambiguous `maps/*.bsp`.
//! `--sensitivity` is a positive finite multiplier (default
//! [`crate::cli::DEFAULT_SENSITIVITY`]), and `--fov` is a finite horizontal field of view
//! strictly between 1 and 179 degrees.
//!
//! Screenshot vectors are comma-separated finite `[x, y, z]` values, `--shot-size` is
//! `WIDTHxHEIGHT` with nonzero dimensions, and each shot override requires `--screenshot`.
//!
//! # Example
//!
//! ```
//! use qf_client::cli::{CliAction, parse_args_from};
//! use qf_client::session::GametypeKind;
//! use qf_sim::combat::Team;
//! use std::path::PathBuf;
//!
//! let action = parse_args_from([
//!     "arena.pk3".to_owned(),
//!     "--entry".to_owned(),
//!     "maps/arena.bsp".to_owned(),
//!     "--team".to_owned(),
//!     "beta".to_owned(),
//!     "--freeplay".to_owned(),
//! ]);
//! let CliAction::Run(options) = action.unwrap() else {
//!     panic!("expected a run request");
//! };
//! assert_eq!(options.input, Some(PathBuf::from("arena.pk3")));
//! assert_eq!(options.entry.as_deref(), Some("maps/arena.bsp"));
//! assert_eq!(options.team, Some(Team::Beta));
//! assert_eq!(options.gametype, GametypeKind::Freeplay);
//! assert!(options.freeplay);
//! ```
use crate::session::GametypeKind;
use clap::{ArgGroup, CommandFactory, Parser, error::ErrorKind};
use qf_sim::combat::Team;
use std::net::SocketAddr;
use std::path::PathBuf;

/// Compact usage text printed for parsing and map-loading failures.
pub const USAGE: &str = "usage: qf-client <MAP> | --connect <HOST:PORT> [OPTIONS]\nChoose exactly one of <MAP> or --connect.\n--entry overrides PK3 BSP selection; --bots N requests up to 63 bots; --enemy is --bots 1.\n--screenshot FILE accepts optional --shot-eye, --shot-angles, --shot-size, and --shot-light overrides.\nF9 starts/stops a movement recording (see rust/docs/movement-and-collision.md); --record FILE starts one at launch.";

/// Mouse-look sensitivity used when `--sensitivity` is omitted.
///
/// This dimensionless multiplier is passed to [`crate::input::InputState::new`].
pub const DEFAULT_SENSITIVITY: f32 = 3.0;

/// Screenshot destination, camera overrides, dimensions, and dynamic light origins.
#[derive(Clone, Debug, PartialEq)]
pub struct ScreenshotArgs {
    /// Destination PNG path.
    pub path: PathBuf,
    /// Optional world-space camera eye override as `[x, y, z]`.
    pub eye: Option<[f32; 3]>,
    /// Optional camera view override as `[pitch, yaw, roll]` in degrees.
    pub angles: Option<[f32; 3]>,
    /// Output dimensions as `(width, height)` in pixels.
    pub size: (u32, u32),
    /// Additional explosion-light origins in world space.
    pub lights: Vec<[f32; 3]>,
}

/// Fully resolved options for a local run or remote connection.
#[derive(Clone, Debug, PartialEq)]
pub struct CliOptions {
    /// Positional BSP file or PK3 pack; absent for a remote connection request.
    pub input: Option<PathBuf>,
    /// Remote endpoint in `host:port` or bracketed IPv6 socket-address form.
    pub connect: Option<String>,
    /// Player nickname, trimmed and validated to contain 1 through 32 Unicode characters.
    pub name: String,
    /// Optional password for a remote connection.
    pub password: Option<String>,
    /// Optional local server executable path.
    pub server_bin: Option<PathBuf>,
    /// Requested local bot count, from zero through 63.
    pub bots: u8,
    /// Whether an enemy/opposing player is requested; equivalent to `bots > 0`.
    pub enemy: bool,
    /// Disable remote content downloads.
    pub no_downloads: bool,
    /// Explicit PK3 BSP entry, or `None` to use PK3 auto-detection.
    pub entry: Option<String>,
    /// Starting team request; `None` leaves team choice to the session.
    pub team: Option<Team>,
    /// Effective gametype. `--freeplay` also sets this to freeplay.
    pub gametype: GametypeKind,
    /// Whether freeplay was requested directly or selected through `--gametype`.
    pub freeplay: bool,
    /// Mouse-look sensitivity multiplier; always positive and finite.
    pub sensitivity: f32,
    /// Ordered game/content directories supplied by repeated `--game-dir` flags.
    pub game_dirs: Vec<PathBuf>,
    /// Movement recording destination from `--record`, if present.
    pub record_path: Option<PathBuf>,
    /// Screenshot request and camera/output options, if `--screenshot` was present.
    pub screenshot: Option<ScreenshotArgs>,
    /// HUD script/preset name supplied with `--hud`, if present.
    pub hud_override: Option<String>,
    /// Start the window in borderless fullscreen.
    pub fullscreen: bool,
    /// Horizontal camera field of view in degrees.
    pub fov: f32,
}

/// Result of parsing the normal process arguments.
#[derive(Clone, Debug, PartialEq)]
#[allow(clippy::large_enum_variant)]
pub enum CliAction {
    /// Print help and perform no map or session initialization.
    Help,
    /// Run a local client/screenshot or connect to a remote server.
    Run(CliOptions),
}

#[derive(Debug, Parser)]
#[command(
    name = "qf-client",
    about = "Launch QFusion locally or connect to a server",
    long_about = "Launch a Warsow map or PK3 with optional movement, rendering, and tracing settings, or connect to a QFusion server.",
    group(ArgGroup::new("launch_mode").required(true).multiple(false).args(["input", "connect"]))
)]
struct CliArgs {
    #[arg(value_name = "MAP", conflicts_with = "connect")]
    input: Option<PathBuf>,

    #[arg(long, value_name = "HOST:PORT", value_parser = parse_connect, conflicts_with = "input")]
    connect: Option<String>,

    #[arg(long, value_name = "NICK", default_value = "Player", value_parser = parse_name)]
    name: String,

    #[arg(long, value_name = "PW")]
    password: Option<String>,

    #[arg(long = "server-bin", value_name = "PATH", conflicts_with = "connect")]
    server_bin: Option<PathBuf>,

    #[arg(long, value_name = "N", value_parser = parse_bots, conflicts_with = "connect")]
    bots: Option<u8>,

    #[arg(long, conflicts_with = "connect")]
    enemy: bool,

    #[arg(long)]
    no_downloads: bool,

    #[arg(long, value_name = "BSP", conflicts_with = "connect")]
    entry: Option<String>,

    #[arg(long, value_name = "NUMBER", value_parser = parse_sensitivity)]
    sensitivity: Option<f32>,

    #[arg(long = "game-dir", value_name = "DIR")]
    game_dirs: Vec<PathBuf>,

    #[arg(long, value_name = "TEAM", value_parser = parse_team)]
    team: Option<Team>,

    #[arg(long, value_name = "GAMETYPE", value_parser = parse_gametype, conflicts_with = "connect")]
    gametype: Option<GametypeKind>,

    #[arg(long, conflicts_with = "connect")]
    freeplay: bool,

    #[arg(long, value_name = "NAME")]
    hud: Option<String>,

    #[arg(long)]
    fullscreen: bool,

    #[arg(long, value_name = "DEGREES", value_parser = parse_fov)]
    fov: Option<f32>,

    #[arg(long, value_name = "FILE")]
    record: Option<PathBuf>,

    #[arg(long, value_name = "FILE")]
    trace: Option<PathBuf>,

    #[arg(long = "trace-frames", value_name = "N", value_parser = parse_trace_frames)]
    trace_frames: Option<u64>,

    #[arg(long, value_name = "FILE")]
    screenshot: Option<PathBuf>,

    #[arg(
        long = "shot-eye",
        value_name = "X,Y,Z",
        value_parser = parse_shot_eye,
        allow_hyphen_values = true,
        requires = "screenshot"
    )]
    shot_eye: Option<[f32; 3]>,

    #[arg(
        long = "shot-angles",
        value_name = "P,Y,R",
        value_parser = parse_shot_angles,
        allow_hyphen_values = true,
        requires = "screenshot"
    )]
    shot_angles: Option<[f32; 3]>,

    #[arg(
        long = "shot-size",
        value_name = "WIDTHxHEIGHT",
        value_parser = parse_shot_size,
        requires = "screenshot"
    )]
    shot_size: Option<(u32, u32)>,

    #[arg(
        long = "shot-light",
        value_name = "X,Y,Z",
        value_parser = parse_shot_light,
        allow_hyphen_values = true,
        requires = "screenshot"
    )]
    shot_lights: Vec<[f32; 3]>,
}

/// Read normal client arguments from the current process.
///
/// The executable name is omitted, so the iterator contains only arguments after the process
/// name. The result is [`CliAction::Help`] for `-h` or `--help`, a run request for valid
/// options, or a human-readable string for invalid arguments and values.
pub fn parse_args() -> Result<CliAction, String> {
    parse_args_from(std::env::args().skip(1))
}

/// Render the generated `qf-client` help text.
pub fn help_text() -> String {
    CliArgs::command().render_help().to_string()
}

/// Parse a supplied argument list into a help or run action.
///
/// This function does not touch a window or filesystem. It validates option syntax and converts
/// recognized values, but it does not verify that a local map path exists or that a PK3 entry is
/// present; map loading is performed separately by [`crate::content::LoadedMap::load`].
///
/// # Errors
///
/// Returns a clap-generated error for missing or conflicting launch modes, unknown flags,
/// malformed values, invalid numeric bounds, or shot overrides without `--screenshot`.
pub fn parse_args_from<I: IntoIterator<Item = String>>(args: I) -> Result<CliAction, String> {
    let clap_args = std::iter::once("qf-client".to_owned()).chain(args);

    match CliArgs::try_parse_from(clap_args) {
        Ok(cli) => {
            if cli.enemy && cli.bots == Some(0) {
                return Err("--enemy conflicts with --bots 0".into());
            }
            let bots = cli.bots.unwrap_or(u8::from(cli.enemy));
            let freeplay = cli.freeplay || matches!(&cli.gametype, Some(GametypeKind::Freeplay));
            Ok(CliAction::Run(CliOptions {
                input: cli.input,
                connect: cli.connect,
                name: cli.name,
                password: cli.password,
                server_bin: cli.server_bin,
                bots,
                enemy: bots > 0,
                no_downloads: cli.no_downloads,
                entry: cli.entry,
                team: cli.team,
                gametype: if freeplay {
                    GametypeKind::Freeplay
                } else {
                    cli.gametype.unwrap_or(GametypeKind::Bomb)
                },
                freeplay,
                sensitivity: cli.sensitivity.unwrap_or(DEFAULT_SENSITIVITY),
                game_dirs: cli.game_dirs,
                record_path: cli.record,
                screenshot: cli.screenshot.map(|path| ScreenshotArgs {
                    path,
                    eye: cli.shot_eye,
                    angles: cli.shot_angles,
                    size: cli.shot_size.unwrap_or((1280, 720)),
                    lights: cli.shot_lights,
                }),
                hud_override: cli.hud,
                fullscreen: cli.fullscreen,
                fov: cli.fov.unwrap_or(qf_render::camera::DEFAULT_FOV_X),
            }))
        }
        Err(error) => match error.kind() {
            ErrorKind::DisplayHelp | ErrorKind::DisplayVersion => Ok(CliAction::Help),
            _ => Err(error.to_string()),
        },
    }
}

fn parse_connect(value: &str) -> Result<String, String> {
    if value.parse::<SocketAddr>().is_ok() {
        return Ok(value.to_owned());
    }

    let Some((host, port)) = value.rsplit_once(':') else {
        return Err("--connect requires a host and numeric port".into());
    };
    if host.is_empty()
        || host.starts_with('[')
        || host
            .chars()
            .any(|character| matches!(character, ':' | '[' | ']'))
        || host.chars().any(char::is_whitespace)
        || port.is_empty()
        || !port.bytes().all(|byte| byte.is_ascii_digit())
        || port.parse::<u16>().is_err()
    {
        return Err(
            "--connect requires a host and numeric port (0-65535); IPv6 must be bracketed".into(),
        );
    }
    Ok(value.to_owned())
}

fn parse_name(value: &str) -> Result<String, String> {
    let name = value.trim();
    let char_count = name.chars().count();
    if !(1..=32).contains(&char_count) {
        return Err("--name requires 1 to 32 non-empty characters".into());
    }
    Ok(name.to_owned())
}

fn parse_bots(value: &str) -> Result<u8, String> {
    value
        .parse::<u8>()
        .ok()
        .filter(|bots| *bots <= 63)
        .ok_or_else(|| "--bots requires a number from 0 to 63".into())
}

fn parse_team(value: &str) -> Result<Team, String> {
    match value {
        "alpha" => Ok(Team::Alpha),
        "beta" => Ok(Team::Beta),
        "spec" | "spectator" => Ok(Team::Spectator),
        _ => Err("--team requires alpha, beta, spec, or spectator".into()),
    }
}

fn parse_gametype(value: &str) -> Result<GametypeKind, String> {
    match value {
        "bomb" => Ok(GametypeKind::Bomb),
        "freeplay" => Ok(GametypeKind::Freeplay),
        _ if !value.trim().is_empty() && !value.chars().any(char::is_control) => {
            Ok(GametypeKind::Custom(value.to_owned()))
        }
        _ => Err("--gametype requires a non-empty name".into()),
    }
}
fn parse_sensitivity(value: &str) -> Result<f32, String> {
    value
        .parse::<f32>()
        .ok()
        .filter(|value| value.is_finite() && *value > 0.0)
        .ok_or_else(|| "--sensitivity requires a positive number".into())
}

fn parse_fov(value: &str) -> Result<f32, String> {
    value
        .parse::<f32>()
        .ok()
        .filter(|value| value.is_finite() && *value > 1.0 && *value < 179.0)
        .ok_or_else(|| "--fov requires horizontal degrees between 1 and 179".into())
}

fn parse_triple(value: &str, flag: &str) -> Result<[f32; 3], String> {
    let parsed: Vec<f32> = value
        .split(',')
        .map(|item| item.trim().parse::<f32>())
        .collect::<Result<_, _>>()
        .map_err(|_| format!("{flag} requires three comma-separated numbers"))?;
    if parsed.len() != 3 || parsed.iter().any(|value| !value.is_finite()) {
        return Err(format!("{flag} requires three comma-separated numbers"));
    }
    Ok([parsed[0], parsed[1], parsed[2]])
}

fn parse_shot_eye(value: &str) -> Result<[f32; 3], String> {
    parse_triple(value, "--shot-eye")
}

fn parse_shot_angles(value: &str) -> Result<[f32; 3], String> {
    parse_triple(value, "--shot-angles")
}

fn parse_shot_light(value: &str) -> Result<[f32; 3], String> {
    parse_triple(value, "--shot-light")
}

fn parse_shot_size(value: &str) -> Result<(u32, u32), String> {
    let (width, height) = value
        .split_once('x')
        .ok_or("--shot-size requires WIDTHxHEIGHT")?;
    let width = width
        .parse::<u32>()
        .map_err(|_| "--shot-size requires WIDTHxHEIGHT")?;
    let height = height
        .parse::<u32>()
        .map_err(|_| "--shot-size requires WIDTHxHEIGHT")?;
    if width == 0 || height == 0 {
        return Err("--shot-size requires WIDTHxHEIGHT".into());
    }
    Ok((width, height))
}

fn parse_trace_frames(value: &str) -> Result<u64, String> {
    crate::telemetry::parse_frame_limit(value)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(items: &[&str]) -> Result<CliAction, String> {
        parse_args_from(items.iter().map(|item| (*item).to_string()))
    }

    fn options(items: &[&str]) -> CliOptions {
        match parse(items).expect("valid CLI arguments") {
            CliAction::Run(options) => options,
            CliAction::Help => panic!("expected run"),
        }
    }

    #[test]
    fn help_and_local_defaults() {
        assert_eq!(parse(&["--help"]), Ok(CliAction::Help));
        assert_eq!(parse(&["-h"]), Ok(CliAction::Help));
        let help = help_text();
        assert!(help.contains("--connect"));
        assert!(help.contains("--bots"));
        assert!(help.contains("--no-downloads"));

        let options = options(&["map.bsp"]);
        assert_eq!(options.input, Some(PathBuf::from("map.bsp")));
        assert_eq!(options.connect, None);
        assert_eq!(options.name, "Player");
        assert_eq!(options.password, None);
        assert_eq!(options.server_bin, None);
        assert_eq!(options.bots, 0);
        assert!(!options.enemy);
        assert!(!options.no_downloads);
        assert_eq!(options.team, None);
        assert_eq!(options.gametype, GametypeKind::Bomb);
        assert_eq!(options.sensitivity, DEFAULT_SENSITIVITY);
        assert_eq!(options.fov, qf_render::camera::DEFAULT_FOV_X);
    }

    #[test]
    fn local_options_and_screenshot_are_preserved() {
        let options = options(&[
            "map.pk3",
            "--entry",
            "maps/a.bsp",
            "--team",
            "beta",
            "--enemy",
            "--freeplay",
            "--sensitivity",
            "2.5",
            "--game-dir",
            "base one",
            "--game-dir",
            "base-two",
            "--record",
            "run.qfrec",
            "--hud",
            "custom",
            "--fullscreen",
            "--fov",
            "90",
            "--screenshot",
            "shot.png",
            "--shot-eye",
            "1,2,3",
            "--shot-angles",
            "10,20,30",
            "--shot-size",
            "640x480",
            "--shot-light",
            "4,5,6",
            "--shot-light",
            "-1,-2,-3",
        ]);
        assert_eq!(options.input, Some(PathBuf::from("map.pk3")));
        assert_eq!(options.team, Some(Team::Beta));
        assert_eq!(options.bots, 1);
        assert!(options.enemy);
        assert_eq!(options.gametype, GametypeKind::Freeplay);
        assert!(options.freeplay);
        assert_eq!(options.sensitivity, 2.5);
        assert_eq!(
            options.game_dirs,
            vec![PathBuf::from("base one"), PathBuf::from("base-two")]
        );
        assert_eq!(options.record_path, Some(PathBuf::from("run.qfrec")));
        assert_eq!(options.hud_override.as_deref(), Some("custom"));
        assert!(options.fullscreen);
        assert_eq!(options.fov, 90.0);
        let shot = options.screenshot.unwrap();
        assert_eq!(shot.eye, Some([1.0, 2.0, 3.0]));
        assert_eq!(shot.angles, Some([10.0, 20.0, 30.0]));
        assert_eq!(shot.size, (640, 480));
        assert_eq!(shot.lights, vec![[4.0, 5.0, 6.0], [-1.0, -2.0, -3.0]]);
    }

    #[test]
    fn team_aliases_and_explicit_gametype_remain_supported() {
        assert_eq!(
            options(&["map.bsp", "--team", "spec"]).team,
            Some(Team::Spectator)
        );
        assert_eq!(
            options(&["map.bsp", "--team", "spectator"]).team,
            Some(Team::Spectator)
        );
        let freeplay = options(&["map.bsp", "--gametype", "freeplay"]);
        assert_eq!(freeplay.gametype, GametypeKind::Freeplay);
        assert!(freeplay.freeplay);
    }

    #[test]
    fn custom_gametype_name_is_preserved() {
        let options = options(&["map.bsp", "--gametype", "arena_script"]);
        assert_eq!(
            options.gametype,
            GametypeKind::Custom("arena_script".into())
        );
        assert!(!options.freeplay);
    }
    #[test]
    fn local_and_remote_modes_are_mutually_exclusive_and_required() {
        assert!(parse(&[]).is_err());
        assert!(parse(&["map.bsp", "--connect", "host:80"]).is_err());

        let remote_defaults = options(&["--connect", "host:80"]);
        assert_eq!(remote_defaults.name, "Player");
        assert_eq!(remote_defaults.bots, 0);
        assert!(!remote_defaults.enemy);
        assert_eq!(remote_defaults.input, None);

        let remote = options(&[
            "--connect",
            "game.example:27960",
            "--name",
            "  Ada Lovelace  ",
            "--password",
            "secret",
            "--no-downloads",
        ]);
        assert_eq!(remote.input, None);
        assert_eq!(remote.connect.as_deref(), Some("game.example:27960"));
        assert_eq!(remote.name, "Ada Lovelace");
        assert_eq!(remote.password.as_deref(), Some("secret"));
        assert!(remote.no_downloads);
    }

    #[test]
    fn remote_mode_rejects_each_local_server_option_when_explicit() {
        for extra in [
            vec!["--entry", "maps/a.bsp"],
            vec!["--bots", "0"],
            vec!["--enemy"],
            vec!["--gametype", "bomb"],
            vec!["--freeplay"],
            vec!["--server-bin", "qf-server"],
        ] {
            let mut args = vec!["--connect", "host:80"];
            args.extend(extra);
            assert!(
                parse(&args).is_err(),
                "accepted remote/local conflict: {args:?}"
            );
        }
    }

    #[test]
    fn bot_count_and_enemy_alias_are_consistent() {
        let implicit_enemy = options(&["map.bsp", "--enemy"]);
        assert_eq!(implicit_enemy.bots, 1);
        assert!(implicit_enemy.enemy);

        for (count, expected_enemy) in [("0", false), ("1", true), ("63", true)] {
            let parsed = options(&["map.bsp", "--bots", count]);
            assert_eq!(parsed.bots, count.parse::<u8>().unwrap());
            assert_eq!(parsed.enemy, expected_enemy);
        }
        assert!(parse(&["map.bsp", "--bots", "64"]).is_err());
        assert!(parse(&["map.bsp", "--bots", "-1"]).is_err());
        assert!(parse(&["map.bsp", "--bots", "0", "--enemy"]).is_err());
    }

    #[test]
    fn names_are_trimmed_and_limited_by_unicode_characters() {
        assert_eq!(options(&["map.bsp", "--name", "  Ada "]).name, "Ada");
        let exactly_32 = "界".repeat(32);
        let parsed = parse_args_from(["map.bsp".to_owned(), format!("--name={exactly_32}")]);
        let CliAction::Run(parsed) = parsed.unwrap() else {
            panic!("expected run");
        };
        assert_eq!(parsed.name.chars().count(), 32);

        for name in ["", "   "] {
            assert!(parse(&["map.bsp", "--name", name]).is_err());
        }
        let too_long = "界".repeat(33);
        assert!(parse_args_from(["map.bsp".to_owned(), format!("--name={too_long}")]).is_err());
    }

    #[test]
    fn connect_accepts_host_ipv4_and_bracketed_ipv6() {
        for endpoint in [
            "localhost:27960",
            "127.0.0.1:80",
            "[::1]:27960",
            "[2001:db8::1]:443",
        ] {
            let parsed = options(&["--connect", endpoint]);
            assert_eq!(parsed.connect.as_deref(), Some(endpoint));
        }
    }

    #[test]
    fn connect_rejects_missing_ambiguous_or_invalid_host_and_port() {
        for endpoint in [
            "",
            ":80",
            "localhost:",
            "localhost:abc",
            "localhost:65536",
            "host:80:90",
            "2001:db8::1:80",
            "[::1]80",
            "host name:80",
            "localhost:+80",
        ] {
            assert!(
                parse(&["--connect", endpoint]).is_err(),
                "accepted {endpoint:?}"
            );
        }
    }

    #[test]
    fn screenshot_overrides_require_screenshot_without_ordering_constraints() {
        for (flag, value) in [
            ("--shot-eye", "1,2,3"),
            ("--shot-angles", "1,2,3"),
            ("--shot-size", "640x480"),
            ("--shot-light", "1,2,3"),
        ] {
            assert!(parse(&["map.bsp", flag, value]).is_err());
            assert!(parse(&["map.bsp", flag, value, "--screenshot", "out.png"]).is_ok());
            assert!(parse(&["map.bsp", "--screenshot", "out.png", flag, value]).is_ok());
        }

        assert!(parse(&["--connect", "host:80", "--screenshot", "out.png"]).is_ok());
        assert!(
            parse(&[
                "--connect",
                "host:80",
                "--hud",
                "custom",
                "--screenshot",
                "out.png",
                "--shot-eye",
                "1,2,3"
            ])
            .is_ok()
        );
        assert_eq!(
            options(&["map.bsp", "--screenshot", "out.png"])
                .screenshot
                .unwrap()
                .size,
            (1280, 720)
        );
        assert!(parse(&["map.bsp", "--screenshot", "out.png", "--shot-size", "0x720"]).is_err());
    }

    #[test]
    fn trace_flags_and_numeric_validation_remain_supported() {
        assert!(parse(&["map.bsp", "--trace", "trace.json"]).is_ok());
        assert!(parse(&["map.bsp", "--trace-frames", "12"]).is_ok());
        assert!(parse(&["map.bsp", "--trace", "trace.json", "--trace-frames", "12"]).is_ok());
        assert!(parse(&["map.bsp", "--trace-frames", "0"]).is_err());

        for value in ["0", "-1", "NaN", "inf"] {
            assert!(parse(&["map.bsp", "--sensitivity", value]).is_err());
        }
        for value in ["1", "179", "NaN", "inf"] {
            assert!(parse(&["map.bsp", "--fov", value]).is_err());
        }
        for value in ["1,2", "1,2,NaN", "1,2,3,4"] {
            assert!(parse(&["map.bsp", "--screenshot", "out.png", "--shot-light", value]).is_err());
        }
    }
}
