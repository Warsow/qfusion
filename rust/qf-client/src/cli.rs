//! Command-line parsing for the qfusion client.
use crate::session::GametypeKind;
use clap::{CommandFactory, Parser, error::ErrorKind};
use qf_sim::combat::Team;
use std::path::PathBuf;

pub const USAGE: &str = "usage: qf-client <map.bsp | pack.pk3> [--entry maps/example.bsp] [--sensitivity 3.0] [--game-dir <basewsw>]... [--team alpha|beta|spec] [--enemy] [--gametype bomb|freeplay] [--freeplay] [--hud <name>] [--fullscreen] [--fov 100] [--record FILE] [--trace FILE] [--trace-frames N] [--screenshot out.png [--shot-eye x,y,z] [--shot-angles p,y,r] [--shot-size WxH] [--shot-light x,y,z]...]\nPK3 map entries are auto-detected when exactly one maps/*.bsp exists; --entry overrides detection.\nF9 starts/stops a movement recording (see rust/docs/movement-and-collision.md); --record FILE starts one at launch.";
pub const DEFAULT_SENSITIVITY: f32 = 3.0;

#[derive(Clone, Debug, PartialEq)]
pub struct ScreenshotArgs {
    pub path: PathBuf,
    pub eye: Option<[f32; 3]>,
    pub angles: Option<[f32; 3]>,
    pub size: (u32, u32),
    pub lights: Vec<[f32; 3]>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct CliOptions {
    pub input: PathBuf,
    pub entry: Option<String>,
    pub team: Option<Team>,
    pub enemy: bool,
    pub gametype: GametypeKind,
    pub freeplay: bool,
    pub sensitivity: f32,
    pub game_dirs: Vec<PathBuf>,
    pub record_path: Option<PathBuf>,
    pub screenshot: Option<ScreenshotArgs>,
    pub hud_override: Option<String>,
    pub fullscreen: bool,
    pub fov: f32,
}

#[derive(Clone, Debug, PartialEq)]
#[allow(clippy::large_enum_variant)]
pub enum CliAction {
    Help,
    Run(CliOptions),
}

#[derive(Debug, Parser)]
#[command(
    name = "qf-client",
    about = "Launch the QFusion client",
    long_about = "Launch a Warsow map or PK3 with optional movement, rendering, and tracing settings."
)]
struct CliArgs {
    #[arg(value_name = "MAP")]
    input: PathBuf,

    #[arg(long, value_name = "BSP")]
    entry: Option<String>,

    #[arg(long, value_name = "NUMBER", value_parser = parse_sensitivity)]
    sensitivity: Option<f32>,

    #[arg(long = "game-dir", value_name = "DIR")]
    game_dirs: Vec<PathBuf>,

    #[arg(long, value_name = "TEAM", value_parser = parse_team)]
    team: Option<Team>,

    #[arg(long)]
    enemy: bool,

    #[arg(long, value_name = "GAMETYPE", value_parser = parse_gametype)]
    gametype: Option<GametypeKind>,

    #[arg(long)]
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
        allow_hyphen_values = true
    )]
    shot_eye: Option<[f32; 3]>,

    #[arg(
        long = "shot-angles",
        value_name = "P,Y,R",
        value_parser = parse_shot_angles,
        allow_hyphen_values = true
    )]
    shot_angles: Option<[f32; 3]>,

    #[arg(
        long = "shot-size",
        value_name = "WIDTHxHEIGHT",
        value_parser = parse_shot_size
    )]
    shot_size: Option<(u32, u32)>,

    #[arg(
        long = "shot-light",
        value_name = "X,Y,Z",
        value_parser = parse_shot_light,
        allow_hyphen_values = true
    )]
    shot_lights: Vec<[f32; 3]>,
}

pub fn parse_args() -> Result<CliAction, String> {
    parse_args_from(std::env::args().skip(1))
}

pub fn help_text() -> String {
    CliArgs::command().render_help().to_string()
}

pub fn parse_args_from<I: IntoIterator<Item = String>>(args: I) -> Result<CliAction, String> {
    let raw: Vec<String> = args.into_iter().collect();
    if raw
        .first()
        .is_some_and(|arg| arg == "--help" || arg == "-h")
    {
        return Ok(CliAction::Help);
    }

    if let Some(error) = missing_value_error(&raw) {
        return Err(error);
    }

    let screenshot_index = raw
        .iter()
        .position(|arg| arg == "--screenshot" || arg.starts_with("--screenshot="));
    for shot_flag in ["--shot-eye", "--shot-angles", "--shot-size", "--shot-light"] {
        if let Some(shot_index) = raw.iter().position(|arg| arg == shot_flag) {
            match screenshot_index {
                Some(screenshot_index) if screenshot_index < shot_index => {}
                _ => return Err(format!("{shot_flag} must follow --screenshot")),
            }
        }
    }

    if let Some(arg) = unknown_argument(&raw) {
        return Err(format!("unknown argument {arg}"));
    }

    let mut clap_args = Vec::with_capacity(raw.len() + 1);
    clap_args.push("qf-client".to_owned());
    clap_args.extend(raw);

    match CliArgs::try_parse_from(clap_args) {
        Ok(cli) => Ok(CliAction::Run(CliOptions {
            input: cli.input,
            entry: cli.entry,
            team: cli.team,
            enemy: cli.enemy,
            gametype: if cli.freeplay {
                GametypeKind::Freeplay
            } else {
                cli.gametype.unwrap_or(GametypeKind::Bomb)
            },
            freeplay: cli.freeplay || cli.gametype == Some(GametypeKind::Freeplay),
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
        })),
        Err(error) => match error.kind() {
            ErrorKind::DisplayHelp | ErrorKind::DisplayVersion => Ok(CliAction::Help),
            ErrorKind::MissingRequiredArgument => Err("missing map input".into()),
            _ => Err(map_clap_error(error)),
        },
    }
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
        _ => Err("--gametype requires bomb or freeplay".into()),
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

fn missing_value_error(raw: &[String]) -> Option<String> {
    for (index, arg) in raw.iter().enumerate() {
        let missing =
            index + 1 == raw.len() || raw[index + 1].starts_with("--") || raw[index + 1] == "-h";
        if !missing {
            continue;
        }
        let error = match arg.as_str() {
            "--screenshot" => "--screenshot requires a path",
            "--shot-eye" => "--shot-eye requires three comma-separated numbers",
            "--shot-angles" => "--shot-angles requires three comma-separated numbers",
            "--shot-size" => "--shot-size requires WIDTHxHEIGHT",
            "--shot-light" => "--shot-light requires three comma-separated numbers",
            "--hud" => "--hud requires a name",
            "--team" => "--team requires alpha, beta, spec, or spectator",
            "--gametype" => "--gametype requires bomb or freeplay",
            "--entry" => "--entry requires a value",
            "--game-dir" => "--game-dir requires a value",
            "--sensitivity" => "--sensitivity requires a positive number",
            "--fov" => "--fov requires horizontal degrees between 1 and 179",
            "--record" => "--record requires a file",
            "--trace" => "--trace requires a file",
            "--trace-frames" => "--trace-frames requires a positive frame count",
            _ => continue,
        };
        return Some(error.into());
    }
    None
}

fn unknown_argument(raw: &[String]) -> Option<&str> {
    let recognized = [
        "--entry",
        "--gametype",
        "--sensitivity",
        "--game-dir",
        "--team",
        "--enemy",
        "--freeplay",
        "--hud",
        "--fullscreen",
        "--fov",
        "--record",
        "--trace",
        "--trace-frames",
        "--screenshot",
        "--shot-eye",
        "--shot-angles",
        "--shot-size",
        "--shot-light",
    ];
    let value_flags = [
        "--entry",
        "--gametype",
        "--sensitivity",
        "--game-dir",
        "--team",
        "--hud",
        "--fov",
        "--record",
        "--trace",
        "--trace-frames",
        "--screenshot",
        "--shot-eye",
        "--shot-angles",
        "--shot-size",
        "--shot-light",
    ];

    raw.iter().enumerate().find_map(|(index, arg)| {
        let is_value = index > 0 && value_flags.contains(&raw[index - 1].as_str());
        if arg.starts_with('-')
            && arg != "-h"
            && arg != "--help"
            && !is_value
            && !recognized.contains(&arg.as_str())
        {
            Some(arg.as_str())
        } else {
            None
        }
    })
}

fn map_clap_error(error: clap::Error) -> String {
    let text = error.to_string();
    for needle in [
        "--team requires alpha, beta, spec, or spectator",
        "--gametype requires bomb or freeplay",
        "--sensitivity requires a positive number",
        "--fov requires horizontal degrees between 1 and 179",
        "--trace-frames requires a positive integer",
        "--shot-eye requires three comma-separated numbers",
        "--shot-angles requires three comma-separated numbers",
        "--shot-size requires WIDTHxHEIGHT",
        "--shot-light requires three comma-separated numbers",
    ] {
        if text.contains(needle) {
            return needle.to_owned();
        }
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(items: &[&str]) -> Result<CliAction, String> {
        parse_args_from(items.iter().map(|item| (*item).to_string()))
    }

    #[test]
    fn help_and_minimal_args() {
        assert_eq!(parse(&["--help"]), Ok(CliAction::Help));
        assert_eq!(parse(&["-h"]), Ok(CliAction::Help));
        match parse(&["map.bsp"]).unwrap() {
            CliAction::Run(o) => {
                assert_eq!(o.team, None);
                assert!(!o.enemy);
                assert_eq!(o.sensitivity, 3.0);
                assert_eq!(o.fov, qf_render::camera::DEFAULT_FOV_X)
            }
            CliAction::Help => panic!("expected run"),
        }
    }

    #[test]
    fn parses_options_and_screenshot() {
        let r = parse(&[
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
            "base",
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
        ])
        .unwrap();
        let CliAction::Run(o) = r else { panic!("run") };
        assert_eq!(o.team, Some(Team::Beta));
        assert!(o.enemy);
        assert!(o.freeplay);
        assert_eq!(o.sensitivity, 2.5);
        assert_eq!(o.record_path, Some(PathBuf::from("run.qfrec")));
        let s = o.screenshot.unwrap();
        assert_eq!(s.eye, Some([1.0, 2.0, 3.0]));
        assert_eq!(s.angles, Some([10.0, 20.0, 30.0]));
        assert_eq!(s.size, (640, 480));
        assert_eq!(s.lights, vec![[4.0, 5.0, 6.0], [-1.0, -2.0, -3.0]]);
    }

    #[test]
    fn ordering_and_errors() {
        assert_eq!(
            parse(&["map.bsp", "--shot-eye", "1,2,3"]),
            Err("--shot-eye must follow --screenshot".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--shot-light", "1,2,3"]),
            Err("--shot-light must follow --screenshot".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--team", "green"]),
            Err("--team requires alpha, beta, spec, or spectator".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--sensitivity", "0"]),
            Err("--sensitivity requires a positive number".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--fov", "180"]),
            Err("--fov requires horizontal degrees between 1 and 179".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--trace-frames", "0"]),
            Err("--trace-frames requires a positive integer".into())
        );
        assert_eq!(parse(&[]), Err("missing map input".into()));
    }
}
