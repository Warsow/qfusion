//! Command-line parsing for the qfusion client.
use qf_sim::combat::Team;
use std::path::PathBuf;

pub const USAGE: &str = "usage: qf-client <map.bsp | pack.pk3> [--entry maps/example.bsp] [--sensitivity 3.0] [--game-dir <basewsw>]... [--team alpha|beta] [--freeplay] [--hud <name>] [--fullscreen] [--fov 100] [--record FILE] [--trace FILE] [--trace-frames N] [--screenshot out.png [--shot-eye x,y,z] [--shot-angles p,y,r] [--shot-size WxH]]\nPK3 map entries are auto-detected when exactly one maps/*.bsp exists; --entry overrides detection.\nF9 starts/stops a movement recording (see rust/docs/movement-and-collision.md); --record FILE starts one at launch.";
pub const DEFAULT_SENSITIVITY: f32 = 3.0;

#[derive(Clone, Debug, PartialEq)]
pub struct ScreenshotArgs {
    pub path: PathBuf,
    pub eye: Option<[f32; 3]>,
    pub angles: Option<[f32; 3]>,
    pub size: (u32, u32),
}
#[derive(Clone, Debug, PartialEq)]
pub struct CliOptions {
    pub input: PathBuf,
    pub entry: Option<String>,
    pub team: Team,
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

pub fn parse_args() -> Result<CliAction, String> {
    parse_args_from(std::env::args().skip(1))
}
fn parse_triple(value: Option<String>, flag: &str) -> Result<[f32; 3], String> {
    let parsed: Vec<f32> = value
        .as_deref()
        .unwrap_or_default()
        .split(',')
        .map_while(|v| v.trim().parse().ok())
        .collect();
    parsed
        .try_into()
        .map_err(|_| format!("{flag} requires three comma-separated numbers"))
}

pub fn parse_args_from<I: IntoIterator<Item = String>>(args: I) -> Result<CliAction, String> {
    let mut args = args.into_iter();
    let Some(input) = args.next() else {
        return Err("missing map input".into());
    };
    if input == "--help" || input == "-h" {
        return Ok(CliAction::Help);
    }
    let mut entry = None;
    let mut sensitivity = DEFAULT_SENSITIVITY;
    let mut record_path = None;
    let mut game_dirs = Vec::new();
    let mut team = Team::Alpha;
    let mut freeplay = false;
    let mut screenshot = None;
    let mut hud_override = None;
    let mut fullscreen = false;
    let mut fov = qf_render::camera::DEFAULT_FOV_X;
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--fullscreen" => fullscreen = true,
            "--screenshot" => {
                screenshot = Some(ScreenshotArgs {
                    path: PathBuf::from(args.next().ok_or("--screenshot requires a path")?),
                    eye: None,
                    angles: None,
                    size: (1280, 720),
                })
            }
            "--shot-eye" | "--shot-angles" | "--shot-size" => {
                let shot = screenshot
                    .as_mut()
                    .ok_or_else(|| format!("{arg} must follow --screenshot"))?;
                match arg.as_str() {
                    "--shot-eye" => shot.eye = Some(parse_triple(args.next(), &arg)?),
                    "--shot-angles" => shot.angles = Some(parse_triple(args.next(), &arg)?),
                    _ => {
                        shot.size = args
                            .next()
                            .and_then(|v| {
                                let (w, h) = v.split_once('x')?;
                                Some((w.parse().ok()?, h.parse().ok()?))
                            })
                            .filter(|&(w, h)| w > 0 && h > 0)
                            .ok_or("--shot-size requires WIDTHxHEIGHT")?
                    }
                }
            }
            "--freeplay" => freeplay = true,
            "--hud" => hud_override = Some(args.next().ok_or("--hud requires a name")?),
            "--team" => {
                team = match args.next().as_deref() {
                    Some("alpha") => Team::Alpha,
                    Some("beta") => Team::Beta,
                    _ => return Err("--team requires alpha or beta".into()),
                }
            }
            "--entry" => entry = Some(args.next().ok_or("--entry requires a value")?),
            "--game-dir" => game_dirs.push(PathBuf::from(
                args.next().ok_or("--game-dir requires a value")?,
            )),
            "--sensitivity" => {
                sensitivity = args
                    .next()
                    .and_then(|v| v.parse::<f32>().ok())
                    .filter(|v| v.is_finite() && *v > 0.0)
                    .ok_or("--sensitivity requires a positive number")?
            }
            "--fov" => {
                fov = args
                    .next()
                    .and_then(|v| v.parse::<f32>().ok())
                    .filter(|v| *v > 1.0 && *v < 179.0)
                    .ok_or("--fov requires horizontal degrees between 1 and 179")?
            }
            "--record" => {
                record_path = Some(PathBuf::from(
                    args.next().ok_or("--record requires a file")?,
                ))
            }
            "--trace" => {
                let _ = args.next().ok_or("--trace requires a file")?;
            }
            "--trace-frames" => {
                let _ = crate::telemetry::parse_frame_limit(
                    &args
                        .next()
                        .ok_or("--trace-frames requires a positive frame count")?,
                )?;
            }
            _ => return Err(format!("unknown argument {arg}")),
        }
    }
    Ok(CliAction::Run(CliOptions {
        input: PathBuf::from(input),
        entry,
        team,
        freeplay,
        sensitivity,
        game_dirs,
        record_path,
        screenshot,
        hud_override,
        fullscreen,
        fov,
    }))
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
                assert_eq!(o.team, Team::Alpha);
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
        ])
        .unwrap();
        let CliAction::Run(o) = r else { panic!("run") };
        assert_eq!(o.team, Team::Beta);
        assert!(o.freeplay);
        assert_eq!(o.sensitivity, 2.5);
        assert_eq!(o.record_path, Some(PathBuf::from("run.qfrec")));
        let s = o.screenshot.unwrap();
        assert_eq!(s.eye, Some([1.0, 2.0, 3.0]));
        assert_eq!(s.angles, Some([10.0, 20.0, 30.0]));
        assert_eq!(s.size, (640, 480));
    }
    #[test]
    fn ordering_and_errors() {
        assert_eq!(
            parse(&["map.bsp", "--shot-eye", "1,2,3"]),
            Err("--shot-eye must follow --screenshot".into())
        );
        assert_eq!(
            parse(&["map.bsp", "--team", "green"]),
            Err("--team requires alpha or beta".into())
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
