//! Executable entry point for the QFusion native client.
//!
//! The binary initializes trace telemetry, parses normal CLI options, loads the BSP or PK3,
//! optionally renders a screenshot, and otherwise creates a local session and runs the Winit
//! event loop.  Fatal setup and event-loop failures are printed to stderr and exit with status
//! `1`.

use qf_client::app::App;
use qf_client::cli::{self, CliAction};
use qf_client::content::LoadedMap;
use qf_client::screenshot::run_screenshot;
use qf_client::session::{ActiveSession, LocalGameSession};
use qf_client::telemetry::{Telemetry, TraceOptions};
use winit::event_loop::{ControlFlow, EventLoop};

fn main() {
    let trace_options = match TraceOptions::from_args() {
        Ok(options) => options,
        Err(error) => {
            eprintln!("error: {error}\n{}", cli::USAGE);
            std::process::exit(1);
        }
    };
    let _telemetry = match Telemetry::init(&trace_options) {
        Ok(telemetry) => telemetry,
        Err(error) => {
            eprintln!("error: {error}");
            std::process::exit(1);
        }
    };
    let options = match cli::parse_args() {
        Ok(CliAction::Help) => {
            print!("{}", cli::help_text());
            return;
        }
        Ok(CliAction::Run(options)) => options,
        Err(error) => {
            eprintln!("error: {error}\n{}", cli::USAGE);
            std::process::exit(1);
        }
    };
    let Some(input) = options.input.as_deref() else {
        eprintln!("error: remote networking is not wired up yet");
        std::process::exit(1);
    };
    let map = match LoadedMap::load(input, options.entry.as_deref()) {
        Ok(map) => map,
        Err(error) => {
            eprintln!("error: {error}\n{}", cli::USAGE);
            std::process::exit(1);
        }
    };
    if let Some(shot) = &options.screenshot {
        match run_screenshot(&options, shot, &map) {
            Ok(()) => println!("wrote {}", shot.path.display()),
            Err(error) => {
                eprintln!("screenshot failed: {error}");
                std::process::exit(1);
            }
        }
        return;
    }
    let session = match LocalGameSession::new(
        options.gametype,
        map.bsp_arc(),
        map.initial_spawn(),
        options.team,
        1,
        options.enemy,
    ) {
        Ok(session) => ActiveSession::Local(Box::new(session)),
        Err(error) => {
            eprintln!("error: {error}");
            std::process::exit(1);
        }
    };
    let event_loop = match EventLoop::new() {
        Ok(event_loop) => event_loop,
        Err(error) => {
            eprintln!("error: {error}");
            std::process::exit(1);
        }
    };
    event_loop.set_control_flow(ControlFlow::Poll);
    let mut app = App::new(&options, map, session, trace_options.frames);
    if let Err(error) = event_loop.run_app(&mut app) {
        eprintln!("error: {error}");
        std::process::exit(1);
    }
}
