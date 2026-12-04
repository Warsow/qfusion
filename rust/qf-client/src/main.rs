//! Executable entry point for the QFusion network client.

use std::process::ExitCode;

use qf_client::app::App;
use qf_client::cli::{self, CliAction};
use qf_client::screenshot::run_screenshot;
use qf_client::session_factory::create_session;
use qf_client::telemetry::{Telemetry, TraceOptions};
use winit::event_loop::{ControlFlow, EventLoop};

fn run() -> Result<(), String> {
    let trace_options = TraceOptions::from_args().map_err(|error| error.to_string())?;
    let _telemetry = Telemetry::init(&trace_options).map_err(|error| error.to_string())?;
    let options = match cli::parse_args().map_err(|error| format!("{error}\n{}", cli::USAGE))? {
        CliAction::Help => {
            print!("{}", cli::help_text());
            return Ok(());
        }
        CliAction::Run(options) => options,
    };

    if let Some(shot) = &options.screenshot {
        // The screenshot entry handles pure world-only requests before it creates
        // a network session; HUD/network shots share the same bounded session factory.
        run_screenshot(&options, shot).map_err(|error| format!("screenshot failed: {error}"))?;
        println!("wrote {}", shot.path.display());
        return Ok(());
    }

    let launch = create_session(&options, false)?;
    let event_loop = match EventLoop::new() {
        Ok(event_loop) => event_loop,
        Err(error) => {
            let mut session = launch.session;
            session.shutdown();
            return Err(format!("cannot create window event loop: {error}"));
        }
    };
    event_loop.set_control_flow(ControlFlow::Poll);
    let mut app = App::new(&options, launch, trace_options.frames);
    event_loop
        .run_app(&mut app)
        .map_err(|error| format!("window event loop failed: {error}"))?;
    Ok(())
}

fn main() -> ExitCode {
    match run() {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("error: {error}");
            ExitCode::FAILURE
        }
    }
}
