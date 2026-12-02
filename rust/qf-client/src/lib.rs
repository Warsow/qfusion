//! QFusion's native game client.
//!
//! `qf-client` owns the windowed application loop, command-line parsing, local simulation
//! session, input and configuration, audio, rendering orchestration, and in-game UI.  It
//! separates the pieces that outlive a frame:
//!
//! - [`crate::cli`] translates process arguments into a [`crate::cli::CliOptions`] run request.
//! - [`crate::content`] reads BSP or PK3 maps and mounts Warsow content packs.
//! - [`crate::session`] advances the local or spectated simulation.
//! - [`crate::input`] converts Winit keyboard, pointer, and mouse-wheel events into held state and
//!   [`crate::command::ClientCommand`] values.
//! - [`crate::config`] resolves user configuration paths and parses key bindings.
//! - [`crate::ui`] contains menu and HUD-layout-editor state drawn through the renderer's canvas.
//! - [`crate::audio`] bridges simulation events to the audio system.
//! - [`crate::telemetry`] initializes console and optional Chrome tracing.
//! - [`crate::app`] ties the window, renderer, map, session, input, HUD, UI, and effects together.
//!
//! # Lifecycle
//!
//! The executable first parses trace options, initializes tracing, and parses the normal CLI
//! options. Local runs load a BSP or PK3 map, optionally render a headless screenshot, or
//! create a [`crate::session::LocalGameSession`] and hand it to [`crate::app::App`]. Remote
//! connection options currently produce a clear not-yet-wired error before map loading.
//! For local runs, Winit creates the
//! native window and renderer when the event loop resumes, then each redraw advances the
//! simulation, updates audio and effects, synchronizes the HUD, builds a canvas, and renders a
//! scene.  Window close and event-loop exit stop recording and release event-loop resources.
//!
//! # Units
//!
//! Frame and elapsed values use [`std::time::Duration`].  Audio and HUD timestamps use
//! floating-point seconds.  View angles are engine pitch/yaw/roll values in degrees.  Canvas,
//! cursor, and menu coordinates are screen pixels; DPI scaling is carried separately by
//! [`qf_render::canvas::Screen::scale`].  The units are not converted automatically.
//!
//! # Examples
//!
//! Queue commands and drain them in FIFO order:
//!
//! ```
//! use qf_client::command::{ClientCommand, CommandQueue};
//!
//! let mut queue = CommandQueue::default();
//! queue.push(ClientCommand::ResumeGame);
//! queue.extend([ClientCommand::OpenPauseMenu, ClientCommand::Quit]);
//!
//! let commands: Vec<_> = queue.drain().collect();
//! assert_eq!(commands, [
//!     ClientCommand::ResumeGame,
//!     ClientCommand::OpenPauseMenu,
//!     ClientCommand::Quit,
//! ]);
//! ```
//!
//! Parse a self-contained CLI argument list without starting a window:
//!
//! ```
//! use qf_client::cli::{CliAction, parse_args_from};
//!
//! let action = parse_args_from([
//!     "map.bsp".to_owned(),
//!     "--sensitivity".to_owned(),
//!     "2.5".to_owned(),
//!     "--fov".to_owned(),
//!     "90".to_owned(),
//! ]);
//! let CliAction::Run(options) = action.unwrap() else {
//!     panic!("expected a run request");
//! };
//! assert_eq!(options.input, Some(std::path::PathBuf::from("map.bsp")));
//! assert_eq!(options.sensitivity, 2.5);
//! assert_eq!(options.fov, 90.0);
//! ```

/// Windowed application state and Winit event-loop integration.
pub mod app;
/// Internal application command plumbing.
pub mod app_commands;
/// Client-side simulation and asset audio integration.
pub mod audio;
/// Command-line parsing and option data for the executable.
pub mod cli;
/// Input contexts, queued commands, and loadout/team choices.
pub mod command;
/// User key binding and configuration-path support.
pub mod config;
/// BSP/PK3 loading and mounted game-content helpers.
pub mod content;
/// Per-frame simulation, audio, HUD, and renderer orchestration.
pub mod frame;
/// Heads-up display runtime and HUD layout.
pub mod hud;
/// Keyboard, pointer, mouse-wheel, and weapon input state.
pub mod input;
/// Headless screenshot generation.
pub mod screenshot;
/// Local and active game-session lifecycle.
pub mod session;
/// Console logging and optional profiling trace setup.
pub mod telemetry;
/// Menus and the legacy HUD layout editor.
pub mod ui;

/// Re-export of the canvas font module used by both the HUD and UI.
pub use qf_render::canvas::font;
