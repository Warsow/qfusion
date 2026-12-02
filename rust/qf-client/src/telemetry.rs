//! Tracing and optional Chrome/Profiling telemetry initialization.
//!
//! [`crate::telemetry::TraceOptions::from_args`] separates trace-only flags from normal CLI parsing and recognizes
//! `QF_TRACE` as a default trace output path.  [`crate::telemetry::Telemetry::init`] installs a global tracing
//! subscriber for console output and, in profile builds, an optional Chrome trace file.
//! [`crate::telemetry::parse_frame_limit`] validates positive integer frame limits shared with CLI parsing.
//!
//! # Example
//!
//! ```
//! use qf_client::telemetry::parse_frame_limit;
//!
//! assert_eq!(parse_frame_limit("240").unwrap(), 240);
//! assert!(parse_frame_limit("0").is_err());
//! ```

use clap::Parser;
use std::path::PathBuf;

use tracing::Metadata;
use tracing_subscriber::filter::filter_fn;
use tracing_subscriber::prelude::*;
use tracing_subscriber::{EnvFilter, fmt, registry::Registry};

#[cfg(any(feature = "profile", test))]
const TRACE_FILTER: &str = "info,qf_client::gpu=debug,qf_render::gpu=debug,qf_client::audio=debug,wgpu_core=warn,wgpu_core::command=info,wgpu_core::command::transfer=warn,wgpu_core::command::memory_init=warn,wgpu_core::command::ray_tracing=warn,wgpu_core::present=info,wgpu_hal=info,naga=warn,winit=warn";
#[cfg(any(feature = "profile", test))]
const TRACE_FILTER_WITH_WGPU: &str = "info,qf_client::gpu=debug,qf_render::gpu=debug,qf_client::audio=debug,wgpu_core=info,wgpu_hal=info,naga=warn,winit=warn";

/// Trace output and optional frame limit parsed from process arguments and `QF_TRACE`.
#[derive(Clone, Debug, Default)]
pub struct TraceOptions {
    /// Chrome trace file path, from `--trace`, `--trace=...`, or `QF_TRACE`.
    pub path: Option<PathBuf>,
    /// Positive redraw limit from `--trace-frames`, if present.
    pub frames: Option<u64>,
}

#[derive(Debug, Parser)]
#[command(
    name = "qf-client",
    disable_help_flag = true,
    disable_version_flag = true
)]
struct TraceCli {
    #[arg(long, value_name = "FILE")]
    trace: Option<PathBuf>,

    #[arg(
        long = "trace-frames",
        value_name = "N",
        value_parser = parse_frame_limit
    )]
    trace_frames: Option<u64>,
}

impl TraceOptions {
    /// Parse trace options without consuming normal CLI options.
    ///
    /// `QF_TRACE` supplies the initial path.  A later `--trace` or `--trace=...` replaces it.
    /// `--trace-frames`/`--trace-frames=...` supplies a positive frame limit.  Frames require a
    /// path from either `--trace` or `QF_TRACE`.
    ///
    /// # Errors
    ///
    /// Returns missing-value or malformed `--trace-frames` strings, a frame-limit-without-path
    /// error, invalid clap errors, a profile-build requirement, or invalid custom trace filters
    /// encountered later during [`Telemetry::init`].
    pub fn from_args() -> Result<Self, String> {
        let mut options = Self {
            path: std::env::var_os("QF_TRACE").map(PathBuf::from),
            frames: None,
        };
        let mut clap_args = vec![std::ffi::OsString::from("qf-client")];
        let mut args = std::env::args_os().skip(1);
        while let Some(arg) = args.next() {
            let text = arg.to_string_lossy();
            if text == "--trace" {
                clap_args.push(arg);
                clap_args.push(
                    args.next()
                        .ok_or_else(|| "--trace requires a file".to_string())?,
                );
            } else if text.starts_with("--trace=") {
                clap_args.push(arg);
            } else if text == "--trace-frames" {
                clap_args.push(arg);
                clap_args.push(
                    args.next().ok_or_else(|| {
                        "--trace-frames requires a positive frame count".to_string()
                    })?,
                );
            } else if text.starts_with("--trace-frames=") {
                clap_args.push(arg);
            }
        }
        let parsed = TraceCli::try_parse_from(clap_args).map_err(|error| {
            let text = error.to_string();
            if text.contains("--trace-frames requires a positive integer") {
                "--trace-frames requires a positive integer".to_owned()
            } else {
                text
            }
        })?;
        if parsed.trace.is_some() {
            options.path = parsed.trace;
        }
        options.frames = parsed.trace_frames;
        if options.frames.is_some() && options.path.is_none() {
            return Err("--trace-frames requires --trace or QF_TRACE".into());
        }
        #[cfg(not(feature = "profile"))]
        if options.path.is_some() {
            return Err("--trace requires building qf-client with --features profile".into());
        }
        Ok(options)
    }
}

/// Initialized global tracing subscriber and optional Chrome trace flush guard.
///
/// In profile builds with a trace path, dropping this value flushes the Chrome trace guard.
/// In non-profile builds there is no trace flush guard and `--trace` is rejected during
/// [`TraceOptions::from_args`].
pub struct Telemetry {
    #[cfg(feature = "profile")]
    _flush_guard: Option<tracing_chrome::FlushGuard>,
}

impl Telemetry {
    /// Install the global console and optional Chrome tracing subscriber.
    ///
    /// `RUST_LOG` replaces the default console filter.  Otherwise warnings/errors are defaulted
    /// for WGPU/NAGA while info and shader-specific environment overrides are applied.  Profile
    /// builds with a trace path create parent directories, open the file, and install a Chrome
    /// layer filtered by `QF_TRACE_FILTER` or the built-in GPU/audio filter.
    ///
    /// # Errors
    ///
    /// Returns invalid `RUST_LOG` or profile trace-filter strings, trace-directory creation or
    /// file creation errors, or failure to install the global tracing subscriber.
    pub fn init(_options: &TraceOptions) -> Result<Self, String> {
        let filter = console_filter()?;
        #[cfg(feature = "profile")]
        let (chrome, guard) = if let Some(path) = &_options.path {
            if let Some(parent) = path.parent().filter(|p| !p.as_os_str().is_empty()) {
                std::fs::create_dir_all(parent).map_err(|e| {
                    format!("cannot create trace directory {}: {e}", parent.display())
                })?;
            }
            let file = std::fs::File::create(path)
                .map_err(|e| format!("cannot create trace file {}: {e}", path.display()))?;
            let (layer, guard) = tracing_chrome::ChromeLayerBuilder::<Registry>::new()
                .writer(file)
                .include_args(true)
                .include_locations(true)
                .trace_style(tracing_chrome::TraceStyle::Threaded)
                .build();
            (Some(layer.with_filter(trace_filter()?)), Some(guard))
        } else {
            (None, None)
        };
        let fmt_layer = fmt::layer()
            .with_ansi(cfg!(not(feature = "profile")))
            .with_target(true)
            .with_filter(filter)
            .with_filter(filter_fn(console_event));
        #[cfg(feature = "profile")]
        tracing::subscriber::set_global_default(Registry::default().with(chrome).with(fmt_layer))
            .map_err(|e| format!("cannot initialize tracing subscriber: {e}"))?;
        #[cfg(not(feature = "profile"))]
        tracing::subscriber::set_global_default(Registry::default().with(fmt_layer))
            .map_err(|e| format!("cannot initialize tracing subscriber: {e}"))?;

        #[cfg(feature = "profile")]
        return Ok(Self {
            _flush_guard: guard,
        });
        #[cfg(not(feature = "profile"))]
        Ok(Self {})
    }
}

fn console_filter() -> Result<EnvFilter, String> {
    if let Some(filter) = std::env::var_os("RUST_LOG") {
        return EnvFilter::try_new(filter.to_string_lossy().as_ref())
            .map_err(|e| format!("invalid RUST_LOG filter: {e}"));
    }
    let mut directives = "info,wgpu_core=warn,wgpu_hal=warn,naga=warn".to_string();
    if std::env::var_os("QF_SHADER_WARNINGS").is_some() {
        directives.push_str(",qf_client::world=info,qf_render::world=info");
    }
    if std::env::var_os("QF_DEBUG_SHADERS").is_some() {
        directives.push_str(",qf_client::world=debug,qf_render::world=debug");
    }
    EnvFilter::try_new(directives).map_err(|e| format!("invalid tracing filter: {e}"))
}

#[cfg(feature = "profile")]
fn trace_filter() -> Result<EnvFilter, String> {
    match std::env::var("QF_TRACE_FILTER") {
        Ok(custom) => build_trace_filter(Some(&custom), false),
        Err(std::env::VarError::NotPresent) => {
            let trace_wgpu = std::env::var_os("QF_TRACE_WGPU")
                .is_some_and(|value| !value.is_empty() && value != "0");
            build_trace_filter(None, trace_wgpu)
        }
        Err(std::env::VarError::NotUnicode(_)) => {
            Err("invalid QF_TRACE_FILTER filter: value is not valid Unicode".into())
        }
    }
}

#[cfg(any(feature = "profile", test))]
fn build_trace_filter(custom: Option<&str>, trace_wgpu: bool) -> Result<EnvFilter, String> {
    let directives = custom.unwrap_or(if trace_wgpu {
        TRACE_FILTER_WITH_WGPU
    } else {
        TRACE_FILTER
    });
    EnvFilter::try_new(directives).map_err(|e| {
        if custom.is_some() {
            format!("invalid QF_TRACE_FILTER filter: {e}")
        } else {
            format!("invalid tracing filter: {e}")
        }
    })
}

fn console_event(metadata: &Metadata<'_>) -> bool {
    metadata.fields().field("tracy.frame_mark").is_none()
}

/// Parse a positive redraw frame limit.
///
/// The value must be an unsigned 64-bit integer greater than zero.  Zero, negative, empty,
/// and non-numeric values return `"--trace-frames requires a positive integer"`.
///
/// # Errors
///
/// Returns the fixed CLI validation string for every invalid value.
pub fn parse_frame_limit(value: &str) -> Result<u64, String> {
    value
        .parse::<u64>()
        .ok()
        .filter(|frames| *frames > 0)
        .ok_or("--trace-frames requires a positive integer".into())
}

#[cfg(test)]
mod tests {
    use std::sync::{Arc, Mutex};

    use tracing_subscriber::Layer;
    use tracing_subscriber::layer::Context;
    use tracing_subscriber::prelude::*;

    use super::{
        TRACE_FILTER, TRACE_FILTER_WITH_WGPU, build_trace_filter, console_event, parse_frame_limit,
    };

    #[test]
    fn frame_limit_requires_positive_integer() {
        assert_eq!(parse_frame_limit("12").unwrap(), 12);
        for invalid in ["", "0", "-1", "lots"] {
            assert!(parse_frame_limit(invalid).is_err(), "{invalid}");
        }
    }

    #[test]
    fn trace_filter_builds_defaults_and_parses_custom_filter() {
        assert!(build_trace_filter(None, false).is_ok());
        assert!(build_trace_filter(None, true).is_ok());

        let custom = build_trace_filter(Some("warn,qf_client=trace"), true).unwrap();
        assert!(custom.to_string().contains("qf_client=trace"));
    }

    #[test]
    fn trace_filter_contains_qf_render_directives() {
        assert!(TRACE_FILTER.contains("qf_render::gpu=debug"));
        assert!(TRACE_FILTER_WITH_WGPU.contains("qf_render::gpu=debug"));
    }

    #[test]
    fn trace_filter_reports_invalid_custom_filter() {
        let error = build_trace_filter(Some("qf_client=definitely-not-a-level"), false)
            .expect_err("invalid custom filter should fail");
        assert!(
            error.starts_with("invalid QF_TRACE_FILTER filter: "),
            "{error}"
        );
    }

    #[test]
    fn console_filter_rejects_frame_mark_events() {
        struct RecordDecisions(Arc<Mutex<Vec<bool>>>);

        impl<S> Layer<S> for RecordDecisions
        where
            S: tracing::Subscriber,
        {
            fn on_event(&self, event: &tracing::Event<'_>, _ctx: Context<'_, S>) {
                self.0.lock().unwrap().push(console_event(event.metadata()));
            }
        }

        let decisions = Arc::new(Mutex::new(Vec::new()));
        let subscriber = tracing_subscriber::registry().with(RecordDecisions(decisions.clone()));
        tracing::subscriber::with_default(subscriber, || {
            tracing::info!(tracy.frame_mark = true);
            tracing::info!("ordinary event");
        });

        assert_eq!(*decisions.lock().unwrap(), [false, true]);
    }
}
