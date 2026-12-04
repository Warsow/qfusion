//! Managed local `qf-server` process lifecycle for the game client.
//!
//! `LocalServerProcess` owns the server child, continuously drains both pipes,
//! performs the startup handshake, and attempts bounded reaping on exit paths.
//! The future network-session owner must send UDP disconnect first; this type
//! does not send network traffic itself.

use crate::session::types::GametypeKind;
use std::ffi::OsStr;
use std::fmt;
use std::io::Read;
use std::net::SocketAddr;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::{Arc, Condvar, Mutex};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

const MAX_STDOUT_LINE_BYTES: usize = 64 * 1024;
const STDERR_TAIL_BYTES: usize = 16 * 1024;

/// Configuration for spawning a managed local game server.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LocalServerConfig {
    pub map_input: PathBuf,
    pub entry: Option<String>,
    pub game_dirs: Vec<PathBuf>,
    pub gametype: GametypeKind,
    pub bots: u8,
    pub start_match: bool,
    pub server_bin: Option<PathBuf>,
    pub startup_timeout: Duration,
}

/// Parsed result from a successful local-server `READY` line.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ServerReadyInfo {
    pub bind_addr: std::net::SocketAddr,
    pub spawn_count: Option<u32>,
    pub map_name: Option<String>,
    pub raw_line: String,
}

/// Errors produced while locating, starting, or managing a local server.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum LocalServerError {
    ExplicitBinaryNotFile {
        path: PathBuf,
        detail: String,
    },
    EnvironmentBinaryNotFile {
        path: PathBuf,
        detail: String,
    },
    BinaryNotFound {
        server_name: String,
        searched: Vec<PathBuf>,
    },
    SpawnFailed {
        executable: PathBuf,
        detail: String,
    },
    ServerBuildFailed {
        detail: String,
    },
    ServerBuildTimeout {
        timeout: Duration,
        cleanup_detail: Option<String>,
    },
    ReaderThreadFailed {
        stream: String,
        detail: String,
    },
    StartupFailed {
        exit_code: Option<i32>,
        stderr_tail: String,
    },
    StartupTimeout {
        stderr_tail: String,
    },
    Crashed {
        exit_code: Option<i32>,
        stderr_tail: String,
    },
    CleanupFailed {
        detail: String,
    },
}

impl fmt::Display for LocalServerError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ExplicitBinaryNotFile { path, detail } => write!(
                formatter,
                "explicit server binary '{}' is not a usable file: {}",
                path.display(),
                detail
            ),
            Self::EnvironmentBinaryNotFile { path, detail } => write!(
                formatter,
                "QF_SERVER_BIN '{}' is not a usable file: {}",
                path.display(),
                detail
            ),
            Self::BinaryNotFound {
                server_name,
                searched,
            } => {
                write!(formatter, "could not find {server_name}")?;
                if !searched.is_empty() {
                    write!(formatter, "; searched:")?;
                    for path in searched {
                        write!(formatter, " {}", path.display())?;
                    }
                }
                Ok(())
            }
            Self::SpawnFailed { executable, detail } => write!(
                formatter,
                "failed to spawn local server '{}': {}",
                executable.display(),
                detail
            ),
            Self::ServerBuildFailed { detail } => {
                write!(formatter, "failed to build local qf-server: {detail}")
            }
            Self::ServerBuildTimeout {
                timeout,
                cleanup_detail,
            } => {
                write!(
                    formatter,
                    "timed out building local qf-server after {timeout:?}"
                )?;
                if let Some(detail) = cleanup_detail {
                    write!(formatter, "; cargo cleanup: {detail}")?;
                }
                Ok(())
            }
            Self::ReaderThreadFailed { stream, detail } => {
                write!(formatter, "local server {stream} reader failed: {detail}")
            }
            Self::StartupFailed {
                exit_code,
                stderr_tail,
            } => match exit_code {
                Some(code) => write!(
                    formatter,
                    "local server exited before READY (code {code}); stderr: {stderr_tail}"
                ),
                None => write!(
                    formatter,
                    "local server exited before READY (no exit code); stderr: {stderr_tail}"
                ),
            },
            Self::StartupTimeout { stderr_tail } => write!(
                formatter,
                "timed out waiting for local server READY; stderr: {stderr_tail}"
            ),
            Self::Crashed {
                exit_code,
                stderr_tail,
            } => match exit_code {
                Some(code) => write!(
                    formatter,
                    "local server crashed unexpectedly (code {code}); stderr: {stderr_tail}"
                ),
                None => write!(
                    formatter,
                    "local server crashed unexpectedly (no exit code); stderr: {stderr_tail}"
                ),
            },
            Self::CleanupFailed { detail } => {
                write!(formatter, "local server cleanup failed: {detail}")
            }
        }
    }
}

impl std::error::Error for LocalServerError {}

fn server_name() -> &'static str {
    if cfg!(windows) {
        "qf-server.exe"
    } else {
        "qf-server"
    }
}

fn file_metadata_error(path: &Path) -> String {
    match std::fs::metadata(path) {
        Ok(metadata) if metadata.is_file() => String::new(),
        Ok(_) => "path is not a file".to_owned(),
        Err(error) => error.to_string(),
    }
}

fn is_regular_file(path: &Path) -> bool {
    std::fs::metadata(path).is_ok_and(|metadata| metadata.is_file())
}

const SERVER_BUILD_TIMEOUT: Duration = Duration::from_secs(300);
const AUTO_BUILT_SERVER_STARTUP_TIMEOUT: Duration = Duration::from_secs(300);

fn client_target_dir(current_exe: &Path) -> Option<(PathBuf, bool)> {
    let expected_name = if cfg!(windows) {
        "qf-client.exe"
    } else {
        "qf-client"
    };
    if current_exe.file_name()? != OsStr::new(expected_name) {
        return None;
    }
    let profile = current_exe.parent()?.file_name()?.to_str()?;
    let release = match profile {
        "debug" => false,
        "release" => true,
        _ => return None,
    };
    Some((current_exe.parent()?.parent()?.to_path_buf(), release))
}

fn cargo_workspace_root() -> Option<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent()?.parent()?;
    (root.join("Cargo.toml").is_file()
        && root
            .join("rust")
            .join("qf-server")
            .join("Cargo.toml")
            .is_file())
    .then(|| root.to_path_buf())
}

fn build_server_binary(
    target_dir: &Path,
    release: bool,
    workspace_root: &Path,
) -> Result<PathBuf, LocalServerError> {
    let manifest = workspace_root.join("Cargo.toml");
    let mut command = Command::new("cargo");
    command
        .arg("build")
        .arg("--manifest-path")
        .arg(&manifest)
        .arg("--bin")
        .arg("qf-server")
        .env("CARGO_TARGET_DIR", target_dir)
        .stdin(Stdio::null());
    if release {
        command.arg("--release");
    }

    let child = command
        .spawn()
        .map_err(|error| LocalServerError::ServerBuildFailed {
            detail: format!("could not start cargo: {error}"),
        })?;
    let mut cleanup = ChildCleanupGuard::new(child);
    let deadline = Instant::now() + SERVER_BUILD_TIMEOUT;
    loop {
        let status = match cleanup
            .child_mut()
            .expect("cargo child remains supervised until it exits")
            .try_wait()
        {
            Ok(Some(status)) => status,
            Ok(None) => {
                if Instant::now() >= deadline {
                    let cleanup_detail = cleanup.take().and_then(|child| reap_child(child).err());
                    return Err(LocalServerError::ServerBuildTimeout {
                        timeout: SERVER_BUILD_TIMEOUT,
                        cleanup_detail,
                    });
                }
                thread::sleep(Duration::from_millis(50));
                continue;
            }
            Err(error) => {
                return Err(LocalServerError::ServerBuildFailed {
                    detail: format!("could not supervise cargo: {error}"),
                });
            }
        };

        if !status.success() {
            return Err(LocalServerError::ServerBuildFailed {
                detail: format!("cargo exited with {status}"),
            });
        }
        break;
    }

    let profile = if release { "release" } else { "debug" };
    let executable = target_dir.join(profile).join(server_name());
    if !is_regular_file(&executable) {
        return Err(LocalServerError::ServerBuildFailed {
            detail: format!(
                "cargo succeeded but '{}' was not created",
                executable.display()
            ),
        });
    }
    Ok(executable)
}

struct ServerBinaryResolution {
    executable: PathBuf,
    built_on_demand: bool,
}

fn resolve_server_binary_with_fallback(
    explicit: Option<&Path>,
    env_server_bin: Option<&OsStr>,
    current_exe: Option<&Path>,
    path_value: Option<&OsStr>,
) -> Result<ServerBinaryResolution, LocalServerError> {
    match resolve_server_binary_with(explicit, env_server_bin, current_exe, path_value) {
        Ok(executable) => Ok(ServerBinaryResolution {
            executable,
            built_on_demand: false,
        }),
        Err(error @ LocalServerError::BinaryNotFound { .. })
            if explicit.is_none() && env_server_bin.is_none_or(OsStr::is_empty) =>
        {
            let Some(current_exe) = current_exe else {
                return Err(error);
            };
            let Some((target_dir, release)) = client_target_dir(current_exe) else {
                return Err(error);
            };
            let Some(workspace_root) = cargo_workspace_root() else {
                return Err(error);
            };
            let executable = build_server_binary(&target_dir, release, &workspace_root)?;
            Ok(ServerBinaryResolution {
                executable,
                built_on_demand: true,
            })
        }
        Err(error) => Err(error),
    }
}

fn resolve_server_binary_for_current_process(
    explicit: Option<&Path>,
) -> Result<ServerBinaryResolution, LocalServerError> {
    let env_server_bin = std::env::var_os("QF_SERVER_BIN");
    let current_exe = std::env::current_exe().ok();
    let path_value = std::env::var_os("PATH");
    resolve_server_binary_with_fallback(
        explicit,
        env_server_bin.as_deref(),
        current_exe.as_deref(),
        path_value.as_deref(),
    )
}

fn resolve_server_binary_with(
    explicit: Option<&Path>,
    env_server_bin: Option<&OsStr>,
    current_exe: Option<&Path>,
    path_value: Option<&OsStr>,
) -> Result<PathBuf, LocalServerError> {
    if let Some(explicit) = explicit {
        let detail = file_metadata_error(explicit);
        if detail.is_empty() {
            return Ok(explicit.to_path_buf());
        }
        return Err(LocalServerError::ExplicitBinaryNotFile {
            path: explicit.to_path_buf(),
            detail,
        });
    }

    if let Some(env_server_bin) = env_server_bin
        && !env_server_bin.is_empty()
    {
        let path = PathBuf::from(env_server_bin);
        let detail = file_metadata_error(&path);
        if detail.is_empty() {
            return Ok(path);
        }
        return Err(LocalServerError::EnvironmentBinaryNotFile { path, detail });
    }

    let name = server_name();
    let mut searched = Vec::new();
    if let Some(executable) = current_exe
        && let Some(parent) = executable.parent()
    {
        let sibling = parent.join(name);
        searched.push(sibling.clone());
        if is_regular_file(&sibling) {
            return Ok(sibling);
        }
    }

    if let Some(path_value) = path_value {
        for directory in std::env::split_paths(path_value) {
            let candidate = directory.join(name);
            searched.push(candidate.clone());
            if is_regular_file(&candidate) {
                return Ok(candidate);
            }
        }
    }

    Err(LocalServerError::BinaryNotFound {
        server_name: name.to_owned(),
        searched,
    })
}

/// Resolves the local server executable, building it for eligible workspace launches.
///
/// Resolution is explicit path, non-empty `QF_SERVER_BIN`, executable sibling, then `PATH`.
/// Only when all are absent does a client in this source workspace's debug/release target
/// directory build the server on demand. Invalid explicit or environment paths fail immediately.
pub fn resolve_server_binary(explicit: Option<&Path>) -> Result<PathBuf, LocalServerError> {
    resolve_server_binary_for_current_process(explicit).map(|resolution| resolution.executable)
}

/// Parses one complete local-server readiness line.
///
/// The first token must be `READY` and the second token must be a valid
/// `SocketAddr`. Optional `spawn_count=<u32>` and `map=<name>` tokens are
/// recognized; unknown tokens are ignored.
pub fn parse_ready_line(line: &str) -> Option<ServerReadyInfo> {
    let raw_line = line.trim_end_matches(['\r', '\n']).to_owned();
    let mut tokens = raw_line.split_whitespace();
    if tokens.next()? != "READY" {
        return None;
    }

    let bind_addr = tokens.next()?.parse::<SocketAddr>().ok()?;
    let mut spawn_count = None;
    let mut map_name = None;

    for token in tokens {
        if token == "spawn_count" || token.starts_with("spawn_count=") {
            let value = token.strip_prefix("spawn_count=")?;
            if value.is_empty() {
                return None;
            }
            spawn_count = Some(value.parse::<u32>().ok()?);
        } else if token == "map" || token.starts_with("map=") {
            let value = token.strip_prefix("map=")?;
            if value.is_empty() {
                return None;
            }
            map_name = Some(value.to_owned());
        }
    }

    Some(ServerReadyInfo {
        bind_addr,
        spawn_count,
        map_name,
        raw_line,
    })
}
fn append_bounded_tail(tail: &mut Vec<u8>, chunk: &[u8]) {
    if chunk.len() >= STDERR_TAIL_BYTES {
        tail.clear();
        tail.extend_from_slice(&chunk[chunk.len() - STDERR_TAIL_BYTES..]);
        return;
    }
    let overflow = tail
        .len()
        .saturating_add(chunk.len())
        .saturating_sub(STDERR_TAIL_BYTES);
    if overflow > 0 {
        tail.drain(..overflow.min(tail.len()));
    }
    tail.extend_from_slice(chunk);
}

#[derive(Default)]
struct ReaderState {
    ready: Option<ServerReadyInfo>,
    ready_published_at: Option<Instant>,
    stdout_done: bool,
    stdout_error: Option<String>,
    stderr_done: bool,
    stderr_error: Option<String>,
    stderr_tail: Vec<u8>,
}

type StartupClock = Arc<dyn Fn() -> Instant + Send + Sync>;

fn system_startup_clock() -> StartupClock {
    Arc::new(Instant::now)
}

struct ReaderShared {
    state: Mutex<ReaderState>,
    changed: Condvar,
    clock: StartupClock,
}

impl ReaderShared {
    #[cfg(test)]
    fn new() -> Self {
        Self::new_with_clock(system_startup_clock())
    }

    fn new_with_clock(clock: StartupClock) -> Self {
        Self {
            state: Mutex::new(ReaderState::default()),
            changed: Condvar::new(),
            clock,
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, ReaderState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }
}
fn drain_stdout(mut reader: impl Read, shared: Arc<ReaderShared>) {
    let mut buffer = [0_u8; 8192];
    let mut line = Vec::<u8>::new();
    let mut too_long = false;

    loop {
        match reader.read(&mut buffer) {
            Ok(0) => {
                let mut state = shared.lock();
                state.stdout_done = true;
                shared.changed.notify_all();
                break;
            }
            Ok(count) => {
                for byte in &buffer[..count] {
                    if *byte == b'\n' {
                        if !too_long
                            && let Ok(text) = std::str::from_utf8(&line)
                            && let Some(info) = parse_ready_line(text)
                        {
                            let mut state = shared.lock();
                            if state.ready.is_none() {
                                state.ready = Some(info);
                                state.ready_published_at = Some((shared.clock)());
                                shared.changed.notify_all();
                            }
                        }
                        line.clear();
                        too_long = false;
                    } else if !too_long {
                        if line.len() < MAX_STDOUT_LINE_BYTES {
                            line.push(*byte);
                        } else {
                            line.clear();
                            too_long = true;
                        }
                    }
                }
            }
            Err(error) => {
                let mut state = shared.lock();
                state.stdout_done = true;
                state.stdout_error = Some(error.to_string());
                shared.changed.notify_all();
                break;
            }
        }
    }
}

fn drain_stderr(mut reader: impl Read, shared: Arc<ReaderShared>) {
    let mut buffer = [0_u8; 8192];
    loop {
        match reader.read(&mut buffer) {
            Ok(0) => {
                let mut state = shared.lock();
                state.stderr_done = true;
                shared.changed.notify_all();
                break;
            }
            Ok(count) => {
                let mut state = shared.lock();
                append_bounded_tail(&mut state.stderr_tail, &buffer[..count]);
            }
            Err(error) => {
                let mut state = shared.lock();
                state.stderr_done = true;
                state.stderr_error = Some(error.to_string());
                shared.changed.notify_all();
                break;
            }
        }
    }
}

fn tail_text(shared: &Arc<ReaderShared>) -> String {
    let state = shared.lock();
    let mut text = String::from_utf8_lossy(&state.stderr_tail)
        .trim()
        .to_owned();
    if let Some(error) = &state.stderr_error {
        if !text.is_empty() {
            text.push('\n');
        }
        text.push_str("stderr reader error: ");
        text.push_str(error);
    }
    text
}

#[derive(Clone)]
struct ReaderFailure {
    stream: String,
    detail: String,
}

fn reader_failure_from_state(state: &ReaderState) -> Option<ReaderFailure> {
    let (stream, detail) = if let Some(error) = &state.stdout_error {
        ("stdout", error)
    } else if let Some(error) = &state.stderr_error {
        ("stderr", error)
    } else {
        return None;
    };
    Some(ReaderFailure {
        stream: stream.to_owned(),
        detail: detail.clone(),
    })
}

fn reader_failure_error(shared: &Arc<ReaderShared>, failure: ReaderFailure) -> LocalServerError {
    let diagnostics = tail_text(shared);
    let published_detail = {
        let state = shared.lock();
        reader_failure_from_state(&state)
            .filter(|published| published.stream == failure.stream)
            .map(|published| published.detail)
    };
    let mut detail = format!("I/O error: {}", published_detail.unwrap_or(failure.detail));
    if !diagnostics.is_empty() {
        detail.push_str("; stderr diagnostics: ");
        detail.push_str(&diagnostics);
    }
    LocalServerError::ReaderThreadFailed {
        stream: failure.stream,
        detail,
    }
}

const STDERR_DONE_WAIT: Duration = Duration::from_millis(75);

fn wait_for_stderr_done(shared: &Arc<ReaderShared>) {
    let deadline = Instant::now().checked_add(STDERR_DONE_WAIT);
    let mut state = shared.lock();
    loop {
        if state.stderr_done {
            return;
        }
        let remaining = match deadline {
            Some(deadline) => deadline.saturating_duration_since(Instant::now()),
            None => STDERR_DONE_WAIT,
        };
        if remaining.is_zero() {
            return;
        }
        let (next, result) = match shared.changed.wait_timeout(state, remaining) {
            Ok(waited) => waited,
            Err(poisoned) => poisoned.into_inner(),
        };
        state = next;
        if result.timed_out() {
            return;
        }
    }
}
#[derive(Default)]
struct StartupHooks {
    after_deadline_before_spawn: Option<Box<dyn FnOnce()>>,
    after_child_spawn_before_readers: Option<Box<dyn FnOnce(u32)>>,
    after_readers_started: Option<Box<dyn FnOnce()>>,
    after_ready_observed: Option<Box<dyn FnOnce()>>,
}

fn fail_reader(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
    failure: ReaderFailure,
) -> LocalServerError {
    let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
    wait_for_stderr_done(shared);
    if let Some(detail) = cleanup_error {
        return LocalServerError::CleanupFailed {
            detail: format!(
                "while handling {} reader failure ({}): {detail}",
                failure.stream, failure.detail
            ),
        };
    }
    reader_failure_error(shared, failure)
}

fn fail_startup(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
    error: LocalServerError,
) -> LocalServerError {
    let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
    wait_for_stderr_done(shared);
    if let Some(detail) = cleanup_error {
        return LocalServerError::CleanupFailed {
            detail: format!("while handling {error}: {detail}"),
        };
    }
    error
}
fn startup_timeout(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
) -> LocalServerError {
    let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
    wait_for_stderr_done(shared);
    let timeout = LocalServerError::StartupTimeout {
        stderr_tail: tail_text(shared),
    };
    if let Some(detail) = cleanup_error {
        return LocalServerError::CleanupFailed {
            detail: format!("while handling {timeout}: {detail}"),
        };
    }
    timeout
}

fn startup_failed(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
    exit_code: Option<i32>,
) -> LocalServerError {
    // The preceding try_wait returned the exit status and has already reaped it.
    let _ = cleanup.take();
    wait_for_stderr_done(shared);
    LocalServerError::StartupFailed {
        exit_code,
        stderr_tail: tail_text(shared),
    }
}

fn await_startup(
    mut cleanup: ChildCleanupGuard,
    reader_shared: Arc<ReaderShared>,
    stdout_reader: JoinHandle<()>,
    stderr_reader: JoinHandle<()>,
    deadline: Option<Instant>,
    clock: StartupClock,
    mut hooks: StartupHooks,
) -> Result<LocalServerProcess, LocalServerError> {
    loop {
        let (snapshot_ready, snapshot_published, snapshot_stdout_done, initial_failure) = {
            let state = reader_shared.lock();
            (
                state.ready.clone(),
                state.ready_published_at,
                state.stdout_done,
                reader_failure_from_state(&state),
            )
        };

        if let Some(failure) = initial_failure {
            return Err(fail_reader(&mut cleanup, &reader_shared, failure));
        }

        if let (Some(info), Some(published)) = (snapshot_ready, snapshot_published) {
            if let Some(hook) = hooks.after_ready_observed.take() {
                hook();
            }

            let status = match cleanup.child_mut() {
                Some(child) => child.try_wait(),
                None => {
                    return Err(LocalServerError::Crashed {
                        exit_code: None,
                        stderr_tail: tail_text(&reader_shared),
                    });
                }
            };
            match status {
                Ok(Some(status)) => {
                    let failure = {
                        let state = reader_shared.lock();
                        reader_failure_from_state(&state)
                    };
                    if let Some(failure) = failure {
                        return Err(fail_reader(&mut cleanup, &reader_shared, failure));
                    }
                    return Err(startup_failed(&mut cleanup, &reader_shared, status.code()));
                }
                Ok(None) => {}
                Err(error) => {
                    let failure = {
                        let state = reader_shared.lock();
                        reader_failure_from_state(&state)
                    };
                    if let Some(failure) = failure {
                        return Err(fail_reader(&mut cleanup, &reader_shared, failure));
                    }
                    return Err(fail_startup(
                        &mut cleanup,
                        &reader_shared,
                        LocalServerError::ReaderThreadFailed {
                            stream: "process".to_owned(),
                            detail: format!("try_wait failed after READY: {error}"),
                        },
                    ));
                }
            }

            let state = reader_shared.lock();
            if let Some(failure) = reader_failure_from_state(&state) {
                drop(state);
                return Err(fail_reader(&mut cleanup, &reader_shared, failure));
            }
            let ready_info = state.ready.clone().unwrap_or(info);
            let ready_published_at = state.ready_published_at.unwrap_or(published);

            // The final reader-error check and fresh clock sample are performed under the
            // shared state lock. This decision is the startup handoff linearization
            // point; subsequent reader errors are post-handoff events.
            let final_now = clock();
            let accepted = deadline
                .is_some_and(|deadline| ready_published_at < deadline && final_now < deadline);
            if !accepted {
                drop(state);
                return Err(startup_timeout(&mut cleanup, &reader_shared));
            }

            let Some(child) = cleanup.take() else {
                drop(state);
                return Err(LocalServerError::Crashed {
                    exit_code: None,
                    stderr_tail: tail_text(&reader_shared),
                });
            };
            drop(state);
            return Ok(LocalServerProcess {
                child: Some(child),
                ready_info,
                reader_shared,
                _stdout_reader: Some(stdout_reader),
                _stderr_reader: Some(stderr_reader),
            });
        }

        let status = match cleanup.child_mut() {
            Some(child) => child.try_wait(),
            None => {
                return Err(LocalServerError::Crashed {
                    exit_code: None,
                    stderr_tail: tail_text(&reader_shared),
                });
            }
        };
        match status {
            Ok(Some(status)) => {
                let failure = {
                    let state = reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = failure {
                    return Err(fail_reader(&mut cleanup, &reader_shared, failure));
                }
                return Err(startup_failed(&mut cleanup, &reader_shared, status.code()));
            }
            Ok(None) => {}
            Err(error) => {
                let failure = {
                    let state = reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = failure {
                    return Err(fail_reader(&mut cleanup, &reader_shared, failure));
                }
                return Err(fail_startup(
                    &mut cleanup,
                    &reader_shared,
                    LocalServerError::ReaderThreadFailed {
                        stream: "process".to_owned(),
                        detail: format!("try_wait failed: {error}"),
                    },
                ));
            }
        }

        let state = reader_shared.lock();
        if let Some(failure) = reader_failure_from_state(&state) {
            drop(state);
            return Err(fail_reader(&mut cleanup, &reader_shared, failure));
        }
        if state.ready.is_some() {
            drop(state);
            continue;
        }
        if snapshot_stdout_done || state.stdout_done {
            drop(state);
            let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
            wait_for_stderr_done(&reader_shared);
            if let Some(detail) = cleanup_error {
                return Err(LocalServerError::CleanupFailed {
                    detail: format!("while handling stdout EOF before READY: {detail}"),
                });
            }
            let stderr_tail = tail_text(&reader_shared);
            let mut detail = "stdout reached EOF before READY".to_owned();
            if !stderr_tail.is_empty() {
                detail.push_str("; stderr: ");
                detail.push_str(&stderr_tail);
            }
            return Err(LocalServerError::ReaderThreadFailed {
                stream: "stdout".to_owned(),
                detail,
            });
        }

        let now = clock();
        if deadline.is_none_or(|deadline| now >= deadline) {
            drop(state);
            return Err(startup_timeout(&mut cleanup, &reader_shared));
        }
        let _ = reader_shared
            .changed
            .wait_timeout(state, Duration::from_millis(1));
    }
}
struct ChildCleanupGuard {
    child: Option<Child>,
}

impl ChildCleanupGuard {
    fn new(child: Child) -> Self {
        Self { child: Some(child) }
    }
    fn child_mut(&mut self) -> Option<&mut Child> {
        self.child.as_mut()
    }
    fn take(&mut self) -> Option<Child> {
        self.child.take()
    }
}

const CHILD_REAP_TIMEOUT: Duration = Duration::from_secs(2);
const CHILD_REAP_POLL_INTERVAL: Duration = Duration::from_millis(10);

trait ChildCleanupOps {
    fn try_wait_exited(&mut self) -> std::io::Result<bool>;
    fn kill(&mut self) -> std::io::Result<()>;
}

impl ChildCleanupOps for Child {
    fn try_wait_exited(&mut self) -> std::io::Result<bool> {
        self.try_wait().map(|status| status.is_some())
    }

    fn kill(&mut self) -> std::io::Result<()> {
        Child::kill(self)
    }
}

fn reap_child_with(child: &mut impl ChildCleanupOps, timeout: Duration) -> Result<(), String> {
    match child.try_wait_exited() {
        Ok(true) => return Ok(()),
        Ok(false) => {}
        Err(_) => {}
    }

    if let Err(kill_error) = child.kill() {
        return match child.try_wait_exited() {
            Ok(true) => Ok(()),
            Ok(false) => Err(format!(
                "kill failed ({kill_error}) while the child is still running; it was not waited on"
            )),
            Err(status_error) => Err(format!(
                "kill failed ({kill_error}) and child exit could not be verified ({status_error})"
            )),
        };
    }

    let deadline = Instant::now() + timeout;
    loop {
        match child.try_wait_exited() {
            Ok(true) => return Ok(()),
            Ok(false) if Instant::now() < deadline => {
                thread::sleep(
                    CHILD_REAP_POLL_INTERVAL
                        .min(deadline.saturating_duration_since(Instant::now())),
                );
            }
            Ok(false) => {
                return Err(format!(
                    "kill succeeded but the child did not exit within {timeout:?}; it was not waited on"
                ));
            }
            Err(error) => {
                return Err(format!(
                    "kill succeeded but child exit could not be verified ({error})"
                ));
            }
        }
    }
}

fn reap_child(mut child: Child) -> Result<(), String> {
    reap_child_with(&mut child, CHILD_REAP_TIMEOUT)
}

impl Drop for ChildCleanupGuard {
    fn drop(&mut self) {
        if let Some(child) = self.child.take() {
            let _ = reap_child(child);
        }
    }
}

/// A running managed local server process.
///
/// Dropping this value makes a bounded best-effort attempt to kill and reap the
/// child when necessary. It does not block indefinitely if the operating system
/// refuses to kill the child or does not report its exit. This cleanup is not
/// guaranteed for process abort, forced OS termination, or `process::exit`; use
/// the Area 4 server idle timeout as a complementary safeguard.
pub struct LocalServerProcess {
    child: Option<Child>,
    ready_info: ServerReadyInfo,
    reader_shared: Arc<ReaderShared>,
    _stdout_reader: Option<JoinHandle<()>>,
    _stderr_reader: Option<JoinHandle<()>>,
}

impl LocalServerProcess {
    /// Spawns a local server and waits for its startup `READY` line.
    ///
    /// After READY is observed, startup verifies the child and both readers,
    /// then checks reader errors and samples a fresh monotonic `final_now` while
    /// holding the reader-state lock. That synchronized decision is the success
    /// handoff linearization point.
    pub fn spawn(config: &LocalServerConfig) -> Result<Self, LocalServerError> {
        Self::spawn_with_clock(config, system_startup_clock(), StartupHooks::default())
    }

    fn spawn_with_clock(
        config: &LocalServerConfig,
        clock: StartupClock,
        mut hooks: StartupHooks,
    ) -> Result<Self, LocalServerError> {
        let resolution = resolve_server_binary_for_current_process(config.server_bin.as_deref())?;
        let executable = resolution.executable;
        let startup_timeout = if resolution.built_on_demand {
            config
                .startup_timeout
                .max(AUTO_BUILT_SERVER_STARTUP_TIMEOUT)
        } else {
            config.startup_timeout
        };
        let gametype = match &config.gametype {
            GametypeKind::Bomb => "bomb",
            GametypeKind::Freeplay => "freeplay",
            GametypeKind::Custom(name) => name.as_str(),
        };

        let mut command = Command::new(&executable);
        command
            .arg(&config.map_input)
            .arg("--bind")
            .arg("127.0.0.1:0")
            .arg("--no-pure")
            .arg("--no-http-content")
            .arg("--exit-on-disconnect")
            .arg("--gametype")
            .arg(gametype);

        if let Some(entry) = &config.entry {
            command.arg("--entry").arg(entry);
        }
        for game_dir in &config.game_dirs {
            command.arg("--game-dir").arg(game_dir);
        }
        if config.bots > 0 {
            command.arg("--bots").arg(config.bots.to_string());
        }
        if config.start_match {
            command.arg("--start-match");
        }

        let deadline = clock().checked_add(startup_timeout);
        if let Some(hook) = hooks.after_deadline_before_spawn.take() {
            hook();
        }
        let child = match command
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
        {
            Ok(child) => child,
            Err(error) => {
                return Err(LocalServerError::SpawnFailed {
                    executable,
                    detail: error.to_string(),
                });
            }
        };

        let mut cleanup = ChildCleanupGuard::new(child);
        if let Some(hook) = hooks.after_child_spawn_before_readers.take() {
            let child_id = cleanup
                .child_mut()
                .map(|child| child.id())
                .unwrap_or_default();
            hook(child_id);
        }

        let stderr_pipe = match cleanup.child_mut().and_then(|child| child.stderr.take()) {
            Some(pipe) => pipe,
            None => {
                return Err(LocalServerError::ReaderThreadFailed {
                    stream: "stderr".to_owned(),
                    detail: "child stderr pipe is unavailable".to_owned(),
                });
            }
        };
        let stdout_pipe = match cleanup.child_mut().and_then(|child| child.stdout.take()) {
            Some(pipe) => pipe,
            None => {
                return Err(LocalServerError::ReaderThreadFailed {
                    stream: "stdout".to_owned(),
                    detail: "child stdout pipe is unavailable".to_owned(),
                });
            }
        };

        let reader_shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
        let stderr_shared = Arc::clone(&reader_shared);
        let stderr_reader = match thread::Builder::new()
            .name("qf-server-stderr".to_owned())
            .spawn(move || drain_stderr(stderr_pipe, stderr_shared))
        {
            Ok(handle) => handle,
            Err(error) => {
                let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
                wait_for_stderr_done(&reader_shared);
                if let Some(detail) = cleanup_error {
                    return Err(LocalServerError::CleanupFailed {
                        detail: format!("failed to start stderr reader ({error}); {detail}"),
                    });
                }
                return Err(LocalServerError::ReaderThreadFailed {
                    stream: "stderr".to_owned(),
                    detail: error.to_string(),
                });
            }
        };

        let stdout_shared = Arc::clone(&reader_shared);
        let stdout_reader = match thread::Builder::new()
            .name("qf-server-stdout".to_owned())
            .spawn(move || drain_stdout(stdout_pipe, stdout_shared))
        {
            Ok(handle) => handle,
            Err(error) => {
                let cleanup_error = cleanup.take().and_then(|child| reap_child(child).err());
                wait_for_stderr_done(&reader_shared);
                if let Some(detail) = cleanup_error {
                    return Err(LocalServerError::CleanupFailed {
                        detail: format!("failed to start stdout reader ({error}); {detail}"),
                    });
                }
                return Err(LocalServerError::ReaderThreadFailed {
                    stream: "stdout".to_owned(),
                    detail: error.to_string(),
                });
            }
        };

        if let Some(hook) = hooks.after_readers_started.take() {
            hook();
        }
        await_startup(
            cleanup,
            reader_shared,
            stdout_reader,
            stderr_reader,
            deadline,
            clock,
            hooks,
        )
    }

    /// Returns the parsed startup handshake information.
    pub fn ready_info(&self) -> &ServerReadyInfo {
        &self.ready_info
    }

    /// Returns the server socket address announced by `READY`.
    pub fn server_addr(&self) -> SocketAddr {
        self.ready_info.bind_addr
    }

    /// Reports whether the server is alive and its stdout/stderr readers remain healthy.
    ///
    /// A reader I/O error triggers bounded child cleanup; cleanup failures are
    /// returned as `LocalServerError::CleanupFailed`. Ordinary EOF after READY is
    /// nonfatal while the child remains alive.
    pub fn check_alive(&mut self) -> Result<(), LocalServerError> {
        let Some(child) = self.child.as_mut() else {
            wait_for_stderr_done(&self.reader_shared);
            return Err(LocalServerError::Crashed {
                exit_code: None,
                stderr_tail: tail_text(&self.reader_shared),
            });
        };

        match child.try_wait() {
            Ok(Some(status)) => {
                self.child = None;
                wait_for_stderr_done(&self.reader_shared);
                let mut stderr_tail = tail_text(&self.reader_shared);
                let reader_failure = {
                    let state = self.reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = reader_failure {
                    if !stderr_tail.is_empty() {
                        stderr_tail.push('\n');
                    }
                    stderr_tail.push_str(&format!(
                        "{} reader I/O error: {}",
                        failure.stream, failure.detail
                    ));
                }
                Err(LocalServerError::Crashed {
                    exit_code: status.code(),
                    stderr_tail,
                })
            }
            Ok(None) => {
                let failure = {
                    let state = self.reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = failure {
                    let cleanup_error = self.child.take().and_then(|child| reap_child(child).err());
                    wait_for_stderr_done(&self.reader_shared);
                    if let Some(detail) = cleanup_error {
                        return Err(LocalServerError::CleanupFailed {
                            detail: format!(
                                "while handling {} reader failure: {detail}",
                                failure.stream
                            ),
                        });
                    }
                    return Err(reader_failure_error(&self.reader_shared, failure));
                }
                Ok(())
            }
            Err(error) => {
                let failure = {
                    let state = self.reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = failure {
                    let cleanup_error = self.child.take().and_then(|child| reap_child(child).err());
                    wait_for_stderr_done(&self.reader_shared);
                    if let Some(detail) = cleanup_error {
                        return Err(LocalServerError::CleanupFailed {
                            detail: format!(
                                "while handling {} reader failure: {detail}",
                                failure.stream
                            ),
                        });
                    }
                    return Err(reader_failure_error(&self.reader_shared, failure));
                }
                wait_for_stderr_done(&self.reader_shared);
                Err(LocalServerError::Crashed {
                    exit_code: None,
                    stderr_tail: format!(
                        "process status check failed: {error}; {}",
                        tail_text(&self.reader_shared)
                    ),
                })
            }
        }
    }

    /// Shuts the server down after the network owner has sent UDP disconnect.
    ///
    /// The process is given up to `grace` to exit on its own, then cleanup makes
    /// a bounded best-effort kill and reap attempt. This method is idempotent after
    /// an observed exit or shutdown and never performs an unbounded blocking wait.
    pub fn shutdown(&mut self, grace: Duration) {
        let deadline = Instant::now().checked_add(grace);
        loop {
            let exited = match self.child.as_mut() {
                Some(child) => match child.try_wait() {
                    Ok(Some(_)) => true,
                    Ok(None) => false,
                    Err(_) => false,
                },
                None => true,
            };
            if exited {
                break;
            }
            if let Some(deadline) = deadline {
                if Instant::now() >= deadline {
                    break;
                }
            } else {
                break;
            }
            thread::sleep(Duration::from_millis(10));
        }

        if let Some(child) = self.child.take() {
            let _ = reap_child(child);
        }
        wait_for_stderr_done(&self.reader_shared);
    }
}
impl Drop for LocalServerProcess {
    fn drop(&mut self) {
        if let Some(child) = self.child.take() {
            let _ = reap_child(child);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ffi::OsString;
    use std::fs;
    use std::process::Command;
    use std::sync::atomic::{AtomicU64, Ordering};

    static HELPER_SEQUENCE: AtomicU64 = AtomicU64::new(0);

    fn target_helper_root() -> PathBuf {
        if let Some(target) = std::env::var_os("CARGO_TARGET_DIR") {
            PathBuf::from(target)
        } else {
            std::env::current_exe()
                .ok()
                .and_then(|path| path.parent().map(Path::to_path_buf))
                .unwrap_or_else(|| PathBuf::from("target"))
        }
    }

    struct HelperFixture {
        dir: PathBuf,
        binary: PathBuf,
    }

    impl Drop for HelperFixture {
        fn drop(&mut self) {
            let _ = fs::remove_file(&self.binary);
            let _ = fs::remove_dir_all(&self.dir);
        }
    }

    fn compile_helper() -> HelperFixture {
        let root = target_helper_root();
        let sequence = HELPER_SEQUENCE.fetch_add(1, Ordering::Relaxed);
        let dir = root.join(format!(
            "qf-local-server-test-{}-{sequence}",
            std::process::id()
        ));
        fs::create_dir_all(&dir).expect("create target helper directory");
        let source = dir.join("helper.rs");
        let binary = dir.join(if cfg!(windows) {
            "qf-server-helper.exe"
        } else {
            "qf-server-helper"
        });

        let helper_source = r#"
use std::io::Write;
use std::thread;
use std::time::Duration;

fn arg_after(args: &[String], name: &str) -> Option<String> {
    args.windows(2).find_map(|pair| if pair[0] == name { Some(pair[1].clone()) } else { None })
}
fn entry_path(args: &[String]) -> Option<String> { arg_after(args, "--entry") }
fn write_evidence(args: &[String]) {
    if let Some(path) = entry_path(args) {
        let mut text = format!("PID={}\n", std::process::id());
        for arg in args { text.push_str("ARG="); text.push_str(arg); text.push('\n'); }
        let _ = std::fs::write(path, text);
    }
}
fn append_marker(args: &[String]) {
    if let Some(path) = entry_path(args) {
        use std::io::Write as _;
        if let Ok(mut file) = std::fs::OpenOptions::new().append(true).open(path) {
            let _ = writeln!(file, "POST_READY_COMPLETE");
            let _ = file.flush();
        }
    }
}
fn flood(stream: &mut impl Write, size: usize) {
    let chunk = vec![b'x'; 8192];
    let mut remaining = size;
    while remaining > 0 {
        let count = remaining.min(chunk.len());
        let _ = stream.write_all(&chunk[..count]);
        let _ = stream.flush();
        remaining -= count;
    }
}
fn main() {
    let args: Vec<String> = std::env::args().collect();
    let mode = args.get(1).map(String::as_str).unwrap_or("ready");
    match mode {
        "early" => {
            eprintln!("early boom on stderr");
            let _ = std::io::stderr().flush();
            std::process::exit(23);
        }
        "timeout" => {
            write_evidence(&args);
            eprintln!("timeout child stderr tail");
            let _ = std::io::stderr().flush();
            thread::sleep(Duration::from_secs(30));
        }
        "crash" => {
            write_evidence(&args);
            println!("READY 127.0.0.1:42123 spawn_count=1 map=wbomb1");
            let _ = std::io::stdout().flush();
            thread::sleep(Duration::from_millis(250));
            eprintln!("post-ready crash diagnostic 42");
            let _ = std::io::stderr().flush();
            std::process::exit(42);
        }
        "shutdown" => {
            write_evidence(&args);
            println!("READY 127.0.0.1:42123 spawn_count=2 map=shutdown");
            let _ = std::io::stdout().flush();
            thread::sleep(Duration::from_millis(100));
        }
        "ready-then-exit" => {
            write_evidence(&args);
            println!("READY 127.0.0.1:42123 spawn_count=1 map=raced");
            let _ = std::io::stdout().flush();
            std::process::exit(29);
        }
        "ready-stay" | "ready" => {
            write_evidence(&args);
            println!("READY 127.0.0.1:42123 spawn_count=2 map=wbomb1 unknown=x");
            let _ = std::io::stdout().flush();
            thread::sleep(Duration::from_secs(30));
        }
        "no-optionals" => {
            if args.iter().any(|arg| arg == "--entry" || arg == "--game-dir" || arg == "--bots" || arg == "--start-match") {
                eprintln!("unexpected optional flag");
                std::process::exit(26);
            }
            println!("READY 127.0.0.1:42125 spawn_count=1 map=nooptionals");
            let _ = std::io::stdout().flush();
            thread::sleep(Duration::from_secs(30));
        }
        "flood-ready" => {
            write_evidence(&args);

            let pre_out = thread::spawn(|| { let mut stream = std::io::stdout(); flood(&mut stream, 128 * 1024); });
            let pre_err = thread::spawn(|| { let mut stream = std::io::stderr(); flood(&mut stream, 256 * 1024); });
            let _ = pre_out.join();
            let _ = pre_err.join();

            let mut out = std::io::stdout();
            let mut err = std::io::stderr();
            let _ = err.write_all(b"\n");
            let _ = out.write_all(b"\nREADY 127.0.0.1:42124 spawn_count=3 map=floodmap\n");
            let _ = err.flush();
            let _ = out.flush();

            let post_out = thread::spawn(|| { let mut stream = std::io::stdout(); flood(&mut stream, 256 * 1024); });
            let post_err = thread::spawn(|| { let mut stream = std::io::stderr(); flood(&mut stream, 256 * 1024); });
            let _ = post_out.join();
            let _ = post_err.join();
            append_marker(&args);
            thread::sleep(Duration::from_secs(30));
        }
        _ => { eprintln!("unknown helper mode"); std::process::exit(24); }
    }
}
"#;

        fs::write(&source, helper_source).expect("write target helper source");
        let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| OsString::from("rustc"));
        let status = Command::new(rustc)
            .arg(&source)
            .arg("-o")
            .arg(&binary)
            .status()
            .expect("run rustc for test helper");
        assert!(status.success(), "helper compilation failed");
        HelperFixture { dir, binary }
    }
    fn helper_config(
        helper: &HelperFixture,
        mode: &str,
        evidence: Option<&Path>,
        timeout: Duration,
    ) -> LocalServerConfig {
        LocalServerConfig {
            map_input: PathBuf::from(mode),
            entry: evidence.map(|path| path.to_string_lossy().into_owned()),
            game_dirs: Vec::new(),
            gametype: GametypeKind::Bomb,
            bots: 0,
            start_match: false,
            server_bin: Some(helper.binary.clone()),
            startup_timeout: timeout,
        }
    }

    fn fake_clock() -> (StartupClock, Arc<AtomicU64>) {
        let origin = Instant::now();
        let offset_ms = Arc::new(AtomicU64::new(0));
        let clock_offset = Arc::clone(&offset_ms);
        let clock: StartupClock =
            Arc::new(move || origin + Duration::from_millis(clock_offset.load(Ordering::SeqCst)));
        (clock, offset_ms)
    }

    fn read_pid(path: &Path) -> u32 {
        let text = fs::read_to_string(path).expect("read helper pid evidence");
        text.lines()
            .find_map(|line| line.strip_prefix("PID="))
            .expect("PID evidence")
            .parse()
            .expect("numeric PID")
    }
    fn pid_alive(pid: u32) -> bool {
        if cfg!(windows) {
            let output = Command::new("tasklist")
                .args(["/FO", "CSV", "/NH", "/FI"])
                .arg(format!("PID eq {pid}"))
                .output();
            match output {
                Ok(output) => String::from_utf8_lossy(&output.stdout).contains(&pid.to_string()),
                Err(_) => true,
            }
        } else {
            let output = Command::new("ps")
                .args(["-p", &pid.to_string(), "-o", "pid="])
                .output();
            match output {
                Ok(output) => !output.stdout.is_empty(),
                Err(_) => true,
            }
        }
    }
    fn wait_for_pid_exit_id(pid: u32) {
        assert_ne!(pid, 0, "expected a captured helper PID");
        let deadline = Instant::now() + Duration::from_secs(3);
        while pid_alive(pid) && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(25));
        }
        assert!(!pid_alive(pid), "helper process {pid} remained alive");
    }

    fn wait_for_pid_exit(path: &Path) {
        wait_for_pid_exit_id(read_pid(path));
    }

    fn force_kill_pid(pid: u32) {
        if cfg!(windows) {
            let _ = Command::new("taskkill")
                .args(["/PID", &pid.to_string(), "/T", "/F"])
                .output();
        } else {
            let _ = Command::new("kill").args(["-9", &pid.to_string()]).output();
        }
    }
    fn launch_live_helper(helper: &HelperFixture, evidence: Option<&Path>) -> Child {
        let mut command = Command::new(&helper.binary);
        command
            .arg("ready-stay")
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        if let Some(evidence) = evidence {
            command.arg("--entry").arg(evidence);
        }
        command.spawn().expect("spawn live helper child")
    }

    fn injected_startup<R1, R2>(
        child: Child,
        shared: Arc<ReaderShared>,
        clock: StartupClock,
        timeout: Duration,
        hooks: StartupHooks,
        stdout: R1,
        stderr: R2,
    ) -> Result<LocalServerProcess, LocalServerError>
    where
        R1: Read + Send + 'static,
        R2: Read + Send + 'static,
    {
        let deadline = clock().checked_add(timeout);
        let stdout_shared = Arc::clone(&shared);
        let stdout_reader = thread::spawn(move || drain_stdout(stdout, stdout_shared));
        let stderr_shared = Arc::clone(&shared);
        let stderr_reader = thread::spawn(move || drain_stderr(stderr, stderr_shared));
        await_startup(
            ChildCleanupGuard::new(child),
            shared,
            stdout_reader,
            stderr_reader,
            deadline,
            clock,
            hooks,
        )
    }

    fn wait_for_reader_error(shared: &Arc<ReaderShared>, stream: &str) {
        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            let state = shared.lock();
            let failed = match stream {
                "stdout" => state.stdout_error.is_some(),
                "stderr" => state.stderr_error.is_some(),
                _ => false,
            };
            if failed {
                return;
            }
            assert!(Instant::now() < deadline, "{stream} reader did not fail");
            drop(state);
            thread::sleep(Duration::from_millis(1));
        }
    }

    struct ImmediateReadError(&'static str);

    impl Read for ImmediateReadError {
        fn read(&mut self, _buffer: &mut [u8]) -> std::io::Result<usize> {
            Err(std::io::Error::other(self.0))
        }
    }

    struct GateThenError {
        first_bytes: Option<std::io::Cursor<Vec<u8>>>,
        gate: std::sync::mpsc::Receiver<()>,
        detail: &'static str,
        gate_opened: bool,
    }

    impl GateThenError {
        fn new(
            first_bytes: Option<&[u8]>,
            gate: std::sync::mpsc::Receiver<()>,
            detail: &'static str,
        ) -> Self {
            Self {
                first_bytes: first_bytes.map(|bytes| std::io::Cursor::new(bytes.to_vec())),
                gate,
                detail,
                gate_opened: false,
            }
        }
    }

    impl Read for GateThenError {
        fn read(&mut self, buffer: &mut [u8]) -> std::io::Result<usize> {
            if let Some(bytes) = &mut self.first_bytes {
                if bytes.position() < bytes.get_ref().len() as u64 {
                    return bytes.read(buffer);
                }
                self.first_bytes = None;
            }
            if !self.gate_opened {
                let _ = self.gate.recv();
                self.gate_opened = true;
                return Err(std::io::Error::other(self.detail));
            }
            Err(std::io::Error::other(self.detail))
        }
    }

    struct GateThenEof(std::sync::mpsc::Receiver<()>);

    impl Read for GateThenEof {
        fn read(&mut self, _buffer: &mut [u8]) -> std::io::Result<usize> {
            let _ = self.0.recv();
            Ok(0)
        }
    }

    struct GateThenBytesEof {
        gate: std::sync::mpsc::Receiver<()>,
        bytes: Option<std::io::Cursor<Vec<u8>>>,
        opened: bool,
    }

    impl Read for GateThenBytesEof {
        fn read(&mut self, buffer: &mut [u8]) -> std::io::Result<usize> {
            if !self.opened {
                let _ = self.gate.recv();
                self.opened = true;
                self.bytes = Some(std::io::Cursor::new(
                    b"delayed stderr diagnostic bytes".to_vec(),
                ));
            }
            self.bytes
                .as_mut()
                .expect("delayed bytes available")
                .read(buffer)
        }
    }
    #[test]
    fn parses_ready_variants_and_rejects_malformed_values() {
        let info = parse_ready_line("READY 127.0.0.1:27015").unwrap();
        assert_eq!(info.bind_addr, "127.0.0.1:27015".parse().unwrap());
        assert_eq!(info.spawn_count, None);
        assert_eq!(info.map_name, None);

        let info = parse_ready_line("READY [::1]:27016 spawn_count=12 map=wbomb1 unknown=ignored")
            .unwrap();
        assert_eq!(info.bind_addr, "[::1]:27016".parse().unwrap());
        assert_eq!(info.spawn_count, Some(12));
        assert_eq!(info.map_name, Some("wbomb1".to_owned()));
        assert_eq!(
            info.raw_line,
            "READY [::1]:27016 spawn_count=12 map=wbomb1 unknown=ignored"
        );

        assert!(parse_ready_line("NOTREADY 127.0.0.1:27015").is_none());
        assert!(parse_ready_line("READY not-an-address").is_none());
        assert!(parse_ready_line("READY 127.0.0.1:27015 spawn_count=bad").is_none());
        assert!(parse_ready_line("READY 127.0.0.1:27015 spawn_count=").is_none());
        assert!(parse_ready_line("READY 127.0.0.1:27015 map=").is_none());
    }
    #[test]
    fn startup_deadline_is_sampled_before_launch_and_final_handoff() {
        let helper = compile_helper();

        let (clock, offset) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let clock_offset = Arc::clone(&offset);
        let mut config = helper_config(&helper, "ready-stay", None, Duration::from_millis(10));
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
                clock_offset.store(10, Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock(&config, clock, hooks),
            Err(LocalServerError::StartupTimeout { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);

        let (clock, offset) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let clock_offset = Arc::clone(&offset);
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
                clock_offset.store(11, Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock(&config, clock, hooks),
            Err(LocalServerError::StartupTimeout { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);
        let (clock, offset) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let clock_offset = Arc::clone(&offset);
        config.startup_timeout = Duration::from_millis(10);
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
            })),
            after_ready_observed: Some(Box::new(move || {
                clock_offset.store(10, Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock(&config, clock, hooks),
            Err(LocalServerError::StartupTimeout { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);

        let (clock, offset) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let clock_offset = Arc::clone(&offset);
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
            })),
            after_ready_observed: Some(Box::new(move || {
                clock_offset.store(11, Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock(&config, clock, hooks),
            Err(LocalServerError::StartupTimeout { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);

        let (clock, offset) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
            })),
            after_ready_observed: Some(Box::new(move || {
                offset.store(9, Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        let mut process = LocalServerProcess::spawn_with_clock(&config, clock, hooks)
            .expect("READY before the strict startup deadline should succeed");
        let pid = captured_pid.load(Ordering::SeqCst) as u32;
        process.shutdown(Duration::ZERO);
        wait_for_pid_exit_id(pid);

        let (clock, _) = fake_clock();
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        config.startup_timeout = Duration::ZERO;
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                pid_slot.store(u64::from(pid), Ordering::SeqCst);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock(&config, clock, hooks),
            Err(LocalServerError::StartupTimeout { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);
    }
    #[test]
    fn reader_error_between_ready_observation_and_handoff_wins() {
        let helper = compile_helper();
        let ready_line = b"READY 127.0.0.1:42123 spawn_count=1 map=handoff-race\n";

        for stream in ["stdout", "stderr"] {
            let (clock, _) = fake_clock();
            let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
            let child = launch_live_helper(&helper, None);
            let pid = child.id();
            let (stdout_sender, stdout_receiver) = std::sync::mpsc::channel();
            let (stderr_sender, stderr_receiver) = std::sync::mpsc::channel();
            let failure_shared = Arc::clone(&shared);
            let hooks = StartupHooks {
                // Startup has observed READY but has not reached its handoff check.
                // Let the reader publish its injected error before continuing.
                after_ready_observed: Some(Box::new(move || {
                    if stream == "stdout" {
                        stdout_sender.send(()).expect("release stdout reader error");
                    } else {
                        stderr_sender.send(()).expect("release stderr reader error");
                    }
                    wait_for_reader_error(&failure_shared, stream);
                })),
                ..StartupHooks::default()
            };
            let stdout: Box<dyn Read + Send> = if stream == "stdout" {
                Box::new(GateThenError::new(
                    Some(ready_line),
                    stdout_receiver,
                    "handoff-window stdout failure",
                ))
            } else {
                Box::new(std::io::Cursor::new(ready_line.to_vec()))
            };
            let stderr: Box<dyn Read + Send> = if stream == "stderr" {
                Box::new(GateThenError::new(
                    None,
                    stderr_receiver,
                    "handoff-window stderr failure",
                ))
            } else {
                Box::new(std::io::Cursor::new(Vec::<u8>::new()))
            };

            let result = injected_startup(
                child,
                Arc::clone(&shared),
                clock,
                Duration::from_secs(2),
                hooks,
                stdout,
                stderr,
            );
            match result {
                Err(LocalServerError::ReaderThreadFailed {
                    stream: actual,
                    detail,
                }) => {
                    assert_eq!(actual, stream);
                    assert!(detail.contains("handoff-window"));
                }
                Err(error) => panic!("reader error lost to another startup result: {error}"),
                Ok(_) => panic!("reader error between READY and handoff was accepted"),
            }
            wait_for_pid_exit_id(pid);
        }
    }

    #[test]
    fn injected_reader_errors_drive_startup_and_check_alive() {
        let helper = compile_helper();
        let ready_line = b"READY 127.0.0.1:42123 spawn_count=1 map=injected\n";

        for stream in ["stdout", "stderr"] {
            let (clock, _) = fake_clock();
            let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
            let child = launch_live_helper(&helper, None);
            let pid = child.id();
            let (release_sender, release_receiver) = std::sync::mpsc::channel();
            let stdout: Box<dyn Read + Send> = if stream == "stdout" {
                Box::new(ImmediateReadError("synthetic stdout failure"))
            } else {
                Box::new(GateThenEof(release_receiver))
            };
            let stderr: Box<dyn Read + Send> = if stream == "stderr" {
                Box::new(ImmediateReadError("synthetic stderr failure"))
            } else {
                Box::new(std::io::Cursor::new(Vec::<u8>::new()))
            };
            let result = injected_startup(
                child,
                Arc::clone(&shared),
                clock,
                Duration::from_secs(2),
                StartupHooks::default(),
                stdout,
                stderr,
            );
            match result {
                Err(LocalServerError::ReaderThreadFailed {
                    stream: actual,
                    detail,
                }) => {
                    assert_eq!(actual, stream);
                    assert!(detail.contains("synthetic"), "unexpected detail: {detail}");
                }
                Err(error) => panic!("unexpected pre-READY reader error: {error}"),
                Ok(_) => panic!("pre-READY {stream} reader error was accepted"),
            }
            if stream == "stderr" {
                release_sender
                    .send(())
                    .expect("release blocked stdout reader");
                let deadline = Instant::now() + Duration::from_secs(2);
                while !shared.lock().stdout_done && Instant::now() < deadline {
                    thread::sleep(Duration::from_millis(1));
                }
                assert!(
                    shared.lock().stdout_done,
                    "blocked stdout reader did not finish"
                );
            }
            wait_for_pid_exit_id(pid);
        }

        for stream in ["stdout", "stderr"] {
            let (clock, _) = fake_clock();
            let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
            let child = launch_live_helper(&helper, None);
            let pid = child.id();
            let (stdout_sender, stdout_receiver) = std::sync::mpsc::channel();
            let (stderr_sender, stderr_receiver) = std::sync::mpsc::channel();
            let failure_shared = Arc::clone(&shared);
            let hooks = StartupHooks {
                after_ready_observed: Some(Box::new(move || {
                    if stream == "stdout" {
                        stdout_sender
                            .send(())
                            .expect("release post-READY stdout reader");
                    } else {
                        stderr_sender
                            .send(())
                            .expect("release post-READY stderr reader");
                    }
                    wait_for_reader_error(&failure_shared, stream);
                })),
                ..StartupHooks::default()
            };
            let stdout: Box<dyn Read + Send> = if stream == "stdout" {
                Box::new(GateThenError::new(
                    Some(ready_line),
                    stdout_receiver,
                    "synthetic stdout failure after READY",
                ))
            } else {
                Box::new(std::io::Cursor::new(ready_line.to_vec()))
            };
            let stderr: Box<dyn Read + Send> = if stream == "stderr" {
                Box::new(GateThenError::new(
                    None,
                    stderr_receiver,
                    "synthetic stderr failure after READY",
                ))
            } else {
                Box::new(std::io::Cursor::new(Vec::<u8>::new()))
            };
            let result = injected_startup(
                child,
                Arc::clone(&shared),
                clock,
                Duration::from_secs(2),
                hooks,
                stdout,
                stderr,
            );
            match result {
                Err(LocalServerError::ReaderThreadFailed {
                    stream: actual,
                    detail,
                }) => {
                    assert_eq!(actual, stream);
                    assert!(detail.contains("synthetic"), "unexpected detail: {detail}");
                }
                Err(error) => panic!("unexpected post-READY reader error: {error}"),
                Ok(_) => panic!("post-READY {stream} reader error was accepted"),
            }
            wait_for_pid_exit_id(pid);
        }

        for stream in ["stdout", "stderr"] {
            let (clock, _) = fake_clock();
            let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
            let child = launch_live_helper(&helper, None);
            let pid = child.id();
            let (release_sender, release_receiver) = std::sync::mpsc::channel();
            let stdout: Box<dyn Read + Send> = if stream == "stdout" {
                Box::new(GateThenError::new(
                    Some(ready_line),
                    release_receiver,
                    "synthetic stdout health failure",
                ))
            } else {
                Box::new(std::io::Cursor::new(ready_line.to_vec()))
            };
            let (stderr, stderr_release) = if stream == "stderr" {
                let (sender, receiver) = std::sync::mpsc::channel();
                (
                    Box::new(GateThenError::new(
                        None,
                        receiver,
                        "synthetic stderr health failure",
                    )) as Box<dyn Read + Send>,
                    Some(sender),
                )
            } else {
                (
                    Box::new(std::io::Cursor::new(Vec::<u8>::new())) as Box<dyn Read + Send>,
                    None,
                )
            };
            let mut process = injected_startup(
                child,
                Arc::clone(&shared),
                clock,
                Duration::from_secs(2),
                StartupHooks::default(),
                stdout,
                stderr,
            )
            .expect("post-READY readers initially healthy");
            if stream == "stderr" {
                stderr_release
                    .expect("stderr health release sender")
                    .send(())
                    .expect("release stderr health reader");
            } else {
                release_sender
                    .send(())
                    .expect("release stdout health reader");
            }
            wait_for_reader_error(&shared, stream);
            match process.check_alive() {
                Err(LocalServerError::ReaderThreadFailed {
                    stream: actual,
                    detail,
                }) => {
                    assert_eq!(actual, stream);
                    assert!(detail.contains("synthetic"), "unexpected detail: {detail}");
                }
                Err(error) => panic!("unexpected check_alive result: {error}"),
                Ok(()) => panic!("check_alive ignored {stream} I/O failure"),
            }
            wait_for_pid_exit_id(pid);
        }

        let (clock, _) = fake_clock();
        let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
        let child = launch_live_helper(&helper, None);
        let pid = child.id();
        let mut process = injected_startup(
            child,
            Arc::clone(&shared),
            clock,
            Duration::from_secs(2),
            StartupHooks::default(),
            std::io::Cursor::new(ready_line.to_vec()),
            std::io::Cursor::new(Vec::<u8>::new()),
        )
        .expect("normal post-READY EOF should not fail startup");
        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            let state = shared.lock();
            let both_done = state.stdout_done && state.stderr_done;
            drop(state);
            if both_done || Instant::now() >= deadline {
                break;
            }
            thread::sleep(Duration::from_millis(1));
        }
        assert!(
            process.check_alive().is_ok(),
            "normal EOF killed a live child"
        );
        process.shutdown(Duration::ZERO);
        wait_for_pid_exit_id(pid);
    }

    #[test]
    fn reader_errors_include_delayed_stderr_and_bounded_pipe_wait() {
        let helper = compile_helper();

        let (clock, _) = fake_clock();
        let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
        let child = launch_live_helper(&helper, None);
        let pid = child.id();
        let (release_sender, release_receiver) = std::sync::mpsc::channel();
        let delayed_sender = release_sender.clone();
        let delayed_thread = thread::spawn(move || {
            thread::sleep(Duration::from_millis(10));
            let _ = delayed_sender.send(());
        });
        let result = injected_startup(
            child,
            Arc::clone(&shared),
            clock,
            Duration::from_secs(2),
            StartupHooks::default(),
            ImmediateReadError("synthetic stdout failure"),
            GateThenBytesEof {
                gate: release_receiver,
                bytes: None,
                opened: false,
            },
        );
        let detail = match result {
            Err(LocalServerError::ReaderThreadFailed { stream, detail }) => {
                assert_eq!(stream, "stdout");
                detail
            }
            Err(error) => panic!("unexpected delayed-diagnostic result: {error}"),
            Ok(_) => panic!("stdout I/O error was accepted"),
        };
        assert!(
            detail.contains("delayed stderr diagnostic bytes"),
            "{detail}"
        );
        delayed_thread
            .join()
            .expect("delayed diagnostic signal thread");
        wait_for_pid_exit_id(pid);

        let (clock, _) = fake_clock();
        let shared = Arc::new(ReaderShared::new_with_clock(Arc::clone(&clock)));
        let child = launch_live_helper(&helper, None);
        let pid = child.id();
        let (release_sender, release_receiver) = std::sync::mpsc::channel();
        let started = Instant::now();
        let result = injected_startup(
            child,
            Arc::clone(&shared),
            clock,
            Duration::from_secs(2),
            StartupHooks::default(),
            ImmediateReadError("synthetic stdout failure with inherited pipe"),
            GateThenEof(release_receiver),
        );
        assert!(matches!(
            result,
            Err(LocalServerError::ReaderThreadFailed { .. })
        ));
        assert!(
            started.elapsed() < Duration::from_millis(500),
            "startup waited too long for descendant-held stderr pipe: {:?}",
            started.elapsed()
        );
        release_sender
            .send(())
            .expect("release descendant-like inherited pipe");
        let deadline = Instant::now() + Duration::from_secs(2);
        while !shared.lock().stderr_done && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(1));
        }
        assert!(
            shared.lock().stderr_done,
            "inherited pipe reader did not finish"
        );
        wait_for_pid_exit_id(pid);
    }
    #[test]
    fn reader_state_signals_eof_and_errors() {
        struct Eof;
        impl std::io::Read for Eof {
            fn read(&mut self, _buffer: &mut [u8]) -> std::io::Result<usize> {
                Ok(0)
            }
        }
        struct ReadError;
        impl std::io::Read for ReadError {
            fn read(&mut self, _buffer: &mut [u8]) -> std::io::Result<usize> {
                Err(std::io::Error::other("synthetic read failure"))
            }
        }
        struct DelayedEof {
            receiver: std::sync::mpsc::Receiver<()>,
        }
        impl std::io::Read for DelayedEof {
            fn read(&mut self, _buffer: &mut [u8]) -> std::io::Result<usize> {
                let _ = self.receiver.recv();
                Ok(0)
            }
        }

        let stdout_eof = Arc::new(ReaderShared::new());
        drain_stdout(Eof, Arc::clone(&stdout_eof));
        {
            let state = stdout_eof.lock();
            assert!(state.stdout_done);
            assert!(state.stdout_error.is_none());
            assert!(state.ready.is_none());
        }

        let stdout_error = Arc::new(ReaderShared::new());
        drain_stdout(ReadError, Arc::clone(&stdout_error));
        {
            let state = stdout_error.lock();
            assert!(state.stdout_done);
            assert_eq!(
                state.stdout_error.as_deref(),
                Some("synthetic read failure")
            );
        }

        let stderr_error = Arc::new(ReaderShared::new());
        drain_stderr(ReadError, Arc::clone(&stderr_error));
        wait_for_stderr_done(&stderr_error);
        assert!(tail_text(&stderr_error).contains("stderr reader error: synthetic read failure"));

        let (delayed_eof_sender, delayed_eof_receiver) = std::sync::mpsc::channel();
        let delayed_stderr = Arc::new(ReaderShared::new());
        let delayed_thread_shared = Arc::clone(&delayed_stderr);
        let delayed_thread = thread::spawn(move || {
            drain_stderr(
                DelayedEof {
                    receiver: delayed_eof_receiver,
                },
                delayed_thread_shared,
            );
        });

        let timeout_started = Instant::now();
        wait_for_stderr_done(&delayed_stderr);
        let timeout_elapsed = timeout_started.elapsed();
        assert!(timeout_elapsed < Duration::from_millis(250));
        {
            let state = delayed_stderr.lock();
            assert!(
                !state.stderr_done,
                "delayed stderr EOF unexpectedly completed early"
            );
        }

        delayed_eof_sender
            .send(())
            .expect("delayed stderr EOF test sender should remain connected");
        wait_for_stderr_done(&delayed_stderr);
        {
            let state = delayed_stderr.lock();
            assert!(state.stderr_done);
        }
        delayed_thread
            .join()
            .expect("delayed stderr EOF thread should join");
    }

    #[test]
    fn build_fallback_requires_a_top_level_target_client() {
        let target = target_helper_root().join("build-fallback-eligibility");
        let client_name = if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        };
        assert_eq!(
            client_target_dir(&target.join("debug").join(client_name)),
            Some((target.clone(), false))
        );
        assert_eq!(
            client_target_dir(&target.join("release").join(client_name)),
            Some((target.clone(), true))
        );
        assert_eq!(
            client_target_dir(&target.join("debug").join("deps").join(client_name)),
            None
        );
        assert_eq!(
            client_target_dir(&target.join("bin").join(client_name)),
            None
        );
    }

    #[test]
    fn invalid_overrides_never_enter_development_build_fallback() {
        let client = target_helper_root()
            .join("override-fallback-test")
            .join("debug")
            .join(if cfg!(windows) {
                "qf-client.exe"
            } else {
                "qf-client"
            });
        let missing_explicit = client.parent().unwrap().join("missing-explicit");
        let missing_env = client.parent().unwrap().join("missing-env");

        assert!(matches!(
            resolve_server_binary_with_fallback(
                Some(&missing_explicit),
                None,
                Some(&client),
                Some(OsStr::new("")),
            ),
            Err(LocalServerError::ExplicitBinaryNotFile { path, .. }) if path == missing_explicit
        ));
        assert!(matches!(
            resolve_server_binary_with_fallback(
                None,
                Some(missing_env.as_os_str()),
                Some(&client),
                Some(OsStr::new("")),
            ),
            Err(LocalServerError::EnvironmentBinaryNotFile { path, .. }) if path == missing_env
        ));
    }

    #[test]
    fn resolver_exact_precedence_and_rejections() {
        let root = target_helper_root().join(format!("resolver-{}", std::process::id()));
        fs::create_dir_all(&root).expect("create resolver root");

        let explicit = root.join("explicit");
        let env = root.join("env");
        let sibling_dir = root.join("sibling");
        let path_dir = root.join("path");
        let path_dir_second = root.join("path-second");
        fs::create_dir_all(&sibling_dir).expect("create sibling resolver directory");
        fs::create_dir_all(&path_dir).expect("create first PATH resolver directory");
        fs::create_dir_all(&path_dir_second).expect("create second PATH resolver directory");
        fs::write(&explicit, b"not executed").expect("write explicit resolver file");
        fs::write(&env, b"not executed").expect("write environment resolver file");
        let sibling = sibling_dir.join(server_name());
        let path_binary = path_dir.join(server_name());
        let second_path_binary = path_dir_second.join(server_name());
        fs::write(&sibling, b"not executed").expect("write sibling resolver file");
        fs::write(&path_binary, b"not executed").expect("write first PATH resolver file");
        fs::write(&second_path_binary, b"not executed").expect("write second PATH resolver file");

        let sibling_exe = sibling_dir.join("host-executable");
        let path_value = std::env::join_paths([path_dir.as_path(), path_dir_second.as_path()])
            .expect("build ordered PATH value");

        assert_eq!(
            resolve_server_binary_with(
                Some(&explicit),
                Some(env.as_os_str()),
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Ok(explicit.clone())
        );
        assert_eq!(
            resolve_server_binary_with(
                None,
                Some(env.as_os_str()),
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Ok(env.clone())
        );

        let missing_explicit = root.join("missing-explicit");
        assert_eq!(
            resolve_server_binary_with(
                Some(&missing_explicit),
                Some(env.as_os_str()),
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Err(LocalServerError::ExplicitBinaryNotFile {
                path: missing_explicit.clone(),
                detail: file_metadata_error(&missing_explicit),
            })
        );
        let missing_env = root.join("missing-env");
        assert_eq!(
            resolve_server_binary_with(
                None,
                Some(missing_env.as_os_str()),
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Err(LocalServerError::EnvironmentBinaryNotFile {
                path: missing_env.clone(),
                detail: file_metadata_error(&missing_env),
            })
        );

        assert_eq!(
            resolve_server_binary_with(
                None,
                Some(OsStr::new("")),
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Ok(sibling.clone())
        );

        fs::remove_file(&sibling).expect("remove sibling for fallback");
        assert_eq!(
            resolve_server_binary_with(
                None,
                None,
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Ok(path_binary.clone())
        );

        fs::remove_file(&path_binary).expect("remove first ordered candidate");
        assert_eq!(
            resolve_server_binary_with(
                None,
                None,
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Ok(second_path_binary.clone())
        );

        fs::remove_file(&second_path_binary).expect("remove final candidate");
        assert_eq!(
            resolve_server_binary_with(
                None,
                None,
                Some(&sibling_exe),
                Some(path_value.as_os_str()),
            ),
            Err(LocalServerError::BinaryNotFound {
                server_name: server_name().to_owned(),
                searched: vec![
                    sibling_dir.join(server_name()),
                    path_binary.clone(),
                    second_path_binary.clone()
                ],
            })
        );

        let _ = fs::remove_dir_all(root);
    }
    #[test]
    fn spawn_forwards_contract_and_ready_handshake() {
        let helper = compile_helper();
        let evidence = helper.dir.join("args.txt");
        let mut config = helper_config(&helper, "ready", Some(&evidence), Duration::from_secs(2));
        config.game_dirs = vec![helper.dir.join("dir one"), helper.dir.join("dir two")];
        config.gametype = GametypeKind::Freeplay;
        config.bots = 63;
        config.start_match = true;

        let mut process = LocalServerProcess::spawn(&config).expect("helper READY handshake");
        assert_eq!(process.ready_info().spawn_count, Some(2));
        assert_eq!(process.ready_info().map_name.as_deref(), Some("wbomb1"));
        assert_eq!(process.server_addr(), "127.0.0.1:42123".parse().unwrap());

        let evidence_text = fs::read_to_string(&evidence).expect("helper argument evidence");
        let args: Vec<String> = evidence_text
            .lines()
            .filter_map(|line| line.strip_prefix("ARG=").map(str::to_owned))
            .collect();
        let dir_one = helper.dir.join("dir one");
        let dir_two = helper.dir.join("dir two");
        let evidence_arg = evidence.to_string_lossy().into_owned();
        assert_eq!(
            args,
            vec![
                args[0].clone(),
                "ready".to_owned(),
                "--bind".to_owned(),
                "127.0.0.1:0".to_owned(),
                "--no-pure".to_owned(),
                "--no-http-content".to_owned(),
                "--exit-on-disconnect".to_owned(),
                "--gametype".to_owned(),
                "freeplay".to_owned(),
                "--entry".to_owned(),
                evidence_arg,
                "--game-dir".to_owned(),
                dir_one.to_string_lossy().into_owned(),
                "--game-dir".to_owned(),
                dir_two.to_string_lossy().into_owned(),
                "--bots".to_owned(),
                "63".to_owned(),
                "--start-match".to_owned(),
            ]
        );
        assert_eq!(args[0], helper.binary.to_string_lossy().into_owned());
        process.shutdown(Duration::from_secs(1));
    }
    #[test]
    fn optional_flags_absent_when_not_configured() {
        let helper = compile_helper();
        let mut config = helper_config(&helper, "no-optionals", None, Duration::from_secs(2));
        config.entry = None;
        config.game_dirs.clear();
        config.bots = 0;
        config.start_match = false;

        let mut process = LocalServerProcess::spawn(&config).expect("no-optionals helper READY");
        assert_eq!(
            process.ready_info().map_name.as_deref(),
            Some("nooptionals")
        );
        process.shutdown(Duration::from_millis(500));
    }

    #[test]
    fn early_exit_and_timeout_capture_bounded_stderr_and_reap() {
        let helper = compile_helper();
        let early = helper_config(&helper, "early", None, Duration::from_secs(2));
        match LocalServerProcess::spawn(&early) {
            Err(LocalServerError::StartupFailed {
                exit_code,
                stderr_tail,
            }) => {
                assert_eq!(exit_code, Some(23));
                assert!(stderr_tail.contains("early boom"));
            }
            Err(LocalServerError::ReaderThreadFailed { stream, detail }) => {
                assert_eq!(stream, "stdout");
                assert!(detail.contains("EOF") || detail.contains("stdout reader error"));
                assert!(detail.contains("stderr: early boom on stderr"));
            }
            Err(error) => panic!("unexpected early-exit error: {error}"),
            Ok(_) => panic!("early helper unexpectedly spawned successfully"),
        }

        let pid_evidence = helper.dir.join("timeout.pid");
        let timeout = helper_config(
            &helper,
            "timeout",
            Some(&pid_evidence),
            Duration::from_millis(1000),
        );
        match LocalServerProcess::spawn(&timeout) {
            Err(LocalServerError::StartupTimeout { stderr_tail }) => {
                assert!(stderr_tail.contains("timeout child stderr tail"));
            }
            Err(error) => panic!("unexpected timeout error: {error}"),
            Ok(_) => panic!("timeout helper unexpectedly spawned successfully"),
        }
        wait_for_pid_exit(&pid_evidence);
    }

    #[test]
    fn real_child_timeout_has_an_external_wall_clock_bound() {
        let helper = compile_helper();
        let config = helper_config(&helper, "timeout", None, Duration::from_millis(250));
        let captured_pid = Arc::new(AtomicU64::new(0));
        let pid_slot = Arc::clone(&captured_pid);
        let (sender, receiver) = std::sync::mpsc::channel();
        let worker_config = config.clone();
        let worker = thread::spawn(move || {
            let hooks = StartupHooks {
                after_child_spawn_before_readers: Some(Box::new(move |pid| {
                    pid_slot.store(u64::from(pid), Ordering::SeqCst);
                })),
                ..StartupHooks::default()
            };
            let result =
                LocalServerProcess::spawn_with_clock(&worker_config, system_startup_clock(), hooks);
            let _ = sender.send(result);
        });

        let wall_started = Instant::now();
        let bounded_result = receiver.recv_timeout(Duration::from_secs(5));
        let result = match bounded_result {
            Ok(result) => result,
            Err(error) => {
                let pid = captured_pid.load(Ordering::SeqCst) as u32;
                if pid != 0 {
                    force_kill_pid(pid);
                    let _ = receiver.recv_timeout(Duration::from_secs(2));
                }
                panic!(
                    "real-child startup timeout exceeded its external wall-clock bound: {error}"
                );
            }
        };
        assert!(wall_started.elapsed() < Duration::from_secs(5));
        worker.join().expect("bounded startup worker should finish");
        assert!(
            matches!(result, Err(LocalServerError::StartupTimeout { .. })),
            "real child did not time out as expected"
        );
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);
    }
    #[test]
    fn ready_then_exit_is_observable_as_either_startup_or_crash() {
        let helper = compile_helper();
        let evidence = helper.dir.join("ready-exit.pid");
        let config = helper_config(
            &helper,
            "ready-then-exit",
            Some(&evidence),
            Duration::from_secs(2),
        );

        match LocalServerProcess::spawn(&config) {
            Err(LocalServerError::StartupFailed { exit_code, .. }) => {
                assert_eq!(exit_code, Some(29));
            }
            Ok(mut process) => {
                let deadline = Instant::now() + Duration::from_secs(2);
                loop {
                    match process.check_alive() {
                        Err(LocalServerError::Crashed { exit_code, .. }) => {
                            assert_eq!(exit_code, Some(29));
                            break;
                        }
                        Ok(()) if Instant::now() < deadline => {
                            thread::sleep(Duration::from_millis(10))
                        }
                        Ok(()) => panic!("ready-then-exit helper remained alive"),
                        Err(error) => panic!("unexpected ready-then-exit check: {error}"),
                    }
                }
            }
            Err(error) => panic!("unexpected READY-race error: {error}"),
        }
        wait_for_pid_exit(&evidence);
    }
    #[test]
    fn post_ready_crash_is_reported_by_check_alive() {
        let helper = compile_helper();
        let evidence = helper.dir.join("crash.pid");
        let config = helper_config(&helper, "crash", Some(&evidence), Duration::from_secs(2));
        let mut process = LocalServerProcess::spawn(&config).expect("crash helper READY");

        let deadline = Instant::now() + Duration::from_secs(2);
        loop {
            match process.check_alive() {
                Ok(()) if Instant::now() < deadline => thread::sleep(Duration::from_millis(25)),
                Err(LocalServerError::Crashed {
                    exit_code,
                    stderr_tail,
                }) => {
                    assert_eq!(exit_code, Some(42));
                    assert!(stderr_tail.contains("post-ready crash diagnostic 42"));
                    break;
                }
                Ok(()) => panic!("crash helper remained alive"),
                Err(error) => panic!("unexpected crash error: {error}"),
            }
        }
        wait_for_pid_exit(&evidence);
    }

    struct FakeCleanupOps {
        statuses: std::collections::VecDeque<bool>,
        fail_status_call: Option<usize>,
        kill_fails: bool,
        try_wait_calls: usize,
        kill_calls: usize,
    }

    impl ChildCleanupOps for FakeCleanupOps {
        fn try_wait_exited(&mut self) -> std::io::Result<bool> {
            self.try_wait_calls += 1;
            if self.fail_status_call == Some(self.try_wait_calls) {
                return Err(std::io::Error::other("synthetic status failure"));
            }
            Ok(self.statuses.pop_front().unwrap_or(false))
        }

        fn kill(&mut self) -> std::io::Result<()> {
            self.kill_calls += 1;
            if self.kill_fails {
                Err(std::io::Error::other("synthetic kill failure"))
            } else {
                Ok(())
            }
        }
    }

    #[test]
    fn failed_kill_is_verified_without_blocking_wait() {
        let mut still_running = FakeCleanupOps {
            statuses: [false, false].into_iter().collect(),
            fail_status_call: None,
            kill_fails: true,
            try_wait_calls: 0,
            kill_calls: 0,
        };
        let started = Instant::now();
        let error = reap_child_with(&mut still_running, Duration::ZERO)
            .expect_err("failed kill of a running child must be surfaced");
        assert!(error.contains("synthetic kill failure"));
        assert!(error.contains("still running"));
        assert_eq!(still_running.try_wait_calls, 2);
        assert_eq!(still_running.kill_calls, 1);
        assert!(started.elapsed() < Duration::from_millis(100));

        let mut exited_during_kill = FakeCleanupOps {
            statuses: [false, true].into_iter().collect(),
            fail_status_call: None,
            kill_fails: true,
            try_wait_calls: 0,
            kill_calls: 0,
        };
        assert!(reap_child_with(&mut exited_during_kill, Duration::ZERO).is_ok());
        assert_eq!(exited_during_kill.try_wait_calls, 2);
        assert_eq!(exited_during_kill.kill_calls, 1);
    }

    #[test]
    fn successful_kill_uses_bounded_nonblocking_reap_polling() {
        let mut child = FakeCleanupOps {
            statuses: [false, true].into_iter().collect(),
            fail_status_call: None,
            kill_fails: false,
            try_wait_calls: 0,
            kill_calls: 0,
        };
        assert!(reap_child_with(&mut child, Duration::from_millis(100)).is_ok());
        assert_eq!(child.try_wait_calls, 2);
        assert_eq!(child.kill_calls, 1);
    }

    #[test]
    fn shutdown_drop_and_unwind_reap_helper_children() {
        let helper = compile_helper();

        let shutdown_evidence = helper.dir.join("shutdown.pid");
        let shutdown = helper_config(
            &helper,
            "shutdown",
            Some(&shutdown_evidence),
            Duration::from_secs(2),
        );
        let mut process = LocalServerProcess::spawn(&shutdown).expect("shutdown helper READY");
        process.shutdown(Duration::from_millis(500));
        wait_for_pid_exit(&shutdown_evidence);

        let drop_evidence = helper.dir.join("drop.pid");
        let drop_config = helper_config(
            &helper,
            "ready-stay",
            Some(&drop_evidence),
            Duration::from_secs(2),
        );
        {
            let _process = LocalServerProcess::spawn(&drop_config).expect("drop helper READY");
        }
        wait_for_pid_exit(&drop_evidence);

        let unwind_evidence = helper.dir.join("unwind.pid");
        let unwind_config = helper_config(
            &helper,
            "ready-stay",
            Some(&unwind_evidence),
            Duration::from_secs(2),
        );
        let unwound = std::panic::catch_unwind(|| {
            let _process = LocalServerProcess::spawn(&unwind_config).expect("unwind helper READY");
            panic!("test unwind");
        });
        assert!(unwound.is_err());
        wait_for_pid_exit(&unwind_evidence);
    }

    #[test]
    fn flood_drains_both_pipes_before_and_after_ready() {
        let helper = compile_helper();
        let evidence = helper.dir.join("flood.pid");
        let config = helper_config(
            &helper,
            "flood-ready",
            Some(&evidence),
            Duration::from_secs(3),
        );
        let mut process = LocalServerProcess::spawn(&config).expect("flood helper handshake");
        assert_eq!(process.ready_info().spawn_count, Some(3));
        assert_eq!(process.ready_info().map_name.as_deref(), Some("floodmap"));

        let marker_deadline = Instant::now() + Duration::from_secs(2);
        loop {
            if let Ok(text) = fs::read_to_string(&evidence)
                && text.contains("POST_READY_COMPLETE")
            {
                break;
            }
            assert!(
                Instant::now() < marker_deadline,
                "post-ready flood marker was not observed"
            );
            thread::sleep(Duration::from_millis(10));
        }

        assert!(
            process.check_alive().is_ok(),
            "flood helper exited after READY unexpectedly"
        );
        let bounded_tail = tail_text(&process.reader_shared);
        assert!(bounded_tail.len() <= STDERR_TAIL_BYTES);
        process.shutdown(Duration::from_millis(500));
        wait_for_pid_exit(&evidence);
    }
}
