//! Managed local `qf-server` process lifecycle for the game client.
//!
//! `LocalServerProcess` owns the server child, continuously drains both pipes,
//! performs the startup handshake, and attempts bounded reaping on exit paths.
//! The future network-session owner must send UDP disconnect first; this type
//! does not send network traffic itself.

use crate::session::types::GametypeKind;
use std::ffi::{OsStr, OsString};
use std::fmt;
use std::io::Read;
use std::net::SocketAddr;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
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
    ServerBuildContextAmbiguous {
        detail: String,
    },
    SiblingMetadataFailed {
        path: PathBuf,
        detail: String,
    },
    ClientMetadataFailed {
        path: PathBuf,
        detail: String,
    },
    ServerBuildTimeout {
        timeout: Duration,
        cleanup_detail: Option<String>,
    },
    StartupCancelled {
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
            Self::ServerBuildContextAmbiguous { detail } => {
                write!(
                    formatter,
                    "could not determine a verified Cargo build context: {detail}"
                )
            }
            Self::SiblingMetadataFailed { path, detail } => write!(
                formatter,
                "could not inspect developer server sibling '{}': {detail}",
                path.display()
            ),
            Self::ClientMetadataFailed { path, detail } => write!(
                formatter,
                "could not inspect developer client executable '{}': {detail}",
                path.display()
            ),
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
            Self::StartupCancelled { cleanup_detail } => {
                formatter.write_str("startup cancelled")?;
                if let Some(detail) = cleanup_detail {
                    write!(formatter, "; child cleanup: {detail}")?;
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
#[derive(Default)]
struct StartupProcessState {
    cancelled: bool,
    next_id: u64,
    active: Option<(u64, Arc<dyn ProcessTreeControl>)>,
}

/// Shared cancellation and ownership boundary for one asynchronous startup.
#[derive(Clone, Default)]
pub(crate) struct StartupProcessSlot {
    state: Arc<Mutex<StartupProcessState>>,
    cancelled: Arc<AtomicBool>,
}

impl StartupProcessSlot {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    pub(crate) fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
    }

    pub(crate) fn cancel(&self) -> Result<(), String> {
        self.cancelled.store(true, Ordering::Release);
        let process = {
            let mut state = self
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let first_cancellation = !state.cancelled;
            state.cancelled = true;
            first_cancellation
                .then(|| {
                    state
                        .active
                        .as_ref()
                        .map(|(_, process)| Arc::clone(process))
                })
                .flatten()
        };
        process.map_or(Ok(()), |process| process.terminate())
    }

    pub(crate) fn cancellation_flag(&self) -> &AtomicBool {
        &self.cancelled
    }

    fn register(&self, process: Arc<dyn ProcessTreeControl>) -> Result<ProcessLease, String> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if state.cancelled || self.is_cancelled() {
            drop(state);
            let cleanup = process.terminate().err();
            return Err(cleanup.map_or_else(
                || "startup was cancelled before process registration".to_owned(),
                |detail| format!("startup was cancelled before process registration; {detail}"),
            ));
        }
        if state.active.is_some() {
            drop(state);
            let cleanup = process.terminate().err();
            return Err(cleanup.map_or_else(
                || "another startup process is still registered".to_owned(),
                |detail| format!("another startup process is still registered; {detail}"),
            ));
        }
        state.next_id = state.next_id.wrapping_add(1).max(1);
        let id = state.next_id;
        state.active = Some((id, Arc::clone(&process)));
        Ok(ProcessLease {
            slot: self.clone(),
            id,
            process,
        })
    }

    fn release(&self, id: u64) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if state
            .active
            .as_ref()
            .is_some_and(|(active_id, _)| *active_id == id)
        {
            state.active = None;
        }
    }
}

trait ProcessTreeControl: Send + Sync {
    fn terminate(&self) -> Result<(), String>;
}

struct ProcessLease {
    slot: StartupProcessSlot,
    id: u64,
    process: Arc<dyn ProcessTreeControl>,
}

impl ProcessLease {
    fn terminate(&self) -> Result<(), String> {
        self.process.terminate()
    }
}

impl Drop for ProcessLease {
    fn drop(&mut self) {
        self.slot.release(self.id);
    }
}

struct OwnedProcessTree {
    platform: ProcessTreePlatform,
    termination: Mutex<Option<Result<(), String>>>,
}

#[cfg(windows)]
struct WindowsJob {
    handle: Mutex<Option<usize>>,
}

#[cfg(windows)]
impl WindowsJob {
    fn create() -> std::io::Result<Self> {
        use std::ffi::c_void;
        #[link(name = "kernel32")]
        unsafe extern "system" {
            fn CreateJobObjectW(attributes: *mut c_void, name: *const u16) -> *mut c_void;
            fn SetInformationJobObject(
                job: *mut c_void,
                class: i32,
                info: *const c_void,
                info_length: u32,
            ) -> i32;
            fn CloseHandle(handle: *mut c_void) -> i32;
        }

        #[repr(C)]
        #[derive(Default)]
        struct BasicLimitInformation {
            per_process_user_time_limit: i64,
            per_job_user_time_limit: i64,
            limit_flags: u32,
            minimum_working_set_size: usize,
            maximum_working_set_size: usize,
            active_process_limit: u32,
            affinity: usize,
            priority_class: u32,
            scheduling_class: u32,
        }

        #[repr(C)]
        #[derive(Default)]
        struct IoCounters {
            read_operation_count: u64,
            write_operation_count: u64,
            other_operation_count: u64,
            read_transfer_count: u64,
            write_transfer_count: u64,
            other_transfer_count: u64,
        }

        #[repr(C)]
        #[derive(Default)]
        struct ExtendedLimitInformation {
            basic_limit_information: BasicLimitInformation,
            io_info: IoCounters,
            process_memory_limit: usize,
            job_memory_limit: usize,
            peak_process_memory_used: usize,
            peak_job_memory_used: usize,
        }

        let handle = unsafe { CreateJobObjectW(std::ptr::null_mut(), std::ptr::null()) };
        if handle.is_null() {
            return Err(std::io::Error::last_os_error());
        }
        let mut limits = ExtendedLimitInformation::default();
        limits.basic_limit_information.limit_flags = 0x0000_2000;
        let configured = unsafe {
            SetInformationJobObject(
                handle,
                9,
                (&limits as *const ExtendedLimitInformation).cast(),
                std::mem::size_of::<ExtendedLimitInformation>() as u32,
            )
        };
        if configured == 0 {
            let error = std::io::Error::last_os_error();
            unsafe { CloseHandle(handle) };
            return Err(error);
        }
        Ok(Self {
            handle: Mutex::new(Some(handle as usize)),
        })
    }

    fn assign(&self, child: &Child) -> std::io::Result<()> {
        use std::ffi::c_void;
        use std::os::windows::io::AsRawHandle;
        #[link(name = "kernel32")]
        unsafe extern "system" {
            fn AssignProcessToJobObject(job: *mut c_void, process: *mut c_void) -> i32;
        }

        let handle = self
            .handle
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let Some(handle) = *handle else {
            return Err(std::io::Error::other(
                "Windows job handle was already closed",
            ));
        };
        let assigned = unsafe {
            AssignProcessToJobObject(handle as *mut c_void, child.as_raw_handle().cast())
        };
        if assigned == 0 {
            Err(std::io::Error::last_os_error())
        } else {
            Ok(())
        }
    }

    fn terminate(&self) -> Result<(), String> {
        use std::ffi::c_void;
        #[link(name = "kernel32")]
        unsafe extern "system" {
            fn TerminateJobObject(job: *mut c_void, exit_code: u32) -> i32;
        }

        let handle = self
            .handle
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let Some(handle) = *handle else {
            return Ok(());
        };
        let terminated = unsafe { TerminateJobObject(handle as *mut c_void, 1) };
        if terminated == 0 {
            Err(format!(
                "TerminateJobObject failed: {}",
                std::io::Error::last_os_error()
            ))
        } else {
            Ok(())
        }
    }
}

#[cfg(windows)]
impl Drop for WindowsJob {
    fn drop(&mut self) {
        use std::ffi::c_void;
        #[link(name = "kernel32")]
        unsafe extern "system" {
            fn CloseHandle(handle: *mut c_void) -> i32;
        }
        if let Some(handle) = self
            .handle
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        {
            unsafe { CloseHandle(handle as *mut c_void) };
        }
    }
}

enum ProcessTreePlatform {
    #[cfg(windows)]
    Windows(WindowsJob),
    #[cfg(unix)]
    Unix(i32),
    #[cfg(not(any(windows, unix)))]
    Unsupported,
}

struct PreparedProcessTree {
    #[cfg(windows)]
    job: WindowsJob,
}

impl PreparedProcessTree {
    fn new() -> std::io::Result<Self> {
        #[cfg(windows)]
        {
            Ok(Self {
                job: WindowsJob::create()?,
            })
        }
        #[cfg(not(windows))]
        {
            Ok(Self {})
        }
    }

    fn attach(self, child: &Child) -> std::io::Result<Arc<dyn ProcessTreeControl>> {
        #[cfg(windows)]
        {
            self.job.assign(child)?;
            Ok(Arc::new(OwnedProcessTree {
                platform: ProcessTreePlatform::Windows(self.job),
                termination: Mutex::new(None),
            }))
        }
        #[cfg(unix)]
        {
            Ok(Arc::new(OwnedProcessTree {
                platform: ProcessTreePlatform::Unix(child.id() as i32),
                termination: Mutex::new(None),
            }))
        }
        #[cfg(not(any(windows, unix)))]
        {
            let _ = child;
            Ok(Arc::new(OwnedProcessTree {
                platform: ProcessTreePlatform::Unsupported,
                termination: Mutex::new(None),
            }))
        }
    }
}

impl ProcessTreeControl for OwnedProcessTree {
    fn terminate(&self) -> Result<(), String> {
        let mut result = self
            .termination
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(result) = &*result {
            return result.clone();
        }
        let termination = match &self.platform {
            #[cfg(windows)]
            ProcessTreePlatform::Windows(job) => job.terminate(),
            #[cfg(unix)]
            ProcessTreePlatform::Unix(process_group) => {
                terminate_unix_process_group(*process_group)
            }
            #[cfg(not(any(windows, unix)))]
            ProcessTreePlatform::Unsupported => {
                Err("process-tree cleanup is unsupported on this platform".to_owned())
            }
        };
        *result = Some(termination.clone());
        termination
    }
}

impl Drop for OwnedProcessTree {
    fn drop(&mut self) {
        let _ = self.terminate();
    }
}

#[cfg(unix)]
fn terminate_unix_process_group(process_group: i32) -> Result<(), String> {
    #[link(name = "c")]
    unsafe extern "C" {
        fn kill(pid: i32, signal: i32) -> i32;
    }
    let result = unsafe { kill(-process_group, 9) };
    if result == 0 {
        return Ok(());
    }
    let error = std::io::Error::last_os_error();
    if error.raw_os_error() == Some(3) {
        Ok(())
    } else {
        Err(format!(
            "kill process group {process_group} failed: {error}"
        ))
    }
}
struct OwnedProcessChild {
    child: Child,
    process: Option<ProcessLease>,
}

impl OwnedProcessChild {
    fn child_mut(&mut self) -> &mut Child {
        &mut self.child
    }
}

fn spawn_managed_child(
    command: &mut Command,
    process_slot: &StartupProcessSlot,
) -> Result<OwnedProcessChild, String> {
    if process_slot.is_cancelled() {
        return Err("startup was cancelled before process spawn".to_owned());
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        command.process_group(0);
    }
    let prepared = PreparedProcessTree::new()
        .map_err(|error| format!("could not create process-tree owner: {error}"))?;
    let child = command
        .spawn()
        .map_err(|error| format!("spawn failed: {error}"))?;
    let tree = match prepared.attach(&child) {
        Ok(tree) => tree,
        Err(error) => {
            let cleanup = reap_child(child).err();
            return Err(cleanup.map_or_else(
                || format!("could not attach spawned process to its tree owner: {error}"),
                |detail| {
                    format!("could not attach spawned process to its tree owner: {error}; {detail}")
                },
            ));
        }
    };
    let process = match process_slot.register(tree) {
        Ok(process) => process,
        Err(error) => {
            let cleanup = reap_child(child).err();
            return Err(cleanup.map_or(error.clone(), |detail| format!("{error}; {detail}")));
        }
    };
    Ok(OwnedProcessChild {
        child,
        process: Some(process),
    })
}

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
const CREATE_NO_WINDOW: u32 = 0x0800_0000;

/// Cargo profile selected for a developer on-demand server build.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ServerBuildProfile {
    Debug,
    Release,
}

impl ServerBuildProfile {
    fn as_cargo_name(self) -> &'static str {
        match self {
            Self::Debug => "debug",
            Self::Release => "release",
        }
    }
}

/// Verified output configuration for an on-demand workspace server build.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ServerBuildContext {
    pub target_dir: PathBuf,
    pub profile: ServerBuildProfile,
    pub target_triple: Option<String>,
}

impl ServerBuildContext {
    /// Return the exact Cargo output path for `server_name`.
    pub fn output_path(&self, server_name: &str) -> PathBuf {
        match &self.target_triple {
            Some(triple) => self
                .target_dir
                .join(triple)
                .join(self.profile.as_cargo_name())
                .join(server_name),
            None => self
                .target_dir
                .join(self.profile.as_cargo_name())
                .join(server_name),
        }
    }
}

fn apply_managed_process_creation_flags(command: &mut Command) {
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt;
        command.creation_flags(CREATE_NO_WINDOW);
    }
    let _ = command;
}

fn client_profile(current_exe: &Path) -> Option<ServerBuildProfile> {
    match current_exe.parent()?.file_name()?.to_str()? {
        "debug" => Some(ServerBuildProfile::Debug),
        "release" => Some(ServerBuildProfile::Release),
        _ => None,
    }
}

fn looks_like_target_triple(name: &str) -> bool {
    let components = name.split('-').collect::<Vec<_>>();
    if components.len() < 2
        || components.iter().any(|component| {
            component.is_empty()
                || !component
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
        })
    {
        return false;
    }

    let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| OsString::from("rustc"));
    Command::new(rustc)
        .args(["--print", "cfg", "--target", name])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct CargoBuildConfiguration {
    target_dir: Option<PathBuf>,
    target_dir_base: Option<PathBuf>,
    target_triple: Option<String>,
}

fn strip_toml_comment(line: &str) -> &str {
    let mut quote = None;
    let mut escaped = false;
    for (index, character) in line.char_indices() {
        if escaped {
            escaped = false;
            continue;
        }
        match character {
            '\\' if quote == Some('"') => escaped = true,
            '"' | '\'' => {
                if quote == Some(character) {
                    quote = None;
                } else if quote.is_none() {
                    quote = Some(character);
                }
            }
            '#' if quote.is_none() => return line[..index].trim_end(),
            _ => {}
        }
    }
    line.trim_end()
}

fn parse_toml_scalar(raw: &str) -> Option<String> {
    let raw = raw.trim();
    if let Some(contents) = raw.strip_prefix('"') {
        let mut escaped = false;
        let mut value = String::new();
        for character in contents.chars() {
            if escaped {
                match character {
                    'n' => value.push('\n'),
                    'r' => value.push('\r'),
                    't' => value.push('\t'),
                    '"' => value.push('"'),
                    '\\' => value.push('\\'),
                    other => value.push(other),
                }
                escaped = false;
            } else if character == '\\' {
                escaped = true;
            } else if character == '"' {
                break;
            } else {
                value.push(character);
            }
        }
        return Some(value);
    }
    if let Some(contents) = raw.strip_prefix('\'') {
        return contents.split('\'').next().map(str::to_owned);
    }
    if raw.starts_with('[') {
        let inner = raw.trim_start_matches('[').trim_end_matches(']');
        return parse_toml_scalar(inner.trim().split(',').next()?);
    }
    None
}

fn cargo_build_value(contents: &str, key: &str) -> Result<Option<String>, String> {
    let mut in_build_section = false;
    let mut in_root_section = true;
    let dotted_key = format!("build.{key}");
    for raw_line in contents.lines() {
        let line = strip_toml_comment(raw_line).trim();
        if line.is_empty() {
            continue;
        }
        if line.starts_with('[') && line.ends_with(']') {
            in_build_section = line == "[build]";
            in_root_section = false;
            continue;
        }
        let Some((name, raw_value)) = line.split_once('=') else {
            continue;
        };
        let name = name.trim();
        if (in_build_section && name == key) || (in_root_section && name == dotted_key) {
            let raw_value = raw_value.trim();
            if key == "target" && raw_value.starts_with('[') && raw_value.contains(',') {
                return Err("multiple Cargo [build] target values are unsupported for a managed server build".to_owned());
            }
            return parse_toml_scalar(raw_value)
                .map(Some)
                .ok_or_else(|| format!("unsupported Cargo [build] {key} value: {raw_value}"));
        }
    }
    Ok(None)
}
fn cargo_config_value_in_directory(
    directory: &Path,
    is_cargo_home: bool,
    key: &str,
    read: &mut impl FnMut(&Path) -> Option<String>,
) -> Result<Option<(String, PathBuf)>, String> {
    let cargo_dir = if is_cargo_home {
        directory.to_path_buf()
    } else {
        directory.join(".cargo")
    };
    let legacy = cargo_dir.join("config");
    let modern = cargo_dir.join("config.toml");
    let contents = read(&legacy).or_else(|| read(&modern));
    let base = if is_cargo_home {
        directory.parent().unwrap_or(directory)
    } else {
        directory
    };
    contents.map_or(Ok(None), |contents| {
        cargo_build_value(&contents, key)
            .map(|value| value.map(|value| (value, base.to_path_buf())))
    })
}

fn read_cargo_config_value_with(
    invocation_root: &Path,
    cargo_home: Option<&Path>,
    key: &str,
    mut read: impl FnMut(&Path) -> Option<String>,
) -> Result<Option<(String, PathBuf)>, String> {
    let mut seen = std::collections::HashSet::new();
    for directory in invocation_root.ancestors() {
        if seen.insert(directory.to_path_buf())
            && let Some(value) = cargo_config_value_in_directory(directory, false, key, &mut read)?
        {
            return Ok(Some(value));
        }
    }
    if let Some(cargo_home) = cargo_home
        && seen.insert(cargo_home.to_path_buf())
        && let Some(value) = cargo_config_value_in_directory(cargo_home, true, key, &mut read)?
    {
        return Ok(Some(value));
    }
    Ok(None)
}
fn default_cargo_home() -> Option<PathBuf> {
    if let Some(cargo_home) = std::env::var_os("CARGO_HOME").filter(|value| !value.is_empty()) {
        return Some(PathBuf::from(cargo_home));
    }
    #[cfg(windows)]
    let home = std::env::var_os("USERPROFILE").or_else(|| {
        let drive = std::env::var_os("HOMEDRIVE")?;
        let path = std::env::var_os("HOMEPATH")?;
        let mut home = PathBuf::from(drive);
        home.push(path);
        Some(home.into_os_string())
    });
    #[cfg(not(windows))]
    let home = std::env::var_os("HOME");
    home.map(|home| PathBuf::from(home).join(".cargo"))
}
fn read_cargo_build_configuration_with(
    invocation_root: &Path,
    cargo_home: Option<&Path>,
    mut read: impl FnMut(&Path) -> Option<String>,
) -> Result<CargoBuildConfiguration, String> {
    let target_dir_entry =
        read_cargo_config_value_with(invocation_root, cargo_home, "target-dir", &mut read)?;
    let (target_dir, target_dir_base) = target_dir_entry.map_or((None, None), |(value, base)| {
        let target_dir = PathBuf::from(value);
        if target_dir.is_absolute() {
            (Some(target_dir), None)
        } else {
            (Some(target_dir), Some(base))
        }
    });
    let target_triple =
        read_cargo_config_value_with(invocation_root, cargo_home, "target", &mut read)?
            .map(|(value, _)| value)
            .filter(|value| !value.trim().is_empty());
    Ok(CargoBuildConfiguration {
        target_dir,
        target_dir_base,
        target_triple,
    })
}
fn read_cargo_build_configuration(
    invocation_root: &Path,
) -> Result<CargoBuildConfiguration, String> {
    let cargo_home =
        default_cargo_home().map(|path| absolute_configured_target_dir(invocation_root, &path));
    read_cargo_build_configuration_with(invocation_root, cargo_home.as_deref(), |path| {
        std::fs::read_to_string(path).ok()
    })
}
fn absolute_configured_target_dir(workspace_root: &Path, target_dir: &Path) -> PathBuf {
    if target_dir.is_absolute() {
        target_dir.to_path_buf()
    } else {
        workspace_root.join(target_dir)
    }
}

fn ambiguous_build_context(detail: impl Into<String>) -> LocalServerError {
    LocalServerError::ServerBuildContextAmbiguous {
        detail: detail.into(),
    }
}

fn explicit_target_from_process_args() -> Option<OsString> {
    let mut args = std::env::args_os().skip(1);
    while let Some(argument) = args.next() {
        if argument == OsStr::new("--target") {
            return args.next();
        }
        let text = argument.to_string_lossy();
        if let Some(target) = text.strip_prefix("--target=") {
            return Some(OsString::from(target));
        }
    }
    None
}

fn client_layout_target_triple_with(
    current_exe: &Path,
    target_dir: &Path,
    profile: ServerBuildProfile,
    is_target: &mut impl FnMut(&str) -> bool,
) -> Option<Option<String>> {
    let relative = current_exe.strip_prefix(target_dir).ok()?;
    let components = relative
        .components()
        .map(|component| component.as_os_str().to_str())
        .collect::<Option<Vec<_>>>()?;
    let expected_exe = if cfg!(windows) {
        "qf-client.exe"
    } else {
        "qf-client"
    };
    match components.as_slice() {
        [profile_name, executable]
            if *profile_name == profile.as_cargo_name() && *executable == expected_exe =>
        {
            Some(None)
        }
        [triple, profile_name, executable]
            if *profile_name == profile.as_cargo_name()
                && *executable == expected_exe
                && is_target(triple) =>
        {
            Some(Some((*triple).to_owned()))
        }
        _ => None,
    }
}

fn client_layout_target_triple(
    current_exe: &Path,
    target_dir: &Path,
    profile: ServerBuildProfile,
) -> Option<Option<String>> {
    client_layout_target_triple_with(
        current_exe,
        target_dir,
        profile,
        &mut looks_like_target_triple,
    )
}

fn resolve_server_build_context_with_validator(
    current_exe: &Path,
    workspace_root: &Path,
    explicit_target: Option<&OsStr>,
    cargo_target_dir: Option<&OsStr>,
    cargo_build_target: Option<&OsStr>,
    cargo_config: &CargoBuildConfiguration,
    is_target: &mut impl FnMut(&str) -> bool,
) -> Result<Option<ServerBuildContext>, LocalServerError> {
    let expected_name = if cfg!(windows) {
        "qf-client.exe"
    } else {
        "qf-client"
    };
    if current_exe.file_name() != Some(OsStr::new(expected_name)) {
        return Ok(None);
    }

    let profile = match client_profile(current_exe) {
        Some(profile) => profile,
        None => {
            return Err(ambiguous_build_context(format!(
                "client executable '{}' is not in a debug or release profile directory",
                current_exe.display()
            )));
        }
    };

    let configured_target_dir = if let Some(target_dir) = cargo_target_dir {
        Some(absolute_configured_target_dir(
            workspace_root,
            &PathBuf::from(target_dir),
        ))
    } else {
        cargo_config.target_dir.as_deref().map(|target_dir| {
            let base = cargo_config
                .target_dir_base
                .as_deref()
                .unwrap_or(workspace_root);
            absolute_configured_target_dir(base, target_dir)
        })
    };
    let target_dir = match configured_target_dir {
        Some(target_dir) => target_dir,
        None => {
            let workspace_target = workspace_root.join("target");
            if current_exe.starts_with(&workspace_target) {
                workspace_target
            } else if let Some((target_dir, _)) =
                client_target_dir_with(current_exe, None, Some(workspace_root))
            {
                target_dir
            } else {
                return Err(ambiguous_build_context(format!(
                    "client executable '{}' is outside a verified Cargo target root",
                    current_exe.display()
                )));
            }
        }
    };

    if !current_exe.starts_with(&target_dir) {
        return Err(ambiguous_build_context(format!(
            "configured Cargo target root '{}' does not contain client executable '{}'",
            target_dir.display(),
            current_exe.display()
        )));
    }
    let layout_target = client_layout_target_triple_with(current_exe, &target_dir, profile, is_target)
        .ok_or_else(|| {
            ambiguous_build_context(format!(
                "client executable '{}' does not match the native or target-triple layout beneath Cargo target root '{}'",
                current_exe.display(),
                target_dir.display()
            ))
        })?;

    let configured_target = explicit_target
        .filter(|value| !value.is_empty())
        .or_else(|| cargo_build_target.filter(|value| !value.is_empty()))
        .or_else(|| cargo_config.target_triple.as_deref().map(OsStr::new));
    let target_triple = if let Some(configured_target) = configured_target {
        let configured_target = configured_target
            .to_str()
            .ok_or_else(|| ambiguous_build_context("configured Rust target is not valid UTF-8"))?;
        if !is_target(configured_target) {
            return Err(ambiguous_build_context(format!(
                "configured Rust target '{configured_target}' is not verified by rustc"
            )));
        }
        if layout_target.as_deref() != Some(configured_target) {
            return Err(ambiguous_build_context(format!(
                "configured Rust target '{configured_target}' does not match client layout beneath '{}'",
                target_dir.display()
            )));
        }
        Some(configured_target.to_owned())
    } else {
        layout_target
    };

    Ok(Some(ServerBuildContext {
        target_dir,
        profile,
        target_triple,
    }))
}

fn resolve_server_build_context_with(
    current_exe: &Path,
    workspace_root: &Path,
    explicit_target: Option<&OsStr>,
    cargo_target_dir: Option<&OsStr>,
    cargo_build_target: Option<&OsStr>,
    cargo_config: &CargoBuildConfiguration,
) -> Result<Option<ServerBuildContext>, LocalServerError> {
    resolve_server_build_context_with_validator(
        current_exe,
        workspace_root,
        explicit_target,
        cargo_target_dir,
        cargo_build_target,
        cargo_config,
        &mut looks_like_target_triple,
    )
}

struct ServerBuildContextConfigInputs<'a> {
    current_exe: &'a Path,
    invocation_root: &'a Path,
    explicit_target: Option<&'a OsStr>,
    cargo_target_dir: Option<&'a OsStr>,
    cargo_build_target: Option<&'a OsStr>,
    cargo_home: Option<&'a Path>,
}

fn resolve_server_build_context_with_config_reader(
    inputs: ServerBuildContextConfigInputs<'_>,
    read: impl FnMut(&Path) -> Option<String>,
    is_target: &mut impl FnMut(&str) -> bool,
) -> Result<Option<ServerBuildContext>, LocalServerError> {
    let ServerBuildContextConfigInputs {
        current_exe,
        invocation_root,
        explicit_target,
        cargo_target_dir,
        cargo_build_target,
        cargo_home,
    } = inputs;
    let config = read_cargo_build_configuration_with(invocation_root, cargo_home, read)
        .map_err(ambiguous_build_context)?;
    resolve_server_build_context_with_validator(
        current_exe,
        invocation_root,
        explicit_target,
        cargo_target_dir,
        cargo_build_target,
        &config,
        is_target,
    )
}

pub fn resolve_server_build_context(
    current_exe: &Path,
) -> Result<Option<ServerBuildContext>, LocalServerError> {
    let Some(workspace_root) = cargo_workspace_root() else {
        return Ok(None);
    };
    let cargo_home =
        default_cargo_home().map(|path| absolute_configured_target_dir(&workspace_root, &path));
    resolve_server_build_context_with_config_reader(
        ServerBuildContextConfigInputs {
            current_exe,
            invocation_root: &workspace_root,
            explicit_target: explicit_target_from_process_args().as_deref(),
            cargo_target_dir: std::env::var_os("CARGO_TARGET_DIR").as_deref(),
            cargo_build_target: std::env::var_os("CARGO_BUILD_TARGET").as_deref(),
            cargo_home: cargo_home.as_deref(),
        },
        |path| std::fs::read_to_string(path).ok(),
        &mut looks_like_target_triple,
    )
}
fn client_target_dir_with(
    current_exe: &Path,
    cargo_target_dir: Option<&OsStr>,
    workspace_root: Option<&Path>,
) -> Option<(PathBuf, bool)> {
    let expected_name = if cfg!(windows) {
        "qf-client.exe"
    } else {
        "qf-client"
    };
    if current_exe.file_name()? != OsStr::new(expected_name) {
        return None;
    }
    let profile = client_profile(current_exe)?;
    let release = profile == ServerBuildProfile::Release;
    let inferred_workspace_root = if workspace_root.is_none() {
        cargo_workspace_root()
    } else {
        None
    };
    let workspace_root = workspace_root.or(inferred_workspace_root.as_deref());

    if let Some(target_dir) = cargo_target_dir {
        let target_dir = if Path::new(target_dir).is_absolute() {
            PathBuf::from(target_dir)
        } else {
            workspace_root?.join(Path::new(target_dir))
        };
        return client_layout_target_triple(current_exe, &target_dir, profile)
            .map(|_| (target_dir, release));
    }

    if let Some(workspace_root) = workspace_root {
        let target_dir = workspace_root.join("target");
        if client_layout_target_triple(current_exe, &target_dir, profile).is_some() {
            return Some((target_dir, release));
        }
    }

    let profile_dir = current_exe.parent()?;
    let container = profile_dir.parent()?;
    let container_name = container.file_name()?.to_str()?;
    let target_dir = if container_name == "target" {
        container.to_path_buf()
    } else if looks_like_target_triple(container_name)
        && container.parent()?.file_name() == Some(OsStr::new("target"))
    {
        container.parent()?.to_path_buf()
    } else {
        return None;
    };
    client_layout_target_triple(current_exe, &target_dir, profile).map(|_| (target_dir, release))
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

fn server_build_command(context: &ServerBuildContext, workspace_root: &Path) -> Command {
    let manifest = workspace_root.join("Cargo.toml");
    let mut command = Command::new("cargo");
    command
        .current_dir(workspace_root)
        .arg("build")
        .arg("--manifest-path")
        .arg(&manifest)
        .arg("--bin")
        .arg("qf-server")
        .env("CARGO_TARGET_DIR", &context.target_dir)
        .stdin(Stdio::null());
    if let Some(triple) = &context.target_triple {
        command.arg("--target").arg(triple);
    }
    if context.profile == ServerBuildProfile::Release {
        command.arg("--release");
    }
    apply_managed_process_creation_flags(&mut command);
    command
}

fn supervise_server_build_child(
    child: OwnedProcessChild,
    cancelled: &AtomicBool,
) -> Result<(), LocalServerError> {
    let mut cleanup = ChildCleanupGuard::from_owned(child);
    let deadline = Instant::now() + SERVER_BUILD_TIMEOUT;
    loop {
        if cancelled.load(Ordering::Acquire) {
            let cleanup_detail = cleanup
                .take()
                .and_then(|child| reap_owned_process(child).err());
            return Err(LocalServerError::StartupCancelled { cleanup_detail });
        }
        let status = match cleanup
            .child_mut()
            .expect("cargo child remains supervised until it exits")
            .try_wait()
        {
            Ok(Some(status)) => status,
            Ok(None) => {
                if Instant::now() >= deadline {
                    let cleanup_detail = cleanup
                        .take()
                        .and_then(|child| reap_owned_process(child).err());
                    return Err(LocalServerError::ServerBuildTimeout {
                        timeout: SERVER_BUILD_TIMEOUT,
                        cleanup_detail,
                    });
                }
                thread::sleep(Duration::from_millis(10));
                continue;
            }
            Err(error) => {
                let cleanup_detail = cleanup
                    .take()
                    .and_then(|child| reap_owned_process(child).err());
                let detail = cleanup_detail.map_or_else(
                    || format!("could not supervise cargo: {error}"),
                    |cleanup| format!("could not supervise cargo: {error}; cleanup: {cleanup}"),
                );
                return Err(LocalServerError::ServerBuildFailed { detail });
            }
        };

        if !status.success() {
            let cleanup_detail = cleanup
                .take()
                .and_then(|child| reap_owned_process(child).err());
            let detail = cleanup_detail.map_or_else(
                || format!("cargo exited with {status}"),
                |cleanup| format!("cargo exited with {status}; cleanup: {cleanup}"),
            );
            return Err(LocalServerError::ServerBuildFailed { detail });
        }
        if let Some(detail) = cleanup
            .take()
            .and_then(|child| reap_owned_process(child).err())
        {
            return Err(LocalServerError::ServerBuildFailed {
                detail: format!("cargo completed but process-tree cleanup failed: {detail}"),
            });
        }
        return Ok(());
    }
}
fn build_server_binary_for_context(
    context: &ServerBuildContext,
    workspace_root: &Path,
    cancelled: &AtomicBool,
    process_slot: &StartupProcessSlot,
) -> Result<PathBuf, LocalServerError> {
    if cancelled.load(Ordering::Acquire) {
        return Err(LocalServerError::StartupCancelled {
            cleanup_detail: None,
        });
    }
    let mut command = server_build_command(context, workspace_root);
    let child = match spawn_managed_child(&mut command, process_slot) {
        Ok(child) => child,
        Err(detail) if cancelled.load(Ordering::Acquire) => {
            return Err(LocalServerError::StartupCancelled {
                cleanup_detail: Some(detail),
            });
        }
        Err(detail) => {
            return Err(LocalServerError::ServerBuildFailed {
                detail: format!("could not start supervised cargo: {detail}"),
            });
        }
    };
    supervise_server_build_child(child, cancelled)?;
    if cancelled.load(Ordering::Acquire) {
        return Err(LocalServerError::StartupCancelled {
            cleanup_detail: None,
        });
    }

    let executable = context.output_path(server_name());
    if !is_regular_file(&executable) {
        return Err(LocalServerError::ServerBuildFailed {
            detail: format!(
                "cargo succeeded but '{}' was not created as a regular file: {}",
                executable.display(),
                file_metadata_error(&executable)
            ),
        });
    }
    Ok(executable)
}
fn build_server_binary(
    target_dir: &Path,
    release: bool,
    workspace_root: &Path,
    cancelled: &AtomicBool,
    process_slot: &StartupProcessSlot,
) -> Result<PathBuf, LocalServerError> {
    let context = ServerBuildContext {
        target_dir: target_dir.to_path_buf(),
        profile: if release {
            ServerBuildProfile::Release
        } else {
            ServerBuildProfile::Debug
        },
        target_triple: None,
    };
    build_server_binary_for_context(&context, workspace_root, cancelled, process_slot)
}
struct ServerBinaryResolution {
    executable: PathBuf,
    built_on_demand: bool,
}

fn verified_server_build_context(
    context_resolver: &mut impl FnMut(
        &Path,
        &Path,
    ) -> Result<Option<ServerBuildContext>, LocalServerError>,
    current_exe: &Path,
    workspace_root: &Path,
    sibling: &Path,
    sibling_state: &str,
) -> Result<ServerBuildContext, LocalServerError> {
    context_resolver(current_exe, workspace_root)?.ok_or_else(|| {
        ambiguous_build_context(format!(
            "{sibling_state} '{}' cannot be matched to a verified workspace build context",
            sibling.display()
        ))
    })
}
struct ServerBinaryFallbackInputs<'a> {
    explicit: Option<&'a Path>,
    env_server_bin: Option<&'a OsStr>,
    current_exe: Option<&'a Path>,
    path_value: Option<&'a OsStr>,
    cancelled: &'a AtomicBool,
    process_slot: &'a StartupProcessSlot,
}

fn resolve_server_binary_with_fallback_cancellable_impl(
    inputs: ServerBinaryFallbackInputs<'_>,
    mut context_resolver: impl FnMut(
        &Path,
        &Path,
    ) -> Result<Option<ServerBuildContext>, LocalServerError>,
    mut build_resolver: impl FnMut(
        &ServerBuildContext,
        &Path,
        &AtomicBool,
        &StartupProcessSlot,
    ) -> Result<PathBuf, LocalServerError>,
) -> Result<ServerBinaryResolution, LocalServerError> {
    let ServerBinaryFallbackInputs {
        explicit,
        env_server_bin,
        current_exe,
        path_value,
        cancelled,
        process_slot,
    } = inputs;
    if cancelled.load(Ordering::Acquire) {
        return Err(LocalServerError::StartupCancelled {
            cleanup_detail: None,
        });
    }
    if let Some(explicit) = explicit {
        let detail = file_metadata_error(explicit);
        if detail.is_empty() {
            return Ok(ServerBinaryResolution {
                executable: explicit.to_path_buf(),
                built_on_demand: false,
            });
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
            return Ok(ServerBinaryResolution {
                executable: path,
                built_on_demand: false,
            });
        }
        return Err(LocalServerError::EnvironmentBinaryNotFile { path, detail });
    }

    let name = server_name();
    let mut context_ambiguity = None;
    if let Some(current_exe) = current_exe
        && let Some(parent) = current_exe.parent()
    {
        let sibling = parent.join(name);
        match std::fs::metadata(&sibling) {
            Ok(metadata) if metadata.is_file() => match std::fs::metadata(current_exe) {
                Ok(client_metadata) if client_metadata.is_file() => {
                    let sibling_modified = metadata.modified().map_err(|error| {
                        LocalServerError::SiblingMetadataFailed {
                            path: sibling.clone(),
                            detail: error.to_string(),
                        }
                    })?;
                    let client_modified = client_metadata.modified().map_err(|error| {
                        LocalServerError::ClientMetadataFailed {
                            path: current_exe.to_path_buf(),
                            detail: error.to_string(),
                        }
                    })?;
                    if sibling_modified < client_modified {
                        if let Some(workspace_root) = cargo_workspace_root() {
                            let context = verified_server_build_context(
                                &mut context_resolver,
                                current_exe,
                                &workspace_root,
                                &sibling,
                                "old developer sibling",
                            );
                            match context {
                                Ok(context) => {
                                    let executable = build_resolver(
                                        &context,
                                        &workspace_root,
                                        cancelled,
                                        process_slot,
                                    )?;
                                    return Ok(ServerBinaryResolution {
                                        executable,
                                        built_on_demand: true,
                                    });
                                }
                                Err(
                                    error @ LocalServerError::ServerBuildContextAmbiguous { .. },
                                ) => {
                                    context_ambiguity = Some(error);
                                }
                                Err(error) => return Err(error),
                            }
                        }
                    } else {
                        return Ok(ServerBinaryResolution {
                            executable: sibling,
                            built_on_demand: false,
                        });
                    }
                }
                Ok(_) => {
                    return Ok(ServerBinaryResolution {
                        executable: sibling,
                        built_on_demand: false,
                    });
                }
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => {
                    return Err(LocalServerError::ClientMetadataFailed {
                        path: current_exe.to_path_buf(),
                        detail: error.to_string(),
                    });
                }
            },
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                match std::fs::metadata(current_exe) {
                    Ok(metadata) if metadata.is_file() => {
                        if let Some(workspace_root) = cargo_workspace_root() {
                            let context = verified_server_build_context(
                                &mut context_resolver,
                                current_exe,
                                &workspace_root,
                                &sibling,
                                "missing developer sibling",
                            );
                            match context {
                                Ok(context) => {
                                    let executable = build_resolver(
                                        &context,
                                        &workspace_root,
                                        cancelled,
                                        process_slot,
                                    )?;
                                    return Ok(ServerBinaryResolution {
                                        executable,
                                        built_on_demand: true,
                                    });
                                }
                                Err(
                                    error @ LocalServerError::ServerBuildContextAmbiguous { .. },
                                ) => {
                                    context_ambiguity = Some(error);
                                }
                                Err(error) => return Err(error),
                            }
                        }
                    }
                    Ok(_) => {}
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                    Err(error) => {
                        return Err(LocalServerError::ClientMetadataFailed {
                            path: current_exe.to_path_buf(),
                            detail: error.to_string(),
                        });
                    }
                }
            }
            Err(error) => {
                return Err(LocalServerError::SiblingMetadataFailed {
                    path: sibling,
                    detail: error.to_string(),
                });
            }
        }
    }

    let fallback = if context_ambiguity.is_some() {
        resolve_server_binary_with(explicit, env_server_bin, None, path_value)
    } else {
        resolve_server_binary_with(explicit, env_server_bin, current_exe, path_value)
    };
    match fallback {
        Ok(executable) => Ok(ServerBinaryResolution {
            executable,
            built_on_demand: false,
        }),
        Err(error) => Err(context_ambiguity.unwrap_or(error)),
    }
}

#[cfg(test)]
fn resolve_server_binary_with_fallback_impl(
    explicit: Option<&Path>,
    env_server_bin: Option<&OsStr>,
    current_exe: Option<&Path>,
    path_value: Option<&OsStr>,
    context_resolver: impl FnMut(&Path, &Path) -> Result<Option<ServerBuildContext>, LocalServerError>,
    mut build_resolver: impl FnMut(&ServerBuildContext, &Path) -> Result<PathBuf, LocalServerError>,
) -> Result<ServerBinaryResolution, LocalServerError> {
    let not_cancelled = AtomicBool::new(false);
    let process_slot = StartupProcessSlot::new();
    resolve_server_binary_with_fallback_cancellable_impl(
        ServerBinaryFallbackInputs {
            explicit,
            env_server_bin,
            current_exe,
            path_value,
            cancelled: &not_cancelled,
            process_slot: &process_slot,
        },
        context_resolver,
        |context, workspace, _, _| build_resolver(context, workspace),
    )
}
#[cfg(test)]
fn resolve_server_binary_with_fallback(
    explicit: Option<&Path>,
    env_server_bin: Option<&OsStr>,
    current_exe: Option<&Path>,
    path_value: Option<&OsStr>,
) -> Result<ServerBinaryResolution, LocalServerError> {
    let not_cancelled = AtomicBool::new(false);
    let process_slot = StartupProcessSlot::new();
    resolve_server_binary_with_fallback_cancellable(
        explicit,
        env_server_bin,
        current_exe,
        path_value,
        &not_cancelled,
        &process_slot,
    )
}

fn resolve_server_binary_with_fallback_cancellable(
    explicit: Option<&Path>,
    env_server_bin: Option<&OsStr>,
    current_exe: Option<&Path>,
    path_value: Option<&OsStr>,
    cancelled: &AtomicBool,
    process_slot: &StartupProcessSlot,
) -> Result<ServerBinaryResolution, LocalServerError> {
    resolve_server_binary_with_fallback_cancellable_impl(
        ServerBinaryFallbackInputs {
            explicit,
            env_server_bin,
            current_exe,
            path_value,
            cancelled,
            process_slot,
        },
        |current_exe, workspace_root| {
            let cargo_config =
                read_cargo_build_configuration(workspace_root).map_err(ambiguous_build_context)?;
            resolve_server_build_context_with(
                current_exe,
                workspace_root,
                explicit_target_from_process_args().as_deref(),
                std::env::var_os("CARGO_TARGET_DIR").as_deref(),
                std::env::var_os("CARGO_BUILD_TARGET").as_deref(),
                &cargo_config,
            )
        },
        |context, workspace, cancelled, process_slot| {
            if context.target_triple.is_none() {
                build_server_binary(
                    &context.target_dir,
                    context.profile == ServerBuildProfile::Release,
                    workspace,
                    cancelled,
                    process_slot,
                )
            } else {
                build_server_binary_for_context(context, workspace, cancelled, process_slot)
            }
        },
    )
}

fn resolve_server_binary_for_current_process(
    explicit: Option<&Path>,
    cancelled: &AtomicBool,
    process_slot: &StartupProcessSlot,
) -> Result<ServerBinaryResolution, LocalServerError> {
    let env_server_bin = std::env::var_os("QF_SERVER_BIN");
    let current_exe = std::env::current_exe().ok();
    let path_value = std::env::var_os("PATH");
    resolve_server_binary_with_fallback_cancellable(
        explicit,
        env_server_bin.as_deref(),
        current_exe.as_deref(),
        path_value.as_deref(),
        cancelled,
        process_slot,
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
    resolve_server_binary_for_current_process(
        explicit,
        &AtomicBool::new(false),
        &StartupProcessSlot::new(),
    )
    .map(|resolution| resolution.executable)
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
const PIPE_READER_JOIN_TIMEOUT: Duration = Duration::from_millis(200);

fn reader_done(state: &ReaderState, stream: &str) -> bool {
    match stream {
        "stdout" => state.stdout_done,
        "stderr" => state.stderr_done,
        _ => false,
    }
}

fn wait_for_reader_done(shared: &Arc<ReaderShared>, stream: &str) -> bool {
    let deadline = Instant::now() + PIPE_READER_JOIN_TIMEOUT;
    let mut state = shared.lock();
    loop {
        if reader_done(&state, stream) {
            return true;
        }
        let remaining = deadline.saturating_duration_since(Instant::now());
        if remaining.is_zero() {
            return false;
        }
        let (next, result) = match shared.changed.wait_timeout(state, remaining) {
            Ok(waited) => waited,
            Err(poisoned) => poisoned.into_inner(),
        };
        state = next;
        if result.timed_out() {
            return reader_done(&state, stream);
        }
    }
}

fn join_reader_bounded(
    reader: JoinHandle<()>,
    shared: &Arc<ReaderShared>,
    stream: &str,
) -> Option<String> {
    if !wait_for_reader_done(shared, stream) {
        if reader.is_finished() {
            return reader
                .join()
                .err()
                .map(|_| format!("{stream} reader panicked during cleanup"));
        }
        drop(reader);
        return Some(format!(
            "{stream} reader did not stop within {PIPE_READER_JOIN_TIMEOUT:?}; detached"
        ));
    }
    reader
        .join()
        .err()
        .map(|_| format!("{stream} reader panicked during cleanup"))
}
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

struct StartupWaitInputs {
    cleanup: ChildCleanupGuard,
    reader_shared: Arc<ReaderShared>,
    stdout_reader: JoinHandle<()>,
    stderr_reader: JoinHandle<()>,
    deadline: Option<Instant>,
    clock: StartupClock,
    hooks: StartupHooks,
}

fn fail_reader(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
    failure: ReaderFailure,
) -> LocalServerError {
    let cleanup_error = cleanup
        .take()
        .and_then(|child| reap_owned_process(child).err());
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
    let cleanup_error = cleanup
        .take()
        .and_then(|child| reap_owned_process(child).err());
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
    stderr_reader: JoinHandle<()>,
) -> LocalServerError {
    let cleanup_error = cleanup
        .take()
        .and_then(|child| reap_owned_process(child).err());
    let _ = join_reader_bounded(stderr_reader, shared, "stderr");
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
    stderr_reader: JoinHandle<()>,
    exit_code: Option<i32>,
) -> LocalServerError {
    let cleanup_error = cleanup
        .take()
        .and_then(|child| reap_owned_process(child).err());
    let _ = join_reader_bounded(stderr_reader, shared, "stderr");
    wait_for_stderr_done(shared);
    if let Some(detail) = cleanup_error {
        return LocalServerError::CleanupFailed {
            detail: format!("while handling local server startup exit: {detail}"),
        };
    }
    LocalServerError::StartupFailed {
        exit_code,
        stderr_tail: tail_text(shared),
    }
}
fn cancel_startup(
    cleanup: &mut ChildCleanupGuard,
    shared: &Arc<ReaderShared>,
    stdout_reader: JoinHandle<()>,
    stderr_reader: JoinHandle<()>,
) -> LocalServerError {
    let mut details = Vec::new();
    if let Some(detail) = cleanup
        .take()
        .and_then(|child| reap_owned_process(child).err())
    {
        details.push(format!("child cleanup: {detail}"));
    }

    if let Some(detail) = join_reader_bounded(stdout_reader, shared, "stdout") {
        details.push(detail);
    }
    if let Some(detail) = join_reader_bounded(stderr_reader, shared, "stderr") {
        details.push(detail);
    }
    wait_for_stderr_done(shared);

    LocalServerError::StartupCancelled {
        cleanup_detail: (!details.is_empty()).then(|| details.join("; ")),
    }
}
#[cfg(test)]
fn await_startup(
    cleanup: ChildCleanupGuard,
    reader_shared: Arc<ReaderShared>,
    stdout_reader: JoinHandle<()>,
    stderr_reader: JoinHandle<()>,
    deadline: Option<Instant>,
    clock: StartupClock,
    hooks: StartupHooks,
) -> Result<LocalServerProcess, LocalServerError> {
    let not_cancelled = AtomicBool::new(false);
    await_startup_cancellable(
        StartupWaitInputs {
            cleanup,
            reader_shared,
            stdout_reader,
            stderr_reader,
            deadline,
            clock,
            hooks,
        },
        &not_cancelled,
    )
}

fn await_startup_cancellable(
    startup: StartupWaitInputs,
    cancelled: &AtomicBool,
) -> Result<LocalServerProcess, LocalServerError> {
    let StartupWaitInputs {
        mut cleanup,
        reader_shared,
        stdout_reader,
        stderr_reader,
        deadline,
        clock,
        mut hooks,
    } = startup;
    loop {
        if cancelled.load(Ordering::Acquire) {
            return Err(cancel_startup(
                &mut cleanup,
                &reader_shared,
                stdout_reader,
                stderr_reader,
            ));
        }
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
                    return Err(startup_failed(
                        &mut cleanup,
                        &reader_shared,
                        stderr_reader,
                        status.code(),
                    ));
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
            let final_now = clock();
            let accepted = deadline
                .is_some_and(|deadline| ready_published_at < deadline && final_now < deadline);
            if !accepted {
                drop(state);
                return Err(startup_timeout(&mut cleanup, &reader_shared, stderr_reader));
            }
            if cancelled.load(Ordering::Acquire) {
                drop(state);
                return Err(cancel_startup(
                    &mut cleanup,
                    &reader_shared,
                    stdout_reader,
                    stderr_reader,
                ));
            }

            let Some(owned_child) = cleanup.take() else {
                drop(state);
                return Err(LocalServerError::Crashed {
                    exit_code: None,
                    stderr_tail: tail_text(&reader_shared),
                });
            };
            let OwnedProcessChild { child, process } = owned_child;
            drop(state);
            return Ok(LocalServerProcess {
                child: Some(child),
                process,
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
                return Err(startup_failed(
                    &mut cleanup,
                    &reader_shared,
                    stderr_reader,
                    status.code(),
                ));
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
            let cleanup_error = cleanup
                .take()
                .and_then(|child| reap_owned_process(child).err());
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
            return Err(startup_timeout(&mut cleanup, &reader_shared, stderr_reader));
        }
        let _ = reader_shared
            .changed
            .wait_timeout(state, Duration::from_millis(1));
    }
}
struct ChildCleanupGuard {
    process: Option<OwnedProcessChild>,
}

impl ChildCleanupGuard {
    fn from_owned(process: OwnedProcessChild) -> Self {
        Self {
            process: Some(process),
        }
    }

    fn child_mut(&mut self) -> Option<&mut Child> {
        self.process.as_mut().map(OwnedProcessChild::child_mut)
    }

    fn take(&mut self) -> Option<OwnedProcessChild> {
        self.process.take()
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

fn reap_owned_process(process: OwnedProcessChild) -> Result<(), String> {
    let OwnedProcessChild { child, process } = process;
    let tree_error = process
        .as_ref()
        .and_then(|process| process.terminate().err());
    let child_error = reap_child(child).err();
    drop(process);
    match (tree_error, child_error) {
        (None, None) => Ok(()),
        (Some(tree), None) => Err(format!("process-tree cleanup failed: {tree}")),
        (None, Some(child)) => Err(child),
        (Some(tree), Some(child)) => Err(format!("process-tree cleanup failed: {tree}; {child}")),
    }
}

impl Drop for ChildCleanupGuard {
    fn drop(&mut self) {
        if let Some(process) = self.take() {
            let _ = reap_owned_process(process);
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
    process: Option<ProcessLease>,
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
        Self::spawn_cancellable(config, &AtomicBool::new(false))
    }

    /// Spawns a local server while observing cancellation during Cargo build and READY wait.
    ///
    /// Cancellation kills and reaps the child currently owned by startup, closes its pipes, and
    /// returns [`LocalServerError::StartupCancelled`]. Once READY is handed off, ownership moves
    /// to the returned `LocalServerProcess`; callers that race cancellation with that handoff
    /// must shut down a successfully returned process if their token is set.
    pub fn spawn_cancellable(
        config: &LocalServerConfig,
        cancelled: &AtomicBool,
    ) -> Result<Self, LocalServerError> {
        Self::spawn_with_clock_and_cancel(
            config,
            cancelled,
            system_startup_clock(),
            StartupHooks::default(),
        )
    }

    #[cfg(test)]
    fn spawn_with_clock(
        config: &LocalServerConfig,
        clock: StartupClock,
        hooks: StartupHooks,
    ) -> Result<Self, LocalServerError> {
        Self::spawn_with_clock_and_cancel(config, &AtomicBool::new(false), clock, hooks)
    }

    pub(crate) fn spawn_with_control(
        config: &LocalServerConfig,
        cancelled: &AtomicBool,
        process_slot: &StartupProcessSlot,
    ) -> Result<Self, LocalServerError> {
        Self::spawn_with_clock_and_process_slot(
            config,
            cancelled,
            process_slot,
            system_startup_clock(),
            StartupHooks::default(),
        )
    }

    fn spawn_with_clock_and_cancel(
        config: &LocalServerConfig,
        cancelled: &AtomicBool,
        clock: StartupClock,
        hooks: StartupHooks,
    ) -> Result<Self, LocalServerError> {
        let process_slot = StartupProcessSlot::new();
        Self::spawn_with_clock_and_process_slot(config, cancelled, &process_slot, clock, hooks)
    }

    fn spawn_with_clock_and_process_slot(
        config: &LocalServerConfig,
        cancelled: &AtomicBool,
        process_slot: &StartupProcessSlot,
        clock: StartupClock,
        mut hooks: StartupHooks,
    ) -> Result<Self, LocalServerError> {
        if cancelled.load(Ordering::Acquire) {
            return Err(LocalServerError::StartupCancelled {
                cleanup_detail: None,
            });
        }
        let resolution = resolve_server_binary_for_current_process(
            config.server_bin.as_deref(),
            cancelled,
            process_slot,
        )?;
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
        apply_managed_process_creation_flags(&mut command);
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
        if cancelled.load(Ordering::Acquire) {
            return Err(LocalServerError::StartupCancelled {
                cleanup_detail: None,
            });
        }
        command
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        let owned_child = match spawn_managed_child(&mut command, process_slot) {
            Ok(child) => child,
            Err(detail) if cancelled.load(Ordering::Acquire) => {
                return Err(LocalServerError::StartupCancelled {
                    cleanup_detail: Some(detail),
                });
            }
            Err(detail) => {
                return Err(LocalServerError::SpawnFailed { executable, detail });
            }
        };

        let mut cleanup = ChildCleanupGuard::from_owned(owned_child);
        if let Some(hook) = hooks.after_child_spawn_before_readers.take() {
            let child_id = cleanup
                .child_mut()
                .map(|child| child.id())
                .unwrap_or_default();
            hook(child_id);
        }

        if cancelled.load(Ordering::Acquire) {
            let cleanup_detail = cleanup
                .take()
                .and_then(|child| reap_owned_process(child).err());
            return Err(LocalServerError::StartupCancelled { cleanup_detail });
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
                let cleanup_error = cleanup
                    .take()
                    .and_then(|child| reap_owned_process(child).err());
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
                let cleanup_error = cleanup
                    .take()
                    .and_then(|child| reap_owned_process(child).err());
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
        await_startup_cancellable(
            StartupWaitInputs {
                cleanup,
                reader_shared,
                stdout_reader,
                stderr_reader,
                deadline,
                clock,
                hooks,
            },
            cancelled,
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
    fn take_owned_child(&mut self) -> Option<OwnedProcessChild> {
        self.child.take().map(|child| OwnedProcessChild {
            child,
            process: self.process.take(),
        })
    }

    fn stop_readers_bounded(&mut self) {
        if let Some(reader) = self._stdout_reader.take()
            && let Some(detail) = join_reader_bounded(reader, &self.reader_shared, "stdout")
        {
            tracing::warn!(%detail, "local server stdout reader cleanup incomplete");
        }
        if let Some(reader) = self._stderr_reader.take()
            && let Some(detail) = join_reader_bounded(reader, &self.reader_shared, "stderr")
        {
            tracing::warn!(%detail, "local server stderr reader cleanup incomplete");
        }
        wait_for_stderr_done(&self.reader_shared);
    }
    /// Reports whether the server is alive and its stdout/stderr readers remain healthy.
    ///
    /// A reader I/O error triggers bounded child cleanup; cleanup failures are
    /// returned as `LocalServerError::CleanupFailed`. Ordinary EOF after READY is
    /// nonfatal while the child remains alive.
    pub fn check_alive(&mut self) -> Result<(), LocalServerError> {
        let Some(child) = self.child.as_mut() else {
            self.process = None;
            self.stop_readers_bounded();
            return Err(LocalServerError::Crashed {
                exit_code: None,
                stderr_tail: tail_text(&self.reader_shared),
            });
        };

        match child.try_wait() {
            Ok(Some(status)) => {
                self.child = None;
                let exit_code = status.code();
                let cleanup_error = self
                    .process
                    .as_ref()
                    .and_then(|process| process.terminate().err());
                self.process = None;
                self.stop_readers_bounded();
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
                if let Some(detail) = cleanup_error {
                    return Err(LocalServerError::CleanupFailed {
                        detail: format!(
                            "server exited with code {exit_code:?}; process-tree cleanup failed: {detail}; stderr: {stderr_tail}"
                        ),
                    });
                }
                Err(LocalServerError::Crashed {
                    exit_code,
                    stderr_tail,
                })
            }
            Ok(None) => {
                let failure = {
                    let state = self.reader_shared.lock();
                    reader_failure_from_state(&state)
                };
                if let Some(failure) = failure {
                    let cleanup_error = self
                        .take_owned_child()
                        .and_then(|child| reap_owned_process(child).err());
                    self.stop_readers_bounded();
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
                    let cleanup_error = self
                        .take_owned_child()
                        .and_then(|child| reap_owned_process(child).err());
                    self.stop_readers_bounded();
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

        if let Some(child) = self.take_owned_child()
            && let Err(detail) = reap_owned_process(child)
        {
            tracing::warn!(%detail, "local server cleanup failed");
        } else {
            self.process = None;
        }
        self.stop_readers_bounded();
    }
}
impl Drop for LocalServerProcess {
    fn drop(&mut self) {
        if let Some(child) = self.take_owned_child()
            && let Err(detail) = reap_owned_process(child)
        {
            tracing::warn!(%detail, "local server cleanup failed");
        } else {
            self.process = None;
        }
        self.stop_readers_bounded();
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
            eprintln!("timeout child stderr tail");
            let _ = std::io::stderr().flush();
            write_evidence(&args);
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
            ChildCleanupGuard::from_owned(OwnedProcessChild {
                child,
                process: None,
            }),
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
    struct TestProcessTree {
        members: Vec<Arc<AtomicBool>>,
        terminations: Arc<std::sync::atomic::AtomicUsize>,
        terminated: AtomicBool,
        pipe_release: Mutex<Option<std::sync::mpsc::Sender<()>>>,
    }

    impl TestProcessTree {
        fn new(
            member_count: usize,
            pipe_release: Option<std::sync::mpsc::Sender<()>>,
        ) -> (
            Arc<Self>,
            Vec<Arc<AtomicBool>>,
            Arc<std::sync::atomic::AtomicUsize>,
        ) {
            let members = (0..member_count)
                .map(|_| Arc::new(AtomicBool::new(true)))
                .collect::<Vec<_>>();
            let terminations = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let tree = Arc::new(Self {
                members: members.clone(),
                terminations: Arc::clone(&terminations),
                terminated: AtomicBool::new(false),
                pipe_release: Mutex::new(pipe_release),
            });
            (tree, members, terminations)
        }
    }

    impl ProcessTreeControl for TestProcessTree {
        fn terminate(&self) -> Result<(), String> {
            if !self.terminated.swap(true, Ordering::SeqCst) {
                self.terminations.fetch_add(1, Ordering::SeqCst);
                for member in &self.members {
                    member.store(false, Ordering::Release);
                }
                if let Some(release) = self
                    .pipe_release
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .take()
                {
                    let _ = release.send(());
                }
            }
            Ok(())
        }
    }

    #[test]
    fn blocked_synchronous_launch_cannot_register_a_late_child_after_cancellation() {
        let slot = StartupProcessSlot::new();
        let worker_slot = slot.clone();
        let (entered_tx, entered_rx) = std::sync::mpsc::channel();
        let (release_tx, release_rx) = std::sync::mpsc::channel();
        let (result_tx, result_rx) = std::sync::mpsc::channel();
        let worker = thread::spawn(move || {
            let _ = entered_tx.send(());
            let _ = release_rx.recv();
            let (tree, members, terminations) = TestProcessTree::new(1, None);
            let owner: Arc<dyn ProcessTreeControl> = tree;
            let rejected = worker_slot.register(owner).is_err();
            let _ = result_tx.send((
                rejected,
                members[0].load(Ordering::Acquire),
                terminations.load(Ordering::SeqCst),
            ));
        });
        entered_rx
            .recv_timeout(Duration::from_secs(1))
            .expect("launch reached its synchronous map/DNS wait");

        slot.cancel().expect("cancellation with no active process");
        release_tx.send(()).expect("release blocked startup phase");
        let (rejected, still_alive, terminations) = result_rx
            .recv_timeout(Duration::from_secs(1))
            .expect("late launch path completed");
        worker.join().expect("modeled launch thread");

        assert!(rejected, "a late process registration must be rejected");
        assert!(
            !still_alive,
            "the process created in the race must be terminated"
        );
        assert_eq!(terminations, 1, "tree cleanup must happen exactly once");
    }

    #[test]
    fn ready_cancellation_unblocks_a_descendant_held_pipe_before_bounded_join() {
        let slot = StartupProcessSlot::new();
        let (pipe_release_tx, pipe_release_rx) = std::sync::mpsc::channel();
        let (tree, members, terminations) = TestProcessTree::new(2, Some(pipe_release_tx));
        let owner: Arc<dyn ProcessTreeControl> = tree;
        let _lease = slot.register(owner).expect("register READY process tree");
        let shared = Arc::new(ReaderShared::new());
        {
            let mut state = shared.lock();
            state.ready = parse_ready_line("READY 127.0.0.1:27015");
            state.ready_published_at = Some(Instant::now());
        }
        let reader_shared = Arc::clone(&shared);
        let reader = thread::spawn(move || {
            pipe_release_rx
                .recv()
                .expect("descendant retains inherited pipe until tree termination");
            let mut state = reader_shared.lock();
            state.stdout_done = true;
            reader_shared.changed.notify_all();
        });
        let started = Instant::now();
        slot.cancel().expect("terminate READY process tree");
        let join_error = join_reader_bounded(reader, &shared, "stdout");

        assert_eq!(join_error, None);
        assert!(started.elapsed() < Duration::from_millis(250));
        assert!(members.iter().all(|member| !member.load(Ordering::Acquire)));
        assert_eq!(terminations.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn cargo_like_parent_and_descendants_are_terminated_once() {
        let slot = StartupProcessSlot::new();
        let (tree, members, terminations) = TestProcessTree::new(3, None);
        let owner: Arc<dyn ProcessTreeControl> = tree;
        let lease = slot
            .register(owner)
            .expect("register Cargo-like process tree");

        slot.cancel().expect("terminate Cargo-like process tree");
        slot.cancel().expect("repeated cancellation is idempotent");

        assert!(members.iter().all(|member| !member.load(Ordering::Acquire)));
        assert_eq!(terminations.load(Ordering::SeqCst), 1);
        drop(lease);
        assert_eq!(terminations.load(Ordering::SeqCst), 1);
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
    fn cancelling_never_ready_startup_kills_child_and_releases_readers() {
        let helper = compile_helper();
        let evidence = helper.dir.join("never-ready-pid.txt");
        let config = helper_config(
            &helper,
            "timeout",
            Some(&evidence),
            Duration::from_secs(300),
        );
        let cancelled = Arc::new(AtomicBool::new(false));
        let worker_cancelled = Arc::clone(&cancelled);
        let worker = thread::spawn(move || {
            LocalServerProcess::spawn_cancellable(&config, &worker_cancelled)
        });

        let deadline = Instant::now() + Duration::from_secs(3);
        while !evidence.is_file() && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(5));
        }
        assert!(
            evidence.is_file(),
            "never-READY helper did not record its PID"
        );
        let pid = read_pid(&evidence);
        let cancelled_at = Instant::now();
        cancelled.store(true, Ordering::Release);
        let result = worker.join().expect("startup supervisor thread");
        assert!(
            matches!(&result, Err(LocalServerError::StartupCancelled { .. })),
            "unexpected cancellation result"
        );
        assert!(cancelled_at.elapsed() < Duration::from_secs(1));
        wait_for_pid_exit_id(pid);
    }

    #[test]
    fn cancellation_races_at_spawn_and_ready_handoff_reap_owned_child() {
        let helper = compile_helper();
        let before_ready_evidence = helper.dir.join("cancel-after-spawn.txt");
        let before_ready_config = helper_config(
            &helper,
            "timeout",
            Some(&before_ready_evidence),
            Duration::from_secs(300),
        );
        let cancelled = Arc::new(AtomicBool::new(false));
        let hook_cancelled = Arc::clone(&cancelled);
        let captured_pid = Arc::new(AtomicU64::new(0));
        let hook_pid = Arc::clone(&captured_pid);
        let hooks = StartupHooks {
            after_child_spawn_before_readers: Some(Box::new(move |pid| {
                hook_pid.store(u64::from(pid), Ordering::SeqCst);
                hook_cancelled.store(true, Ordering::Release);
            })),
            ..StartupHooks::default()
        };
        assert!(matches!(
            LocalServerProcess::spawn_with_clock_and_cancel(
                &before_ready_config,
                &cancelled,
                system_startup_clock(),
                hooks,
            ),
            Err(LocalServerError::StartupCancelled { .. })
        ));
        wait_for_pid_exit_id(captured_pid.load(Ordering::SeqCst) as u32);

        let handoff_evidence = helper.dir.join("cancel-at-ready-handoff.txt");
        let handoff_config = helper_config(
            &helper,
            "ready-stay",
            Some(&handoff_evidence),
            Duration::from_secs(3),
        );
        let cancelled = Arc::new(AtomicBool::new(false));
        let hook_cancelled = Arc::clone(&cancelled);
        let hooks = StartupHooks {
            after_ready_observed: Some(Box::new(move || {
                hook_cancelled.store(true, Ordering::Release);
            })),
            ..StartupHooks::default()
        };
        let result = LocalServerProcess::spawn_with_clock_and_cancel(
            &handoff_config,
            &cancelled,
            system_startup_clock(),
            hooks,
        );
        assert!(matches!(
            result,
            Err(LocalServerError::StartupCancelled { .. })
        ));
        wait_for_pid_exit(&handoff_evidence);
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
    fn build_fallback_requires_a_verified_target_root_layout() {
        let target = target_helper_root().join("fresh-target");
        let client_name = if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        };
        let client = |parts: &[&str]| {
            let mut path = target.clone();
            for part in parts {
                path.push(part);
            }
            path.join(client_name)
        };

        assert_eq!(
            client_target_dir_with(&client(&["debug"]), Some(target.as_os_str()), None),
            Some((target.clone(), false))
        );
        assert_eq!(
            client_target_dir_with(&client(&["release"]), Some(target.as_os_str()), None),
            Some((target.clone(), true))
        );
        assert_eq!(
            client_target_dir_with(&client(&["debug", "deps"]), Some(target.as_os_str()), None,),
            None
        );
        assert_eq!(
            client_target_dir_with(&client(&["bin"]), Some(target.as_os_str()), None),
            None
        );
    }

    #[test]
    fn build_context_verifies_root_profile_and_triple_precedence() {
        assert!(!looks_like_target_triple("slot-1"));
        assert!(!looks_like_target_triple("fresh-target"));
        assert!(looks_like_target_triple("x86_64-pc-windows-msvc"));
        let root = target_helper_root().join(format!("build-context-{}", std::process::id()));
        let client_name = if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        };
        let native_root = root.join("native target with spaces");
        let native = native_root.join("debug").join(client_name);
        let native_context = resolve_server_build_context_with(
            &native,
            &root,
            None,
            Some(native_root.as_os_str()),
            None,
            &CargoBuildConfiguration::default(),
        )
        .expect("native context")
        .expect("native recognized");
        assert_eq!(native_context.target_dir, native_root);
        assert_eq!(native_context.profile, ServerBuildProfile::Debug);
        assert_eq!(native_context.target_triple, None);

        let slot_root = root.join("slot-1");
        let slot_client = slot_root.join("debug").join(client_name);
        let slot_context = resolve_server_build_context_with(
            &slot_client,
            &root,
            None,
            Some(slot_root.as_os_str()),
            None,
            &CargoBuildConfiguration {
                target_dir: Some(root.join("ignored-config-target")),
                target_dir_base: None,
                target_triple: None,
            },
        )
        .expect("hyphenated target root is native")
        .expect("matching CARGO_TARGET_DIR is verified");
        assert_eq!(slot_context.target_dir, slot_root);
        assert_eq!(slot_context.target_triple, None);

        let triple_name = "x86_64-pc-windows-msvc";
        let triple_root = root.join("custom target");
        let triple = triple_root
            .join(triple_name)
            .join("release")
            .join(client_name);
        let triple_context = resolve_server_build_context_with(
            &triple,
            &root,
            Some(OsStr::new(triple_name)),
            Some(triple_root.as_os_str()),
            None,
            &CargoBuildConfiguration::default(),
        )
        .expect("triple context")
        .expect("triple recognized");
        assert_eq!(triple_context.target_dir, triple_root);
        assert_eq!(triple_context.profile, ServerBuildProfile::Release);
        assert_eq!(triple_context.target_triple.as_deref(), Some(triple_name));

        let conflicting_root = root.join("unrelated-target");
        let conflicting = resolve_server_build_context_with(
            &native,
            &root,
            None,
            Some(conflicting_root.as_os_str()),
            None,
            &CargoBuildConfiguration::default(),
        );
        assert!(matches!(
            conflicting,
            Err(LocalServerError::ServerBuildContextAmbiguous { .. })
        ));

        let ambiguous = root
            .join("target")
            .join("fresh-target")
            .join("debug")
            .join(client_name);
        let ambiguous_result = resolve_server_build_context_with(
            &ambiguous,
            &root,
            None,
            None,
            None,
            &CargoBuildConfiguration::default(),
        );
        assert!(matches!(
            ambiguous_result,
            Err(LocalServerError::ServerBuildContextAmbiguous { .. })
        ));

        let config_root = root.join("configured target with spaces");
        let config = CargoBuildConfiguration {
            target_dir: Some(config_root.clone()),
            target_dir_base: None,
            target_triple: Some("aarch64-unknown-linux-gnu".to_owned()),
        };
        let effective_target = "riscv64gc-unknown-linux-gnu";
        let configured = config_root
            .join(effective_target)
            .join("debug")
            .join(client_name);
        let configured_context = resolve_server_build_context_with(
            &configured,
            &root,
            None,
            None,
            Some(OsStr::new(effective_target)),
            &config,
        )
        .expect("configured context")
        .expect("configured recognized");
        let explicit_target = "x86_64-pc-windows-msvc";
        let explicit_client = config_root
            .join(explicit_target)
            .join("debug")
            .join(client_name);
        let explicit_context = resolve_server_build_context_with(
            &explicit_client,
            &root,
            Some(OsStr::new(explicit_target)),
            None,
            Some(OsStr::new(effective_target)),
            &config,
        )
        .expect("explicit target context")
        .expect("explicit target recognized");
        assert_eq!(
            explicit_context.target_triple.as_deref(),
            Some(explicit_target)
        );
        assert_eq!(
            configured_context.target_triple.as_deref(),
            Some(effective_target)
        );
        assert_eq!(
            configured_context.output_path(server_name()),
            config_root
                .join(effective_target)
                .join("debug")
                .join(server_name())
        );
    }
    #[test]
    fn cargo_configuration_precedence_matches_the_build_invocation_context() {
        let root = PathBuf::from("virtual cargo invocation").join("workspace");
        let ancestor = root.parent().expect("ancestor");
        let cargo_home = PathBuf::from("virtual cargo home").join(".cargo");
        let client_name = if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        };
        let legacy_target = "x86_64-pc-windows-msvc";
        let env_target = "riscv64gc-unknown-linux-gnu";
        let files = std::collections::HashMap::from([
            (
                root.join(".cargo").join("config"),
                "[build]\ntarget = 'x86_64-pc-windows-msvc'\ntarget-dir = 'legacy output with spaces'\n".to_owned(),
            ),
            (
                root.join(".cargo").join("config.toml"),
                "[build]\ntarget = 'aarch64-unknown-linux-gnu'\ntarget-dir = 'ignored toml output'\n".to_owned(),
            ),
            (
                ancestor.join(".cargo").join("config"),
                "[build]\ntarget = 'aarch64-unknown-linux-gnu'\n".to_owned(),
            ),
            (
                cargo_home.join("config.toml"),
                "[build]\ntarget = 'wasm32-wasip1'\ntarget-dir = 'cargo-home output with spaces'\n".to_owned(),
            ),
        ]);
        let target_root = root.join("legacy output with spaces");
        let client = target_root
            .join(legacy_target)
            .join("debug")
            .join(client_name);
        let mut read_paths = Vec::new();
        let mut reader = |path: &Path| {
            read_paths.push(path.to_path_buf());
            files.get(path).cloned()
        };
        let mut verifies_target = |name: &str| {
            matches!(
                name,
                "x86_64-pc-windows-msvc"
                    | "aarch64-unknown-linux-gnu"
                    | "riscv64gc-unknown-linux-gnu"
                    | "wasm32-wasip1"
            )
        };
        let effective = resolve_server_build_context_with_config_reader(
            ServerBuildContextConfigInputs {
                current_exe: &client,
                invocation_root: &root,
                explicit_target: None,
                cargo_target_dir: None,
                cargo_build_target: None,
                cargo_home: Some(&cargo_home),
            },
            &mut reader,
            &mut verifies_target,
        )
        .expect("effective Cargo config")
        .expect("client output recognized");
        assert_eq!(effective.target_dir, target_root);
        drop(reader);
        assert_eq!(effective.target_triple.as_deref(), Some(legacy_target));
        assert_eq!(
            read_paths.first(),
            Some(&root.join(".cargo").join("config")),
            "config without an extension wins at the invocation root"
        );

        let env_target_dir_value = PathBuf::from("environment target root with spaces");
        let env_target_root = root.join(&env_target_dir_value);
        let env_client = env_target_root
            .join(env_target)
            .join("debug")
            .join(client_name);
        let env_context = resolve_server_build_context_with_config_reader(
            ServerBuildContextConfigInputs {
                current_exe: &env_client,
                invocation_root: &root,
                explicit_target: None,
                cargo_target_dir: Some(env_target_dir_value.as_os_str()),
                cargo_build_target: Some(OsStr::new(env_target)),
                cargo_home: Some(&cargo_home),
            },
            |path| files.get(path).cloned(),
            &mut verifies_target,
        )
        .expect("Cargo environment overrides")
        .expect("overridden layout recognized");
        assert_eq!(env_context.target_dir, env_target_root);
        assert_eq!(env_context.target_triple.as_deref(), Some(env_target));

        let ancestor_root = ancestor.join("separate workspace");
        let ancestor_target_dir = cargo_home
            .parent()
            .expect("Cargo home parent")
            .join("cargo-home output with spaces");
        let ancestor_client = ancestor_target_dir
            .join("aarch64-unknown-linux-gnu")
            .join("debug")
            .join(client_name);
        let ancestor_context = resolve_server_build_context_with_config_reader(
            ServerBuildContextConfigInputs {
                current_exe: &ancestor_client,
                invocation_root: &ancestor_root,
                explicit_target: None,
                cargo_target_dir: None,
                cargo_build_target: None,
                cargo_home: Some(&cargo_home),
            },
            |path| files.get(path).cloned(),
            &mut verifies_target,
        )
        .expect("ancestor Cargo config")
        .expect("ancestor target layout recognized");
        assert_eq!(
            ancestor_context.target_triple.as_deref(),
            Some("aarch64-unknown-linux-gnu")
        );
        let home_base = cargo_home.parent().expect("Cargo home parent");
        let home_target_dir = home_base.join("cargo-home output with spaces");
        let home_client = home_target_dir
            .join("wasm32-wasip1")
            .join("debug")
            .join(client_name);
        let home_only = resolve_server_build_context_with_config_reader(
            ServerBuildContextConfigInputs {
                current_exe: &home_client,
                invocation_root: &PathBuf::from("independent invocation root").join("workspace"),
                explicit_target: None,
                cargo_target_dir: None,
                cargo_build_target: None,
                cargo_home: Some(&cargo_home),
            },
            |path| files.get(path).cloned(),
            &mut verifies_target,
        )
        .expect("Cargo-home config path resolution")
        .expect("Cargo-home target layout recognized");
        assert_eq!(home_only.target_dir, home_target_dir);
        assert_eq!(home_only.target_triple.as_deref(), Some("wasm32-wasip1"));
        let native_root = PathBuf::from("separate invocation root").join("workspace");
        let native_target_dir = native_root.join("native output with spaces");
        let native_client = native_target_dir.join("debug").join(client_name);
        let native_config_path = native_root.join(".cargo").join("config.toml");
        let native_config = std::collections::HashMap::from([(
            native_config_path,
            "[build]\ntarget-dir = 'native output with spaces'\n".to_owned(),
        )]);
        let native = resolve_server_build_context_with_config_reader(
            ServerBuildContextConfigInputs {
                current_exe: &native_client,
                invocation_root: &native_root,
                explicit_target: None,
                cargo_target_dir: None,
                cargo_build_target: None,
                cargo_home: None,
            },
            |path| native_config.get(path).cloned(),
            &mut verifies_target,
        )
        .expect("native Cargo layout")
        .expect("native layout recognized");
        assert_eq!(native.target_dir, native_target_dir);
        assert_eq!(native.target_triple, None);
        assert_eq!(
            native.output_path(server_name()),
            native_target_dir.join("debug").join(server_name())
        );
    }
    #[test]
    fn build_command_preserves_target_profile_root_and_windows_flag() {
        let workspace = target_helper_root().join("workspace with spaces");
        let context = ServerBuildContext {
            target_dir: workspace.join("custom target dir"),
            profile: ServerBuildProfile::Release,
            target_triple: Some("x86_64-pc-windows-msvc".to_owned()),
        };
        let command = server_build_command(&context, &workspace);
        assert_eq!(command.get_current_dir(), Some(workspace.as_path()));
        let args: Vec<String> = command
            .get_args()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect();
        assert_eq!(args[0], "build");
        let manifest_index = args
            .iter()
            .position(|arg| arg == "--manifest-path")
            .expect("manifest argument");
        assert_eq!(
            args[manifest_index + 1],
            workspace.join("Cargo.toml").to_string_lossy().into_owned()
        );
        let target_index = args
            .iter()
            .position(|arg| arg == "--target")
            .expect("target argument");
        assert_eq!(args[target_index + 1], "x86_64-pc-windows-msvc");
        assert!(args.iter().any(|arg| arg == "--release"));
        assert_eq!(CREATE_NO_WINDOW, 0x0800_0000);
        assert_eq!(
            context.output_path(server_name()),
            context
                .target_dir
                .join("x86_64-pc-windows-msvc")
                .join("release")
                .join(server_name())
        );
    }

    #[test]
    fn injected_fallback_builds_missing_or_old_sibling_without_spawn() {
        let root = target_helper_root().join(format!("injected-fallback-{}", std::process::id()));
        fs::create_dir_all(&root).expect("create injected fallback root");
        let client = root.join("debug").join(if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        });
        fs::create_dir_all(client.parent().unwrap()).expect("create client parent");
        let sibling = client.parent().unwrap().join(server_name());
        let built = root.join("built-server").join(server_name());

        fs::write(&client, b"client").expect("write client");
        let mut build_calls = 0;
        let result = resolve_server_binary_with_fallback_impl(
            None,
            None,
            Some(&client),
            Some(OsStr::new("")),
            |_client, _workspace| {
                Ok(Some(ServerBuildContext {
                    target_dir: root.join("target"),
                    profile: ServerBuildProfile::Debug,
                    target_triple: None,
                }))
            },
            |_context, _workspace| {
                build_calls += 1;
                Ok(built.clone())
            },
        )
        .expect("missing sibling fallback");
        assert_eq!(result.executable, built);
        assert!(result.built_on_demand);
        assert_eq!(build_calls, 1);

        fs::write(&sibling, b"old server").expect("write old sibling");
        thread::sleep(Duration::from_millis(20));
        fs::write(&client, b"newer client").expect("rewrite newer client");
        build_calls = 0;
        let result = resolve_server_binary_with_fallback_impl(
            None,
            None,
            Some(&client),
            Some(OsStr::new("")),
            |_client, _workspace| {
                Ok(Some(ServerBuildContext {
                    target_dir: root.join("target"),
                    profile: ServerBuildProfile::Debug,
                    target_triple: None,
                }))
            },
            |_context, _workspace| {
                build_calls += 1;
                Ok(built.clone())
            },
        )
        .expect("old sibling fallback");
        assert_eq!(result.executable, built);
        assert!(result.built_on_demand);
        assert_eq!(build_calls, 1);

        let explicit = root.join("explicit-server");
        fs::write(&explicit, b"explicit").expect("write explicit server");
        build_calls = 0;
        let result = resolve_server_binary_with_fallback_impl(
            Some(&explicit),
            Some(root.join("env-server").as_os_str()),
            Some(&client),
            Some(OsStr::new("")),
            |_client, _workspace| panic!("explicit override must not resolve build context"),
            |_context, _workspace| {
                build_calls += 1;
                Ok(built.clone())
            },
        )
        .expect("explicit override");
        assert_eq!(result.executable, explicit);
        assert!(!result.built_on_demand);
        assert_eq!(build_calls, 0);

        let installed_dir = root.join("installed");
        let installed_client = installed_dir.join("debug").join(if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        });
        fs::create_dir_all(installed_client.parent().unwrap()).expect("create installed client");
        fs::write(&installed_client, b"installed client").expect("write installed client");
        let path_dir = root.join("path-server");
        fs::create_dir_all(&path_dir).expect("create PATH server directory");
        let path_server = path_dir.join(server_name());
        fs::write(&path_server, b"PATH server").expect("write PATH server");
        let path_value = std::env::join_paths([path_dir.as_path()]).expect("build PATH value");
        let result = resolve_server_binary_with_fallback_impl(
            None,
            None,
            Some(&installed_client),
            Some(path_value.as_os_str()),
            |_client, _workspace| Err(ambiguous_build_context("installed client layout")),
            |_context, _workspace| panic!("unverified installed client must not build"),
        )
        .expect("installed client should retain PATH fallback");
        assert_eq!(result.executable, path_server);
        assert!(!result.built_on_demand);

        let _ = fs::remove_dir_all(root);
    }

    #[test]
    fn cancelling_slow_supervised_build_kills_and_reaps_owned_child() {
        let helper = compile_helper();
        let evidence = helper.dir.join("slow-build-pid.txt");
        let child = Command::new(&helper.binary)
            .arg("timeout")
            .arg("--entry")
            .arg(&evidence)
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .expect("start injected slow build child");
        let cancelled = Arc::new(AtomicBool::new(false));
        let worker_cancelled = Arc::clone(&cancelled);
        let child = OwnedProcessChild {
            child,
            process: None,
        };
        let worker = thread::spawn(move || supervise_server_build_child(child, &worker_cancelled));

        let deadline = Instant::now() + Duration::from_secs(3);
        while !evidence.is_file() && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(5));
        }
        assert!(
            evidence.is_file(),
            "slow build helper did not record its PID"
        );
        let pid = read_pid(&evidence);
        let cancelled_at = Instant::now();
        cancelled.store(true, Ordering::Release);
        let result = worker.join().expect("build supervisor thread");
        assert!(
            matches!(&result, Err(LocalServerError::StartupCancelled { .. })),
            "unexpected cancellation result"
        );
        assert!(cancelled_at.elapsed() < Duration::from_secs(1));
        wait_for_pid_exit_id(pid);
    }
    #[test]
    fn injected_build_failure_is_explicit() {
        let root =
            target_helper_root().join(format!("injected-build-failure-{}", std::process::id()));
        fs::create_dir_all(&root).expect("create build-failure root");
        let client = root.join("debug").join(if cfg!(windows) {
            "qf-client.exe"
        } else {
            "qf-client"
        });
        fs::create_dir_all(client.parent().unwrap()).expect("create client parent");
        fs::write(&client, b"client").expect("write client");

        let result = resolve_server_binary_with_fallback_impl(
            None,
            None,
            Some(&client),
            Some(OsStr::new("")),
            |_client, _workspace| {
                Ok(Some(ServerBuildContext {
                    target_dir: root.join("target"),
                    profile: ServerBuildProfile::Debug,
                    target_triple: None,
                }))
            },
            |_context, _workspace| {
                Err(LocalServerError::ServerBuildFailed {
                    detail: "mocked cargo failure".to_owned(),
                })
            },
        );
        assert!(
            matches!(result, Err(LocalServerError::ServerBuildFailed { detail }) if detail.contains("mocked cargo failure"))
        );
        let _ = fs::remove_dir_all(root);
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
        let evidence_ready = pid_evidence.clone();
        let hooks = StartupHooks {
            after_readers_started: Some(Box::new(move || {
                let deadline = Instant::now() + Duration::from_secs(2);
                while !evidence_ready.exists() && Instant::now() < deadline {
                    thread::sleep(Duration::from_millis(1));
                }
            })),
            ..StartupHooks::default()
        };
        match LocalServerProcess::spawn_with_clock(&timeout, system_startup_clock(), hooks) {
            Err(LocalServerError::StartupTimeout { stderr_tail }) => {
                assert!(
                    stderr_tail.contains("timeout child stderr tail"),
                    "timeout stderr_tail lacked the helper diagnostic: {stderr_tail:?}"
                );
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
