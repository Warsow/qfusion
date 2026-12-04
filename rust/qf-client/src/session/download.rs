//! Resumable HTTP pack downloads for client sessions.

use qf_content::sha256::{Sha256, format_hex};

use std::error::Error;

use std::fmt;

use std::fs::{self, File, OpenOptions};

use std::io::{Read, Write};

use std::net::{Shutdown, TcpStream, ToSocketAddrs};

use std::path::{Path, PathBuf};

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

use std::sync::{Arc, Mutex, TryLockError, mpsc};

use std::thread;

use std::time::Duration;

const MAX_DOWNLOAD_SIZE: u64 = 256 * 1024 * 1024;

const NETWORK_TIMEOUT: Duration = Duration::from_secs(5);

const HEADER_LIMIT: usize = 64 * 1024;

/// A single pack download request.

#[derive(Clone, Debug)]

pub struct DownloadRequest {
    pub request_id: u64,

    pub base_url: String,

    pub pak: qf_protocol::PakDescriptor,

    pub client_id: qf_protocol::ClientId,

    pub token: qf_protocol::SessionToken,

    pub directory: PathBuf,
}

/// Progress in bytes for an active download.

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]

pub struct DownloadProgress {
    pub bytes_done: u64,

    pub bytes_total: u64,
}

/// Nonblocking state returned by a pack download worker.

#[derive(Clone, Debug, Eq, PartialEq)]

pub enum DownloadPoll {
    Pending(DownloadProgress),

    Complete(PathBuf),

    Failed(DownloadError),
}

/// Owned failure produced while validating or downloading a pack.

#[derive(Clone, Debug, Eq, PartialEq)]

pub enum DownloadError {
    InvalidRequest(String),

    InvalidUrl(String),

    InvalidDirectory(String),

    InvalidPakName(String),

    HttpStatus(u16),

    HttpHeader(String),

    SizeMismatch {
        expected: u64,

        actual: u64,
    },

    RangeMismatch(String),

    HashMismatch {
        expected: [u8; 32],

        actual: [u8; 32],
    },

    ContentLengthMismatch(String),

    EarlyEof,

    ExtraBytes,

    TooLarge,

    FileCollision(String),

    Cancelled,

    Canceled,

    Timeout,

    Io(String),

    TerminalResultConsumed,

    AlreadyConsumed,
}

impl fmt::Display for DownloadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidRequest(v) => write!(f, "invalid download request: {v}"),

            Self::InvalidUrl(v) => write!(f, "invalid download URL: {v}"),

            Self::InvalidDirectory(v) => write!(f, "invalid download directory: {v}"),

            Self::InvalidPakName(v) => write!(f, "invalid pack name: {v}"),

            Self::HttpStatus(v) => write!(f, "HTTP status {v}"),

            Self::HttpHeader(v) => write!(f, "invalid HTTP header: {v}"),

            Self::SizeMismatch { expected, actual } => {
                write!(
                    f,
                    "download size mismatch: expected {expected}, got {actual}"
                )
            }

            Self::RangeMismatch(v) => write!(f, "invalid HTTP range: {v}"),

            Self::HashMismatch { expected, actual } => write!(
                f,
                "download hash mismatch: expected {}, got {}",
                format_hex(expected),
                format_hex(actual)
            ),

            Self::ContentLengthMismatch(v) => write!(f, "invalid Content-Length: {v}"),

            Self::EarlyEof => f.write_str("download ended before the declared body length"),

            Self::ExtraBytes => {
                f.write_str("HTTP response contained bytes after the declared body")
            }

            Self::TooLarge => f.write_str("pack size exceeds 256 MiB"),

            Self::FileCollision(v) => write!(f, "pack file collision: {v}"),

            Self::Cancelled | Self::Canceled => f.write_str("download cancelled"),

            Self::Timeout => f.write_str("download timed out"),

            Self::Io(v) => write!(f, "download I/O failure: {v}"),

            Self::TerminalResultConsumed | Self::AlreadyConsumed => {
                f.write_str("terminal download result was already consumed")
            }
        }
    }
}

impl Error for DownloadError {}

#[derive(Clone, Debug)]

struct ParsedUrl {
    host: String,

    port: u16,

    authority_header: String,

    base_path: String,
}

fn parse_url(url: &str) -> Result<ParsedUrl, DownloadError> {
    if url.is_empty()
        || url
            .as_bytes()
            .iter()
            .any(|b| b.is_ascii_control() || *b == b' ')
    {
        return Err(DownloadError::InvalidUrl(
            "controls or whitespace are not allowed".into(),
        ));
    }

    if !url.starts_with("http://") {
        return Err(DownloadError::InvalidUrl(
            "only http:// URLs are supported".into(),
        ));
    }

    let rest = &url[7..];

    if rest.contains('@') {
        return Err(DownloadError::InvalidUrl(
            "credentials are not allowed".into(),
        ));
    }

    if rest.contains('#') {
        return Err(DownloadError::InvalidUrl(
            "fragments are not allowed".into(),
        ));
    }

    if rest.contains('?') {
        return Err(DownloadError::InvalidUrl(
            "query strings are not allowed".into(),
        ));
    }

    let (authority, base) = rest.split_once('/').map_or((rest, ""), |(a, b)| (a, b));

    let mut base_path = if base.is_empty() {
        String::new()
    } else {
        format!("/{base}")
    };

    if authority.is_empty() {
        return Err(DownloadError::InvalidUrl("missing host".into()));
    }

    let (host, port) = if let Some(ip_tail) = authority.strip_prefix('[') {
        let close = ip_tail.find(']').ok_or(DownloadError::InvalidUrl(
            "invalid bracketed IPv6 authority".into(),
        ))?;

        let ip_text = &ip_tail[..close];

        if ip_text.parse::<std::net::Ipv6Addr>().is_err() {
            return Err(DownloadError::InvalidUrl("invalid IPv6 host".into()));
        }

        let tail = &ip_tail[close + 1..];

        let port = if tail.is_empty() {
            80
        } else if let Some(text) = tail.strip_prefix(':') {
            if text.is_empty() || !text.bytes().all(|b| b.is_ascii_digit()) {
                return Err(DownloadError::InvalidUrl("invalid port".into()));
            }

            text.parse::<u16>()
                .map_err(|_| DownloadError::InvalidUrl("invalid port".into()))?
        } else {
            return Err(DownloadError::InvalidUrl("invalid IPv6 authority".into()));
        };

        (ip_text.to_string(), port)
    } else if authority.contains(':') {
        let mut parts = authority.rsplitn(2, ':');

        let port_text = parts.next().unwrap_or_default();

        let host = parts.next().unwrap_or_default();

        if host.is_empty()
            || host.contains(':')
            || port_text.is_empty()
            || !port_text.bytes().all(|b| b.is_ascii_digit())
        {
            return Err(DownloadError::InvalidUrl("invalid host or port".into()));
        }

        let port = port_text
            .parse::<u16>()
            .map_err(|_| DownloadError::InvalidUrl("invalid port".into()))?;

        (host.to_string(), port)
    } else {
        (authority.to_string(), 80)
    };

    if port == 0 {
        return Err(DownloadError::InvalidUrl("port zero is not allowed".into()));
    }

    if base_path.contains('\r')
        || base_path.contains('\n')
        || base_path.contains('\\')
        || base_path
            .as_bytes()
            .iter()
            .any(|b| b.is_ascii_control() || b.is_ascii_whitespace())
    {
        return Err(DownloadError::InvalidUrl("unsafe base path".into()));
    }

    while base_path.ends_with('/') {
        base_path.pop();
    }

    for segment in base_path.split('/').skip(1) {
        if segment.is_empty() || segment == "." || segment == ".." {
            return Err(DownloadError::InvalidUrl(
                "unsafe base path components".into(),
            ));
        }

        if segment
            .bytes()
            .any(|b| !b.is_ascii_alphanumeric() && !matches!(b, b'.' | b'-' | b'_' | b'~'))
        {
            return Err(DownloadError::InvalidUrl(
                "unsafe base path characters".into(),
            ));
        }
    }

    let authority_header = if authority.starts_with('[') {
        if port == 80 {
            format!("[{host}]")
        } else {
            format!("[{host}]:{port}")
        }
    } else if port == 80 {
        host.clone()
    } else {
        format!("{}:{port}", host)
    };

    Ok(ParsedUrl {
        host,

        port,

        authority_header,

        base_path,
    })
}

fn validate_pak_name(name: &str) -> Result<(), DownloadError> {
    if name.is_empty()
        || name.len() > 255
        || !name.ends_with(".pk3")
        || name == ".pk3"
        || name.contains('/')
        || name.contains('\\')
        || name.contains(':')
        || name.contains("..")
        || name.as_bytes().iter().any(|b| {
            b.is_ascii_control() || !b.is_ascii_alphanumeric() && !matches!(b, b'.' | b'-' | b'_')
        })
    {
        return Err(DownloadError::InvalidPakName(format!(
            "unsafe pack name: {name}"
        )));
    }

    let stem = &name[..name.len() - 4];

    let upper = stem.to_ascii_uppercase();

    const RESERVED: [&str; 22] = [
        "CON", "PRN", "AUX", "NUL", "COM1", "COM2", "COM3", "COM4", "COM5", "COM6", "COM7", "COM8",
        "COM9", "LPT1", "LPT2", "LPT3", "LPT4", "LPT5", "LPT6", "LPT7", "LPT8", "LPT9",
    ];

    if stem.is_empty()
        || stem.starts_with('.')
        || stem.ends_with('.')
        || RESERVED.contains(&upper.as_str())
    {
        return Err(DownloadError::InvalidPakName(format!(
            "unsafe pack name: {name}"
        )));
    }

    Ok(())
}

fn validate_directory(directory: &Path) -> Result<PathBuf, DownloadError> {
    if directory.as_os_str().is_empty() {
        return Err(DownloadError::InvalidDirectory("directory is empty".into()));
    }

    fs::create_dir_all(directory).map_err(|e| {
        DownloadError::InvalidDirectory(format!("cannot create {}: {e}", directory.display()))
    })?;

    let canonical = fs::canonicalize(directory).map_err(|e| {
        DownloadError::InvalidDirectory(format!("cannot resolve {}: {e}", directory.display()))
    })?;

    if !canonical.is_dir() {
        return Err(DownloadError::InvalidDirectory(format!(
            "{} is not a directory",
            directory.display()
        )));
    }

    #[cfg(windows)]
    let canonical = {
        let text = canonical.to_string_lossy();

        if let Some(rest) = text.strip_prefix(r"\\?\UNC\") {
            PathBuf::from(format!(r"\\{}", rest))
        } else if let Some(rest) = text.strip_prefix(r"\\?\") {
            PathBuf::from(rest)
        } else {
            canonical
        }
    };

    Ok(canonical)
}

struct LifecycleState {
    terminal: Option<DownloadPoll>,

    consumed: bool,

    socket: Option<TcpStream>,
}

#[cfg(test)]
#[derive(Clone, Copy, Eq, PartialEq)]
enum CommitBarrierPhase {
    DuringDiscovery,
    BeforeGuard,
    WhileGuard,
}

#[cfg(test)]
struct CommitBarrier {
    phase: CommitBarrierPhase,
    reached: Mutex<bool>,
    reached_cv: std::sync::Condvar,
    release: Mutex<bool>,
    release_cv: std::sync::Condvar,
}

#[cfg(test)]
impl CommitBarrier {
    fn new(phase: CommitBarrierPhase) -> Self {
        Self {
            phase,
            reached: Mutex::new(false),
            reached_cv: std::sync::Condvar::new(),
            release: Mutex::new(false),
            release_cv: std::sync::Condvar::new(),
        }
    }

    fn pause(&self) {
        *self.reached.lock().unwrap_or_else(|p| p.into_inner()) = true;
        self.reached_cv.notify_all();

        let mut release = self.release.lock().unwrap_or_else(|p| p.into_inner());
        while !*release {
            release = self
                .release_cv
                .wait(release)
                .unwrap_or_else(|p| p.into_inner());
        }
    }

    fn wait_reached(&self) {
        let deadline = std::time::Instant::now() + Duration::from_secs(5);
        let mut reached = self.reached.lock().unwrap_or_else(|p| p.into_inner());
        while !*reached {
            let remaining = deadline
                .checked_duration_since(std::time::Instant::now())
                .unwrap_or_default();
            assert!(!remaining.is_zero(), "commit barrier was not reached");
            let (next, _) = self
                .reached_cv
                .wait_timeout(reached, remaining)
                .unwrap_or_else(|p| p.into_inner());
            reached = next;
        }
    }

    fn release(&self) {
        *self.release.lock().unwrap_or_else(|p| p.into_inner()) = true;
        self.release_cv.notify_all();
    }
}

struct CancelState {
    cancelled: AtomicBool,

    progress_done: AtomicU64,

    progress_total: AtomicU64,

    state: Mutex<LifecycleState>,

    #[cfg(test)]
    commit_barrier: Mutex<Option<Arc<CommitBarrier>>>,
}

impl CancelState {
    fn cancel(&self) {
        self.cancelled.store(true, Ordering::Release);

        let mut state = match self.state.try_lock() {
            Ok(state) => state,
            Err(TryLockError::WouldBlock) => return,
            Err(TryLockError::Poisoned(poisoned)) => poisoned.into_inner(),
        };

        if state.terminal.is_none() {
            state.terminal = Some(DownloadPoll::Failed(DownloadError::Canceled));
        }

        if let Some(stream) = state.socket.as_ref() {
            let _ = stream.shutdown(Shutdown::Both);
        }
    }

    fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
    }

    fn set_socket(&self, stream: TcpStream) {
        let mut state = self.state.lock().unwrap_or_else(|p| p.into_inner());

        if self.is_cancelled() {
            let _ = stream.shutdown(Shutdown::Both);
        } else {
            state.socket = Some(stream);
        }
    }

    fn finish_error(&self, error: DownloadError) {
        let mut state = self.state.lock().unwrap_or_else(|p| p.into_inner());

        if state.terminal.is_none() {
            let poll = if self.is_cancelled()
                || matches!(error, DownloadError::Cancelled | DownloadError::Canceled)
            {
                DownloadPoll::Failed(DownloadError::Canceled)
            } else {
                DownloadPoll::Failed(error)
            };
            state.terminal = Some(poll);
        }
    }

    fn complete_if_active(&self, path: PathBuf) -> Result<PathBuf, DownloadError> {
        let mut state = self.state.lock().unwrap_or_else(|p| p.into_inner());

        if self.is_cancelled() || state.terminal.is_some() {
            Err(DownloadError::Canceled)
        } else {
            state.terminal = Some(DownloadPoll::Complete(path.clone()));
            Ok(path)
        }
    }

    fn record_progress(&self, progress: DownloadProgress) {
        self.progress_done
            .store(progress.bytes_done, Ordering::Relaxed);
        self.progress_total
            .store(progress.bytes_total, Ordering::Relaxed);
    }

    fn atomic_progress(&self) -> DownloadProgress {
        DownloadProgress {
            bytes_done: self.progress_done.load(Ordering::Relaxed),
            bytes_total: self.progress_total.load(Ordering::Relaxed),
        }
    }

    #[cfg(test)]
    fn pause_commit(&self, phase: CommitBarrierPhase) {
        let barrier = self
            .commit_barrier
            .lock()
            .unwrap_or_else(|p| p.into_inner())
            .clone();
        if let Some(barrier) = barrier
            && barrier.phase == phase
        {
            barrier.pause();
        }
    }
}
/// Nonblocking background pack download worker.
pub struct PackDownloadWorker {
    cancel_state: Arc<CancelState>,

    progress: mpsc::Receiver<DownloadProgress>,

    cancel_fallback_consumed: bool,
}

impl PackDownloadWorker {
    pub fn start(request: DownloadRequest) -> Result<Self, DownloadError> {
        validate_pak_name(&request.pak.pak_name)?;

        if request.pak.size_bytes > MAX_DOWNLOAD_SIZE {
            return Err(DownloadError::TooLarge);
        }

        let url = parse_url(&request.base_url)?;

        let directory = validate_directory(&request.directory)?;

        let (progress_tx, progress_rx) = mpsc::channel();

        let cancel_state = Arc::new(CancelState {
            cancelled: AtomicBool::new(false),
            progress_done: AtomicU64::new(0),
            progress_total: AtomicU64::new(0),
            state: Mutex::new(LifecycleState {
                terminal: None,
                consumed: false,
                socket: None,
            }),

            #[cfg(test)]
            commit_barrier: Mutex::new(None),
        });

        let thread_cancel = Arc::clone(&cancel_state);

        thread::spawn(move || {
            let result = download_request(request, directory, url, &progress_tx, &thread_cancel);

            if let Err(error) = result {
                thread_cancel.finish_error(error);
            }
        });

        Ok(Self {
            cancel_state,
            progress: progress_rx,
            cancel_fallback_consumed: false,
        })
    }

    pub fn poll(&mut self) -> DownloadPoll {
        if self.cancel_fallback_consumed {
            return DownloadPoll::Failed(DownloadError::TerminalResultConsumed);
        }

        match self.cancel_state.state.try_lock() {
            Ok(mut state) => {
                if let Some(poll) = state.terminal.clone() {
                    if state.consumed {
                        return DownloadPoll::Failed(DownloadError::TerminalResultConsumed);
                    }

                    state.consumed = true;
                    return poll;
                }
                if self.cancel_state.is_cancelled() {
                    self.cancel_fallback_consumed = true;
                    return DownloadPoll::Failed(DownloadError::Canceled);
                }
            }
            Err(TryLockError::WouldBlock) => {
                if self.cancel_state.is_cancelled() {
                    self.cancel_fallback_consumed = true;
                    return DownloadPoll::Failed(DownloadError::Canceled);
                }
            }
            Err(TryLockError::Poisoned(poisoned)) => {
                let mut state = poisoned.into_inner();
                if let Some(poll) = state.terminal.clone() {
                    if state.consumed {
                        return DownloadPoll::Failed(DownloadError::TerminalResultConsumed);
                    }
                    state.consumed = true;
                    return poll;
                }
                if self.cancel_state.is_cancelled() {
                    self.cancel_fallback_consumed = true;
                    return DownloadPoll::Failed(DownloadError::Canceled);
                }
            }
        }

        let mut latest = None;
        while let Ok(progress) = self.progress.try_recv() {
            self.cancel_state.record_progress(progress);
            latest = Some(progress);
        }

        DownloadPoll::Pending(latest.unwrap_or_else(|| self.cancel_state.atomic_progress()))
    }
    pub fn cancel(&mut self) {
        self.cancel_state.cancel();
    }
}
impl Drop for PackDownloadWorker {
    fn drop(&mut self) {
        self.cancel();
    }
}

fn remove_part(path: &Path) -> Result<(), DownloadError> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            if metadata.is_file() || metadata.file_type().is_symlink() {
                fs::remove_file(path).map_err(|e| {
                    DownloadError::Io(format!("cannot remove {}: {e}", path.display()))
                })
            } else {
                Err(DownloadError::FileCollision(format!(
                    "occupied non-file path {}",
                    path.display()
                )))
            }
        }

        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(()),

        Err(e) => Err(DownloadError::Io(format!(
            "cannot inspect {}: {e}",
            path.display()
        ))),
    }
}

fn hash_file(path: &Path, cancel: &CancelState) -> Result<(u64, [u8; 32]), DownloadError> {
    if cancel.is_cancelled() {
        return Err(DownloadError::Canceled);
    }

    #[cfg(test)]
    cancel.pause_commit(CommitBarrierPhase::DuringDiscovery);

    let metadata = fs::symlink_metadata(path)
        .map_err(|e| DownloadError::Io(format!("cannot inspect {}: {e}", path.display())))?;

    if !metadata.is_file() || metadata.file_type().is_symlink() {
        return Err(DownloadError::FileCollision(format!(
            "occupied by non-regular path {}",
            path.display()
        )));
    }

    let mut file = File::open(path)
        .map_err(|e| DownloadError::Io(format!("cannot open {}: {e}", path.display())))?;
    let mut hasher = Sha256::new();
    let mut size = 0u64;
    let mut buffer = [0u8; 64 * 1024];

    loop {
        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }

        let count = file
            .read(&mut buffer)
            .map_err(|e| DownloadError::Io(format!("cannot hash {}: {e}", path.display())))?;
        if count == 0 {
            break;
        }
        size = size
            .checked_add(count as u64)
            .ok_or(DownloadError::TooLarge)?;
        hasher.update(&buffer[..count]);
    }

    Ok((size, hasher.finalize()))
}

fn collision_name(name: &str, digest: &[u8; 32], ordinal: usize) -> String {
    let stem = &name[..name.len() - 4];
    let hash = format_hex(digest);
    let suffix = if ordinal == 0 {
        format!("_{}", &hash[..8])
    } else {
        format!("_{}_{}", &hash[..8], ordinal)
    };
    let max_stem = 255usize.saturating_sub(suffix.len() + 4);
    let mut stem = stem.to_string();
    if stem.len() > max_stem {
        stem.truncate(max_stem);
    }
    while stem.ends_with('.') || stem.ends_with(' ') {
        stem.pop();
    }
    if stem.is_empty() {
        stem.push_str("pak");
    }
    format!("{stem}{suffix}.pk3")
}
#[derive(Clone, Debug)]
enum TargetCandidate {
    Existing(PathBuf),
    Vacant(PathBuf),
}

fn matching_pack(
    path: &Path,
    pak: &qf_protocol::PakDescriptor,
    cancel: &CancelState,
) -> Result<bool, DownloadError> {
    if cancel.is_cancelled() {
        return Err(DownloadError::Canceled);
    }

    let metadata = fs::symlink_metadata(path)
        .map_err(|e| DownloadError::Io(format!("cannot inspect {}: {e}", path.display())))?;
    if !metadata.is_file() || metadata.file_type().is_symlink() {
        return Ok(false);
    }

    let (size, digest) = match hash_file(path, cancel) {
        Ok(value) => value,
        Err(DownloadError::Canceled) => return Err(DownloadError::Canceled),
        Err(_) => return Ok(false),
    };
    Ok(size == pak.size_bytes && digest == pak.sha256)
}

fn choose_target(
    directory: &Path,
    pak: &qf_protocol::PakDescriptor,
    cancel: &CancelState,
) -> Result<TargetCandidate, DownloadError> {
    let base = directory.join(&pak.pak_name);
    if cancel.is_cancelled() {
        return Err(DownloadError::Canceled);
    }

    match fs::symlink_metadata(&base) {
        Ok(_) if matching_pack(&base, pak, cancel)? => {
            return Ok(TargetCandidate::Existing(base));
        }
        Ok(_) => {}
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            return Ok(TargetCandidate::Vacant(base));
        }
        Err(e) => {
            return Err(DownloadError::Io(format!(
                "cannot inspect {}: {e}",
                base.display()
            )));
        }
    }

    for ordinal in 0..=10000usize {
        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }
        let candidate = directory.join(collision_name(&pak.pak_name, &pak.sha256, ordinal));
        match fs::symlink_metadata(&candidate) {
            Ok(_) if matching_pack(&candidate, pak, cancel)? => {
                return Ok(TargetCandidate::Existing(candidate));
            }
            Ok(_) => {}
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => {
                return Err(DownloadError::Io(format!(
                    "cannot inspect {}: {e}",
                    candidate.display()
                )));
            }
        }
    }

    for ordinal in 0..=10000usize {
        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }
        let candidate = directory.join(collision_name(&pak.pak_name, &pak.sha256, ordinal));
        match fs::symlink_metadata(&candidate) {
            Ok(_) => continue,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                return Ok(TargetCandidate::Vacant(candidate));
            }
            Err(e) => {
                return Err(DownloadError::Io(format!(
                    "cannot inspect {}: {e}",
                    candidate.display()
                )));
            }
        }
    }

    Err(DownloadError::FileCollision(
        "could not find a safe collision suffix".into(),
    ))
}
fn hash_part_prefix(
    path: &Path,
    expected_size: u64,
    cancel: &CancelState,
) -> Result<(u64, Sha256), DownloadError> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            if !metadata.is_file() || metadata.file_type().is_symlink() {
                remove_part(path)?;

                return Err(DownloadError::FileCollision(format!(
                    "unsafe symlink or special file {}",
                    path.display()
                )));
            }

            let mut file = File::open(path)
                .map_err(|e| DownloadError::Io(format!("cannot open {}: {e}", path.display())))?;

            let mut hasher = Sha256::new();

            let mut size = 0u64;

            let mut buffer = [0u8; 64 * 1024];

            loop {
                if cancel.is_cancelled() {
                    return Err(DownloadError::Canceled);
                }

                let count = file.read(&mut buffer).map_err(|e| {
                    DownloadError::Io(format!("cannot read {}: {e}", path.display()))
                })?;

                if count == 0 {
                    break;
                }

                size = size
                    .checked_add(count as u64)
                    .ok_or(DownloadError::TooLarge)?;

                if size > expected_size {
                    remove_part(path)?;

                    return Ok((0, Sha256::new()));
                }

                hasher.update(&buffer[..count]);
            }

            Ok((size, hasher))
        }

        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok((0, Sha256::new())),

        Err(e) => Err(DownloadError::Io(format!(
            "cannot inspect {}: {e}",
            path.display()
        ))),
    }
}

fn publish_no_clobber(
    cancel: &CancelState,
    directory: &Path,
    pak: &qf_protocol::PakDescriptor,
    part: &Path,
) -> Result<Option<PathBuf>, DownloadError> {
    let mut candidate = choose_target(directory, pak, cancel)?;

    #[cfg(test)]
    cancel.pause_commit(CommitBarrierPhase::BeforeGuard);

    loop {
        let target = match candidate {
            TargetCandidate::Existing(path) => {
                let completed = cancel.complete_if_active(path.clone());
                if completed.is_err() {
                    return Ok(None);
                }
                let _ = fs::remove_file(part);
                return Ok(Some(path));
            }
            TargetCandidate::Vacant(path) => path,
        };

        let mut state = cancel.state.lock().unwrap_or_else(|p| p.into_inner());
        if cancel.is_cancelled() || state.terminal.is_some() {
            return Ok(None);
        }

        #[cfg(test)]
        cancel.pause_commit(CommitBarrierPhase::WhileGuard);

        match fs::hard_link(part, &target) {
            Ok(()) => {
                state.terminal = Some(DownloadPoll::Complete(target.clone()));
                drop(state);
                let _ = fs::remove_file(part);
                return Ok(Some(target));
            }
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {
                drop(state);
                candidate = choose_target(directory, pak, cancel)?;
            }
            Err(e) => {
                return Err(DownloadError::Io(format!(
                    "cannot atomically publish {}: {e}",
                    target.display()
                )));
            }
        }
    }
}
fn read_headers(
    stream: &mut TcpStream,

    cancel: &CancelState,
) -> Result<(u16, Vec<(String, String)>), DownloadError> {
    let mut bytes = Vec::new();

    let mut byte = [0u8; 1];

    loop {
        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }

        if bytes.len() >= HEADER_LIMIT {
            return Err(DownloadError::HttpHeader(
                "header block exceeds 64 KiB".into(),
            ));
        }

        let count = stream.read(&mut byte).map_err(|e| {
            if cancel.is_cancelled() {
                DownloadError::Canceled
            } else if matches!(
                e.kind(),
                std::io::ErrorKind::TimedOut | std::io::ErrorKind::WouldBlock
            ) {
                DownloadError::Timeout
            } else {
                DownloadError::Io(format!("HTTP header read failed: {e}"))
            }
        })?;

        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }

        if count == 0 {
            return Err(DownloadError::EarlyEof);
        }

        bytes.push(byte[0]);

        if bytes.len() >= 4 && bytes[bytes.len() - 4..] == *b"\r\n\r\n" {
            break;
        }
    }

    let text = String::from_utf8(bytes)
        .map_err(|_| DownloadError::HttpHeader("response headers are not UTF-8".into()))?;

    let mut lines = text.split("\r\n");

    let status_line = lines.next().unwrap_or_default();

    let mut parts = status_line.split_whitespace();

    let http = parts.next().unwrap_or_default();

    let status_text = parts.next().unwrap_or_default();

    if (http != "HTTP/1.0" && http != "HTTP/1.1")
        || status_text.len() != 3
        || !status_text.bytes().all(|b| b.is_ascii_digit())
    {
        return Err(DownloadError::HttpHeader(format!(
            "malformed status line: {status_line}"
        )));
    }

    let status = status_text
        .parse::<u16>()
        .map_err(|_| DownloadError::HttpHeader(format!("malformed status: {status_text}")))?;

    let mut headers = Vec::new();

    for line in lines {
        if line.is_empty() {
            continue;
        }

        let (name, value) = line
            .split_once(':')
            .ok_or_else(|| DownloadError::HttpHeader(format!("malformed header line: {line}")))?;

        if name.is_empty()
            || name
                .as_bytes()
                .iter()
                .any(|b| !b.is_ascii() || matches!(b, b' ' | b':' | b'\t'))
        {
            return Err(DownloadError::HttpHeader("invalid header name".into()));
        }

        headers.push((name.to_ascii_lowercase(), value.trim().to_string()));
    }

    Ok((status, headers))
}

fn header_values<'a>(headers: &'a [(String, String)], name: &str) -> Vec<&'a str> {
    headers
        .iter()
        .filter(|(key, _)| key == name)
        .map(|(_, value)| value.as_str())
        .collect()
}

fn parse_content_length(headers: &[(String, String)]) -> Result<u64, DownloadError> {
    let values = header_values(headers, "content-length");

    if values.len() != 1 {
        if values.is_empty() {
            return Err(DownloadError::HttpHeader("missing Content-Length".into()));
        }

        return Err(DownloadError::ContentLengthMismatch(
            "duplicate or ambiguous Content-Length".into(),
        ));
    }

    let text = values[0];

    if text.is_empty() || !text.bytes().all(|b| b.is_ascii_digit()) {
        return Err(DownloadError::ContentLengthMismatch(text.into()));
    }

    text.parse::<u64>()
        .map_err(|_| DownloadError::ContentLengthMismatch(text.into()))
}

fn parse_content_range(
    headers: &[(String, String)],

    prefix: u64,

    total: u64,
) -> Result<(), DownloadError> {
    let values = header_values(headers, "content-range");

    if values.len() != 1 {
        return Err(DownloadError::RangeMismatch(
            "missing or duplicate Content-Range".into(),
        ));
    }

    let text = values[0];

    let rest = text
        .strip_prefix("bytes ")
        .ok_or_else(|| DownloadError::RangeMismatch("only byte ranges are accepted".into()))?;

    let (range, range_total) = rest
        .split_once('/')
        .ok_or_else(|| DownloadError::RangeMismatch("malformed Content-Range".into()))?;

    let (start, end) = range
        .split_once('-')
        .ok_or_else(|| DownloadError::RangeMismatch("malformed byte range".into()))?;

    if [start, end, range_total]
        .iter()
        .any(|v| v.is_empty() || !v.bytes().all(|b| b.is_ascii_digit()))
    {
        return Err(DownloadError::RangeMismatch(
            "malformed numeric range".into(),
        ));
    }

    let start = start
        .parse::<u64>()
        .map_err(|_| DownloadError::RangeMismatch("invalid start".into()))?;

    let end = end
        .parse::<u64>()
        .map_err(|_| DownloadError::RangeMismatch("invalid end".into()))?;

    let range_total = range_total
        .parse::<u64>()
        .map_err(|_| DownloadError::RangeMismatch("invalid total".into()))?;

    if start != prefix || end != total.saturating_sub(1) || range_total != total || end < start {
        return Err(DownloadError::RangeMismatch(format!(
            "expected bytes {prefix}-{} / {total}",
            total.saturating_sub(1)
        )));
    }

    Ok(())
}

fn connect(url: &ParsedUrl, cancel: &CancelState) -> Result<TcpStream, DownloadError> {
    let addresses = (url.host.as_str(), url.port)
        .to_socket_addrs()
        .map_err(|e| DownloadError::Io(format!("DNS resolution failed for {}: {e}", url.host)))?;

    let mut last = None;

    for address in addresses {
        match TcpStream::connect_timeout(&address, NETWORK_TIMEOUT) {
            Ok(stream) => {
                stream
                    .set_read_timeout(Some(NETWORK_TIMEOUT))
                    .map_err(|e| DownloadError::Io(format!("cannot set read timeout: {e}")))?;

                stream
                    .set_write_timeout(Some(NETWORK_TIMEOUT))
                    .map_err(|e| DownloadError::Io(format!("cannot set write timeout: {e}")))?;

                cancel.set_socket(
                    stream
                        .try_clone()
                        .map_err(|e| DownloadError::Io(format!("cannot clone socket: {e}")))?,
                );

                if cancel.is_cancelled() {
                    let _ = stream.shutdown(Shutdown::Both);
                    return Err(DownloadError::Canceled);
                }

                return Ok(stream);
            }

            Err(e) => last = Some(e),
        }
    }

    Err(DownloadError::Io(format!(
        "cannot connect to {}:{}: {}",
        url.host,
        url.port,
        last.map_or_else(|| "no addresses".into(), |e| e.to_string())
    )))
}

fn send_request(
    stream: &mut TcpStream,

    url: &ParsedUrl,

    pak: &qf_protocol::PakDescriptor,

    client_id: qf_protocol::ClientId,

    token: qf_protocol::SessionToken,

    prefix: u64,

    cancel: &CancelState,
) -> Result<(), DownloadError> {
    let digest = format_hex(&pak.sha256);

    let mut text = format!(
        "GET {}/files/{digest}.pk3 HTTP/1.1\r\nHost: {}\r\nConnection: close\r\nX-QF-Session: {}:{}\r\n",
        url.base_path,
        url.authority_header,
        client_id.get(),
        token.get()
    );

    if prefix > 0 {
        text.push_str(&format!(
            "Range: bytes={prefix}-{}\r\n",
            pak.size_bytes.saturating_sub(1)
        ));
    }

    text.push_str("\r\n");

    if cancel.is_cancelled() {
        return Err(DownloadError::Canceled);
    }

    stream.write_all(text.as_bytes()).map_err(|e| {
        if cancel.is_cancelled() {
            DownloadError::Canceled
        } else if matches!(
            e.kind(),
            std::io::ErrorKind::TimedOut | std::io::ErrorKind::WouldBlock
        ) {
            DownloadError::Timeout
        } else {
            DownloadError::Io(format!("cannot send HTTP request: {e}"))
        }
    })
}

fn ensure_no_extra_bytes(
    stream: &mut TcpStream,

    cancel: &CancelState,
) -> Result<(), DownloadError> {
    if cancel.is_cancelled() {
        return Err(DownloadError::Canceled);
    }

    let mut extra = [0u8; 1];

    stream
        .set_read_timeout(Some(Duration::from_millis(50)))
        .ok();

    match stream.read(&mut extra) {
        Ok(0) => {
            if cancel.is_cancelled() {
                Err(DownloadError::Canceled)
            } else {
                Ok(())
            }
        }

        Ok(_) => {
            if cancel.is_cancelled() {
                Err(DownloadError::Canceled)
            } else {
                Err(DownloadError::ExtraBytes)
            }
        }

        Err(_e) if cancel.is_cancelled() => Err(DownloadError::Canceled),

        Err(e)
            if matches!(
                e.kind(),
                std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
            ) =>
        {
            Ok(())
        }

        Err(e) => Err(DownloadError::Io(format!("cannot check HTTP EOF: {e}"))),
    }
}

fn report_progress(
    cancel: &CancelState,
    progress_tx: &mpsc::Sender<DownloadProgress>,
    progress: DownloadProgress,
) {
    cancel.record_progress(progress);
    progress_tx.send(progress).ok();
}
fn stream_body(
    stream: &mut TcpStream,

    file: &mut File,

    cancel: &CancelState,

    progress_tx: &mpsc::Sender<DownloadProgress>,

    mut hasher: Sha256,

    initial_done: u64,

    total: u64,
) -> Result<Sha256, DownloadError> {
    let mut remaining = total
        .checked_sub(initial_done)
        .ok_or(DownloadError::SizeMismatch {
            expected: total,

            actual: initial_done,
        })?;

    let mut done = initial_done;

    report_progress(
        cancel,
        progress_tx,
        DownloadProgress {
            bytes_done: done,
            bytes_total: total,
        },
    );

    let mut buffer = [0u8; 64 * 1024];

    while remaining > 0 {
        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }

        let take = remaining.min(buffer.len() as u64) as usize;

        let count = match stream.read(&mut buffer[..take]) {
            Ok(0) => return Err(DownloadError::EarlyEof),

            Ok(count) => count,

            Err(_e) if cancel.is_cancelled() => return Err(DownloadError::Canceled),

            Err(e)
                if matches!(
                    e.kind(),
                    std::io::ErrorKind::TimedOut | std::io::ErrorKind::WouldBlock
                ) =>
            {
                return Err(DownloadError::Timeout);
            }

            Err(e) => return Err(DownloadError::Io(format!("HTTP body read failed: {e}"))),
        };

        if cancel.is_cancelled() {
            return Err(DownloadError::Canceled);
        }

        file.write_all(&buffer[..count])
            .map_err(|e| DownloadError::Io(format!("cannot write .part: {e}")))?;

        file.flush().ok();

        hasher.update(&buffer[..count]);

        remaining -= count as u64;

        done += count as u64;

        report_progress(
            cancel,
            progress_tx,
            DownloadProgress {
                bytes_done: done,
                bytes_total: total,
            },
        );
    }

    Ok(hasher)
}

fn download_request(
    request: DownloadRequest,

    directory: PathBuf,

    url: ParsedUrl,

    progress_tx: &mpsc::Sender<DownloadProgress>,

    cancel: &CancelState,
) -> Result<PathBuf, DownloadError> {
    let target = match choose_target(&directory, &request.pak, cancel)? {
        TargetCandidate::Existing(path) => {
            report_progress(
                cancel,
                progress_tx,
                DownloadProgress {
                    bytes_done: request.pak.size_bytes,
                    bytes_total: request.pak.size_bytes,
                },
            );

            return cancel.complete_if_active(path);
        }
        TargetCandidate::Vacant(path) => path,
    };
    let file_name = target
        .file_name()
        .and_then(|name| name.to_str())
        .unwrap_or(&request.pak.pak_name);

    let part = directory.join(format!("{file_name}.part"));

    let (mut prefix, mut prefix_hasher) = hash_part_prefix(&part, request.pak.size_bytes, cancel)?;

    if prefix == request.pak.size_bytes {
        if let Ok((size, digest)) = hash_file(&part, cancel)
            && size == request.pak.size_bytes
            && digest == request.pak.sha256
        {
            return publish_no_clobber(cancel, &directory, &request.pak, &part)?
                .ok_or(DownloadError::Canceled);
        }

        remove_part(&part)?;

        prefix = 0;

        prefix_hasher = Sha256::new();
    }

    report_progress(
        cancel,
        progress_tx,
        DownloadProgress {
            bytes_done: prefix,
            bytes_total: request.pak.size_bytes,
        },
    );

    let mut stream = connect(&url, cancel)?;

    send_request(
        &mut stream,
        &url,
        &request.pak,
        request.client_id,
        request.token,
        prefix,
        cancel,
    )?;

    let (status, headers) = read_headers(&mut stream, cancel)?;

    if status != 200 && status != 206 {
        return Err(DownloadError::HttpStatus(status));
    }

    if !header_values(&headers, "transfer-encoding").is_empty() {
        let _ = remove_part(&part);

        return Err(DownloadError::HttpHeader(
            "transfer encoding is not allowed".into(),
        ));
    }

    let content_length = match parse_content_length(&headers) {
        Ok(v) => v,

        Err(e) => {
            let _ = remove_part(&part);

            return Err(e);
        }
    };

    let initial_done = if status == 206 {
        if prefix == 0 {
            remove_part(&part)?;

            return Err(DownloadError::RangeMismatch(
                "206 returned without a valid resumed range".into(),
            ));
        }

        parse_content_range(&headers, prefix, request.pak.size_bytes)?;

        let end = request.pak.size_bytes.saturating_sub(1);

        let body_len = end
            .checked_sub(prefix)
            .and_then(|n| n.checked_add(1))
            .ok_or_else(|| DownloadError::RangeMismatch("invalid range length".into()))?;

        if content_length != body_len {
            remove_part(&part)?;

            return Err(DownloadError::SizeMismatch {
                expected: body_len,

                actual: content_length,
            });
        }

        prefix
    } else {
        if content_length != request.pak.size_bytes {
            remove_part(&part)?;

            return Err(DownloadError::SizeMismatch {
                expected: request.pak.size_bytes,

                actual: content_length,
            });
        }

        0
    };

    let mut part_file = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(status == 200)
        .append(status == 206)
        .open(&part)
        .map_err(|e| DownloadError::Io(format!("cannot open {}: {e}", part.display())))?;

    let hasher = if status == 206 {
        prefix_hasher
    } else {
        Sha256::new()
    };

    let hasher = stream_body(
        &mut stream,
        &mut part_file,
        cancel,
        progress_tx,
        hasher,
        initial_done,
        request.pak.size_bytes,
    )?;

    drop(part_file);

    if let Err(e) = ensure_no_extra_bytes(&mut stream, cancel) {
        let _ = remove_part(&part);

        return Err(e);
    }

    let (actual_size, actual_digest) = hash_file(&part, cancel)?;

    if actual_size != request.pak.size_bytes {
        remove_part(&part)?;

        return Err(DownloadError::SizeMismatch {
            expected: request.pak.size_bytes,

            actual: actual_size,
        });
    }

    let streamed_digest = hasher.finalize();

    if streamed_digest != actual_digest {
        remove_part(&part)?;

        return Err(DownloadError::HashMismatch {
            expected: request.pak.sha256,

            actual: actual_digest,
        });
    }

    if actual_digest != request.pak.sha256 {
        remove_part(&part)?;

        return Err(DownloadError::HashMismatch {
            expected: request.pak.sha256,

            actual: actual_digest,
        });
    }

    publish_no_clobber(cancel, &directory, &request.pak, &part)?.ok_or(DownloadError::Canceled)
}

#[cfg(test)]
mod tests {

    use super::*;

    use qf_content::sha256::sha256_bytes;

    use std::io::{Read, Write};

    use std::net::{TcpListener, TcpStream};

    use std::sync::atomic::{AtomicU64, Ordering};

    static TEST_ID: AtomicU64 = AtomicU64::new(0);

    fn scratch(name: &str) -> PathBuf {
        let id = TEST_ID.fetch_add(1, Ordering::Relaxed);

        let dir = PathBuf::from(r"C:\Users\Leo\.copilot\repos\qfusion-wt\targets\slot-2")
            .join("qf-client-download-tests")
            .join(format!("{name}-{}", id));

        let _ = fs::remove_dir_all(&dir);

        fs::create_dir_all(&dir).unwrap();

        dir
    }

    fn pak(name: &str, bytes: &[u8]) -> qf_protocol::PakDescriptor {
        qf_protocol::PakDescriptor {
            pak_name: name.to_string(),

            size_bytes: bytes.len() as u64,

            sha256: sha256_bytes(bytes),

            required: true,
        }
    }

    fn request(
        directory: &Path,

        base_url: String,

        pak: qf_protocol::PakDescriptor,
    ) -> DownloadRequest {
        DownloadRequest {
            request_id: 1,

            base_url,

            pak,

            client_id: qf_protocol::ClientId(std::num::NonZeroU32::new(123).unwrap()),

            token: qf_protocol::SessionToken(std::num::NonZeroU32::new(456).unwrap()),

            directory: directory.to_path_buf(),
        }
    }

    fn read_request(stream: &mut TcpStream) -> (String, Vec<u8>) {
        stream
            .set_read_timeout(Some(Duration::from_secs(2)))
            .unwrap();

        let mut bytes = Vec::new();

        let mut buf = [0u8; 1024];

        loop {
            let count = stream.read(&mut buf).unwrap();

            if count == 0 {
                break;
            }

            bytes.extend_from_slice(&buf[..count]);

            if bytes.windows(4).any(|w| w == b"\r\n\r\n") {
                break;
            }
        }

        (String::from_utf8(bytes.clone()).unwrap(), bytes)
    }

    fn poll_complete(worker: &mut PackDownloadWorker) -> DownloadPoll {
        let deadline = std::time::Instant::now() + Duration::from_secs(5);

        loop {
            let poll = worker.poll();

            if !matches!(poll, DownloadPoll::Pending(_)) {
                return poll;
            }

            if std::time::Instant::now() >= deadline {
                panic!("worker did not terminate within 5 seconds");
            }

            thread::sleep(Duration::from_millis(5));
        }
    }

    fn start_fixture(
        response: impl FnOnce(&mut TcpStream, String) + Send + 'static,
    ) -> (String, std::thread::JoinHandle<()>) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();

        let address = listener.local_addr().unwrap();

        let handle = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();

            let (request_text, _) = read_request(&mut stream);

            response(&mut stream, request_text);
        });

        (format!("http://127.0.0.1:{}/base", address.port()), handle)
    }

    #[test]

    fn loopback_200_and_session_header() {
        let dir = scratch("full200");

        let body = b"abc123";

        let pak = pak("base.pk3", body);

        let (url, server) = start_fixture(|stream, request_text| {
            assert!(request_text.contains("GET /base/files/"));

            assert!(request_text.contains("X-QF-Session: 123:456\r\n"));

            let response = format!(
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                body.len()
            );

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(body).unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        match poll_complete(&mut worker) {
            DownloadPoll::Complete(path) => assert_eq!(fs::read(path).unwrap(), body),

            other => panic!("unexpected poll: {other:?}"),
        }

        server.join().unwrap();
    }

    #[test]

    fn loopback_206_resume_and_range() {
        let dir = scratch("resume206");

        let body = b"abcdef";

        let pak = pak("base.pk3", body);

        fs::write(dir.join("base.pk3.part"), b"abc").unwrap();

        let (url, server) = start_fixture(|stream, request_text| {
            assert!(request_text.contains("Range: bytes=3-5\r\n"));

            let response = "HTTP/1.1 206 Partial Content\r\nContent-Length: 3\r\nContent-Range: bytes 3-5/6\r\nConnection: close\r\n\r\n";

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(b"def").unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        match poll_complete(&mut worker) {
            DownloadPoll::Complete(path) => assert_eq!(fs::read(path).unwrap(), body),

            other => panic!("unexpected poll: {other:?}"),
        }

        server.join().unwrap();
    }

    #[test]

    fn server_200_after_range_falls_back() {
        let dir = scratch("fallback200");

        let body = b"abcdef";

        let pak = pak("base.pk3", body);

        fs::write(dir.join("base.pk3.part"), b"abc").unwrap();

        let (url, server) = start_fixture(|stream, request_text| {
            assert!(request_text.contains("Range: bytes=3-5\r\n"));

            let response = format!(
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                body.len()
            );

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(body).unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        match poll_complete(&mut worker) {
            DownloadPoll::Complete(path) => assert_eq!(fs::read(path).unwrap(), body),

            other => panic!("unexpected poll: {other:?}"),
        }

        server.join().unwrap();
    }

    #[test]

    fn wrong_hash_deletes_part() {
        let dir = scratch("wronghash");

        let body = b"abcdef";

        let pak = pak("base.pk3", body);

        let (url, server) = start_fixture(|stream, _| {
            let response = "HTTP/1.1 200 OK\r\nContent-Length: 6\r\nConnection: close\r\n\r\n";

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(b"XXXXXX").unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        match poll_complete(&mut worker) {
            DownloadPoll::Failed(DownloadError::HashMismatch { .. }) => {}

            other => panic!("unexpected poll: {other:?}"),
        }

        assert!(!dir.join("base.pk3.part").exists());

        server.join().unwrap();
    }

    #[test]

    fn wrong_size_deletes_part() {
        let dir = scratch("wrongsize");

        let body = b"abcdef";

        let pak = pak("base.pk3", body);

        let (url, server) = start_fixture(|stream, _| {
            let response = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\n";

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(b"XXXXX").unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        assert!(matches!(
            poll_complete(&mut worker),
            DownloadPoll::Failed(DownloadError::SizeMismatch { .. })
        ));

        assert!(!dir.join("base.pk3.part").exists());

        server.join().unwrap();
    }

    #[test]

    fn http_statuses_are_reported() {
        for status in [401, 403, 404] {
            let dir = scratch(&format!("status{status}"));

            let pak = pak("base.pk3", b"abc");

            let (url, server) = start_fixture(move |stream, _| {
                let response = format!(
                    "HTTP/1.1 {status} Status\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                );

                stream.write_all(response.as_bytes()).unwrap();
            });

            let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

            assert!(
                matches!(poll_complete(&mut worker), DownloadPoll::Failed(DownloadError::HttpStatus(code)) if code == status as u16)
            );

            server.join().unwrap();
        }
    }

    #[test]

    fn invalid_urls_and_names_are_rejected_before_io() {
        let dir = scratch("invalid");

        let cases = [
            "https://127.0.0.1/base",
            "http://user@127.0.0.1/base",
            "http://127.0.0.1/base?x=1",
            "http://127.0.0.1/base#frag",
            "http://127.0.0.1/../escape",
        ];

        for url in cases {
            let pak = pak("base.pk3", b"abc");

            let req = request(&dir, url.to_string(), pak);

            assert!(PackDownloadWorker::start(req).is_err());
        }

        let pak = pak("../escape.pk3", b"abc");

        let req = request(&dir, "http://127.0.0.1/base".into(), pak);

        assert!(PackDownloadWorker::start(req).is_err());
    }

    #[test]

    fn collision_uses_hash_suffix_and_reuses_identical() {
        let dir = scratch("collision");

        let body = b"abc";

        let pak = pak("base.pk3", body);

        fs::write(dir.join("base.pk3"), b"other").unwrap();

        let (url, server) = start_fixture(|stream, _| {
            let response = "HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\n";

            stream.write_all(response.as_bytes()).unwrap();

            stream.write_all(b"abc").unwrap();
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak.clone())).unwrap();

        let path = match poll_complete(&mut worker) {
            DownloadPoll::Complete(path) => path,

            other => panic!("unexpected poll: {other:?}"),
        };

        assert_ne!(path, dir.join("base.pk3"));

        assert_eq!(fs::read(path).unwrap(), body);

        server.join().unwrap();

        let identical_dir = scratch("identical");

        fs::write(identical_dir.join("base.pk3"), body).unwrap();

        let mut worker =
            PackDownloadWorker::start(request(&identical_dir, "http://127.0.0.1:1".into(), pak))
                .unwrap();

        match poll_complete(&mut worker) {
            DownloadPoll::Complete(path) => assert_eq!(path, identical_dir.join("base.pk3")),

            other => panic!("unexpected poll: {other:?}"),
        }
    }

    #[test]
    fn candidate_hash_pause_keeps_poll_cancel_and_udp_pump_nonblocking() {
        use std::net::UdpSocket;

        let dir = scratch("discovery-pause");
        let body = b"abc";
        let pak = pak("base.pk3", body);
        fs::write(dir.join("base.pk3"), b"different").unwrap();
        fs::write(dir.join("base.pk3.part"), body).unwrap();

        let barrier = Arc::new(CommitBarrier::new(CommitBarrierPhase::DuringDiscovery));
        let cancel = Arc::new(CancelState {
            cancelled: AtomicBool::new(false),
            progress_done: AtomicU64::new(0),
            progress_total: AtomicU64::new(0),
            state: Mutex::new(LifecycleState {
                terminal: None,
                consumed: false,
                socket: None,
            }),
            commit_barrier: Mutex::new(Some(Arc::clone(&barrier))),
        });
        let (_progress_tx, progress) = mpsc::channel();
        let mut worker = PackDownloadWorker {
            cancel_state: Arc::clone(&cancel),
            progress,
            cancel_fallback_consumed: false,
        };

        let publisher_cancel = Arc::clone(&cancel);
        let publisher_dir = dir.clone();
        let publisher_pak = pak.clone();
        let publisher = thread::spawn(move || {
            publish_no_clobber(
                &publisher_cancel,
                &publisher_dir,
                &publisher_pak,
                &publisher_dir.join("base.pk3.part"),
            )
        });

        barrier.wait_reached();
        let start = std::time::Instant::now();
        assert!(matches!(worker.poll(), DownloadPoll::Pending(_)));
        worker.cancel();

        let receiver = UdpSocket::bind("127.0.0.1:0").unwrap();
        receiver
            .set_read_timeout(Some(Duration::from_millis(100)))
            .unwrap();
        let sender = UdpSocket::bind("127.0.0.1:0").unwrap();
        sender
            .send_to(b"tick", receiver.local_addr().unwrap())
            .unwrap();
        let mut byte = [0_u8; 4];
        assert_eq!(receiver.recv(&mut byte).unwrap(), 4);
        assert!(start.elapsed() < Duration::from_millis(100));

        barrier.release();
        assert!(matches!(
            publisher.join().unwrap(),
            Err(DownloadError::Canceled)
        ));
        assert_eq!(fs::read(dir.join("base.pk3.part")).unwrap(), body);
        assert!(matches!(
            worker.poll(),
            DownloadPoll::Failed(DownloadError::Canceled)
        ));
    }
    #[test]
    fn cancel_wins_before_commit_and_preserves_partial() {
        let dir = scratch("cancel-before-commit");
        let body = b"abc";
        let pak = pak("base.pk3", body);
        fs::write(dir.join("base.pk3.part"), body).unwrap();

        let barrier = Arc::new(CommitBarrier::new(CommitBarrierPhase::BeforeGuard));
        let cancel = Arc::new(CancelState {
            cancelled: AtomicBool::new(false),
            progress_done: AtomicU64::new(0),
            progress_total: AtomicU64::new(0),
            state: Mutex::new(LifecycleState {
                terminal: None,
                consumed: false,
                socket: None,
            }),
            commit_barrier: Mutex::new(Some(Arc::clone(&barrier))),
        });

        let publisher_cancel = Arc::clone(&cancel);
        let publisher_dir = dir.clone();
        let publisher_pak = pak.clone();
        let publisher = thread::spawn(move || {
            publish_no_clobber(
                &publisher_cancel,
                &publisher_dir,
                &publisher_pak,
                &publisher_dir.join("base.pk3.part"),
            )
        });

        barrier.wait_reached();
        cancel.cancel();
        barrier.release();

        assert!(matches!(publisher.join().unwrap(), Ok(None)));
        assert!(!dir.join("base.pk3").exists());
        assert_eq!(fs::read(dir.join("base.pk3.part")).unwrap(), body);

        let state = cancel.state.lock().unwrap_or_else(|p| p.into_inner());
        assert!(matches!(
            state.terminal.clone(),
            Some(DownloadPoll::Failed(DownloadError::Canceled))
        ));
    }

    #[test]
    fn commit_wins_when_commit_acquires_guard_first() {
        let dir = scratch("commit-before-cancel");
        let body = b"abc";
        let pak = pak("base.pk3", body);
        fs::write(dir.join("base.pk3.part"), body).unwrap();

        let barrier = Arc::new(CommitBarrier::new(CommitBarrierPhase::WhileGuard));
        let cancel = Arc::new(CancelState {
            cancelled: AtomicBool::new(false),
            progress_done: AtomicU64::new(0),
            progress_total: AtomicU64::new(0),
            state: Mutex::new(LifecycleState {
                terminal: None,
                consumed: false,
                socket: None,
            }),
            commit_barrier: Mutex::new(Some(Arc::clone(&barrier))),
        });

        let publisher_cancel = Arc::clone(&cancel);
        let publisher_dir = dir.clone();
        let publisher_pak = pak.clone();
        let publisher = thread::spawn(move || {
            publish_no_clobber(
                &publisher_cancel,
                &publisher_dir,
                &publisher_pak,
                &publisher_dir.join("base.pk3.part"),
            )
        });

        barrier.wait_reached();

        let (_progress_tx, progress) = mpsc::channel();
        let mut worker = PackDownloadWorker {
            cancel_state: Arc::clone(&cancel),
            progress,
            cancel_fallback_consumed: false,
        };
        let poll_start = std::time::Instant::now();
        assert!(matches!(worker.poll(), DownloadPoll::Pending(_)));
        assert!(poll_start.elapsed() < Duration::from_millis(100));

        let cancel_thread_state = Arc::clone(&cancel);
        let (cancel_done_tx, cancel_done_rx) = std::sync::mpsc::channel();
        let cancel_thread = thread::spawn(move || {
            cancel_thread_state.cancel();
            cancel_done_tx.send(()).unwrap();
        });

        cancel_done_rx
            .recv_timeout(Duration::from_millis(100))
            .expect("cancel blocked behind the commit guard");
        assert!(cancel.is_cancelled());

        barrier.release();

        cancel_thread.join().unwrap();

        let published = publisher.join().unwrap().unwrap().unwrap();
        assert_eq!(published, dir.join("base.pk3"));
        assert_eq!(fs::read(published).unwrap(), body);

        let state = cancel.state.lock().unwrap_or_else(|p| p.into_inner());
        assert!(matches!(
            state.terminal.clone(),
            Some(DownloadPoll::Complete(ref path)) if path == &dir.join("base.pk3")
        ));
    }
    #[test]

    fn cancel_stalled_response_is_bounded_and_never_publishes() {
        let dir = scratch("cancel");

        let body = b"abc";

        let pak = pak("base.pk3", body);

        let (response_started_tx, response_started_rx) = mpsc::channel();
        let (url, server) = start_fixture(move |stream, _| {
            let response = "HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\n";

            stream.write_all(response.as_bytes()).unwrap();
            response_started_tx.send(()).unwrap();
            thread::sleep(Duration::from_millis(300));
        });

        let mut worker = PackDownloadWorker::start(request(&dir, url, pak)).unwrap();

        let deadline = std::time::Instant::now() + Duration::from_secs(2);

        while !matches!(worker.poll(), DownloadPoll::Pending(_)) {
            if std::time::Instant::now() >= deadline {
                panic!("unexpected early terminal state");
            }
        }

        response_started_rx
            .recv_timeout(Duration::from_secs(2))
            .expect("download did not reach stalled response");
        worker.cancel();

        let start = std::time::Instant::now();

        assert!(matches!(
            worker.poll(),
            DownloadPoll::Failed(DownloadError::Canceled)
        ));

        assert!(start.elapsed() < Duration::from_millis(500));

        assert!(!dir.join("base.pk3").exists());

        server.join().unwrap();

        assert!(matches!(
            worker.poll(),
            DownloadPoll::Failed(DownloadError::TerminalResultConsumed)
        ));
    }
}
