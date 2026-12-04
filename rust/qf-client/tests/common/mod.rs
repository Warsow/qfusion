#![allow(dead_code)]

use std::collections::VecDeque;
use std::ffi::OsString;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{SocketAddr, TcpListener, UdpSocket};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, OnceLock, mpsc};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use qf_client::content::{LoadedMap, mount_content};
use qf_client::session::net::{ClientPhase, ClientResources, ConnectConfig};
use qf_client::session::{
    ConnectionUiStatus, GametypeKind, LocalServerConfig, LocalServerProcess, NetworkSession,
};
use qf_content::assets::AssetManager;
use qf_protocol::MonoTime;
use qf_sim::combat::Team;

const MAX_CAPTURE_BYTES: usize = 64 * 1024;
pub const SERVER_READY_TIMEOUT: Duration = Duration::from_secs(600);
static NEXT_NONCE: AtomicU64 = AtomicU64::new(1);
static TEST_MONO_EPOCH: OnceLock<Instant> = OnceLock::new();
static REAL_CONTENT_E2E_LOCK: Mutex<()> = Mutex::new(());

pub fn test_mono_now() -> MonoTime {
    MonoTime(TEST_MONO_EPOCH.get_or_init(Instant::now).elapsed())
}

pub fn real_content_e2e_guard() -> MutexGuard<'static, ()> {
    REAL_CONTENT_E2E_LOCK
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

#[derive(Clone, Debug)]
pub struct MapFixture {
    pub path: PathBuf,
    pub entry: Option<String>,
    pub map_entry: String,
    pub map_name: String,
}

impl MapFixture {
    pub fn discover() -> Result<Self, String> {
        let explicit = std::env::var_os("QF_TEST_MAP").map(PathBuf::from);
        let (path, requested_entry) = if let Some(path) = explicit {
            (path, std::env::var("QF_TEST_MAP_ENTRY").ok())
        } else {
            let base_override = std::env::var_os("WARSOW_BASEWSW");
            let is_default = base_override.is_none();
            let base = base_override
                .map(PathBuf::from)
                .unwrap_or_else(|| PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw"));
            let entry = is_default.then(|| "maps/wbomb1.bsp".to_owned());
            (base.join("map_wbomb1.pk3"), entry)
        };
        let path = path.canonicalize().map_err(|error| {
            format!(
                "no real BSP/PK3 fixture is available; set QF_TEST_MAP to an existing .bsp or .pk3 (and QF_TEST_MAP_ENTRY for a PK3 entry). Checked {}: {error}",
                path.display()
            )
        })?;
        let extension = path
            .extension()
            .and_then(|value| value.to_str())
            .unwrap_or_default();
        let (map_entry, entry) = if extension.eq_ignore_ascii_case("pk3") {
            let (resolved, _) = qf_content::bsp::read_pk3_bsp(&path, requested_entry.as_deref())
                .map_err(|error| format!("cannot read BSP from {}: {error}", path.display()))?;
            (resolved.clone(), Some(resolved))
        } else if extension.eq_ignore_ascii_case("bsp") {
            if requested_entry.is_some() {
                return Err("QF_TEST_MAP_ENTRY is valid only when QF_TEST_MAP is a .pk3".into());
            }
            let stem = path
                .file_stem()
                .and_then(|value| value.to_str())
                .filter(|value| !value.is_empty())
                .ok_or_else(|| format!("BSP fixture {} has no usable map name", path.display()))?;
            (format!("maps/{stem}.bsp"), None)
        } else {
            return Err(format!(
                "QF_TEST_MAP must be a .bsp or .pk3 file, got {}",
                path.display()
            ));
        };
        let map_name = Path::new(&map_entry)
            .file_stem()
            .and_then(|value| value.to_str())
            .filter(|value| !value.is_empty())
            .ok_or_else(|| format!("map entry `{map_entry}` has no map name"))?
            .to_owned();
        Ok(Self {
            path,
            entry,
            map_entry,
            map_name,
        })
    }

    pub fn is_pk3(&self) -> bool {
        self.path
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("pk3"))
    }

    pub fn game_dirs(&self) -> Vec<PathBuf> {
        let mut dirs = std::env::var_os("QF_TEST_GAME_DIRS")
            .map(|value| std::env::split_paths(&value).collect::<Vec<_>>())
            .unwrap_or_default();
        if let Some(path) = std::env::var_os("WARSOW_BASEWSW") {
            dirs.push(PathBuf::from(path));
        } else {
            let default = PathBuf::from(r"C:\Program Files (x86)\Warsow 2.1\basewsw");
            if default.is_dir() {
                dirs.push(default);
            }
        }
        if let Some(parent) = self.path.parent() {
            dirs.push(parent.to_path_buf());
        }
        let mut unique = Vec::new();
        for dir in dirs.into_iter().filter(|dir| dir.is_dir()) {
            let key = dir.canonicalize().unwrap_or_else(|_| dir.clone());
            if !unique.contains(&key) {
                unique.push(key);
            }
        }
        unique
    }

    pub fn server_map_args(&self) -> Vec<OsString> {
        let mut args = vec![self.path.as_os_str().to_owned()];
        if let Some(entry) = &self.entry {
            args.push(OsString::from("--entry"));
            args.push(OsString::from(entry));
        }
        args
    }

    pub fn load_for_client(&self) -> Result<(LoadedMap, AssetManager), String> {
        let map = LoadedMap::load(&self.path, self.entry.as_deref())?;
        let assets = mount_content(&self.game_dirs(), map.map_pk3());
        Ok((map, assets))
    }
}

pub fn resolve_binary(env_name: &str, binary_name: &str) -> Result<PathBuf, String> {
    if let Some(path) = std::env::var_os(env_name) {
        let path = PathBuf::from(path);
        if !path.is_file() {
            return Err(format!(
                "{env_name} points to a missing executable: {}",
                path.display()
            ));
        }
        return path
            .canonicalize()
            .map_err(|error| format!("cannot resolve {}: {error}", path.display()));
    }
    let target_dir = std::env::var_os("CARGO_TARGET_DIR").ok_or_else(|| {
        format!(
            "BLOCKED: {env_name} is unset and CARGO_TARGET_DIR is unset; set {env_name} or CARGO_TARGET_DIR to the isolated Cargo target directory"
        )
    })?;
    let path = PathBuf::from(target_dir)
        .join("debug")
        .join(format!("{binary_name}{}", std::env::consts::EXE_SUFFIX));
    if !path.is_file() {
        return Err(format!(
            "BLOCKED: {binary_name} was not built at {}; set {env_name} to an explicit executable path or build it into CARGO_TARGET_DIR\\debug",
            path.display()
        ));
    }
    path.canonicalize()
        .map_err(|error| format!("cannot resolve {}: {error}", path.display()))
}

pub fn skip_requested(variable: &str, scenario: &str) -> bool {
    let requested = std::env::var(variable).is_ok_and(|value| {
        matches!(
            value.trim().to_ascii_lowercase().as_str(),
            "1" | "true" | "yes"
        )
    });
    if requested {
        eprintln!("SKIPPED: {scenario} was explicitly disabled with {variable}=1");
    }
    requested
}

pub struct ChildGuard {
    child: Option<Child>,

    stdout: Arc<Mutex<Vec<u8>>>,
    stderr: Arc<Mutex<Vec<u8>>>,
    lines: mpsc::Receiver<String>,
    readers: Vec<JoinHandle<()>>,
    pending_lines: VecDeque<String>,
}

impl ChildGuard {
    pub fn spawn(executable: &Path, args: &[OsString]) -> Result<Self, String> {
        let mut child = Command::new(executable)
            .args(args)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .map_err(|error| format!("cannot start {}: {error}", executable.display()))?;
        let stdout_pipe = child
            .stdout
            .take()
            .ok_or_else(|| "child stdout pipe was unavailable".to_owned())?;
        let stderr_pipe = child
            .stderr
            .take()
            .ok_or_else(|| "child stderr pipe was unavailable".to_owned())?;
        let stdout = Arc::new(Mutex::new(Vec::new()));
        let stderr = Arc::new(Mutex::new(Vec::new()));
        let (line_tx, lines) = mpsc::channel();
        let stdout_capture = Arc::clone(&stdout);
        let stdout_reader = thread::spawn(move || {
            for line in BufReader::new(stdout_pipe).lines() {
                let Ok(line) = line else { break };
                append_bounded(&stdout_capture, format!("{line}\n").as_bytes());
                if line_tx.send(line).is_err() {
                    break;
                }
            }
        });
        let stderr_capture = Arc::clone(&stderr);
        let stderr_reader = thread::spawn(move || {
            let mut reader = stderr_pipe;
            let mut buffer = [0_u8; 4096];
            loop {
                match reader.read(&mut buffer) {
                    Ok(0) | Err(_) => break,
                    Ok(count) => append_bounded(&stderr_capture, &buffer[..count]),
                }
            }
        });
        Ok(Self {
            child: Some(child),

            stdout,
            stderr,
            lines,
            readers: vec![stdout_reader, stderr_reader],
            pending_lines: VecDeque::new(),
        })
    }

    pub fn wait_for_line(&mut self, prefix: &str, timeout: Duration) -> Result<String, String> {
        let deadline = Instant::now() + timeout;
        loop {
            if let Some(index) = self
                .pending_lines
                .iter()
                .position(|line| line.starts_with(prefix))
            {
                return Ok(self.pending_lines.remove(index).expect("located line"));
            }
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return Err(format!(
                    "timed out waiting for stdout `{prefix}`; {}",
                    self.diagnostics()
                ));
            }
            match self
                .lines
                .recv_timeout(remaining.min(Duration::from_millis(50)))
            {
                Ok(line) if line.starts_with(prefix) => return Ok(line),
                Ok(line) => self.pending_lines.push_back(line),
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    return Err(format!(
                        "child stdout closed before `{prefix}`; {}",
                        self.diagnostics()
                    ));
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    if let Some(status) = self.try_wait()? {
                        return Err(format!(
                            "child exited with {} before `{prefix}`; {}",
                            status,
                            self.diagnostics()
                        ));
                    }
                }
            }
        }
    }

    pub fn wait_for_exit(&mut self, timeout: Duration) -> Result<ExitStatus, String> {
        let deadline = Instant::now() + timeout;
        loop {
            if let Some(status) = self.try_wait()? {
                return Ok(status);
            }
            if Instant::now() >= deadline {
                return Err(format!(
                    "child did not exit before deadline; {}",
                    self.diagnostics()
                ));
            }
            thread::sleep(Duration::from_millis(10));
        }
    }

    pub fn kill_and_wait(&mut self, timeout: Duration) -> Result<ExitStatus, String> {
        if self.try_wait()?.is_none()
            && let Some(child) = self.child.as_mut()
        {
            child
                .kill()
                .map_err(|error| format!("cannot kill child: {error}"))?;
        }
        self.wait_for_exit(timeout)
    }

    pub fn stdout(&self) -> String {
        captured_text(&self.stdout)
    }

    pub fn diagnostics(&self) -> String {
        format!(
            "stdout:\n{}\nstderr:\n{}",
            self.stdout(),
            captured_text(&self.stderr)
        )
    }

    fn try_wait(&mut self) -> Result<Option<ExitStatus>, String> {
        let Some(child) = self.child.as_mut() else {
            return Ok(None);
        };
        child
            .try_wait()
            .map_err(|error| format!("cannot poll child process: {error}"))
    }
}

impl Drop for ChildGuard {
    fn drop(&mut self) {
        if self.try_wait().ok().flatten().is_none()
            && let Some(child) = self.child.as_mut()
        {
            let _ = child.kill();
        }
        if let Some(child) = self.child.as_mut() {
            let _ = child.wait();
        }
        for reader in self.readers.drain(..) {
            let _ = reader.join();
        }
    }
}

fn append_bounded(capture: &Mutex<Vec<u8>>, bytes: &[u8]) {
    if let Ok(mut output) = capture.lock() {
        output.extend_from_slice(bytes);
        if output.len() > MAX_CAPTURE_BYTES {
            let overflow = output.len() - MAX_CAPTURE_BYTES;
            output.drain(..overflow);
        }
    }
}

fn captured_text(capture: &Mutex<Vec<u8>>) -> String {
    capture
        .lock()
        .map(|output| String::from_utf8_lossy(&output).into_owned())
        .unwrap_or_else(|_| "<output capture mutex poisoned>".into())
}

pub fn start_server(
    server_bin: &Path,
    fixture: &MapFixture,
    flags: &[&str],
) -> Result<(ChildGuard, SocketAddr, String), String> {
    let mut args = fixture.server_map_args();
    args.extend(flags.iter().map(OsString::from));
    let mut child = ChildGuard::spawn(server_bin, &args)?;
    let ready = child.wait_for_line("READY ", SERVER_READY_TIMEOUT)?;
    let info = qf_client::session::local_server::parse_ready_line(&ready)
        .ok_or_else(|| format!("invalid qf-server READY line: {ready}"))?;
    Ok((child, info.bind_addr, ready))
}

pub struct SessionGuard {
    pub session: NetworkSession,
}

impl Drop for SessionGuard {
    fn drop(&mut self) {
        self.session.shutdown();
    }
}

pub fn remote_session(
    peer: SocketAddr,
    fixture: &MapFixture,
    team: Option<Team>,
) -> Result<SessionGuard, String> {
    remote_session_from_loaded(peer, fixture.load_for_client()?, team)
}

pub fn remote_session_from_loaded(
    peer: SocketAddr,
    (map, assets): (LoadedMap, AssetManager),
    team: Option<Team>,
) -> Result<SessionGuard, String> {
    network_session(peer, assets, Some(map), team, false, None, None)
}

pub fn remote_session_with_assets(
    peer: SocketAddr,
    assets: AssetManager,
    no_downloads: bool,
    downloads_dir: Option<PathBuf>,
) -> Result<SessionGuard, String> {
    network_session(
        peer,
        assets,
        None,
        Some(Team::Alpha),
        no_downloads,
        downloads_dir,
        None,
    )
}

pub fn empty_remote_session(
    peer: SocketAddr,
    no_downloads: bool,
    downloads_dir: Option<PathBuf>,
) -> Result<SessionGuard, String> {
    network_session(
        peer,
        AssetManager::new(),
        None,
        Some(Team::Alpha),
        no_downloads,
        downloads_dir,
        None,
    )
}

pub fn local_session(
    fixture: &MapFixture,
    server_bin: &Path,
    gametype: GametypeKind,
    bots: u8,
    game_dirs: Vec<PathBuf>,
) -> Result<(SessionGuard, SocketAddr), String> {
    let map = LoadedMap::load(&fixture.path, fixture.entry.as_deref())?;
    let assets = mount_content(&game_dirs, map.map_pk3());
    let server = LocalServerProcess::spawn(&LocalServerConfig {
        map_input: fixture.path.clone(),
        entry: fixture.entry.clone(),
        game_dirs,
        gametype,
        bots,
        start_match: false,
        server_bin: Some(server_bin.to_path_buf()),
        startup_timeout: Duration::from_secs(600),
    })
    .map_err(|error| format!("local qf-server startup failed: {error}"))?;
    let peer = server.server_addr();
    let session = network_session(
        peer,
        assets,
        Some(map),
        Some(Team::Alpha),
        false,
        None,
        Some(server),
    )?;
    Ok((session, peer))
}

fn network_session(
    peer: SocketAddr,
    assets: AssetManager,
    preloaded: Option<LoadedMap>,
    team: Option<Team>,
    no_downloads: bool,
    downloads_dir: Option<PathBuf>,
    local_server: Option<LocalServerProcess>,
) -> Result<SessionGuard, String> {
    let socket = UdpSocket::bind(if peer.is_ipv4() {
        "127.0.0.1:0"
    } else {
        "[::1]:0"
    })
    .map_err(|error| format!("cannot bind client UDP socket: {error}"))?;
    let nonce = NEXT_NONCE.fetch_add(1, Ordering::Relaxed).max(1);
    let phase = ClientPhase::connect(
        ConnectConfig {
            addr: peer,
            nonce,
            name: format!("qf-e2e-{}-{nonce}", std::process::id()),
            user_info: Vec::new(),
            password: None,
            initial_team: team,
            no_downloads,
            downloads_dir,
        },
        test_mono_now(),
    )
    .map_err(|error| format!("cannot start client handshake: {error}"))?;
    let resources = ClientResources::new(assets, preloaded);
    let session = NetworkSession::new(socket, phase, resources, local_server)
        .map_err(|error| format!("cannot create NetworkSession: {error}"))?;
    Ok(SessionGuard { session })
}

pub fn pump_until(
    session: &mut NetworkSession,
    timeout: Duration,
    mut condition: impl FnMut(&NetworkSession) -> bool,
) -> Result<(), String> {
    let deadline = Instant::now() + timeout;
    loop {
        if let Err(error) = session.pump(test_mono_now()) {
            let status = session.status();
            return Err(format!("NetworkSession pump failed ({status:?}): {error}"));
        }
        if condition(session) {
            return Ok(());
        }
        if let ConnectionUiStatus::Error(message) = session.status() {
            return Err(format!("NetworkSession entered Error: {message}"));
        }
        if Instant::now() >= deadline {
            return Err(format!(
                "timed out waiting for NetworkSession condition; last status: {:?}",
                session.status()
            ));
        }
        thread::sleep(Duration::from_millis(2));
    }
}

pub fn pump_until_active(session: &mut NetworkSession, timeout: Duration) -> Result<(), String> {
    pump_until(session, timeout, |session| {
        matches!(session.status(), ConnectionUiStatus::Active)
    })
}

pub fn udp_port_released(addr: SocketAddr, timeout: Duration) -> Result<(), String> {
    let deadline = Instant::now() + timeout;
    loop {
        match UdpSocket::bind(addr) {
            Ok(_socket) => return Ok(()),
            Err(error) if Instant::now() >= deadline => {
                return Err(format!(
                    "local qf-server still owns UDP address {addr} after cleanup: {error}"
                ));
            }
            Err(_) => thread::sleep(Duration::from_millis(10)),
        }
    }
}

pub struct ScratchDir {
    path: PathBuf,
}

impl ScratchDir {
    pub fn create(label: &str) -> Result<Self, String> {
        let target = std::env::var_os("CARGO_TARGET_DIR").ok_or_else(|| {
            "CARGO_TARGET_DIR must point at the isolated build output for E2E scratch data"
                .to_owned()
        })?;
        let unique = NEXT_NONCE.fetch_add(1, Ordering::Relaxed);
        let path = PathBuf::from(target)
            .join("qf-client-e2e")
            .join(format!("{label}-{}-{unique}", std::process::id()));
        std::fs::create_dir_all(&path).map_err(|error| {
            format!(
                "cannot create E2E scratch directory {}: {error}",
                path.display()
            )
        })?;
        Ok(Self { path })
    }

    pub fn path(&self) -> &Path {
        &self.path
    }
}

impl Drop for ScratchDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.path);
    }
}

pub struct TamperedHttpProxy {
    address: SocketAddr,
    request_rx: mpsc::Receiver<String>,
    worker: Option<JoinHandle<Result<(), String>>>,
}

impl TamperedHttpProxy {
    pub fn start(mut bytes: Vec<u8>) -> Result<Self, String> {
        if bytes.is_empty() {
            return Err("cannot create tampered response from an empty PK3".into());
        }
        let index = bytes.len() / 2;
        bytes[index] ^= 0x5a;
        let listener = TcpListener::bind("127.0.0.1:0")
            .map_err(|error| format!("cannot bind tamper HTTP endpoint: {error}"))?;
        listener
            .set_nonblocking(true)
            .map_err(|error| format!("cannot make tamper listener nonblocking: {error}"))?;
        let address = listener
            .local_addr()
            .map_err(|error| format!("cannot read tamper HTTP address: {error}"))?;
        let (request_tx, request_rx) = mpsc::channel();
        let worker = thread::spawn(move || {
            let deadline = Instant::now() + SERVER_READY_TIMEOUT;
            let (mut stream, _) = loop {
                match listener.accept() {
                    Ok(connection) => break connection,
                    Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {
                        if Instant::now() >= deadline {
                            return Err(
                                "client did not request the tampered PK3 before deadline".into()
                            );
                        }
                        thread::sleep(Duration::from_millis(5));
                    }
                    Err(error) => return Err(format!("tamper HTTP accept failed: {error}")),
                }
            };
            stream
                .set_read_timeout(Some(Duration::from_secs(5)))
                .map_err(|error| format!("cannot bound tamper HTTP read: {error}"))?;
            let mut request = Vec::new();
            let mut buffer = [0_u8; 1024];
            while !request.windows(4).any(|window| window == b"\r\n\r\n") {
                let count = stream
                    .read(&mut buffer)
                    .map_err(|error| format!("cannot read tamper HTTP request: {error}"))?;
                if count == 0 {
                    return Err("tamper HTTP request ended before its headers".into());
                }
                request.extend_from_slice(&buffer[..count]);
                if request.len() > 64 * 1024 {
                    return Err("tamper HTTP request headers exceeded 64 KiB".into());
                }
            }
            let request_text = String::from_utf8_lossy(&request).into_owned();
            let _ = request_tx.send(request_text);
            write!(
                stream,
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\nAccept-Ranges: bytes\r\n\r\n",
                bytes.len()
            )
            .map_err(|error| format!("cannot write tamper HTTP headers: {error}"))?;
            stream
                .write_all(&bytes)
                .map_err(|error| format!("cannot write tampered PK3 body: {error}"))?;
            Ok(())
        });
        Ok(Self {
            address,
            request_rx,
            worker: Some(worker),
        })
    }

    pub fn base_url(&self) -> String {
        format!("http://{}", self.address)
    }

    pub fn take_request(&self, timeout: Duration) -> Result<String, String> {
        self.request_rx
            .recv_timeout(timeout)
            .map_err(|error| format!("tamper HTTP request was not observed: {error}"))
    }

    pub fn finish(&mut self, timeout: Duration) -> Result<(), String> {
        let Some(worker) = self.worker.take() else {
            return Ok(());
        };
        if !worker.is_finished() {
            let deadline = Instant::now() + timeout;
            while !worker.is_finished() && Instant::now() < deadline {
                thread::sleep(Duration::from_millis(5));
            }
        }
        if !worker.is_finished() {
            return Err("tamper HTTP worker did not finish before deadline".into());
        }
        worker
            .join()
            .map_err(|_| "tamper HTTP worker panicked".to_owned())?
    }
}

impl Drop for TamperedHttpProxy {
    fn drop(&mut self) {
        if let Some(worker) = self.worker.take() {
            if !worker.is_finished() {
                // The worker has a 15-second accept deadline and a bounded socket read.
                let deadline = Instant::now() + Duration::from_secs(16);
                while !worker.is_finished() && Instant::now() < deadline {
                    thread::sleep(Duration::from_millis(10));
                }
            }
            if worker.is_finished() {
                let _ = worker.join();
            }
        }
    }
}
