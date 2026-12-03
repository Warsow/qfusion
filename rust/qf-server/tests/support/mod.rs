use std::{
    ffi::OsString,
    io::{self, Read},
    net::{IpAddr, Ipv4Addr, SocketAddr, UdpSocket},
    num::NonZeroU32,
    path::{Path, PathBuf},
    process::{Child, Command, ExitStatus, Stdio},
    sync::{Arc, Condvar, Mutex},
    thread::{self, JoinHandle},
    time::{Duration, Instant},
};

use qf_protocol::{
    C2SReliable, ClientHandshake, DisconnectReason, HandshakeMsg, HandshakeStatus, MonoTime,
    PacketHeader, PacketKind, S2CReliable, SessionEndpoint, SpawnCount, decode_handshake_datagram,
    encode_handshake_datagram,
};

const MAX_CAPTURE_BYTES: usize = 64 * 1024;
const READ_CHUNK_BYTES: usize = 1024;
const CLIENT_NAME: &str = "qf-live-udp-probe";

#[derive(Clone, Debug)]
pub struct MapFixture {
    pub path: PathBuf,
    pub entry: Option<String>,
    pub map_entry: String,
    pub map_name: String,
}

impl MapFixture {
    pub fn discover() -> Result<Self, String> {
        let blocker = || {
            format!(
                "no real BSP/PK3 fixture is available in this worktree; set QF_TEST_MAP to an existing .bsp or .pk3 (and QF_TEST_MAP_ENTRY for a specific PK3 entry). No synthetic map is used. Checked {}",
                Path::new(env!("CARGO_MANIFEST_DIR")).display()
            )
        };

        let (path, explicit_entry) = if let Some(path) = std::env::var_os("QF_TEST_MAP") {
            let path = PathBuf::from(path);
            let explicit_entry = std::env::var("QF_TEST_MAP_ENTRY").ok();
            (path, explicit_entry)
        } else {
            const DEFAULT_WARSOW_BASEWSW: &str = r"C:\Program Files (x86)\Warsow 2.1\basewsw";

            let warsow_override = std::env::var_os("WARSOW_BASEWSW").map(PathBuf::from);
            let is_default = warsow_override.is_none();
            let base = warsow_override.unwrap_or_else(|| PathBuf::from(DEFAULT_WARSOW_BASEWSW));
            let pk3 = base.join("map_wbomb1.pk3");
            if !pk3.is_file() {
                return Err(blocker());
            }

            let explicit_entry = is_default.then(|| "maps/wbomb1.bsp".to_owned());
            (pk3, explicit_entry)
        };

        let is_explicit = std::env::var_os("QF_TEST_MAP").is_some();
        let path = path.canonicalize().map_err(|error| {
            if is_explicit {
                format!(
                    "QF_TEST_MAP={} is not an accessible real BSP/PK3 fixture: {error}",
                    path.display()
                )
            } else {
                format!(
                    "Warsow map fixture {} is not accessible: {error}",
                    path.display()
                )
            }
        })?;
        let extension = path
            .extension()
            .and_then(|value| value.to_str())
            .unwrap_or_default();
        if !extension.eq_ignore_ascii_case("bsp") && !extension.eq_ignore_ascii_case("pk3") {
            return Err(format!(
                "map fixture {} must name an actual .bsp or .pk3 file",
                path.display()
            ));
        }
        let (map_entry, entry) = if extension.eq_ignore_ascii_case("pk3") {
            let (resolved, _) = qf_content::bsp::read_pk3_bsp(&path, explicit_entry.as_deref())
                .map_err(|error| {
                    if is_explicit {
                        format!(
                            "cannot read BSP from QF_TEST_MAP {}: {error}",
                            path.display()
                        )
                    } else {
                        format!(
                            "cannot read BSP from Warsow map fixture {}: {error}",
                            path.display()
                        )
                    }
                })?;
            (resolved.clone(), Some(resolved))
        } else {
            if explicit_entry.is_some() {
                return Err("QF_TEST_MAP_ENTRY is valid only when QF_TEST_MAP is a PK3".into());
            }
            let filename = path
                .file_name()
                .and_then(|name| name.to_str())
                .filter(|name| !name.is_empty())
                .ok_or_else(|| format!("BSP fixture {} has no filename", path.display()))?;
            (filename.to_owned(), None)
        };
        let map_name = Path::new(&map_entry)
            .file_stem()
            .and_then(|stem| stem.to_str())
            .filter(|name| !name.is_empty())
            .ok_or_else(|| format!("fixture map entry `{map_entry}` has no map name"))?
            .to_owned();
        Ok(Self {
            path,
            entry,
            map_entry,
            map_name,
        })
    }

    pub fn server_args(&self) -> Vec<OsString> {
        let mut args = vec![self.path.as_os_str().to_owned()];
        if let Some(entry) = &self.entry {
            args.push("--entry".into());
            args.push(entry.into());
        }
        args
    }
}

#[derive(Default)]
struct Captured {
    bytes: Vec<u8>,
    truncated: bool,
}

type Capture = Arc<(Mutex<Captured>, Condvar)>;

fn capture_reader(mut stream: impl Read, capture: Capture) {
    let mut buffer = [0_u8; READ_CHUNK_BYTES];
    loop {
        match stream.read(&mut buffer) {
            Ok(0) | Err(_) => break,
            Ok(length) => {
                let (lock, changed) = &*capture;
                let mut output = lock
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                let available = MAX_CAPTURE_BYTES.saturating_sub(output.bytes.len());
                let kept = length.min(available);
                output.bytes.extend_from_slice(&buffer[..kept]);
                output.truncated |= kept != length;
                changed.notify_all();
            }
        }
    }
    let (_, changed) = &*capture;
    changed.notify_all();
}

fn capture_text(capture: &Capture) -> String {
    let (lock, _) = &**capture;
    let output = lock
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let mut text = String::from_utf8_lossy(&output.bytes).into_owned();
    if output.truncated {
        text.push_str("\n[output truncated after 65536 bytes]");
    }
    text
}

pub struct ChildGuard {
    child: Child,
    stdout: Capture,
    stderr: Capture,
    readers: Vec<JoinHandle<()>>,
}

impl ChildGuard {
    pub fn spawn(executable: &str, args: Vec<OsString>) -> io::Result<Self> {
        let child = Command::new(executable)
            .args(args)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()?;
        let mut guard = Self {
            child,
            stdout: Arc::new((Mutex::new(Captured::default()), Condvar::new())),
            stderr: Arc::new((Mutex::new(Captured::default()), Condvar::new())),
            readers: Vec::with_capacity(2),
        };
        let stdout = guard
            .child
            .stdout
            .take()
            .ok_or_else(|| io::Error::other("child stdout was not piped"))?;
        let output = Arc::clone(&guard.stdout);
        guard.readers.push(
            thread::Builder::new()
                .name("qf-child-stdout".into())
                .spawn(move || capture_reader(stdout, output))?,
        );
        let stderr = guard
            .child
            .stderr
            .take()
            .ok_or_else(|| io::Error::other("child stderr was not piped"))?;
        let output = Arc::clone(&guard.stderr);
        guard.readers.push(
            thread::Builder::new()
                .name("qf-child-stderr".into())
                .spawn(move || capture_reader(stderr, output))?,
        );
        Ok(guard)
    }

    pub fn stdout(&self) -> String {
        capture_text(&self.stdout)
    }

    pub fn diagnostics(&self) -> String {
        format!(
            "stdout:\n{}\nstderr:\n{}",
            self.stdout(),
            capture_text(&self.stderr)
        )
    }

    pub fn wait_for_stdout_line(
        &mut self,
        prefix: &str,
        timeout: Duration,
    ) -> Result<String, String> {
        let deadline = Instant::now() + timeout;
        loop {
            let text = self.stdout();
            if let Some(line) = text.lines().find(|line| line.starts_with(prefix)) {
                return Ok(line.to_owned());
            }
            if let Some(status) = self.child.try_wait().map_err(|error| error.to_string())? {
                self.join_readers()?;
                return Err(format!(
                    "child exited before stdout line `{prefix}` with {status}; {}",
                    self.diagnostics()
                ));
            }
            let now = Instant::now();
            if now >= deadline {
                return Err(format!(
                    "timed out waiting for stdout line `{prefix}`; {}",
                    self.diagnostics()
                ));
            }
            let (lock, changed) = &*self.stdout;
            let captured = lock
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let _ = changed
                .wait_timeout(captured, (deadline - now).min(Duration::from_millis(25)))
                .unwrap_or_else(std::sync::PoisonError::into_inner);
        }
    }

    pub fn wait_for_exit(&mut self, timeout: Duration) -> Result<ExitStatus, String> {
        let deadline = Instant::now() + timeout;
        loop {
            if let Some(status) = self.child.try_wait().map_err(|error| error.to_string())? {
                self.join_readers()?;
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

    pub fn kill_and_wait(&mut self) -> io::Result<ExitStatus> {
        if self.child.try_wait()?.is_none() {
            let _ = self.child.kill();
        }
        let status = self.child.wait()?;
        let _ = self.join_readers();
        Ok(status)
    }

    fn join_readers(&mut self) -> Result<(), String> {
        for reader in self.readers.drain(..) {
            reader
                .join()
                .map_err(|_| "child output reader thread panicked".to_owned())?;
        }
        Ok(())
    }
}

impl Drop for ChildGuard {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            let _ = self.child.kill();
        }
        let _ = self.child.wait();
        for reader in self.readers.drain(..) {
            let _ = reader.join();
        }
    }
}

#[derive(Clone, Debug)]
pub struct ReadyLine {
    pub address: SocketAddr,
    pub spawn_count: SpawnCount,
}

pub fn parse_ready(line: &str, fixture: &MapFixture) -> Result<ReadyLine, String> {
    let tokens = line.split_whitespace().collect::<Vec<_>>();
    if tokens.len() != 4 || tokens[0] != "READY" {
        return Err(format!(
            "expected exactly `READY <addr> spawn_count=<n> map=<name>`, got `{line}`"
        ));
    }
    let address = tokens[1]
        .parse::<SocketAddr>()
        .map_err(|error| format!("invalid READY address `{}`: {error}", tokens[1]))?;
    if address.ip() != IpAddr::V4(Ipv4Addr::LOCALHOST) || address.port() == 0 {
        return Err(format!(
            "READY must advertise the bound 127.0.0.1 ephemeral UDP address, got {address}"
        ));
    }
    let spawn_value = tokens[2].strip_prefix("spawn_count=").ok_or_else(|| {
        format!(
            "READY token 3 must be `spawn_count=<n>`, got `{}`",
            tokens[2]
        )
    })?;
    let spawn_count = spawn_value
        .parse::<u32>()
        .map_err(|error| format!("invalid READY spawn count `{spawn_value}`: {error}"))?;
    let spawn_count = NonZeroU32::new(spawn_count)
        .map(SpawnCount)
        .ok_or_else(|| format!("READY spawn count must be nonzero, got `{spawn_value}`"))?;
    let map_name = tokens[3]
        .strip_prefix("map=")
        .filter(|name| !name.is_empty())
        .ok_or_else(|| format!("READY token 4 must be `map=<name>`, got `{}`", tokens[3]))?
        .to_owned();
    if map_name != fixture.map_name {
        return Err(format!(
            "READY map `{map_name}` does not match fixture map `{}`",
            fixture.map_name
        ));
    }
    Ok(ReadyLine {
        address,
        spawn_count,
    })
}

#[derive(Debug)]
pub struct ServerDataProbe {
    pub server_data: S2CReliable,
    pub updated_options: Vec<(String, String)>,
    pub sim_hz: u16,
    pub snapshot_hz: u16,
}

pub fn probe_server_data(
    server: SocketAddr,
    spawn_count: SpawnCount,
    option_command: &str,
    option_value: &str,
    timeout: Duration,
) -> Result<ServerDataProbe, String> {
    let socket = UdpSocket::bind("127.0.0.1:0").map_err(|error| error.to_string())?;
    socket
        .set_nonblocking(true)
        .map_err(|error| error.to_string())?;
    let started = Instant::now();
    let nonce = (u64::from(std::process::id()) << 32)
        .wrapping_add(started.elapsed().as_nanos() as u64)
        .max(1);
    let hello = HandshakeMsg::Hello {
        client_nonce: nonce,
        version: qf_protocol::types::PROTOCOL_VERSION,
        name: CLIENT_NAME.to_owned(),
    };
    let connect = HandshakeMsg::Connect {
        client_nonce: nonce,
        server_challenge: 1,
        user_info: vec![("name".to_owned(), CLIENT_NAME.to_owned())],
        password: None,
        initial_team: None,
    };
    let mut handshake = ClientHandshake::new(MonoTime::ZERO, hello, connect)
        .map_err(|error| format!("cannot initialize probe handshake: {error}"))?;
    let mut receive = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut send = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut welcome = None;
    while Instant::now() < started + timeout {
        let now = MonoTime(started.elapsed());
        if let Some(message) = handshake
            .poll_transmit(now)
            .map_err(|error| format!("probe handshake timer: {error}"))?
        {
            let length = encode_handshake_datagram(
                PacketHeader {
                    kind: PacketKind::Handshake,
                    payload_len: 0,
                    sequence: 0,
                    ack: 0,
                    ack_bits: 0,
                    session_token: 0,
                    tick: 0,
                },
                &message,
                &mut send,
            )
            .map_err(|error| format!("encode probe handshake: {error}"))?;
            socket
                .send_to(&send[..length], server)
                .map_err(|error| format!("send probe handshake: {error}"))?;
        }
        loop {
            match socket.recv_from(&mut receive) {
                Ok((length, peer)) if peer == server => {
                    let Ok((_, message)) = decode_handshake_datagram(&receive[..length], None)
                    else {
                        continue;
                    };
                    handshake
                        .handle(now, &message)
                        .map_err(|error| format!("handle probe handshake: {error}"))?;
                }
                Ok(_) => continue,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(format!("receive probe handshake: {error}")),
            }
        }
        match handshake.status() {
            HandshakeStatus::Complete(HandshakeMsg::Welcome {
                client_id,
                slot,
                session_token,
                sim_hz,
                snapshot_hz,
            }) => {
                welcome = Some((client_id, slot, session_token, sim_hz, snapshot_hz));
                break;
            }
            HandshakeStatus::Rejected { reason, message } => {
                return Err(format!("probe handshake rejected: {reason:?}: {message}"));
            }
            HandshakeStatus::TimedOut => return Err("probe handshake timed out".into()),
            _ => thread::sleep(Duration::from_millis(2)),
        }
    }
    let Some((client_id, slot, session_token, sim_hz, snapshot_hz)) = welcome else {
        return Err("probe did not receive Welcome before its deadline".into());
    };

    let mut endpoint = SessionEndpoint::<C2SReliable, S2CReliable>::new(
        session_token,
        MonoTime(started.elapsed()),
    );
    endpoint
        .queue_reliable(&C2SReliable::Begin { spawn_count })
        .map_err(|error| format!("queue probe Begin: {error}"))?;
    let mut server_data: Option<S2CReliable> = None;
    let mut updated_options: Option<Vec<(String, String)>> = None;
    let mut option_sent = false;
    let session_deadline = Instant::now() + timeout;
    let mut disconnect_sent = false;
    while Instant::now() < session_deadline {
        let now = MonoTime(started.elapsed());
        loop {
            match socket.recv_from(&mut receive) {
                Ok((length, peer)) if peer == server => {
                    match decode_handshake_datagram(&receive[..length], Some(session_token.get())) {
                        Ok((
                            _,
                            HandshakeMsg::Disconnected {
                                client_id: actual,
                                reason,
                                ..
                            },
                        )) if actual == client_id && reason == DisconnectReason::ClientQuit => {
                            if let (Some(server_data), Some(updated_options)) =
                                (server_data.as_ref(), updated_options.as_ref())
                            {
                                return Ok(ServerDataProbe {
                                    server_data: server_data.clone(),
                                    updated_options: updated_options.clone(),
                                    sim_hz,
                                    snapshot_hz,
                                });
                            }
                        }
                        Ok(_) => continue,
                        Err(_) => {}
                    }
                    let events = endpoint
                        .handle_datagram(now, &receive[..length])
                        .map_err(|error| format!("handle probe session datagram: {error}"))?;
                    for message in events.reliable {
                        match message {
                            data @ S2CReliable::ServerData { .. } => server_data = Some(data),
                            S2CReliable::OptionsStatus { values } => {
                                if option_sent
                                    && values.iter().any(|(key, value)| {
                                        key == "carrier" && value == option_value
                                    })
                                {
                                    updated_options = Some(values);
                                } else if !option_sent {
                                    endpoint
                                        .queue_reliable(&C2SReliable::SetOption {
                                            command: option_command.to_owned(),
                                            args: option_value.to_owned(),
                                        })
                                        .map_err(|error| format!("queue probe option: {error}"))?;
                                    option_sent = true;
                                }
                            }
                            _ => {}
                        }
                    }
                }
                Ok(_) => continue,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(format!("receive probe session: {error}")),
            }
        }
        if server_data.is_some() && updated_options.is_some() && !disconnect_sent {
            let message = HandshakeMsg::Disconnect {
                client_id,
                session_token,
            };
            let length = encode_handshake_datagram(
                PacketHeader {
                    kind: PacketKind::Handshake,
                    payload_len: 0,
                    sequence: 0,
                    ack: 0,
                    ack_bits: 0,
                    session_token: session_token.get(),
                    tick: 0,
                },
                &message,
                &mut send,
            )
            .map_err(|error| format!("encode probe Disconnect: {error}"))?;
            socket
                .send_to(&send[..length], server)
                .map_err(|error| format!("send probe Disconnect: {error}"))?;
            disconnect_sent = true;
        }
        if disconnect_sent {
            loop {
                match socket.recv_from(&mut receive) {
                    Ok((length, peer)) if peer == server => {
                        if let Ok((
                            _,
                            HandshakeMsg::Disconnected {
                                client_id: actual,
                                reason,
                                ..
                            },
                        )) =
                            decode_handshake_datagram(&receive[..length], Some(session_token.get()))
                            && actual == client_id
                            && reason == DisconnectReason::ClientQuit
                        {
                            return Ok(ServerDataProbe {
                                server_data: server_data.expect("probe waits for ServerData"),
                                updated_options: updated_options
                                    .expect("probe waits for option status"),
                                sim_hz,
                                snapshot_hz,
                            });
                        }
                    }
                    Ok(_) => {}
                    Err(error) if error.kind() == io::ErrorKind::WouldBlock => break,
                    Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                    Err(error) => {
                        return Err(format!("receive probe Disconnect acknowledgement: {error}"));
                    }
                }
            }
        }
        let tick = 0;
        match endpoint.poll_transmit(now, tick, None, &mut send) {
            Ok(Some(length)) => {
                socket
                    .send_to(&send[..length], server)
                    .map_err(|error| format!("send probe session: {error}"))?;
            }
            Ok(None) => {}
            Err(error) => return Err(format!("encode probe session: {error}")),
        }
        let _ = slot;
        thread::sleep(Duration::from_millis(2));
    }
    Err(format!(
        "probe session did not receive ServerData, option update, and clean Disconnect within {timeout:?}"
    ))
}
