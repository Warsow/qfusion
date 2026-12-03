use std::{
    collections::{HashMap, HashSet},
    net::{SocketAddr, UdpSocket},
    sync::{Arc, Barrier, Condvar, Mutex},
    thread,
    time::{Duration, Instant},
};

use clap::{Parser, ValueEnum};
use qf_math::ViewAngles;
use qf_protocol::{
    C2SReliable, ClientHandshake, ClientId, DisconnectReason, DriverEvents, GametypeHudWire,
    HandshakeMsg, HandshakeStatus, InventoryWire, LocalPlayerSnap, MonoTime, PacketHeader,
    PacketKind, PlayerRosterEntry, RejectReason, S2CReliable, SessionEndpoint, SessionToken,
    SlotId, SnapshotPacket, SpawnCount, UnreliableBody, UserCmd, UserCmdBatch,
    decode_handshake_datagram, encode_handshake_datagram, sequence_is_newer,
};
use qf_sim::{
    combat::{PlayerInput, Projectile, Team},
    entities::MoverPose,
    movement::walk::WalkCommand,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq, ValueEnum)]
enum ExpectedRejection {
    BadPassword,
    ServerFull,
}

impl ExpectedRejection {
    fn reason(self) -> RejectReason {
        match self {
            Self::BadPassword => RejectReason::BadPassword,
            Self::ServerFull => RejectReason::ServerFull,
        }
    }
}

#[derive(Debug, Parser)]
#[command(
    name = "qf-swarm",
    version,
    about = "Exercise a QFusion server with real clients"
)]
struct Args {
    #[arg(long)]
    connect: SocketAddr,
    #[arg(long, default_value_t = 1, value_parser = parse_clients)]
    clients: usize,
    #[arg(long)]
    password: Option<String>,
    #[arg(long, default_value_t = 3_000, value_parser = clap::value_parser!(u64).range(1..))]
    duration_ms: u64,
    #[arg(long, value_enum)]
    expect_rejection: Option<ExpectedRejection>,
}

fn parse_clients(value: &str) -> Result<usize, String> {
    let clients = value
        .parse::<usize>()
        .map_err(|error| format!("invalid client count: {error}"))?;
    if !(1..=64).contains(&clients) {
        return Err("client count must be between 1 and 64".into());
    }
    Ok(clients)
}

#[derive(Clone, Copy)]
struct Welcome {
    client_id: ClientId,
    slot: SlotId,
    session_token: SessionToken,
    sim_hz: u16,
}

enum ConnectOutcome {
    Accepted(Welcome),
    Rejected(RejectReason),
}

#[derive(Default)]
struct ClientStats {
    snapshots: u64,
    full_snapshots: u64,
    delta_snapshots: u64,
    movement_commands: u64,
    movement_acks: u64,
    options_updates: u64,
    ready_commands: u64,
    ready_observed: bool,
    clean_disconnect: bool,
    last_acked_cmd_seq: u32,
}

#[derive(Clone, Default)]
struct AppliedSnapshot {
    spawn_count: Option<SpawnCount>,
    server_tick: u32,
    acked_cmd_seq: u32,
    local_player: Option<LocalPlayerSnap>,
    roster: HashMap<SlotId, PlayerRosterEntry>,
    movers: HashMap<usize, MoverPose>,
    projectiles: HashMap<u32, Projectile>,
    visibility: Vec<bool>,
    dynamic_models: HashMap<u32, qf_protocol::DynamicModelSnap>,
    gametype_hud: Option<GametypeHudWire>,
}

struct ClientResult {
    rejection: Option<RejectReason>,
    accepted: bool,
    stats: ClientStats,
}

const READY_GATE_TIMEOUT: Duration = Duration::from_secs(1);

struct ReadyGateState {
    registered: HashSet<u8>,
    deadline: Option<Instant>,
    released: bool,
}

struct ReadyGate {
    target: usize,
    state: Mutex<ReadyGateState>,
    changed: Condvar,
}

impl ReadyGate {
    fn new(target: usize) -> Self {
        Self {
            target,
            state: Mutex::new(ReadyGateState {
                registered: HashSet::new(),
                deadline: None,
                released: false,
            }),
            changed: Condvar::new(),
        }
    }

    fn wait_until_ready(&self, slot: u8) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());

        if state.released {
            return;
        }
        if state.registered.insert(slot) && state.registered.len() >= self.target {
            state.released = true;
            self.changed.notify_all();
            return;
        }
        if state.deadline.is_none() {
            state.deadline = Some(Instant::now() + READY_GATE_TIMEOUT);
        }

        loop {
            if state.released || state.registered.len() >= self.target {
                state.released = true;
                self.changed.notify_all();
                return;
            }
            let Some(deadline) = state.deadline else {
                return;
            };
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                state.released = true;
                self.changed.notify_all();
                return;
            }
            let (next, _) = self
                .changed
                .wait_timeout(state, remaining)
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            state = next;
        }
    }
}
struct EventState<'a> {
    server_spawn_count: &'a mut Option<SpawnCount>,
    begin_sent: &'a mut bool,
    toggle_sent: &'a mut bool,
    options_before_toggle: &'a mut usize,
    snapshots: &'a mut HashMap<u32, AppliedSnapshot>,
    stats: &'a mut ClientStats,
}

fn main() {
    if let Err(error) = run() {
        eprintln!("qf-swarm: {error}");
        std::process::exit(1);
    }
}

fn run() -> Result<(), String> {
    let args = Args::parse();
    let mut sockets = Vec::with_capacity(args.clients);
    for _ in 0..args.clients {
        let local_bind = if args.connect.is_ipv6() {
            "[::]:0"
        } else {
            "0.0.0.0:0"
        };
        let socket = UdpSocket::bind(local_bind)
            .map_err(|error| format!("cannot bind client UDP socket: {error}"))?;
        socket
            .set_nonblocking(true)
            .map_err(|error| format!("cannot configure client UDP socket: {error}"))?;
        sockets.push(socket);
    }

    let ready_gate = if args.expect_rejection.is_none() {
        Some(Arc::new(ReadyGate::new(args.clients)))
    } else {
        None
    };

    let barrier = Arc::new(Barrier::new(args.clients + 1));
    let mut workers = Vec::with_capacity(args.clients);
    for (index, socket) in sockets.into_iter().enumerate() {
        let barrier = Arc::clone(&barrier);
        let connect = args.connect;
        let password = args.password.clone();
        let duration = Duration::from_millis(args.duration_ms);
        let expectation = args.expect_rejection;
        let ready_gate = ready_gate.clone();
        workers.push(thread::spawn(move || {
            barrier.wait();
            run_client(
                socket,
                connect,
                index,
                password,
                duration,
                expectation,
                ready_gate,
            )
        }));
    }
    barrier.wait();

    let mut results = Vec::with_capacity(workers.len());
    for worker in workers {
        let result = worker
            .join()
            .map_err(|_| "a client worker panicked".to_owned())??;
        results.push(result);
    }

    let rejected = results
        .iter()
        .filter(|result| result.rejection.is_some())
        .count();
    let accepted = results.iter().filter(|result| result.accepted).count();
    match args.expect_rejection {
        None if accepted != args.clients || rejected != 0 => {
            return Err(format!(
                "expected {} active clients; got {accepted} active and {rejected} rejected",
                args.clients
            ));
        }
        Some(ExpectedRejection::BadPassword)
            if rejected != args.clients
                || results
                    .iter()
                    .any(|result| result.rejection != Some(RejectReason::BadPassword)) =>
        {
            return Err(format!(
                "expected BadPassword from all {} clients; got {rejected} rejection(s) and {accepted} accepted",
                args.clients
            ));
        }
        Some(ExpectedRejection::ServerFull)
            if !results
                .iter()
                .any(|result| result.rejection == Some(RejectReason::ServerFull)) =>
        {
            return Err(format!(
                "expected at least one ServerFull rejection; got {accepted} accepted and {rejected} rejected"
            ));
        }
        _ => {}
    }

    let snapshots: u64 = results.iter().map(|result| result.stats.snapshots).sum();
    let full: u64 = results
        .iter()
        .map(|result| result.stats.full_snapshots)
        .sum();
    let delta: u64 = results
        .iter()
        .map(|result| result.stats.delta_snapshots)
        .sum();
    let commands: u64 = results
        .iter()
        .map(|result| result.stats.movement_commands)
        .sum();
    let acks: u64 = results
        .iter()
        .map(|result| result.stats.movement_acks)
        .sum();
    let options: u64 = results
        .iter()
        .map(|result| result.stats.options_updates)
        .sum();
    let ready_sent: u64 = results
        .iter()
        .map(|result| result.stats.ready_commands)
        .sum();
    let ready_seen = results
        .iter()
        .filter(|result| result.stats.ready_observed)
        .count();
    let disconnected = results
        .iter()
        .filter(|result| result.stats.clean_disconnect)
        .count();
    println!(
        "clients={} active={} rejected={} snapshots={} full={} delta={} options={} ready_sent={} ready_seen={} movement={} movement_acks={} clean_disconnects={}",
        args.clients,
        accepted,
        rejected,
        snapshots,
        full,
        delta,
        options,
        ready_sent,
        ready_seen,
        commands,
        acks,
        disconnected
    );
    Ok(())
}

fn run_client(
    socket: UdpSocket,
    server: SocketAddr,
    index: usize,
    password: Option<String>,
    duration: Duration,
    expectation: Option<ExpectedRejection>,
    ready_gate: Option<Arc<ReadyGate>>,
) -> Result<ClientResult, String> {
    let connected_at = Instant::now();
    let outcome = handshake(&socket, server, index, password.clone(), connected_at)?;
    match outcome {
        ConnectOutcome::Rejected(reason) => {
            if expectation.is_none_or(|expected| reason != expected.reason()) {
                return Err(format!(
                    "client {index} was rejected with unexpected reason {reason:?}"
                ));
            }
            Ok(ClientResult {
                rejection: Some(reason),
                accepted: false,
                stats: ClientStats::default(),
            })
        }
        ConnectOutcome::Accepted(welcome) => {
            if expectation == Some(ExpectedRejection::BadPassword) {
                send_disconnect(&socket, server, welcome);
                return Err(format!(
                    "client {index} connected despite --expect-rejection bad-password"
                ));
            }
            let strict = expectation.is_none();
            let stats = run_session(
                &socket,
                server,
                welcome,
                duration,
                connected_at,
                strict,
                ready_gate,
            )?;
            Ok(ClientResult {
                rejection: None,
                accepted: true,
                stats,
            })
        }
    }
}

fn handshake(
    socket: &UdpSocket,
    server: SocketAddr,
    index: usize,
    password: Option<String>,
    started: Instant,
) -> Result<ConnectOutcome, String> {
    let mut nonce_bytes = [0_u8; 8];
    getrandom::fill(&mut nonce_bytes)
        .map_err(|error| format!("cannot generate client nonce: {error}"))?;
    let nonce = u64::from_ne_bytes(nonce_bytes).max(1);
    let hello = HandshakeMsg::Hello {
        client_nonce: nonce,
        version: qf_protocol::types::PROTOCOL_VERSION,
        name: format!("qf-swarm-{}", index + 1),
    };
    let connect = HandshakeMsg::Connect {
        client_nonce: nonce,
        server_challenge: 1,
        user_info: vec![("name".into(), format!("qf-swarm-{}", index + 1))],
        password,
        initial_team: Some(Team::Alpha),
    };
    let mut handshake = ClientHandshake::new(MonoTime::ZERO, hello, connect)
        .map_err(|error| format!("cannot initialize client handshake: {error}"))?;
    let deadline = started + Duration::from_secs(6);
    let mut buffer = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut outgoing = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    loop {
        let now = MonoTime(started.elapsed());
        if let Some(message) = handshake
            .poll_transmit(now)
            .map_err(|error| format!("client handshake timer failed: {error}"))?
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
                &mut outgoing,
            )
            .map_err(|error| format!("cannot encode handshake: {error}"))?;
            socket
                .send_to(&outgoing[..length], server)
                .map_err(|error| format!("cannot send handshake: {error}"))?;
        }
        loop {
            match socket.recv_from(&mut buffer) {
                Ok((length, peer)) if peer == server => {
                    let Ok((_, message)) = decode_handshake_datagram(&buffer[..length], None)
                    else {
                        continue;
                    };
                    if handshake.handle(now, &message).is_err() {
                        continue;
                    }
                }
                Ok(_) => continue,
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => break,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(format!("cannot receive handshake: {error}")),
            }
        }
        match handshake.status() {
            HandshakeStatus::Complete(message) => {
                let HandshakeMsg::Welcome {
                    client_id,
                    slot,
                    session_token,
                    sim_hz,
                    snapshot_hz,
                } = message
                else {
                    return Err("handshake completed without Welcome".into());
                };
                if sim_hz == 0 || !(1..=125).contains(&snapshot_hz) {
                    return Err("server Welcome contains invalid rates".into());
                }
                return Ok(ConnectOutcome::Accepted(Welcome {
                    client_id,
                    slot,
                    session_token,
                    sim_hz,
                }));
            }
            HandshakeStatus::Rejected { reason, .. } => {
                return Ok(ConnectOutcome::Rejected(reason));
            }
            HandshakeStatus::TimedOut => return Err("server handshake timed out".into()),
            _ if Instant::now() >= deadline => {
                return Err("server handshake exceeded six seconds".into());
            }
            _ => thread::sleep(Duration::from_millis(2)),
        }
    }
}

fn run_session(
    socket: &UdpSocket,
    server: SocketAddr,
    welcome: Welcome,
    duration: Duration,
    started: Instant,
    strict: bool,
    ready_gate: Option<Arc<ReadyGate>>,
) -> Result<ClientStats, String> {
    let mut endpoint = SessionEndpoint::<C2SReliable, S2CReliable>::new(
        welcome.session_token,
        MonoTime(started.elapsed()),
    );
    let mut server_spawn_count = None;
    let mut begin_sent = false;
    let mut toggle_sent = false;
    let mut options_before_toggle = 0;
    let movement_period = Duration::from_secs_f64(1.0 / f64::from(welcome.sim_hz));
    let mut movement_sent_at = Instant::now();
    let mut next_cmd_seq = 0_u32;
    let mut client_tick = 0_u32;
    let mut snapshots = HashMap::<u32, AppliedSnapshot>::new();
    let mut stats = ClientStats::default();
    let mut active_since = None;
    let mut buffer = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let mut outgoing = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let max_wait = started + Duration::from_secs(12) + duration;

    loop {
        let now = MonoTime(started.elapsed());
        loop {
            match socket.recv_from(&mut buffer) {
                Ok((length, peer)) if peer == server => {
                    if let Ok((_, message)) = decode_handshake_datagram(
                        &buffer[..length],
                        Some(welcome.session_token.get()),
                    ) {
                        if let HandshakeMsg::Disconnected { client_id, .. } = message
                            && client_id == welcome.client_id
                        {
                            return Err(
                                "server disconnected the client before test completion".into()
                            );
                        }
                        continue;
                    }
                    let events = endpoint
                        .handle_datagram(now, &buffer[..length])
                        .map_err(|error| format!("invalid server session datagram: {error}"))?;
                    handle_events(
                        events,
                        welcome,
                        EventState {
                            server_spawn_count: &mut server_spawn_count,
                            begin_sent: &mut begin_sent,
                            toggle_sent: &mut toggle_sent,
                            options_before_toggle: &mut options_before_toggle,
                            snapshots: &mut snapshots,
                            stats: &mut stats,
                        },
                        &mut endpoint,
                        ready_gate.as_deref(),
                    )?;
                    if server_spawn_count.is_some() && active_since.is_none() {
                        active_since = Some(Instant::now());
                    }
                }
                Ok(_) => continue,
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => break,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(format!("cannot receive server session: {error}")),
            }
        }

        let mut body = None;
        if server_spawn_count.is_some()
            && begin_sent
            && movement_sent_at.elapsed() >= movement_period
        {
            next_cmd_seq = next_cmd_seq.wrapping_add(1);
            client_tick = client_tick.wrapping_add(1);
            body = Some(UnreliableBody::UserCmdBatch(UserCmdBatch {
                cmds: vec![UserCmd {
                    cmd_seq: next_cmd_seq,
                    client_tick,
                    walk: WalkCommand {
                        forward: 0.65,
                        view_angles: ViewAngles {
                            yaw: ((index_seed(welcome) + u64::from(client_tick % 360)) % 360)
                                as f32,
                            ..ViewAngles::default()
                        },
                        ..WalkCommand::default()
                    },
                    weapon: PlayerInput::default(),
                }],
            }));
        }
        let transmit = endpoint.poll_transmit(now, client_tick, body.as_ref(), &mut outgoing);
        let length = match transmit {
            Ok(length) => length,
            Err(qf_protocol::ProtocolError::BufferFull) if body.is_some() => endpoint
                .poll_transmit(now, client_tick, None, &mut outgoing)
                .map_err(|error| format!("cannot transmit client session: {error}"))?,
            Err(error) => return Err(format!("cannot encode client session: {error}")),
        };
        if let Some(length) = length {
            socket
                .send_to(&outgoing[..length], server)
                .map_err(|error| format!("cannot send client session: {error}"))?;
            if body.is_some() {
                stats.movement_commands = stats.movement_commands.saturating_add(1);
                movement_sent_at = Instant::now();
            }
        }

        let duration_elapsed = active_since.is_some_and(|at| at.elapsed() >= duration);
        if duration_elapsed {
            break;
        }
        if Instant::now() >= max_wait {
            return Err("timed out waiting for ServerData/session activation".into());
        }
        thread::sleep(Duration::from_millis(2));
    }

    if strict {
        if server_spawn_count.is_none() || !begin_sent {
            return Err("client did not complete ServerData/Begin".into());
        }
        if stats.options_updates == 0 || !toggle_sent || stats.movement_commands == 0 {
            return Err(format!(
                "client did not complete options/ready/movement (options={}, ready={}, movement={})",
                stats.options_updates, stats.ready_commands, stats.movement_commands
            ));
        }
        if stats.snapshots == 0 || stats.full_snapshots == 0 {
            return Err(format!(
                "client received no reconstructable full snapshot (snapshots={}, full={})",
                stats.snapshots, stats.full_snapshots
            ));
        }
        if stats.movement_acks == 0 {
            return Err("server snapshots did not acknowledge any movement command".into());
        }
    }
    stats.clean_disconnect = send_disconnect(socket, server, welcome);
    if strict && !stats.clean_disconnect {
        return Err("server did not confirm the clean Disconnect".into());
    }
    Ok(stats)
}

fn handle_events(
    events: DriverEvents<S2CReliable>,
    welcome: Welcome,
    state: EventState<'_>,
    endpoint: &mut SessionEndpoint<C2SReliable, S2CReliable>,
    ready_gate: Option<&ReadyGate>,
) -> Result<(), String> {
    let EventState {
        server_spawn_count,
        begin_sent,
        toggle_sent,
        options_before_toggle,
        snapshots,
        stats,
    } = state;
    for message in events.reliable {
        match message {
            S2CReliable::ServerData {
                spawn_count,
                gametype: _,
                flags: _,
                map_name,
                map_entry,
                map_sha256: _,
                content_manifest,
                content_http_url,
                server_info: _,
                max_clients,
                local_slot,
                options_schema,
            } => {
                if map_name.trim().is_empty() || map_entry.trim().is_empty() {
                    return Err("ServerData has an empty map name or entry".into());
                }
                if !(1..=64).contains(&max_clients) || local_slot != welcome.slot {
                    return Err("ServerData has invalid client capacity or local slot".into());
                }
                if options_schema
                    .iter()
                    .any(|option| option.id.trim().is_empty())
                {
                    return Err("ServerData contains an option with an empty id".into());
                }
                for pak in content_manifest {
                    if pak.pak_name.is_empty() || !pak.pak_name.ends_with(".pk3") {
                        return Err("ServerData contains an invalid content manifest entry".into());
                    }
                }
                if let Some(url) = content_http_url
                    && (!(url.starts_with("http://") || url.starts_with("https://"))
                        || url.contains("0.0.0.0")
                        || url.contains("[::]"))
                {
                    return Err("ServerData advertises an unusable content URL".into());
                }
                if *server_spawn_count != Some(spawn_count) {
                    *server_spawn_count = Some(spawn_count);
                    endpoint
                        .queue_reliable(&C2SReliable::Begin { spawn_count })
                        .map_err(|error| format!("cannot queue Begin: {error}"))?;
                    *begin_sent = true;
                }
            }
            S2CReliable::OptionsStatus { values: _ } => {
                stats.options_updates = stats.options_updates.saturating_add(1);
                if !*toggle_sent {
                    *options_before_toggle = options_before_toggle.saturating_add(1);
                    if let Some(gate) = ready_gate {
                        gate.wait_until_ready(welcome.slot.as_u8());
                    }
                    endpoint
                        .queue_reliable(&C2SReliable::ToggleReady)
                        .map_err(|error| format!("cannot queue ready toggle: {error}"))?;
                    *toggle_sent = true;
                    stats.ready_commands = stats.ready_commands.saturating_add(1);
                }
            }
            S2CReliable::ServerPrint { .. } | S2CReliable::ServerInfoUpdate { .. } => {}
            S2CReliable::Events { .. } => {}
        }
    }
    if let Some(UnreliableBody::Snapshot(packet)) = events.unreliable {
        let is_full = packet.base_tick.is_none();
        if *server_spawn_count != Some(packet.spawn_count) {
            return Err("snapshot spawn_count does not match ServerData".into());
        }
        let Some(applied) = apply_snapshot(packet, snapshots)? else {
            endpoint
                .queue_reliable(&C2SReliable::RequestFullSnapshot)
                .map_err(|error| format!("cannot request a full snapshot: {error}"))?;
            return Ok(());
        };
        if !applied.roster.contains_key(&welcome.slot) {
            return Err("reconstructed snapshot is missing the local player roster entry".into());
        }
        if applied.roster.contains_key(&welcome.slot) {
            stats.ready_observed |= applied
                .local_player
                .as_ref()
                .is_some_and(|local| local.is_ready);
        }
        if applied.acked_cmd_seq != 0
            && (stats.last_acked_cmd_seq == 0
                || sequence_is_newer(applied.acked_cmd_seq, stats.last_acked_cmd_seq))
        {
            stats.movement_acks = stats.movement_acks.saturating_add(1);
            stats.last_acked_cmd_seq = applied.acked_cmd_seq;
        }
        if applied.spawn_count != *server_spawn_count {
            return Err("reconstructed snapshot changed spawn_count".into());
        }
        // The base marker is checked before application; the stored tick is authoritative.
        if is_full {
            stats.full_snapshots = stats.full_snapshots.saturating_add(1);
        } else {
            stats.delta_snapshots = stats.delta_snapshots.saturating_add(1);
        }
        stats.snapshots = stats.snapshots.saturating_add(1);
    }
    Ok(())
}

fn apply_snapshot(
    packet: SnapshotPacket,
    snapshots: &mut HashMap<u32, AppliedSnapshot>,
) -> Result<Option<AppliedSnapshot>, String> {
    let full = packet.base_tick.is_none();
    let mut state = if let Some(base_tick) = packet.base_tick {
        let Some(base) = snapshots.get(&base_tick) else {
            return Ok(None);
        };
        base.clone()
    } else {
        AppliedSnapshot::default()
    };

    for slot in packet.roster_removed {
        state.roster.remove(&slot);
    }
    for entry in packet.roster_upserts {
        let mut entry = entry;
        let old = state.roster.get(&entry.slot);
        if entry.name.is_none() {
            let Some(name) = old.and_then(|old| old.name.clone()) else {
                return Err("delta roster name has no base".into());
            };
            entry.name = Some(name);
        }
        if let (Some(old_pose), Some(pose)) =
            (old.and_then(|old| old.pose.as_ref()), entry.pose.as_mut())
            && matches!(pose.inventory, InventoryWire::Unchanged)
        {
            pose.inventory = old_pose.inventory.clone();
        }
        state.roster.insert(entry.slot, entry);
    }
    for id in packet.movers_removed {
        state.movers.remove(&usize::try_from(id).unwrap());
    }
    for mover in packet.movers {
        state.movers.insert(mover.entity, mover);
    }
    for id in packet.projectiles_removed {
        state.projectiles.remove(&id);
    }
    for projectile in packet.projectiles_upserted {
        state.projectiles.insert(projectile.id, projectile);
    }
    match packet.entity_visibility {
        qf_protocol::EntityVisibilityWire::FullBitset { lump_count, bits } => {
            let expected = usize::from(lump_count).div_ceil(8);
            if bits.len() != expected {
                return Err("snapshot visibility bitset has an invalid length".into());
            }
            if lump_count % 8 != 0
                && bits.last().is_some_and(|last| {
                    let used = lump_count % 8;
                    *last & !((1_u8 << used) - 1) != 0
                })
            {
                return Err("snapshot visibility bitset has nonzero padding".into());
            }
            state.visibility = (0..usize::from(lump_count))
                .map(|index| bits[index / 8] & (1 << (index % 8)) != 0)
                .collect();
        }
        qf_protocol::EntityVisibilityWire::Delta(changes) => {
            for (index, visible) in changes {
                let Some(slot) = state.visibility.get_mut(usize::from(index)) else {
                    return Err("snapshot visibility delta references an unknown lump".into());
                };
                *slot = visible;
            }
        }
    }
    for id in packet.dynamic_models_removed {
        state.dynamic_models.remove(&id);
    }
    for model in packet.dynamic_models_upserted {
        state.dynamic_models.insert(model.id, model);
    }
    let mut local_player = packet.local_player;
    if matches!(local_player.inventory, InventoryWire::Unchanged) {
        local_player.inventory = state
            .local_player
            .as_ref()
            .map(|local| local.inventory.clone())
            .ok_or_else(|| "delta local inventory has no base".to_owned())?;
    }
    state.spawn_count = Some(packet.spawn_count);
    state.server_tick = packet.server_tick;
    state.acked_cmd_seq = packet.acked_cmd_seq;
    state.local_player = Some(local_player);
    if packet.gametype_hud.is_some() || full {
        state.gametype_hud = packet.gametype_hud;
    }
    snapshots.insert(state.server_tick, state.clone());
    if snapshots.len() > 257
        && let Some(oldest) = snapshots.keys().copied().min()
    {
        snapshots.remove(&oldest);
    }
    Ok(Some(state))
}

fn send_disconnect(socket: &UdpSocket, server: SocketAddr, welcome: Welcome) -> bool {
    const RETRY_INTERVAL: Duration = Duration::from_millis(50);
    const CONFIRM_TIMEOUT: Duration = Duration::from_secs(2);

    let message = HandshakeMsg::Disconnect {
        client_id: welcome.client_id,
        session_token: welcome.session_token,
    };
    let mut bytes = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    let Ok(length) = encode_handshake_datagram(
        PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: welcome.session_token.get(),
            tick: 0,
        },
        &message,
        &mut bytes,
    ) else {
        return false;
    };

    let deadline = Instant::now() + CONFIRM_TIMEOUT;
    let mut next_send = Instant::now();
    let mut buffer = [0_u8; qf_protocol::types::MAX_DATAGRAM];
    while Instant::now() < deadline {
        let now = Instant::now();
        if now >= next_send {
            match socket.send_to(&bytes[..length], server) {
                Ok(_) => {}
                Err(error)
                    if matches!(
                        error.kind(),
                        std::io::ErrorKind::WouldBlock
                            | std::io::ErrorKind::Interrupted
                            | std::io::ErrorKind::ConnectionReset
                    ) => {}
                Err(_) => return false,
            }
            next_send = now + RETRY_INTERVAL;
        }

        loop {
            match socket.recv_from(&mut buffer) {
                Ok((length, peer)) if peer == server => {
                    if let Ok((
                        _,
                        HandshakeMsg::Disconnected {
                            client_id, reason, ..
                        },
                    )) = decode_handshake_datagram(
                        &buffer[..length],
                        Some(welcome.session_token.get()),
                    ) && client_id == welcome.client_id
                        && reason == DisconnectReason::ClientQuit
                    {
                        return true;
                    }
                }
                Ok(_) => {}
                Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => break,
                Err(error)
                    if matches!(
                        error.kind(),
                        std::io::ErrorKind::Interrupted | std::io::ErrorKind::ConnectionReset
                    ) =>
                {
                    continue;
                }
                Err(_) => return false,
            }
        }
        thread::sleep(Duration::from_millis(2));
    }
    false
}

fn index_seed(welcome: Welcome) -> u64 {
    u64::from(welcome.client_id.get()) + u64::from(welcome.slot.as_u8()) * 17
}

#[cfg(test)]
mod tests {
    use super::{ReadyGate, parse_clients};
    use std::{sync::Arc, thread};

    #[test]
    fn client_count_parser_enforces_inclusive_range() {
        assert_eq!(parse_clients("1"), Ok(1));
        assert_eq!(parse_clients("64"), Ok(64));
        assert!(parse_clients("0").is_err());
        assert!(parse_clients("65").is_err());
        assert!(parse_clients("not-a-number").is_err());
    }

    #[test]
    fn ready_gate_releases_after_all_clients_register() {
        let gate = Arc::new(ReadyGate::new(2));
        let first = Arc::clone(&gate);
        let second = Arc::clone(&gate);

        let first_thread = thread::spawn(move || first.wait_until_ready(1));
        let second_thread = thread::spawn(move || second.wait_until_ready(2));

        first_thread.join().expect("first gate waiter panicked");
        second_thread.join().expect("second gate waiter panicked");
    }
}
