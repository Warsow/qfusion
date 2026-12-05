// Cross-Area5 prerequisite: Area5's UI/render-side network consumer is outside
// this area-4-only checkout; the virtual peers below are real qf_protocol endpoints.
mod common;

use std::collections::{BTreeMap, VecDeque};
use std::net::SocketAddr;
use std::num::NonZeroU32;
use std::time::Duration;

use common::{SyntheticWorld, bomb_map, simple_map, test_match, walk, world_models};
use qf_content::bsp::entities::Entity;
use qf_math::Vec3;
use qf_protocol::driver::UnreliableBody;
use qf_protocol::{
    C2SReliable, ClientHandshake, GametypeHudWire, GametypeWire, HandshakeMsg, InventoryWire,
    MonoTime, PacketHeader, PacketKind, PrintKind, S2CReliable, ServerFlags, SessionEndpoint,
    SessionToken, SlotId, SpawnCount, TeamChoiceWire, UserCmd, UserCmdBatch,
    decode_handshake_datagram, encode_handshake_datagram,
};
use qf_server::bot::RhaiBotHost;
use qf_server::gametype::{BOMB_SCRIPT, FREEPLAY_SCRIPT};
use qf_server::net::{ActiveSessions, NetConfig, ServerCore};
use qf_server::{ServerMatch, SlotKind};
use qf_sim::combat::{Inventory, PlayerInput, Team, WeaponId, WeaponState};
use qf_sim::movement::walk::WalkCommand;

// 100ms each way; 8ms frame stepping bounds delivery quantization below one sim step.
const ONE_WAY_MS: u64 = 100;
const STEP_MS: u64 = 8;

#[derive(Clone, Copy)]
struct LossProfile {
    loss_percent: u64,
    jitter_ms: i64,
    duplicate_modulus: u64,
}

impl LossProfile {
    const CLEAN: Self = Self {
        loss_percent: 0,
        jitter_ms: 0,
        duplicate_modulus: 0,
    };
    const SEEDED_IMPAIRED: Self = Self {
        loss_percent: 3,
        jitter_ms: 24,
        duplicate_modulus: 31,
    };
}

#[derive(Default)]
struct RouterStats {
    dropped: usize,
    duplicated: usize,
    reordered: usize,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Destination {
    Server,
    Client,
}

struct Transit {
    destination: Destination,
    address: SocketAddr,
    ready_ms: u64,
    order: u64,
    bytes: Vec<u8>,
}

struct SeededRouter {
    seed: u64,
    profile: LossProfile,
    pending: Vec<Transit>,
    last_due: BTreeMap<(Destination, SocketAddr), u64>,
    next_order: u64,
    stats: RouterStats,
}

impl SeededRouter {
    fn new(seed: u64, profile: LossProfile) -> Self {
        Self {
            seed,
            profile,
            pending: Vec::new(),
            last_due: BTreeMap::new(),
            next_order: 0,
            stats: RouterStats::default(),
        }
    }

    fn random(&mut self) -> u64 {
        self.seed = self
            .seed
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        self.seed
    }

    fn enqueue(
        &mut self,
        destination: Destination,
        address: SocketAddr,
        bytes: &[u8],
        now_ms: u64,
    ) {
        let draw = self.random();
        if draw % 100 < self.profile.loss_percent {
            self.stats.dropped += 1;
            return;
        }
        let jitter = if self.profile.jitter_ms == 0 {
            0
        } else {
            (draw % (2 * self.profile.jitter_ms as u64 + 1)) as i64 - self.profile.jitter_ms
        };
        let delay = (ONE_WAY_MS as i64 + jitter).max(1) as u64;
        let ready_ms = now_ms + delay;
        let key = (destination, address);
        if self.last_due.get(&key).is_some_and(|last| ready_ms < *last) {
            self.stats.reordered += 1;
        }
        self.last_due.insert(key, ready_ms);
        self.push(destination, address, ready_ms, bytes.to_vec());

        if self.profile.duplicate_modulus != 0
            && draw.is_multiple_of(self.profile.duplicate_modulus)
        {
            self.stats.duplicated += 1;
            self.push(destination, address, ready_ms, bytes.to_vec());
        }
    }

    fn push(
        &mut self,
        destination: Destination,
        address: SocketAddr,
        ready_ms: u64,
        bytes: Vec<u8>,
    ) {
        let order = self.next_order;
        self.next_order = self.next_order.wrapping_add(1);
        self.pending.push(Transit {
            destination,
            address,
            ready_ms,
            order,
            bytes,
        });
    }

    fn drain_ready(&mut self, now_ms: u64) -> Vec<Transit> {
        let mut ready = Vec::new();
        let mut pending = Vec::with_capacity(self.pending.len());
        for packet in self.pending.drain(..) {
            if packet.ready_ms <= now_ms {
                ready.push(packet);
            } else {
                pending.push(packet);
            }
        }
        self.pending = pending;
        ready.sort_by_key(|packet| (packet.ready_ms, packet.order));
        ready
    }
}

struct Client {
    address: SocketAddr,
    team: Team,
    nonce: u64,
    name: String,
    handshake: Option<ClientHandshake>,
    endpoint: Option<SessionEndpoint<C2SReliable, S2CReliable>>,
    slot: Option<SlotId>,
    client_id: Option<qf_protocol::ClientId>,
    token: Option<SessionToken>,
    spawn: SpawnCount,
    next_command: u32,
    pending_commands: VecDeque<UserCmd>,
    drive: Option<(WalkCommand, PlayerInput)>,
    snapshots: Vec<qf_protocol::SnapshotPacket>,
    reliable: Vec<S2CReliable>,
    received_disconnect: bool,
}

impl Client {
    fn new(
        address: SocketAddr,
        team: Team,
        nonce: u64,
        name: String,
        spawn: SpawnCount,
        now: MonoTime,
    ) -> Self {
        let hello = HandshakeMsg::Hello {
            client_nonce: nonce,
            version: qf_protocol::types::PROTOCOL_VERSION,
            name: name.clone(),
        };
        let connect = HandshakeMsg::Connect {
            client_nonce: nonce,
            server_challenge: 1,
            user_info: vec![("name".into(), name.clone())],
            password: None,
            initial_team: Some(team),
        };
        Self {
            address,
            team,
            nonce,
            name,
            handshake: Some(ClientHandshake::new(now, hello, connect).unwrap()),
            endpoint: None,
            slot: None,
            client_id: None,
            token: None,
            spawn,
            next_command: 1,
            pending_commands: VecDeque::new(),
            drive: None,
            snapshots: Vec::new(),
            reliable: Vec::new(),
            received_disconnect: false,
        }
    }

    fn queue_reliable(&mut self, message: C2SReliable) {
        self.endpoint
            .as_mut()
            .expect("session established")
            .queue_reliable(&message)
            .expect("queue reliable client message");
    }

    fn begin_reconnect(&mut self, nonce: u64, now: MonoTime) {
        self.nonce = nonce;
        self.handshake = Some(
            ClientHandshake::new(
                now,
                HandshakeMsg::Hello {
                    client_nonce: nonce,
                    version: qf_protocol::types::PROTOCOL_VERSION,
                    name: self.name.clone(),
                },
                HandshakeMsg::Connect {
                    client_nonce: nonce,
                    server_challenge: 1,
                    user_info: vec![("name".into(), self.name.clone())],
                    password: None,
                    initial_team: Some(self.team),
                },
            )
            .unwrap(),
        );
        self.endpoint = None;
        self.slot = None;
        self.client_id = None;
        self.token = None;
        self.received_disconnect = false;
        self.pending_commands.clear();
    }
}

struct VirtualNet {
    core: ServerCore,
    router: SeededRouter,
    clients: Vec<Client>,
    now_ms: u64,
    spawn: SpawnCount,
}

impl VirtualNet {
    fn new(
        mut game: ServerMatch,
        seed: u64,
        profile: LossProfile,
        cheats: bool,
        gametype: GametypeWire,
    ) -> Self {
        // Commit configured bots before ServerCore snapshots occupied slots.
        game.tick(&[]).unwrap();
        let spawn = SpawnCount(NonZeroU32::new(1).unwrap());
        let options_schema = game.options_schema().unwrap();
        let flags = ServerFlags {
            pure: false,
            cheats,
            instagib: false,
        };
        let server_data = S2CReliable::ServerData {
            spawn_count: spawn,
            gametype,
            flags,
            map_name: "virtual-net".into(),
            map_entry: "maps/virtual-net.bsp".into(),
            map_sha256: [0; 32],
            content_manifest: Vec::new(),
            content_http_url: None,
            server_info: vec![("name".into(), "seeded test server".into())],
            max_clients: 8,
            local_slot: SlotId::new(0).unwrap(),
            options_schema,
        };
        let core = ServerCore::new(
            NetConfig {
                bind: "127.0.0.1:27910".parse().unwrap(),
                spawn_count: spawn,
                snapshot_hz: 125,
                password: None,
                server_data,
                cookie_secret: [0x61; 16],
                token_seed: [0x37; 32],
            },
            game,
            ActiveSessions::default(),
        )
        .unwrap();
        Self {
            core,
            router: SeededRouter::new(seed, profile),
            clients: Vec::new(),
            now_ms: 0,
            spawn,
        }
    }

    fn now(&self) -> MonoTime {
        MonoTime(Duration::from_millis(self.now_ms))
    }

    fn add_client(&mut self, index: usize, team: Team, name: &str) {
        let address: SocketAddr = format!("127.0.0.1:{}", 31_000 + index).parse().unwrap();
        let nonce = 0xC0FFEE + index as u64 + (self.now_ms << 8);
        self.clients.push(Client::new(
            address,
            team,
            nonce,
            name.into(),
            self.spawn,
            self.now(),
        ));
    }

    fn reconnect_client(&mut self, index: usize, nonce: u64) {
        let now = self.now();
        self.clients[index].begin_reconnect(nonce, now);
    }

    fn queue_reliable(&mut self, index: usize, message: C2SReliable) {
        self.clients[index].queue_reliable(message);
    }

    fn set_drive(&mut self, index: usize, walk: WalkCommand, weapon: PlayerInput) {
        self.clients[index].drive = Some((walk, weapon));
    }

    fn queue_commands(&mut self, index: usize, commands: impl IntoIterator<Item = UserCmd>) {
        self.clients[index].pending_commands.extend(commands);
    }

    fn latest_ack(&self, index: usize) -> Option<u32> {
        self.clients[index]
            .snapshots
            .last()
            .map(|snapshot| snapshot.acked_cmd_seq)
    }

    fn local_inventory(&self, index: usize) -> Option<Inventory> {
        let slot = self.clients.get(index)?.slot?;
        self.core
            .game()
            .frame(None)
            .ok()?
            .locals
            .into_iter()
            .find_map(|(owner, player)| {
                if owner != slot {
                    return None;
                }
                match player.inventory {
                    InventoryWire::Present(inventory) => Some(inventory),
                    InventoryWire::Absent | InventoryWire::Unchanged => None,
                }
            })
    }

    fn wait_inventory_ready(&mut self, index: usize) {
        self.wait_until(500, |net| {
            net.local_inventory(index)
                .is_some_and(|inventory| inventory.state() == WeaponState::Ready)
        });
    }

    fn send_client_session(&mut self, index: usize, body: Option<UnreliableBody>) {
        let now = self.now();
        let tick = self.core.game().published_tick();
        let address = self.clients[index].address;
        let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
        let length = self.clients[index]
            .endpoint
            .as_mut()
            .expect("session established")
            .poll_transmit(now, tick, body.as_ref(), &mut scratch)
            .expect("client endpoint transmit succeeds")
            .expect("test datagram has queued content");
        self.core
            .handle_datagram(now, address, &scratch[..length])
            .expect("server accepts the test datagram");
    }

    fn drain_core_outbound(&mut self) {
        let now = self.now();
        for _ in 0..512 {
            let Some(outbound) = self.core.poll_transmit(now).unwrap() else {
                break;
            };
            let Some(index) = self
                .clients
                .iter()
                .rposition(|client| client.address == outbound.addr)
            else {
                continue;
            };
            self.deliver_to_client(index, now, outbound.datagram.as_slice());
        }
    }

    fn disconnect(&mut self, index: usize) {
        let client = &self.clients[index];
        let message = HandshakeMsg::Disconnect {
            client_id: client.client_id.expect("client id from welcome"),
            session_token: client.token.expect("session token from welcome"),
        };
        let bytes = encode_client_handshake(&message);
        for attempt in 0..4 {
            self.router.enqueue(
                Destination::Server,
                client.address,
                &bytes,
                self.now_ms + attempt,
            );
        }
    }

    fn step(&mut self) {
        self.now_ms += STEP_MS;
        let now = self.now();
        self.core.tick(now).unwrap();

        for index in 0..self.clients.len() {
            if let Some(handshake) = self.clients[index].handshake.as_mut()
                && let Some(message) = handshake.poll_transmit(now).unwrap()
            {
                let bytes = encode_client_handshake(&message);
                self.router.enqueue(
                    Destination::Server,
                    self.clients[index].address,
                    &bytes,
                    self.now_ms,
                );
            }

            let client = &mut self.clients[index];
            let Some(endpoint) = client.endpoint.as_mut() else {
                continue;
            };
            if let Some((walk, weapon)) = client.drive {
                client.pending_commands.push_back(UserCmd {
                    cmd_seq: client.next_command,
                    client_tick: (self.now_ms / STEP_MS) as u32,
                    walk,
                    weapon,
                });
                client.next_command = client.next_command.wrapping_add(1);
            }
            let commands = client
                .pending_commands
                .iter()
                .take(4)
                .cloned()
                .collect::<Vec<_>>();
            let body = (!commands.is_empty()).then(|| {
                UnreliableBody::UserCmdBatch(UserCmdBatch {
                    cmds: commands.clone(),
                })
            });
            let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
            let result = endpoint.poll_transmit(
                now,
                self.core.game().published_tick(),
                body.as_ref(),
                &mut scratch,
            );
            let mut body_sent = body.is_some();
            let sent = match result {
                Ok(length) => length,
                Err(qf_protocol::ProtocolError::BufferFull) if body.is_some() => {
                    body_sent = false;
                    endpoint
                        .poll_transmit(now, self.core.game().published_tick(), None, &mut scratch)
                        .unwrap()
                }
                Err(error) => panic!("client endpoint transmit: {error}"),
            };
            if let Some(length) = sent {
                if body_sent && !commands.is_empty() {
                    for _ in 0..commands.len() {
                        client.pending_commands.pop_front();
                    }
                }
                self.router.enqueue(
                    Destination::Server,
                    client.address,
                    &scratch[..length],
                    self.now_ms,
                );
            }
        }

        for _ in 0..512 {
            let Some(outbound) = self.core.poll_transmit(now).unwrap() else {
                break;
            };
            self.router.enqueue(
                Destination::Client,
                outbound.addr,
                outbound.datagram.as_slice(),
                self.now_ms,
            );
        }

        for packet in self.router.drain_ready(self.now_ms) {
            match packet.destination {
                Destination::Server => self
                    .core
                    .handle_datagram(now, packet.address, &packet.bytes)
                    .unwrap(),
                Destination::Client => {
                    let index = self
                        .clients
                        .iter()
                        .rposition(|client| client.address == packet.address)
                        .expect("virtual route targets a known client");
                    self.deliver_to_client(index, now, &packet.bytes);
                }
            }
        }
    }

    fn deliver_to_client(&mut self, index: usize, now: MonoTime, bytes: &[u8]) {
        match qf_protocol::decode_header(bytes) {
            Ok(header) if header.kind == PacketKind::Handshake => {
                let expected_token = self.clients[index].token.map(|token| token.get());
                let Ok((_, message)) = decode_handshake_datagram(bytes, expected_token) else {
                    return;
                };
                let client = &mut self.clients[index];
                if let Some(handshake) = client.handshake.as_mut() {
                    let _ = handshake.handle(now, &message);
                }
                match message {
                    HandshakeMsg::Welcome {
                        client_id,
                        slot,
                        session_token,
                        ..
                    } if client.endpoint.is_none() => {
                        let mut endpoint = SessionEndpoint::new(session_token, now);
                        endpoint
                            .queue_reliable(&C2SReliable::Begin {
                                spawn_count: client.spawn,
                            })
                            .unwrap();
                        client.client_id = Some(client_id);
                        client.slot = Some(slot);
                        client.token = Some(session_token);
                        client.endpoint = Some(endpoint);
                        client.handshake = None;
                    }
                    HandshakeMsg::Disconnected { .. } => client.received_disconnect = true,
                    _ => {}
                }
            }
            Ok(header) if header.kind == PacketKind::Session => {
                let client = &mut self.clients[index];
                let Some(endpoint) = client.endpoint.as_mut() else {
                    return;
                };
                if let Ok(events) = endpoint.handle_datagram(now, bytes) {
                    client.reliable.extend(events.reliable);
                    match events.unreliable {
                        Some(UnreliableBody::Snapshot(packet)) => client.snapshots.push(packet),
                        Some(UnreliableBody::SnapshotFragment(_))
                        | None
                        | Some(UnreliableBody::UserCmdBatch(_)) => {}
                    }
                }
            }
            _ => {}
        }
    }

    fn wait_until(&mut self, max_steps: usize, mut predicate: impl FnMut(&Self) -> bool) {
        for _ in 0..max_steps {
            if predicate(self) {
                return;
            }
            self.step();
        }
        assert!(predicate(self), "virtual network condition timed out");
    }

    fn joined(&self, index: usize) -> bool {
        let Some(slot) = self.clients[index].slot else {
            return false;
        };
        self.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(local_slot, _)| *local_slot == slot)
                && self.core.game().slot_kind(slot) == SlotKind::Human
        })
    }

    fn wait_for_clients(&mut self, count: usize) {
        self.wait_until(2_000, |net| {
            let Ok(frame) = net.core.game().frame(None) else {
                return false;
            };
            net.clients.iter().take(count).all(|client| {
                client.endpoint.is_some()
                    && client.slot.is_some_and(|slot| {
                        net.core.game().slot_kind(slot) == SlotKind::Human
                            && frame.locals.iter().any(|(local, _)| *local == slot)
                    })
            })
        });
    }

    fn frame_hud(&self, slot: SlotId) -> Option<GametypeHudWire> {
        self.core
            .game()
            .frame(None)
            .ok()?
            .hud
            .into_iter()
            .find_map(|(owner, hud)| (owner == slot).then_some(hud))
    }

    fn bomb_hud(&self, slot: SlotId) -> Option<qf_protocol::BombHudWire> {
        match self.frame_hud(slot)? {
            GametypeHudWire::Bomb(hud) => Some(hud),
            GametypeHudWire::Freeplay { .. } => None,
        }
    }

    fn wait_bomb(
        &mut self,
        slot: SlotId,
        max_steps: usize,
        predicate: impl Fn(&qf_protocol::BombHudWire) -> bool,
    ) {
        self.wait_until(max_steps, |net| {
            net.bomb_hud(slot).is_some_and(|hud| predicate(&hud))
        });
    }

    fn snapshots_for(&self, index: usize) -> &[qf_protocol::SnapshotPacket] {
        &self.clients[index].snapshots
    }

    fn reliable_events(
        &self,
        index: usize,
    ) -> impl Iterator<Item = (u32, &qf_protocol::NetGameEvent)> {
        self.clients[index]
            .reliable
            .iter()
            .flat_map(|message| match message {
                S2CReliable::Events {
                    server_tick,
                    events,
                } => events
                    .iter()
                    .map(move |event| (*server_tick, event))
                    .collect::<Vec<_>>(),
                _ => Vec::new(),
            })
    }
}

fn encode_client_handshake(message: &HandshakeMsg) -> Vec<u8> {
    let token = match message {
        HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
        _ => 0,
    };
    let mut bytes = [0; qf_protocol::types::MAX_DATAGRAM];
    let len = encode_handshake_datagram(
        PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: token,
            tick: 0,
        },
        message,
        &mut bytes,
    )
    .unwrap();
    bytes[..len].to_vec()
}

fn bomb_game(
    defenders_near_site: bool,
    seed: u64,
    bomb_timer: f32,
    countdown_seconds: f32,
) -> ServerMatch {
    let site = Vec3::new(0.0, 0.0, 24.0);
    let defend = if defenders_near_site {
        vec![Vec3::new(50.0, 0.0, 24.0), Vec3::new(60.0, 0.0, 24.0)]
    } else {
        vec![Vec3::new(1_000.0, 0.0, 24.0), Vec3::new(1_020.0, 0.0, 24.0)]
    };
    let entities = bomb_map(&[site, Vec3::new(8.0, 0.0, 24.0)], &defend, site, false);
    // The test cvars must override engine defaults, not just script fallbacks.
    let fast_script = BOMB_SCRIPT
        .replace(
            "to_num(g.cvar(key), fallback)",
            "if key == \"g_bomb_armtime\" || key == \"g_bomb_defusetime\" || key == \"g_bomb_bombtimer\" || key == \"g_countdown_time\" { fallback } else { to_num(g.cvar(key), fallback) }",
        )
        .replace(
            "cvar_float(g, \"g_bomb_armtime\", 4.0)",
            "cvar_float(g, \"g_bomb_armtime\", 5.0)",
        )
        .replace(
            "cvar_float(g, \"g_bomb_defusetime\", 7.0)",
            "cvar_float(g, \"g_bomb_defusetime\", 0.016)",
        )
        .replace(
            "cvar_float(g, \"g_bomb_bombtimer\", 30.0)",
            &format!("cvar_float(g, \"g_bomb_bombtimer\", {bomb_timer:.3})"),
        )
        .replace(
            "cvar_float(g, \"g_countdown_time\", 5.0)",
            &format!("cvar_float(g, \"g_countdown_time\", {countdown_seconds:.3})"),
        )
        .replace(
            "now - this.state_since >= 5000",
            "now - this.state_since >= 16",
        )
        .replace(
            "now - this.state_since >= 1500",
            "now - this.state_since >= 16",
        )
        .replace(
            "now - this.state_since >= 3000",
            "now - this.state_since >= 16",
        );
    let models = world_models(false);
    test_match(
        &fast_script,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        seed,
    )
}

fn bomb_server(defenders_near_site: bool, seed: u64, cheats: bool, bomb_timer: f32) -> VirtualNet {
    bomb_server_with_countdown(defenders_near_site, seed, cheats, bomb_timer, 0.016)
}

fn bomb_server_with_countdown(
    defenders_near_site: bool,
    seed: u64,
    cheats: bool,
    bomb_timer: f32,
    countdown_seconds: f32,
) -> VirtualNet {
    VirtualNet::new(
        bomb_game(defenders_near_site, seed, bomb_timer, countdown_seconds),
        seed ^ 0xA55A,
        LossProfile::CLEAN,
        cheats,
        GametypeWire::Bomb,
    )
}

fn add_two_by_two_bomb_clients(net: &mut VirtualNet) {
    for index in 0..4 {
        let team = if index < 2 { Team::Alpha } else { Team::Beta };
        net.add_client(index, team, &format!("bomb-{index}"));
    }
    net.wait_for_clients(4);
    assert_eq!(net.core.human_count(), 4);
    for index in 0..4 {
        let team = if index < 2 {
            TeamChoiceWire::Alpha
        } else {
            TeamChoiceWire::Beta
        };
        net.queue_reliable(index, C2SReliable::JoinTeam(team));
        net.queue_reliable(
            index,
            C2SReliable::SetOption {
                command: "primary".into(),
                args: "lg eb".into(),
            },
        );
        net.queue_reliable(
            index,
            C2SReliable::SetOption {
                command: "secondary".into(),
                args: "rg".into(),
            },
        );
    }
    net.wait_until(300, |net| {
        net.clients.iter().take(4).all(|client| {
            client.reliable.iter().any(|message| matches!(message, S2CReliable::OptionsStatus { values } if values.iter().any(|(key, value)| key == "primary" && value == "lg eb") && values.iter().any(|(key, value)| key == "secondary" && value == "rg")))
        })
    });
    for index in 0..4 {
        net.queue_reliable(index, C2SReliable::ToggleReady);
    }
    let first_slot = net.clients[0].slot.unwrap();
    net.wait_bomb(first_slot, 400, |hud| hud.match_state == "countdown");
}

const AUTO_READY_BOT: &str = r#"
fn init_bot(b) { }
fn tick_bot(b) {
    if b.can_ready() { b.command("ready", ""); }
}
"#;

#[test]
fn bots_wait_for_an_active_human_before_readying_or_restarting_warmup() {
    let seed = 0x000B_0701;
    let mut game = bomb_game(false, seed, 0.08, 0.5);
    let bot_slot = SlotId::new(0).unwrap();
    game.add_bot(
        bot_slot,
        "auto-ready".into(),
        Box::new(RhaiBotHost::compile(AUTO_READY_BOT).unwrap()),
    )
    .unwrap();
    let mut net = VirtualNet::new(
        game,
        seed ^ 0xA55A,
        LossProfile::CLEAN,
        false,
        GametypeWire::Bomb,
    );
    net.wait_until(50, |net| net.core.game().published_tick() >= 20);
    let bot_hud = net.bomb_hud(bot_slot).unwrap();
    assert_eq!(bot_hud.match_state, "warmup");
    assert!(!bot_hud.ready, "a bot cannot ready a bot-only match");

    net.add_client(0, Team::Alpha, "last-human");
    net.wait_for_clients(1);
    net.wait_until(500, |net| {
        net.bomb_hud(bot_slot).is_some_and(|hud| hud.ready)
    });
    assert_eq!(net.bomb_hud(bot_slot).unwrap().match_state, "warmup");

    let human_slot = net.clients[0].slot.unwrap();
    net.queue_reliable(0, C2SReliable::JoinTeam(TeamChoiceWire::Spectator));
    net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(slot, local)| *slot == human_slot && local.team == Team::Spectator)
        })
    });
    let spectator = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(slot, local)| (slot == human_slot).then_some(local))
        .unwrap();
    assert!(!spectator.can_ready);
    let tick = net.core.game().published_tick();
    net.wait_until(50, |net| net.core.game().published_tick() >= tick + 10);
    assert_eq!(
        net.bomb_hud(bot_slot).unwrap().match_state,
        "warmup",
        "the bot must not restart warmup after the last human spectates",
    );
    net.add_client(1, Team::Alpha, "countdown-human");
    net.wait_until(500, |net| {
        net.clients[1].slot.is_some_and(|slot| {
            net.core.game().slot_kind(slot) == SlotKind::Human
                && net.core.game().frame(None).is_ok_and(|frame| {
                    frame
                        .locals
                        .iter()
                        .any(|(local_slot, _)| *local_slot == slot)
                })
        })
    });
    let countdown_human = net.clients[1].slot.unwrap();
    net.queue_reliable(1, C2SReliable::ToggleReady);
    net.wait_bomb(bot_slot, 500, |hud| hud.match_state == "countdown");
    net.disconnect(1);
    net.wait_until(500, |net| {
        net.core.game().slot_kind(countdown_human) == SlotKind::Empty
    });
    net.wait_bomb(bot_slot, 500, |hud| {
        hud.match_state == "warmup" && !hud.ready
    });

    net.add_client(2, Team::Alpha, "replacement-human");
    net.wait_until(500, |net| net.clients[2].slot.is_some());
    net.wait_until(500, |net| {
        net.bomb_hud(bot_slot).is_some_and(|hud| hud.ready)
    });
    net.queue_reliable(2, C2SReliable::ToggleReady);
    net.wait_bomb(bot_slot, 500, |hud| hud.match_state == "countdown");
}

const AUTO_TOGGLE_READY_BOT: &str = r#"
fn init_bot(b) { }
fn tick_bot(b) {
    if b.can_ready() && !b.is_ready() { b.command("toggleready", ""); }
}
"#;

#[test]
fn bot_toggle_ready_cannot_start_a_bot_only_match() {
    let mut game = bomb_game(false, 0x000B_0704, 0.08, 0.016);
    let bot_slot = SlotId::new(0).unwrap();
    game.add_bot(
        bot_slot,
        "toggle-ready-bot".into(),
        Box::new(RhaiBotHost::compile(AUTO_TOGGLE_READY_BOT).unwrap()),
    )
    .unwrap();
    for _ in 0..5 {
        game.tick(&[]).unwrap();
    }
    let frame = game.frame(None).unwrap();
    let hud = frame
        .hud
        .into_iter()
        .find_map(|(slot, hud)| (slot == bot_slot).then_some(hud))
        .unwrap();
    let GametypeHudWire::Bomb(hud) = hud else {
        panic!("expected bomb HUD")
    };
    assert_eq!(hud.match_state, "warmup");
    assert!(!hud.ready);
}

#[test]
fn client_toggle_ready_handles_countdown_and_rejects_spectators() {
    let mut net = bomb_server_with_countdown(false, 0x000B_0702, false, 0.08, 5.0);
    net.add_client(0, Team::Alpha, "ready-toggle");
    net.wait_for_clients(1);
    let slot = net.clients[0].slot.unwrap();
    let local = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(candidate, local)| (candidate == slot).then_some(local))
        .unwrap();
    assert!(local.can_ready);
    assert!(!local.is_ready);

    net.queue_reliable(0, C2SReliable::ToggleReady);
    net.wait_bomb(slot, 500, |hud| hud.match_state == "countdown" && hud.ready);
    let during_countdown = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(candidate, local)| (candidate == slot).then_some(local))
        .unwrap();
    assert!(during_countdown.can_ready);
    assert!(during_countdown.is_ready);

    net.queue_reliable(0, C2SReliable::ToggleReady);
    net.wait_bomb(slot, 500, |hud| hud.match_state == "warmup" && !hud.ready);
    let warmup = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(candidate, local)| (candidate == slot).then_some(local))
        .unwrap();
    assert!(warmup.can_ready);

    net.queue_reliable(0, C2SReliable::JoinTeam(TeamChoiceWire::Spectator));
    net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(candidate, local)| *candidate == slot && local.team == Team::Spectator)
        })
    });
    net.queue_reliable(0, C2SReliable::ToggleReady);
    net.wait_until(500, |net| {
        net.clients[0].reliable.iter().any(|message| {
            matches!(
                message,
                S2CReliable::ServerPrint { kind: PrintKind::CommandError, text }
                    if text.contains("game command was rejected")
            )
        })
    });
    let spectator = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(candidate, local)| (candidate == slot).then_some(local))
        .unwrap();
    assert!(!spectator.can_ready);
    assert!(!spectator.is_ready);
}

#[test]
fn admin_start_match_bypasses_bot_ready_gate() {
    let mut game = bomb_game(false, 0x000B_0703, 0.08, 0.016);
    let bot_slot = SlotId::new(0).unwrap();
    game.add_bot(
        bot_slot,
        "admin-start-bot".into(),
        Box::new(RhaiBotHost::compile(AUTO_READY_BOT).unwrap()),
    )
    .unwrap();
    game.start_match().unwrap();
    game.tick(&[]).unwrap();
    let frame = game.frame(None).unwrap();
    let hud = frame
        .hud
        .into_iter()
        .find_map(|(slot, hud)| (slot == bot_slot).then_some(hud))
        .unwrap();
    let GametypeHudWire::Bomb(hud) = hud else {
        panic!("expected bomb HUD")
    };
    assert_eq!(hud.match_state, "countdown");
}

#[test]
fn actual_two_by_two_bomb_sessions_plant_arm_defuse_late_join_and_reconnect() {
    let mut net = bomb_server(true, 0xB04B, false, 0.08);
    add_two_by_two_bomb_clients(&mut net);
    let slot = net.clients[0].slot.unwrap();
    net.wait_bomb(slot, 1_000, |hud| hud.bomb == "planting");
    net.wait_bomb(slot, 800, |hud| hud.bomb == "armed");
    net.wait_bomb(slot, 1_200, |hud| hud.bomb == "defused");
    assert_eq!(net.router.stats.dropped, 0);
    assert_eq!(net.router.stats.duplicated, 0);
    assert_eq!(net.router.stats.reordered, 0);

    assert!(net.clients.iter().take(4).all(|client| {
        client.reliable.iter().any(|message| matches!(message, S2CReliable::ServerData { options_schema, .. } if options_schema.iter().any(|option| option.command == "primary")))
    }));
    assert!(
        net.snapshots_for(0)
            .iter()
            .any(|packet| packet.base_tick.is_some())
    );
    assert!(net.snapshots_for(0).iter().any(|packet| {
        packet
            .local_player
            .inventory
            .as_ref()
            .is_some_and(|inventory| inventory.owns(WeaponId::Lasergun))
    }));
    net.wait_until(40, |net| {
        let planted_tick = net.reliable_events(0).find_map(|(tick, event)| {
            matches!(event, qf_protocol::NetGameEvent::Announcement { text } if text == "bomb_planted")
                .then_some(tick)
        });
        planted_tick.is_some_and(|tick| {
            net.snapshots_for(0).iter().any(|packet| {
                packet.server_tick == tick
                    && matches!(packet.gametype_hud.as_ref(), Some(GametypeHudWire::Bomb(hud)) if hud.bomb == "planting")
            })
        })
    });
    let planted_tick = net
        .reliable_events(0)
        .find_map(|(tick, event)| matches!(event, qf_protocol::NetGameEvent::Announcement { text } if text == "bomb_planted").then_some(tick))
        .expect("plant effect is reliably published");
    assert!(net.snapshots_for(0).iter().any(|packet| {
        packet.server_tick == planted_tick
            && matches!(packet.gametype_hud.as_ref(), Some(GametypeHudWire::Bomb(hud)) if hud.bomb == "planting")
    }), "the queued plant effect and committed HUD share one server tick");
    assert!(net.clients.iter().take(4).any(|client| {
        client.reliable.iter().any(|message| matches!(message, S2CReliable::Events { events, .. } if events.iter().any(|event| matches!(event, qf_protocol::NetGameEvent::Announcement { text } if text == "bomb_planted"))))
    }));

    let late_index = net.clients.len();
    net.add_client(late_index, Team::Alpha, "late-joiner");
    net.wait_for_clients(late_index + 1);
    let late_slot = net.clients[late_index].slot.unwrap();
    assert_eq!(late_slot.as_u8(), 4);
    net.wait_until(500, |net| {
        net.snapshots_for(0).iter().any(|packet| {
            packet
                .roster_upserts
                .iter()
                .any(|player| player.slot == late_slot)
        })
    });

    let before_disconnect = net.snapshots_for(0).len();
    let old_count = net.core.human_count();
    net.disconnect(late_index);
    net.wait_until(400, |net| net.core.human_count() + 1 == old_count);
    net.wait_until(80, |net| net.clients[late_index].received_disconnect);
    net.wait_until(500, |net| {
        net.snapshots_for(0)[before_disconnect..]
            .iter()
            .any(|packet| packet.roster_removed.contains(&late_slot))
    });
    let tombstone_at = net
        .snapshots_for(0)
        .iter()
        .position(|packet| packet.roster_removed.contains(&late_slot))
        .expect("observer receives the roster tombstone");
    assert!(tombstone_at >= before_disconnect);
    let readd_start = net.snapshots_for(0).len();
    net.reconnect_client(late_index, 0xD15C_0001);
    net.wait_until(1_000, |net| {
        net.clients[late_index].endpoint.is_some() && net.joined(late_index)
    });
    assert_eq!(net.clients[late_index].slot, Some(late_slot));
    net.wait_until(500, |net| {
        net.snapshots_for(0)[readd_start..].iter().any(|packet| {
            packet
                .roster_upserts
                .iter()
                .any(|player| player.slot == late_slot)
        })
    });
}

#[test]
fn actual_two_by_two_bomb_explodes_and_swaps_roles_on_round_sixteen() {
    let mut net = bomb_server(false, 0xB016, true, 5.0);
    add_two_by_two_bomb_clients(&mut net);
    let slot = net.clients[0].slot.unwrap();
    net.wait_bomb(slot, 1_000, |hud| hud.bomb == "planting");
    net.wait_bomb(slot, 800, |hud| hud.bomb == "armed");
    net.wait_bomb(slot, 1_000, |hud| hud.bomb == "exploded");

    // Fast scripted round timers preserve the Bomb host and use real reliable
    // GameCommand messages only to choose each deterministic round winner.
    let mut round = net.bomb_hud(slot).unwrap().round;
    while round < 16 {
        net.wait_bomb(slot, 1_000, |hud| hud.round_state == "round");
        round = net.bomb_hud(slot).unwrap().round;
        if round >= 16 {
            break;
        }
        for index in 0..2 {
            net.queue_reliable(
                index,
                C2SReliable::GameCommand {
                    name: "suicide".into(),
                    args: String::new(),
                },
            );
        }
        net.wait_bomb(slot, 500, |hud| hud.round_state == "finished");
        net.wait_bomb(slot, 1_000, |hud| {
            hud.round > round && hud.round_state == "round"
        });
        round = net.bomb_hud(slot).unwrap().round;
    }
    let switched = net.bomb_hud(slot).unwrap();
    assert_eq!(switched.round, 16);
    assert!(
        !switched.attacker,
        "the opening Alpha attack has switched to Beta"
    );
}

#[test]
fn seeded_loss_freeplay_keeps_real_bot_and_human_gameplay_paths_live() {
    let models = world_models(false);
    let mut entities: Vec<Entity> = simple_map();
    entities.extend(
        [
            Vec3::new(256.0, 0.0, 24.0),
            Vec3::new(384.0, 0.0, 24.0),
            Vec3::new(512.0, 0.0, 24.0),
        ]
        .into_iter()
        .map(|origin| common::origin_entity("info_player_deathmatch", origin)),
    );
    let mut game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        0xF123,
    );
    game.add_bot(
        SlotId::new(4).unwrap(),
        "scripted-bot".into(),
        Box::new(
            RhaiBotHost::compile(
                r#"fn init_bot(b) { }
                   fn tick_bot(b) {
                       b.set_move(1.0, 0.0, 0.0, false, false);
                       b.set_fire(true);
                   }"#,
            )
            .unwrap(),
        ),
    )
    .unwrap();
    game.tick(&[]).unwrap();
    game.start_match().unwrap();
    let mut net = VirtualNet::new(
        game,
        0x51_0F_7A,
        LossProfile::SEEDED_IMPAIRED,
        true,
        GametypeWire::Freeplay,
    );
    for index in 0..4 {
        net.add_client(index, Team::Alpha, &format!("freeplay-{index}"));
    }
    net.wait_for_clients(4);
    let mut human_slots = Vec::new();
    for client in net.clients.iter().take(4) {
        let slot = client.slot.expect("joined human has a slot");
        assert_eq!(net.core.game().slot_kind(slot), SlotKind::Human);
        assert!(
            !human_slots.contains(&slot),
            "human clients must occupy unique non-bot slots"
        );
        human_slots.push(slot);
    }
    assert_eq!(
        net.core.game().slot_kind(SlotId::new(4).unwrap()),
        SlotKind::Bot
    );

    let slot = net.clients[0].slot.unwrap();
    let initial = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(owner, player)| (owner == slot).then_some(player))
        .unwrap();
    assert!(initial.inventory.as_ref().unwrap().infinite_ammo());
    assert!(
        initial
            .inventory
            .as_ref()
            .unwrap()
            .owns(WeaponId::RocketLauncher)
    );
    net.set_drive(
        0,
        walk(90.0, 1.0),
        PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            cycle: 0,
        },
    );
    net.wait_until(400, |net| {
        net.core
            .game()
            .frame(None)
            .ok()
            .and_then(|frame| frame.locals.into_iter().find(|(owner, _)| *owner == slot))
            .is_some_and(|(_, local)| {
                let dx = local.pmove.origin[0] - initial.pmove.origin[0];
                let dy = local.pmove.origin[1] - initial.pmove.origin[1];
                dx * dx + dy * dy > 0.01
            })
    });
    net.wait_until(1_000, |net| {
        net.reliable_events(0).any(|(_, event)| matches!(event,
            qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player, .. }) if *player == usize::from(slot.as_u8())
        ))
    });
    net.wait_until(1_000, |net| {
        net.clients.iter().any(|client| {
            client.reliable.iter().any(|message| matches!(message,
                S2CReliable::Events { events, .. } if events.iter().any(|event| matches!(event,
                    qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player: 4, .. })
                ))
            ))
        })
    });
    let bot_fired = net.clients.iter().any(|client| {
        client.reliable.iter().any(|message| matches!(message,
            S2CReliable::Events { events, .. } if events.iter().any(|event| matches!(event,
                qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player: 4, .. })
            ))
        ))
    });
    assert!(
        bot_fired,
        "the Rhai bot fires through the same Sim event publication"
    );

    let before_teleport = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(owner, player)| (owner == slot).then_some(player.teleport_seq))
        .unwrap();
    let teleport_start = net.snapshots_for(0).len();
    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "suicide".into(),
            args: String::new(),
        },
    );
    net.wait_until(1_000, |net| {
        net.core
            .game()
            .frame(None)
            .ok()
            .and_then(|frame| frame.locals.into_iter().find(|(owner, _)| *owner == slot))
            .is_some_and(|(_, local)| local.teleport_seq != before_teleport)
    });
    let teleport_tick = net.core.game().published_tick();
    net.wait_until(1_000, |net| {
        net.snapshots_for(0)[teleport_start..].iter().any(|packet| {
            packet.server_tick >= teleport_tick
                && packet.local_player.teleport_seq != before_teleport
        })
    });

    let late_index = net.clients.len();
    net.add_client(late_index, Team::Alpha, "freeplay-late");
    net.wait_for_clients(late_index + 1);
    let late_slot = net.clients[late_index].slot.unwrap();
    assert_eq!(late_slot.as_u8(), 5, "bot slot 4 remains occupied");
    let before_disconnect = net.snapshots_for(0).len();
    let old_count = net.core.human_count();
    net.disconnect(late_index);
    net.wait_until(500, |net| net.core.human_count() + 1 == old_count);
    net.wait_until(100, |net| net.clients[late_index].received_disconnect);
    net.wait_until(500, |net| {
        net.snapshots_for(0)[before_disconnect..]
            .iter()
            .any(|packet| packet.roster_removed.contains(&late_slot))
    });
    let readd_start = net.snapshots_for(0).len();
    net.reconnect_client(late_index, 0xF123_0001);
    net.wait_until(1_500, |net| {
        net.clients[late_index].endpoint.is_some() && net.joined(late_index)
    });
    assert_eq!(net.clients[late_index].slot, Some(late_slot));
    net.wait_until(500, |net| {
        net.snapshots_for(0)[readd_start..].iter().any(|packet| {
            packet
                .roster_upserts
                .iter()
                .any(|player| player.slot == late_slot)
        })
    });

    net.clients[0].drive = None;
    let final_cmd_seq = net.clients[0].next_command.wrapping_sub(1);
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(final_cmd_seq));
    assert_eq!(net.latest_ack(0), Some(final_cmd_seq));
    assert!(net.router.stats.dropped > 0, "seeded 3% loss occurred");
    assert!(
        net.router.stats.duplicated > 0,
        "seeded duplicate packets occurred"
    );
    assert!(
        net.router.stats.reordered > 0,
        "seeded jitter reordered packets"
    );
    assert!(
        net.clients
            .iter()
            .take(4)
            .all(|client| !client.snapshots.is_empty())
    );
    // Transport ACKs are produced only by SessionEndpoint::handle_datagram and
    // poll_transmit above; no application-level snapshot ACK is synthesized.
}

#[test]
fn ordinary_game_commands_work_without_cheats_while_noclip_is_central_and_gated() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        0xA401,
    );
    let mut net = VirtualNet::new(
        game,
        0xA402,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "commands-no-cheats");
    net.wait_for_clients(1);
    let slot = net.clients[0].slot.unwrap();

    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "spec".into(),
            args: String::new(),
        },
    );
    net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(id, local)| *id == slot && local.team == Team::Spectator)
        })
    });

    net.queue_reliable(0, C2SReliable::JoinTeam(TeamChoiceWire::Alpha));
    net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(id, local)| *id == slot && local.team == Team::Alpha)
        })
    });
    net.queue_reliable(0, C2SReliable::JoinTeam(TeamChoiceWire::Spectator));
    net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(id, local)| *id == slot && local.team == Team::Spectator)
        })
    });

    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "noclip".into(),
            args: String::new(),
        },
    );
    net.wait_until(500, |net| {
        net.clients[0].reliable.iter().any(|message| {
            matches!(message,
                S2CReliable::ServerPrint { kind: PrintKind::CommandError, text }
                    if text.contains("noclip is disabled")
            )
        })
    });
    let spectator_noclip = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(id, local)| (id == slot).then_some(local.noclip))
        .unwrap();
    assert!(
        spectator_noclip,
        "the rejected cheat must not toggle noclip"
    );

    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "not-a-gametype-command".into(),
            args: String::new(),
        },
    );
    net.wait_until(500, |net| {
        net.clients[0].reliable.iter().any(|message| {
            matches!(message,
                S2CReliable::ServerPrint { kind: PrintKind::CommandError, text }
                    if text == "game command was rejected"
            )
        })
    });

    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        common::SyntheticWorld::default(),
        0xA403,
    );
    let mut cheats_net = VirtualNet::new(
        game,
        0xA404,
        LossProfile::CLEAN,
        true,
        GametypeWire::Freeplay,
    );
    cheats_net.add_client(0, Team::Alpha, "commands-cheats");
    cheats_net.wait_for_clients(1);
    let slot = cheats_net.clients[0].slot.unwrap();
    cheats_net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "noclip".into(),
            args: String::new(),
        },
    );
    cheats_net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(id, local)| *id == slot && local.noclip)
        })
    });
    cheats_net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "noclip".into(),
            args: String::new(),
        },
    );
    cheats_net.wait_until(500, |net| {
        net.core.game().frame(None).is_ok_and(|frame| {
            frame
                .locals
                .iter()
                .any(|(id, local)| *id == slot && !local.noclip)
        })
    });
}

#[test]
fn reliable_weapon_events_use_spawn_impact_and_muzzle_visibility() {
    let mut entities = vec![common::entity(&[
        ("classname", "worldspawn"),
        ("gravity", "850"),
    ])];
    for (classname, origin, yaw) in [
        ("team_ctf_alphaspawn", Vec3::new(0.0, -150.0, 24.0), 0.0),
        ("team_ctf_alphaspawn", Vec3::new(20.0, -100.0, 24.0), 0.0),
        ("team_ctf_alphaspawn", Vec3::new(10.0, 500.0, 24.0), 0.0),
        ("team_ctf_betaspawn", Vec3::new(10.0, 0.0, 24.0), 90.0),
        ("team_ctf_betaspawn", Vec3::new(-30.0, 0.0, 24.0), 0.0),
    ] {
        let mut entity = common::origin_entity(classname, origin);
        entity
            .properties
            .push(("angle".to_owned(), yaw.to_string()));
        entities.push(entity);
    }

    let models = world_models(false);
    let mut game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::with_wall(Vec3::new(4.0, -80.0, 0.0), Vec3::new(6.0, 80.0, 128.0)),
        0xA4_01,
    );
    game.start_match().unwrap();
    let mut net = VirtualNet::new(
        game,
        0xA4_02,
        LossProfile::CLEAN,
        true,
        GametypeWire::Freeplay,
    );
    for (index, team) in [
        Team::Alpha,
        Team::Alpha,
        Team::Alpha,
        Team::Beta,
        Team::Beta,
        Team::Spectator,
    ]
    .into_iter()
    .enumerate()
    {
        net.add_client(index, team, &format!("visibility-{index}"));
    }
    net.wait_for_clients(6);

    let has_projectile = |net: &VirtualNet, index: usize| {
        net.reliable_events(index).any(|(_, event)| {
            matches!(
                event,
                qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Projectile {
                    weapon: WeaponId::RocketLauncher,
                    ..
                })
            )
        })
    };
    net.set_drive(
        3,
        walk(90.0, 0.0),
        PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            cycle: 0,
        },
    );
    net.wait_until(500, |net| has_projectile(net, 3));
    net.set_drive(
        3,
        walk(90.0, 0.0),
        PlayerInput {
            fire: false,
            select: None,
            cycle: 0,
        },
    );
    assert!(
        has_projectile(&net, 3),
        "the shooter receives its projectile"
    );
    assert!(
        has_projectile(&net, 1),
        "a visible opponent receives the projectile"
    );
    assert!(has_projectile(&net, 5), "spectators receive the projectile");
    assert!(
        !has_projectile(&net, 0),
        "cover hides the projectile origin from an opponent"
    );
    assert!(
        !has_projectile(&net, 4),
        "team membership alone does not reveal a hidden projectile origin"
    );

    let has_tracer = |net: &VirtualNet, index: usize| {
        net.reliable_events(index).any(|(_, event)| {
            matches!(
                event,
                qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Tracer {
                    player,
                    weapon: WeaponId::Lasergun,
                    ..
                }) if *player == usize::from(net.clients[3].slot.unwrap().as_u8())
            )
        })
    };
    net.set_drive(
        3,
        walk(90.0, 0.0),
        PlayerInput {
            fire: true,
            select: Some(WeaponId::Lasergun),
            cycle: 0,
        },
    );
    net.wait_until(500, |net| has_tracer(net, 5));
    net.set_drive(
        3,
        walk(90.0, 0.0),
        PlayerInput {
            fire: false,
            select: None,
            cycle: 0,
        },
    );
    let tracer_to = net
        .reliable_events(3)
        .find_map(|(_, event)| match event {
            qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Tracer {
                player,
                weapon: WeaponId::Lasergun,
                from,
                to,
            }) if *player == usize::from(net.clients[3].slot.unwrap().as_u8()) => {
                assert!(from[1] < 80.0, "the muzzle is behind the cover");
                Some(*to)
            }
            _ => None,
        })
        .expect("the decoded reliable stream contains the laser tracer");
    assert!(
        tracer_to[1] > 160.0,
        "the tracer endpoint is beyond the cover"
    );
    assert!(has_tracer(&net, 3), "the shooter receives its tracer");
    assert!(
        has_tracer(&net, 1),
        "a visible opponent receives the tracer"
    );
    assert!(has_tracer(&net, 2), "the target receives the tracer");
    assert!(has_tracer(&net, 4), "a hidden teammate remains authorized");
    assert!(has_tracer(&net, 5), "spectators receive the tracer");
    assert!(
        !has_tracer(&net, 0),
        "an opponent cannot infer a hidden muzzle from the visible tracer endpoint"
    );

    let hidden_observer_saw_impact = net.reliable_events(0).any(|(_, event)| {
        matches!(
            event,
            qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Impact {
                weapon: WeaponId::Lasergun,
                origin,
                ..
            }) if origin[1] > 160.0
        )
    });
    assert!(
        hidden_observer_saw_impact,
        "the visible impact remains available even when its shooter's muzzle is hidden"
    );
    for _ in 0..150 {
        net.step();
    }
    let has_cover_impact = |net: &VirtualNet, index: usize| {
        net.reliable_events(index).any(|(_, event)| {
            matches!(
                event,
                qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Impact {
                    weapon: WeaponId::RocketLauncher,
                    origin,
                    ..
                }) if origin[0] > 5.0 && origin[0] < 7.0 && origin[1].abs() < 1.0
            )
        })
    };
    net.set_drive(
        3,
        walk(180.0, 0.0),
        PlayerInput {
            fire: true,
            select: Some(WeaponId::RocketLauncher),
            cycle: 0,
        },
    );
    net.wait_until(500, |net| has_cover_impact(net, 5));
    net.set_drive(
        3,
        walk(180.0, 0.0),
        PlayerInput {
            fire: false,
            select: None,
            cycle: 0,
        },
    );
    assert!(
        has_cover_impact(&net, 1),
        "a visible opponent sees the impact"
    );
    assert!(has_cover_impact(&net, 5), "spectators see the impact");
    assert!(!has_cover_impact(&net, 0), "cover hides the impact origin");
    assert!(
        !has_cover_impact(&net, 4),
        "team membership alone does not reveal a hidden impact origin"
    );
}

#[test]
fn begin_and_first_user_command_in_one_datagram_join_before_ack() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB101,
    );
    let mut net = VirtualNet::new(
        game,
        0xB102,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "begin-with-command");
    net.wait_until(500, |net| net.clients[0].endpoint.is_some());
    assert!(!net.joined(0), "Begin is queued but not yet processed");

    net.queue_commands(
        0,
        [UserCmd {
            cmd_seq: 501,
            client_tick: 1,
            walk: walk(0.0, 0.5),
            weapon: PlayerInput::default(),
        }],
    );
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(501));
    assert!(net.joined(0));
    assert_eq!(net.latest_ack(0), Some(501));
}

#[test]
fn burst_coalescing_preserves_latest_select_fire_edge_and_movement() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB201,
    );
    let mut net = VirtualNet::new(
        game,
        0xB202,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "command-burst");
    net.wait_for_clients(1);
    net.wait_inventory_ready(0);
    let slot = net.clients[0].slot.unwrap();
    let initial_origin = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(owner, player)| (owner == slot).then_some(player.pmove.origin))
        .unwrap();

    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: 100,
                client_tick: 100,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    select: Some(WeaponId::Machinegun),
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 101,
                client_tick: 101,
                walk: walk(90.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 102,
                client_tick: 102,
                walk: walk(180.0, 0.0),
                weapon: PlayerInput {
                    select: Some(WeaponId::Plasmagun),
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 103,
                client_tick: 103,
                walk: walk(0.0, 1.0),
                weapon: PlayerInput::default(),
            },
        ],
    );
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(103));
    net.wait_inventory_ready(0);
    assert_eq!(
        net.local_inventory(0).unwrap().selected(),
        Some(WeaponId::Plasmagun)
    );
    let moved_origin = net
        .core
        .game()
        .frame(None)
        .unwrap()
        .locals
        .into_iter()
        .find_map(|(owner, player)| (owner == slot).then_some(player.pmove.origin))
        .unwrap();
    let dx = moved_origin[0] - initial_origin[0];
    let dy = moved_origin[1] - initial_origin[1];
    assert!(dx * dx + dy * dy > 0.01, "the newest walk input is applied");

    // The released fire edge is OR-folded into the first of at most two executable commands.
    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: 104,
                client_tick: 104,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    fire: true,
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 105,
                client_tick: 105,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 106,
                client_tick: 106,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 107,
                client_tick: 107,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
        ],
    );
    net.wait_until(1_000, |net| {
        net.latest_ack(0) == Some(107)
            && net.reliable_events(0).any(|(_, event)| {
                matches!(event,
                    qf_protocol::NetGameEvent::Weapon(qf_sim::combat::WeaponEvent::Fired { player, .. })
                        if *player == usize::from(slot.as_u8()))
            })
    });
}

#[test]
fn command_wrap_redundancy_and_gaps_advance_only_fresh_ack() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB301,
    );
    let mut net = VirtualNet::new(
        game,
        0xB302,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "command-wrap");
    net.wait_for_clients(1);

    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: u32::MAX - 1,
                client_tick: 1,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: u32::MAX,
                client_tick: 2,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 0,
                client_tick: 3,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 1,
                client_tick: 4,
                walk: walk(0.0, 0.5),
                weapon: PlayerInput::default(),
            },
        ],
    );
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(1));

    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: 0,
                client_tick: 5,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 1,
                client_tick: 6,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 10,
                client_tick: 10,
                walk: walk(0.0, 0.5),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 9,
                client_tick: 9,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
        ],
    );
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(10));

    // A duplicated, already acknowledged sequence is not applied or acknowledged as new work.
    net.queue_commands(
        0,
        [UserCmd {
            cmd_seq: 10,
            client_tick: 10,
            walk: walk(0.0, 1.0),
            weapon: PlayerInput::default(),
        }],
    );
    for _ in 0..24 {
        net.step();
    }
    assert_eq!(net.latest_ack(0), Some(10));
}

#[test]
fn burst_and_matched_rate_ack_equally_but_sign_only_cycle_can_diverge() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB401,
    );
    let mut net = VirtualNet::new(
        game,
        0xB402,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "burst-cycle");
    net.add_client(1, Team::Alpha, "matched-cycle");
    net.wait_for_clients(2);
    net.wait_inventory_ready(0);
    net.wait_inventory_ready(1);
    let initial = net.local_inventory(0).unwrap();
    assert_eq!(
        initial.selected(),
        net.local_inventory(1).unwrap().selected()
    );
    let expected_single_cycle = initial.cycle(1).unwrap();

    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: 1,
                client_tick: 1,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    cycle: 1,
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 2,
                client_tick: 2,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    cycle: 1,
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 3,
                client_tick: 3,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 4,
                client_tick: 4,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
        ],
    );
    for seq in 1..=4 {
        net.queue_commands(
            1,
            [UserCmd {
                cmd_seq: seq,
                client_tick: seq,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    cycle: if seq <= 2 { 1 } else { 0 },
                    ..PlayerInput::default()
                },
            }],
        );
        net.step();
    }
    net.wait_until(1_000, |net| {
        net.latest_ack(0) == Some(4) && net.latest_ack(1) == Some(4)
    });
    net.wait_inventory_ready(0);
    net.wait_inventory_ready(1);
    assert_eq!(
        net.local_inventory(0).unwrap().selected(),
        Some(expected_single_cycle)
    );
    assert_ne!(
        net.local_inventory(0).unwrap().selected(),
        net.local_inventory(1).unwrap().selected(),
        "two matched +1 cycle inputs can differ from one folded +2 input because cycle uses sign only"
    );

    let before_cancel = net.local_inventory(0).unwrap().selected();
    net.queue_commands(
        0,
        [
            UserCmd {
                cmd_seq: 5,
                client_tick: 5,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    cycle: 1,
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 6,
                client_tick: 6,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput {
                    cycle: -1,
                    ..PlayerInput::default()
                },
            },
            UserCmd {
                cmd_seq: 7,
                client_tick: 7,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
            UserCmd {
                cmd_seq: 8,
                client_tick: 8,
                walk: walk(0.0, 0.0),
                weapon: PlayerInput::default(),
            },
        ],
    );
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(8));
    net.wait_inventory_ready(0);
    assert_eq!(net.local_inventory(0).unwrap().selected(), before_cancel);
}

#[test]
fn spectator_commands_keep_ack_progressing_past_prediction_history_size() {
    let entities = simple_map();
    let models = world_models(false);
    let game = test_match(
        FREEPLAY_SCRIPT,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB501,
    );
    let mut net = VirtualNet::new(
        game,
        0xB502,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Spectator, "spectator-command-ack");
    net.wait_for_clients(1);
    net.set_drive(
        0,
        walk(0.0, 1.0),
        PlayerInput {
            fire: true,
            ..PlayerInput::default()
        },
    );
    for _ in 0..160 {
        net.step();
    }
    net.clients[0].drive = None;
    let latest_sent = net.clients[0].next_command.wrapping_sub(1);
    assert!(latest_sent > 128);
    net.wait_until(1_000, |net| net.latest_ack(0) == Some(latest_sent));
    assert!(net.joined(0));
    assert_eq!(net.latest_ack(0), Some(latest_sent));
}

#[test]
fn temporary_reliable_pressure_defers_critical_events_and_control_progress() {
    let entities = simple_map();
    let models = world_models(false);
    let pressure_script = FREEPLAY_SCRIPT.replace(
        "fn tick(g) {",
        "fn tick(g) { g.emit(\"announcement\", #{ text: \"pressure-event\" });",
    );
    let game = test_match(
        &pressure_script,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB601,
    );
    let mut net = VirtualNet::new(
        game,
        0xB602,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "reliable-pressure");
    net.wait_for_clients(1);
    net.router.profile.loss_percent = 100;
    for _ in 0..400 {
        net.step();
    }
    assert_eq!(
        net.core.human_count(),
        1,
        "transient BufferFull is not a protocol violation"
    );

    net.router.profile = LossProfile::CLEAN;
    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "not-a-gametype-command".into(),
            args: String::new(),
        },
    );
    net.wait_until(3_000, |net| {
        net.clients[0].reliable.iter().any(|message| {
            matches!(message,
                S2CReliable::ServerPrint { kind: PrintKind::CommandError, text }
                    if text == "game command was rejected")
        })
    });
    assert_eq!(net.core.human_count(), 1);
    let event_ticks = net
        .reliable_events(0)
        .filter_map(|(tick, event)| {
            matches!(event, qf_protocol::NetGameEvent::Announcement { text } if text == "pressure-event")
                .then_some(tick)
        })
        .collect::<Vec<_>>();
    assert!(
        event_ticks.len() >= 300,
        "deferred critical events made progress"
    );
    assert!(event_ticks.windows(2).all(|pair| pair[0] <= pair[1]));
}

#[test]
fn failed_game_tick_does_not_ack_pending_command() {
    let entities = simple_map();
    let models = world_models(false);
    let failing_script = FREEPLAY_SCRIPT
        .replace(
            "fn init(g) {",
            "fn init(g) { this.fail_next_tick = false;",
        )
        .replace(
            "fn tick(g) {",
            "fn tick(g) { if this.fail_next_tick { throw \"forced tick failure\"; }",
        )
        .replace(
            "fn on_command(g, id, name, args) {",
            "fn on_command(g, id, name, args) { if name == \"arm_tick_failure\" { this.fail_next_tick = true; return true; }",
        );
    let game = test_match(
        &failing_script,
        &entities,
        &models,
        SyntheticWorld::default(),
        0xB701,
    );
    let mut net = VirtualNet::new(
        game,
        0xB702,
        LossProfile::CLEAN,
        false,
        GametypeWire::Freeplay,
    );
    net.add_client(0, Team::Alpha, "tick-failure");
    net.wait_for_clients(1);
    net.queue_reliable(
        0,
        C2SReliable::GameCommand {
            name: "arm_tick_failure".into(),
            args: String::new(),
        },
    );
    net.send_client_session(0, None);
    let pending_seq = 700;
    net.send_client_session(
        0,
        Some(UnreliableBody::UserCmdBatch(UserCmdBatch {
            cmds: vec![UserCmd {
                cmd_seq: pending_seq,
                client_tick: pending_seq,
                walk: walk(0.0, 1.0),
                weapon: PlayerInput::default(),
            }],
        })),
    );
    net.now_ms += STEP_MS;
    let failure = net.core.tick(net.now()).unwrap_err();
    assert!(failure.to_string().contains("forced tick failure"));
    net.drain_core_outbound();
    assert!(
        net.clients[0]
            .snapshots
            .iter()
            .all(|snapshot| snapshot.acked_cmd_seq != pending_seq)
    );
}
