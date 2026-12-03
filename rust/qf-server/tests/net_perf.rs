use std::collections::BTreeMap;
use std::net::SocketAddr;
use std::num::NonZeroU32;
use std::sync::Arc;
use std::time::{Duration, Instant};

use qf_content::bsp::{Bsp, read_pk3_entry};
use qf_math::ViewAngles;
use qf_protocol::driver::UnreliableBody;
use qf_protocol::{
    C2SReliable, ClientHandshake, EntityVisibilityWire, GametypeWire, HandshakeMsg, InventoryWire,
    MonoTime, PacketHeader, PacketKind, S2CReliable, ServerFlags, SessionEndpoint, SlotId,
    SnapshotPacket, SpawnCount, UserCmd, UserCmdBatch, decode_handshake_datagram,
    encode_handshake_datagram,
};
use qf_server::net::{ActiveSessions, NetConfig, Outbound, ServerCore};
use qf_server::{
    PublishedFrame, ServerConfig, ServerMatch,
    gametype::{FREEPLAY_SCRIPT, RhaiGametypeHost},
};
use qf_sim::combat::{PlayerInput, Team, WeaponId};
use qf_sim::movement::walk::WalkCommand;

const PEER_COUNT: u8 = 10;
const WARMUP_SAMPLES: usize = 100;
const TIMED_SAMPLES: usize = 1000;

type ClientEndpoint = SessionEndpoint<C2SReliable, S2CReliable>;

struct BenchPeer {
    address: SocketAddr,
    slot: SlotId,
    endpoint: ClientEndpoint,
    next_cmd_seq: u32,
    saw_full_snapshot: bool,
    saw_delta_snapshot: bool,
    saw_mover_delta: bool,
    reconstructed: BTreeMap<u32, SnapshotPacket>,
}

fn wbomb1_bsp() -> Option<Result<Arc<Bsp>, String>> {
    let default_base = r"C:\Program Files (x86)\Warsow 2.1\basewsw";
    let base = std::env::var("WARSOW_BASEWSW").unwrap_or_else(|_| default_base.to_string());
    let pk3 = std::path::Path::new(&base).join("map_wbomb1.pk3");
    let data = match read_pk3_entry(&pk3, "maps/wbomb1.bsp") {
        Ok(data) => data,
        Err(error) => return Some(Err(error)),
    };
    match Bsp::parse(&data) {
        Ok(bsp) => Some(Ok(Arc::new(bsp))),
        Err(error) => Some(Err(format!("BSP parse failed: {error:?}"))),
    }
}

fn print_blocker(blocker: &str) {
    println!(
        "QF_NET_PERF_JSON:{{\"available\":false,\"map\":\"wbomb1\",\"blocker\":\"{}\",\"sample_count\":0,\"p99_us\":null,\"typical_delta_bytes\":null,\"max_datagram_bytes\":null}}",
        blocker
    );
}

fn print_json(p99_us: u64, typical_delta_bytes: u64, max_datagram_bytes: usize) {
    println!(
        "QF_NET_PERF_JSON:{{\"available\":true,\"map\":\"wbomb1\",\"sample_count\":{},\"p99_us\":{},\"typical_delta_bytes\":{},\"max_datagram_bytes\":{}}}",
        TIMED_SAMPLES, p99_us, typical_delta_bytes, max_datagram_bytes,
    );
}

fn p99_us(samples: &[Duration]) -> u64 {
    let mut sorted = samples.to_vec();
    sorted.sort_unstable();
    let rank = (sorted.len() * 99).div_ceil(100).saturating_sub(1);
    sorted[rank].as_micros() as u64
}

fn typical_delta_bytes(datagram_lengths: &[usize]) -> u64 {
    let mut sorted = datagram_lengths.to_vec();
    sorted.sort_unstable();
    let middle = sorted.len() / 2;
    if sorted.len().is_multiple_of(2) {
        ((sorted[middle - 1] + sorted[middle]) / 2) as u64
    } else {
        sorted[middle] as u64
    }
}

fn encode_client_handshake(message: &HandshakeMsg) -> Vec<u8> {
    let token = match message {
        HandshakeMsg::Welcome { session_token, .. }
        | HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
        _ => 0,
    };
    let mut bytes = [0; qf_protocol::types::MAX_DATAGRAM];
    let length = encode_handshake_datagram(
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
    .expect("encode client handshake");
    bytes[..length].to_vec()
}

fn send_handshake(core: &mut ServerCore, address: SocketAddr, message: &HandshakeMsg) {
    let bytes = encode_client_handshake(message);
    core.handle_datagram(MonoTime::ZERO, address, &bytes)
        .expect("server accepts handshake datagram");
}

fn receive_handshake(core: &mut ServerCore) -> HandshakeMsg {
    let outbound = core
        .poll_transmit(MonoTime::ZERO)
        .expect("poll handshake response")
        .expect("server handshake response");
    decode_handshake_datagram(outbound.datagram.as_slice(), None)
        .expect("decode server handshake")
        .1
}

fn connect_peer(core: &mut ServerCore, index: u8, spawn_count: SpawnCount) -> BenchPeer {
    let address = format!("127.0.0.1:{}", 31_000 + u16::from(index))
        .parse()
        .expect("benchmark peer address");
    let client_nonce = 0xC0FFEE + u64::from(index);
    let name = format!("netperf-{index}");
    let hello = HandshakeMsg::Hello {
        client_nonce,
        version: qf_protocol::types::PROTOCOL_VERSION,
        name: name.clone(),
    };
    let connect = HandshakeMsg::Connect {
        client_nonce,
        server_challenge: 1,
        user_info: vec![("name".into(), name)],
        password: None,
        initial_team: Some(if index.is_multiple_of(2) {
            Team::Alpha
        } else {
            Team::Beta
        }),
    };
    let mut handshake =
        ClientHandshake::new(MonoTime::ZERO, hello, connect).expect("initialize client handshake");
    let hello = handshake
        .poll_transmit(MonoTime::ZERO)
        .expect("poll hello")
        .expect("hello is ready");
    send_handshake(core, address, &hello);
    let challenge = receive_handshake(core);
    handshake
        .handle(MonoTime::ZERO, &challenge)
        .expect("accept challenge");
    let connect = handshake
        .poll_transmit(MonoTime::ZERO)
        .expect("poll connect")
        .expect("connect is ready");
    send_handshake(core, address, &connect);
    let welcome = receive_handshake(core);
    handshake
        .handle(MonoTime::ZERO, &welcome)
        .expect("accept welcome");
    let HandshakeMsg::Welcome {
        slot,
        session_token,
        ..
    } = welcome
    else {
        panic!("expected a real server Welcome message");
    };
    assert_eq!(slot.as_u8(), index, "peers occupy the expected slots");

    let mut endpoint = ClientEndpoint::new(session_token, MonoTime::ZERO);
    endpoint
        .queue_reliable(&C2SReliable::Begin { spawn_count })
        .expect("queue real Begin");
    let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
    let length = endpoint
        .poll_transmit(
            MonoTime::ZERO,
            core.game().published_tick(),
            None,
            &mut scratch,
        )
        .expect("encode Begin packet")
        .expect("Begin packet is ready");
    core.handle_datagram(MonoTime::ZERO, address, &scratch[..length])
        .expect("server handles Begin");

    BenchPeer {
        address,
        slot,
        endpoint,
        next_cmd_seq: 1,
        saw_full_snapshot: false,
        saw_delta_snapshot: false,
        saw_mover_delta: false,
        reconstructed: BTreeMap::new(),
    }
}

fn snapshot_datagram_length(bytes: &[u8]) -> Option<usize> {
    let header_len = qf_protocol::types::HEADER_LEN;
    if bytes.len() < header_len + 11 {
        return None;
    }
    let mut offset = header_len;
    let chunk_count = usize::from(*bytes.get(offset + 9)?);
    offset += 10;
    for _ in 0..chunk_count {
        let chunk_header_end = offset.checked_add(18)?;
        if bytes.len() < chunk_header_end {
            return None;
        }
        let chunk_len = usize::from(u16::from_be_bytes([
            *bytes.get(offset + 16)?,
            *bytes.get(offset + 17)?,
        ]));
        offset = chunk_header_end.checked_add(chunk_len)?;
        if bytes.len() < offset {
            return None;
        }
    }
    if bytes.get(offset) != Some(&2) {
        return None;
    }
    let reliable_bytes = offset.checked_sub(header_len + 10)?;
    bytes.len().checked_sub(reliable_bytes)
}
fn poll_server(
    core: &mut ServerCore,
    now: MonoTime,
    outbound: &mut Vec<Outbound>,
    max_datagram_bytes: &mut usize,
) {
    outbound.clear();
    for _ in 0..4096 {
        let Some(packet) = core
            .poll_transmit(now)
            .expect("poll production server transmission")
        else {
            break;
        };
        *max_datagram_bytes = (*max_datagram_bytes).max(packet.datagram.as_slice().len());
        outbound.push(packet);
    }
}

fn apply_reconstructed_snapshot(peer: &mut BenchPeer, packet: SnapshotPacket) -> SnapshotPacket {
    let mut applied = match packet.base_tick {
        None => packet,
        Some(base_tick) => {
            let base = peer
                .reconstructed
                .get(&base_tick)
                .expect("every delta references an acknowledged reconstructed base");
            let mut applied = base.clone();
            applied.server_tick = packet.server_tick;
            applied.acked_cmd_seq = packet.acked_cmd_seq;
            applied.spawn_count = packet.spawn_count;
            let mut local_player = packet.local_player;
            if matches!(local_player.inventory, InventoryWire::Unchanged) {
                local_player.inventory = base.local_player.inventory.clone();
            }
            applied.local_player = local_player;
            for slot in packet.roster_removed {
                let index = applied
                    .roster_upserts
                    .binary_search_by_key(&slot.as_u8(), |entry| entry.slot.as_u8())
                    .expect("removed roster slot exists in base");
                applied.roster_upserts.remove(index);
            }
            let mut old_roster = applied
                .roster_upserts
                .into_iter()
                .map(|entry| (entry.slot.as_u8(), entry))
                .collect::<BTreeMap<_, _>>();
            for mut entry in packet.roster_upserts {
                let old = old_roster.get(&entry.slot.as_u8());
                if entry.name.is_none() {
                    entry.name = old.and_then(|old| old.name.clone());
                }
                if let (Some(old_pose), Some(pose)) =
                    (old.and_then(|old| old.pose.as_ref()), entry.pose.as_mut())
                    && matches!(pose.inventory, InventoryWire::Unchanged)
                {
                    pose.inventory = old_pose.inventory.clone();
                }
                old_roster.insert(entry.slot.as_u8(), entry);
            }
            applied.roster_upserts = old_roster.into_values().collect();
            let mut movers = applied
                .movers
                .into_iter()
                .map(|mover| (mover.entity, mover))
                .collect::<BTreeMap<_, _>>();
            for id in packet.movers_removed {
                movers.remove(&usize::try_from(id).unwrap());
            }
            for mover in packet.movers {
                movers.insert(mover.entity, mover);
            }
            applied.movers = movers.into_values().collect();
            let mut projectiles = applied
                .projectiles_upserted
                .into_iter()
                .map(|projectile| (projectile.id, projectile))
                .collect::<BTreeMap<_, _>>();
            for id in packet.projectiles_removed {
                projectiles.remove(&id);
            }
            for projectile in packet.projectiles_upserted {
                projectiles.insert(projectile.id, projectile);
            }
            applied.projectiles_upserted = projectiles.into_values().collect();
            applied.projectiles_removed.clear();
            if let EntityVisibilityWire::Delta(changes) = packet.entity_visibility {
                let EntityVisibilityWire::FullBitset { bits, .. } = &mut applied.entity_visibility
                else {
                    panic!("reconstructed base has full visibility");
                };
                for (index, visible) in changes {
                    let byte = usize::from(index) / 8;
                    let mask = 1 << (index % 8);
                    if visible {
                        bits[byte] |= mask;
                    } else {
                        bits[byte] &= !mask;
                    }
                }
            }
            let mut models = applied
                .dynamic_models_upserted
                .into_iter()
                .map(|model| (model.id, model))
                .collect::<BTreeMap<_, _>>();
            for id in packet.dynamic_models_removed {
                models.remove(&id);
            }
            for model in packet.dynamic_models_upserted {
                models.insert(model.id, model);
            }
            applied.dynamic_models_upserted = models.into_values().collect();
            applied.dynamic_models_removed.clear();
            if packet.gametype_hud.is_some() {
                applied.gametype_hud = packet.gametype_hud;
            }
            applied.base_tick = None;
            applied
        }
    };
    applied.base_tick = None;
    applied.roster_removed.clear();
    assert!(
        applied
            .roster_upserts
            .iter()
            .all(|entry| entry.name.is_some())
    );
    assert!(applied.roster_upserts.iter().all(|entry| {
        entry
            .pose
            .as_ref()
            .is_none_or(|pose| !matches!(pose.inventory, InventoryWire::Unchanged))
    }));
    assert!(!matches!(
        applied.local_player.inventory,
        InventoryWire::Unchanged
    ));
    peer.reconstructed
        .insert(applied.server_tick, applied.clone());
    if let Some(oldest) = peer.reconstructed.keys().next().copied()
        && peer.reconstructed.len() > 257
    {
        peer.reconstructed.remove(&oldest);
    }
    applied
}

fn assert_exact_reconstruction(slot: SlotId, applied: &SnapshotPacket, expected: &PublishedFrame) {
    assert_eq!(
        applied.local_player,
        expected
            .locals
            .iter()
            .find(|(owner, _)| *owner == slot)
            .unwrap()
            .1
    );
    let roster = expected
        .roster_views
        .iter()
        .find(|(owner, _)| *owner == slot)
        .unwrap()
        .1
        .clone();
    assert_eq!(applied.roster_upserts, roster);
    assert_eq!(applied.movers, expected.replication.movers);
    let projectiles = expected
        .projectile_views
        .iter()
        .find(|(owner, _)| *owner == slot)
        .unwrap()
        .1
        .clone();
    assert_eq!(applied.projectiles_upserted, projectiles);
    assert_eq!(
        applied.gametype_hud,
        expected
            .hud
            .iter()
            .find(|(owner, _)| *owner == slot)
            .unwrap()
            .1
            .clone()
            .into()
    );
    let EntityVisibilityWire::FullBitset { lump_count, bits } = &applied.entity_visibility else {
        panic!("reconstructed visibility is not a full bitset");
    };
    for index in 0..*lump_count {
        let actual = bits[usize::from(index) / 8] & (1 << (index % 8)) != 0;
        let expected = expected
            .replication
            .lump_visibility
            .iter()
            .find(|(candidate, _)| *candidate == index)
            .is_some_and(|(_, visible)| *visible);
        assert_eq!(actual, expected, "visibility lump {index}");
    }
}
fn decode_server_output(
    outbound: &mut Vec<Outbound>,
    peers: &mut [BenchPeer],
    now: MonoTime,
    delta_datagrams: &mut Vec<usize>,
    measure_delta: bool,
    expected: &PublishedFrame,
) -> usize {
    let mut snapshots = 0;
    for Outbound { addr, datagram } in outbound.drain(..) {
        let length = datagram.as_slice().len();
        let peer = peers
            .iter_mut()
            .find(|peer| peer.address == addr)
            .expect("server output targets one of the ten real peers");
        let events = peer
            .endpoint
            .handle_datagram(now, datagram.as_slice())
            .expect("decode production session datagram");
        if let Some(UnreliableBody::Snapshot(packet)) = events.unreliable {
            snapshots += 1;
            let applied = apply_reconstructed_snapshot(peer, packet.clone());
            assert_exact_reconstruction(peer.slot, &applied, expected);
            if packet.base_tick.is_some() {
                peer.saw_delta_snapshot = true;
                if !packet.movers.is_empty()
                    || matches!(&packet.entity_visibility, EntityVisibilityWire::Delta(changes) if !changes.is_empty())
                {
                    peer.saw_mover_delta = true;
                }
                if measure_delta {
                    delta_datagrams
                        .push(snapshot_datagram_length(datagram.as_slice()).unwrap_or(length));
                }
            } else {
                peer.saw_full_snapshot = true;
            }
        }
    }
    snapshots
}

fn send_peer_commands(
    core: &mut ServerCore,
    peers: &mut [BenchPeer],
    now: MonoTime,
    tick: u64,
    max_datagram_bytes: &mut usize,
) {
    for peer in peers {
        let slot = peer.slot.as_u8();
        let initial_command = peer.next_cmd_seq == 1;
        let movement_phase = (tick / 25 + u64::from(slot) * 3) % 4;
        let (forward, right) = match movement_phase {
            0 => (0.75, 0.0),
            1 => (0.0, 0.75),
            2 => (-0.75, 0.0),
            _ => (0.0, -0.75),
        };
        let turn_phase = (tick + u64::from(slot) * 13) % 80;
        let turn = if turn_phase < 40 {
            turn_phase as f32 * 4.0
        } else {
            (80 - turn_phase) as f32 * 4.0
        };
        let yaw = (f32::from(slot) * 36.0 + turn - 80.0).rem_euclid(360.0);
        let command = UserCmd {
            cmd_seq: peer.next_cmd_seq,
            client_tick: tick as u32,
            walk: WalkCommand {
                forward,
                right,
                view_angles: ViewAngles {
                    yaw,
                    ..ViewAngles::default()
                },
                ..WalkCommand::default()
            },
            weapon: PlayerInput {
                fire: slot < 2 && tick > 0 && tick % 250 == u64::from(slot) * 125,
                select: initial_command.then_some(WeaponId::Machinegun),
                ..PlayerInput::default()
            },
        };
        peer.next_cmd_seq = peer.next_cmd_seq.wrapping_add(1);
        let body = UnreliableBody::UserCmdBatch(UserCmdBatch {
            cmds: vec![command],
        });
        let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
        let length = peer
            .endpoint
            .poll_transmit(now, core.game().published_tick(), Some(&body), &mut scratch)
            .expect("encode continuous real user command");
        if let Some(length) = length {
            *max_datagram_bytes = (*max_datagram_bytes).max(length);
            core.handle_datagram(now, peer.address, &scratch[..length])
                .expect("server handles real peer command");
        }
    }
}
fn send_peer_acks(
    core: &mut ServerCore,
    peers: &mut [BenchPeer],
    now: MonoTime,
    max_datagram_bytes: &mut usize,
) {
    for peer in peers {
        let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
        if let Some(length) = peer
            .endpoint
            .poll_transmit(now, core.game().published_tick(), None, &mut scratch)
            .expect("encode peer ACK and reliable acknowledgements")
        {
            *max_datagram_bytes = (*max_datagram_bytes).max(length);
            core.handle_datagram(now, peer.address, &scratch[..length])
                .expect("server handles peer ACK");
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn run_tick(
    core: &mut ServerCore,
    peers: &mut [BenchPeer],
    now: MonoTime,
    tick: u64,
    delta_datagrams: &mut Vec<usize>,
    measure_delta: bool,
    max_datagram_bytes: &mut usize,
    outbound: &mut Vec<Outbound>,
) -> (usize, Duration) {
    send_peer_commands(core, peers, now, tick, max_datagram_bytes);
    let start = Instant::now();
    core.tick(now).expect("production server-core tick");
    poll_server(core, now, outbound, max_datagram_bytes);
    let elapsed = start.elapsed();
    let expected = core
        .game()
        .frame(None)
        .expect("current benchmark publication");
    let snapshots = decode_server_output(
        outbound,
        peers,
        now,
        delta_datagrams,
        measure_delta,
        &expected,
    );
    send_peer_acks(core, peers, now, max_datagram_bytes);
    (snapshots, elapsed)
}

#[test]
#[ignore = "release-only network performance benchmark; set QF_NET_PERF_JSON=1"]
fn net_performance_benchmark() {
    if std::env::var("QF_NET_PERF_JSON").ok().as_deref() != Some("1") {
        return;
    }

    let bsp = match wbomb1_bsp() {
        Some(Ok(bsp)) => bsp,
        Some(Err(error)) => {
            print_blocker(&format!("wbomb1 unavailable: {error}"));
            return;
        }
        None => {
            print_blocker("wbomb1 unavailable: map_wbomb1.pk3 or maps/wbomb1.bsp not found");
            return;
        }
    };

    // Toggle two real wbomb1 movers while all peers continuously maneuver.
    let mover_init = r#"
        this.benchmark_mover_a = -1;
        this.benchmark_mover_b = -1;
        for entity in g.entities_by_classname("func_explosive") {
            if this.benchmark_mover_a < 0 {
                this.benchmark_mover_a = entity.index;
            } else if this.benchmark_mover_b < 0 {
                this.benchmark_mover_b = entity.index;
            }
        }
    "#;
    let mover_activity = r#"
        let phase = (g.now() / 8) % 500;
        if phase == 0 || phase == 250 {
            g.destroy_mover(this.benchmark_mover_a);
        } else if phase == 1 || phase == 251 {
            g.reset_movers();
        }
        return;
    "#;
    let gametype_source = FREEPLAY_SCRIPT
        .replacen("fn init(g) {", &format!("fn init(g) {{{mover_init}"), 1)
        .replacen("fn tick(g) {", &format!("fn tick(g) {{{mover_activity}"), 1);
    let gametype = match RhaiGametypeHost::compile(&gametype_source) {
        Ok(gametype) => gametype,
        Err(error) => {
            print_blocker(&format!("freeplay Rhai setup failed: {error}"));
            return;
        }
    };
    let flags = ServerFlags {
        pure: false,
        cheats: false,
        instagib: false,
    };
    let config = ServerConfig {
        seed: 0x51A7,
        max_clients: PEER_COUNT,
        flags,
    };
    let mut game = match ServerMatch::from_bsp(config, bsp, Box::new(gametype)) {
        Ok(game) => game,
        Err(error) => {
            print_blocker(&format!("wbomb1 server setup failed: {error}"));
            return;
        }
    };
    let initial_movers = game
        .frame(None)
        .expect("initial wbomb1 frame")
        .replication
        .movers
        .len();
    assert!(
        initial_movers >= 2,
        "wbomb1 must provide two supported movers"
    );
    game.start_match().expect("queue benchmark match start");
    let spawn_count = SpawnCount(NonZeroU32::new(1).expect("nonzero spawn count"));
    let server_data = S2CReliable::ServerData {
        spawn_count,
        gametype: GametypeWire::Freeplay,
        flags,
        map_name: "wbomb1".into(),
        map_entry: "maps/wbomb1.bsp".into(),
        map_sha256: [0; 32],
        content_manifest: Vec::new(),
        content_http_url: None,
        server_info: vec![("name".into(), "qf-net-perf".into())],
        max_clients: PEER_COUNT,
        local_slot: SlotId::new(0).expect("first peer slot"),
        options_schema: game.options_schema().expect("gametype option schema"),
    };
    let mut core = match ServerCore::new(
        NetConfig {
            bind: "127.0.0.1:27910".parse().expect("benchmark bind address"),
            spawn_count,
            snapshot_hz: 125,
            password: None,
            server_data,
            cookie_secret: [0x51; 16],
            token_seed: [0xA8; 32],
        },
        game,
        ActiveSessions::default(),
    ) {
        Ok(core) => core,
        Err(error) => {
            print_blocker(&format!("wbomb1 core setup failed: {error}"));
            return;
        }
    };

    let mut peers = (0..PEER_COUNT)
        .map(|index| connect_peer(&mut core, index, spawn_count))
        .collect::<Vec<_>>();
    assert_eq!(core.human_count(), usize::from(PEER_COUNT));
    core.tick(MonoTime::ZERO)
        .expect("initialize server tick clock");

    let mut now_ms = 0_u64;
    let mut max_datagram_bytes = 0;
    let mut delta_datagrams = Vec::with_capacity(TIMED_SAMPLES * usize::from(PEER_COUNT));
    let mut outbound = Vec::with_capacity(64);
    for tick in 0..WARMUP_SAMPLES as u64 {
        now_ms += 8;
        let (snapshots, _) = run_tick(
            &mut core,
            &mut peers,
            MonoTime(Duration::from_millis(now_ms)),
            tick,
            &mut delta_datagrams,
            false,
            &mut max_datagram_bytes,
            &mut outbound,
        );
        assert_eq!(
            snapshots,
            usize::from(PEER_COUNT),
            "all peers decode a snapshot"
        );
    }
    assert!(peers.iter().all(|peer| peer.saw_full_snapshot));
    assert!(
        peers.iter().all(|peer| peer.saw_mover_delta),
        "each peer receives real mover/visibility deltas from wbomb1"
    );
    assert!(
        peers.iter().all(|peer| peer.saw_delta_snapshot),
        "each full snapshot is ACKed before entering the timed delta workload"
    );

    let mut last_origins = core
        .game()
        .frame(None)
        .expect("warmup benchmark publication")
        .locals
        .iter()
        .map(|(_, player)| player.pmove.origin)
        .collect::<Vec<_>>();
    let mut window_moved = [false; PEER_COUNT as usize];

    let mut timed = Vec::with_capacity(TIMED_SAMPLES);
    for tick_index in 0..TIMED_SAMPLES as u64 {
        now_ms += 8;
        let (snapshots, elapsed) = run_tick(
            &mut core,
            &mut peers,
            MonoTime(Duration::from_millis(now_ms)),
            WARMUP_SAMPLES as u64 + tick_index,
            &mut delta_datagrams,
            true,
            &mut max_datagram_bytes,
            &mut outbound,
        );
        timed.push(elapsed);
        let current_origins = core
            .game()
            .frame(None)
            .expect("timed benchmark publication")
            .locals
            .iter()
            .map(|(_, player)| player.pmove.origin)
            .collect::<Vec<_>>();
        assert_eq!(current_origins.len(), last_origins.len());
        for (index, (previous, current)) in last_origins.iter().zip(&current_origins).enumerate() {
            window_moved[index] |= (*current - *previous).length_squared() > 0.0001;
        }
        last_origins = current_origins;
        if (tick_index + 1).is_multiple_of(100) {
            let window = tick_index / 100;
            assert!(
                window_moved.iter().all(|changed| *changed),
                "all ten peers must physically move in timed 100-tick window {window}: {window_moved:?}"
            );
            window_moved = [false; PEER_COUNT as usize];
        }
        assert!(
            snapshots >= usize::from(PEER_COUNT),
            "all ten production peer endpoints decode the tick snapshot"
        );
    }

    let p99_us = p99_us(&timed);
    let typical_delta_bytes = typical_delta_bytes(&delta_datagrams);
    print_json(p99_us, typical_delta_bytes, max_datagram_bytes);

    assert!(
        p99_us < 1_500,
        "p99 server-core tick plus 10-peer snapshot build/encoding = {p99_us}us"
    );
    assert!(
        typical_delta_bytes < 350,
        "typical real protocol-datagram delta = {typical_delta_bytes}B"
    );
    assert!(
        max_datagram_bytes <= 1_200,
        "maximum real protocol datagram = {max_datagram_bytes}B"
    );
}
