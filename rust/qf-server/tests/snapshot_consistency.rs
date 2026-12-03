// Cross-Area5 prerequisite: the Area5 client/render integration is outside this
// area-4-only checkout, so these checks stop at the real qf_protocol endpoint.
mod common;

use std::collections::BTreeMap;
use std::net::SocketAddr;
use std::num::NonZeroU32;
use std::sync::Arc;
use std::time::Duration;

use common::{bomb_map, world_models};
use qf_math::Vec3;
use qf_protocol::driver::UnreliableBody;
use qf_protocol::{
    C2SReliable, ClientHandshake, EntityVisibilityWire, GametypeHudWire, GametypeWire,
    HandshakeMsg, MonoTime, PacketHeader, PacketKind, PlayerRosterEntry, S2CReliable, ServerFlags,
    SessionEndpoint, SessionToken, SlotId, SnapshotPacket, SpawnCount, decode_handshake_datagram,
    decode_snapshot, encode_handshake_datagram, encode_snapshot,
};
use qf_server::gametype::{BOMB_SCRIPT, RhaiGametypeHost};
use qf_server::net::{ActiveSessions, NetConfig, ServerCore};
use qf_server::{ServerConfig, ServerMatch};
use qf_sim::combat::Projectile;
use qf_sim::combat::Team;
use qf_sim::entities::MoverPose;

// Snapshot fields are cloned from the server's committed publication, not its
// wire delta. They intentionally mirror the whole per-client replicated world.
#[derive(Clone, Debug, PartialEq)]
struct CommittedWorld {
    tick: u32,
    local: qf_protocol::LocalPlayerSnap,
    roster: BTreeMap<u8, PlayerRosterEntry>,
    movers: BTreeMap<usize, MoverPose>,
    projectiles: BTreeMap<u32, Projectile>,
    visibility: BTreeMap<u16, bool>,
    dynamic_models: BTreeMap<u32, qf_protocol::DynamicModelSnap>,
    hud: Option<GametypeHudWire>,
}

impl CommittedWorld {
    fn from_frame(frame: &qf_server::PublishedFrame, local_slot: SlotId) -> Self {
        let local = frame
            .locals
            .iter()
            .find(|(slot, _)| *slot == local_slot)
            .expect("committed local player")
            .1
            .clone();
        let roster = frame
            .roster_views
            .iter()
            .find(|(slot, _)| *slot == local_slot)
            .expect("committed recipient roster")
            .1
            .iter()
            .map(|entry| (entry.slot.as_u8(), entry.clone()))
            .collect();
        let movers = frame
            .replication
            .movers
            .iter()
            .map(|mover| (mover.entity, *mover))
            .collect();
        let projectiles = frame
            .projectile_views
            .iter()
            .find(|(slot, _)| *slot == local_slot)
            .expect("committed recipient projectiles")
            .1
            .iter()
            .map(|item| (item.id, item.clone()))
            .collect();
        let lump_count = frame
            .replication
            .lump_visibility
            .iter()
            .map(|(index, _)| *index)
            .chain(
                frame
                    .replication
                    .movers
                    .iter()
                    .filter_map(|mover| u16::try_from(mover.entity).ok()),
            )
            .max()
            .map_or(0, |index| index.saturating_add(1));
        let visibility = (0..lump_count)
            .map(|index| {
                let visible = frame
                    .replication
                    .lump_visibility
                    .iter()
                    .find(|(candidate, _)| *candidate == index)
                    .is_some_and(|(_, visible)| *visible);
                (index, visible)
            })
            .collect();
        let dynamic_models = frame
            .replication
            .dynamic_models
            .iter()
            .map(|model| {
                let [
                    qf_content::assets::EntityModelReference {
                        model: model_path,
                        attach_to_tag: None,
                        ..
                    },
                ] = model.models.as_slice()
                else {
                    panic!("published dynamic model must have one unattached model")
                };
                (
                    model.id,
                    qf_protocol::DynamicModelSnap {
                        id: model.id,
                        origin: model.origin,
                        yaw_degrees: model.yaw_degrees,
                        model_path: model_path.clone(),
                        skin: model.skin.clone(),
                    },
                )
            })
            .collect();
        let hud = frame
            .hud
            .iter()
            .find(|(slot, _)| *slot == local_slot)
            .map(|(_, hud)| hud.clone());
        Self {
            tick: frame.server_tick,
            local,
            roster,
            movers,
            projectiles,
            visibility,
            dynamic_models,
            hud,
        }
    }

    fn apply(&mut self, packet: &SnapshotPacket) -> Result<(), C2SReliable> {
        match packet.base_tick {
            None => {
                self.roster.clear();
                self.movers.clear();
                self.projectiles.clear();
                self.visibility.clear();
                self.dynamic_models.clear();
                self.hud = None;
                match &packet.entity_visibility {
                    EntityVisibilityWire::FullBitset { lump_count, bits } => {
                        if bits.len() != usize::from(*lump_count).div_ceil(8) {
                            return Err(C2SReliable::RequestFullSnapshot);
                        }
                        for index in 0..*lump_count {
                            let visible = bits[usize::from(index) / 8] & (1 << (index % 8)) != 0;
                            self.visibility.insert(index, visible);
                        }
                    }
                    EntityVisibilityWire::Delta(_) => return Err(C2SReliable::RequestFullSnapshot),
                }
            }
            Some(base_tick) => {
                let distance = packet.server_tick.wrapping_sub(base_tick);
                if self.tick != base_tick || !(1..=256).contains(&distance) {
                    return Err(C2SReliable::RequestFullSnapshot);
                }
                match &packet.entity_visibility {
                    EntityVisibilityWire::FullBitset { lump_count, bits } => {
                        if bits.len() != usize::from(*lump_count).div_ceil(8) {
                            return Err(C2SReliable::RequestFullSnapshot);
                        }
                        self.visibility.clear();
                        for index in 0..*lump_count {
                            let visible = bits[usize::from(index) / 8] & (1 << (index % 8)) != 0;
                            self.visibility.insert(index, visible);
                        }
                    }
                    EntityVisibilityWire::Delta(changes) => {
                        for (index, visible) in changes {
                            self.visibility.insert(*index, *visible);
                        }
                    }
                }
            }
        }

        for slot in &packet.roster_removed {
            self.roster.remove(&slot.as_u8());
        }
        for entry in &packet.roster_upserts {
            let mut entry = entry.clone();
            let old = self.roster.get(&entry.slot.as_u8());
            if entry.name.is_none() {
                let Some(old) = old.and_then(|old| old.name.clone()) else {
                    return Err(C2SReliable::RequestFullSnapshot);
                };
                entry.name = Some(old);
            }
            if let (Some(old_pose), Some(pose)) =
                (old.and_then(|old| old.pose.as_ref()), entry.pose.as_mut())
                && matches!(pose.inventory, qf_protocol::InventoryWire::Unchanged)
            {
                pose.inventory = old_pose.inventory.clone();
            }
            self.roster.insert(entry.slot.as_u8(), entry);
        }
        for id in &packet.movers_removed {
            self.movers.remove(&usize::try_from(*id).unwrap());
        }
        for mover in &packet.movers {
            self.movers.insert(mover.entity, *mover);
        }
        for id in &packet.projectiles_removed {
            self.projectiles.remove(id);
        }
        for projectile in &packet.projectiles_upserted {
            self.projectiles.insert(projectile.id, projectile.clone());
        }
        for id in &packet.dynamic_models_removed {
            self.dynamic_models.remove(id);
        }
        for model in &packet.dynamic_models_upserted {
            self.dynamic_models.insert(model.id, model.clone());
        }
        let mut local = packet.local_player.clone();
        if matches!(local.inventory, qf_protocol::InventoryWire::Unchanged) {
            local.inventory = self.local.inventory.clone();
        }
        self.local = local;
        if let Some(hud) = &packet.gametype_hud {
            self.hud = Some(hud.clone());
        }
        self.tick = packet.server_tick;
        Ok(())
    }
}

struct SnapshotHarness {
    core: ServerCore,
    client: SessionEndpoint<C2SReliable, S2CReliable>,
    address: SocketAddr,
    spawn: SpawnCount,
    now_ms: u64,
    committed: BTreeMap<u32, CommittedWorld>,
    accepted: BTreeMap<u32, CommittedWorld>,
    received: Vec<SnapshotPacket>,
    reliable: Vec<S2CReliable>,
    fragments_reordered: bool,
    missing_base_once: bool,
    forced_full_seen: bool,
    awaiting_forced_full: bool,
}

impl SnapshotHarness {
    fn new() -> Self {
        Self::with_script(BOMB_SCRIPT, common::SyntheticWorld::default())
    }

    fn with_script(script: &str, world: common::SyntheticWorld) -> Self {
        let models = world_models(false);
        let entities = bomb_map(
            &[Vec3::new(0.0, 0.0, 24.0)],
            &[Vec3::new(1_000.0, 0.0, 24.0)],
            Vec3::new(0.0, 0.0, 24.0),
            false,
        );
        let game_type = RhaiGametypeHost::compile(script).unwrap();
        let mut game = ServerMatch::with_world(
            ServerConfig {
                seed: 0xA4_08,
                max_clients: 32,
                flags: ServerFlags {
                    pure: false,
                    cheats: false,
                    instagib: false,
                },
            },
            Arc::new(world),
            Arc::new(common::SyntheticModels::from_models(&models)),
            &entities,
            &models,
            Box::new(game_type),
        )
        .unwrap();
        // A wide roster makes the server's real initial snapshot fragment.
        for index in 0..18_u8 {
            game.add_bot(
                SlotId::new(index).unwrap(),
                format!("bot-{index:02}-{}", "r".repeat(56)),
                Box::new(
                    qf_server::bot::RhaiBotHost::compile("fn init_bot(b) { } fn tick_bot(b) { }")
                        .unwrap(),
                ),
            )
            .unwrap();
        }
        game.tick(&[]).unwrap();
        let spawn = SpawnCount(NonZeroU32::new(7).unwrap());
        let flags = ServerFlags {
            pure: false,
            cheats: false,
            instagib: false,
        };
        let server_data = S2CReliable::ServerData {
            spawn_count: spawn,
            gametype: GametypeWire::Bomb,
            flags,
            map_name: "snapshot-test".into(),
            map_entry: "maps/snapshot-test.bsp".into(),
            map_sha256: [0; 32],
            content_manifest: Vec::new(),
            content_http_url: None,
            server_info: vec![("name".into(), "snapshot-test".into())],
            max_clients: 32,
            local_slot: SlotId::new(0).unwrap(),
            options_schema: Vec::new(),
        };
        let core = ServerCore::new(
            NetConfig {
                bind: "127.0.0.1:27910".parse().unwrap(),
                spawn_count: spawn,
                snapshot_hz: 125,
                password: None,
                server_data,
                cookie_secret: [0x51; 16],
                token_seed: [0xA8; 32],
            },
            game,
            ActiveSessions::default(),
        )
        .unwrap();
        let address = "127.0.0.1:31001".parse().unwrap();
        let mut result = Self {
            core,
            client: SessionEndpoint::new(SessionToken(NonZeroU32::new(1).unwrap()), MonoTime::ZERO),
            address,
            spawn,
            now_ms: 0,
            committed: BTreeMap::new(),
            accepted: BTreeMap::new(),
            received: Vec::new(),
            reliable: Vec::new(),
            fragments_reordered: false,
            missing_base_once: false,
            forced_full_seen: false,
            awaiting_forced_full: false,
        };
        result.connect();
        result
    }

    fn connect(&mut self) {
        let hello = HandshakeMsg::Hello {
            client_nonce: 0x5101,
            version: qf_protocol::types::PROTOCOL_VERSION,
            name: "snapshot-client".into(),
        };
        let connect_template = HandshakeMsg::Connect {
            client_nonce: 0x5101,
            server_challenge: 1,
            user_info: vec![("name".into(), "snapshot-client".into())],
            password: None,
            initial_team: Some(Team::Alpha),
        };
        let mut handshake = ClientHandshake::new(MonoTime::ZERO, hello, connect_template).unwrap();
        self.send_handshake(handshake.poll_transmit(MonoTime::ZERO).unwrap().unwrap());
        let challenge = self.poll_handshake();
        handshake.handle(MonoTime::ZERO, &challenge).unwrap();
        self.send_handshake(handshake.poll_transmit(MonoTime::ZERO).unwrap().unwrap());
        let welcome = self.poll_handshake();
        handshake.handle(MonoTime::ZERO, &welcome).unwrap();
        let HandshakeMsg::Welcome { session_token, .. } = welcome else {
            panic!("server must welcome valid client")
        };
        self.client = SessionEndpoint::new(session_token, MonoTime::ZERO);
        self.client
            .queue_reliable(&C2SReliable::Begin {
                spawn_count: self.spawn,
            })
            .unwrap();
        self.flush_client(MonoTime::ZERO);
    }

    fn send_handshake(&mut self, message: HandshakeMsg) {
        let token = match &message {
            HandshakeMsg::Welcome { session_token, .. }
            | HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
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
            &message,
            &mut bytes,
        )
        .unwrap();
        self.core
            .handle_datagram(MonoTime::ZERO, self.address, &bytes[..len])
            .unwrap();
    }

    fn poll_handshake(&mut self) -> HandshakeMsg {
        let outbound = self
            .core
            .poll_transmit(MonoTime::ZERO)
            .unwrap()
            .expect("server handshake response");
        decode_handshake_datagram(outbound.datagram.as_slice(), None)
            .unwrap()
            .1
    }

    fn committed_now(&mut self) {
        let frame = self.core.game().frame(None).unwrap();
        let slot = SlotId::new(18).unwrap();
        if frame.locals.iter().any(|(local, _)| *local == slot) {
            self.committed
                .insert(frame.server_tick, CommittedWorld::from_frame(&frame, slot));
        }
    }

    fn now(&self) -> MonoTime {
        MonoTime(Duration::from_millis(self.now_ms))
    }

    fn flush_client(&mut self, now: MonoTime) {
        let mut scratch = [0; qf_protocol::types::MAX_DATAGRAM];
        if let Some(len) = self
            .client
            .poll_transmit(now, self.core.game().published_tick(), None, &mut scratch)
            .unwrap()
        {
            self.core
                .handle_datagram(now, self.address, &scratch[..len])
                .unwrap();
            // One endpoint transmit is sufficient here: it drains any current
            // ACK/command packet and avoids inventing an application ACK path.
        }
    }

    fn step(&mut self) {
        self.now_ms += 8;
        let now = self.now();
        self.core.tick(now).unwrap();
        self.committed_now();

        let mut outbound = Vec::new();
        for _ in 0..128 {
            let Some(packet) = self.core.poll_transmit(now).unwrap() else {
                break;
            };
            outbound.push(packet.datagram.as_slice().to_vec());
        }
        let has_fragment_burst = outbound
            .iter()
            .any(|bytes| session_body_tag(bytes) == Some(3));
        if has_fragment_burst {
            let mut fragments = outbound
                .iter()
                .filter(|bytes| session_body_tag(bytes) == Some(3))
                .collect::<Vec<_>>();
            let indices = fragments
                .iter_mut()
                .filter_map(|bytes| session_fragment_index(bytes))
                .collect::<Vec<_>>();
            if indices.windows(2).any(|pair| pair[0] < pair[1]) {
                self.fragments_reordered = true;
            }
            // Reverse the real emitted datagrams. The client endpoint performs
            // its normal sequence checks and in-band fragment reassembly.
            outbound.reverse();
        }

        for bytes in outbound {
            let events = self.client.handle_datagram(now, &bytes).unwrap();
            self.reliable.extend(events.reliable);
            if let Some(UnreliableBody::Snapshot(packet)) = events.unreliable {
                self.accept_packet(packet);
            }
            let replay = self.client.handle_datagram(now, &bytes).unwrap();
            assert!(replay.reliable.is_empty());
            assert!(replay.unreliable.is_none());
        }
        self.flush_client(now);
    }

    fn accept_packet(&mut self, packet: SnapshotPacket) {
        if packet.base_tick.is_none() && self.awaiting_forced_full {
            self.forced_full_seen = true;
            self.awaiting_forced_full = false;
        }
        let mut next = match packet.base_tick {
            None => CommittedWorld {
                tick: packet.server_tick,
                local: packet.local_player.clone(),
                roster: BTreeMap::new(),
                movers: BTreeMap::new(),
                projectiles: BTreeMap::new(),
                visibility: BTreeMap::new(),
                dynamic_models: BTreeMap::new(),
                hud: None,
            },
            Some(base_tick) => {
                if self.missing_base_once {
                    self.accepted.remove(&base_tick);
                    self.missing_base_once = false;
                }
                let Some(base) = self.accepted.get(&base_tick) else {
                    self.client
                        .queue_reliable(&C2SReliable::RequestFullSnapshot)
                        .unwrap();
                    self.awaiting_forced_full = true;
                    self.received.push(packet);
                    return;
                };
                base.clone()
            }
        };
        if let Err(request) = next.apply(&packet) {
            self.client.queue_reliable(&request).unwrap();
            self.received.push(packet);
            return;
        }
        let expected = self
            .committed
            .get(&packet.server_tick)
            .expect("same-tick authoritative frame was retained");
        assert_eq!(
            &next, expected,
            "reconstructed snapshot tick {}",
            packet.server_tick
        );
        self.accepted.insert(packet.server_tick, next);
        self.received.push(packet);
    }
}

fn session_body_tag(bytes: &[u8]) -> Option<u8> {
    if bytes.len() < qf_protocol::types::HEADER_LEN + 11 {
        return None;
    }
    let mut offset = qf_protocol::types::HEADER_LEN;
    let count = usize::from(bytes[offset + 9]);
    offset += 10;
    for _ in 0..count {
        if bytes.len() < offset + 18 {
            return None;
        }
        let chunk_len = usize::from(u16::from_be_bytes([bytes[offset + 16], bytes[offset + 17]]));
        offset += 18 + chunk_len;
    }
    bytes.get(offset).copied()
}

fn session_fragment_index(bytes: &[u8]) -> Option<u8> {
    let body = session_body_tag(bytes)?;
    (body == 3).then(|| bytes[qf_protocol::types::HEADER_LEN + 15])
}

fn assert_snapshot_roundtrip(packet: &SnapshotPacket) {
    let mut bytes = vec![0; qf_protocol::types::MAX_RELIABLE_MESSAGE];
    let length = encode_snapshot(packet, &mut bytes).unwrap();
    assert_eq!(decode_snapshot(&bytes[..length]).unwrap(), *packet);
}

const FAKE_DROPPED_BOMB_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "fake-dropped", team_based: true, spawn_pickups: false, max_players_in_team: 5 } }
fn init(g) { this.saved_pos = [1_000.0, 0.0, 24.0]; }
fn tick(g) { this.saved_pos = g.origin(0); }
fn on_player_joined(g, id) {
    if id == 0 {
        g.set_team(id, 1);
        g.spawn_at(id, [1_000.0, 0.0, 24.0], 180.0);
    } else {
        g.set_team(id, 0);
        g.spawn_at(id, [0.0, 0.0, 24.0], 0.0);
    }
}
fn hud(g, id) {
    #{ gametype: "bomb", match_state: "playing", round_state: "round", bomb: "dropped",
       bomb_carrier: 0, bomb_origin: this.saved_pos, can_shoot: false }
}
"#;

const DYNAMIC_BOMB_HUD_SCRIPT: &str = r#"
fn spawn_filter() { #{ mode_tag: "dynamic-bomb", team_based: false, spawn_pickups: false, max_players_in_team: 0 } }
fn init(g) {
    this.phase_index = 0;
    this.bomb_phase = "dropped";
    this.bomb_origin = [320.0, 0.0, 24.0];
}
fn tick(g) {
    let model = "models/objects/misc/bomb_centered.md3";
    this.bomb_phase = "dropped";
    if this.phase_index == 1 {
        this.bomb_phase = "planted";
    } else if this.phase_index == 2 {
        this.bomb_phase = "armed";
        model = "models/objects/misc/bomb_centered_active.md3";
    }
    g.set_world_model(0, model, this.bomb_origin, 0.0);
    this.phase_index = (this.phase_index + 1) % 3;
}
fn hud(g, id) {
    #{ gametype: "bomb", match_state: "playing", round_state: "round",
       bomb: this.bomb_phase, bomb_origin: this.bomb_origin, can_shoot: false }
}
fn public_objectives(g, id) { [] }
"#;

#[test]
fn human_wire_hides_occluded_position_saved_as_fake_dropped_bomb() {
    let world = common::SyntheticWorld::with_wall(
        Vec3::new(480.0, -100.0, 0.0),
        Vec3::new(520.0, 100.0, 180.0),
    );
    let mut harness = SnapshotHarness::with_script(FAKE_DROPPED_BOMB_SCRIPT, world);
    harness.step();
    harness.step();

    let frame = harness.core.game().frame(None).unwrap();
    let human_slot = SlotId::new(18).unwrap();
    let committed_hud = frame
        .hud
        .iter()
        .find(|(slot, _)| *slot == human_slot)
        .map(|(_, hud)| hud)
        .expect("human HUD publication");
    assert!(matches!(
        committed_hud,
        GametypeHudWire::Bomb(hud) if hud.bomb == "dropped" && hud.bomb_origin.is_none()
    ));
    assert!(frame.replication.dynamic_models.is_empty());

    let wire_hud = harness
        .received
        .iter()
        .rev()
        .filter(|packet| packet.gametype_hud.is_some())
        .find(|packet| packet.server_tick == frame.server_tick)
        .and_then(|packet| packet.gametype_hud.as_ref())
        .expect("human snapshot carries the HUD update");
    assert!(matches!(
        wire_hud,
        GametypeHudWire::Bomb(hud) if hud.bomb == "dropped" && hud.bomb_origin.is_none()
    ));
}

#[test]
fn dynamic_bomb_model_zero_publishes_dropped_planted_and_armed_origin_to_all_players() {
    let mut harness =
        SnapshotHarness::with_script(DYNAMIC_BOMB_HUD_SCRIPT, common::SyntheticWorld::default());
    let expected_origin = Vec3::new(320.0, 0.0, 24.0);
    let mut seen_phases = std::collections::BTreeSet::new();
    harness.step();
    for _ in 0..3 {
        harness.step();
        let frame = harness.core.game().frame(None).unwrap();
        let model = frame
            .replication
            .dynamic_models
            .iter()
            .find(|model| model.id == 0)
            .expect("active DynamicModelId(0) bomb model");
        assert_eq!(model.origin, expected_origin);
        let model_path = model.models[0].model.as_str();
        let phase = frame
            .hud
            .iter()
            .find_map(|(slot, hud)| {
                (*slot == SlotId::new(18).unwrap()).then_some(match hud {
                    GametypeHudWire::Bomb(hud) => hud.bomb.as_str(),
                    _ => "",
                })
            })
            .expect("human HUD phase");
        seen_phases.insert(phase.to_owned());
        let expected_model = if phase == "armed" {
            "models/objects/misc/bomb_centered_active.md3"
        } else {
            "models/objects/misc/bomb_centered.md3"
        };
        assert_eq!(model_path, expected_model);
        for (_, hud) in &frame.hud {
            assert!(matches!(
                hud,
                GametypeHudWire::Bomb(hud)
                    if hud.bomb == phase && hud.bomb_origin == Some(expected_origin)
            ));
        }

        let wire_hud = harness
            .received
            .iter()
            .rev()
            .filter(|packet| packet.server_tick == frame.server_tick)
            .find_map(|packet| packet.gametype_hud.as_ref())
            .expect("wire HUD for this phase");
        assert!(matches!(
            wire_hud,
            GametypeHudWire::Bomb(hud)
                if hud.bomb == phase && hud.bomb_origin == Some(expected_origin)
        ));
    }
    assert_eq!(
        seen_phases,
        ["armed", "dropped", "planted"]
            .into_iter()
            .map(str::to_owned)
            .collect()
    );
}
#[test]
fn full_and_delta_snapshots_reconstruct_committed_frames_across_fragments_and_replay() {
    let mut harness = SnapshotHarness::new();
    for _ in 0..80 {
        harness.step();
        if harness.fragments_reordered && harness.received.len() >= 4 {
            break;
        }
    }
    assert!(
        harness.fragments_reordered,
        "full snapshot fragments were reordered"
    );
    assert!(
        harness
            .received
            .iter()
            .any(|packet| packet.base_tick.is_none()),
        "initial baseline is full"
    );
    assert!(
        harness
            .received
            .iter()
            .any(|packet| packet.base_tick.is_some()),
        "only a packet-ACK from the real client endpoint establishes a delta base"
    );
    for packet in &harness.received {
        assert_snapshot_roundtrip(packet);
    }

    let delta = harness
        .received
        .iter()
        .find(|packet| packet.base_tick.is_some())
        .expect("at least one server delta")
        .clone();
    let base_tick = delta.base_tick.unwrap();
    let mut outside_window = delta.clone();
    outside_window.server_tick = base_tick.wrapping_add(257);
    outside_window.base_tick = Some(base_tick);
    let mut encoded = vec![0; qf_protocol::types::MAX_RELIABLE_MESSAGE];
    let length = encode_snapshot(&outside_window, &mut encoded).unwrap();
    let decoded = decode_snapshot(&encoded[..length]).unwrap();
    let mut reconstructed = harness
        .accepted
        .get(&base_tick)
        .expect("delta base retained")
        .clone();
    assert_eq!(
        reconstructed.apply(&decoded),
        Err(C2SReliable::RequestFullSnapshot),
        "a known base older than the 256-tick window requests a real full snapshot"
    );

    harness.missing_base_once = true;
    let initial_count = harness.received.len();
    for _ in 0..80 {
        harness.step();
        if harness.forced_full_seen && harness.received.len() > initial_count {
            break;
        }
    }
    assert!(
        harness.forced_full_seen,
        "RequestFullSnapshot is transported reliably and the core answers with a full baseline"
    );
}

#[test]
fn metadata_only_snapshots_preserve_hud_and_entity_state() {
    let mut harness = SnapshotHarness::new();
    for _ in 0..100 {
        harness.step();
        if harness
            .received
            .iter()
            .any(|packet| packet.base_tick.is_none())
        {
            break;
        }
    }

    let baseline_tick = harness
        .received
        .iter()
        .find(|packet| packet.base_tick.is_none())
        .expect("the client receives a full baseline")
        .server_tick;
    let baseline = harness
        .accepted
        .get(&baseline_tick)
        .expect("the full baseline reconstructs its committed frame");
    assert!(
        matches!(baseline.hud.as_ref(), Some(GametypeHudWire::Bomb(hud)) if !hud.ready),
        "ready must still be false in the acknowledged baseline"
    );

    harness
        .client
        .queue_reliable(&C2SReliable::ToggleReady)
        .unwrap();
    let has_metadata_hud_update = |harness: &SnapshotHarness| {
        harness.received.iter().any(|packet| {
            let Some(base_tick) = packet.base_tick else {
                return false;
            };
            let Some(base) = harness.accepted.get(&base_tick) else {
                return false;
            };
            packet.movers.is_empty()
                && packet.projectiles_upserted.is_empty()
                && packet.projectiles_removed.is_empty()
                && packet.dynamic_models_upserted.is_empty()
                && packet.dynamic_models_removed.is_empty()
                && matches!(packet.entity_visibility, EntityVisibilityWire::Delta(ref delta) if delta.is_empty())
                && packet
                    .gametype_hud
                    .as_ref()
                    .is_some_and(|hud| base.hud.as_ref() != Some(hud))
                && matches!(packet.gametype_hud, Some(GametypeHudWire::Bomb(ref hud)) if hud.ready)
        })
    };
    for _ in 0..100 {
        harness.step();
        if has_metadata_hud_update(&harness) {
            break;
        }
    }

    assert!(
        has_metadata_hud_update(&harness),
        "the ready command produces a HUD-only replacement in an acknowledged delta; every received packet is reconstructed against its committed tick"
    );
}

#[test]
fn invalid_reliable_ack_for_an_unsent_chunk_is_rejected_without_advancing_the_endpoint() {
    let token = SessionToken(NonZeroU32::new(0x5151).unwrap());
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, MonoTime::ZERO);
    let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token, MonoTime::ZERO);
    server
        .queue_reliable(&S2CReliable::ServerPrint {
            kind: qf_protocol::PrintKind::Info,
            text: "chunked-".repeat(200),
        })
        .unwrap();

    let mut server_bytes = [0; qf_protocol::types::MAX_DATAGRAM];
    let server_len = server
        .poll_transmit(MonoTime::ZERO, 1, None, &mut server_bytes)
        .unwrap()
        .unwrap();
    client
        .handle_datagram(MonoTime::ZERO, &server_bytes[..server_len])
        .unwrap();

    let mut client_bytes = [0; qf_protocol::types::MAX_DATAGRAM];
    let client_len = client
        .poll_transmit(MonoTime::ZERO, 1, None, &mut client_bytes)
        .unwrap()
        .unwrap();
    let valid_ack = client_bytes[..client_len].to_vec();
    let ack_offset = qf_protocol::types::HEADER_LEN + 1;
    client_bytes[ack_offset..ack_offset + 4].copy_from_slice(&1_u32.to_be_bytes());
    assert!(
        server
            .handle_datagram(MonoTime::ZERO, &client_bytes[..client_len])
            .is_err()
    );
    assert_eq!(server.stats().rx_packets, 0);

    server
        .handle_datagram(MonoTime::ZERO, &valid_ack)
        .expect("the endpoint-generated ACK for the emitted chunk remains valid");
    assert_eq!(server.stats().rx_packets, 1);
}
