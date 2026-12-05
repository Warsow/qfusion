use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::net::SocketAddr;
use std::num::NonZeroU32;
use std::time::Duration;

use qf_math::{Vec3, ViewAngles};
use qf_protocol::codec::{PacketHeader, PacketKind, WireReader, decode_header, encode_header};
use qf_protocol::messages::handshake::{HandshakeMsg, decode_handshake, encode_handshake};
use qf_protocol::messages::snapshot::{decode_snapshot, encode_snapshot};
use qf_protocol::messages::usercmd::{decode_usercmd_batch, encode_usercmd_batch};
use qf_protocol::*;
use qf_sim::combat::items::{ITEM_DEFS, ItemId, Powerup};
use qf_sim::combat::pickups::PickupEvent;
use qf_sim::combat::{
    Inventory, PlayerInput, Projectile, Team, WeaponEvent, WeaponId, WeaponState,
};
use qf_sim::entities::{Destination, MoverPose, TriggerEvent, Victim};
use qf_sim::movement::pmove::{PmEvent, PmType, PmoveState, PmoveStats, PredictedEvent};
use qf_sim::movement::walk::WalkCommand;
use qf_sim::sound::{PlayerSound, SoundChannel, SoundEvent, SoundName, SoundPosition};

fn cid(n: u32) -> ClientId {
    ClientId(NonZeroU32::new(n).unwrap())
}
fn token(n: u32) -> SessionToken {
    SessionToken(NonZeroU32::new(n).unwrap())
}
fn spawn(n: u32) -> SpawnCount {
    SpawnCount(NonZeroU32::new(n).unwrap())
}
fn slot(n: u8) -> SlotId {
    SlotId::new(n).unwrap()
}
fn mt(ms: u128) -> MonoTime {
    MonoTime(Duration::from_millis(ms as u64))
}

fn session_header(sequence: u32, tick: u32, token: u32) -> PacketHeader {
    PacketHeader {
        kind: PacketKind::Session,
        payload_len: 0,
        sequence,
        ack: 0,
        ack_bits: 0,
        session_token: token,
        tick,
    }
}

fn inventory_value(value: InventoryWire) -> Inventory {
    match value {
        InventoryWire::Present(inventory) => inventory,
        other => panic!("expected present inventory, got {other:?}"),
    }
}
fn local_snapshot(tick: u32, inventory: Option<Inventory>) -> SnapshotPacket {
    let mut pmove = PmoveState::new(Vec3::new(100.0, -20.0, 64.0));
    pmove.pm_type = PmType::Normal;
    pmove.velocity = Vec3::new(240.0, 3.0, -15.0);
    pmove.flags = 0x1a2b_3c4d;
    pmove.pm_time = -7;
    pmove.gravity = 850;
    pmove.delta_angles = [16, -128, 32767];
    pmove.stats = PmoveStats {
        features: 0xfeed_beef,
        no_user_control: -1,
        knockback: 12,
        crouch_time: 3,
        zoom_time: 4,
        dash_time: 5,
        wall_jump_time: 6,
        no_auto_attack: 7,
        stun: 8,
        max_speed: 900,
        jump_speed: 650,
        dash_speed: 700,
        forward_time: 9,
        crouch_slide_time: 10,
    };
    pmove.view_angles = Vec3::new(12.5, 180.25, -0.5);
    pmove.view_height = 30.25;
    pmove.mins = Vec3::new(-16.0, -16.0, -24.0);
    pmove.maxs = Vec3::new(16.0, 16.0, 40.0);
    SnapshotPacket {
        spawn_count: spawn(1),
        server_tick: tick,
        base_tick: None,
        acked_cmd_seq: 77,
        local_player: LocalPlayerSnap {
            pmove,
            noclip: false,
            alive: true,
            team: Team::Beta,
            health: 85,
            armor: 32,
            can_shoot: true,
            movement_locked: false,
            is_ready: true,
            can_ready: true,
            teleport_seq: 9,
            inventory: inventory.map_or(InventoryWire::Absent, InventoryWire::Present),
        },
        roster_upserts: Vec::new(),
        roster_removed: Vec::new(),
        movers: Vec::new(),
        movers_removed: Vec::new(),
        projectiles_upserted: Vec::new(),
        projectiles_removed: Vec::new(),
        entity_visibility: EntityVisibilityWire::FullBitset {
            lump_count: 16,
            bits: vec![0b0010_0111, 0b1111],
        },
        dynamic_models_upserted: Vec::new(),
        dynamic_models_removed: Vec::new(),
        gametype_hud: Some(GametypeHudWire::Freeplay { can_shoot: true }),
    }
}

fn server_data(paks: usize) -> S2CReliable {
    let mut manifest = Vec::with_capacity(paks);
    for i in 0..paks {
        manifest.push(PakDescriptor {
            pak_name: format!("pak-{i:02}.pk3"),
            size_bytes: 1_000_000 + i as u64,
            sha256: std::array::from_fn(|b| ((i * 37 + b) & 0xff) as u8),
            required: i % 3 != 0,
        });
    }
    S2CReliable::ServerData {
        spawn_count: spawn(3),
        gametype: GametypeWire::Custom("arena".into()),
        flags: ServerFlags {
            pure: true,
            cheats: false,
            instagib: paks > 16,
        },
        map_name: "qf-adversarial".into(),
        map_entry: "maps/qf-adversarial.bsp".into(),
        map_sha256: [0xa5; 32],
        content_manifest: manifest,
        content_http_url: Some("https://example.invalid/qf".into()),
        server_info: vec![
            ("name".into(), "Adversarial".into()),
            ("protocol".into(), "2".into()),
        ],
        max_clients: 16,
        local_slot: slot(7),
        options_schema: vec![GametypeOptionDef {
            id: "speed".into(),
            label: "Speed".into(),
            command: "g_speed".into(),
            kind: OptionKind::SingleSelect,
            choices: vec![OptionChoice {
                value: "fast".into(),
                label: "Fast".into(),
            }],
        }],
    }
}

#[test]
fn golden_header_and_sequence_boundaries_are_stable() {
    let header = PacketHeader {
        kind: PacketKind::Session,
        payload_len: 1172,
        sequence: 0x0102_0304,
        ack: 0x0506_0708,
        ack_bits: 0x090a_0b0c,
        session_token: 0x0d0e_0f10,
        tick: 0x1112_1314,
    };
    let mut bytes = [0_u8; MAX_DATAGRAM];
    encode_header(&header, &mut bytes).unwrap();
    assert_eq!(&bytes[..4], b"QFNP");
    assert_eq!(bytes[4], PROTOCOL_VERSION);
    assert_eq!(bytes[5], 2);
    assert_eq!(&bytes[6..8], &1172_u16.to_be_bytes());
    assert_eq!(decode_header(&bytes[..HEADER_LEN + 1172]).unwrap(), header);

    assert!(sequence_is_newer(1, 0));
    assert!(!sequence_is_newer(0, 1));
    assert!(sequence_is_newer(u32::MAX, u32::MAX - 1));
    assert!(sequence_is_newer(0, u32::MAX));

    let mut latest = None;
    let mut bits = 0;
    assert!(update_ack_window(0, &mut latest, &mut bits));
    assert!(!update_ack_window(0, &mut latest, &mut bits));
    assert_eq!(latest, Some(0));
    assert!(update_ack_window(u32::MAX, &mut latest, &mut bits));
    assert_eq!(latest, Some(0));
    assert_eq!(bits, 1);

    assert!(matches!(
        decode_header(&bytes[..27]),
        Err(ProtocolError::Truncated)
    ));
}

#[test]
fn legacy_headers_and_v3_changed_event_payload_are_rejected_before_body_decode() {
    let mut payload = [0_u8; MAX_DATAGRAM];
    let hello = HandshakeMsg::Hello {
        client_nonce: 0x1020_3040_5060_7080,
        version: 2,
        name: "legacy-client".into(),
    };
    let payload_len = encode_handshake(&hello, &mut payload).unwrap();
    let mut datagram = [0_u8; MAX_DATAGRAM];
    encode_header(
        &PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: payload_len as u16,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: 0,
            tick: 0,
        },
        &mut datagram,
    )
    .unwrap();
    datagram[4] = 2;
    datagram[HEADER_LEN..HEADER_LEN + payload_len].copy_from_slice(&payload[..payload_len]);
    assert_eq!(
        decode_header(&datagram[..HEADER_LEN + payload_len]),
        Err(ProtocolError::UnsupportedVersion(2))
    );

    let changed_payload = S2CReliable::Events {
        server_tick: 10,
        events: vec![NetGameEvent::HitConfirm {
            attacker: slot(1),
            victim: slot(2),
            applied_damage: 12.5,
        }],
    };
    let payload_len = encode_s2c(&changed_payload, &mut payload).unwrap();
    let mut datagram = [0_u8; MAX_DATAGRAM];
    encode_header(
        &PacketHeader {
            kind: PacketKind::Session,
            payload_len: payload_len as u16,
            sequence: 1,
            ack: 0,
            ack_bits: 0,
            session_token: 1,
            tick: 10,
        },
        &mut datagram,
    )
    .unwrap();
    datagram[4] = 2;
    datagram[HEADER_LEN..HEADER_LEN + payload_len].copy_from_slice(&payload[..payload_len]);
    assert_eq!(
        decode_header(&datagram[..HEADER_LEN + payload_len]),
        Err(ProtocolError::UnsupportedVersion(2))
    );
}

#[test]
fn all_handshake_messages_and_every_prefix_are_strict() {
    let messages = [
        HandshakeMsg::Hello {
            client_nonce: 1,
            version: 2,
            name: "flash".into(),
        },
        HandshakeMsg::Challenge {
            client_nonce: 1,
            server_challenge: 2,
        },
        HandshakeMsg::Connect {
            client_nonce: 1,
            server_challenge: 2,
            user_info: vec![("name".into(), "adversarial".into())],
            password: None,
            initial_team: Some(Team::Spectator),
        },
        HandshakeMsg::Welcome {
            client_id: cid(7),
            slot: slot(63),
            session_token: token(9),
            sim_hz: 60,
            snapshot_hz: 20,
        },
        HandshakeMsg::ConnectRejected {
            client_nonce: 1,
            reason: RejectReason::ServerFull,
            message: "full".into(),
        },
        HandshakeMsg::Disconnect {
            client_id: cid(7),
            session_token: token(9),
        },
        HandshakeMsg::Disconnected {
            client_id: cid(7),
            reason: DisconnectReason::ProtocolViolation,
            message: "bad packet".into(),
        },
    ];
    for (tag, msg) in messages.iter().enumerate() {
        let mut out = [0_u8; MAX_DATAGRAM];
        let len = encode_handshake(msg, &mut out).unwrap();
        assert_eq!(out[0], tag as u8);
        assert_eq!(decode_handshake(&out[..len]).unwrap(), *msg);
        for end in 0..len {
            assert!(decode_handshake(&out[..end]).is_err());
        }
        let mut trailing = out[..len].to_vec();
        trailing.push(0);
        assert!(decode_handshake(&trailing).is_err());
    }
    assert!(
        encode_handshake(
            &HandshakeMsg::Hello {
                client_nonce: 0,
                version: PROTOCOL_VERSION,
                name: "x".into()
            },
            &mut [0; 128]
        )
        .is_err()
    );
    assert!(
        encode_handshake(
            &HandshakeMsg::Welcome {
                client_id: cid(1),
                slot: slot(1),
                session_token: token(1),
                sim_hz: 0,
                snapshot_hz: 20
            },
            &mut [0; 128]
        )
        .is_err()
    );
    assert!(matches!(
        SlotId::new(64),
        Err(ProtocolError::InvalidField("slot"))
    ));
}

#[test]
fn usercmd_four_boundary_roundtrip_and_malformed_witnesses() {
    let weapons = [
        WeaponId::Gunblade,
        WeaponId::Machinegun,
        WeaponId::Riotgun,
        WeaponId::Instagun,
    ];
    let batch = UserCmdBatch {
        cmds: (0..4)
            .map(|i| UserCmd {
                cmd_seq: 100 + i,
                client_tick: 200 + i,
                walk: WalkCommand {
                    forward: if i % 2 == 0 { 1.0 } else { -1.0 },
                    right: 0.25,
                    up: -0.5,
                    special: i == 2,
                    zoom: i == 3,
                    view_angles: ViewAngles {
                        pitch: i as f32,
                        yaw: 360.0 - i as f32,
                        roll: -180.0 + i as f32,
                    },
                },
                weapon: PlayerInput {
                    fire: i == 1,
                    select: Some(weapons[i as usize]),
                    cycle: if i == 0 {
                        -128
                    } else if i == 3 {
                        127
                    } else {
                        i as i32
                    },
                },
            })
            .collect(),
    };
    let mut out = [0_u8; 1024];
    let len = encode_usercmd_batch(&batch, &mut out).unwrap();
    assert_eq!(decode_usercmd_batch(&out[..len]).unwrap().cmds.len(), 4);
    for end in 0..len {
        assert!(decode_usercmd_batch(&out[..end]).is_err());
    }
    let mut trailing = out[..len].to_vec();
    trailing.push(0);
    assert!(decode_usercmd_batch(&trailing).is_err());

    let mut bad = batch.clone();
    bad.cmds[0].walk.forward = 1.0001;
    assert!(encode_usercmd_batch(&bad, &mut out).is_err());
    bad = batch.clone();
    bad.cmds[0].weapon.cycle = 128;
    assert!(encode_usercmd_batch(&bad, &mut out).is_err());
    bad = batch.clone();
    bad.cmds[0].walk.view_angles.pitch = f32::NAN;
    assert!(encode_usercmd_batch(&bad, &mut out).is_err());
    assert_eq!(
        encode_usercmd_batch(&batch, &mut [0; 1]),
        Err(ProtocolError::BufferFull)
    );
}

#[test]
fn server_reliable_twenty_paks_and_negative_event_cases() {
    let msg = server_data(20);
    let mut out = [0_u8; 65536];
    let len = encode_s2c(&msg, &mut out).unwrap();
    assert_eq!(decode_s2c(&out[..len]).unwrap(), msg);
    for end in 0..len {
        assert!(decode_s2c(&out[..end]).is_err());
    }

    let mut bad_pak = server_data(1);
    if let S2CReliable::ServerData {
        content_manifest, ..
    } = &mut bad_pak
    {
        content_manifest[0].pak_name = "../evil.pk3".into();
    }
    assert!(encode_s2c(&bad_pak, &mut out).is_err());

    let damage = NetGameEvent::Weapon(WeaponEvent::Damage {
        victim: 63,
        attacker: 62,
        weapon: WeaponId::RocketLauncher,
        amount: 42.5,
    });
    assert!(
        encode_s2c(
            &S2CReliable::Events {
                server_tick: 3,
                events: vec![damage]
            },
            &mut out
        )
        .is_err()
    );

    let out_of_range = NetGameEvent::Pickup {
        event: PickupEvent::PickedUp {
            pickup: 4,
            item: ItemId(ITEM_DEFS.len()),
            player: 63,
        },
        origin: Vec3::new(1.0, 2.0, 3.0),
    };
    assert!(
        encode_s2c(
            &S2CReliable::Events {
                server_tick: 4,
                events: vec![out_of_range]
            },
            &mut out
        )
        .is_err()
    );

    let bad_player = NetGameEvent::Weapon(WeaponEvent::Fired {
        player: 64,
        weapon: WeaponId::Gunblade,
        origin: Vec3::ZERO,
        direction: Vec3::X,
    });
    assert!(
        encode_s2c(
            &S2CReliable::Events {
                server_tick: 5,
                events: vec![bad_player]
            },
            &mut out
        )
        .is_err()
    );
}

#[test]
fn every_supported_net_event_variant_roundtrips() {
    let events = vec![
        NetGameEvent::Weapon(WeaponEvent::Fired {
            player: 63,
            weapon: WeaponId::Instagun,
            origin: Vec3::new(1.0, 2.0, 3.0),
            direction: Vec3::Y,
        }),
        NetGameEvent::Weapon(WeaponEvent::Tracer {
            player: 62,
            weapon: WeaponId::Lasergun,
            from: Vec3::ZERO,
            to: Vec3::new(100.0, 0.0, 0.0),
        }),
        NetGameEvent::Weapon(WeaponEvent::Projectile {
            id: 0xfeed_beef,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(3.0, 4.0, 5.0),
            velocity: Vec3::new(100.0, 0.0, 20.0),
        }),
        NetGameEvent::Weapon(WeaponEvent::Impact {
            weapon: WeaponId::Riotgun,
            origin: Vec3::new(7.0, 8.0, 9.0),
            normal: Vec3::Y,
            victim: Some(63),
        }),
        NetGameEvent::Trigger(TriggerEvent::JumpPad {
            entity: 12,
            actor: Some(3),
            origin: Vec3::new(4.0, 5.0, 6.0),
            velocity: Vec3::new(0.0, 0.0, 900.0),
        }),
        NetGameEvent::Trigger(TriggerEvent::Teleport {
            entity: 13,
            actor: Some(4),
            origin: Vec3::new(-1.0, -2.0, -3.0),
            destination: Destination {
                origin: Vec3::new(10.0, 20.0, 30.0),
                angles: Vec3::new(5.0, 90.0, 0.0),
            },
            velocity: Vec3::new(1.0, 2.0, 3.0),
        }),
        NetGameEvent::Trigger(TriggerEvent::Hurt {
            entity: 14,
            victim: Some(63),
            damage: 25,
            kill: false,
            no_protection: true,
        }),
        NetGameEvent::Trigger(TriggerEvent::Used {
            source: 15,
            target: 16,
        }),
        NetGameEvent::Trigger(TriggerEvent::Message {
            entity: 17,
            text: "checkpoint".into(),
        }),
        NetGameEvent::Trigger(TriggerEvent::Kill {
            entity: 18,
            victim: Some(4),
        }),
        NetGameEvent::Trigger(TriggerEvent::Telefrag {
            entity: 19,
            victim: Victim::Occupant(0x1234),
        }),
        NetGameEvent::Trigger(TriggerEvent::Crush {
            entity: 20,
            victim: None,
            damage: 99,
        }),
        NetGameEvent::Pickup {
            event: PickupEvent::Respawned {
                pickup: 21,
                item: ItemId(0),
            },
            origin: Vec3::new(30.0, 40.0, 50.0),
        },
        NetGameEvent::Sound(SoundEvent::Play {
            sound: SoundName::Path("sounds/world/tele_in".into()),
            position: SoundPosition::World {
                origin: Vec3::new(1.0, 2.0, 3.0),
                attenuation: 1.0,
            },
            volume: 0.75,
            channel: SoundChannel::MuzzleFlash,
        }),
        NetGameEvent::Sound(SoundEvent::LoopStart {
            key: 77,
            sound: SoundName::Player(PlayerSound::Fall(2)),
            position: SoundPosition::Local,
            volume: 1.0,
        }),
        NetGameEvent::Sound(SoundEvent::LoopStop { key: 77 }),
        NetGameEvent::Explosion {
            origin: Vec3::new(1.0, 2.0, 3.0),
        },
        NetGameEvent::KillFeed {
            attacker: Some(slot(63)),
            victim: slot(62),
            weapon: WeaponId::Electrobolt,
        },
        NetGameEvent::Announcement {
            text: "Capture".into(),
        },
        NetGameEvent::attributed_pmove(
            slot(7),
            PredictedEvent {
                event: PmEvent::WallJump,
                parameter: 12,
            },
            Vec3::new(7.0, 8.0, 9.0),
        ),
        NetGameEvent::VictimDamage {
            victim: slot(8),
            applied_damage: 12.5,
        },
        NetGameEvent::HitConfirm {
            attacker: slot(7),
            victim: slot(8),
            applied_damage: 12.5,
        },
    ];
    let mut out = [0_u8; 65536];
    let msg = S2CReliable::Events {
        server_tick: 0xffff_fffe,
        events,
    };
    let len = encode_s2c(&msg, &mut out).unwrap();
    assert_eq!(decode_s2c(&out[..len]).unwrap(), msg);

    let bad = S2CReliable::Events {
        server_tick: 1,
        events: vec![NetGameEvent::Trigger(TriggerEvent::Hurt {
            entity: 1,
            victim: Some(64),
            damage: 1,
            kill: false,
            no_protection: false,
        })],
    };
    assert!(encode_s2c(&bad, &mut out).is_err());

    let nan_sound = S2CReliable::Events {
        server_tick: 1,
        events: vec![NetGameEvent::Sound(SoundEvent::Play {
            sound: SoundName::Path("x".into()),
            position: SoundPosition::World {
                origin: Vec3::new(f32::NAN, 0.0, 0.0),
                attenuation: 1.0,
            },
            volume: 1.0,
            channel: SoundChannel::Auto,
        })],
    };
    assert!(encode_s2c(&nan_sound, &mut out).is_err());
}

#[test]
fn spatial_trigger_and_pmove_helpers_redact_unauthorized_or_unknown_actors() {
    let pad = TriggerEvent::JumpPad {
        entity: 2,
        actor: Some(5),
        origin: Vec3::new(1.0, 2.0, 3.0),
        velocity: Vec3::new(0.0, 0.0, 500.0),
    };
    assert!(NetGameEvent::trigger_for_recipient(pad.clone(), false).is_none());
    assert!(matches!(
        NetGameEvent::trigger_for_recipient(pad, true),
        Some(NetGameEvent::Trigger(TriggerEvent::JumpPad {
            actor: Some(5),
            ..
        }))
    ));
    let unknown = TriggerEvent::Teleport {
        entity: 3,
        actor: None,
        origin: Vec3::new(4.0, 5.0, 6.0),
        destination: Destination {
            origin: Vec3::new(7.0, 8.0, 9.0),
            angles: Vec3::ZERO,
        },
        velocity: Vec3::ZERO,
    };
    assert!(NetGameEvent::trigger_for_recipient(unknown, true).is_none());

    let kind = PredictedEvent {
        event: PmEvent::Jump,
        parameter: 0,
    };
    assert!(
        NetGameEvent::attributed_pmove_for_recipient(slot(5), kind, Vec3::ONE, false).is_none()
    );
    assert!(NetGameEvent::attributed_pmove_for_recipient(slot(5), kind, Vec3::ONE, true).is_some());
}

#[test]
fn reliable_event_batches_preserve_tick_order_and_fit_one_wire_chunk() {
    let mut events: Vec<_> = (0..100)
        .map(|parameter| {
            NetGameEvent::attributed_pmove(
                slot(3),
                PredictedEvent {
                    event: PmEvent::Jump,
                    parameter,
                },
                Vec3::new(parameter as f32, 2.0, 3.0),
            )
        })
        .collect();
    events.push(NetGameEvent::KillFeed {
        attacker: Some(slot(3)),
        victim: slot(4),
        weapon: WeaponId::RocketLauncher,
    });

    let batches = split_events_for_reliable(55, events).unwrap();
    assert!(batches.len() > 2);
    let mut decoded = Vec::new();
    for batch in &batches {
        let S2CReliable::Events {
            server_tick,
            events,
        } = batch
        else {
            panic!("splitter only returns event messages");
        };
        assert_eq!(*server_tick, 55);
        let mut bytes = [0_u8; MAX_RELIABLE_EVENT_BATCH_BYTES];
        let len = encode_s2c(batch, &mut bytes).unwrap();
        assert!(len <= MAX_RELIABLE_EVENT_BATCH_BYTES);
        assert_eq!(decode_s2c(&bytes[..len]).unwrap(), *batch);
        decoded.extend(events.iter().cloned());
    }
    let mut endpoint =
        SessionEndpoint::<S2CReliable, C2SReliable>::new(token(0x5555), MonoTime::ZERO);
    let first = &batches[0];
    endpoint
        .queue_reliable_with_class(first, first.reliability_class())
        .unwrap();
    let mut datagram = [0_u8; MAX_DATAGRAM];
    let datagram_len = endpoint
        .poll_transmit(MonoTime::ZERO, 55, None, &mut datagram)
        .unwrap()
        .unwrap();
    assert!(datagram_len <= MAX_DATAGRAM);

    assert_eq!(decoded.len(), 101);
    assert!(
        decoded[..100]
            .iter()
            .all(|event| event.reliability_class() == ReliableClass::Cosmetic)
    );
    assert!(decoded[..100].iter().enumerate().all(|(index, event)| {
        matches!(event, NetGameEvent::Pmove { kind, .. } if kind.parameter == index as i32)
    }));
    assert_eq!(batches[0].reliability_class(), ReliableClass::Cosmetic);
    assert!(matches!(&decoded[100], NetGameEvent::KillFeed { .. }));
    assert_eq!(
        batches.last().unwrap().reliability_class(),
        ReliableClass::Critical
    );

    assert_eq!(
        split_events_for_reliable(
            56,
            vec![
                NetGameEvent::Pmove {
                    actor: slot(3),
                    kind: PredictedEvent {
                        event: PmEvent::Jump,
                        parameter: 0
                    },
                    origin: Vec3::ZERO,
                };
                MAX_RELIABLE_EVENTS_PER_TICK + 1
            ],
        ),
        Err(ProtocolError::InvalidField("events.count"))
    );
    assert_eq!(
        split_events_for_reliable(
            57,
            vec![NetGameEvent::Announcement {
                text: "x".repeat(900)
            }],
        ),
        Err(ProtocolError::InvalidField("events.event_too_large"))
    );
}

#[test]
fn actual_damage_feedback_is_finite_targeted_and_has_no_spatial_payload() {
    let victim = NetGameEvent::victim_damage_feedback(slot(2), 13.5).unwrap();
    let attacker = NetGameEvent::hit_confirmation(slot(1), slot(2), 13.5).unwrap();
    assert!(
        matches!(&victim, NetGameEvent::VictimDamage { victim: s, applied_damage } if *s == slot(2) && *applied_damage == 13.5)
    );
    assert!(
        matches!(&attacker, NetGameEvent::HitConfirm { attacker: a, victim: v, applied_damage } if *a == slot(1) && *v == slot(2) && *applied_damage == 13.5)
    );
    assert_eq!(
        NetGameEvent::victim_damage_feedback(slot(2), f32::NAN),
        Err(ProtocolError::InvalidField(
            "damage_feedback.applied_damage"
        ))
    );
    assert_eq!(
        NetGameEvent::hit_confirmation(slot(1), slot(2), 0.0),
        Err(ProtocolError::InvalidField(
            "damage_feedback.applied_damage"
        ))
    );

    assert!(
        NetGameEvent::victim_damage_for_recipient(slot(3), slot(2), 13.5)
            .unwrap()
            .is_none()
    );
    assert!(matches!(
        NetGameEvent::victim_damage_for_recipient(slot(2), slot(2), 13.5).unwrap(),
        Some(NetGameEvent::VictimDamage { victim, .. }) if victim == slot(2)
    ));
    assert!(
        NetGameEvent::hit_confirmation_for_recipient(slot(2), slot(1), slot(2), 13.5)
            .unwrap()
            .is_none()
    );
    assert!(matches!(
        NetGameEvent::hit_confirmation_for_recipient(slot(1), slot(1), slot(2), 13.5).unwrap(),
        Some(NetGameEvent::HitConfirm { attacker, victim, .. })
            if attacker == slot(1) && victim == slot(2)
    ));

    for (event, expected_len) in [(victim, 13), (attacker, 14)] {
        let message = S2CReliable::Events {
            server_tick: 10,
            events: vec![event],
        };
        let mut bytes = [0_u8; MAX_RELIABLE_EVENT_BATCH_BYTES];
        let len = encode_s2c(&message, &mut bytes).unwrap();
        assert_eq!(len, expected_len);
        assert_eq!(decode_s2c(&bytes[..len]).unwrap(), message);
    }
}

#[test]
fn cosmetic_backpressure_reserves_capacity_for_critical_reliable_messages() {
    let token = token(0x4545);
    let mut endpoint = SessionEndpoint::<S2CReliable, C2SReliable>::new(token, MonoTime::ZERO);
    let cosmetic = S2CReliable::Events {
        server_tick: 1,
        events: vec![NetGameEvent::Sound(SoundEvent::Play {
            sound: SoundName::Path("sound/test".into()),
            position: SoundPosition::Local,
            volume: 1.0,
            channel: SoundChannel::Auto,
        })],
    };
    for _ in 0..MAX_RELIABLE_COSMETIC_MESSAGES {
        assert_eq!(
            endpoint.queue_reliable_with_class(&cosmetic, ReliableClass::Cosmetic),
            Ok(ReliableAdmission::Queued)
        );
    }
    assert_eq!(
        endpoint.queue_reliable_with_class(&cosmetic, ReliableClass::Cosmetic),
        Ok(ReliableAdmission::Backpressure)
    );
    let critical = S2CReliable::ServerPrint {
        kind: PrintKind::Warning,
        text: "authoritative".into(),
    };
    assert_eq!(
        endpoint.queue_reliable_with_class(&critical, ReliableClass::Critical),
        Ok(ReliableAdmission::Queued)
    );
}

#[test]
fn inventory_reachable_phases_roundtrip_and_reselect_is_reachable() {
    let mut inv_ready = Inventory::default();
    inv_ready.give_weapon(WeaponId::Gunblade, 0);
    inv_ready.give_weapon(WeaponId::RocketLauncher, 5);
    inv_ready.give_weapon(WeaponId::Machinegun, 12);
    inv_ready.add_powerup(Powerup::Quad, 30);
    inv_ready.set_infinite_ammo(true);
    inv_ready.tick(50);
    let mut inv_firing = inv_ready.clone();
    inv_firing.begin_refire();
    let mut inv_up = Inventory::default();
    inv_up.give_weapon(WeaponId::RocketLauncher, 8);
    let mut inv_down = inv_ready.clone();
    inv_down.tick(1);
    assert!(inv_down.request_select(WeaponId::RocketLauncher));
    inv_down.tick(10);
    assert!(inv_down.request_select(WeaponId::Machinegun));

    for inv in [&inv_ready, &inv_firing, &inv_up, &inv_down] {
        let packet = local_snapshot(500, Some(inv.clone()));
        let mut out = [0_u8; 65536];
        let len = encode_snapshot(&packet, &mut out).unwrap();
        let decoded = decode_snapshot(&out[..len]).unwrap();
        let actual = inventory_value(decoded.local_player.inventory);
        for weapon in WeaponId::ALL {
            assert_eq!(actual.owns(weapon), inv.owns(weapon));
            assert_eq!(actual.ammo(weapon), inv.ammo(weapon));
        }
        assert_eq!(actual.selected(), inv.selected());
        assert_eq!(actual.pending(), inv.pending());
        assert_eq!(actual.state(), inv.state());
        assert_eq!(actual.state_remaining_ms(), inv.state_remaining_ms());
        assert_eq!(actual.infinite_ammo(), inv.infinite_ammo());
        assert_eq!(
            actual.powerup_seconds(Powerup::Quad),
            inv.powerup_seconds(Powerup::Quad)
        );
        assert_eq!(
            actual.powerup_seconds(Powerup::Warshell),
            inv.powerup_seconds(Powerup::Warshell)
        );
        assert_eq!(
            actual.powerup_seconds(Powerup::Regen),
            inv.powerup_seconds(Powerup::Regen)
        );
    }

    let mut empty = local_snapshot(501, None);
    empty.local_player.inventory = InventoryWire::Present(Inventory::default());
    let mut out = [0_u8; 65536];
    let len = encode_snapshot(&empty, &mut out).unwrap();
    let decoded = decode_snapshot(&out[..len]).unwrap();
    assert_eq!(
        inventory_value(decoded.local_player.inventory).state(),
        WeaponState::Ready
    );
}

#[test]
fn snapshot_full_delta_timeline_and_fragment_adversarial_paths() {
    let mut base = local_snapshot(100, None);
    base.roster_upserts.push(PlayerRosterEntry {
        slot: slot(0),
        name: Some("alpha".into()),
        is_bot: false,
        team: Team::Alpha,
        alive: true,
        ready: true,
        is_carrier: false,
        teleport_seq: 2,
        pose: Some(PlayerRosterPose {
            origin: Vec3::new(1.0, 2.0, 3.0),
            velocity: Vec3::ZERO,
            yaw: 90.0,
            pitch: -4.0,
            firing_laser: false,
            health: 100,
            armor: 50,
            inventory: InventoryWire::Absent,
        }),
    });
    base.movers.push(MoverPose {
        entity: 3,
        model: 1,
        origin: Vec3::new(10.0, 20.0, 30.0),
        angles: Vec3::new(0.0, 45.0, 0.0),
    });
    base.projectiles_upserted.push(Projectile {
        id: 1,
        owner: 0,
        weapon: WeaponId::RocketLauncher,
        origin: Vec3::new(11.0, 12.0, 13.0),
        velocity: Vec3::new(800.0, 0.0, 0.0),
        age_ms: 25,
    });
    base.dynamic_models_upserted.push(DynamicModelSnap {
        id: 1,
        origin: Vec3::new(40.0, 50.0, 60.0),
        yaw_degrees: 180.0,
        model_path: "models/dynamic.md3".into(),
        skin: Some("red".into()),
    });
    base.entity_visibility = EntityVisibilityWire::FullBitset {
        lump_count: 16,
        bits: vec![0x55, 0x05],
    };

    let mut out = [0_u8; 65536];
    let full_len = encode_snapshot(&base, &mut out).unwrap();
    let full = decode_snapshot(&out[..full_len]).unwrap();
    assert_eq!(full, base);

    let mut delta = local_snapshot(101, None);
    delta.base_tick = Some(100);
    delta.roster_upserts.push(PlayerRosterEntry {
        slot: slot(1),
        name: Some("beta".into()),
        is_bot: true,
        team: Team::Beta,
        alive: true,
        ready: false,
        is_carrier: false,
        teleport_seq: 3,
        pose: Some(PlayerRosterPose {
            origin: Vec3::new(7.0, 8.0, 9.0),
            velocity: Vec3::new(10.0, 0.0, 0.0),
            yaw: 270.0,
            pitch: 10.0,
            firing_laser: true,
            health: 50,
            armor: 20,
            inventory: InventoryWire::Absent,
        }),
    });
    delta.roster_removed.push(slot(0));
    delta.projectiles_upserted.push(Projectile {
        id: 2,
        owner: 1,
        weapon: WeaponId::Plasmagun,
        origin: Vec3::ZERO,
        velocity: Vec3::Y,
        age_ms: 5,
    });
    delta.projectiles_removed.push(1);
    delta.dynamic_models_upserted.push(DynamicModelSnap {
        id: 2,
        origin: Vec3::ZERO,
        yaw_degrees: 45.0,
        model_path: "models/new.md3".into(),
        skin: None,
    });
    delta.dynamic_models_removed.push(1);
    delta.entity_visibility = EntityVisibilityWire::Delta(vec![(2, false), (8, true)]);
    let len = encode_snapshot(&delta, &mut out).unwrap();
    let decoded_delta = decode_snapshot(&out[..len]).unwrap();
    assert_eq!(decoded_delta.base_tick, Some(100));
    assert_eq!(decoded_delta.roster_removed, vec![slot(0)]);
    assert_eq!(decoded_delta.projectiles_removed, vec![1]);

    let mut roster = base.roster_upserts.clone();
    roster.retain(|r| r.slot != slot(0));
    roster.extend(delta.roster_upserts.clone());
    assert_eq!(roster.len(), 1);
    assert_eq!(roster[0].slot, slot(1));
    let mut projectiles = base.projectiles_upserted.clone();
    projectiles.retain(|p| !delta.projectiles_removed.contains(&p.id));
    projectiles.extend(delta.projectiles_upserted.clone());
    let mut dynamics = base.dynamic_models_upserted.clone();
    dynamics.retain(|m| !delta.dynamic_models_removed.contains(&m.id));
    dynamics.extend(delta.dynamic_models_upserted.clone());
    assert_eq!(projectiles.len(), 1);
    assert_eq!(dynamics.len(), 1);

    let many = (0..28).fold(local_snapshot(200, None), |mut p, i| {
        p.dynamic_models_upserted.push(DynamicModelSnap {
            id: i,
            origin: Vec3::new(i as f32, 0.0, 0.0),
            yaw_degrees: i as f32,
            model_path: format!("models/{i}.md3"),
            skin: None,
        });
        p
    });
    let datagrams =
        encode_snapshot_or_fragments(session_header(u32::MAX - 1, 200, 77), false, &many).unwrap();
    assert!(datagrams.datagrams.len() >= 2 && datagrams.datagrams.len() <= 4);
    assert!(
        datagrams
            .datagrams
            .iter()
            .all(|d| d.as_slice().len() <= MAX_DATAGRAM)
    );

    let mut assembler = SnapshotFragmentAssembler::new();
    let mut fragments = Vec::new();
    for datagram in &datagrams.datagrams {
        let bytes = datagram.as_slice();
        let h = decode_header(bytes).unwrap();
        let mut r = WireReader::new(&bytes[HEADER_LEN..]);
        r.read_u8().unwrap();
        r.read_u32().unwrap();
        r.read_u32().unwrap();
        r.read_u8().unwrap();
        assert_eq!(r.read_u8().unwrap(), 3);
        let tick = r.read_u32().unwrap();
        let index = r.read_u8().unwrap();
        let count = r.read_u8().unwrap();
        let len = usize::from(r.read_u16().unwrap());
        let data = r.read_bytes(len).unwrap().to_vec();
        r.finish().unwrap();
        fragments.push(SnapshotFragment {
            server_tick: tick,
            fragment_index: index,
            fragment_count: count,
            data,
        });
        assert_eq!(h.tick, tick);
    }
    let mut assembled = None;
    for fragment in fragments.iter().rev() {
        if let Some(packet) = assembler.push(fragment.clone()).unwrap() {
            assembled = Some(packet);
        }
    }
    assert!(assembled.is_some());
    assert!(assembler.push(fragments[0].clone()).unwrap().is_none());
}

#[test]
fn fragments_reject_conflict_stale_wrap_and_over_four() {
    let mut assembler = SnapshotFragmentAssembler::new();
    let first = SnapshotFragment {
        server_tick: u32::MAX,
        fragment_index: 0,
        fragment_count: 2,
        data: vec![1; MAX_FRAGMENT_DATA],
    };
    let other = SnapshotFragment {
        server_tick: u32::MAX,
        fragment_index: 0,
        fragment_count: 2,
        data: vec![2; MAX_FRAGMENT_DATA],
    };
    assert!(assembler.push(first).is_ok());
    assert!(assembler.push(other).is_err());
    assert!(matches!(
        assembler.push(SnapshotFragment {
            server_tick: 1,
            fragment_index: 1,
            fragment_count: 5,
            data: vec![0; 10]
        }),
        Err(ProtocolError::TooManyFragments(5))
    ));

    let too_many = (0..300).fold(local_snapshot(300, None), |mut p, i| {
        p.dynamic_models_upserted.push(DynamicModelSnap {
            id: i,
            origin: Vec3::ZERO,
            yaw_degrees: 0.0,
            model_path: format!("m{i}.md3"),
            skin: None,
        });
        p
    });
    assert!(matches!(
        encode_snapshot_or_fragments(session_header(10, 300, 77), false, &too_many),
        Err(ProtocolError::TooManyFragments(_))
    ));
}

#[test]
fn handshake_cookie_datagrams_and_retry_timeout_are_deterministic() {
    let cookie = ChallengeCookie::new([0x5a; 16]);
    let peer: SocketAddr = "127.0.0.1:27910".parse().unwrap();
    let value = cookie.generate(peer, 9, 20).unwrap();
    assert!(cookie.verify(peer, 9, 20, value));
    assert!(cookie.verify(peer, 9, 21, value));
    assert_ne!(value, cookie.generate(peer, 9, 21).unwrap());
    assert!(!cookie.verify("127.0.0.2:27910".parse().unwrap(), 9, 20, value));
    assert!(!cookie.verify(peer, 10, 20, value));

    let hello = HandshakeMsg::Hello {
        client_nonce: 55,
        version: PROTOCOL_VERSION,
        name: "client".into(),
    };
    let connect_template = HandshakeMsg::Connect {
        client_nonce: 55,
        server_challenge: 1,
        user_info: Vec::new(),
        password: None,
        initial_team: None,
    };
    let mut client = ClientHandshake::new(MonoTime::ZERO, hello.clone(), connect_template).unwrap();
    assert_eq!(client.poll_transmit(MonoTime::ZERO).unwrap(), Some(hello));
    assert!(client.poll_transmit(mt(100)).unwrap().is_none());
    assert!(
        client
            .handle(
                mt(100),
                &HandshakeMsg::Challenge {
                    client_nonce: 56,
                    server_challenge: 2
                }
            )
            .is_err()
    );
    assert!(
        client
            .handle(
                mt(100),
                &HandshakeMsg::Challenge {
                    client_nonce: 55,
                    server_challenge: 88
                }
            )
            .is_ok()
    );
    let connect = client.poll_transmit(mt(100)).unwrap().unwrap();
    assert!(matches!(
        connect,
        HandshakeMsg::Connect {
            server_challenge: 88,
            ..
        }
    ));
    let welcome = HandshakeMsg::Welcome {
        client_id: cid(4),
        slot: slot(2),
        session_token: token(9),
        sim_hz: 60,
        snapshot_hz: 20,
    };
    client.handle(mt(200), &welcome).unwrap();
    assert_eq!(client.welcome(), Some(&welcome));
    assert!(client.poll_timeout().is_none());

    let header = PacketHeader {
        kind: PacketKind::Handshake,
        payload_len: 0,
        sequence: 0,
        ack: 0,
        ack_bits: 0,
        session_token: 0,
        tick: 0,
    };
    let mut datagram = [0_u8; MAX_DATAGRAM];
    let len = encode_handshake_datagram(
        header,
        &HandshakeMsg::Hello {
            client_nonce: 77,
            version: 2,
            name: "wire".into(),
        },
        &mut datagram,
    )
    .unwrap();
    assert_eq!(
        decode_handshake_datagram(&datagram[..len], Some(0))
            .unwrap()
            .1,
        HandshakeMsg::Hello {
            client_nonce: 77,
            version: 2,
            name: "wire".into()
        }
    );
    assert!(decode_handshake_datagram(&datagram[..len], Some(1)).is_err());
}

#[derive(Clone)]
struct Scheduled {
    bytes: [u8; MAX_DATAGRAM],
    len: usize,
    ready_ms: u128,
    duplicate: bool,
}

struct LossyDuplex {
    seed: u64,
    pending: VecDeque<Scheduled>,
    dropped: usize,
    duplicated: usize,
    reordered: usize,
}
impl LossyDuplex {
    fn new(seed: u64) -> Self {
        Self {
            seed,
            pending: VecDeque::new(),
            dropped: 0,
            duplicated: 0,
            reordered: 0,
        }
    }
    fn next(&mut self) -> u64 {
        self.seed = self
            .seed
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        self.seed
    }
    fn enqueue(&mut self, bytes: &[u8], now_ms: u128) {
        let r = self.next();
        if r % 100 < 3 {
            self.dropped += 1;
            return;
        }
        let duplicate = r.is_multiple_of(31);
        self.duplicated += usize::from(duplicate);
        let mut array = [0_u8; MAX_DATAGRAM];
        array[..bytes.len()].copy_from_slice(bytes);
        self.pending.push_back(Scheduled {
            bytes: array,
            len: bytes.len(),
            ready_ms: now_ms + 100,
            duplicate,
        });
    }
    fn drain_ready(&mut self, now_ms: u128) -> Vec<Vec<u8>> {
        let mut packets = Vec::new();
        let mut i = 0;
        while i < self.pending.len() {
            if self.pending[i].ready_ms <= now_ms {
                let item = self.pending.pop_front().unwrap();
                packets.push(item.bytes[..item.len].to_vec());
                if item.duplicate {
                    packets.push(item.bytes[..item.len].to_vec());
                }
                i = 0;
            } else {
                i += 1;
            }
        }
        if packets.len() >= 2 && (self.next().is_multiple_of(7)) {
            packets.swap(0, 1);
            self.reordered += 1;
        }
        packets
    }
}

fn reliable_chunk_sequences(bytes: &[u8]) -> Vec<u32> {
    let mut reader = WireReader::new(&bytes[HEADER_LEN..]);
    let _flags = reader.read_u8().unwrap();
    let _ack = reader.read_u32().unwrap();
    let _ack_bits = reader.read_u32().unwrap();
    let count = usize::from(reader.read_u8().unwrap());
    let mut sequences = Vec::with_capacity(count);
    for _ in 0..count {
        let sequence = reader.read_u32().unwrap();
        let _message_id = reader.read_u32().unwrap();
        let _chunk_index = reader.read_u16().unwrap();
        let _chunk_count = reader.read_u16().unwrap();
        let _total_len = reader.read_u32().unwrap();
        let chunk_len = usize::from(reader.read_u16().unwrap());
        reader.read_bytes(chunk_len).unwrap();
        sequences.push(sequence);
    }
    sequences
}

#[test]
fn lossy_duplex_delivers_twenty_pak_serverdata_and_later_message_exactly_once() {
    let token_value = token(0xdead_beef);
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token_value, MonoTime::ZERO);
    let mut initial = server_data(20);
    if let S2CReliable::ServerData { options_schema, .. } = &mut initial {
        options_schema.clear();
        for option in 0..8 {
            options_schema.push(GametypeOptionDef {
                id: format!("option-{option}"),
                label: format!("Option {option}"),
                command: format!("g_option_{option}"),
                kind: OptionKind::SingleSelect,
                choices: (0..5)
                    .map(|choice| OptionChoice {
                        value: format!("value-{choice}-{}", "v".repeat(440)),
                        label: format!("label-{choice}-{}", "l".repeat(440)),
                    })
                    .collect(),
            });
        }
    }
    let mut reliable_scratch = [0_u8; MAX_RELIABLE_MESSAGE];
    let encoded_initial_len = encode_s2c(&initial, &mut reliable_scratch).unwrap();
    assert!(
        encoded_initial_len > 32 * 900,
        "fixture must span >32 chunks"
    );
    server.queue_reliable(&initial).unwrap();
    server
        .queue_reliable(&S2CReliable::ServerPrint {
            kind: PrintKind::Info,
            text: "ready".into(),
        })
        .unwrap();
    for i in 0..MAX_RELIABLE_PENDING_MESSAGES - 2 {
        server
            .queue_reliable(&S2CReliable::ServerPrint {
                kind: PrintKind::Info,
                text: format!("queued-{i}"),
            })
            .unwrap();
    }
    assert_eq!(
        server.queue_reliable(&S2CReliable::ServerPrint {
            kind: PrintKind::Info,
            text: "over-capacity".into(),
        }),
        Err(ProtocolError::BufferFull)
    );

    let mut c2s = LossyDuplex::new(0x1234_5678_9abc_def0);
    let mut s2c = LossyDuplex::new(0xfedc_ba98_7654_3210);
    let mut delivered = Vec::new();
    let mut seen_chunks = BTreeSet::new();
    let mut retransmissions = 0_usize;
    let mut last_retransmission_ms = None;
    let mut server_packets = 0_u64;
    let mut client_packets = 0_u64;
    for step in 0..1100u128 {
        let now_ms = step * 10;
        let now = mt(now_ms);
        let mut server_scratch = [0_u8; MAX_DATAGRAM];
        if let Some(len) = server
            .poll_transmit(now, 1234, None, &mut server_scratch)
            .unwrap()
        {
            assert!(len <= MAX_DATAGRAM);
            let datagram = decode_header(&server_scratch[..len]).unwrap();
            assert_eq!(datagram.session_token, token_value.get());
            server_packets += 1;
            for sequence in reliable_chunk_sequences(&server_scratch[..len]) {
                if !seen_chunks.insert(sequence) {
                    retransmissions += 1;
                    last_retransmission_ms = Some(now_ms);
                }
            }
            s2c.enqueue(&server_scratch[..len], now_ms);
        }
        let mut client_scratch = [0_u8; MAX_DATAGRAM];
        if let Some(len) = client
            .poll_transmit(now, 1234, None, &mut client_scratch)
            .unwrap()
        {
            assert!(len <= MAX_DATAGRAM);
            client_packets += 1;
            c2s.enqueue(&client_scratch[..len], now_ms);
        }

        for bytes in s2c.drain_ready(now_ms) {
            let events = client.handle_datagram(now, &bytes).unwrap();
            delivered.extend(events.reliable);
        }
        for bytes in c2s.drain_ready(now_ms) {
            let _ = server.handle_datagram(now, &bytes).unwrap();
        }
    }

    assert!(server_packets >= 2);
    assert!(client_packets >= 1);
    assert_eq!(delivered.len(), MAX_RELIABLE_PENDING_MESSAGES);
    assert!(
        matches!(&delivered[0], S2CReliable::ServerData { content_manifest, options_schema, .. } if content_manifest.len() == 20 && options_schema.len() == 8)
    );
    assert!(
        matches!(&delivered[1], S2CReliable::ServerPrint { kind: PrintKind::Info, text } if text == "ready")
    );
    assert!(delivered[2..].iter().enumerate().all(|(i, message)| matches!(
        message,
        S2CReliable::ServerPrint { kind: PrintKind::Info, text } if text == &format!("queued-{i}")
    )));
    assert!(server_packets > 32);
    assert!(seen_chunks.len() > 32);
    assert!(
        retransmissions > 0,
        "seeded loss must cause reliable retries"
    );
    assert!(
        c2s.dropped + s2c.dropped > 0,
        "seeded transport must drop packets"
    );
    assert!(
        c2s.duplicated + s2c.duplicated > 0,
        "seeded transport must duplicate packets"
    );
    assert!(
        c2s.reordered + s2c.reordered > 0,
        "seeded transport must reorder packets"
    );
    assert!(
        last_retransmission_ms.is_some_and(|last| 10_990 - last >= 500),
        "reliable ACKs should converge after retransmission"
    );
    assert!(server.stats().tx_packets >= 2);
    assert!(client.stats().rx_packets >= 1);
    assert!(server.stats().rtt_ms.is_finite());
    assert!(server.stats().jitter_ms.is_finite());
    assert!((0.0..=100.0).contains(&server.stats().packet_loss_pct));
}

#[test]
fn snapshot_float_and_trailing_negative_cases_are_rejected() {
    let mut pmove_packet = local_snapshot(700, None);
    pmove_packet.local_player.pmove.view_height = f32::INFINITY;
    let mut out = [0_u8; 65536];
    assert!(encode_snapshot(&pmove_packet, &mut out).is_err());
    let mut bomb = local_snapshot(701, None);
    bomb.gametype_hud = Some(GametypeHudWire::Bomb(BombHudWire {
        match_state: "live".into(),
        round_state: "round".into(),
        round: 1,
        clock_ms: 60000,
        score: [3, 2],
        attacker: true,
        carrying: false,
        bomb: "bomb".into(),
        bomb_origin: Some(Vec3::new(1.0, 2.0, 3.0)),
        site: "A".into(),
        plant_site: "B".into(),
        progress: f32::NAN,
        winner: -1,
        can_shoot: true,
        ready: true,
        carrier_pref: false,
        spectating: false,
    }));
    assert!(encode_snapshot(&bomb, &mut out).is_err());
    let mut roster = local_snapshot(702, None);
    roster.roster_upserts.push(PlayerRosterEntry {
        slot: slot(63),
        name: Some("float".into()),
        is_bot: false,
        team: Team::Spectator,
        alive: true,
        ready: false,
        is_carrier: false,
        teleport_seq: 0,
        pose: Some(PlayerRosterPose {
            origin: Vec3::new(f32::NEG_INFINITY, 0.0, 0.0),
            velocity: Vec3::ZERO,
            yaw: 0.0,
            pitch: 0.0,
            firing_laser: false,
            health: 100,
            armor: 0,
            inventory: InventoryWire::Absent,
        }),
    });
    assert!(encode_snapshot(&roster, &mut out).is_err());

    let mut valid = local_snapshot(703, None);
    let len = encode_snapshot(&valid, &mut out).unwrap();
    let mut trailing = out[..len].to_vec();
    trailing.push(0);
    assert!(decode_snapshot(&trailing).is_err());
    for end in 0..len {
        assert!(decode_snapshot(&out[..end]).is_err());
    }

    valid.roster_upserts.push(PlayerRosterEntry {
        slot: slot(63),
        name: Some("one".into()),
        is_bot: false,
        team: Team::Alpha,
        alive: true,
        ready: false,
        is_carrier: false,
        teleport_seq: 0,
        pose: Some(PlayerRosterPose {
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            yaw: 0.0,
            pitch: 0.0,
            firing_laser: false,
            health: 100,
            armor: 0,
            inventory: InventoryWire::Absent,
        }),
    });
    valid.roster_upserts.push(PlayerRosterEntry {
        slot: slot(63),
        name: Some("duplicate".into()),
        is_bot: false,
        team: Team::Beta,
        alive: true,
        ready: false,
        is_carrier: false,
        teleport_seq: 0,
        pose: Some(PlayerRosterPose {
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            yaw: 0.0,
            pitch: 0.0,
            firing_laser: false,
            health: 100,
            armor: 0,
            inventory: InventoryWire::Absent,
        }),
    });
    assert!(encode_snapshot(&valid, &mut out).is_err());
}

#[test]
fn datagram_context_rejects_wrong_token_and_ack_zero_is_explicit() {
    let token_value = token(55);
    let mut endpoint =
        SessionEndpoint::<C2SReliable, S2CReliable>::new(token_value, MonoTime::ZERO);
    let mut scratch = [0_u8; MAX_DATAGRAM];
    let bad_header = PacketHeader {
        kind: PacketKind::Session,
        payload_len: 11,
        sequence: 0,
        ack: 0,
        ack_bits: 0,
        session_token: 56,
        tick: 0,
    };
    encode_header(&bad_header, &mut scratch).unwrap();
    scratch[28] = 0;
    scratch[29..33].copy_from_slice(&0_u32.to_be_bytes());
    scratch[33..37].copy_from_slice(&0_u32.to_be_bytes());
    scratch[37] = 0;
    scratch[38] = 0;
    assert!(
        endpoint
            .handle_datagram(MonoTime::ZERO, &scratch[..39])
            .is_err()
    );
    assert_eq!(endpoint.stats().rx_packets, 0);
}

fn fragment_snapshot(tick: u32, fragment: SnapshotFragment) -> UnreliableBody {
    assert_eq!(fragment.server_tick, tick);
    UnreliableBody::SnapshotFragment(fragment)
}

fn session_body_tag(bytes: &[u8]) -> u8 {
    let mut reader = WireReader::new(&bytes[HEADER_LEN..]);
    let _flags = reader.read_u8().unwrap();
    let _ack = reader.read_u32().unwrap();
    let _ack_bits = reader.read_u32().unwrap();
    let count = usize::from(reader.read_u8().unwrap());
    for _ in 0..count {
        let _sequence = reader.read_u32().unwrap();
        let _message_id = reader.read_u32().unwrap();
        let _index = reader.read_u16().unwrap();
        let _count = reader.read_u16().unwrap();
        let _total = reader.read_u32().unwrap();
        let len = usize::from(reader.read_u16().unwrap());
        reader.read_bytes(len).unwrap();
    }
    reader.read_u8().unwrap()
}

fn snapshot_with_exact_wire_len(target: usize) -> SnapshotPacket {
    for path_len in 0..1100 {
        let mut packet = local_snapshot(810, None);
        packet.dynamic_models_upserted.push(DynamicModelSnap {
            id: 1,
            origin: Vec3::new(1.0, 2.0, 3.0),
            yaw_degrees: 4.0,
            model_path: "x".repeat(path_len),
            skin: None,
        });
        let mut bytes = vec![0_u8; MAX_RELIABLE_MESSAGE];
        if encode_snapshot(&packet, &mut bytes).is_ok_and(|len| len == target) {
            return packet;
        }
    }
    panic!("could not construct snapshot with {target} encoded bytes");
}

#[test]
fn public_driver_mtu_boundaries_and_body_fairness_are_exact() {
    let token_value = token(0x1020_3040);
    let snapshot = snapshot_with_exact_wire_len(1161);
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    let mut scratch = [0_u8; MAX_DATAGRAM];
    let len = server
        .poll_transmit(
            mt(0),
            snapshot.server_tick,
            Some(&UnreliableBody::Snapshot(snapshot)),
            &mut scratch,
        )
        .unwrap()
        .unwrap();
    assert_eq!(len, MAX_DATAGRAM);
    assert_eq!(session_body_tag(&scratch[..len]), 2);
    assert_eq!(
        decode_header(&scratch[..len]).unwrap().payload_len as usize,
        MAX_PAYLOAD
    );

    let boundary_fragment = SnapshotFragment {
        server_tick: 811,
        fragment_index: 0,
        fragment_count: 2,
        data: vec![0x5a; MAX_FRAGMENT_DATA],
    };
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    let len = server
        .poll_transmit(
            mt(0),
            811,
            Some(&fragment_snapshot(811, boundary_fragment)),
            &mut scratch,
        )
        .unwrap()
        .unwrap();
    assert_eq!(len, MAX_DATAGRAM, "1153 fragment bytes must fit exactly");
    assert_eq!(session_body_tag(&scratch[..len]), 3);

    let oversized_fragment = SnapshotFragment {
        server_tick: 812,
        fragment_index: 1,
        fragment_count: 2,
        data: vec![0x5a; MAX_FRAGMENT_DATA + 1],
    };
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    assert!(
        server
            .poll_transmit(
                mt(0),
                812,
                Some(&UnreliableBody::SnapshotFragment(oversized_fragment)),
                &mut scratch,
            )
            .is_err()
    );

    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    server
        .queue_reliable(&S2CReliable::ServerPrint {
            kind: PrintKind::Info,
            text: "r".repeat(3_000),
        })
        .unwrap();
    let body = fragment_snapshot(
        813,
        SnapshotFragment {
            server_tick: 813,
            fragment_index: 1,
            fragment_count: 2,
            data: vec![0x33; 1_152],
        },
    );
    for tick in 0..3 {
        let len = server
            .poll_transmit(mt(tick), 813, Some(&body), &mut scratch)
            .unwrap()
            .unwrap();
        assert_eq!(session_body_tag(&scratch[..len]), 3);
    }
    assert_eq!(
        server.poll_transmit(mt(3), 813, Some(&body), &mut scratch),
        Err(ProtocolError::BufferFull),
        "fair reliable service must signal that the caller should retry the body"
    );
    let reliable_only = server
        .poll_transmit(mt(3), 813, None, &mut scratch)
        .unwrap()
        .unwrap();
    assert_eq!(session_body_tag(&scratch[..reliable_only]), 0);
    let retried_body = server
        .poll_transmit(mt(4), 813, Some(&body), &mut scratch)
        .unwrap()
        .unwrap();
    assert_eq!(session_body_tag(&scratch[..retried_body]), 3);
}

#[test]
fn public_driver_schedules_immediate_and_earliest_reliable_deadlines() {
    let token_value = token(45);
    let mut endpoint =
        SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    endpoint
        .queue_reliable(&S2CReliable::ServerPrint {
            kind: PrintKind::Info,
            text: "x".repeat(1_500),
        })
        .unwrap();
    assert_eq!(endpoint.poll_timeout(), Some(MonoTime::ZERO));
    let mut scratch = [0_u8; MAX_DATAGRAM];
    assert!(
        endpoint
            .poll_transmit(mt(0), 0, None, &mut scratch)
            .unwrap()
            .is_some()
    );
    assert!(
        endpoint
            .poll_transmit(mt(50), 0, None, &mut scratch)
            .unwrap()
            .is_some()
    );
    assert!(
        endpoint
            .poll_transmit(mt(100), 0, None, &mut scratch)
            .unwrap()
            .is_some()
    );
    assert_eq!(endpoint.poll_timeout(), Some(mt(150)));
}

#[test]
fn public_driver_binds_body_directions_and_handshake_terminal_states() {
    let token_value = token(46);
    let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token_value, MonoTime::ZERO);
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    let mut scratch = [0_u8; MAX_DATAGRAM];
    let batch = UserCmdBatch {
        cmds: vec![UserCmd {
            cmd_seq: 1,
            client_tick: 2,
            walk: WalkCommand {
                forward: 0.0,
                right: 0.0,
                up: 0.0,
                special: false,
                zoom: false,
                view_angles: ViewAngles {
                    pitch: 0.0,
                    yaw: 0.0,
                    roll: 0.0,
                },
            },
            weapon: PlayerInput {
                fire: false,
                select: None,
                cycle: 0,
            },
        }],
    };
    let empty_snapshot = local_snapshot(3, None);
    assert!(
        client
            .poll_transmit(
                mt(0),
                2,
                Some(&UnreliableBody::Snapshot(empty_snapshot.clone())),
                &mut scratch
            )
            .is_err()
    );
    assert!(
        server
            .poll_transmit(
                mt(0),
                2,
                Some(&UnreliableBody::UserCmdBatch(batch.clone())),
                &mut scratch
            )
            .is_err()
    );
    assert!(
        client
            .poll_transmit(
                mt(0),
                2,
                Some(&UnreliableBody::UserCmdBatch(batch)),
                &mut scratch
            )
            .unwrap()
            .is_some()
    );
    assert!(
        server
            .poll_transmit(
                mt(0),
                3,
                Some(&UnreliableBody::Snapshot(empty_snapshot)),
                &mut scratch
            )
            .unwrap()
            .is_some()
    );

    let hello = HandshakeMsg::Hello {
        client_nonce: 9,
        version: PROTOCOL_VERSION,
        name: "terminal".into(),
    };
    let connect = HandshakeMsg::Connect {
        client_nonce: 9,
        server_challenge: 1,
        user_info: Vec::new(),
        password: None,
        initial_team: None,
    };
    let mut completed =
        ClientHandshake::new(MonoTime::ZERO, hello.clone(), connect.clone()).unwrap();
    assert_eq!(completed.poll_transmit(mt(0)).unwrap(), Some(hello.clone()));
    completed
        .handle(
            mt(1),
            &HandshakeMsg::Challenge {
                client_nonce: 9,
                server_challenge: 77,
            },
        )
        .unwrap();
    assert!(matches!(
        completed.poll_transmit(mt(1)).unwrap(),
        Some(HandshakeMsg::Connect { .. })
    ));
    let welcome = HandshakeMsg::Welcome {
        client_id: cid(1),
        slot: slot(0),
        session_token: token(2),
        sim_hz: 60,
        snapshot_hz: 20,
    };
    completed.handle(mt(2), &welcome).unwrap();
    assert_eq!(completed.status(), HandshakeStatus::Complete(welcome));
    assert_eq!(completed.poll_transmit(mt(5_000)).unwrap(), None);
    assert!(matches!(completed.status(), HandshakeStatus::Complete(_)));

    let mut rejected = ClientHandshake::new(MonoTime::ZERO, hello, connect).unwrap();
    rejected.poll_transmit(mt(0)).unwrap();
    let rejection = HandshakeMsg::ConnectRejected {
        client_nonce: 9,
        reason: RejectReason::BadPassword,
        message: "no".into(),
    };
    rejected.handle(mt(1), &rejection).unwrap();
    assert_eq!(rejected.poll_transmit(mt(5_000)).unwrap(), None);
    assert!(matches!(
        rejected.status(),
        HandshakeStatus::Rejected {
            reason: RejectReason::BadPassword,
            ..
        }
    ));

    let too_large_hello = HandshakeMsg::Hello {
        client_nonce: 12,
        version: PROTOCOL_VERSION,
        name: "h".repeat(2_000),
    };
    assert!(
        ClientHandshake::new(
            mt(0),
            too_large_hello,
            HandshakeMsg::Connect {
                client_nonce: 12,
                server_challenge: 1,
                user_info: Vec::new(),
                password: None,
                initial_team: None,
            }
        )
        .is_err()
    );
    let too_large_connect = HandshakeMsg::Connect {
        client_nonce: 13,
        server_challenge: 1,
        user_info: vec![("key".into(), "v".repeat(2_000))],
        password: None,
        initial_team: None,
    };
    assert!(
        ClientHandshake::new(
            mt(0),
            HandshakeMsg::Hello {
                client_nonce: 13,
                version: PROTOCOL_VERSION,
                name: "small".into()
            },
            too_large_connect
        )
        .is_err()
    );
}

#[test]
fn reachable_inventory_pending_firing_and_ready_states_roundtrip() {
    let mut inventory = Inventory::default();
    inventory.give_weapon(WeaponId::Gunblade, 0);
    inventory.give_weapon(WeaponId::RocketLauncher, 5);
    inventory.set_ammo(WeaponId::Instagun, 17);
    inventory.add_powerup(Powerup::Warshell, 11);
    inventory.set_infinite_ammo(true);
    inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
    assert!(inventory.request_select(WeaponId::RocketLauncher));
    inventory.begin_refire();
    assert_eq!(inventory.state(), WeaponState::Firing);
    assert_eq!(inventory.pending(), Some(WeaponId::RocketLauncher));

    let roundtrip = |expected: &Inventory, tick| {
        let packet = local_snapshot(tick, Some(expected.clone()));
        let mut bytes = [0_u8; 8_192];
        let len = encode_snapshot(&packet, &mut bytes).unwrap();
        let actual = inventory_value(
            decode_snapshot(&bytes[..len])
                .unwrap()
                .local_player
                .inventory,
        );
        for weapon in WeaponId::ALL {
            assert_eq!(actual.owns(weapon), expected.owns(weapon));
            assert_eq!(actual.ammo(weapon), expected.ammo(weapon));
        }
        for powerup in [Powerup::Quad, Powerup::Warshell, Powerup::Regen] {
            assert_eq!(
                actual.powerup_seconds(powerup),
                expected.powerup_seconds(powerup)
            );
        }
        assert_eq!(actual.selected(), expected.selected());
        assert_eq!(actual.pending(), expected.pending());
        assert_eq!(actual.state(), expected.state());
        assert_eq!(actual.state_remaining_ms(), expected.state_remaining_ms());
        assert_eq!(actual.infinite_ammo(), expected.infinite_ammo());
        actual
    };
    let actual_firing = roundtrip(&inventory, 820);
    assert_eq!(actual_firing.state(), WeaponState::Firing);
    assert_eq!(actual_firing.pending(), Some(WeaponId::RocketLauncher));

    inventory.tick(inventory.state_remaining_ms());
    assert_eq!(inventory.state(), WeaponState::Ready);
    assert_eq!(inventory.pending(), Some(WeaponId::RocketLauncher));
    let actual_ready = roundtrip(&inventory, 821);
    assert_eq!(actual_ready.state(), WeaponState::Ready);
    assert_eq!(actual_ready.pending(), Some(WeaponId::RocketLauncher));
    assert_eq!(
        actual_ready.ammo(WeaponId::Instagun),
        17,
        "unowned ammo is preserved"
    );
}
#[derive(Clone, Debug, PartialEq)]
struct RetainedSnapshotState {
    tick: u32,
    spawn_count: SpawnCount,
    acked_cmd_seq: u32,
    local_player: LocalPlayerSnap,
    roster: BTreeMap<u8, PlayerRosterEntry>,
    movers: BTreeMap<usize, MoverPose>,
    projectiles: BTreeMap<u32, Projectile>,
    visibility_lump_count: u16,
    visibility: BTreeMap<u16, bool>,
    dynamic_models: BTreeMap<u32, DynamicModelSnap>,
    gametype_hud: Option<GametypeHudWire>,
}

impl RetainedSnapshotState {
    fn from_full(packet: &SnapshotPacket) -> Self {
        assert_eq!(packet.base_tick, None);
        let mut state = Self {
            tick: packet.server_tick,
            spawn_count: packet.spawn_count,
            acked_cmd_seq: packet.acked_cmd_seq,
            local_player: packet.local_player.clone(),
            roster: BTreeMap::new(),
            movers: BTreeMap::new(),
            projectiles: BTreeMap::new(),
            visibility_lump_count: 0,
            visibility: BTreeMap::new(),
            dynamic_models: BTreeMap::new(),
            gametype_hud: packet.gametype_hud.clone(),
        };
        state.apply_entities(packet, true);
        state
    }

    fn apply_delta(&mut self, packet: &SnapshotPacket) {
        assert!(packet.base_tick.is_some());
        self.apply_entities(packet, false);
        self.tick = packet.server_tick;
        self.spawn_count = packet.spawn_count;
        self.acked_cmd_seq = packet.acked_cmd_seq;
        self.local_player = packet.local_player.clone();
        self.gametype_hud = packet.gametype_hud.clone();
    }

    fn apply_entities(&mut self, packet: &SnapshotPacket, full: bool) {
        if full {
            self.roster.clear();
            self.movers.clear();
            self.projectiles.clear();
            self.visibility.clear();
            self.dynamic_models.clear();
        }

        for removed in &packet.roster_removed {
            self.roster.remove(&removed.as_u8());
        }
        for entry in &packet.roster_upserts {
            self.roster.insert(entry.slot.as_u8(), entry.clone());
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

        match &packet.entity_visibility {
            EntityVisibilityWire::FullBitset { lump_count, bits } => {
                assert!(
                    full,
                    "a delta must use visibility changes, not a full bitset"
                );
                self.visibility_lump_count = *lump_count;
                self.visibility.clear();
                for index in 0..*lump_count {
                    let byte = usize::from(index / 8);
                    let visible = byte < bits.len() && bits[byte] & (1 << (index % 8)) != 0;
                    self.visibility.insert(index, visible);
                }
            }
            EntityVisibilityWire::Delta(changes) => {
                assert!(
                    !full,
                    "a full snapshot must provide a complete visibility bitset"
                );
                for (index, visible) in changes {
                    self.visibility.insert(*index, *visible);
                }
            }
        }

        for id in &packet.dynamic_models_removed {
            self.dynamic_models.remove(id);
        }
        for model in &packet.dynamic_models_upserted {
            self.dynamic_models.insert(model.id, model.clone());
        }
    }

    fn to_packet(&self) -> SnapshotPacket {
        let mut bits = vec![0_u8; (usize::from(self.visibility_lump_count)).div_ceil(8)];
        for (&index, &visible) in &self.visibility {
            if visible && usize::from(index) < usize::from(self.visibility_lump_count) {
                bits[usize::from(index / 8)] |= 1 << (index % 8);
            }
        }
        SnapshotPacket {
            spawn_count: self.spawn_count,
            server_tick: self.tick,
            base_tick: None,
            acked_cmd_seq: self.acked_cmd_seq,
            local_player: self.local_player.clone(),
            roster_upserts: self.roster.values().cloned().collect(),
            roster_removed: Vec::new(),
            movers: self.movers.values().copied().collect(),
            movers_removed: Vec::new(),
            projectiles_upserted: self.projectiles.values().cloned().collect(),
            projectiles_removed: Vec::new(),
            entity_visibility: EntityVisibilityWire::FullBitset {
                lump_count: self.visibility_lump_count,
                bits,
            },
            dynamic_models_upserted: self.dynamic_models.values().cloned().collect(),
            dynamic_models_removed: Vec::new(),
            gametype_hud: self.gametype_hud.clone(),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
struct BaselineRing {
    capacity: usize,
    entries: VecDeque<(u32, RetainedSnapshotState)>,
}

impl BaselineRing {
    fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            capacity,
            entries: VecDeque::new(),
        }
    }

    fn insert(&mut self, state: RetainedSnapshotState) {
        self.entries.retain(|(tick, _)| *tick != state.tick);
        self.entries.push_back((state.tick, state));
        while self.entries.len() > self.capacity {
            self.entries.pop_front();
        }
    }

    fn get(&self, tick: u32) -> Option<RetainedSnapshotState> {
        self.entries
            .iter()
            .find_map(|(entry_tick, state)| (*entry_tick == tick).then(|| state.clone()))
    }
}

#[derive(Clone, Debug, PartialEq)]
struct RetainedSnapshotReceiver {
    ring: BaselineRing,
    state: Option<RetainedSnapshotState>,
}

impl RetainedSnapshotReceiver {
    fn new(capacity: usize) -> Self {
        Self {
            ring: BaselineRing::new(capacity),
            state: None,
        }
    }

    fn accept(&mut self, packet: &SnapshotPacket) -> Result<(), C2SReliable> {
        match packet.base_tick {
            None => {
                let state = RetainedSnapshotState::from_full(packet);
                self.ring.insert(state.clone());
                self.state = Some(state);
                Ok(())
            }
            Some(base_tick) => {
                let base = self
                    .ring
                    .get(base_tick)
                    .ok_or(C2SReliable::RequestFullSnapshot)?;
                if packet.spawn_count != base.spawn_count {
                    return Err(C2SReliable::RequestFullSnapshot);
                }

                let mut next = base;
                next.apply_delta(packet);
                self.ring.insert(next.clone());
                self.state = Some(next);
                Ok(())
            }
        }
    }
}

fn snapshot_receiver(receiver: &RetainedSnapshotReceiver) -> RetainedSnapshotReceiver {
    receiver.clone()
}

fn assert_rejection_without_mutation(
    receiver: &mut RetainedSnapshotReceiver,
    packet: &SnapshotPacket,
) {
    let before = snapshot_receiver(receiver);
    assert_eq!(
        receiver.accept(packet),
        Err(C2SReliable::RequestFullSnapshot)
    );
    assert_eq!(
        *receiver, before,
        "rejected packets must not mutate any receiver or baseline-ring state"
    );
}

fn full_visibility(lump_count: u16, set: &[u16]) -> EntityVisibilityWire {
    let mut bits = vec![0_u8; usize::from(lump_count).div_ceil(8)];
    for &index in set {
        assert!(index < lump_count);
        bits[usize::from(index / 8)] |= 1 << (index % 8);
    }
    EntityVisibilityWire::FullBitset { lump_count, bits }
}

fn authoritative_world(tick: u32) -> SnapshotPacket {
    let mut world = local_snapshot(tick, None);
    world.spawn_count = spawn(1);
    world.acked_cmd_seq = 700 + tick - 1_000;
    world.local_player.health = 80 + i16::try_from(tick - 1_000).unwrap();
    world.local_player.armor = 40 + i16::try_from(tick - 1_000).unwrap();
    world.local_player.teleport_seq = u8::try_from((tick - 1_000) % 256).unwrap();
    world.gametype_hud = Some(GametypeHudWire::Freeplay {
        can_shoot: tick != 1_002,
    });

    match tick {
        1_000 => {
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(0),
                name: Some("base-player".into()),
                is_bot: false,
                team: Team::Alpha,
                alive: true,
                ready: true,
                is_carrier: false,
                teleport_seq: 1,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(1.0, 2.0, 3.0),
                    velocity: Vec3::new(4.0, 5.0, 6.0),
                    yaw: 7.0,
                    pitch: 8.0,
                    firing_laser: false,
                    health: 100,
                    armor: 40,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(3),
                name: Some("stable-player".into()),
                is_bot: false,
                team: Team::Spectator,
                alive: false,
                ready: true,
                is_carrier: false,
                teleport_seq: 0,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(3.0, 3.0, 3.0),
                    velocity: Vec3::ZERO,
                    yaw: 0.0,
                    pitch: 0.0,
                    firing_laser: false,
                    health: 0,
                    armor: 0,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.movers.push(MoverPose {
                entity: 4,
                model: 8,
                origin: Vec3::new(10.0, 11.0, 12.0),
                angles: Vec3::new(0.0, 90.0, 0.0),
            });
            world.movers.push(MoverPose {
                entity: 7,
                model: 17,
                origin: Vec3::new(70.0, 71.0, 72.0),
                angles: Vec3::new(7.0, 17.0, 27.0),
            });
            world.projectiles_upserted.push(Projectile {
                id: 20,
                owner: 0,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(20.0, 21.0, 22.0),
                velocity: Vec3::new(1.0, 0.0, 0.0),
                age_ms: 10,
            });
            world.entity_visibility = full_visibility(16, &[0, 2, 8]);
            world.dynamic_models_upserted.push(DynamicModelSnap {
                id: 30,
                origin: Vec3::new(30.0, 31.0, 32.0),
                yaw_degrees: 45.0,
                model_path: "models/base.md3".into(),
                skin: Some("blue".into()),
            });
        }
        1_001 => {
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(0),
                name: Some("temporary-player".into()),
                is_bot: true,
                team: Team::Beta,
                alive: true,
                ready: false,
                is_carrier: true,
                teleport_seq: 2,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(2.0, 3.0, 4.0),
                    velocity: Vec3::new(5.0, 6.0, 7.0),
                    yaw: 8.0,
                    pitch: 9.0,
                    firing_laser: true,
                    health: 80,
                    armor: 20,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(1),
                name: Some("new-at-1001".into()),
                is_bot: false,
                team: Team::Alpha,
                alive: true,
                ready: true,
                is_carrier: false,
                teleport_seq: 1,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(11.0, 12.0, 13.0),
                    velocity: Vec3::new(1.0, 2.0, 3.0),
                    yaw: 11.0,
                    pitch: 12.0,
                    firing_laser: false,
                    health: 90,
                    armor: 10,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(3),
                name: Some("stable-player".into()),
                is_bot: false,
                team: Team::Spectator,
                alive: false,
                ready: true,
                is_carrier: false,
                teleport_seq: 0,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(3.0, 3.0, 3.0),
                    velocity: Vec3::ZERO,
                    yaw: 0.0,
                    pitch: 0.0,
                    firing_laser: false,
                    health: 0,
                    armor: 0,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.movers.push(MoverPose {
                entity: 4,
                model: 9,
                origin: Vec3::new(40.0, 41.0, 42.0),
                angles: Vec3::new(1.0, 2.0, 3.0),
            });
            world.movers.push(MoverPose {
                entity: 7,
                model: 17,
                origin: Vec3::new(70.0, 71.0, 72.0),
                angles: Vec3::new(7.0, 17.0, 27.0),
            });
            world.projectiles_upserted.push(Projectile {
                id: 21,
                owner: 1,
                weapon: WeaponId::Plasmagun,
                origin: Vec3::new(21.0, 22.0, 23.0),
                velocity: Vec3::new(0.0, 1.0, 0.0),
                age_ms: 11,
            });
            world.entity_visibility = full_visibility(16, &[1, 2, 7, 8]);
            world.dynamic_models_upserted.push(DynamicModelSnap {
                id: 31,
                origin: Vec3::new(31.0, 32.0, 33.0),
                yaw_degrees: 90.0,
                model_path: "models/temporary.md3".into(),
                skin: None,
            });
        }
        1_002 => {
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(0),
                name: Some("dropped-player".into()),
                is_bot: true,
                team: Team::Beta,
                alive: true,
                ready: false,
                is_carrier: false,
                teleport_seq: 3,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(102.0, 103.0, 104.0),
                    velocity: Vec3::new(20.0, 21.0, 22.0),
                    yaw: 102.0,
                    pitch: 103.0,
                    firing_laser: true,
                    health: 60,
                    armor: 5,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(3),
                name: Some("stable-player".into()),
                is_bot: false,
                team: Team::Spectator,
                alive: false,
                ready: true,
                is_carrier: false,
                teleport_seq: 0,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(3.0, 3.0, 3.0),
                    velocity: Vec3::ZERO,
                    yaw: 0.0,
                    pitch: 0.0,
                    firing_laser: false,
                    health: 0,
                    armor: 0,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(4),
                name: Some("dropped-only".into()),
                is_bot: false,
                team: Team::Alpha,
                alive: true,
                ready: false,
                is_carrier: false,
                teleport_seq: 4,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(4.0, 4.0, 4.0),
                    velocity: Vec3::ZERO,
                    yaw: 4.0,
                    pitch: 4.0,
                    firing_laser: false,
                    health: 40,
                    armor: 4,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.movers.push(MoverPose {
                entity: 4,
                model: 10,
                origin: Vec3::new(100.0, 101.0, 102.0),
                angles: Vec3::new(10.0, 11.0, 12.0),
            });
            world.movers.push(MoverPose {
                entity: 7,
                model: 17,
                origin: Vec3::new(70.0, 71.0, 72.0),
                angles: Vec3::new(7.0, 17.0, 27.0),
            });
            world.projectiles_upserted.push(Projectile {
                id: 22,
                owner: 4,
                weapon: WeaponId::Gunblade,
                origin: Vec3::new(22.0, 23.0, 24.0),
                velocity: Vec3::new(1.0, 1.0, 1.0),
                age_ms: 12,
            });
            world.entity_visibility = full_visibility(16, &[0, 1, 2]);
            world.dynamic_models_upserted.push(DynamicModelSnap {
                id: 32,
                origin: Vec3::new(32.0, 33.0, 34.0),
                yaw_degrees: 180.0,
                model_path: "models/dropped.md3".into(),
                skin: Some("red".into()),
            });
        }
        1_003 => {
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(0),
                name: Some("base-player".into()),
                is_bot: false,
                team: Team::Alpha,
                alive: true,
                ready: true,
                is_carrier: false,
                teleport_seq: 1,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(1.0, 2.0, 3.0),
                    velocity: Vec3::new(4.0, 5.0, 6.0),
                    yaw: 7.0,
                    pitch: 8.0,
                    firing_laser: false,
                    health: 100,
                    armor: 40,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.roster_upserts.push(PlayerRosterEntry {
                slot: slot(3),
                name: Some("stable-player".into()),
                is_bot: false,
                team: Team::Spectator,
                alive: false,
                ready: true,
                is_carrier: false,
                teleport_seq: 0,
                pose: Some(PlayerRosterPose {
                    origin: Vec3::new(3.0, 3.0, 3.0),
                    velocity: Vec3::ZERO,
                    yaw: 0.0,
                    pitch: 0.0,
                    firing_laser: false,
                    health: 0,
                    armor: 0,
                    inventory: InventoryWire::Absent,
                }),
            });
            world.movers.push(MoverPose {
                entity: 4,
                model: 8,
                origin: Vec3::new(10.0, 11.0, 12.0),
                angles: Vec3::new(0.0, 90.0, 0.0),
            });
            world.movers.push(MoverPose {
                entity: 7,
                model: 17,
                origin: Vec3::new(70.0, 71.0, 72.0),
                angles: Vec3::new(7.0, 17.0, 27.0),
            });
            world.projectiles_upserted.push(Projectile {
                id: 20,
                owner: 0,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(20.0, 21.0, 22.0),
                velocity: Vec3::new(1.0, 0.0, 0.0),
                age_ms: 10,
            });
            world.entity_visibility = full_visibility(16, &[0, 2, 7, 8]);
            world.dynamic_models_upserted.push(DynamicModelSnap {
                id: 30,
                origin: Vec3::new(30.0, 31.0, 32.0),
                yaw_degrees: 45.0,
                model_path: "models/base.md3".into(),
                skin: Some("blue".into()),
            });
        }
        _ => {}
    }
    world
}

fn visibility_map(packet: &SnapshotPacket) -> BTreeMap<u16, bool> {
    let mut map = BTreeMap::new();
    match &packet.entity_visibility {
        EntityVisibilityWire::FullBitset { lump_count, bits } => {
            for index in 0..*lump_count {
                let byte = usize::from(index / 8);
                let visible = byte < bits.len() && bits[byte] & (1 << (index % 8)) != 0;
                map.insert(index, visible);
            }
        }
        EntityVisibilityWire::Delta(changes) => {
            for &(index, visible) in changes {
                map.insert(index, visible);
            }
        }
    }
    map
}

fn derive_delta(base: &SnapshotPacket, target: &SnapshotPacket) -> SnapshotPacket {
    let mut delta = local_snapshot(target.server_tick, None);
    delta.spawn_count = target.spawn_count;
    delta.base_tick = Some(base.server_tick);
    delta.acked_cmd_seq = target.acked_cmd_seq;
    delta.local_player = target.local_player.clone();
    delta.gametype_hud = target.gametype_hud.clone();

    let base_roster: BTreeMap<u8, &PlayerRosterEntry> = base
        .roster_upserts
        .iter()
        .map(|entry| (entry.slot.as_u8(), entry))
        .collect();
    let target_roster: BTreeMap<u8, &PlayerRosterEntry> = target
        .roster_upserts
        .iter()
        .map(|entry| (entry.slot.as_u8(), entry))
        .collect();
    for slot_id in base_roster.keys() {
        if !target_roster.contains_key(slot_id) {
            delta.roster_removed.push(slot(*slot_id));
        }
    }
    for (&slot_id, entry) in &target_roster {
        if base_roster
            .get(&slot_id)
            .is_none_or(|base_entry| *base_entry != *entry)
        {
            delta.roster_upserts.push((*entry).clone());
        }
    }

    let base_movers: BTreeMap<usize, MoverPose> = base
        .movers
        .iter()
        .map(|mover| (mover.entity, *mover))
        .collect();
    for id in base_movers.keys() {
        if !target.movers.iter().any(|mover| mover.entity == *id) {
            delta.movers_removed.push(u32::try_from(*id).unwrap());
        }
    }
    for mover in &target.movers {
        if base_movers
            .get(&mover.entity)
            .is_none_or(|base_mover| *base_mover != *mover)
        {
            delta.movers.push(*mover);
        }
    }

    let base_projectiles: BTreeMap<u32, &Projectile> = base
        .projectiles_upserted
        .iter()
        .map(|projectile| (projectile.id, projectile))
        .collect();
    let target_projectiles: BTreeMap<u32, &Projectile> = target
        .projectiles_upserted
        .iter()
        .map(|projectile| (projectile.id, projectile))
        .collect();
    for id in base_projectiles.keys() {
        if !target_projectiles.contains_key(id) {
            delta.projectiles_removed.push(*id);
        }
    }
    for (&id, projectile) in &target_projectiles {
        if base_projectiles
            .get(&id)
            .is_none_or(|base_projectile| *base_projectile != *projectile)
        {
            delta.projectiles_upserted.push((*projectile).clone());
        }
    }

    let base_visibility = visibility_map(base);
    let target_visibility = visibility_map(target);
    let mut visibility_changes = Vec::new();
    for (index, visible) in target_visibility {
        if base_visibility.get(&index).copied() != Some(visible) {
            visibility_changes.push((index, visible));
        }
    }
    delta.entity_visibility = EntityVisibilityWire::Delta(visibility_changes);

    let base_models: BTreeMap<u32, &DynamicModelSnap> = base
        .dynamic_models_upserted
        .iter()
        .map(|model| (model.id, model))
        .collect();
    let target_models: BTreeMap<u32, &DynamicModelSnap> = target
        .dynamic_models_upserted
        .iter()
        .map(|model| (model.id, model))
        .collect();
    for id in base_models.keys() {
        if !target_models.contains_key(id) {
            delta.dynamic_models_removed.push(*id);
        }
    }
    for (&id, model) in &target_models {
        if base_models
            .get(&id)
            .is_none_or(|base_model| *base_model != *model)
        {
            delta.dynamic_models_upserted.push((*model).clone());
        }
    }

    delta
}

fn roundtrip_snapshot(packet: &SnapshotPacket, bytes: &mut [u8]) -> SnapshotPacket {
    let len = encode_snapshot(packet, bytes).unwrap();
    let decoded = decode_snapshot(&bytes[..len]).unwrap();
    assert_eq!(&decoded, packet);
    decoded
}

#[test]
fn full_delta_timeline_applies_all_maps_and_requests_full_on_missing_base() {
    let world1000 = authoritative_world(1_000);
    let world1001 = authoritative_world(1_001);
    let world1002 = authoritative_world(1_002);
    let world1003 = authoritative_world(1_003);

    let delta1001 = derive_delta(&world1000, &world1001);
    let delta1002 = derive_delta(&world1001, &world1002);
    let delta1003 = derive_delta(&world1001, &world1003);

    let mut bytes = vec![0_u8; MAX_RELIABLE_MESSAGE];
    let baseline = roundtrip_snapshot(&world1000, &mut bytes);
    let decoded_delta1001 = roundtrip_snapshot(&delta1001, &mut bytes);
    let decoded_delta1002 = roundtrip_snapshot(&delta1002, &mut bytes);
    let decoded_delta1003 = roundtrip_snapshot(&delta1003, &mut bytes);

    let mut receiver = RetainedSnapshotReceiver::new(32);
    receiver.accept(&baseline).unwrap();
    receiver.accept(&decoded_delta1001).unwrap();

    // Tick 1002 is deliberately dropped.  Tick 1003 still names retained tick 1001.
    assert_eq!(decoded_delta1003.base_tick, Some(1_001));
    receiver.accept(&decoded_delta1003).unwrap();

    let reconstructed = receiver.state.as_ref().unwrap().to_packet();
    assert_eq!(
        reconstructed, world1003,
        "1003 must equal the independently authored authoritative world exactly"
    );

    let mut missing = local_snapshot(1_004, None);
    missing.base_tick = Some(1_002);
    assert_rejection_without_mutation(&mut receiver, &missing);

    let mut wrong_spawn = decoded_delta1003.clone();
    wrong_spawn.server_tick = 1_004;
    wrong_spawn.spawn_count = spawn(2);
    assert_rejection_without_mutation(&mut receiver, &wrong_spawn);

    let mut evicted = RetainedSnapshotReceiver::new(32);
    for tick in 2_000..=2_032 {
        evicted.accept(&authoritative_world(tick)).unwrap();
    }
    let mut evicted_base = local_snapshot(2_033, None);
    evicted_base.base_tick = Some(2_000);
    assert_rejection_without_mutation(&mut evicted, &evicted_base);

    let mut recovery = authoritative_world(1_005);
    recovery.spawn_count = spawn(2);
    recovery.roster_upserts = vec![PlayerRosterEntry {
        slot: slot(2),
        name: Some("recovered".into()),
        is_bot: false,
        team: Team::Spectator,
        alive: false,
        ready: false,
        is_carrier: false,
        teleport_seq: 3,
        pose: Some(PlayerRosterPose {
            origin: Vec3::new(2.0, 2.0, 2.0),
            velocity: Vec3::ZERO,
            yaw: 0.0,
            pitch: 0.0,
            firing_laser: false,
            health: 0,
            armor: 0,
            inventory: InventoryWire::Absent,
        }),
    }];
    recovery.movers = vec![MoverPose {
        entity: 6,
        model: 12,
        origin: Vec3::new(6.0, 6.0, 6.0),
        angles: Vec3::ZERO,
    }];
    recovery.projectiles_upserted = vec![Projectile {
        id: 22,
        owner: 2,
        weapon: WeaponId::Gunblade,
        origin: Vec3::new(2.0, 3.0, 4.0),
        velocity: Vec3::ZERO,
        age_ms: 0,
    }];
    recovery.entity_visibility = full_visibility(4, &[0, 3]);
    recovery.dynamic_models_upserted = vec![DynamicModelSnap {
        id: 32,
        origin: Vec3::ZERO,
        yaw_degrees: 0.0,
        model_path: "models/recovery.md3".into(),
        skin: None,
    }];
    let recovery = roundtrip_snapshot(&recovery, &mut bytes);
    receiver.accept(&recovery).unwrap();
    assert_eq!(receiver.state.as_ref().unwrap().to_packet(), recovery);

    // Keep 1002 decoded as evidence that the dropped codec packet was valid.
    assert_eq!(decoded_delta1002.server_tick, 1_002);
    assert_eq!(decoded_delta1002.base_tick, Some(1_001));
}

fn fragmentable_snapshot(tick: u32, model_count: usize) -> SnapshotPacket {
    let mut packet = local_snapshot(tick, None);
    packet.dynamic_models_upserted = (0..model_count)
        .map(|id| DynamicModelSnap {
            id: id as u32,
            origin: Vec3::new(id as f32, 1.0, 2.0),
            yaw_degrees: 3.0,
            model_path: format!("models/{}.md3", "x".repeat(100)),
            skin: None,
        })
        .collect();
    packet
}

#[test]
fn fragment_count_boundaries_loss_reorder_reset_and_tick_wrap_are_publicly_checked() {
    let header = session_header(u32::MAX - 2, 900, token(77).get());
    let one = local_snapshot(900, None);
    let one_datagram = encode_snapshot_or_fragments(header, false, &one).unwrap();
    assert_eq!(one_datagram.datagrams.len(), 1);
    assert_eq!(
        one_datagram.datagrams[0].as_slice().len(),
        HEADER_LEN + 11 + encode_snapshot_len(&one)
    );

    for expected_count in 2..=4_u8 {
        let packet = (1..100)
            .map(|count| fragmentable_snapshot(900 + u32::from(expected_count), count))
            .find(|candidate| {
                let mut out = vec![0_u8; MAX_RELIABLE_MESSAGE];
                encode_snapshot(candidate, &mut out).is_ok_and(|len| {
                    len > 1161 && len.div_ceil(MAX_FRAGMENT_DATA) == usize::from(expected_count)
                })
            })
            .expect("fixture can be tuned to each legal fragment count");
        let mut serialized = vec![0_u8; MAX_RELIABLE_MESSAGE];
        let serialized_len = encode_snapshot(&packet, &mut serialized).unwrap();
        serialized.truncate(serialized_len);
        let count = serialized_len.div_ceil(MAX_FRAGMENT_DATA) as u8;
        let fragments: Vec<_> = (0..count)
            .map(|index| {
                let start = usize::from(index) * MAX_FRAGMENT_DATA;
                let end = serialized.len().min(start + MAX_FRAGMENT_DATA);
                SnapshotFragment {
                    server_tick: packet.server_tick,
                    fragment_index: index,
                    fragment_count: count,
                    data: serialized[start..end].to_vec(),
                }
            })
            .collect();
        assert_eq!(fragments[0].data.len(), MAX_FRAGMENT_DATA);
        let mut assembler = SnapshotFragmentAssembler::new();
        for fragment in fragments.iter().skip(1).rev() {
            assert!(assembler.push(fragment.clone()).unwrap().is_none());
        }
        let assembled = assembler.push(fragments[0].clone()).unwrap().unwrap();
        assert_eq!(assembled, packet);
        assert!(assembler.push(fragments[0].clone()).unwrap().is_none());

        let mut lossy = SnapshotFragmentAssembler::new();
        for fragment in fragments.iter().take(usize::from(count - 1)) {
            assert!(lossy.push(fragment.clone()).unwrap().is_none());
        }
        lossy.reset();
        assert!(lossy.push(fragments[0].clone()).unwrap().is_none());
    }

    let mut assembler = SnapshotFragmentAssembler::new();
    for tick in [u32::MAX, 0] {
        assert!(
            assembler
                .push(SnapshotFragment {
                    server_tick: tick,
                    fragment_index: 0,
                    fragment_count: 2,
                    data: vec![tick as u8; MAX_FRAGMENT_DATA],
                })
                .unwrap()
                .is_none()
        );
    }
    assert!(
        assembler
            .push(SnapshotFragment {
                server_tick: u32::MAX - 1,
                fragment_index: 0,
                fragment_count: 2,
                data: vec![0; MAX_FRAGMENT_DATA],
            })
            .is_err()
    );
}

fn encode_snapshot_len(packet: &SnapshotPacket) -> usize {
    let mut out = vec![0_u8; MAX_RELIABLE_MESSAGE];
    encode_snapshot(packet, &mut out).unwrap()
}
fn corrupt_unique_float(bytes: &[u8], finite: f32, replacement: f32) -> Vec<u8> {
    let needle = finite.to_bits().to_be_bytes();
    let offsets: Vec<_> = bytes
        .windows(4)
        .enumerate()
        .filter_map(|(offset, window)| (window == needle).then_some(offset))
        .collect();
    assert_eq!(
        offsets.len(),
        1,
        "test sentinel must identify exactly one field"
    );
    let mut corrupted = bytes.to_vec();
    corrupted[offsets[0]..offsets[0] + 4].copy_from_slice(&replacement.to_bits().to_be_bytes());
    corrupted
}

fn assert_snapshot_float_rejected(fixture: &SnapshotPacket, setter: fn(&mut SnapshotPacket, f32)) {
    const SENTINEL: f32 = 12_345.25;
    let mut valid = fixture.clone();
    setter(&mut valid, SENTINEL);
    let mut scratch = vec![0_u8; MAX_RELIABLE_MESSAGE];
    let len = encode_snapshot(&valid, &mut scratch).unwrap();
    let valid_bytes = scratch[..len].to_vec();
    for invalid in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
        let mut candidate = valid.clone();
        setter(&mut candidate, invalid);
        assert!(encode_snapshot(&candidate, &mut scratch).is_err());
        let corrupt = corrupt_unique_float(&valid_bytes, SENTINEL, invalid);
        assert!(decode_snapshot(&corrupt).is_err());
    }
}

fn populated_float_snapshot() -> SnapshotPacket {
    let mut packet = local_snapshot(1_200, None);
    packet.roster_upserts.push(PlayerRosterEntry {
        slot: slot(3),
        name: Some("float-roster".into()),
        is_bot: false,
        team: Team::Alpha,
        alive: true,
        ready: false,
        is_carrier: false,
        teleport_seq: 0,
        pose: Some(PlayerRosterPose {
            origin: Vec3::new(1.0, 2.0, 3.0),
            velocity: Vec3::new(4.0, 5.0, 6.0),
            yaw: 7.0,
            pitch: 8.0,
            firing_laser: false,
            health: 100,
            armor: 0,
            inventory: InventoryWire::Absent,
        }),
    });
    packet.movers.push(MoverPose {
        entity: 1,
        model: 2,
        origin: Vec3::new(9.0, 10.0, 11.0),
        angles: Vec3::new(12.0, 13.0, 14.0),
    });
    packet.projectiles_upserted.push(Projectile {
        id: 1,
        owner: 3,
        weapon: WeaponId::RocketLauncher,
        origin: Vec3::new(15.0, 16.0, 17.0),
        velocity: Vec3::new(18.0, 19.0, 20.0),
        age_ms: 21,
    });
    packet.dynamic_models_upserted.push(DynamicModelSnap {
        id: 4,
        origin: Vec3::new(22.0, 23.0, 24.0),
        yaw_degrees: 25.0,
        model_path: "models/float.md3".into(),
        skin: None,
    });
    packet.gametype_hud = Some(GametypeHudWire::Bomb(BombHudWire {
        match_state: "match".into(),
        round_state: "live".into(),
        round: 2,
        clock_ms: 20_000,
        score: [1, 0],
        attacker: true,
        carrying: false,
        bomb: "bomb".into(),
        bomb_origin: Some(Vec3::new(26.0, 27.0, 28.0)),
        site: "A".into(),
        plant_site: "B".into(),
        progress: 0.25,
        winner: -1,
        can_shoot: true,
        ready: false,
        carrier_pref: false,
        spectating: false,
    }));
    packet
}

fn assert_usercmd_float_rejected(fixture: &UserCmdBatch, setter: fn(&mut UserCmdBatch, f32)) {
    const SENTINEL: f32 = 0.375;
    let mut valid = fixture.clone();
    setter(&mut valid, SENTINEL);
    let mut scratch = [0_u8; 1_024];
    let len = encode_usercmd_batch(&valid, &mut scratch).unwrap();
    let valid_bytes = scratch[..len].to_vec();
    for invalid in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
        let mut candidate = valid.clone();
        setter(&mut candidate, invalid);
        assert!(encode_usercmd_batch(&candidate, &mut scratch).is_err());
        let corrupt = corrupt_unique_float(&valid_bytes, SENTINEL, invalid);
        assert!(decode_usercmd_batch(&corrupt).is_err());
    }
}

fn replace_scalar(field: &mut f32, index: &mut usize, value: f32) -> bool {
    if *index == 0 {
        *field = value;
        true
    } else {
        *index -= 1;
        false
    }
}
fn replace_vec(field: &mut Vec3, index: &mut usize, value: f32) -> bool {
    replace_scalar(&mut field.x, index, value)
        || replace_scalar(&mut field.y, index, value)
        || replace_scalar(&mut field.z, index, value)
}
fn replace_sound_position(position: &mut SoundPosition, index: &mut usize, value: f32) -> bool {
    match position {
        SoundPosition::Local => false,
        SoundPosition::World {
            origin,
            attenuation,
        } => replace_vec(origin, index, value) || replace_scalar(attenuation, index, value),
    }
}
fn replace_event_float(event: &mut NetGameEvent, index: usize, value: f32) {
    let mut index = index;
    let found = match event {
        NetGameEvent::Weapon(WeaponEvent::Fired {
            origin, direction, ..
        }) => replace_vec(origin, &mut index, value) || replace_vec(direction, &mut index, value),
        NetGameEvent::Weapon(WeaponEvent::Tracer { from, to, .. }) => {
            replace_vec(from, &mut index, value) || replace_vec(to, &mut index, value)
        }
        NetGameEvent::Weapon(WeaponEvent::Projectile {
            origin, velocity, ..
        }) => replace_vec(origin, &mut index, value) || replace_vec(velocity, &mut index, value),
        NetGameEvent::Weapon(WeaponEvent::Impact { origin, normal, .. }) => {
            replace_vec(origin, &mut index, value) || replace_vec(normal, &mut index, value)
        }
        NetGameEvent::Trigger(TriggerEvent::JumpPad {
            origin, velocity, ..
        }) => replace_vec(origin, &mut index, value) || replace_vec(velocity, &mut index, value),
        NetGameEvent::Trigger(TriggerEvent::Teleport {
            origin,
            destination,
            velocity,
            ..
        }) => {
            replace_vec(origin, &mut index, value)
                || replace_vec(&mut destination.origin, &mut index, value)
                || replace_vec(&mut destination.angles, &mut index, value)
                || replace_vec(velocity, &mut index, value)
        }
        NetGameEvent::Pmove { origin, .. } => replace_vec(origin, &mut index, value),
        NetGameEvent::VictimDamage { applied_damage, .. }
        | NetGameEvent::HitConfirm { applied_damage, .. } => {
            replace_scalar(applied_damage, &mut index, value)
        }
        NetGameEvent::Pickup { origin, .. } | NetGameEvent::Explosion { origin } => {
            replace_vec(origin, &mut index, value)
        }
        NetGameEvent::Sound(SoundEvent::Play {
            position, volume, ..
        })
        | NetGameEvent::Sound(SoundEvent::LoopStart {
            position, volume, ..
        }) => {
            replace_sound_position(position, &mut index, value)
                || replace_scalar(volume, &mut index, value)
        }
        _ => false,
    };
    assert!(found, "event float field index is out of range");
}
fn assert_event_float_rejected(event: NetGameEvent, float_count: usize) {
    const SENTINEL: f32 = 12_345.25;
    for index in 0..float_count {
        let mut message = S2CReliable::Events {
            server_tick: 1_201,
            events: vec![event.clone()],
        };
        let S2CReliable::Events { events, .. } = &mut message else {
            unreachable!()
        };
        replace_event_float(&mut events[0], index, SENTINEL);
        let mut scratch = vec![0_u8; MAX_RELIABLE_MESSAGE];
        let len = encode_s2c(&message, &mut scratch).unwrap();
        let valid_bytes = scratch[..len].to_vec();
        for invalid in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
            let mut candidate = message.clone();
            let S2CReliable::Events { events, .. } = &mut candidate else {
                unreachable!()
            };
            replace_event_float(&mut events[0], index, invalid);
            assert!(encode_s2c(&candidate, &mut scratch).is_err());
            let corrupt = corrupt_unique_float(&valid_bytes, SENTINEL, invalid);
            assert!(decode_s2c(&corrupt).is_err());
        }
    }
}

#[test]
fn every_snapshot_and_usercmd_float_rejects_all_nonfinite_classes_both_ways() {
    let fixture = populated_float_snapshot();
    let snapshot_setters: Vec<fn(&mut SnapshotPacket, f32)> = vec![
        |p, v| p.local_player.pmove.origin.x = v,
        |p, v| p.local_player.pmove.origin.y = v,
        |p, v| p.local_player.pmove.origin.z = v,
        |p, v| p.local_player.pmove.velocity.x = v,
        |p, v| p.local_player.pmove.velocity.y = v,
        |p, v| p.local_player.pmove.velocity.z = v,
        |p, v| p.local_player.pmove.view_angles.x = v,
        |p, v| p.local_player.pmove.view_angles.y = v,
        |p, v| p.local_player.pmove.view_angles.z = v,
        |p, v| p.local_player.pmove.view_height = v,
        |p, v| p.local_player.pmove.mins.x = v,
        |p, v| p.local_player.pmove.mins.y = v,
        |p, v| p.local_player.pmove.mins.z = v,
        |p, v| p.local_player.pmove.maxs.x = v,
        |p, v| p.local_player.pmove.maxs.y = v,
        |p, v| p.local_player.pmove.maxs.z = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().origin.x = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().origin.y = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().origin.z = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().velocity.x = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().velocity.y = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().velocity.z = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().yaw = v,
        |p, v| p.roster_upserts[0].pose.as_mut().unwrap().pitch = v,
        |p, v| p.movers[0].origin.x = v,
        |p, v| p.movers[0].origin.y = v,
        |p, v| p.movers[0].origin.z = v,
        |p, v| p.movers[0].angles.x = v,
        |p, v| p.movers[0].angles.y = v,
        |p, v| p.movers[0].angles.z = v,
        |p, v| p.projectiles_upserted[0].origin.x = v,
        |p, v| p.projectiles_upserted[0].origin.y = v,
        |p, v| p.projectiles_upserted[0].origin.z = v,
        |p, v| p.projectiles_upserted[0].velocity.x = v,
        |p, v| p.projectiles_upserted[0].velocity.y = v,
        |p, v| p.projectiles_upserted[0].velocity.z = v,
        |p, v| p.dynamic_models_upserted[0].origin.x = v,
        |p, v| p.dynamic_models_upserted[0].origin.y = v,
        |p, v| p.dynamic_models_upserted[0].origin.z = v,
        |p, v| p.dynamic_models_upserted[0].yaw_degrees = v,
        |p, v| {
            if let Some(GametypeHudWire::Bomb(hud)) = &mut p.gametype_hud {
                hud.bomb_origin.as_mut().unwrap().x = v
            }
        },
        |p, v| {
            if let Some(GametypeHudWire::Bomb(hud)) = &mut p.gametype_hud {
                hud.bomb_origin.as_mut().unwrap().y = v
            }
        },
        |p, v| {
            if let Some(GametypeHudWire::Bomb(hud)) = &mut p.gametype_hud {
                hud.bomb_origin.as_mut().unwrap().z = v
            }
        },
        |p, v| {
            if let Some(GametypeHudWire::Bomb(hud)) = &mut p.gametype_hud {
                hud.progress = v
            }
        },
    ];
    for setter in snapshot_setters {
        assert_snapshot_float_rejected(&fixture, setter);
    }

    let usercmd = UserCmdBatch {
        cmds: vec![UserCmd {
            cmd_seq: 1,
            client_tick: 2,
            walk: WalkCommand {
                forward: 0.125,
                right: -0.25,
                up: 0.5,
                special: false,
                zoom: false,
                view_angles: ViewAngles {
                    pitch: 1.0,
                    yaw: 2.0,
                    roll: 3.0,
                },
            },
            weapon: PlayerInput {
                fire: false,
                select: None,
                cycle: 0,
            },
        }],
    };
    let usercmd_setters: [fn(&mut UserCmdBatch, f32); 6] = [
        |b, v| b.cmds[0].walk.forward = v,
        |b, v| b.cmds[0].walk.right = v,
        |b, v| b.cmds[0].walk.up = v,
        |b, v| b.cmds[0].walk.view_angles.pitch = v,
        |b, v| b.cmds[0].walk.view_angles.yaw = v,
        |b, v| b.cmds[0].walk.view_angles.roll = v,
    ];
    for setter in usercmd_setters {
        assert_usercmd_float_rejected(&usercmd, setter);
    }
}

#[test]
fn every_reliable_weapon_trigger_pickup_sound_and_explosion_float_is_strict() {
    let cases = vec![
        (
            NetGameEvent::Weapon(WeaponEvent::Fired {
                player: 1,
                weapon: WeaponId::Gunblade,
                origin: Vec3::new(1.0, 2.0, 3.0),
                direction: Vec3::new(4.0, 5.0, 6.0),
            }),
            6,
        ),
        (
            NetGameEvent::Weapon(WeaponEvent::Tracer {
                player: 1,
                weapon: WeaponId::Lasergun,
                from: Vec3::new(1.0, 2.0, 3.0),
                to: Vec3::new(4.0, 5.0, 6.0),
            }),
            6,
        ),
        (
            NetGameEvent::Weapon(WeaponEvent::Projectile {
                id: 2,
                weapon: WeaponId::RocketLauncher,
                origin: Vec3::new(1.0, 2.0, 3.0),
                velocity: Vec3::new(4.0, 5.0, 6.0),
            }),
            6,
        ),
        (
            NetGameEvent::Weapon(WeaponEvent::Impact {
                weapon: WeaponId::Riotgun,
                origin: Vec3::new(1.0, 2.0, 3.0),
                normal: Vec3::new(4.0, 5.0, 6.0),
                victim: Some(1),
            }),
            6,
        ),
        (
            NetGameEvent::Trigger(TriggerEvent::JumpPad {
                entity: 1,
                actor: None,
                origin: Vec3::ZERO,
                velocity: Vec3::new(1.0, 2.0, 3.0),
            }),
            6,
        ),
        (
            NetGameEvent::Trigger(TriggerEvent::Teleport {
                entity: 1,
                actor: Some(2),
                origin: Vec3::ZERO,
                destination: Destination {
                    origin: Vec3::new(1.0, 2.0, 3.0),
                    angles: Vec3::new(4.0, 5.0, 6.0),
                },
                velocity: Vec3::new(7.0, 8.0, 9.0),
            }),
            12,
        ),
        (
            NetGameEvent::Pickup {
                event: PickupEvent::PickedUp {
                    pickup: 1,
                    item: ItemId(0),
                    player: 2,
                },
                origin: Vec3::new(1.0, 2.0, 3.0),
            },
            3,
        ),
        (
            NetGameEvent::Sound(SoundEvent::Play {
                sound: SoundName::Path("sound/test".into()),
                position: SoundPosition::World {
                    origin: Vec3::new(1.0, 2.0, 3.0),
                    attenuation: 4.0,
                },
                volume: 5.0,
                channel: SoundChannel::Auto,
            }),
            5,
        ),
        (
            NetGameEvent::Sound(SoundEvent::LoopStart {
                key: 1,
                sound: SoundName::Path("sound/loop".into()),
                position: SoundPosition::World {
                    origin: Vec3::new(1.0, 2.0, 3.0),
                    attenuation: 4.0,
                },
                volume: 5.0,
            }),
            5,
        ),
        (
            NetGameEvent::Explosion {
                origin: Vec3::new(1.0, 2.0, 3.0),
            },
            3,
        ),
        (
            NetGameEvent::attributed_pmove(
                slot(1),
                PredictedEvent {
                    event: PmEvent::Jump,
                    parameter: 0,
                },
                Vec3::new(1.0, 2.0, 3.0),
            ),
            3,
        ),
        (
            NetGameEvent::VictimDamage {
                victim: slot(2),
                applied_damage: 8.5,
            },
            1,
        ),
        (
            NetGameEvent::HitConfirm {
                attacker: slot(1),
                victim: slot(2),
                applied_damage: 8.5,
            },
            1,
        ),
    ];
    for (event, count) in cases {
        assert_event_float_rejected(event, count);
    }
}
#[test]
fn nominal_two_hop_transport_measures_exact_200ms_round_trip() {
    let token_value = token(0x4444);
    let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token_value, MonoTime::ZERO);
    let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token_value, MonoTime::ZERO);
    let mut scratch = [0_u8; MAX_DATAGRAM];
    let packet = local_snapshot(1_300, None);
    let len = server
        .poll_transmit(
            mt(0),
            packet.server_tick,
            Some(&UnreliableBody::Snapshot(packet)),
            &mut scratch,
        )
        .unwrap()
        .unwrap();
    assert_eq!(
        len,
        HEADER_LEN + 11 + encode_snapshot_len(&local_snapshot(1_300, None))
    );
    let server_to_client_ready = 100_u128;
    assert_eq!(server_to_client_ready, 100);
    client
        .handle_datagram(mt(server_to_client_ready), &scratch[..len])
        .unwrap();

    let ack_len = client
        .poll_transmit(mt(100), 0, None, &mut scratch)
        .unwrap()
        .unwrap();
    let client_to_server_ready = 100_u128 + 100;
    assert_eq!(client_to_server_ready, 200);
    server
        .handle_datagram(mt(client_to_server_ready), &scratch[..ack_len])
        .unwrap();
    assert_eq!(server.stats().rtt_ms, 200.0);
}
