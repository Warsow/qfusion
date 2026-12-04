use std::collections::VecDeque;

use crate::codec::{PacketHeader, PacketKind, WireWriter, encode_header};
use crate::messages::{
    SnapshotDatagrams, SnapshotFragment, SnapshotPacket, decode_snapshot, encode_snapshot,
};
use crate::types::{
    BoundedDatagram, MAX_DATAGRAM, MAX_FRAGMENT_DATA, MAX_PAYLOAD, MAX_SNAPSHOT_FRAGMENTS,
    ProtocolError, sequence_is_newer,
};

#[derive(Clone)]
struct PartialTick {
    tick: u32,
    count: u8,
    fragments: Vec<Option<Vec<u8>>>,
    bytes: usize,
}

/// Bounded reassembler for fragments belonging to one caller-bound session.
/// Call `reset` whenever the session token or map/spawn generation changes.
#[derive(Clone)]
pub struct SnapshotFragmentAssembler {
    active: Vec<PartialTick>,
    completed: VecDeque<u32>,
    newest_tick: Option<u32>,
}
impl Default for SnapshotFragmentAssembler {
    fn default() -> Self {
        Self::new()
    }
}
impl SnapshotFragmentAssembler {
    pub fn new() -> Self {
        Self {
            active: Vec::new(),
            completed: VecDeque::new(),
            newest_tick: None,
        }
    }
    pub fn reset(&mut self) {
        self.active.clear();
        self.completed.clear();
        self.newest_tick = None;
    }
    pub fn push(
        &mut self,
        fragment: SnapshotFragment,
    ) -> Result<Option<SnapshotPacket>, ProtocolError> {
        fragment.validate()?;
        let mut staged = self.clone();
        let result = staged.push_inner(fragment)?;
        *self = staged;
        Ok(result)
    }
    fn push_inner(
        &mut self,
        fragment: SnapshotFragment,
    ) -> Result<Option<SnapshotPacket>, ProtocolError> {
        fragment.validate()?;
        if self.completed.contains(&fragment.server_tick) {
            return Ok(None);
        }
        let active_tick = self
            .active
            .iter()
            .any(|entry| entry.tick == fragment.server_tick);
        if let Some(newest) = self.newest_tick {
            if fragment.server_tick != newest
                && !sequence_is_newer(fragment.server_tick, newest)
                && !active_tick
            {
                return Err(ProtocolError::InvalidField("snapshot_fragment.stale_tick"));
            }
            if sequence_is_newer(fragment.server_tick, newest) {
                self.newest_tick = Some(fragment.server_tick);
            }
        } else {
            self.newest_tick = Some(fragment.server_tick);
        }
        let mut position = self
            .active
            .iter()
            .position(|p| p.tick == fragment.server_tick);
        if position.is_none() {
            if self.active.len() == 4 {
                let mut oldest = 0;
                for i in 1..self.active.len() {
                    if sequence_is_newer(self.active[oldest].tick, self.active[i].tick) {
                        oldest = i;
                    }
                }
                self.active.remove(oldest);
            }
            self.active.push(PartialTick {
                tick: fragment.server_tick,
                count: fragment.fragment_count,
                fragments: vec![None; usize::from(fragment.fragment_count)],
                bytes: 0,
            });
            position = Some(self.active.len() - 1);
        }
        let index = position.expect("position assigned");
        let state = &mut self.active[index];
        if state.count != fragment.fragment_count {
            return Err(ProtocolError::InvalidField(
                "snapshot_fragment.count_conflict",
            ));
        }
        let slot = &mut state.fragments[usize::from(fragment.fragment_index)];
        if let Some(old) = slot {
            if old != &fragment.data {
                return Err(ProtocolError::InvalidField("snapshot_fragment.conflict"));
            }
            return Ok(None);
        }
        let next = state
            .bytes
            .checked_add(fragment.data.len())
            .ok_or(ProtocolError::InvalidField("snapshot_fragment.bytes"))?;
        if next > usize::from(MAX_SNAPSHOT_FRAGMENTS) * MAX_FRAGMENT_DATA {
            return Err(ProtocolError::InvalidField("snapshot_fragment.bytes"));
        }
        state.bytes = next;
        *slot = Some(fragment.data);
        if state.fragments.iter().any(Option::is_none) {
            return Ok(None);
        }
        let state = &self.active[index];
        let mut bytes = Vec::with_capacity(state.bytes);
        for part in &state.fragments {
            bytes.extend_from_slice(part.as_ref().expect("complete checked"));
        }
        let tick = state.tick;
        let packet = decode_snapshot(&bytes)?;
        if packet.server_tick != tick {
            return Err(ProtocolError::InvalidField(
                "snapshot_fragment.tick_mismatch",
            ));
        }
        self.active.remove(index);
        self.completed.push_back(tick);
        while self.completed.len() > 32 {
            self.completed.pop_front();
        }
        Ok(Some(packet))
    }
}

/// Encode a snapshot as one or more complete, bounded session datagrams.
/// The caller must reserve/register the returned sequence range with its endpoint
/// before emitting the datagrams so packet statistics and ACK tracking stay aligned.
pub fn encode_snapshot_or_fragments(
    mut header: PacketHeader,
    packet_ack_valid: bool,
    snapshot: &SnapshotPacket,
) -> Result<SnapshotDatagrams, ProtocolError> {
    if header.kind != PacketKind::Session || header.session_token == 0 {
        return Err(ProtocolError::InvalidField("snapshot_datagram.header"));
    }
    if !packet_ack_valid && (header.ack != 0 || header.ack_bits != 0) {
        return Err(ProtocolError::InvalidField("snapshot_datagram.ack"));
    }
    let mut serialized = vec![0_u8; crate::types::MAX_RELIABLE_MESSAGE];
    let len = encode_snapshot(snapshot, &mut serialized)?;
    serialized.truncate(len);
    let count = if len <= 1161 {
        1
    } else {
        len.div_ceil(MAX_FRAGMENT_DATA)
    };
    if count > usize::from(MAX_SNAPSHOT_FRAGMENTS) {
        return Err(ProtocolError::TooManyFragments(
            u8::try_from(count).unwrap_or(u8::MAX),
        ));
    }
    let mut datagrams = Vec::with_capacity(count);
    let first_sequence = header.sequence;
    for i in 0..count {
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let payload = &mut bytes[crate::types::HEADER_LEN..];
        let mut w = WireWriter::new(payload);
        w.write_u8(u8::from(packet_ack_valid) | crate::SESSION_FLAG_FROM_SERVER)?;
        w.write_u32(0)?;
        w.write_u32(0)?;
        w.write_u8(0)?;
        if count == 1 {
            w.write_u8(2)?;
            w.write_bytes(&serialized)?;
        } else {
            let start = i * MAX_FRAGMENT_DATA;
            let end = serialized.len().min(start + MAX_FRAGMENT_DATA);
            let part = &serialized[start..end];
            w.write_u8(3)?;
            w.write_u32(snapshot.server_tick)?;
            w.write_u8(i as u8)?;
            w.write_u8(count as u8)?;
            w.write_u16(
                u16::try_from(part.len())
                    .map_err(|_| ProtocolError::InvalidField("snapshot_fragment.length"))?,
            )?;
            w.write_bytes(part)?;
        }
        let payload_len = w.position();
        if payload_len > MAX_PAYLOAD {
            return Err(ProtocolError::OversizeDatagram(
                payload_len + crate::types::HEADER_LEN,
            ));
        }
        header.payload_len = payload_len as u16;
        header.sequence = first_sequence.wrapping_add(i as u32);
        header.tick = snapshot.server_tick;
        encode_header(&header, &mut bytes)?;
        datagrams.push(BoundedDatagram::from_slice(
            &bytes[..crate::types::HEADER_LEN + payload_len],
        )?);
    }
    SnapshotDatagrams::try_new(datagrams)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::driver::{SessionEndpoint, UnreliableBody};
    use crate::messages::{C2SReliable, S2CReliable};
    use crate::types::{MonoTime, SessionToken};
    #[test]
    fn metadata_validation_precedes_storage_and_reset_clears_state() {
        let mut assembler = SnapshotFragmentAssembler::new();
        let bad = SnapshotFragment {
            server_tick: 1,
            fragment_index: 2,
            fragment_count: 2,
            data: vec![1],
        };
        assert!(assembler.push(bad).is_err());
        assembler.reset();
        assert_eq!(assembler.active.len(), 0);
    }
    fn snapshot(model_count: usize) -> SnapshotPacket {
        use crate::messages::{
            DynamicModelSnap, EntityVisibilityWire, InventoryWire, LocalPlayerSnap,
        };
        use crate::types::SpawnCount;
        use qf_math::Vec3;
        use qf_sim::combat::Team;
        use qf_sim::movement::pmove::PmoveState;
        let models = (0..model_count)
            .map(|id| DynamicModelSnap {
                id: id as u32,
                origin: Vec3::new(id as f32, 1.0, 2.0),
                yaw_degrees: 30.0,
                model_path: format!("models/{}.md3", "x".repeat(120)),
                skin: None,
            })
            .collect();
        SnapshotPacket {
            spawn_count: SpawnCount(std::num::NonZeroU32::new(1).unwrap()),
            server_tick: 42,
            base_tick: None,
            acked_cmd_seq: 9,
            local_player: LocalPlayerSnap {
                pmove: PmoveState::new(Vec3::new(0.0, 0.0, 0.0)),
                noclip: false,
                alive: true,
                team: Team::Alpha,
                health: 100,
                armor: 0,
                can_shoot: true,
                movement_locked: false,
                is_ready: false,
                can_ready: true,
                teleport_seq: 0,
                inventory: InventoryWire::Absent,
            },
            roster_upserts: Vec::new(),
            roster_removed: Vec::new(),
            movers: Vec::new(),
            movers_removed: Vec::new(),
            projectiles_upserted: Vec::new(),
            projectiles_removed: Vec::new(),
            entity_visibility: EntityVisibilityWire::FullBitset {
                lump_count: 0,
                bits: Vec::new(),
            },
            dynamic_models_upserted: models,
            dynamic_models_removed: Vec::new(),
            gametype_hud: None,
        }
    }
    #[test]
    fn fragments_round_trip_out_of_order_and_keep_unique_tick_boundaries() {
        use crate::codec::{WireReader, decode_header};
        let packet = snapshot(28);
        let header = PacketHeader {
            kind: PacketKind::Session,
            payload_len: 0,
            sequence: u32::MAX - 1,
            ack: 0,
            ack_bits: 0,
            session_token: 7,
            tick: 0,
        };
        let datagrams = encode_snapshot_or_fragments(header, false, &packet).unwrap();
        assert_eq!(datagrams.datagrams.len(), 4);
        let mut assembler = SnapshotFragmentAssembler::new();
        let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(
            SessionToken(std::num::NonZeroU32::new(7).unwrap()),
            MonoTime::ZERO,
        );
        for datagram in datagrams.datagrams.iter().rev() {
            let bytes = datagram.as_slice();
            let header = decode_header(bytes).unwrap();
            let mut reader = WireReader::new(&bytes[crate::types::HEADER_LEN..]);
            assert_eq!(
                reader.read_u8().unwrap() & crate::SESSION_FLAG_FROM_SERVER,
                crate::SESSION_FLAG_FROM_SERVER
            );
            assert_eq!(reader.read_u32().unwrap(), 0);
            assert_eq!(reader.read_u32().unwrap(), 0);
            assert_eq!(reader.read_u8().unwrap(), 0);
            assert_eq!(reader.read_u8().unwrap(), 3);
            let server_tick = reader.read_u32().unwrap();
            let fragment_index = reader.read_u8().unwrap();
            let fragment_count = reader.read_u8().unwrap();
            let len = usize::from(reader.read_u16().unwrap());
            let data = reader.read_bytes(len).unwrap().to_vec();
            reader.finish().unwrap();
            assert_eq!(header.tick, packet.server_tick);
            let endpoint_events = client.handle_datagram(MonoTime::ZERO, bytes).unwrap();
            match endpoint_events.unreliable {
                Some(UnreliableBody::Snapshot(reassembled)) if fragment_index == 0 => {
                    assert_eq!(reassembled, packet);
                }
                Some(UnreliableBody::SnapshotFragment(_)) if fragment_index != 0 => {}
                other => panic!("unexpected helper datagram result: {other:?}"),
            }
            let result = assembler
                .push(SnapshotFragment {
                    server_tick,
                    fragment_index,
                    fragment_count,
                    data,
                })
                .unwrap();
            if fragment_index == 0 {
                assert_eq!(result, Some(packet.clone()));
            } else {
                assert!(result.is_none());
            }
        }
        assert!(
            assembler
                .push(SnapshotFragment {
                    server_tick: 42,
                    fragment_index: 0,
                    fragment_count: 4,
                    data: vec![0; MAX_FRAGMENT_DATA]
                })
                .unwrap()
                .is_none()
        );
        assembler.reset();
    }
    #[test]
    fn snapshots_over_four_fragments_are_rejected_without_truncation() {
        let packet = snapshot(40);
        let header = PacketHeader {
            kind: PacketKind::Session,
            payload_len: 0,
            sequence: 10,
            ack: 0,
            ack_bits: 0,
            session_token: 7,
            tick: 42,
        };
        assert!(matches!(
            encode_snapshot_or_fragments(header, false, &packet),
            Err(ProtocolError::TooManyFragments(_))
        ));
    }
    #[test]
    fn tick_wrap_preserves_active_previous_generation_and_rejects_stale_ticks() {
        let mut assembler = SnapshotFragmentAssembler::new();
        for tick in [u32::MAX, 0] {
            let fragment = SnapshotFragment {
                server_tick: tick,
                fragment_index: 0,
                fragment_count: 2,
                data: vec![tick as u8; MAX_FRAGMENT_DATA],
            };
            assert!(assembler.push(fragment).unwrap().is_none());
        }
        assert_eq!(assembler.newest_tick, Some(0));
        assert_eq!(assembler.active.len(), 2);
        let stale = SnapshotFragment {
            server_tick: u32::MAX - 1,
            fragment_index: 0,
            fragment_count: 2,
            data: vec![0; MAX_FRAGMENT_DATA],
        };
        assert!(assembler.push(stale).is_err());
    }
    #[test]
    fn invalid_complete_snapshot_does_not_commit_its_last_fragment() {
        let mut assembler = SnapshotFragmentAssembler::new();
        let first = SnapshotFragment {
            server_tick: 10,
            fragment_index: 0,
            fragment_count: 2,
            data: vec![0; MAX_FRAGMENT_DATA],
        };
        let last = SnapshotFragment {
            server_tick: 10,
            fragment_index: 1,
            fragment_count: 2,
            data: vec![0],
        };
        assert!(assembler.push(first).unwrap().is_none());
        assert!(assembler.push(last).is_err());
        assert_eq!(assembler.active[0].bytes, MAX_FRAGMENT_DATA);
        assert!(assembler.active[0].fragments[1].is_none());
    }
}
