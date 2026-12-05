use std::collections::VecDeque;
use std::time::Duration;

use crate::codec::{
    PacketHeader, PacketKind, WireReader, WireWriter, decode_header, encode_header,
};
use crate::driver::fragments::SnapshotFragmentAssembler;
use crate::driver::reliable::{
    ReliableChannel, ReliableChunk, ReliableDirectionPair, ReliableWire,
};
use crate::messages::{
    SnapshotFragment, SnapshotPacket, UserCmdBatch, decode_snapshot, decode_usercmd_batch,
    encode_snapshot, encode_usercmd_batch,
};
use crate::types::{
    HEADER_LEN, MAX_DATAGRAM, MAX_PAYLOAD, MAX_RELIABLE_CHUNK_DATA, MonoTime, ProtocolError,
    ReliableAdmission, ReliableClass, SessionToken, update_ack_window,
};

const SESSION_OVERHEAD: usize = 11;
const SESSION_FLAGS_RESERVED_MASK: u8 = 0xF8;
const ENTRY_OVERHEAD: usize = 18;
const KEEPALIVE: Duration = Duration::from_secs(1);
const IDLE_TIMEOUT: Duration = Duration::from_secs(10);

#[derive(Clone, Debug)]
#[allow(clippy::large_enum_variant)]
pub enum UnreliableBody {
    UserCmdBatch(UserCmdBatch),
    Snapshot(SnapshotPacket),
    SnapshotFragment(SnapshotFragment),
}
#[derive(Debug)]
pub struct DriverEvents<In> {
    pub reliable: Vec<In>,
    pub unreliable: Option<UnreliableBody>,
    pub timed_out: bool,
}
impl<In> Default for DriverEvents<In> {
    fn default() -> Self {
        Self {
            reliable: Vec::new(),
            unreliable: None,
            timed_out: false,
        }
    }
}
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct NetStats {
    pub rtt_ms: f32,
    pub jitter_ms: f32,
    pub packet_loss_pct: f32,
    pub tx_bytes_per_sec: u32,
    pub rx_bytes_per_sec: u32,
    pub tx_packets: u64,
    pub rx_packets: u64,
}
struct SentPacket {
    sequence: u32,
    at: MonoTime,
    acked: bool,
    lost: bool,
}

/// Sans-I/O reliable and unreliable session endpoint bound to one token and peer.
pub struct SessionEndpoint<Out: ReliableWire, In: ReliableWire> {
    token: SessionToken,
    channel: ReliableChannel<Out, In>,
    next_sequence: u32,
    recv_packet_ack: Option<u32>,
    recv_packet_bits: u32,
    last_now: MonoTime,
    last_receive: MonoTime,
    last_transmit: MonoTime,
    ack_dirty: bool,
    body_streak: u8,
    snapshot_reservations: VecDeque<u32>,
    history: VecDeque<SentPacket>,
    tx_bytes: VecDeque<(MonoTime, usize)>,
    rx_bytes: VecDeque<(MonoTime, usize)>,
    stats: NetStats,
    sent_total: u64,
    lost_total: u64,
    last_rtt_sample: Option<f32>,
    fragments: SnapshotFragmentAssembler,
    _types: std::marker::PhantomData<(Out, In)>,
}
impl<Out: ReliableDirectionPair<In>, In: ReliableWire> SessionEndpoint<Out, In> {
    const EXPECTS_FROM_SERVER: bool = Out::IS_CLIENT_OUTBOUND;

    pub fn new(token: SessionToken, now: MonoTime) -> Self {
        let mut channel = ReliableChannel::new();
        channel
            .set_now(now)
            .expect("endpoint starts with a valid clock");
        Self {
            token,
            channel,
            next_sequence: 0,
            recv_packet_ack: None,
            recv_packet_bits: 0,
            last_now: now,
            last_receive: now,
            last_transmit: now,
            ack_dirty: false,
            body_streak: 0,
            snapshot_reservations: VecDeque::new(),
            history: VecDeque::with_capacity(256),
            tx_bytes: VecDeque::new(),
            rx_bytes: VecDeque::new(),
            stats: NetStats::default(),
            sent_total: 0,
            lost_total: 0,
            last_rtt_sample: None,
            fragments: SnapshotFragmentAssembler::new(),
            _types: std::marker::PhantomData,
        }
    }
    pub fn queue_reliable(&mut self, message: &Out) -> Result<(), ProtocolError> {
        self.channel.queue(message)
    }

    /// Attempts bounded admission with reserved capacity for critical reliable messages.
    /// Backpressure means the message was not queued and must be retained, retried, aggregated,
    /// or explicitly discarded by the caller according to its class.
    pub fn queue_reliable_with_class(
        &mut self,
        message: &Out,
        class: ReliableClass,
    ) -> Result<ReliableAdmission, ProtocolError> {
        self.channel.queue_with_class(message, class)
    }

    /// Convenience path for explicitly coalescible presentation-only messages.
    pub fn queue_cosmetic_reliable(
        &mut self,
        message: &Out,
    ) -> Result<ReliableAdmission, ProtocolError> {
        self.channel.queue_cosmetic(message)
    }
    pub fn handle_datagram(
        &mut self,
        now: MonoTime,
        bytes: &[u8],
    ) -> Result<DriverEvents<In>, ProtocolError> {
        let header = decode_header(bytes)?;
        if header.kind != PacketKind::Session || header.session_token != self.token.get() {
            return Err(ProtocolError::InvalidField("session.token_or_kind"));
        }
        let mut reader = WireReader::new(&bytes[HEADER_LEN..]);
        let flags = reader.read_u8()?;
        if flags & SESSION_FLAGS_RESERVED_MASK != 0 {
            return Err(ProtocolError::InvalidField("session_flags"));
        }
        if (flags & crate::SESSION_FLAG_FROM_SERVER != 0) != Self::EXPECTS_FROM_SERVER {
            return Err(ProtocolError::InvalidField("session_direction"));
        }
        self.check_time(now)?;
        let reliable_ack = reader.read_u32()?;
        let reliable_ack_bits = reader.read_u32()?;
        let count = usize::from(reader.read_u8()?);
        if count > 32 {
            return Err(ProtocolError::InvalidField("session.reliable_count"));
        }
        if flags & 2 == 0 && (reliable_ack != 0 || reliable_ack_bits != 0) {
            return Err(ProtocolError::InvalidField("session.reliable_ack"));
        }
        if flags & 1 == 0 && (header.ack != 0 || header.ack_bits != 0) {
            return Err(ProtocolError::InvalidField("session.packet_ack"));
        }
        let mut chunks = Vec::with_capacity(count);
        for _ in 0..count {
            let sequence = reader.read_u32()?;
            let message_id = reader.read_u32()?;
            let chunk_index = reader.read_u16()?;
            let chunk_count = reader.read_u16()?;
            let total_len = reader.read_u32()?;
            let chunk_len = usize::from(reader.read_u16()?);
            if chunk_len > MAX_RELIABLE_CHUNK_DATA {
                return Err(ProtocolError::InvalidField("session.chunk_length"));
            }
            chunks.push(ReliableChunk {
                sequence,
                message_id,
                chunk_index,
                chunk_count,
                total_len,
                bytes: reader.read_bytes(chunk_len)?.to_vec(),
            });
        }
        let tag = reader.read_u8()?;
        let body_len = reader.remaining();
        let body_bytes = reader.read_bytes(body_len)?;
        let mut body_reader = WireReader::new(body_bytes);
        let body = match tag {
            0 if body_bytes.is_empty() => None,
            0 => return Err(ProtocolError::InvalidField("session.body_tag")),
            1 => Some(UnreliableBody::UserCmdBatch(decode_usercmd_batch(
                body_bytes,
            )?)),
            2 => {
                let packet = decode_snapshot(body_bytes)?;
                if packet.server_tick != header.tick {
                    return Err(ProtocolError::InvalidField("session.snapshot_tick"));
                }
                Some(UnreliableBody::Snapshot(packet))
            }
            3 => {
                let server_tick = body_reader.read_u32()?;
                let fragment_index = body_reader.read_u8()?;
                let fragment_count = body_reader.read_u8()?;
                let data_len = usize::from(body_reader.read_u16()?);
                if data_len != body_reader.remaining() {
                    return Err(ProtocolError::InvalidField("session.fragment_length"));
                }
                let fragment = SnapshotFragment {
                    server_tick,
                    fragment_index,
                    fragment_count,
                    data: body_reader.read_bytes(data_len)?.to_vec(),
                };
                body_reader.finish()?;
                fragment.validate()?;
                if server_tick != header.tick {
                    return Err(ProtocolError::InvalidField("session.fragment_tick"));
                }
                Some(UnreliableBody::SnapshotFragment(fragment))
            }
            _ => return Err(ProtocolError::InvalidField("session.body_tag")),
        };
        match (self.role(), body.as_ref()) {
            (_, None) => {}
            (false, Some(UnreliableBody::UserCmdBatch(_))) => {}
            (true, Some(UnreliableBody::Snapshot(_) | UnreliableBody::SnapshotFragment(_))) => {}
            _ => return Err(ProtocolError::InvalidField("session.body_direction")),
        }
        reader.finish()?;
        if now.saturating_sub(self.last_receive) >= IDLE_TIMEOUT {
            return Ok(DriverEvents {
                timed_out: true,
                ..DriverEvents::default()
            });
        }
        self.channel.validate_chunks(&chunks)?;
        let duplicate = self.classify_packet(header.sequence)?;
        let carries_data = count != 0 || body.is_some();
        if duplicate {
            if carries_data {
                self.ack_dirty = true;
            }
            self.last_now = now;
            return Ok(DriverEvents::default());
        }
        let mut next_fragments = self.fragments.clone();
        let assembled = match body.as_ref() {
            Some(UnreliableBody::SnapshotFragment(fragment)) => {
                next_fragments.push(fragment.clone())?
            }
            _ => None,
        };
        if flags & 2 != 0 {
            self.channel.validate_ack(reliable_ack, reliable_ack_bits)?;
        }
        self.channel.receive_chunks(&chunks)?;
        if flags & 2 != 0 {
            self.channel.apply_ack(reliable_ack, reliable_ack_bits)?;
        }
        if flags & 1 != 0 {
            self.apply_packet_ack(header.ack, header.ack_bits, now);
        }
        update_ack_window(
            header.sequence,
            &mut self.recv_packet_ack,
            &mut self.recv_packet_bits,
        );
        self.channel.set_now(now)?;
        self.fragments = next_fragments;
        self.ack_dirty |= carries_data;
        self.last_receive = now;
        push_byte_sample(&mut self.rx_bytes, now, bytes.len());
        self.stats.rx_packets = self.stats.rx_packets.saturating_add(1);
        self.refresh_stats(now);
        let mut events = DriverEvents {
            unreliable: body,
            ..DriverEvents::default()
        };
        while let Some(message) = self.channel.pop_received() {
            events.reliable.push(message);
        }
        if let Some(snapshot) = assembled {
            events.unreliable = Some(UnreliableBody::Snapshot(snapshot));
        }
        self.last_now = now;
        Ok(events)
    }
    /// Transmit one datagram. If a body has consumed the fair body quota while
    /// reliable data remains, `BufferFull` means the caller must retry without
    /// that body; the body was not consumed or claimed as transmitted.
    pub fn poll_transmit(
        &mut self,
        now: MonoTime,
        tick: u32,
        body: Option<&UnreliableBody>,
        scratch: &mut [u8; MAX_DATAGRAM],
    ) -> Result<Option<usize>, ProtocolError> {
        self.check_time(now)?;
        if !self.snapshot_reservations.is_empty() {
            return Err(ProtocolError::InvalidField("snapshot.reservation_pending"));
        }
        let chunks = self.channel.ready_chunks(now);
        let has_chunks = !chunks.is_empty();
        let requested_body = body
            .map(|value| self.encode_body(value, tick))
            .transpose()?;
        let force_reliable = has_chunks && requested_body.is_some() && self.body_streak >= 3;
        if force_reliable {
            return Err(ProtocolError::BufferFull);
        }
        let encoded_body = requested_body;
        let keepalive_due = now.saturating_sub(self.last_transmit) >= KEEPALIVE;
        if encoded_body.is_none() && chunks.is_empty() && !self.ack_dirty && !keepalive_due {
            self.channel.set_now(now)?;
            self.last_now = now;
            return Ok(None);
        }
        let packet_ack_valid = self.recv_packet_ack.is_some();
        let (payload_len, count_position, selected) = {
            let mut payload = WireWriter::new(&mut scratch[HEADER_LEN..]);
            let (rel_ack, rel_bits) = self.channel.ack_state();
            let mut flags = u8::from(packet_ack_valid);
            if !Out::IS_CLIENT_OUTBOUND {
                flags |= crate::SESSION_FLAG_FROM_SERVER;
            }
            if rel_ack.is_some() {
                flags |= 2;
            }
            payload.write_u8(flags)?;
            payload.write_u32(rel_ack.unwrap_or(0))?;
            payload.write_u32(if rel_ack.is_some() { rel_bits } else { 0 })?;
            let count_position = payload.position();
            payload.write_u8(0)?;
            let mut selected = Vec::new();
            for chunk in chunks {
                let required = ENTRY_OVERHEAD
                    .checked_add(chunk.bytes.len())
                    .ok_or(ProtocolError::BufferFull)?;
                let body_extra = encoded_body
                    .as_ref()
                    .map_or(1, |(_, bytes)| 1 + bytes.len());
                if payload.remaining() < required + body_extra {
                    break;
                }
                payload.write_u32(chunk.sequence)?;
                payload.write_u32(chunk.message_id)?;
                payload.write_u16(chunk.chunk_index)?;
                payload.write_u16(chunk.chunk_count)?;
                payload.write_u32(chunk.total_len)?;
                payload.write_u16(
                    u16::try_from(chunk.bytes.len())
                        .map_err(|_| ProtocolError::InvalidField("session.chunk_length"))?,
                )?;
                payload.write_bytes(&chunk.bytes)?;
                selected.push(chunk.sequence);
            }
            if let Some((tag, bytes)) = encoded_body.as_ref() {
                payload.write_u8(*tag)?;
                payload.write_bytes(bytes)?;
            } else {
                payload.write_u8(0)?;
            }
            (payload.position(), count_position, selected)
        };
        scratch[HEADER_LEN + count_position] = selected.len() as u8;
        if payload_len > MAX_PAYLOAD {
            return Err(ProtocolError::OversizeDatagram(payload_len + HEADER_LEN));
        }
        let ack = self.recv_packet_ack.unwrap_or(0);
        let ack_bits = if packet_ack_valid {
            self.recv_packet_bits
        } else {
            0
        };
        let header = PacketHeader {
            kind: PacketKind::Session,
            payload_len: payload_len as u16,
            sequence: self.next_sequence,
            ack,
            ack_bits,
            session_token: self.token.get(),
            tick,
        };
        encode_header(&header, scratch)?;
        self.channel.set_now(now)?;
        let length = HEADER_LEN + payload_len;
        for sequence in selected {
            self.channel.mark_sent(sequence, now);
        }
        self.register_transmit(now, header.sequence, length);
        self.next_sequence = self.next_sequence.wrapping_add(1);
        self.last_transmit = now;
        self.ack_dirty = false;
        if encoded_body.is_some() && has_chunks {
            self.body_streak = self.body_streak.saturating_add(1);
        } else if encoded_body.is_none() {
            self.body_streak = 0;
        }
        self.last_now = now;
        Ok(Some(length))
    }
    pub fn poll_timeout(&self) -> Option<MonoTime> {
        let idle = self.last_receive.checked_add(IDLE_TIMEOUT);
        let keepalive = self.last_transmit.checked_add(KEEPALIVE);
        let pending_ack = self.ack_dirty.then_some(self.last_now);
        [self.channel.poll_timeout(), pending_ack, keepalive, idle]
            .into_iter()
            .flatten()
            .min_by_key(|t| t.0)
    }
    /// Telemetry sampled at the latest caller-supplied time; byte rates use bounded millisecond buckets over the trailing second.
    pub fn stats(&self) -> NetStats {
        self.stats
    }
    /// Clear fragment reassembly state after the caller changes map/spawn generation.
    pub fn reset_fragments(&mut self) {
        self.fragments.reset();
    }
    /// Sequence number to place in the helper header before reserving its output.
    pub fn next_packet_sequence(&self) -> u32 {
        self.next_sequence
    }
    /// Reserve a contiguous packet-sequence range before sending output from the standalone snapshot helper.
    pub fn reserve_snapshot_sequences(&mut self, count: u8) -> Result<u32, ProtocolError> {
        if !(1..=4).contains(&count) || !self.snapshot_reservations.is_empty() {
            return Err(ProtocolError::InvalidField("snapshot.sequence_count"));
        }
        let base = self.next_sequence;
        for offset in 0..u32::from(count) {
            self.snapshot_reservations
                .push_back(base.wrapping_add(offset));
        }
        self.next_sequence = self.next_sequence.wrapping_add(u32::from(count));
        Ok(base)
    }
    /// Register a packet produced by `encode_snapshot_or_fragments` after it is actually emitted.
    pub fn register_emitted_packet(
        &mut self,
        now: MonoTime,
        sequence: u32,
        bytes: usize,
    ) -> Result<(), ProtocolError> {
        self.check_time(now)?;
        if !(HEADER_LEN..=MAX_DATAGRAM).contains(&bytes)
            || self.snapshot_reservations.front() != Some(&sequence)
        {
            return Err(ProtocolError::InvalidField(
                "session.sent_length_or_sequence",
            ));
        }
        self.snapshot_reservations.pop_front();
        self.register_transmit(now, sequence, bytes);
        self.last_transmit = now;
        self.channel.set_now(now)?;
        self.last_now = now;
        Ok(())
    }
    fn encode_body(
        &self,
        body: &UnreliableBody,
        tick: u32,
    ) -> Result<(u8, Vec<u8>), ProtocolError> {
        let role = self.role();
        match body {
            UnreliableBody::UserCmdBatch(batch) if role => {
                let mut bytes = vec![0_u8; MAX_PAYLOAD];
                let len = encode_usercmd_batch(batch, &mut bytes)?;
                bytes.truncate(len);
                Ok((1, bytes))
            }
            UnreliableBody::Snapshot(packet) if !role && packet.server_tick == tick => {
                let mut bytes = vec![0_u8; MAX_PAYLOAD];
                let len = encode_snapshot(packet, &mut bytes)?;
                bytes.truncate(len);
                if bytes.len() > MAX_PAYLOAD - SESSION_OVERHEAD {
                    return Err(ProtocolError::BufferFull);
                }
                Ok((2, bytes))
            }
            UnreliableBody::SnapshotFragment(fragment) if !role && fragment.server_tick == tick => {
                fragment.validate()?;
                let mut bytes = Vec::with_capacity(8 + fragment.data.len());
                bytes.extend_from_slice(&fragment.server_tick.to_be_bytes());
                bytes.push(fragment.fragment_index);
                bytes.push(fragment.fragment_count);
                bytes.extend_from_slice(&(fragment.data.len() as u16).to_be_bytes());
                bytes.extend_from_slice(&fragment.data);
                if bytes.len() > MAX_PAYLOAD - SESSION_OVERHEAD {
                    return Err(ProtocolError::BufferFull);
                }
                Ok((3, bytes))
            }
            _ => Err(ProtocolError::InvalidField(
                "session.body_direction_or_tick",
            )),
        }
    }
    fn role(&self) -> bool {
        Out::IS_CLIENT_OUTBOUND
    }
    fn classify_packet(&self, sequence: u32) -> Result<bool, ProtocolError> {
        let Some(latest) = self.recv_packet_ack else {
            return Ok(false);
        };
        if sequence == latest {
            return Ok(true);
        }
        let forward = sequence.wrapping_sub(latest);
        if forward < 0x8000_0000 {
            return Ok(false);
        }
        let behind = latest.wrapping_sub(sequence);
        if behind > 32 {
            return Err(ProtocolError::InvalidField("session.stale_sequence"));
        }
        Ok(self.recv_packet_bits & (1_u32 << (behind - 1)) != 0)
    }
    fn apply_packet_ack(&mut self, latest: u32, bits: u32, now: MonoTime) {
        for packet in &mut self.history {
            if !packet.acked && !packet.lost && packet_ack_contains(packet.sequence, latest, bits) {
                packet.acked = true;
                let sample = now.saturating_sub(packet.at).as_secs_f32() * 1000.0;
                if sample.is_finite() {
                    if let Some(previous) = self.last_rtt_sample {
                        self.stats.jitter_ms =
                            0.75 * self.stats.jitter_ms + 0.25 * (sample - previous).abs();
                        self.stats.rtt_ms = 0.875 * self.stats.rtt_ms + 0.125 * sample;
                    } else {
                        self.stats.rtt_ms = sample;
                    }
                    self.last_rtt_sample = Some(sample);
                }
            } else if !packet.acked
                && !packet.lost
                && latest.wrapping_sub(packet.sequence) > 32
                && latest.wrapping_sub(packet.sequence) < 0x8000_0000
            {
                packet.lost = true;
                self.lost_total = self.lost_total.saturating_add(1);
            }
        }
        self.update_loss();
    }
    fn register_transmit(&mut self, now: MonoTime, sequence: u32, bytes: usize) {
        self.history.push_back(SentPacket {
            sequence,
            at: now,
            acked: false,
            lost: false,
        });
        self.sent_total = self.sent_total.saturating_add(1);
        if self.history.len() > 256
            && let Some(old) = self.history.pop_front()
            && !old.acked
            && !old.lost
        {
            self.lost_total = self.lost_total.saturating_add(1);
        }
        push_byte_sample(&mut self.tx_bytes, now, bytes);
        self.stats.tx_packets = self.stats.tx_packets.saturating_add(1);
        self.refresh_stats(now);
        self.update_loss();
    }
    fn update_loss(&mut self) {
        self.stats.packet_loss_pct = if self.sent_total == 0 {
            0.0
        } else {
            (self.lost_total as f32 * 100.0 / self.sent_total as f32).clamp(0.0, 100.0)
        };
    }
    fn refresh_stats(&mut self, now: MonoTime) {
        let now_ms = now.as_millis();
        while self
            .tx_bytes
            .front()
            .is_some_and(|(t, _)| now_ms.saturating_sub(t.as_millis()) > 1000)
        {
            self.tx_bytes.pop_front();
        }
        while self
            .rx_bytes
            .front()
            .is_some_and(|(t, _)| now_ms.saturating_sub(t.as_millis()) > 1000)
        {
            self.rx_bytes.pop_front();
        }
        self.stats.tx_bytes_per_sec = self
            .tx_bytes
            .iter()
            .map(|(_, n)| *n as u64)
            .sum::<u64>()
            .min(u64::from(u32::MAX)) as u32;
        self.stats.rx_bytes_per_sec = self
            .rx_bytes
            .iter()
            .map(|(_, n)| *n as u64)
            .sum::<u64>()
            .min(u64::from(u32::MAX)) as u32;
        if !self.stats.rtt_ms.is_finite() {
            self.stats.rtt_ms = 0.0;
        }
        if !self.stats.jitter_ms.is_finite() {
            self.stats.jitter_ms = 0.0;
        }
        self.stats.packet_loss_pct = self.stats.packet_loss_pct.clamp(0.0, 100.0);
    }
    fn check_time(&self, now: MonoTime) -> Result<(), ProtocolError> {
        if now.0 < self.last_now.0 {
            return Err(ProtocolError::InvalidField("clock_regression"));
        }
        Ok(())
    }
}
fn push_byte_sample(samples: &mut VecDeque<(MonoTime, usize)>, now: MonoTime, bytes: usize) {
    let now_ms = now.as_millis();
    while samples
        .front()
        .is_some_and(|(time, _)| now_ms.saturating_sub(time.as_millis()) > 1000)
    {
        samples.pop_front();
    }
    if let Some((time, total)) = samples.back_mut()
        && time.as_millis() == now_ms
    {
        *time = now;
        *total = total.saturating_add(bytes);
    } else {
        samples.push_back((now, bytes));
    }
}
fn packet_ack_contains(sequence: u32, latest: u32, bits: u32) -> bool {
    if sequence == latest {
        return true;
    }
    let distance = latest.wrapping_sub(sequence);
    (1..=32).contains(&distance) && bits & (1_u32 << (distance - 1)) != 0
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::messages::{C2SReliable, S2CReliable};
    use std::num::NonZeroU32;

    fn token() -> SessionToken {
        SessionToken(NonZeroU32::new(1).unwrap())
    }

    #[test]
    fn packet_sequence_zero_is_acknowledged_as_valid() {
        let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        server
            .queue_reliable(&S2CReliable::ServerPrint {
                kind: crate::messages::PrintKind::Info,
                text: "ready".into(),
            })
            .unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let n = server
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        assert_eq!(decode_header(&wire[..n]).unwrap().sequence, 0);
        client.handle_datagram(MonoTime::ZERO, &wire[..n]).unwrap();
        let n = client
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        let header = decode_header(&wire[..n]).unwrap();
        assert_eq!(header.sequence, 0);
        assert_eq!(header.ack, 0);
        assert_eq!(wire[HEADER_LEN] & 1, 1);
        assert_eq!(client.stats().tx_packets, 1);
    }

    #[test]
    fn large_reliable_message_chunks_reassembles_and_acknowledges() {
        let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        let expected = S2CReliable::ServerInfoUpdate {
            changed: vec![("motd".into(), "m".repeat(1800))],
        };
        server.queue_reliable(&expected).unwrap();
        assert_eq!(server.channel.ready_chunks(MonoTime::ZERO).len(), 3);
        let mut wire = [0_u8; MAX_DATAGRAM];
        let mut received = None;
        for _ in 0..4 {
            let Some(len) = server
                .poll_transmit(MonoTime::ZERO, 5, None, &mut wire)
                .unwrap()
            else {
                break;
            };
            let events = client
                .handle_datagram(MonoTime::ZERO, &wire[..len])
                .unwrap();
            if let Some(message) = events.reliable.into_iter().next() {
                received = Some(message);
            }
        }
        assert_eq!(received, Some(expected));
        let ack_len = client
            .poll_transmit(MonoTime::ZERO, 5, None, &mut wire)
            .unwrap()
            .unwrap();
        server
            .handle_datagram(MonoTime::ZERO, &wire[..ack_len])
            .unwrap();
        assert_eq!(server.channel.poll_timeout(), None);
        assert!(server.stats().rtt_ms.is_finite());
        assert!((0.0..=100.0).contains(&server.stats().packet_loss_pct));
    }

    #[test]
    fn wrong_token_is_rejected_without_counting_received_bytes() {
        let mut endpoint =
            SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        let mut bytes = vec![0_u8; HEADER_LEN + SESSION_OVERHEAD];
        let header = PacketHeader {
            kind: PacketKind::Session,
            payload_len: SESSION_OVERHEAD as u16,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: 2,
            tick: 0,
        };
        let mut scratch = [0_u8; MAX_DATAGRAM];
        encode_header(&header, &mut scratch).unwrap();
        bytes[..HEADER_LEN].copy_from_slice(&scratch[..HEADER_LEN]);
        assert!(endpoint.handle_datagram(MonoTime::ZERO, &bytes).is_err());
        assert_eq!(endpoint.stats().rx_packets, 0);
        assert_eq!(endpoint.stats().rx_bytes_per_sec, 0);
    }
    #[test]
    fn same_role_server_server_reliable_only_is_rejected_without_state_change() {
        let mut sender = SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        let mut receiver =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        sender
            .queue_reliable(&S2CReliable::ServerInfoUpdate {
                changed: vec![("key".into(), "value".into())],
            })
            .unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = sender
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        assert_ne!(wire[HEADER_LEN] & crate::SESSION_FLAG_FROM_SERVER, 0);
        assert!(matches!(
            receiver.handle_datagram(MonoTime::ZERO, &wire[..len]),
            Err(ProtocolError::InvalidField("session_direction"))
        ));
        assert_eq!(receiver.stats().rx_packets, 0);
        assert_eq!(receiver.recv_packet_ack, None);
        assert_eq!(receiver.channel.ack_state(), (None, 0));
        assert_eq!(receiver.last_receive, MonoTime::ZERO);
    }

    #[test]
    fn same_role_client_client_reliable_only_is_rejected_without_state_change() {
        let mut sender = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        let mut receiver =
            SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        sender
            .queue_reliable(&C2SReliable::UpdateUserInfo {
                changed: vec![("key".into(), "value".into())],
            })
            .unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = sender
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        assert_eq!(wire[HEADER_LEN] & crate::SESSION_FLAG_FROM_SERVER, 0);
        assert!(matches!(
            receiver.handle_datagram(MonoTime::ZERO, &wire[..len]),
            Err(ProtocolError::InvalidField("session_direction"))
        ));
        assert_eq!(receiver.stats().rx_packets, 0);
        assert_eq!(receiver.recv_packet_ack, None);
        assert_eq!(receiver.channel.ack_state(), (None, 0));
        assert_eq!(receiver.last_receive, MonoTime::ZERO);
    }

    #[test]
    fn opposite_role_reliable_datagrams_interoperate_in_both_directions() {
        let mut client = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        let mut server = SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        let client_message = C2SReliable::UpdateUserInfo {
            changed: vec![("name".into(), "client".into())],
        };
        client.queue_reliable(&client_message).unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = client
            .poll_transmit(MonoTime::ZERO, 1, None, &mut wire)
            .unwrap()
            .unwrap();
        assert_eq!(wire[HEADER_LEN] & crate::SESSION_FLAG_FROM_SERVER, 0);
        let events = server
            .handle_datagram(MonoTime::ZERO, &wire[..len])
            .unwrap();
        assert_eq!(events.reliable, vec![client_message]);

        let server_message = S2CReliable::ServerInfoUpdate {
            changed: vec![("motd".into(), "server".into())],
        };
        server.queue_reliable(&server_message).unwrap();
        let len = server
            .poll_transmit(MonoTime::ZERO, 2, None, &mut wire)
            .unwrap()
            .unwrap();
        assert_ne!(wire[HEADER_LEN] & crate::SESSION_FLAG_FROM_SERVER, 0);
        let events = client
            .handle_datagram(MonoTime::ZERO, &wire[..len])
            .unwrap();
        assert_eq!(events.reliable, vec![server_message]);
    }

    #[test]
    fn reserved_session_flag_bits_are_rejected() {
        let mut sender = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        sender.queue_reliable(&C2SReliable::ToggleReady).unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = sender
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        for reserved_bit in [0x08, 0x10, 0x20, 0x40, 0x80] {
            let mut malformed = wire;
            malformed[HEADER_LEN] |= reserved_bit;
            let mut receiver =
                SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
            assert!(matches!(
                receiver.handle_datagram(MonoTime::ZERO, &malformed[..len]),
                Err(ProtocolError::InvalidField("session_flags"))
            ));
            assert_eq!(receiver.stats().rx_packets, 0);
            assert_eq!(receiver.recv_packet_ack, None);
            assert_eq!(receiver.channel.ack_state(), (None, 0));
        }
    }

    #[test]
    fn snapshot_sequences_must_be_reserved_and_registered_once_in_order() {
        let mut endpoint =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        assert_eq!(endpoint.next_packet_sequence(), 0);
        let first = endpoint.reserve_snapshot_sequences(2).unwrap();
        assert_eq!(first, 0);
        let mut scratch = [0_u8; MAX_DATAGRAM];
        assert!(
            endpoint
                .poll_transmit(MonoTime::ZERO, 0, None, &mut scratch)
                .is_err()
        );
        assert!(
            endpoint
                .register_emitted_packet(MonoTime::ZERO, first + 1, HEADER_LEN)
                .is_err()
        );
        endpoint
            .register_emitted_packet(MonoTime::ZERO, first, HEADER_LEN)
            .unwrap();
        endpoint
            .register_emitted_packet(MonoTime::ZERO, first + 1, HEADER_LEN)
            .unwrap();
        assert_eq!(endpoint.stats().tx_packets, 2);
        assert_eq!(endpoint.next_packet_sequence(), 2);
    }
    #[test]
    fn byte_rate_window_is_bounded_and_coalesces_same_millisecond() {
        let mut samples = VecDeque::new();
        let time = MonoTime(Duration::from_millis(1));
        for _ in 0..10_000 {
            push_byte_sample(&mut samples, time, 1200);
        }
        assert_eq!(samples.len(), 1);
        assert_eq!(samples[0].1, 12_000_000);
        for millis in 2..2002 {
            push_byte_sample(&mut samples, MonoTime(Duration::from_millis(millis)), 1);
        }
        assert!(samples.len() <= 1001);
    }

    #[test]
    fn exact_snapshot_and_fragment_bodies_fit_the_1200_byte_datagram() {
        use crate::messages::{
            DynamicModelSnap, EntityVisibilityWire, InventoryWire, LocalPlayerSnap,
        };
        use crate::types::SpawnCount;
        use qf_math::Vec3;
        use qf_sim::combat::Team;
        use qf_sim::movement::pmove::PmoveState;

        let mut packet = SnapshotPacket {
            spawn_count: SpawnCount(NonZeroU32::new(1).unwrap()),
            server_tick: 7,
            base_tick: None,
            acked_cmd_seq: 0,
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
            dynamic_models_upserted: vec![DynamicModelSnap {
                id: 1,
                origin: Vec3::new(1.0, 2.0, 3.0),
                yaw_degrees: 4.0,
                model_path: String::new(),
                skin: None,
            }],
            dynamic_models_removed: Vec::new(),
            gametype_hud: None,
        };
        let mut encoded = [0_u8; crate::types::MAX_RELIABLE_MESSAGE];
        let base = encode_snapshot(&packet, &mut encoded).unwrap();
        packet.dynamic_models_upserted[0].model_path = "x".repeat(1161 - base);
        assert_eq!(encode_snapshot(&packet, &mut encoded).unwrap(), 1161);

        let mut endpoint =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = endpoint
            .poll_transmit(
                MonoTime::ZERO,
                7,
                Some(&UnreliableBody::Snapshot(packet)),
                &mut wire,
            )
            .unwrap()
            .unwrap();
        assert_eq!(len, MAX_DATAGRAM);

        let fragment = SnapshotFragment {
            server_tick: 7,
            fragment_index: 0,
            fragment_count: 2,
            data: vec![0x5a; crate::types::MAX_FRAGMENT_DATA],
        };
        let len = endpoint
            .poll_transmit(
                MonoTime::ZERO,
                7,
                Some(&UnreliableBody::SnapshotFragment(fragment)),
                &mut wire,
            )
            .unwrap()
            .unwrap();
        assert_eq!(len, MAX_DATAGRAM);
    }

    #[test]
    fn supplied_body_is_not_silently_dropped_for_reliable_fairness() {
        let mut endpoint =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        endpoint
            .queue_reliable(&S2CReliable::ServerPrint {
                kind: crate::messages::PrintKind::Info,
                text: "queued".into(),
            })
            .unwrap();
        let body = UnreliableBody::SnapshotFragment(SnapshotFragment {
            server_tick: 9,
            fragment_index: 1,
            fragment_count: 2,
            data: vec![1; crate::types::MAX_FRAGMENT_DATA],
        });
        let mut wire = [0_u8; MAX_DATAGRAM];
        for _ in 0..3 {
            assert!(
                endpoint
                    .poll_transmit(MonoTime::ZERO, 9, Some(&body), &mut wire)
                    .unwrap()
                    .is_some()
            );
        }
        assert_eq!(
            endpoint.poll_transmit(MonoTime::ZERO, 9, Some(&body), &mut wire),
            Err(ProtocolError::BufferFull)
        );
        let len = endpoint
            .poll_transmit(MonoTime::ZERO, 9, None, &mut wire)
            .unwrap()
            .unwrap();
        let mut reader = WireReader::new(&wire[HEADER_LEN..len]);
        reader.read_u8().unwrap();
        reader.read_u32().unwrap();
        reader.read_u32().unwrap();
        assert_eq!(reader.read_u8().unwrap(), 1);
        reader.read_u32().unwrap();
        reader.read_u32().unwrap();
        reader.read_u16().unwrap();
        reader.read_u16().unwrap();
        reader.read_u32().unwrap();
        let chunk_len = usize::from(reader.read_u16().unwrap());
        reader.read_bytes(chunk_len).unwrap();
        assert_eq!(reader.read_u8().unwrap(), 0);
    }

    #[test]
    fn pending_reliable_and_ack_work_wake_immediately() {
        let mut endpoint =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        endpoint
            .queue_reliable(&S2CReliable::ServerPrint {
                kind: crate::messages::PrintKind::Info,
                text: "now".into(),
            })
            .unwrap();
        assert_eq!(endpoint.poll_timeout(), Some(MonoTime::ZERO));

        let mut ack_endpoint =
            SessionEndpoint::<S2CReliable, C2SReliable>::new(token(), MonoTime::ZERO);
        let mut peer = SessionEndpoint::<C2SReliable, S2CReliable>::new(token(), MonoTime::ZERO);
        peer.queue_reliable(&C2SReliable::ToggleReady).unwrap();
        let mut wire = [0_u8; MAX_DATAGRAM];
        let len = peer
            .poll_transmit(MonoTime::ZERO, 0, None, &mut wire)
            .unwrap()
            .unwrap();
        ack_endpoint
            .handle_datagram(MonoTime::ZERO, &wire[..len])
            .unwrap();
        assert_eq!(ack_endpoint.poll_timeout(), Some(MonoTime::ZERO));
    }
}
