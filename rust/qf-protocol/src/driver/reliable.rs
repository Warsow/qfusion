use std::collections::VecDeque;
use std::time::Duration;

use crate::messages::{C2SReliable, S2CReliable, decode_c2s, decode_s2c, encode_c2s, encode_s2c};
use crate::types::{MAX_RELIABLE_MESSAGE, MonoTime, ProtocolError, update_ack_window};

pub trait ReliableWire: Sized {
    fn encode(&self, out: &mut [u8]) -> Result<usize, ProtocolError>;
    fn decode(bytes: &[u8]) -> Result<Self, ProtocolError>;
}

mod direction_pair_sealed {
    use super::{C2SReliable, ReliableWire, S2CReliable};

    pub trait Sealed<In: ReliableWire>: ReliableWire {}

    impl Sealed<S2CReliable> for C2SReliable {}
    impl Sealed<C2SReliable> for S2CReliable {}
}

/// Checked direction pairing for session endpoints.
///
/// The only standard pairings are client-to-server output / server-to-client input
/// and server-to-client output / client-to-server input.
pub trait ReliableDirectionPair<In: ReliableWire>:
    ReliableWire + direction_pair_sealed::Sealed<In>
{
    const IS_CLIENT_OUTBOUND: bool;
}

impl ReliableDirectionPair<S2CReliable> for C2SReliable {
    const IS_CLIENT_OUTBOUND: bool = true;
}
impl ReliableDirectionPair<C2SReliable> for S2CReliable {
    const IS_CLIENT_OUTBOUND: bool = false;
}

impl ReliableWire for C2SReliable {
    fn encode(&self, out: &mut [u8]) -> Result<usize, ProtocolError> {
        encode_c2s(self, out)
    }
    fn decode(bytes: &[u8]) -> Result<Self, ProtocolError> {
        decode_c2s(bytes)
    }
}
impl ReliableWire for S2CReliable {
    fn encode(&self, out: &mut [u8]) -> Result<usize, ProtocolError> {
        encode_s2c(self, out)
    }
    fn decode(bytes: &[u8]) -> Result<Self, ProtocolError> {
        decode_s2c(bytes)
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct ReliableChunk {
    pub sequence: u32,
    pub message_id: u32,
    pub chunk_index: u16,
    pub chunk_count: u16,
    pub total_len: u32,
    pub bytes: Vec<u8>,
}
struct OutChunk {
    chunk: ReliableChunk,
    last_sent: Option<MonoTime>,
    sent: bool,
    acked: bool,
}
struct PendingMessage {
    id: u32,
    chunks: usize,
    acknowledged: usize,
    bytes: usize,
    complete: bool,
}
#[derive(Clone)]
struct Assembly {
    id: u32,
    count: u16,
    total: usize,
    next_index: u16,
    bytes: Vec<u8>,
}

/// Bounded, ordered, selectively acknowledged reliable-message channel.
pub struct ReliableChannel<Out: ReliableWire, In: ReliableWire> {
    outgoing: VecDeque<OutChunk>,
    messages: VecDeque<PendingMessage>,
    next_send: u32,
    expected_receive: u32,
    received: Vec<ReliableChunk>,
    recent: Vec<ReliableChunk>,
    assembling: Option<Assembly>,
    incoming: VecDeque<In>,
    recv_ack: Option<u32>,
    recv_ack_bits: u32,
    queued_bytes: usize,
    last_now: Option<MonoTime>,
    _types: std::marker::PhantomData<(Out, In)>,
}
impl<Out: ReliableWire, In: ReliableWire> Default for ReliableChannel<Out, In> {
    fn default() -> Self {
        Self::new()
    }
}
impl<Out: ReliableWire, In: ReliableWire> ReliableChannel<Out, In> {
    pub fn new() -> Self {
        Self {
            outgoing: VecDeque::new(),
            messages: VecDeque::new(),
            next_send: 0,
            expected_receive: 0,
            received: Vec::new(),
            recent: Vec::new(),
            assembling: None,
            incoming: VecDeque::new(),
            recv_ack: None,
            recv_ack_bits: 0,
            queued_bytes: 0,
            last_now: None,
            _types: std::marker::PhantomData,
        }
    }
    pub fn queue(&mut self, message: &Out) -> Result<(), ProtocolError> {
        if self.messages.len() >= 16 {
            return Err(ProtocolError::BufferFull);
        }
        let mut bytes = vec![0_u8; MAX_RELIABLE_MESSAGE];
        let len = message.encode(&mut bytes)?;
        if len == 0 || len > MAX_RELIABLE_MESSAGE {
            return Err(ProtocolError::InvalidField("reliable.length"));
        }
        let next_total = self
            .queued_bytes
            .checked_add(len)
            .ok_or(ProtocolError::BufferFull)?;
        if next_total > 1024 * 1024 {
            return Err(ProtocolError::BufferFull);
        }
        bytes.truncate(len);
        let count = len.div_ceil(900);
        let count_u16 = u16::try_from(count)
            .map_err(|_| ProtocolError::InvalidField("reliable.chunk_count"))?;
        let id = self.next_send;
        for (index, data) in bytes.chunks(900).enumerate() {
            let sequence = self.next_send;
            self.next_send = self.next_send.wrapping_add(1);
            self.outgoing.push_back(OutChunk {
                chunk: ReliableChunk {
                    sequence,
                    message_id: id,
                    chunk_index: index as u16,
                    chunk_count: count_u16,
                    total_len: len as u32,
                    bytes: data.to_vec(),
                },
                last_sent: None,
                sent: false,
                acked: false,
            });
        }
        self.messages.push_back(PendingMessage {
            id,
            chunks: count,
            acknowledged: 0,
            bytes: len,
            complete: false,
        });
        self.queued_bytes = next_total;
        Ok(())
    }
    pub fn pop_received(&mut self) -> Option<In> {
        self.incoming.pop_front()
    }
    pub fn poll_timeout(&self) -> Option<MonoTime> {
        let base = self
            .outgoing
            .iter()
            .find(|chunk| !chunk.acked)
            .map(|chunk| chunk.chunk.sequence)?;
        let unsent = self
            .outgoing
            .iter()
            .filter(|chunk| chunk.chunk.sequence.wrapping_sub(base) < 32)
            .any(|chunk| !chunk.acked && !chunk.sent)
            .then(|| self.last_now.unwrap_or(MonoTime::ZERO));
        let retransmit = self
            .outgoing
            .iter()
            .filter(|chunk| chunk.chunk.sequence.wrapping_sub(base) < 32)
            .filter(|chunk| !chunk.acked && chunk.sent)
            .filter_map(|chunk| chunk.last_sent)
            .filter_map(|sent| sent.checked_add(Duration::from_millis(100)))
            .min_by_key(|deadline| deadline.0);
        [unsent, retransmit]
            .into_iter()
            .flatten()
            .min_by_key(|deadline| deadline.0)
    }
    pub(crate) fn ack_state(&self) -> (Option<u32>, u32) {
        (self.recv_ack, self.recv_ack_bits)
    }
    pub(crate) fn ready_chunks(&self, now: MonoTime) -> Vec<ReliableChunk> {
        let Some(base) = self
            .outgoing
            .iter()
            .find(|c| !c.acked)
            .map(|c| c.chunk.sequence)
        else {
            return Vec::new();
        };
        self.outgoing
            .iter()
            .filter(|c| {
                let delta = c.chunk.sequence.wrapping_sub(base);
                delta < 32
                    && !c.acked
                    && (!c.sent
                        || c.last_sent
                            .is_some_and(|t| now.saturating_sub(t) >= Duration::from_millis(100)))
            })
            .map(|c| c.chunk.clone())
            .collect()
    }
    pub(crate) fn mark_sent(&mut self, sequence: u32, now: MonoTime) {
        if let Some(chunk) = self
            .outgoing
            .iter_mut()
            .find(|c| c.chunk.sequence == sequence)
        {
            chunk.sent = true;
            chunk.last_sent = Some(now);
        }
    }
    pub(crate) fn validate_ack(&self, latest: u32, bits: u32) -> Result<(), ProtocolError> {
        for chunk in &self.outgoing {
            if ack_contains(chunk.chunk.sequence, latest, bits) && !chunk.sent {
                return Err(ProtocolError::InvalidField("reliable_ack.unsent"));
            }
        }
        Ok(())
    }
    pub(crate) fn apply_ack(&mut self, latest: u32, bits: u32) -> Result<(), ProtocolError> {
        for chunk in &self.outgoing {
            if ack_contains(chunk.chunk.sequence, latest, bits) && !chunk.sent {
                return Err(ProtocolError::InvalidField("reliable_ack.unsent"));
            }
        }
        for chunk in &mut self.outgoing {
            if !chunk.acked && chunk.sent && ack_contains(chunk.chunk.sequence, latest, bits) {
                chunk.acked = true;
                if let Some(message) = self
                    .messages
                    .iter_mut()
                    .find(|m| m.id == chunk.chunk.message_id)
                {
                    message.acknowledged += 1;
                    if message.acknowledged == message.chunks {
                        message.complete = true;
                    }
                }
            }
        }
        while self.messages.front().is_some_and(|m| m.complete) {
            let message = self.messages.pop_front().expect("front checked");
            self.queued_bytes = self.queued_bytes.saturating_sub(message.bytes);
            while self
                .outgoing
                .front()
                .is_some_and(|c| c.chunk.message_id == message.id)
            {
                self.outgoing.pop_front();
            }
        }
        Ok(())
    }
    pub(crate) fn validate_chunks(&self, chunks: &[ReliableChunk]) -> Result<(), ProtocolError> {
        for (index, chunk) in chunks.iter().enumerate() {
            validate_chunk(chunk)?;
            if let Some(old) = self
                .received
                .iter()
                .chain(self.recent.iter())
                .find(|old| old.sequence == chunk.sequence)
                && old != chunk
            {
                return Err(ProtocolError::InvalidField("reliable.duplicate_conflict"));
            }
            if chunks[..index]
                .iter()
                .any(|old| old.sequence == chunk.sequence && old != chunk)
            {
                return Err(ProtocolError::InvalidField("reliable.duplicate_conflict"));
            }
        }
        Ok(())
    }
    pub(crate) fn receive_chunks(&mut self, chunks: &[ReliableChunk]) -> Result<(), ProtocolError> {
        self.validate_chunks(chunks)?;
        let expected = self.expected_receive;
        let received = self.received.clone();
        let recent = self.recent.clone();
        let assembling = self.assembling.clone();
        let recv_ack = self.recv_ack;
        let recv_ack_bits = self.recv_ack_bits;
        let incoming_len = self.incoming.len();
        let result = self.receive_chunks_inner(chunks);
        if result.is_err() || self.incoming.len() > 16 {
            self.expected_receive = expected;
            self.received = received;
            self.recent = recent;
            self.assembling = assembling;
            self.recv_ack = recv_ack;
            self.recv_ack_bits = recv_ack_bits;
            self.incoming.truncate(incoming_len);
            return result.and(Err(ProtocolError::BufferFull));
        }
        result
    }
    fn receive_chunks_inner(&mut self, chunks: &[ReliableChunk]) -> Result<(), ProtocolError> {
        for chunk in chunks {
            validate_chunk(chunk)?;
            let ahead = chunk.sequence.wrapping_sub(self.expected_receive);
            if ahead >= 0x8000_0000 {
                if let Some(old) = self
                    .recent
                    .iter()
                    .find(|old| old.sequence == chunk.sequence)
                    && old != chunk
                {
                    return Err(ProtocolError::InvalidField("reliable.duplicate_conflict"));
                }
                continue;
            }
            if ahead >= 32 {
                return Err(ProtocolError::BufferFull);
            }
            if let Some(old) = self
                .received
                .iter()
                .find(|old| old.sequence == chunk.sequence)
            {
                if old != chunk {
                    return Err(ProtocolError::InvalidField("reliable.duplicate_conflict"));
                }
                continue;
            }
            if self.received.len() >= 32 {
                return Err(ProtocolError::BufferFull);
            }
            self.received.push(chunk.clone());
            update_ack_window(chunk.sequence, &mut self.recv_ack, &mut self.recv_ack_bits);
        }
        self.drain_received()
    }
    fn drain_received(&mut self) -> Result<(), ProtocolError> {
        while let Some(index) = self
            .received
            .iter()
            .position(|c| c.sequence == self.expected_receive)
        {
            let chunk = self.received.remove(index);
            let assembly = self.assembling.get_or_insert_with(|| Assembly {
                id: chunk.message_id,
                count: chunk.chunk_count,
                total: chunk.total_len as usize,
                next_index: 0,
                bytes: Vec::with_capacity(chunk.total_len as usize),
            });
            if assembly.id != chunk.message_id
                || assembly.count != chunk.chunk_count
                || assembly.total != chunk.total_len as usize
                || assembly.next_index != chunk.chunk_index
            {
                return Err(ProtocolError::InvalidField("reliable.message_order"));
            }
            assembly.bytes.extend_from_slice(&chunk.bytes);
            assembly.next_index += 1;
            self.expected_receive = self.expected_receive.wrapping_add(1);
            self.recent.push(chunk.clone());
            let expected = self.expected_receive;
            self.recent.retain(|old| {
                let distance = expected.wrapping_sub(old.sequence);
                (1..=32).contains(&distance)
            });
            if assembly.next_index == assembly.count {
                if assembly.bytes.len() != assembly.total {
                    return Err(ProtocolError::InvalidField("reliable.total_length"));
                }
                let complete = self.assembling.take().expect("assembly exists");
                let message = In::decode(&complete.bytes)?;
                if self.incoming.len() >= 16 {
                    return Err(ProtocolError::BufferFull);
                }
                self.incoming.push_back(message);
            }
        }
        Ok(())
    }
    pub(crate) fn set_now(&mut self, now: MonoTime) -> Result<(), ProtocolError> {
        if self.last_now.is_some_and(|old| now.0 < old.0) {
            return Err(ProtocolError::InvalidField("clock_regression"));
        }
        self.last_now = Some(now);
        Ok(())
    }
}
fn ack_contains(sequence: u32, latest: u32, bits: u32) -> bool {
    if sequence == latest {
        return true;
    }
    let distance = latest.wrapping_sub(sequence);
    (1..=32).contains(&distance) && bits & (1_u32 << (distance - 1)) != 0
}
fn validate_chunk(chunk: &ReliableChunk) -> Result<(), ProtocolError> {
    let total = usize::try_from(chunk.total_len)
        .map_err(|_| ProtocolError::InvalidField("reliable.total_length"))?;
    if total == 0 || total > MAX_RELIABLE_MESSAGE {
        return Err(ProtocolError::InvalidField("reliable.total_length"));
    }
    let expected_count = total.div_ceil(900);
    if usize::from(chunk.chunk_count) != expected_count
        || chunk.chunk_index >= chunk.chunk_count
        || chunk.sequence.wrapping_sub(u32::from(chunk.chunk_index)) != chunk.message_id
    {
        return Err(ProtocolError::InvalidField("reliable.chunk_metadata"));
    }
    let expected_len = if usize::from(chunk.chunk_index) + 1 == expected_count {
        total - 900 * (expected_count - 1)
    } else {
        900
    };
    if chunk.bytes.len() != expected_len {
        return Err(ProtocolError::InvalidField("reliable.chunk_length"));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn message_chunking_and_acknowledgement_are_bounded_and_ordered() {
        let mut tx = ReliableChannel::<C2SReliable, S2CReliable>::new();
        let msg = C2SReliable::UpdateUserInfo {
            changed: vec![("k".into(), "x".repeat(1800))],
        };
        tx.queue(&msg).unwrap();
        let ready = tx.ready_chunks(MonoTime::ZERO);
        assert_eq!(ready.len(), 3);
        for c in &ready {
            tx.mark_sent(c.sequence, MonoTime::ZERO);
        }
        tx.apply_ack(2, 0b11).unwrap();
        assert!(tx.poll_timeout().is_none());
    }
    #[test]
    fn rejects_queue_overflow_without_partial_enqueue() {
        let mut channel = ReliableChannel::<C2SReliable, S2CReliable>::new();
        let message = C2SReliable::UpdateUserInfo {
            changed: vec![("x".into(), "y".repeat(4096))],
        };
        for _ in 0..16 {
            channel.queue(&message).unwrap();
        }
        assert_eq!(channel.queue(&message), Err(ProtocolError::BufferFull));
    }
    #[test]
    fn reordering_and_conflicting_duplicates_preserve_receive_state() {
        let mut tx = ReliableChannel::<S2CReliable, C2SReliable>::new();
        let mut rx = ReliableChannel::<S2CReliable, S2CReliable>::new();
        let expected = S2CReliable::ServerInfoUpdate {
            changed: vec![("motd".into(), "r".repeat(1800))],
        };
        tx.queue(&expected).unwrap();
        let chunks = tx.ready_chunks(MonoTime::ZERO);
        assert_eq!(chunks.len(), 3);
        rx.receive_chunks(&chunks[1..2]).unwrap();
        let ack_before = rx.ack_state();
        let mut conflict = chunks[1].clone();
        conflict.bytes[0] ^= 0xff;
        assert!(rx.receive_chunks(&[conflict]).is_err());
        assert_eq!(rx.ack_state(), ack_before);
        rx.receive_chunks(&chunks[0..1]).unwrap();
        assert_eq!(rx.pop_received(), None);
        rx.receive_chunks(&chunks[2..3]).unwrap();
        assert_eq!(rx.pop_received(), Some(expected));
        let ack_before = rx.ack_state();
        let mut conflict = chunks[2].clone();
        conflict.bytes[0] ^= 0xff;
        assert!(rx.receive_chunks(&[conflict]).is_err());
        assert_eq!(rx.ack_state(), ack_before);
    }

    #[test]
    fn retries_use_the_earliest_deadline_and_unsent_work_is_immediate() {
        let mut channel = ReliableChannel::<C2SReliable, S2CReliable>::new();
        channel.set_now(MonoTime::ZERO).unwrap();
        channel
            .queue(&C2SReliable::UpdateUserInfo {
                changed: vec![("k".into(), "v".repeat(1800))],
            })
            .unwrap();
        assert_eq!(channel.poll_timeout(), Some(MonoTime::ZERO));
        let ready = channel.ready_chunks(MonoTime::ZERO);
        for chunk in &ready {
            channel.mark_sent(chunk.sequence, MonoTime::ZERO);
        }
        channel.mark_sent(1, MonoTime::ZERO);
        channel.mark_sent(0, MonoTime(Duration::from_millis(50)));
        channel.apply_ack(2, 0).unwrap();
        assert_eq!(
            channel.poll_timeout(),
            Some(MonoTime(Duration::from_millis(100)))
        );
    }
    #[test]
    fn timeout_ignores_unsent_chunks_outside_the_current_window() {
        let mut channel = ReliableChannel::<C2SReliable, S2CReliable>::new();
        channel.set_now(MonoTime::ZERO).unwrap();
        let message = C2SReliable::UpdateUserInfo {
            changed: (0..8)
                .map(|index| (format!("key-{index}"), "v".repeat(4096)))
                .collect(),
        };
        channel.queue(&message).unwrap();
        assert!(channel.next_send > 32);

        let first_window = channel.ready_chunks(MonoTime::ZERO);
        assert_eq!(first_window.len(), 32);
        for chunk in &first_window {
            channel.mark_sent(chunk.sequence, MonoTime::ZERO);
        }

        // Chunk 32 remains unsent until an earlier chunk is acknowledged. It must
        // not turn the retransmission deadline into an immediate, spinning wake.
        assert_eq!(
            channel.poll_timeout(),
            Some(MonoTime(Duration::from_millis(100)))
        );

        channel.apply_ack(31, u32::MAX).unwrap();
        assert_eq!(channel.poll_timeout(), Some(MonoTime::ZERO));
        assert_eq!(
            channel
                .ready_chunks(MonoTime::ZERO)
                .first()
                .map(|chunk| chunk.sequence),
            Some(32)
        );
    }
}
