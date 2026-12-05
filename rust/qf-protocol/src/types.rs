//! Protocol constants, validated wire witness types, and sequence helpers.

use std::error::Error;
use std::fmt;
use std::num::NonZeroU32;
use std::time::Duration;

pub const PROTOCOL_MAGIC: [u8; 4] = *b"QFNP";
/// Canonical QF network protocol version. Version 3 adds attributed movement and trigger events,
/// directed actual-damage feedback, and recipient-specific hit confirmation. Older wire layouts
/// are intentionally rejected rather than being misread as the new event contract.
pub const PROTOCOL_VERSION: u8 = 3;
pub const HEADER_LEN: usize = 28;
pub const MAX_DATAGRAM: usize = 1200;
pub const MAX_PAYLOAD: usize = MAX_DATAGRAM - HEADER_LEN;
pub const MAX_SLOTS: u8 = 64;
pub const MAX_USERCMD_BATCH: usize = 4;
pub const MAX_SNAPSHOT_FRAGMENTS: u8 = 4;
pub const MAX_RELIABLE_MESSAGE: usize = 65536;
/// Maximum reliable payload carried by one ordered chunk.
pub const MAX_RELIABLE_CHUNK_DATA: usize = 900;
/// Maximum encoded event message size produced by the reliable event packer.
pub const MAX_RELIABLE_EVENT_BATCH_BYTES: usize = MAX_RELIABLE_CHUNK_DATA;
/// Maximum input event count accepted by one tick's event splitter.
pub const MAX_RELIABLE_EVENTS_PER_TICK: usize = 256;
/// Hard limit on outstanding messages, including messages not yet acknowledged.
pub const MAX_RELIABLE_PENDING_MESSAGES: usize = 256;
/// Hard byte budget for outstanding encoded reliable messages.
pub const MAX_RELIABLE_PENDING_BYTES: usize = 1024 * 1024;
/// Hard byte budget for completed but not yet consumed inbound reliable messages.
pub const MAX_RELIABLE_INCOMING_BYTES: usize = 1024 * 1024;
/// Cosmetic traffic may use only this share, reserving room for critical messages.
pub const MAX_RELIABLE_COSMETIC_MESSAGES: usize = 192;
/// Cosmetic traffic may use only this byte share, reserving room for critical messages.
pub const MAX_RELIABLE_COSMETIC_BYTES: usize = 768 * 1024;
pub const MAX_FRAGMENT_DATA: usize = 1153;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct ClientId(pub NonZeroU32);

impl ClientId {
    pub fn get(self) -> u32 {
        self.0.get()
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct SessionToken(pub NonZeroU32);

impl SessionToken {
    pub fn get(self) -> u32 {
        self.0.get()
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct SpawnCount(pub NonZeroU32);

impl SpawnCount {
    pub fn get(self) -> u32 {
        self.0.get()
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct SlotId(u8);

impl SlotId {
    pub fn new(slot: u8) -> Result<Self, ProtocolError> {
        if slot < MAX_SLOTS {
            Ok(Self(slot))
        } else {
            Err(ProtocolError::InvalidField("slot"))
        }
    }

    pub fn as_u8(self) -> u8 {
        self.0
    }

    pub fn as_usize(self) -> usize {
        usize::from(self.0)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct MonoTime(pub Duration);

impl MonoTime {
    pub const ZERO: Self = Self(Duration::ZERO);

    pub fn saturating_sub(self, other: Self) -> Duration {
        self.0.saturating_sub(other.0)
    }

    pub fn checked_add(self, duration: Duration) -> Option<Self> {
        self.0.checked_add(duration).map(Self)
    }

    pub fn as_millis(self) -> u128 {
        self.0.as_millis()
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct BoundedDatagram {
    bytes: [u8; MAX_DATAGRAM],
    len: usize,
}

impl BoundedDatagram {
    pub fn from_slice(bytes: &[u8]) -> Result<Self, ProtocolError> {
        if bytes.len() > MAX_DATAGRAM {
            return Err(ProtocolError::OversizeDatagram(bytes.len()));
        }
        if bytes.len() < HEADER_LEN {
            return Err(ProtocolError::Truncated);
        }

        let mut owned = [0_u8; MAX_DATAGRAM];
        owned[..bytes.len()].copy_from_slice(bytes);
        Ok(Self {
            bytes: owned,
            len: bytes.len(),
        })
    }

    pub fn as_slice(&self) -> &[u8] {
        &self.bytes[..self.len]
    }
}

/// Delivery class used only for admission budgeting; all accepted messages retain FIFO order.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReliableClass {
    /// Commands, state transitions, combat feedback, and other data callers must not discard.
    Critical,
    /// Presentation-only events that callers may explicitly coalesce or drop after backpressure.
    Cosmetic,
}

/// Result of a bounded reliable admission attempt.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReliableAdmission {
    /// The complete message was enqueued atomically.
    Queued,
    /// No bytes or sequence numbers were consumed; caller must retry or apply an explicit policy.
    Backpressure,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ProtocolError {
    OversizeDatagram(usize),
    Truncated,
    BadMagic([u8; 4]),
    UnsupportedVersion(u8),
    InvalidPacketKind(u8),
    PayloadLengthMismatch { declared: usize, actual: usize },
    InvalidField(&'static str),
    BufferFull,
    TooManyFragments(u8),
}

impl fmt::Display for ProtocolError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::OversizeDatagram(size) => write!(f, "datagram is oversize: {size} bytes"),
            Self::Truncated => f.write_str("truncated protocol data"),
            Self::BadMagic(magic) => write!(f, "bad protocol magic: {magic:?}"),
            Self::UnsupportedVersion(version) => {
                write!(f, "unsupported protocol version: {version}")
            }
            Self::InvalidPacketKind(kind) => {
                write!(f, "invalid packet kind: {kind}")
            }
            Self::PayloadLengthMismatch { declared, actual } => write!(
                f,
                "payload length mismatch: declared {declared} bytes, actual {actual} bytes"
            ),
            Self::InvalidField(field) => write!(f, "invalid protocol field: {field}"),
            Self::BufferFull => f.write_str("protocol buffer is full"),
            Self::TooManyFragments(count) => {
                write!(f, "too many snapshot fragments: {count}")
            }
        }
    }
}

impl Error for ProtocolError {}

/// RFC 1982 serial-number comparison for a 32-bit sequence space.
pub fn sequence_is_newer(candidate: u32, current: u32) -> bool {
    let distance = candidate.wrapping_sub(current);
    distance != 0 && distance < 0x8000_0000
}

/// Updates a 32-packet ACK window and reports whether `remote_seq` is new.
///
/// The latest sequence is stored separately. Distances 1 through 31 shift the
/// existing mask and retain the previous latest at distance minus one. Distance
/// 32 records only bit 31; larger and half-range distances do not retain any
/// old ACK mask. Older packets record bits 0 through 31 from newest.
pub fn update_ack_window(remote_seq: u32, last_ack: &mut Option<u32>, ack_bits: &mut u32) -> bool {
    let Some(latest) = *last_ack else {
        *last_ack = Some(remote_seq);
        *ack_bits = 0;
        return true;
    };

    if remote_seq == latest {
        return false;
    }

    let forward = remote_seq.wrapping_sub(latest);
    if forward != 0 && forward < 0x8000_0000 {
        match forward {
            1..=31 => {
                *ack_bits = ack_bits.wrapping_shl(forward);
                *ack_bits |= 1_u32 << (forward - 1);
                *last_ack = Some(remote_seq);
                true
            }
            32 => {
                *ack_bits = 1_u32 << 31;
                *last_ack = Some(remote_seq);
                true
            }
            _ => {
                *ack_bits = 0;
                *last_ack = Some(remote_seq);
                true
            }
        }
    } else {
        let backward = latest.wrapping_sub(remote_seq);
        if backward != 0 && backward <= 32 {
            let bit = backward - 1;
            let mask = 1_u32 << bit;
            if *ack_bits & mask != 0 {
                false
            } else {
                *ack_bits |= mask;
                true
            }
        } else {
            false
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn sequence_numbers_wrap_and_observe_rfc1982_half_range() {
        assert!(sequence_is_newer(0, u32::MAX));
        assert!(sequence_is_newer(u32::MAX, u32::MAX - 1));
        assert!(!sequence_is_newer(0x8000_0000, 0));
        assert!(!sequence_is_newer(0, 0));
        assert!(!sequence_is_newer(0, 1));
        assert!(!sequence_is_newer(0x7fff_ffff, u32::MAX));
        assert!(!sequence_is_newer(0x8000_0000, 0x8000_0000));
    }

    #[test]
    fn ack_window_handles_equal_out_of_order_duplicate_and_half_range() {
        let mut last = Some(100_u32);
        let mut bits = 0_u32;

        assert!(!update_ack_window(100, &mut last, &mut bits));
        assert_eq!(last, Some(100));

        assert!(update_ack_window(99, &mut last, &mut bits));
        assert_eq!(last, Some(100));
        assert_eq!(bits, 1);
        assert!(!update_ack_window(99, &mut last, &mut bits));

        let mut older_last = Some(132_u32);
        let mut older_bits = 0_u32;
        assert!(update_ack_window(100, &mut older_last, &mut older_bits));
        assert_eq!(older_last, Some(132));
        assert_eq!(older_bits, 1_u32 << 31);
        assert!(!update_ack_window(100, &mut older_last, &mut older_bits));
        assert!(!update_ack_window(99, &mut older_last, &mut older_bits));
        assert_eq!(older_bits, 1_u32 << 31);

        let mut first_last = None;
        let mut first_bits = 0xffff_ffff;
        assert!(update_ack_window(0, &mut first_last, &mut first_bits));
        assert_eq!(first_last, Some(0));
        assert_eq!(first_bits, 0);

        let mut half_last = Some(0_u32);
        let mut half_bits = 0_u32;
        assert!(!update_ack_window(
            0x8000_0000,
            &mut half_last,
            &mut half_bits
        ));
        assert_eq!(half_last, Some(0));
        assert_eq!(half_bits, 0);

        let mut ambiguous_last = Some(0_u32);
        let mut ambiguous_bits = 0_u32;
        assert!(!update_ack_window(
            0x8000_0001,
            &mut ambiguous_last,
            &mut ambiguous_bits
        ));
        assert_eq!(ambiguous_last, Some(0));
    }

    #[test]
    fn ack_window_marks_new_distances_31_32_and_33() {
        let mut last = Some(100_u32);
        let mut bits = 0_u32;
        assert!(update_ack_window(131, &mut last, &mut bits));
        assert_eq!(last, Some(131));
        assert_eq!(bits, 1_u32 << 30);

        let mut last = Some(100_u32);
        let mut bits = 0_u32;
        assert!(update_ack_window(132, &mut last, &mut bits));
        assert_eq!(last, Some(132));
        assert_eq!(bits, 1_u32 << 31);

        let mut last = Some(100_u32);
        let mut bits = 0xffff_ffff;
        assert!(update_ack_window(133, &mut last, &mut bits));
        assert_eq!(last, Some(133));
        assert_eq!(bits, 0);
    }

    #[test]
    fn ack_window_wraps_across_u32_max() {
        let mut last = Some(u32::MAX);
        let mut bits = 0_u32;
        assert!(update_ack_window(0, &mut last, &mut bits));
        assert_eq!(last, Some(0));
        assert_eq!(bits, 1);

        let mut last = Some(u32::MAX);
        let mut bits = 0_u32;
        assert!(update_ack_window(u32::MAX - 1, &mut last, &mut bits));
        assert_eq!(last, Some(u32::MAX));
        assert_eq!(bits, 1);
        assert!(!update_ack_window(u32::MAX - 1, &mut last, &mut bits));

        let mut last = Some(31_u32);
        let mut bits = 0_u32;
        assert!(update_ack_window(u32::MAX, &mut last, &mut bits));
        assert_eq!(last, Some(31));
        assert_eq!(bits, 1_u32 << 31);
        assert!(!update_ack_window(u32::MAX, &mut last, &mut bits));
    }

    #[test]
    fn slot_id_accepts_63_and_rejects_64() {
        assert_eq!(SlotId::new(63).unwrap().as_u8(), 63);
        assert_eq!(SlotId::new(63).unwrap().as_usize(), 63);
        assert_eq!(SlotId::new(64), Err(ProtocolError::InvalidField("slot")));
    }

    #[test]
    fn bounded_datagram_accepts_header_max_and_rejects_bounds() {
        let short = [0_u8; HEADER_LEN - 1];
        assert_eq!(
            BoundedDatagram::from_slice(&short),
            Err(ProtocolError::Truncated)
        );

        let header = [0_u8; HEADER_LEN];
        let bounded = BoundedDatagram::from_slice(&header).unwrap();
        assert_eq!(bounded.as_slice().len(), HEADER_LEN);

        let max = [0_u8; MAX_DATAGRAM];
        let bounded = BoundedDatagram::from_slice(&max).unwrap();
        assert_eq!(bounded.as_slice().len(), MAX_DATAGRAM);

        let oversize = [0_u8; MAX_DATAGRAM + 1];
        assert_eq!(
            BoundedDatagram::from_slice(&oversize),
            Err(ProtocolError::OversizeDatagram(MAX_DATAGRAM + 1))
        );
    }

    #[test]
    fn mono_time_saturates_subtracts_and_overflows_checked_add() {
        let later = MonoTime(Duration::from_millis(150));
        let earlier = MonoTime(Duration::from_millis(100));
        assert_eq!(later.saturating_sub(earlier), Duration::from_millis(50));
        assert_eq!(earlier.saturating_sub(later), Duration::ZERO);
        assert_eq!(later.as_millis(), 150);

        let maximum = MonoTime(Duration::MAX);
        assert_eq!(maximum.checked_add(Duration::from_nanos(1)), None);
        assert_eq!(
            MonoTime::ZERO.checked_add(Duration::from_millis(25)),
            Some(MonoTime(Duration::from_millis(25)))
        );
    }

    #[test]
    fn witness_values_return_their_nonzero_numbers() {
        let client = ClientId(NonZeroU32::new(7).unwrap());
        let token = SessionToken(NonZeroU32::new(11).unwrap());
        let spawn = SpawnCount(NonZeroU32::new(13).unwrap());
        assert_eq!(client.get(), 7);
        assert_eq!(token.get(), 11);
        assert_eq!(spawn.get(), 13);
    }
}
