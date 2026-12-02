//! Deterministic, bounded, sans-I/O wire protocol for qfusion sessions.
//!
//! Version 2 uses explicit, stable one-byte discriminants and big-endian integers
//! and IEEE-754 `f32` bit patterns. Encoders reject non-finite floats and invalid
//! values rather than normalizing or silently clamping them. Decoders reject
//! unknown tags, malformed lengths, invalid UTF-8, and trailing bytes.
//!
//! Datagrams are limited to 1,200 bytes including the 28-byte header (at most
//! 1,172 payload bytes). Reliable messages are limited to 65,536 bytes; strings
//! to 4,096 UTF-8 bytes; collections to 1,024 elements; player slots to 64; and
//! user-command batches to one through four commands. Snapshot fragmentation is
//! limited to four datagrams. Individual structures may impose stricter limits.
//! Lengths and counts are checked before slicing, arithmetic, or allocation.
//! Session payload flag bits 0 and 1 mark packet/reliable ACK fields as valid;
//! bit 2 (`SESSION_FLAG_FROM_SERVER`) identifies server-originated datagrams,
//! while bits 3–7 are reserved and must be zero. Client-to-server endpoints
//! clear this direction bit, and server-to-client endpoints and standalone
//! snapshot datagrams set it. Receivers reject reserved bits and direction
//! mismatches before mutating session state.
//!
//! This crate performs no socket I/O and consults no ambient clock. Time-dependent
//! session operations receive caller-supplied monotonic timestamps, making the
//! protocol logic deterministic and suitable for in-memory testing. Callers own
//! transport, peer binding, and scheduling; protocol validation does not provide
//! cryptographic authentication.

/// Session payload flag identifying datagrams sent from server to client.
pub const SESSION_FLAG_FROM_SERVER: u8 = 0x04;

pub mod codec;
pub mod driver;
pub mod messages;
pub mod sim_codec;
pub mod types;

pub use codec::{PacketHeader, PacketKind, decode_header, encode_header};
pub use driver::*;
pub use messages::*;
pub use types::*;
