//! UDP networking primitives and deterministic simulation for the standalone proof of
//! concept.
//!
//! This crate is intentionally small: [`crate::protocol`] owns datagram framing and validation,
//! while [`crate::simulation`] owns the authoritative one-tick state transition used by the
//! example server. It does not provide a general transport, socket abstraction, reliable
//! delivery, interpolation, or rollback system.
//!
//! The wire format is versioned, uses network byte order for integer fields, and limits
//! packets to [`crate::protocol::MAX_DATAGRAM`] bytes. Packet sequences are 32-bit counters;
//! [`crate::protocol::sequence_is_newer`] uses unsigned wrapping semantics and considers a
//! distant sequence stale rather than treating ordinary integer order as sufficient.
//!
//! # Example
//!
//! Encode and decode a snapshot without requiring a socket:
//!
//! ```
//! use qfusion_networking_poc::protocol::{
//!     decode, encode, Message, Packet,
//! };
//!
//! let packet = Packet {
//!     sequence: 7,
//!     tick: 42,
//!     message: Message::Snapshot {
//!         client_id: 1,
//!         acknowledged_input: 6,
//!         x: 100,
//!         y: -25,
//!     },
//! };
//! let wire = encode(&packet).unwrap();
//! assert_eq!(decode(&wire).unwrap(), packet);
//! ```
//!
//! Run the packaged binary as `net-poc server` or `net-poc mock-client`; the binary is a
//! practical client/server harness for exercising this library format.

/// Datagram encoding, decoding, framing, and sequence-number helpers.
pub mod protocol;

/// The small authoritative simulation advanced once per server tick.
pub mod simulation;
