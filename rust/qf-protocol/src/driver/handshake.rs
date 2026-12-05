use std::net::SocketAddr;
use std::time::Duration;

use crate::codec::{PacketHeader, PacketKind, decode_header, encode_header};
use crate::messages::{HandshakeMsg, decode_handshake, encode_handshake};
use crate::types::{MAX_DATAGRAM, MonoTime, ProtocolError};

/// Stateless keyed challenge-cookie generator using SipHash-2-4.
pub struct ChallengeCookie {
    secret: [u8; 16],
}
impl ChallengeCookie {
    pub fn new(secret: [u8; 16]) -> Self {
        Self { secret }
    }
    pub fn generate(
        &self,
        peer: SocketAddr,
        nonce: u64,
        bucket: u64,
    ) -> Result<u64, ProtocolError> {
        if nonce == 0 {
            return Err(ProtocolError::InvalidField("cookie.nonce"));
        }
        let mut bytes = canonical_peer(peer);
        bytes.extend_from_slice(b"qf-cookie-v2");
        bytes.extend_from_slice(&nonce.to_be_bytes());
        bytes.extend_from_slice(&bucket.to_be_bytes());
        let value = siphash24(self.secret, &bytes);
        if value == 0 {
            bytes.extend_from_slice(b"zero-remap");
            let remapped = siphash24(self.secret, &bytes);
            Ok(if remapped == 0 { 1 } else { remapped })
        } else {
            Ok(value)
        }
    }
    pub fn verify(&self, peer: SocketAddr, nonce: u64, bucket: u64, cookie: u64) -> bool {
        if nonce == 0 || cookie == 0 {
            return false;
        }
        let current = self.generate(peer, nonce, bucket).unwrap_or(0);
        let previous = bucket
            .checked_sub(1)
            .and_then(|b| self.generate(peer, nonce, b).ok())
            .unwrap_or(0);
        constant_time_eq(current, cookie) | constant_time_eq(previous, cookie)
    }
}
fn canonical_peer(peer: SocketAddr) -> Vec<u8> {
    let mut out = Vec::with_capacity(32);
    match peer {
        SocketAddr::V4(address) => {
            out.push(4);
            out.extend_from_slice(&address.ip().octets());
            out.extend_from_slice(&address.port().to_be_bytes());
        }
        SocketAddr::V6(address) => {
            out.push(6);
            out.extend_from_slice(&address.ip().octets());
            out.extend_from_slice(&address.port().to_be_bytes());
        }
    }
    out
}
fn constant_time_eq(a: u64, b: u64) -> bool {
    let diff = a ^ b;
    ((diff | diff.wrapping_neg()) >> 63) == 0
}
fn sip_round(v: &mut [u64; 4]) {
    v[0] = v[0].wrapping_add(v[1]);
    v[1] = v[1].rotate_left(13);
    v[1] ^= v[0];
    v[0] = v[0].rotate_left(32);
    v[2] = v[2].wrapping_add(v[3]);
    v[3] = v[3].rotate_left(16);
    v[3] ^= v[2];
    v[0] = v[0].wrapping_add(v[3]);
    v[3] = v[3].rotate_left(21);
    v[3] ^= v[0];
    v[2] = v[2].wrapping_add(v[1]);
    v[1] = v[1].rotate_left(17);
    v[1] ^= v[2];
    v[2] = v[2].rotate_left(32);
}
fn siphash24(key: [u8; 16], data: &[u8]) -> u64 {
    let k0 = u64::from_le_bytes(key[..8].try_into().expect("fixed key"));
    let k1 = u64::from_le_bytes(key[8..].try_into().expect("fixed key"));
    let mut v = [
        0x736f6d6570736575 ^ k0,
        0x646f72616e646f6d ^ k1,
        0x6c7967656e657261 ^ k0,
        0x7465646279746573 ^ k1,
    ];
    let (blocks, tail) = data.as_chunks::<8>();
    for block in blocks {
        let m = u64::from_le_bytes(*block);
        v[3] ^= m;
        sip_round(&mut v);
        sip_round(&mut v);
        v[0] ^= m;
    }
    let mut final_block = (data.len() as u64) << 56;
    for (i, byte) in tail.iter().enumerate() {
        final_block |= u64::from(*byte) << (8 * i);
    }
    v[3] ^= final_block;
    sip_round(&mut v);
    sip_round(&mut v);
    v[0] ^= final_block;
    v[2] ^= 0xff;
    sip_round(&mut v);
    sip_round(&mut v);
    sip_round(&mut v);
    sip_round(&mut v);
    v[0] ^ v[1] ^ v[2] ^ v[3]
}

#[derive(Clone, Debug, PartialEq)]
pub enum HandshakeStatus {
    Hello,
    AwaitingChallenge,
    Connecting,
    AwaitingWelcome,
    Complete(HandshakeMsg),
    Rejected {
        reason: crate::messages::RejectReason,
        message: String,
    },
    TimedOut,
}
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Phase {
    Hello,
    AwaitChallenge,
    Connect,
    AwaitWelcome,
    Complete,
    Rejected,
    TimedOut,
}
/// Caller-clock-driven client hello/challenge/connect state machine.
pub struct ClientHandshake {
    last_now: MonoTime,
    deadline: MonoTime,
    retry_at: MonoTime,
    hello: HandshakeMsg,
    connect: HandshakeMsg,
    nonce: u64,
    phase: Phase,
    welcome: Option<HandshakeMsg>,
    rejection: Option<(crate::messages::RejectReason, String)>,
}
impl ClientHandshake {
    pub fn new(
        now: MonoTime,
        hello: HandshakeMsg,
        connect: HandshakeMsg,
    ) -> Result<Self, ProtocolError> {
        let (nonce, hello_valid) = match &hello {
            HandshakeMsg::Hello { client_nonce, .. } => (*client_nonce, *client_nonce != 0),
            _ => (0, false),
        };
        let connect_valid = matches!(&connect, HandshakeMsg::Connect { client_nonce, server_challenge, .. } if *client_nonce == nonce && *server_challenge != 0);
        if !hello_valid || !connect_valid {
            return Err(ProtocolError::InvalidField("handshake.template"));
        }
        let template_header = PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: 0,
            tick: 0,
        };
        let mut scratch = [0_u8; MAX_DATAGRAM];
        encode_handshake_datagram(template_header, &hello, &mut scratch)?;
        encode_handshake_datagram(template_header, &connect, &mut scratch)?;
        let deadline = now
            .checked_add(Duration::from_secs(5))
            .ok_or(ProtocolError::InvalidField("handshake.time"))?;
        Ok(Self {
            last_now: now,
            deadline,
            retry_at: now,
            hello,
            connect,
            nonce,
            phase: Phase::Hello,
            welcome: None,
            rejection: None,
        })
    }
    pub fn handle(&mut self, now: MonoTime, message: &HandshakeMsg) -> Result<(), ProtocolError> {
        self.check_time(now)?;
        if matches!(
            self.phase,
            Phase::Complete | Phase::Rejected | Phase::TimedOut
        ) {
            return Err(ProtocolError::InvalidField("handshake.phase"));
        }
        let mut scratch = [0_u8; crate::types::MAX_PAYLOAD];
        encode_handshake(message, &mut scratch)?;
        if now.0 >= self.deadline.0 {
            self.phase = Phase::TimedOut;
            self.last_now = now;
            return Err(ProtocolError::InvalidField("handshake.timeout"));
        }
        match message {
            HandshakeMsg::Challenge {
                client_nonce,
                server_challenge,
            } if self.phase == Phase::AwaitChallenge => {
                if *client_nonce != self.nonce || *server_challenge == 0 {
                    return Err(ProtocolError::InvalidField("handshake.challenge"));
                }
                if let HandshakeMsg::Connect {
                    server_challenge: target,
                    ..
                } = &mut self.connect
                {
                    *target = *server_challenge;
                }
                self.phase = Phase::Connect;
                self.retry_at = now;
                self.last_now = now;
                Ok(())
            }
            HandshakeMsg::Welcome { .. } if self.phase == Phase::AwaitWelcome => {
                self.welcome = Some(message.clone());
                self.phase = Phase::Complete;
                self.last_now = now;
                Ok(())
            }
            HandshakeMsg::ConnectRejected {
                client_nonce,
                reason,
                message,
            } if matches!(
                self.phase,
                Phase::AwaitChallenge | Phase::Connect | Phase::AwaitWelcome
            ) =>
            {
                if *client_nonce != self.nonce {
                    return Err(ProtocolError::InvalidField("handshake.nonce"));
                }
                self.rejection = Some((*reason, message.clone()));
                self.phase = Phase::Rejected;
                self.last_now = now;
                Ok(())
            }
            _ => Err(ProtocolError::InvalidField("handshake.phase")),
        }
    }
    pub fn poll_transmit(&mut self, now: MonoTime) -> Result<Option<HandshakeMsg>, ProtocolError> {
        self.check_time(now)?;
        if matches!(
            self.phase,
            Phase::Complete | Phase::Rejected | Phase::TimedOut
        ) {
            self.last_now = now;
            return Ok(None);
        }
        if now.0 >= self.deadline.0 {
            self.phase = Phase::TimedOut;
            self.last_now = now;
            return Ok(None);
        }
        if now.0 < self.retry_at.0 {
            self.last_now = now;
            return Ok(None);
        }
        let msg = match self.phase {
            Phase::Hello | Phase::AwaitChallenge => {
                self.phase = Phase::AwaitChallenge;
                self.hello.clone()
            }
            Phase::Connect | Phase::AwaitWelcome => {
                self.phase = Phase::AwaitWelcome;
                self.connect.clone()
            }
            _ => {
                self.last_now = now;
                return Ok(None);
            }
        };
        self.retry_at = now
            .checked_add(Duration::from_millis(250))
            .ok_or(ProtocolError::InvalidField("handshake.time"))?;
        self.last_now = now;
        Ok(Some(msg))
    }
    pub fn poll_timeout(&self) -> Option<MonoTime> {
        if matches!(
            self.phase,
            Phase::Complete | Phase::Rejected | Phase::TimedOut
        ) {
            None
        } else {
            Some(if self.retry_at.0 < self.deadline.0 {
                self.retry_at
            } else {
                self.deadline
            })
        }
    }
    pub fn status(&self) -> HandshakeStatus {
        match self.phase {
            Phase::Hello => HandshakeStatus::Hello,
            Phase::AwaitChallenge => HandshakeStatus::AwaitingChallenge,
            Phase::Connect => HandshakeStatus::Connecting,
            Phase::AwaitWelcome => HandshakeStatus::AwaitingWelcome,
            Phase::Complete => {
                HandshakeStatus::Complete(self.welcome.clone().expect("complete has welcome"))
            }
            Phase::Rejected => {
                let (reason, message) = self.rejection.clone().expect("rejected has reason");
                HandshakeStatus::Rejected { reason, message }
            }
            Phase::TimedOut => HandshakeStatus::TimedOut,
        }
    }
    pub fn welcome(&self) -> Option<&HandshakeMsg> {
        self.welcome.as_ref()
    }
    pub fn rejection(&self) -> Option<(crate::messages::RejectReason, &str)> {
        self.rejection.as_ref().map(|(r, s)| (*r, s.as_str()))
    }
    fn check_time(&self, now: MonoTime) -> Result<(), ProtocolError> {
        if now.0 < self.last_now.0 {
            return Err(ProtocolError::InvalidField("clock_regression"));
        }
        Ok(())
    }
}

/// Encode a handshake message and header while enforcing token/message binding.
pub fn encode_handshake_datagram(
    header: PacketHeader,
    message: &HandshakeMsg,
    out: &mut [u8; MAX_DATAGRAM],
) -> Result<usize, ProtocolError> {
    let context = if matches!(message, HandshakeMsg::Disconnected { .. }) {
        Some(header.session_token)
    } else {
        None
    };
    validate_handshake_token(&header, message, context)?;
    if header.kind != PacketKind::Handshake {
        return Err(ProtocolError::InvalidField("handshake.kind"));
    }
    let mut payload = [0_u8; crate::types::MAX_PAYLOAD];
    let len = encode_handshake(message, &mut payload)?;
    if len > payload.len() {
        return Err(ProtocolError::OversizeDatagram(
            crate::types::HEADER_LEN + len,
        ));
    }
    let mut actual = header;
    actual.payload_len = len as u16;
    encode_header(&actual, out)?;
    out[crate::types::HEADER_LEN..crate::types::HEADER_LEN + len].copy_from_slice(&payload[..len]);
    Ok(crate::types::HEADER_LEN + len)
}
/// Decode a complete handshake datagram and optionally bind its session token.
pub fn decode_handshake_datagram(
    bytes: &[u8],
    expected_token: Option<u32>,
) -> Result<(PacketHeader, HandshakeMsg), ProtocolError> {
    let header = decode_header(bytes)?;
    if header.kind != PacketKind::Handshake {
        return Err(ProtocolError::InvalidField("handshake.kind"));
    }
    let message = decode_handshake(&bytes[crate::types::HEADER_LEN..])?;
    validate_handshake_token(&header, &message, expected_token)?;
    Ok((header, message))
}
fn validate_handshake_token(
    header: &PacketHeader,
    message: &HandshakeMsg,
    expected: Option<u32>,
) -> Result<(), ProtocolError> {
    let payload_token = match message {
        HandshakeMsg::Hello { .. }
        | HandshakeMsg::Challenge { .. }
        | HandshakeMsg::Connect { .. }
        | HandshakeMsg::ConnectRejected { .. } => 0,
        HandshakeMsg::Welcome { session_token, .. } => session_token.get(),
        HandshakeMsg::Disconnect { session_token, .. } => session_token.get(),
        HandshakeMsg::Disconnected { .. } => expected
            .filter(|v| *v != 0)
            .ok_or(ProtocolError::InvalidField("handshake.expected_token"))?,
    };
    if header.session_token != payload_token {
        return Err(ProtocolError::InvalidField("handshake.token"));
    }
    if let Some(expected) = expected
        && expected != payload_token
    {
        return Err(ProtocolError::InvalidField("handshake.token"));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn siphash_implementation_matches_reference_empty_vector() {
        let key: [u8; 16] = std::array::from_fn(|i| i as u8);
        assert_eq!(siphash24(key, &[]), 0x726f_db47_dd0e_0e31);
    }
    #[test]
    fn cookie_binds_peer_nonce_and_current_or_previous_bucket() {
        let cookie = ChallengeCookie::new([7; 16]);
        let peer: SocketAddr = "127.0.0.1:27910".parse().unwrap();
        let value = cookie.generate(peer, 9, 20).unwrap();
        assert!(cookie.verify(peer, 9, 20, value));
        assert!(cookie.verify(peer, 9, 21, value));
        assert_ne!(value, cookie.generate(peer, 9, 21).unwrap());
        assert_ne!(
            value,
            ChallengeCookie::new([8; 16]).generate(peer, 9, 20).unwrap()
        );
        assert!(!cookie.verify("127.0.0.2:27910".parse().unwrap(), 9, 20, value));
        assert!(!cookie.verify(peer, 10, 20, value));
    }
    fn templates() -> (HandshakeMsg, HandshakeMsg) {
        (
            HandshakeMsg::Hello {
                client_nonce: 55,
                version: crate::types::PROTOCOL_VERSION,
                name: "client".into(),
            },
            HandshakeMsg::Connect {
                client_nonce: 55,
                server_challenge: 1,
                user_info: Vec::new(),
                password: None,
                initial_team: None,
            },
        )
    }
    #[test]
    fn client_handshake_retries_challenges_and_completes_on_welcome() {
        use crate::messages::HandshakeMsg;
        use crate::types::{ClientId, SessionToken, SlotId};
        use std::num::NonZeroU32;
        let (hello, connect) = templates();
        let mut client = ClientHandshake::new(MonoTime::ZERO, hello.clone(), connect).unwrap();
        assert_eq!(client.poll_transmit(MonoTime::ZERO).unwrap(), Some(hello));
        assert!(
            client
                .poll_transmit(MonoTime(Duration::from_millis(100)))
                .unwrap()
                .is_none()
        );
        let wrong = HandshakeMsg::Challenge {
            client_nonce: 56,
            server_challenge: 2,
        };
        assert!(
            client
                .handle(MonoTime(Duration::from_millis(100)), &wrong)
                .is_err()
        );
        assert_eq!(client.status(), HandshakeStatus::AwaitingChallenge);
        client
            .handle(
                MonoTime(Duration::from_millis(100)),
                &HandshakeMsg::Challenge {
                    client_nonce: 55,
                    server_challenge: 88,
                },
            )
            .unwrap();
        let Some(HandshakeMsg::Connect {
            server_challenge, ..
        }) = client
            .poll_transmit(MonoTime(Duration::from_millis(100)))
            .unwrap()
        else {
            panic!("connect expected")
        };
        assert_eq!(server_challenge, 88);
        let welcome = HandshakeMsg::Welcome {
            client_id: ClientId(NonZeroU32::new(4).unwrap()),
            slot: SlotId::new(2).unwrap(),
            session_token: SessionToken(NonZeroU32::new(9).unwrap()),
            sim_hz: 60,
            snapshot_hz: 20,
        };
        client
            .handle(MonoTime(Duration::from_millis(200)), &welcome)
            .unwrap();
        assert_eq!(client.status(), HandshakeStatus::Complete(welcome));
    }
    #[test]
    fn handshake_datagrams_validate_embedded_and_context_tokens() {
        use crate::messages::HandshakeMsg;
        use crate::types::{ClientId, SessionToken};
        use std::num::NonZeroU32;
        let header = PacketHeader {
            kind: PacketKind::Handshake,
            payload_len: 0,
            sequence: 0,
            ack: 0,
            ack_bits: 0,
            session_token: 0,
            tick: 0,
        };
        let mut bytes = [0_u8; MAX_DATAGRAM];
        let hello = HandshakeMsg::Hello {
            client_nonce: 7,
            version: 2,
            name: "x".into(),
        };
        let len = encode_handshake_datagram(header, &hello, &mut bytes).unwrap();
        assert_eq!(
            decode_handshake_datagram(&bytes[..len], Some(0)).unwrap().1,
            hello
        );
        let token = SessionToken(NonZeroU32::new(12).unwrap());
        let welcome = HandshakeMsg::Welcome {
            client_id: ClientId(NonZeroU32::new(3).unwrap()),
            slot: crate::types::SlotId::new(0).unwrap(),
            session_token: token,
            sim_hz: 60,
            snapshot_hz: 20,
        };
        let header = PacketHeader {
            session_token: token.get(),
            ..header
        };
        let len = encode_handshake_datagram(header, &welcome, &mut bytes).unwrap();
        assert!(decode_handshake_datagram(&bytes[..len], Some(11)).is_err());
        assert_eq!(
            decode_handshake_datagram(&bytes[..len], Some(12))
                .unwrap()
                .1,
            welcome
        );
    }
    #[test]
    fn client_handshake_times_out_using_only_the_supplied_clock() {
        let (hello, connect) = templates();
        let mut client = ClientHandshake::new(MonoTime::ZERO, hello, connect).unwrap();
        assert!(
            client
                .poll_transmit(MonoTime(Duration::from_secs(5)))
                .unwrap()
                .is_none()
        );
        assert_eq!(client.status(), HandshakeStatus::TimedOut);
        assert_eq!(client.poll_timeout(), None);
    }

    #[test]
    fn terminal_handshake_states_survive_the_deadline() {
        let (hello, connect) = templates();
        let welcome = crate::messages::HandshakeMsg::Welcome {
            client_id: crate::types::ClientId(std::num::NonZeroU32::new(2).unwrap()),
            slot: crate::types::SlotId::new(0).unwrap(),
            session_token: crate::types::SessionToken(std::num::NonZeroU32::new(3).unwrap()),
            sim_hz: 60,
            snapshot_hz: 20,
        };
        let mut completed =
            ClientHandshake::new(MonoTime::ZERO, hello.clone(), connect.clone()).unwrap();
        completed.poll_transmit(MonoTime::ZERO).unwrap();
        completed
            .handle(
                MonoTime::ZERO,
                &HandshakeMsg::Challenge {
                    client_nonce: 55,
                    server_challenge: 8,
                },
            )
            .unwrap();
        completed.poll_transmit(MonoTime::ZERO).unwrap();
        completed.handle(MonoTime::ZERO, &welcome).unwrap();
        assert!(
            completed
                .poll_transmit(MonoTime(Duration::from_secs(6)))
                .unwrap()
                .is_none()
        );
        assert_eq!(completed.status(), HandshakeStatus::Complete(welcome));

        let mut rejected = ClientHandshake::new(MonoTime::ZERO, hello, connect).unwrap();
        rejected.poll_transmit(MonoTime::ZERO).unwrap();
        rejected
            .handle(
                MonoTime::ZERO,
                &HandshakeMsg::ConnectRejected {
                    client_nonce: 55,
                    reason: crate::messages::RejectReason::BadPassword,
                    message: "no".into(),
                },
            )
            .unwrap();
        rejected
            .poll_transmit(MonoTime(Duration::from_secs(6)))
            .unwrap();
        assert!(matches!(
            rejected.status(),
            HandshakeStatus::Rejected { .. }
        ));
    }

    #[test]
    fn constructor_enforces_the_actual_handshake_datagram_mtu() {
        let (_, connect) = templates();
        let fitting = HandshakeMsg::Hello {
            client_nonce: 55,
            version: crate::types::PROTOCOL_VERSION,
            name: "x".repeat(1160),
        };
        ClientHandshake::new(MonoTime::ZERO, fitting, connect.clone()).unwrap();
        let oversized = HandshakeMsg::Hello {
            client_nonce: 55,
            version: crate::types::PROTOCOL_VERSION,
            name: "x".repeat(1161),
        };
        assert!(matches!(
            ClientHandshake::new(MonoTime::ZERO, oversized, connect),
            Err(ProtocolError::BufferFull)
        ));
    }
}
