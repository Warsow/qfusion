use std::num::NonZeroU32;

use qf_sim::combat::Team;

use crate::codec::{WireReader, WireWriter};
use crate::types::{ClientId, MAX_RELIABLE_MESSAGE, ProtocolError, SessionToken, SlotId};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RejectReason {
    VersionMismatch,
    BadPassword,
    ServerFull,
    InvalidRequest,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DisconnectReason {
    ClientQuit,
    Kicked,
    ServerShutdown,
    Timeout,
    ProtocolViolation,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum HandshakeMsg {
    Hello {
        client_nonce: u64,
        version: u8,
        name: String,
    },
    Challenge {
        client_nonce: u64,
        server_challenge: u64,
    },
    Connect {
        client_nonce: u64,
        server_challenge: u64,
        user_info: Vec<(String, String)>,
        password: Option<String>,
        initial_team: Option<Team>,
    },
    Welcome {
        client_id: ClientId,
        slot: SlotId,
        session_token: SessionToken,
        sim_hz: u16,
        snapshot_hz: u16,
    },
    ConnectRejected {
        client_nonce: u64,
        reason: RejectReason,
        message: String,
    },
    Disconnect {
        client_id: ClientId,
        session_token: SessionToken,
    },
    Disconnected {
        client_id: ClientId,
        reason: DisconnectReason,
        message: String,
    },
}

fn invalid(field: &'static str) -> ProtocolError {
    ProtocolError::InvalidField(field)
}

fn write_pairs(w: &mut WireWriter<'_>, pairs: &[(String, String)]) -> Result<(), ProtocolError> {
    if pairs.len() > 1024 {
        return Err(invalid("collection_length"));
    }
    let count = u16::try_from(pairs.len()).map_err(|_| invalid("collection_length"))?;
    w.write_u16(count)?;
    for (key, value) in pairs {
        w.write_str(key)?;
        w.write_str(value)?;
    }
    Ok(())
}

fn read_pairs(r: &mut WireReader<'_>) -> Result<Vec<(String, String)>, ProtocolError> {
    let count = usize::from(r.read_u16()?);
    if count > 1024 || count > r.remaining() / 4 {
        return Err(invalid("collection_length"));
    }
    let mut pairs = Vec::with_capacity(count);
    for _ in 0..count {
        pairs.push((r.read_str()?.to_owned(), r.read_str()?.to_owned()));
    }
    Ok(pairs)
}

fn write_option_string(
    w: &mut WireWriter<'_>,
    value: &Option<String>,
) -> Result<(), ProtocolError> {
    match value {
        None => w.write_u8(0),
        Some(value) => {
            w.write_u8(1)?;
            w.write_str(value)
        }
    }
}

fn read_option_string(r: &mut WireReader<'_>) -> Result<Option<String>, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(None),
        1 => Ok(Some(r.read_str()?.to_owned())),
        _ => Err(invalid("option_string")),
    }
}

fn write_option_team(w: &mut WireWriter<'_>, value: Option<Team>) -> Result<(), ProtocolError> {
    match value {
        None => w.write_u8(0),
        Some(team) => {
            w.write_u8(1)?;
            crate::sim_codec::write_team(w, &team)
        }
    }
}

fn read_option_team(r: &mut WireReader<'_>) -> Result<Option<Team>, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(None),
        1 => Ok(Some(crate::sim_codec::read_team(r)?)),
        _ => Err(invalid("option_team")),
    }
}

fn nonzero_u32(value: u32, field: &'static str) -> Result<NonZeroU32, ProtocolError> {
    NonZeroU32::new(value).ok_or_else(|| invalid(field))
}

fn write_reason(w: &mut WireWriter<'_>, value: RejectReason) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        RejectReason::VersionMismatch => 0,
        RejectReason::BadPassword => 1,
        RejectReason::ServerFull => 2,
        RejectReason::InvalidRequest => 3,
    })
}

fn read_reject_reason(r: &mut WireReader<'_>) -> Result<RejectReason, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(RejectReason::VersionMismatch),
        1 => Ok(RejectReason::BadPassword),
        2 => Ok(RejectReason::ServerFull),
        3 => Ok(RejectReason::InvalidRequest),
        _ => Err(invalid("reject_reason")),
    }
}

fn write_disconnect_reason(
    w: &mut WireWriter<'_>,
    value: DisconnectReason,
) -> Result<(), ProtocolError> {
    w.write_u8(match value {
        DisconnectReason::ClientQuit => 0,
        DisconnectReason::Kicked => 1,
        DisconnectReason::ServerShutdown => 2,
        DisconnectReason::Timeout => 3,
        DisconnectReason::ProtocolViolation => 4,
    })
}

fn read_disconnect_reason(r: &mut WireReader<'_>) -> Result<DisconnectReason, ProtocolError> {
    match r.read_u8()? {
        0 => Ok(DisconnectReason::ClientQuit),
        1 => Ok(DisconnectReason::Kicked),
        2 => Ok(DisconnectReason::ServerShutdown),
        3 => Ok(DisconnectReason::Timeout),
        4 => Ok(DisconnectReason::ProtocolViolation),
        _ => Err(invalid("disconnect_reason")),
    }
}

pub fn encode_handshake(msg: &HandshakeMsg, out: &mut [u8]) -> Result<usize, ProtocolError> {
    let capacity = out.len().min(MAX_RELIABLE_MESSAGE);
    let mut w = WireWriter::new(&mut out[..capacity]);
    match msg {
        HandshakeMsg::Hello {
            client_nonce,
            version,
            name,
        } => {
            if *client_nonce == 0 {
                return Err(invalid("client_nonce"));
            }
            w.write_u8(0)?;
            w.write_u64(*client_nonce)?;
            w.write_u8(*version)?;
            w.write_str(name)?;
        }
        HandshakeMsg::Challenge {
            client_nonce,
            server_challenge,
        } => {
            if *client_nonce == 0 || *server_challenge == 0 {
                return Err(invalid("challenge"));
            }
            w.write_u8(1)?;
            w.write_u64(*client_nonce)?;
            w.write_u64(*server_challenge)?;
        }
        HandshakeMsg::Connect {
            client_nonce,
            server_challenge,
            user_info,
            password,
            initial_team,
        } => {
            if *client_nonce == 0 || *server_challenge == 0 {
                return Err(invalid("challenge"));
            }
            w.write_u8(2)?;
            w.write_u64(*client_nonce)?;
            w.write_u64(*server_challenge)?;
            write_pairs(&mut w, user_info)?;
            write_option_string(&mut w, password)?;
            write_option_team(&mut w, *initial_team)?;
        }
        HandshakeMsg::Welcome {
            client_id,
            slot,
            session_token,
            sim_hz,
            snapshot_hz,
        } => {
            if *sim_hz == 0 || *snapshot_hz == 0 {
                return Err(invalid("welcome_rate"));
            }
            w.write_u8(3)?;
            w.write_u32(client_id.get())?;
            w.write_u8(slot.as_u8())?;
            w.write_u32(session_token.get())?;
            w.write_u16(*sim_hz)?;
            w.write_u16(*snapshot_hz)?;
        }
        HandshakeMsg::ConnectRejected {
            client_nonce,
            reason,
            message,
        } => {
            if *client_nonce == 0 {
                return Err(invalid("client_nonce"));
            }
            w.write_u8(4)?;
            w.write_u64(*client_nonce)?;
            write_reason(&mut w, *reason)?;
            w.write_str(message)?;
        }
        HandshakeMsg::Disconnect {
            client_id,
            session_token,
        } => {
            w.write_u8(5)?;
            w.write_u32(client_id.get())?;
            w.write_u32(session_token.get())?;
        }
        HandshakeMsg::Disconnected {
            client_id,
            reason,
            message,
        } => {
            w.write_u8(6)?;
            w.write_u32(client_id.get())?;
            write_disconnect_reason(&mut w, *reason)?;
            w.write_str(message)?;
        }
    }
    let len = w.position();
    if len > MAX_RELIABLE_MESSAGE {
        return Err(invalid("message_length"));
    }
    Ok(len)
}

pub fn decode_handshake(bytes: &[u8]) -> Result<HandshakeMsg, ProtocolError> {
    if bytes.len() > MAX_RELIABLE_MESSAGE {
        return Err(invalid("message_length"));
    }
    let mut r = WireReader::new(bytes);
    let msg = match r.read_u8()? {
        0 => {
            let client_nonce = r.read_u64()?;
            if client_nonce == 0 {
                return Err(invalid("client_nonce"));
            }
            HandshakeMsg::Hello {
                client_nonce,
                version: r.read_u8()?,
                name: r.read_str()?.to_owned(),
            }
        }
        1 => {
            let client_nonce = r.read_u64()?;
            let server_challenge = r.read_u64()?;
            if client_nonce == 0 || server_challenge == 0 {
                return Err(invalid("challenge"));
            }
            HandshakeMsg::Challenge {
                client_nonce,
                server_challenge,
            }
        }
        2 => {
            let client_nonce = r.read_u64()?;
            let server_challenge = r.read_u64()?;
            if client_nonce == 0 || server_challenge == 0 {
                return Err(invalid("challenge"));
            }
            HandshakeMsg::Connect {
                client_nonce,
                server_challenge,
                user_info: read_pairs(&mut r)?,
                password: read_option_string(&mut r)?,
                initial_team: read_option_team(&mut r)?,
            }
        }
        3 => {
            let client_id = ClientId(nonzero_u32(r.read_u32()?, "client_id")?);
            let slot = SlotId::new(r.read_u8()?)?;
            let session_token = SessionToken(nonzero_u32(r.read_u32()?, "session_token")?);
            let sim_hz = r.read_u16()?;
            let snapshot_hz = r.read_u16()?;
            if sim_hz == 0 || snapshot_hz == 0 {
                return Err(invalid("welcome_rate"));
            }
            HandshakeMsg::Welcome {
                client_id,
                slot,
                session_token,
                sim_hz,
                snapshot_hz,
            }
        }
        4 => {
            let client_nonce = r.read_u64()?;
            if client_nonce == 0 {
                return Err(invalid("client_nonce"));
            }
            HandshakeMsg::ConnectRejected {
                client_nonce,
                reason: read_reject_reason(&mut r)?,
                message: r.read_str()?.to_owned(),
            }
        }
        5 => HandshakeMsg::Disconnect {
            client_id: ClientId(nonzero_u32(r.read_u32()?, "client_id")?),
            session_token: SessionToken(nonzero_u32(r.read_u32()?, "session_token")?),
        },
        6 => HandshakeMsg::Disconnected {
            client_id: ClientId(nonzero_u32(r.read_u32()?, "client_id")?),
            reason: read_disconnect_reason(&mut r)?,
            message: r.read_str()?.to_owned(),
        },
        _ => return Err(invalid("handshake_tag")),
    };
    r.finish()?;
    Ok(msg)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn client() -> ClientId {
        ClientId(NonZeroU32::new(17).unwrap())
    }
    fn token() -> SessionToken {
        SessionToken(NonZeroU32::new(23).unwrap())
    }

    fn roundtrip(msg: HandshakeMsg) {
        let mut bytes = vec![0_u8; 8192];
        let len = encode_handshake(&msg, &mut bytes).unwrap();
        assert_eq!(decode_handshake(&bytes[..len]).unwrap(), msg);
    }

    #[test]
    fn every_handshake_message_variant_roundtrips_with_stable_tag() {
        let messages = [
            HandshakeMsg::Hello {
                client_nonce: 1,
                version: 2,
                name: "player".into(),
            },
            HandshakeMsg::Challenge {
                client_nonce: 1,
                server_challenge: 2,
            },
            HandshakeMsg::Connect {
                client_nonce: 1,
                server_challenge: 2,
                user_info: vec![("name".into(), "a".into()), ("skin".into(), "b".into())],
                password: Some("secret".into()),
                initial_team: Some(Team::Beta),
            },
            HandshakeMsg::Welcome {
                client_id: client(),
                slot: SlotId::new(3).unwrap(),
                session_token: token(),
                sim_hz: 60,
                snapshot_hz: 20,
            },
            HandshakeMsg::ConnectRejected {
                client_nonce: 3,
                reason: RejectReason::InvalidRequest,
                message: "no".into(),
            },
            HandshakeMsg::Disconnect {
                client_id: client(),
                session_token: token(),
            },
            HandshakeMsg::Disconnected {
                client_id: client(),
                reason: DisconnectReason::Timeout,
                message: "bye".into(),
            },
        ];
        for (tag, msg) in messages.into_iter().enumerate() {
            let mut bytes = vec![0_u8; 8192];
            let len = encode_handshake(&msg, &mut bytes).unwrap();
            assert_eq!(bytes[0], tag as u8);
            assert_eq!(decode_handshake(&bytes[..len]).unwrap(), msg);
        }
    }

    #[test]
    fn handshake_validates_nonzero_witnesses_options_lengths_and_trailing_bytes() {
        let mut bytes = [0_u8; 128];
        assert_eq!(
            encode_handshake(
                &HandshakeMsg::Hello {
                    client_nonce: 0,
                    version: 2,
                    name: String::new()
                },
                &mut bytes
            ),
            Err(ProtocolError::InvalidField("client_nonce"))
        );
        let mut bad_welcome = vec![3, 0, 0, 0, 0, 0, 0, 0, 23, 0, 0, 20, 0, 1];
        assert!(decode_handshake(&bad_welcome).is_err());
        bad_welcome[4] = 1;
        assert!(decode_handshake(&bad_welcome).is_ok());
        bad_welcome[12..14].copy_from_slice(&0_u16.to_be_bytes());
        assert!(decode_handshake(&bad_welcome).is_err());

        let valid_connect = HandshakeMsg::Connect {
            client_nonce: 1,
            server_challenge: 2,
            user_info: vec![],
            password: None,
            initial_team: None,
        };
        let connect_len = encode_handshake(&valid_connect, &mut bytes).unwrap();
        assert_eq!(
            decode_handshake(&bytes[..connect_len]).unwrap(),
            valid_connect
        );
        bytes[19] = 9;
        assert!(decode_handshake(&bytes[..connect_len]).is_err());

        let msg = HandshakeMsg::Hello {
            client_nonce: 9,
            version: 2,
            name: String::new(),
        };
        let len = encode_handshake(&msg, &mut bytes).unwrap();
        let mut trailing = bytes[..len].to_vec();
        trailing.push(0);
        assert!(decode_handshake(&trailing).is_err());
        assert_eq!(decode_handshake(&bytes[..1]), Err(ProtocolError::Truncated));
    }

    #[test]
    fn reason_discriminants_are_stable_for_all_values() {
        let mut bytes = [0_u8; 1];
        for (tag, reason) in [
            RejectReason::VersionMismatch,
            RejectReason::BadPassword,
            RejectReason::ServerFull,
            RejectReason::InvalidRequest,
        ]
        .into_iter()
        .enumerate()
        {
            {
                let mut writer = WireWriter::new(&mut bytes);
                write_reason(&mut writer, reason).unwrap();
            }
            assert_eq!(bytes[0], tag as u8);
            assert_eq!(
                read_reject_reason(&mut WireReader::new(&bytes)).unwrap(),
                reason
            );
        }
        for (tag, reason) in [
            DisconnectReason::ClientQuit,
            DisconnectReason::Kicked,
            DisconnectReason::ServerShutdown,
            DisconnectReason::Timeout,
            DisconnectReason::ProtocolViolation,
        ]
        .into_iter()
        .enumerate()
        {
            {
                let mut writer = WireWriter::new(&mut bytes);
                write_disconnect_reason(&mut writer, reason).unwrap();
            }
            assert_eq!(bytes[0], tag as u8);
            assert_eq!(
                read_disconnect_reason(&mut WireReader::new(&bytes)).unwrap(),
                reason
            );
        }
    }
    #[test]
    fn option_values_encode_none_and_some_with_sequential_tags() {
        let mut bytes = [0_u8; 64];
        let none = HandshakeMsg::Connect {
            client_nonce: 1,
            server_challenge: 2,
            user_info: vec![],
            password: None,
            initial_team: None,
        };
        let len = encode_handshake(&none, &mut bytes).unwrap();
        assert_eq!(&bytes[len - 2..len], &[0, 0]);
        roundtrip(none);
        let some = HandshakeMsg::Connect {
            client_nonce: 1,
            server_challenge: 2,
            user_info: vec![],
            password: Some(String::new()),
            initial_team: Some(Team::Alpha),
        };
        roundtrip(some);
    }
}
