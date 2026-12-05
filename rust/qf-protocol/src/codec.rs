//! Packet framing and checked big-endian wire cursors.

use crate::types::{HEADER_LEN, MAX_DATAGRAM, PROTOCOL_MAGIC, PROTOCOL_VERSION, ProtocolError};

/// The two top-level packet kinds in protocol version 3.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PacketKind {
    Handshake = 1,
    Session = 2,
}

impl PacketKind {
    fn wire_tag(self) -> u8 {
        match self {
            Self::Handshake => 1,
            Self::Session => 2,
        }
    }

    fn from_wire_tag(tag: u8) -> Result<Self, ProtocolError> {
        match tag {
            1 => Ok(Self::Handshake),
            2 => Ok(Self::Session),
            other => Err(ProtocolError::InvalidPacketKind(other)),
        }
    }
}

/// A protocol datagram header, encoded in exactly [`HEADER_LEN`] bytes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PacketHeader {
    pub kind: PacketKind,
    pub payload_len: u16,
    pub sequence: u32,
    pub ack: u32,
    pub ack_bits: u32,
    pub session_token: u32,
    pub tick: u32,
}

/// Encode a version-3 packet header into scratch space.
///
/// Only the fixed 28-byte header is written. `payload_len` is independently
/// bounded to ensure that the complete datagram cannot exceed 1,200 bytes.
pub fn encode_header(
    header: &PacketHeader,
    out: &mut [u8; MAX_DATAGRAM],
) -> Result<(), ProtocolError> {
    let total_len = HEADER_LEN
        .checked_add(header.payload_len as usize)
        .ok_or(ProtocolError::OversizeDatagram(usize::MAX))?;
    if total_len > MAX_DATAGRAM {
        return Err(ProtocolError::OversizeDatagram(total_len));
    }

    out[0..4].copy_from_slice(&PROTOCOL_MAGIC);
    out[4] = PROTOCOL_VERSION;
    out[5] = header.kind.wire_tag();
    out[6..8].copy_from_slice(&header.payload_len.to_be_bytes());
    out[8..12].copy_from_slice(&header.sequence.to_be_bytes());
    out[12..16].copy_from_slice(&header.ack.to_be_bytes());
    out[16..20].copy_from_slice(&header.ack_bits.to_be_bytes());
    out[20..24].copy_from_slice(&header.session_token.to_be_bytes());
    out[24..28].copy_from_slice(&header.tick.to_be_bytes());
    Ok(())
}

/// Decode and validate a complete version-3 packet datagram header.
pub fn decode_header(bytes: &[u8]) -> Result<PacketHeader, ProtocolError> {
    let actual = bytes.len();
    if actual < HEADER_LEN {
        return Err(ProtocolError::Truncated);
    }
    if actual > MAX_DATAGRAM {
        return Err(ProtocolError::OversizeDatagram(actual));
    }

    let magic: [u8; 4] = bytes[0..4]
        .try_into()
        .map_err(|_| ProtocolError::Truncated)?;
    if magic != PROTOCOL_MAGIC {
        return Err(ProtocolError::BadMagic(magic));
    }
    if bytes[4] != PROTOCOL_VERSION {
        return Err(ProtocolError::UnsupportedVersion(bytes[4]));
    }

    let kind = PacketKind::from_wire_tag(bytes[5])?;
    let payload_len = u16::from_be_bytes([bytes[6], bytes[7]]) as usize;
    let total_len = HEADER_LEN
        .checked_add(payload_len)
        .ok_or(ProtocolError::OversizeDatagram(usize::MAX))?;
    if total_len != actual {
        return Err(ProtocolError::PayloadLengthMismatch {
            declared: payload_len,
            actual,
        });
    }

    Ok(PacketHeader {
        kind,
        payload_len: payload_len as u16,
        sequence: u32::from_be_bytes([bytes[8], bytes[9], bytes[10], bytes[11]]),
        ack: u32::from_be_bytes([bytes[12], bytes[13], bytes[14], bytes[15]]),
        ack_bits: u32::from_be_bytes([bytes[16], bytes[17], bytes[18], bytes[19]]),
        session_token: u32::from_be_bytes([bytes[20], bytes[21], bytes[22], bytes[23]]),
        tick: u32::from_be_bytes([bytes[24], bytes[25], bytes[26], bytes[27]]),
    })
}

/// Allocation-free big-endian wire writer backed by caller-owned scratch.
pub struct WireWriter<'a> {
    bytes: &'a mut [u8],
    position: usize,
}

impl<'a> WireWriter<'a> {
    #[inline(always)]
    pub fn new(bytes: &'a mut [u8]) -> Self {
        Self { bytes, position: 0 }
    }

    #[inline(always)]
    pub fn position(&self) -> usize {
        self.position
    }

    #[inline(always)]
    pub fn remaining(&self) -> usize {
        self.bytes.len().saturating_sub(self.position)
    }

    #[inline(always)]
    fn reserve(&mut self, len: usize) -> Result<usize, ProtocolError> {
        let start = self.position;
        let end = start.checked_add(len).ok_or(ProtocolError::BufferFull)?;
        if end > self.bytes.len() {
            return Err(ProtocolError::BufferFull);
        }
        self.position = end;
        Ok(start)
    }

    #[inline(always)]
    pub fn write_u8(&mut self, value: u8) -> Result<(), ProtocolError> {
        let start = self.reserve(1)?;
        self.bytes[start] = value;
        Ok(())
    }

    #[inline(always)]
    pub fn write_i8(&mut self, value: i8) -> Result<(), ProtocolError> {
        self.write_u8(value as u8)
    }

    #[inline(always)]
    pub fn write_u16(&mut self, value: u16) -> Result<(), ProtocolError> {
        let start = self.reserve(2)?;
        self.bytes[start..start + 2].copy_from_slice(&value.to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_i16(&mut self, value: i16) -> Result<(), ProtocolError> {
        let start = self.reserve(2)?;
        self.bytes[start..start + 2].copy_from_slice(&value.to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_u32(&mut self, value: u32) -> Result<(), ProtocolError> {
        let start = self.reserve(4)?;
        self.bytes[start..start + 4].copy_from_slice(&value.to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_i32(&mut self, value: i32) -> Result<(), ProtocolError> {
        let start = self.reserve(4)?;
        self.bytes[start..start + 4].copy_from_slice(&value.to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_u64(&mut self, value: u64) -> Result<(), ProtocolError> {
        let start = self.reserve(8)?;
        self.bytes[start..start + 8].copy_from_slice(&value.to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_f32(&mut self, value: f32, field: &'static str) -> Result<(), ProtocolError> {
        if !value.is_finite() {
            return Err(ProtocolError::InvalidField(field));
        }
        let start = self.reserve(4)?;
        self.bytes[start..start + 4].copy_from_slice(&value.to_bits().to_be_bytes());
        Ok(())
    }

    #[inline(always)]
    pub fn write_bool(&mut self, value: bool) -> Result<(), ProtocolError> {
        self.write_u8(u8::from(value))
    }

    #[inline(always)]
    pub fn write_bytes(&mut self, bytes: &[u8]) -> Result<(), ProtocolError> {
        let start = self.reserve(bytes.len())?;
        self.bytes[start..start + bytes.len()].copy_from_slice(bytes);
        Ok(())
    }

    #[inline(always)]
    pub fn write_str(&mut self, value: &str) -> Result<(), ProtocolError> {
        let len = value.len();
        if len > 4096 {
            return Err(ProtocolError::InvalidField("string"));
        }
        let prefix_len = u16::try_from(len).map_err(|_| ProtocolError::InvalidField("string"))?;
        let total_len = 2usize.checked_add(len).ok_or(ProtocolError::BufferFull)?;
        let start = self.reserve(total_len)?;
        self.bytes[start..start + 2].copy_from_slice(&prefix_len.to_be_bytes());
        self.bytes[start + 2..start + 2 + len].copy_from_slice(value.as_bytes());
        Ok(())
    }
}

/// Borrowing big-endian wire reader backed by the original input slice.
pub struct WireReader<'a> {
    bytes: &'a [u8],
    position: usize,
}

impl<'a> WireReader<'a> {
    #[inline(always)]
    pub fn new(bytes: &'a [u8]) -> Self {
        Self { bytes, position: 0 }
    }

    #[inline(always)]
    pub fn position(&self) -> usize {
        self.position
    }

    #[inline(always)]
    pub fn remaining(&self) -> usize {
        self.bytes.len().saturating_sub(self.position)
    }

    #[inline(always)]
    fn take(&mut self, len: usize) -> Result<usize, ProtocolError> {
        let start = self.position;
        let end = start.checked_add(len).ok_or(ProtocolError::Truncated)?;
        if end > self.bytes.len() {
            return Err(ProtocolError::Truncated);
        }
        self.position = end;
        Ok(start)
    }

    #[inline(always)]
    pub fn read_u8(&mut self) -> Result<u8, ProtocolError> {
        let start = self.take(1)?;
        Ok(self.bytes[start])
    }

    #[inline(always)]
    pub fn read_i8(&mut self) -> Result<i8, ProtocolError> {
        Ok(self.read_u8()? as i8)
    }

    #[inline(always)]
    pub fn read_u16(&mut self) -> Result<u16, ProtocolError> {
        let start = self.take(2)?;
        Ok(u16::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
        ]))
    }

    #[inline(always)]
    pub fn read_i16(&mut self) -> Result<i16, ProtocolError> {
        let start = self.take(2)?;
        Ok(i16::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
        ]))
    }

    #[inline(always)]
    pub fn read_u32(&mut self) -> Result<u32, ProtocolError> {
        let start = self.take(4)?;
        Ok(u32::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
            self.bytes[start + 2],
            self.bytes[start + 3],
        ]))
    }

    #[inline(always)]
    pub fn read_i32(&mut self) -> Result<i32, ProtocolError> {
        let start = self.take(4)?;
        Ok(i32::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
            self.bytes[start + 2],
            self.bytes[start + 3],
        ]))
    }

    #[inline(always)]
    pub fn read_u64(&mut self) -> Result<u64, ProtocolError> {
        let start = self.take(8)?;
        Ok(u64::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
            self.bytes[start + 2],
            self.bytes[start + 3],
            self.bytes[start + 4],
            self.bytes[start + 5],
            self.bytes[start + 6],
            self.bytes[start + 7],
        ]))
    }

    #[inline(always)]
    pub fn read_f32(&mut self, field: &'static str) -> Result<f32, ProtocolError> {
        let start = self.take(4)?;
        let bits = u32::from_be_bytes([
            self.bytes[start],
            self.bytes[start + 1],
            self.bytes[start + 2],
            self.bytes[start + 3],
        ]);
        let value = f32::from_bits(bits);
        if !value.is_finite() {
            return Err(ProtocolError::InvalidField(field));
        }
        Ok(value)
    }

    #[inline(always)]
    pub fn read_bool(&mut self) -> Result<bool, ProtocolError> {
        match self.read_u8()? {
            0 => Ok(false),
            1 => Ok(true),
            _ => Err(ProtocolError::InvalidField("bool")),
        }
    }

    #[inline(always)]
    pub fn read_bytes(&mut self, len: usize) -> Result<&'a [u8], ProtocolError> {
        let start = self.take(len)?;
        Ok(&self.bytes[start..start + len])
    }

    #[inline(always)]
    pub fn read_str(&mut self) -> Result<&'a str, ProtocolError> {
        let len = self.read_u16()? as usize;
        if len > 4096 {
            return Err(ProtocolError::InvalidField("string"));
        }
        let bytes = self.read_bytes(len)?;
        std::str::from_utf8(bytes).map_err(|_| ProtocolError::InvalidField("utf8"))
    }

    #[inline(always)]
    pub fn finish(&self) -> Result<(), ProtocolError> {
        if self.position == self.bytes.len() {
            Ok(())
        } else {
            Err(ProtocolError::InvalidField("trailing_bytes"))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn header() -> PacketHeader {
        PacketHeader {
            kind: PacketKind::Session,
            payload_len: 1172,
            sequence: 0x0102_0304,
            ack: 0x0506_0708,
            ack_bits: 0x090a_0b0c,
            session_token: 0x0d0e_0f10,
            tick: 0x1112_1314,
        }
    }

    #[test]
    fn canonical_header_bytes() {
        let mut out = [0u8; MAX_DATAGRAM];
        encode_header(&header(), &mut out).unwrap();
        assert_eq!(&out[0..4], b"QFNP");
        assert_eq!(out[4], PROTOCOL_VERSION);
        assert_eq!(out[5], 2);
        assert_eq!(&out[6..8], &1172u16.to_be_bytes());
        assert_eq!(&out[8..12], &0x0102_0304u32.to_be_bytes());
        assert_eq!(&out[12..16], &0x0506_0708u32.to_be_bytes());
        assert_eq!(&out[16..20], &0x090a_0b0cu32.to_be_bytes());
        assert_eq!(&out[20..24], &0x0d0e_0f10u32.to_be_bytes());
        assert_eq!(&out[24..28], &0x1112_1314u32.to_be_bytes());

        let decoded = decode_header(&out).unwrap();
        assert_eq!(decoded, header());
    }

    #[test]
    fn header_payload_length_bounds() {
        let mut out = [0u8; MAX_DATAGRAM];
        let mut h = header();
        h.payload_len = 1172;
        encode_header(&h, &mut out).unwrap();

        h.payload_len = 1173;
        assert!(matches!(
            encode_header(&h, &mut out),
            Err(ProtocolError::OversizeDatagram(1201))
        ))
    }

    #[test]
    fn header_decode_rejects_truncated_every_offset() {
        let mut out = [0u8; MAX_DATAGRAM];
        encode_header(&header(), &mut out).unwrap();
        for len in 0..HEADER_LEN {
            assert_eq!(decode_header(&out[..len]), Err(ProtocolError::Truncated));
        }
    }

    #[test]
    fn header_decode_rejects_magic_version_kind_length_and_size() {
        let mut out = [0u8; MAX_DATAGRAM];
        encode_header(&header(), &mut out).unwrap();

        let mut bad = out;
        bad[0] = 0;
        assert!(matches!(
            decode_header(&bad),
            Err(ProtocolError::BadMagic(_))
        ));

        let mut bad = out;
        bad[4] = 2;
        assert_eq!(
            decode_header(&bad),
            Err(ProtocolError::UnsupportedVersion(2))
        );

        let mut bad = out;
        bad[4] = 99;
        assert_eq!(
            decode_header(&bad),
            Err(ProtocolError::UnsupportedVersion(99))
        );

        let mut bad = out;
        bad[5] = 99;
        assert_eq!(
            decode_header(&bad),
            Err(ProtocolError::InvalidPacketKind(99))
        );

        let mut bad = out;
        bad[6..8].copy_from_slice(&1171u16.to_be_bytes());
        assert!(matches!(
            decode_header(&bad),
            Err(ProtocolError::PayloadLengthMismatch { .. })
        ));

        assert!(matches!(
            decode_header(&[0u8; 1201]),
            Err(ProtocolError::OversizeDatagram(1201))
        ));
    }

    #[test]
    fn primitives_floats_utf8_and_bools() {
        let mut bytes = [0u8; 64];
        {
            let mut w = WireWriter::new(&mut bytes);
            w.write_u8(0xff).unwrap();
            w.write_i8(-8).unwrap();
            w.write_u16(0x1234).unwrap();
            w.write_i16(-1234).unwrap();
            w.write_u32(0x1234_5678).unwrap();
            w.write_i32(-1234).unwrap();
            w.write_u64(0x0123_4567_89ab_cdef).unwrap();
            w.write_f32(-12.5, "test").unwrap();
            w.write_bool(true).unwrap();
            w.write_str("héllo").unwrap();
        }

        let mut r = WireReader::new(&bytes);
        assert_eq!(r.read_u8().unwrap(), 0xff);
        assert_eq!(r.read_i8().unwrap(), -8);
        assert_eq!(r.read_u16().unwrap(), 0x1234);
        assert_eq!(r.read_i16().unwrap(), -1234);
        assert_eq!(r.read_u32().unwrap(), 0x1234_5678);
        assert_eq!(r.read_i32().unwrap(), -1234);
        assert_eq!(r.read_u64().unwrap(), 0x0123_4567_89ab_cdef);
        assert_eq!(r.read_f32("test").unwrap(), -12.5);
        assert!(r.read_bool().unwrap());
        assert_eq!(r.read_str().unwrap(), "héllo");

        for value in [f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
            let mut small = [0u8; 4];
            let mut w = WireWriter::new(&mut small);
            assert_eq!(
                w.write_f32(value, "float_field"),
                Err(ProtocolError::InvalidField("float_field"))
            );
        }

        let encoded_nonfinite = [0x7f, 0xc0, 0, 0];
        let mut r = WireReader::new(&encoded_nonfinite);
        assert_eq!(
            r.read_f32("float_field"),
            Err(ProtocolError::InvalidField("float_field"))
        );

        let mut w = [0u8; 64];
        let mut writer = WireWriter::new(&mut w);
        assert_eq!(
            writer.write_f32(f32::INFINITY, "camera"),
            Err(ProtocolError::InvalidField("camera"))
        );

        let invalid_utf8 = [0, 1, 0xff];
        let mut r = WireReader::new(&invalid_utf8);
        assert_eq!(r.read_str(), Err(ProtocolError::InvalidField("utf8")));

        let mut r = WireReader::new(&[2]);
        assert_eq!(r.read_bool(), Err(ProtocolError::InvalidField("bool")));
    }

    #[test]
    fn buffer_full_bytes_and_trailing() {
        let mut bytes = [0u8; 2];
        let mut w = WireWriter::new(&mut bytes);
        w.write_u8(1).unwrap();
        assert_eq!(w.write_u16(0), Err(ProtocolError::BufferFull));

        let mut r = WireReader::new(&[1, 2, 3]);
        assert_eq!(r.read_u8().unwrap(), 1);
        assert_eq!(
            r.finish(),
            Err(ProtocolError::InvalidField("trailing_bytes"))
        );

        let mut r = WireReader::new(&[1]);
        assert_eq!(r.read_u16(), Err(ProtocolError::Truncated));

        let mut r = WireReader::new(&[0, 5, 1, 2, 3, 4]);
        assert_eq!(r.read_str(), Err(ProtocolError::Truncated));

        let invalid_utf8 = [0, 1, 0xff];
        let mut r = WireReader::new(&invalid_utf8);
        assert_eq!(r.read_str(), Err(ProtocolError::InvalidField("utf8")));
    }
}
