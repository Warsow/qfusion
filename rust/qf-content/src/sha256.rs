#[derive(Clone, Debug)]
pub struct Sha256 {
    state: [u32; 8],
    block: [u8; 64],
    block_len: usize,
    total_bytes: u64,
}

impl Sha256 {
    pub fn new() -> Self {
        Self {
            state: [
                0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
                0x5be0cd19,
            ],
            block: [0; 64],
            block_len: 0,
            total_bytes: 0,
        }
    }

    pub fn update(&mut self, data: &[u8]) {
        self.total_bytes = self.total_bytes.wrapping_add(data.len() as u64);

        let mut offset = 0;
        while offset < data.len() {
            let take = (64 - self.block_len).min(data.len() - offset);
            self.block[self.block_len..self.block_len + take]
                .copy_from_slice(&data[offset..offset + take]);
            self.block_len += take;
            offset += take;

            if self.block_len == 64 {
                process_block(&mut self.state, &self.block);
                self.block = [0; 64];
                self.block_len = 0;
            }
        }
    }

    pub fn finalize(mut self) -> [u8; 32] {
        self.block[self.block_len] = 0x80;
        self.block_len += 1;

        if self.block_len > 56 {
            self.block[self.block_len..64].fill(0);
            process_block(&mut self.state, &self.block);
            self.block = [0; 64];
            self.block_len = 0;
        }

        self.block[self.block_len..56].fill(0);
        let bit_length = self.total_bytes.wrapping_mul(8);
        for i in 0..8 {
            self.block[56 + i] = (bit_length >> (56 - 8 * i)) as u8;
        }
        process_block(&mut self.state, &self.block);

        let mut digest = [0u8; 32];
        for (i, &word) in self.state.iter().enumerate() {
            digest[i * 4..i * 4 + 4].copy_from_slice(&word.to_be_bytes());
        }
        digest
    }
}

impl Default for Sha256 {
    fn default() -> Self {
        Self::new()
    }
}

pub fn sha256_bytes(data: &[u8]) -> [u8; 32] {
    let mut hash = Sha256::new();
    hash.update(data);
    hash.finalize()
}

pub fn format_hex(digest: &[u8; 32]) -> String {
    const HEX: &[u8; 16] = b"0123456789abcdef";
    let mut output = String::with_capacity(64);
    for &byte in digest {
        output.push(HEX[(byte >> 4) as usize] as char);
        output.push(HEX[(byte & 0x0f) as usize] as char);
    }
    output
}

pub fn parse_hex(hex: &str) -> Option<[u8; 32]> {
    if hex.len() != 64 {
        return None;
    }

    let bytes = hex.as_bytes();
    let mut digest = [0u8; 32];
    for i in 0..32 {
        let high = decode_hex_byte(bytes[i * 2])?;
        let low = decode_hex_byte(bytes[i * 2 + 1])?;
        digest[i] = (high << 4) | low;
    }
    Some(digest)
}

fn decode_hex_byte(byte: u8) -> Option<u8> {
    match byte {
        b'0'..=b'9' => Some(byte - b'0'),
        b'a'..=b'f' => Some(byte - b'a' + 10),
        b'A'..=b'F' => Some(byte - b'A' + 10),
        _ => None,
    }
}

fn rotate_right(value: u32, bits: u32) -> u32 {
    value.rotate_right(bits)
}

fn process_block(state: &mut [u32; 8], block: &[u8; 64]) {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4,
        0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe,
        0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f,
        0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
        0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc,
        0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b,
        0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116,
        0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];

    let mut schedule = [0u32; 64];
    for i in 0..16 {
        schedule[i] = u32::from_be_bytes([
            block[i * 4],
            block[i * 4 + 1],
            block[i * 4 + 2],
            block[i * 4 + 3],
        ]);
    }
    for i in 16..64 {
        let s0 = rotate_right(schedule[i - 15], 7)
            ^ rotate_right(schedule[i - 15], 18)
            ^ (schedule[i - 15] >> 3);
        let s1 = rotate_right(schedule[i - 2], 17)
            ^ rotate_right(schedule[i - 2], 19)
            ^ (schedule[i - 2] >> 10);
        schedule[i] = schedule[i - 16]
            .wrapping_add(s0)
            .wrapping_add(schedule[i - 7])
            .wrapping_add(s1);
    }

    let mut a = state[0];
    let mut b = state[1];
    let mut c = state[2];
    let mut d = state[3];
    let mut e = state[4];
    let mut f = state[5];
    let mut g = state[6];
    let mut h = state[7];

    for i in 0..64 {
        let big_sigma1 = rotate_right(e, 6) ^ rotate_right(e, 11) ^ rotate_right(e, 25);
        let choice = (e & f) ^ ((!e) & g);
        let temp1 = h
            .wrapping_add(big_sigma1)
            .wrapping_add(choice)
            .wrapping_add(K[i])
            .wrapping_add(schedule[i]);
        let big_sigma0 = rotate_right(a, 2) ^ rotate_right(a, 13) ^ rotate_right(a, 22);
        let majority = (a & b) ^ (a & c) ^ (b & c);
        let temp2 = big_sigma0.wrapping_add(majority);

        h = g;
        g = f;
        f = e;
        e = d.wrapping_add(temp1);
        d = c;
        c = b;
        b = a;
        a = temp1.wrapping_add(temp2);
    }

    state[0] = state[0].wrapping_add(a);
    state[1] = state[1].wrapping_add(b);
    state[2] = state[2].wrapping_add(c);
    state[3] = state[3].wrapping_add(d);
    state[4] = state[4].wrapping_add(e);
    state[5] = state[5].wrapping_add(f);
    state[6] = state[6].wrapping_add(g);
    state[7] = state[7].wrapping_add(h);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nist_empty_and_abc() {
        assert_eq!(
            format_hex(&sha256_bytes(b"")),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            format_hex(&sha256_bytes(b"abc")),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
    }

    #[test]
    fn nist_56_repeated_a() {
        assert_eq!(
            format_hex(&sha256_bytes(&[b'a'; 56])),
            "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a"
        );
    }

    #[test]
    fn million_and_mib_streaming_match_one_shot() {
        let million = vec![b'a'; 1_000_000];
        assert_eq!(
            format_hex(&sha256_bytes(&million)),
            "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
        );

        let mib = vec![b'a'; 1024 * 1024];
        let mut hasher = Sha256::new();
        let mut offset = 0;
        for chunk_len in [997, 4096, 63, 8191, 55, 64] {
            let end = (offset + chunk_len).min(mib.len());
            hasher.update(&mib[offset..end]);
            offset = end;
            if offset == mib.len() {
                break;
            }
        }
        while offset < mib.len() {
            let end = (offset + 1237).min(mib.len());
            hasher.update(&mib[offset..end]);
            offset = end;
        }
        assert_eq!(hasher.finalize(), sha256_bytes(&mib));
    }

    #[test]
    fn irregular_boundaries_and_clone_midstream() {
        let data = vec![b'x'; 257];
        let one_shot = sha256_bytes(&data);

        for &boundary in &[55, 56, 63, 64, 65] {
            let mut hasher = Sha256::new();
            hasher.update(&data[..boundary]);
            hasher.update(&data[boundary..]);
            assert_eq!(hasher.finalize(), one_shot);
        }

        let mut original = Sha256::new();
        original.update(b"abc");
        let mut cloned = original.clone();
        original.update(b"def");
        cloned.update(b"xyz");

        assert_eq!(original.finalize(), sha256_bytes(b"abcdef"));
        assert_eq!(cloned.finalize(), sha256_bytes(b"abcxyz"));
    }

    #[test]
    fn hexadecimal_round_trip_and_rejection() {
        let digest = sha256_bytes(b"abc");
        let mixed = "BA7816BF8f01cFEA414140DE5dAE2223B00361A396177A9CB410ff61F20015aD";
        assert_eq!(parse_hex(mixed), Some(digest));
        assert_eq!(
            format_hex(&digest),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );

        assert_eq!(parse_hex("0".repeat(63).as_str()), None);
        assert_eq!(parse_hex("g".repeat(64).as_str()), None);
        assert_eq!(parse_hex("é".repeat(32).as_str()), None);
        assert_eq!(parse_hex(&format!("{}z", "a".repeat(63))), None);
    }
}
