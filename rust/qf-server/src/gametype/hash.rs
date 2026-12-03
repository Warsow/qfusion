use super::{ScriptHash, ScriptValue};

pub(crate) fn script_hash(source: &str) -> ScriptHash {
    ScriptHash(qf_content::sha256::sha256_bytes(source.as_bytes()))
}

pub(crate) fn state_hash(value: &ScriptValue) -> u64 {
    let mut hash = 0xcbf29ce484222325_u64;
    hash_value(value, &mut hash);
    hash
}

fn feed(hash: &mut u64, bytes: &[u8]) {
    for byte in bytes {
        *hash ^= u64::from(*byte);
        *hash = hash.wrapping_mul(0x100000001b3);
    }
}

fn length(hash: &mut u64, length: usize) {
    feed(hash, &(length as u64).to_le_bytes());
}

fn hash_value(value: &ScriptValue, hash: &mut u64) {
    match value {
        ScriptValue::Unit => feed(hash, &[0]),
        ScriptValue::Bool(value) => feed(hash, &[1, u8::from(*value)]),
        ScriptValue::Int(value) => {
            feed(hash, &[2]);
            feed(hash, &value.to_le_bytes());
        }
        ScriptValue::Float(value) => {
            feed(hash, &[3]);
            feed(hash, &value.to_bits().to_le_bytes());
        }
        ScriptValue::String(value) => {
            feed(hash, &[4]);
            length(hash, value.len());
            feed(hash, value.as_bytes());
        }
        ScriptValue::Array(values) => {
            feed(hash, &[5]);
            length(hash, values.len());
            for value in values {
                hash_value(value, hash);
            }
        }
        ScriptValue::Map(values) => {
            feed(hash, &[6]);
            length(hash, values.len());
            for (key, value) in values {
                length(hash, key.len());
                feed(hash, key.as_bytes());
                hash_value(value, hash);
            }
        }
    }
}
