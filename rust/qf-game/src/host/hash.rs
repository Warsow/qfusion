use rhai::Dynamic;

use super::handles::{EntHandle, Game, PlayerHandle, SiteHandle};

const OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const PRIME: u64 = 0x0000_0100_0000_01B3;

pub(super) struct ScriptHash(u64);

impl ScriptHash {
    pub(super) fn new(sim_hash: u64) -> Self {
        let mut hash = Self(OFFSET);
        hash.u64(sim_hash);
        hash
    }

    pub(super) fn finish(self) -> u64 {
        self.0
    }

    fn bytes(&mut self, bytes: &[u8]) {
        for &byte in bytes {
            self.0 = (self.0 ^ u64::from(byte)).wrapping_mul(PRIME);
        }
    }

    fn u8(&mut self, value: u8) {
        self.bytes(&[value]);
    }
    fn bool(&mut self, value: bool) {
        self.u8(u8::from(value));
    }
    fn u64(&mut self, value: u64) {
        self.bytes(&value.to_le_bytes());
    }
    fn i64(&mut self, value: i64) {
        self.bytes(&value.to_le_bytes());
    }
    fn f64(&mut self, value: f64) {
        self.u64(if value == 0.0 { 0 } else { value.to_bits() });
    }
    fn str(&mut self, value: &str) {
        self.u64(value.len() as u64);
        self.bytes(value.as_bytes());
    }

    pub(super) fn dynamic(&mut self, value: &Dynamic) {
        if value.is_unit() {
            self.u8(0);
        } else if let Ok(value) = value.as_bool() {
            self.u8(1);
            self.bool(value);
        } else if let Ok(value) = value.as_int() {
            self.u8(2);
            self.i64(value);
        } else if let Ok(value) = value.as_float() {
            self.u8(3);
            self.f64(value);
        } else if let Some(value) = value.read_lock::<rhai::ImmutableString>() {
            self.u8(4);
            self.str(&value);
        } else if let Some(value) = value.read_lock::<rhai::Array>() {
            self.u8(5);
            self.u64(value.len() as u64);
            for item in value.iter() {
                self.dynamic(item);
            }
        } else if let Some(value) = value.read_lock::<rhai::Map>() {
            self.u8(6);
            self.u64(value.len() as u64);
            let mut previous: Option<&str> = None;
            while let Some(key) = value
                .keys()
                .filter(|key| previous.is_none_or(|old| key.as_str() > old))
                .min_by_key(|key| key.as_str())
            {
                self.str(key.as_str());
                self.dynamic(value.get(key).expect("map key exists while hashing"));
                previous = Some(key.as_str());
            }
        } else if let Some(value) = value.read_lock::<PlayerHandle>() {
            self.u8(7);
            self.u8(value.0);
        } else if let Some(value) = value.read_lock::<EntHandle>() {
            self.u8(8);
            self.u64(value.0 as u64);
        } else if let Some(value) = value.read_lock::<SiteHandle>() {
            self.u8(9);
            self.u8(value.0);
        } else if let Some(value) = value.read_lock::<rhai::FnPtr>() {
            self.u8(10);
            self.str(&format!("{value:?}"));
            self.str(value.fn_name());
            self.u64(value.curry().len() as u64);
            for item in value.curry() {
                self.dynamic(item);
            }
        } else if value.read_lock::<Game>().is_some() {
            self.u8(11);
        } else {
            let value_type = value.type_name();
            let value_debug = format!("{value:?}");
            debug_assert!(
                false,
                "unsupported Rhai value while hashing: {value_type} = {value_debug}"
            );
            self.u8(255);
            self.str(value_type);
            self.str(&value_debug);
        }
    }
}

#[cfg(test)]
mod tests {
    use rhai::{Dynamic, FnPtr, Map};

    use super::super::handles::{EntHandle, PlayerHandle, SiteHandle};
    use super::ScriptHash;

    fn hash(value: &Dynamic) -> u64 {
        let mut hash = ScriptHash::new(7);
        hash.dynamic(value);
        hash.finish()
    }

    #[test]
    fn map_order_is_canonical() {
        let mut first = Map::new();
        first.insert("z".into(), 9_i64.into());
        first.insert("a".into(), Dynamic::from(true));
        let mut second = Map::new();
        second.insert("a".into(), Dynamic::from(true));
        second.insert("z".into(), 9_i64.into());
        assert_eq!(hash(&Dynamic::from(first)), hash(&Dynamic::from(second)));
    }

    #[test]
    fn signed_zero_has_canonical_bits() {
        assert_eq!(
            hash(&Dynamic::from_float(0.0)),
            hash(&Dynamic::from_float(-0.0))
        );
    }
    #[test]
    fn function_pointers_hash_names_and_curried_values() {
        let mut first = FnPtr::new("callback").unwrap();
        first.add_curry(1_i64.into());
        let mut second = FnPtr::new("callback").unwrap();
        second.add_curry(2_i64.into());

        assert_ne!(hash(&Dynamic::from(first)), hash(&Dynamic::from(second)));
    }

    #[test]
    fn custom_handles_have_distinct_tags() {
        assert_ne!(
            hash(&Dynamic::from(PlayerHandle(7))),
            hash(&Dynamic::from(EntHandle(7)))
        );
        assert_ne!(
            hash(&Dynamic::from(EntHandle(7))),
            hash(&Dynamic::from(SiteHandle(7)))
        );
    }
}
