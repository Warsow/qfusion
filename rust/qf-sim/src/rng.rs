//! Deterministic gameplay random-number streams.
//!
//! [`crate::rng::Rng`] is a xorshift64* generator whose complete next-value sequence is determined by
//! its 64-bit state. Match code should use [`crate::rng::Rng::substream`] for independent `(tick,
//! purpose)` streams instead of allowing one consumer to advance a shared generator.
//! Substreams are deterministic under the match seed and fixed tick, but this generator is
//! not cryptographically secure.

/// Deterministic xorshift64* generator used by gameplay randomness.
///
/// `Rng` stores only the 64-bit generator state. Constructing it with the same seed or
/// substream inputs and consuming the same number of values therefore produces the same
/// sequence. Gameplay code can use [`crate::rng::Rng::substream`] to isolate a tick and purpose, so
/// adding or reordering draws for one consumer does not move draws belonging to another.
#[derive(Clone, Debug)]
pub struct Rng(u64);

impl Rng {
    /// Creates a generator from `seed`.
    ///
    /// The seed is mixed into an odd 64-bit state. The raw state is available through
    /// [`crate::rng::Rng::state`] for determinism checks and hashing.
    pub fn new(seed: u64) -> Self {
        Self(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1)
    }

    /// Returns the raw generator state.
    ///
    /// This is the internal state, not the most recently generated output. The value is
    /// suitable for state hashing or comparing two generators at the same consumption point.
    pub fn state(&self) -> u64 {
        self.0
    }

    /// Creates an independent stream for a match seed, fixed tick, and purpose.
    ///
    /// `purpose` should identify a gameplay consumer (for example weapon fire or a specific
    /// effect). The inputs select a derived state, but distinct inputs can
    /// collide. Two calls with the same inputs and consumption position produce
    /// the same output sequence.
    pub fn substream(seed: u64, tick: u64, purpose: u32) -> Self {
        let mut z =
            seed ^ tick.rotate_left(32) ^ u64::from(purpose).wrapping_mul(0xA24B_AED4_963E_E407);
        z = z.wrapping_add(0x9E37_79B9_7F4A_7C15);
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        Self::new(z ^ (z >> 31))
    }

    /// Advances the generator and returns the next xorshift64* `u64`.
    ///
    /// The state after this call is returned by [`crate::rng::Rng::state`]. Successive calls advance
    /// exactly as in a normal xorshift64* implementation.
    pub fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.0 = x;
        x.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }

    /// Returns an integer in `0..count`.
    ///
    /// The implementation consumes one [`crate::rng::Rng::next_u64`] value and reduces it with a
    /// remainder operation. `count` must be positive.
    ///
    /// # Panics
    ///
    /// Panics if `count` is zero.
    pub fn below(&mut self, count: usize) -> usize {
        (self.next_u64() >> 11) as usize % count
    }
}
