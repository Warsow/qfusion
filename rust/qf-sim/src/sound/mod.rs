//! Device-independent sound requests emitted by the simulation.
//!
//! The engine never touches an audio device: it produces [`SoundEvent`]s and the
//! client decides how (and whether) to play them. Attenuation values are the legacy
//! OpenAL rolloff factors from `gs_public.h` (`S_DEFAULT_ATTENUATION_MODEL 3`).

mod events;
mod movers;
mod speakers;
mod types;
mod weapons;

pub use events::*;
pub use movers::*;
pub use speakers::*;
pub use types::*;
pub use weapons::*;

#[cfg(test)]
mod tests;
