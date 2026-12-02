//! Device-independent sound requests emitted by the simulation.
//!
//! The engine never touches an audio device: it produces [`crate::sound::SoundEvent`]s and the
//! client decides how (and whether) to play them. Attenuation values are the legacy
//! OpenAL rolloff factors from `gs_public.h` (`S_DEFAULT_ATTENUATION_MODEL 3`).
//!
//! # Runnable example
//!
//! ```
//! use qf_sim::sound::{
//!     SoundChannel, SoundEvent, SoundName, SoundPosition, SOUND_PICKUP_QUAD,
//! };
//!
//! let event = SoundEvent::Play {
//!     sound: SoundName::Path(SOUND_PICKUP_QUAD.into()),
//!     position: SoundPosition::Local,
//!     volume: 1.0,
//!     channel: SoundChannel::Item,
//! };
//! assert!(matches!(event, SoundEvent::Play { channel: SoundChannel::Item, .. }));
//! ```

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
