//! Device-independent and device-backed audio for QFusion.
//!
//! `qf-audio` provides the four stages used by the game:
//!
//! 1. [`crate::decode`] and [`crate::cache`] turn WAV or Ogg Vorbis bytes into reusable,
//!    [`crate::mixer::Buffer`] values.
//! 2. [`crate::mixer`] owns real-time mixing, voice allocation, priority and channel
//!    replacement, resampling, looping, and stereo gain.
//! 3. [`crate::spatial`] implements the legacy distance and pan model.
//! 4. [`crate::system::AudioSystem`] translates [`qf_sim::sound::SoundEvent`] values into
//!    mixer commands and reports content failures.
//!
//! A running [`crate::device::AudioDevice`] is the cpal-backed convenience path. It creates
//! an output stream, a [`crate::mixer::MixerHandle`], and a [`crate::mixer::Mixer`] at the
//! device's output sample rate. Device creation and stream lifetime are owned by
//! [`crate::device::AudioDevice`]; dropping it stops playback. For deterministic or
//! headless rendering, use [`crate::mixer::create`] directly instead and call
//! [`crate::mixer::Mixer::render`] with the desired stereo buffer.
//!
//! # Threading and lifetime
//!
//! The simulation/control side sends [`crate::mixer::Command`] values through the
//! [`crate::mixer::MixerHandle`]. A [`crate::mixer::Mixer`] must be used on the rendering thread:
//! it drains commands and renders into caller-provided interleaved stereo buffers.
//! The mixer uses a lock-free command queue and preallocated voice slots. The
//! handle ring is fixed-size; [`crate::mixer::MixerHandle::send`] returns `false`
//! if it is full. Buffers are shared with `Arc`: to prevent their deallocation
//! on the rendering thread, retain another reference until queued commands and
//! voices have finished. A live cache retains its successful entries.
//!
//! # Failure contracts
//!
//! Hardware and stream failures are reported by [`crate::device::AudioError`].
//! [`crate::cache::SoundError`] reports missing content separately from decode failures.
//! Unsupported containers or formats and corrupt Ogg data are not silently
//! replaced. [`crate::system::AudioSystem`] can opt in to a fallback for a missing
//! asset, but decode failures are never substituted. Distinct load failures are
//! collected until [`crate::system::AudioSystem::take_reports`] drains them.
//! Queue overflow and voice priority rejection are runtime counters, not errors:
//! they are visible in [`crate::mixer::AudioStatsSnapshot`] and are also exposed through
//! the system and device wrappers.
//!
//! # Offline, device-free example
//!
//! The following creates a mixer and renders two stereo frames from a mono buffer.
//! It needs no audio hardware, virtual filesystem, or decoder data.
//!
//! ```
//! use std::sync::Arc;
//!
//! use qf_audio::mixer::{
//!     self, Buffer, Command, Placement, PlayParams, Priority, VoiceId,
//! };
//!
//! let (mut handle, mut mixer) = mixer::create(48_000);
//! let buffer = Arc::new(Buffer {
//!     name: "test-tone".into(),
//!     sample_rate: 48_000,
//!     channels: 1,
//!     samples: vec![0.25, 0.25, 0.25, 0.25].into(),
//! });
//! assert!(handle.send(Command::Play {
//!     buffer,
//!     params: PlayParams {
//!         id: VoiceId(1),
//!         priority: Priority::OneShot,
//!         placement: Placement::Local,
//!         volume: 1.0,
//!         pitch: 1.0,
//!         looping: false,
//!         channel_key: None,
//!     },
//! }));
//!
//! let mut stereo = [0.0_f32; 4];
//! mixer.render(&mut stereo);
//! assert!(stereo.iter().any(|sample| *sample != 0.0));
//! ```

pub mod cache;
pub mod decode;
pub mod device;
pub mod mixer;
pub mod spatial;
pub mod system;

pub use device::{AudioDevice, AudioError};
pub use mixer::{AudioStats, AudioStatsSnapshot};
pub use system::AudioSystem;
