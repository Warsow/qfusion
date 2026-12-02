//! cpal output device and real-time callback adapter.
//!
//! [`crate::device::AudioDevice::start_default`] is the hardware-backed convenience entry point.
//! It opens the default host's default output device, chooses that device's default
//! configuration, creates a [`crate::mixer::Mixer`] at the configuration sample rate, and starts
//! an output stream that repeatedly renders stereo PCM. The returned
//! [`crate::mixer::MixerHandle`] queues commands to that callback.
//!
//! The callback uses a preallocated scratch buffer and processes large device
//! buffers in at-most-2048-frame pieces. It converts the mixer's interleaved stereo
//! output to mono, stereo, or a larger device layout:
//! mono uses the average of left and right, stereo keeps the two front channels,
//! and channels after the first two are written as silence.
//!
//! # Lifecycle and failures
//!
//! An [`crate::device::AudioDevice`] owns the cpal stream. Dropping it stops stream ownership and
//! playback. The stream may report callback errors through tracing; device and
//! stream setup failures are instead returned as [`crate::device::AudioError`]. Unsupported device
//! formats are rejected unless they are `F32`, `I16`, or `U16`.

use std::fmt;
use std::time::Instant;

use cpal::traits::{DeviceTrait, HostTrait, StreamTrait};
use cpal::{FromSample, SampleFormat, SizedSample, Stream, StreamConfig};

use crate::mixer::{self, AudioStats, AudioStatsSnapshot, Mixer, MixerHandle};

/// Largest slice rendered at once; bigger device buffers are processed in pieces so the
/// scratch buffer can be allocated up front.
const MAX_CHUNK_FRAMES: usize = 2048;

/// Failure reported while finding or starting the default cpal output device.
///
/// These variants distinguish the absence of a host device, default-config
/// query failure, an unsupported sample format, and stream build/start failure.
/// The payload is cpal diagnostic text with no additional normalization.
#[derive(Debug)]
pub enum AudioError {
    /// The default host has no default output device.
    NoOutputDevice,
    /// Reading the default output configuration failed; the payload is cpal's
    /// configuration error text.
    Config(String),
    /// The default configuration uses a sample format without a converter; the
    /// payload is cpal's format name.
    UnsupportedFormat(String),
    /// Building or starting the output stream failed; the payload is cpal's
    /// stream error text.
    Stream(String),
}

impl fmt::Display for AudioError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NoOutputDevice => write!(f, "no default audio output device available"),
            Self::Config(e) => write!(f, "could not query output configuration: {e}"),
            Self::UnsupportedFormat(s) => write!(f, "unsupported sample format: {s}"),
            Self::Stream(e) => write!(f, "could not build/start output stream: {e}"),
        }
    }
}

impl std::error::Error for AudioError {}

/// Owning wrapper for a running cpal output stream.
///
/// This value keeps the stream alive and retains the sample rate and runtime
/// counters associated with the mixer callback. It does not expose the cpal
/// stream itself. Dropping the device releases the stream; it does not automatically
/// stop or clear the separately owned mixer handle or any source cache held
/// elsewhere.
pub struct AudioDevice {
    _stream: Stream,
    sample_rate: u32,
    stats: std::sync::Arc<AudioStats>,
}

impl AudioDevice {
    /// Returns the output sample rate used to configure and time the mixer.
    ///
    /// It is copied from the default stream configuration when the device is
    /// created and remains available even if the stream later reports an error.
    pub fn sample_rate(&self) -> u32 {
        self.sample_rate
    }

    /// Returns a point-in-time snapshot of the mixer callback counters.
    ///
    /// The active voice count is updated by each render call; queue drops and
    /// voice drops are accumulated relaxed atomics; callback count and peak
    /// callback duration cover callback work performed while this stream is alive.
    pub fn stats(&self) -> AudioStatsSnapshot {
        self.stats.snapshot()
    }

    /// Opens and starts the default output device.
    ///
    /// On success this creates a mixer at the default configuration sample rate,
    /// starts the cpal output stream, and returns both the stream-owning
    /// [`AudioDevice`] and the control-side [`MixerHandle`]. Commands sent to the
    /// handle are consumed only while the stream callback remains active.
    ///
    /// # Errors
    ///
    /// Returns [`AudioError::NoOutputDevice`] when no default device exists,
    /// [`AudioError::Config`] if the default output configuration cannot be
    /// queried, [`AudioError::UnsupportedFormat`] for formats other than `F32`,
    /// `I16`, or `U16`, and [`AudioError::Stream`] if building or starting the
    /// stream fails. A stream that starts successfully owns no separate callback
    /// startup state to return as an error.
    pub fn start_default() -> Result<(Self, MixerHandle), AudioError> {
        let device = cpal::default_host()
            .default_output_device()
            .ok_or(AudioError::NoOutputDevice)?;
        let supported = device
            .default_output_config()
            .map_err(|e| AudioError::Config(e.to_string()))?;
        let format = supported.sample_format();
        let config: StreamConfig = supported.into();
        let sample_rate = config.sample_rate;
        let (handle, mixer) = mixer::create(sample_rate);
        let stats = handle.stats_handle();

        let stream = match format {
            SampleFormat::F32 => build::<f32>(&device, config, mixer),
            SampleFormat::I16 => build::<i16>(&device, config, mixer),
            SampleFormat::U16 => build::<u16>(&device, config, mixer),
            other => return Err(AudioError::UnsupportedFormat(other.to_string())),
        }?;
        stream
            .play()
            .map_err(|e| AudioError::Stream(e.to_string()))?;
        Ok((
            Self {
                _stream: stream,
                sample_rate,
                stats,
            },
            handle,
        ))
    }
}

fn build<T>(
    device: &cpal::Device,
    config: StreamConfig,
    mut mixer: Mixer,
) -> Result<Stream, AudioError>
where
    T: SizedSample + FromSample<f32>,
{
    let channels = usize::from(config.channels).max(1);
    let mut scratch = vec![0.0f32; MAX_CHUNK_FRAMES * 2];
    device
        .build_output_stream(
            config,
            move |data: &mut [T], _| {
                let started = Instant::now();
                for chunk in data.chunks_mut(channels * MAX_CHUNK_FRAMES) {
                    let frames = chunk.len() / channels;
                    mixer.render(&mut scratch[..frames * 2]);
                    write_frames(chunk, channels, &scratch[..frames * 2]);
                }
                mixer.record_callback(started.elapsed());
            },
            |e| tracing::error!(error = %e, "audio stream error"),
            None,
        )
        .map_err(|e| AudioError::Stream(e.to_string()))
}

/// Converts interleaved stereo into the device layout: mono is downmixed and channels
/// beyond the first two stay silent.
fn write_frames<T: Copy + cpal::Sample + FromSample<f32>>(
    out: &mut [T],
    channels: usize,
    stereo: &[f32],
) {
    let (pairs, _) = stereo.as_chunks::<2>();
    for (frame, pair) in out.chunks_exact_mut(channels).zip(pairs) {
        if channels == 1 {
            frame[0] = T::from_sample(0.5 * (pair[0] + pair[1]));
        } else {
            frame[0] = T::from_sample(pair[0]);
            frame[1] = T::from_sample(pair[1]);
            for extra in &mut frame[2..] {
                *extra = T::from_sample(0.0);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mono_device_gets_downmix() {
        let mut out = [9.0f32; 2];
        write_frames(&mut out, 1, &[1.0, 0.0, 0.5, 0.5]);
        assert_eq!(out, [0.5, 0.5]);
    }

    #[test]
    fn surround_device_keeps_front_pair_and_silences_the_rest() {
        let mut out = [9.0f32; 6];
        write_frames(&mut out, 6, &[0.25, -0.25]);
        assert_eq!(out, [0.25, -0.25, 0.0, 0.0, 0.0, 0.0]);
    }

    #[test]
    fn integer_formats_convert() {
        let mut out = [0i16; 2];
        write_frames(&mut out, 2, &[1.0, -1.0]);
        assert!(out[0] > 32000 && out[1] < -32000);
    }
}
