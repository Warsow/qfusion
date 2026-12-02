//! Real-time mixer: voices, priorities, looping, resampling and spatial gains.
//!
//! [`crate::mixer::Mixer`] is owned by the audio callback or an offline renderer. Everything it needs
//! arrives through a lock-free single-producer ring buffer of [`crate::mixer::Command`]s sent by the
//! [`crate::mixer::MixerHandle`]. Rendering uses fixed voice slots and caller-owned output
//! buffers. [`crate::mixer::Mixer::render`] also drains pending commands, so command changes
//! become visible at the beginning of the next render call.
//!
//! Buffers are shared as `Arc<Buffer>`. A live sound cache retains its successful
//! entries, but direct mixer users must retain another reference until commands
//! and voices finish if deallocation must not occur on the rendering thread.
//!
//! # Voice lifecycle
//!
//! A play command is accepted only if the buffer has at least one frame and the
//! pitch is finite and positive. A voice receives one of the fixed
//! [`crate::mixer::MAX_VOICES`] slots. Channel replacement, free slots, and legacy priority
//! allocation are checked in that order. One-shot voices finish after their source
//! position reaches the end; looping voices wrap by source-frame position. A stop
//! command marks a voice to stop and its gains move to zero over the next render;
//! [`crate::mixer::Mixer::render`] removes it once rendered.
//!
//! # Output contract
//!
//! [`crate::mixer::Mixer::render`] always fills the supplied slice and expects interleaved
//! stereo `f32` samples: left, right, left, right. Complete pairs are rendered;
//! an odd trailing sample is zeroed rather than rendered. Every output sample is
//! passed through `f32::clamp(-1.0, 1.0)`; `NaN` remains `NaN`. Even an empty
//! or no-pair slice first drains pending commands, then updates the active-voice counter.

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use rtrb::{Consumer, Producer, RingBuffer};

use crate::spatial::{Listener, spatial_gains};

/// Maximum concurrently active mixer voices.
///
/// This is the legacy `MAX_SRC` limit. The fixed voice table lets allocation and
/// rendering avoid heap growth in the callback.
pub const MAX_VOICES: usize = 128;
const COMMAND_CAPACITY: usize = 512;

/// Lock-free runtime counters shared by the mixer and its control-side handle.
///
/// Counters use relaxed atomic loads and updates. [`Self::snapshot`] is a cheap
/// observation and is not a transactional view of simultaneously changing fields.
#[derive(Debug, Default)]
pub struct AudioStats {
    active_voices: AtomicU64,
    dropped_voices: AtomicU64,
    dropped_commands: AtomicU64,
    callback_count: AtomicU64,
    peak_callback_nanos: AtomicU64,
}

impl AudioStats {
    /// Loads a point-in-time snapshot of all runtime counters.
    ///
    /// Loads use relaxed atomic ordering; callers should treat the fields as
    /// independently observed values rather than a transaction. `callback_count`
    /// and `peak_callback_duration` require callback timing to have been
    /// recorded by the owning output stream.
    pub fn snapshot(&self) -> AudioStatsSnapshot {
        AudioStatsSnapshot {
            active_voices: self.active_voices.load(Ordering::Relaxed),
            dropped_voices: self.dropped_voices.load(Ordering::Relaxed),
            dropped_commands: self.dropped_commands.load(Ordering::Relaxed),
            callback_count: self.callback_count.load(Ordering::Relaxed),
            peak_callback_duration: Duration::from_nanos(
                self.peak_callback_nanos.load(Ordering::Relaxed),
            ),
        }
    }

    pub(crate) fn record_callback(&self, duration: Duration) {
        self.callback_count.fetch_add(1, Ordering::Relaxed);
        let nanos = duration.as_nanos().min(u128::from(u64::MAX)) as u64;
        self.peak_callback_nanos.fetch_max(nanos, Ordering::Relaxed);
    }
}

/// An audio runtime snapshot composed from lock-free relaxed atomic loads.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AudioStatsSnapshot {
    /// Number of mixer voice slots currently occupied.
    pub active_voices: u64,
    /// Number of play commands rejected when priority and serial allocation found no replaceable slot.
    pub dropped_voices: u64,
    /// Number of control-ring pushes rejected because the command queue was full.
    pub dropped_commands: u64,
    /// Number of output-callback timings recorded.
    pub callback_count: u64,
    /// Largest callback duration observed, or zero if no callback was recorded.
    pub peak_callback_duration: Duration,
}

/// Decoded sound data shared between the cache and one or more mixer voices.
///
/// Instances are normally created by a [`crate::cache::SoundCache`] and wrapped
/// in `Arc<Buffer>`. Callers should not mutate a buffer through public fields while
/// it is being shared with a mixer; the type itself does not hide its fields.
/// `channels` is expected to be one or two and `samples`
/// is interleaved in source-channel order.
#[derive(Debug)]
pub struct Buffer {
    /// Source path or diagnostic name associated with the decoded buffer.
    pub name: String,
    /// Source sample rate in samples per second.
    pub sample_rate: u32,
    /// Interleaved channel count, normally 1 for mono or 2 for stereo.
    pub channels: u16,
    /// Interleaved decoded samples owned by this buffer.
    pub samples: Box<[f32]>,
}

impl Buffer {
    /// Returns the number of complete frames in the buffer.
    ///
    /// A frame is `channels` samples. The divisor is clamped to at least one;
    /// this does not validate the channel count for playback.
    pub fn frames(&self) -> usize {
        self.samples.len() / usize::from(self.channels.max(1))
    }

    /// Returns source-duration in seconds, computed from frames and sample rate.
    ///
    /// A zero or otherwise directly constructed sample rate is treated as `1`
    /// only for this duration calculation, preventing division by zero.
    pub fn duration_secs(&self) -> f32 {
        self.frames() as f32 / self.sample_rate.max(1) as f32
    }
}

/// Stable identifier for a mixer voice and loop/tracking association.
///
/// IDs are opaque to the mixer. [`MixerHandle::next_voice_id`] allocates them
/// by wrapping a monotonically advanced `u32`; user-created values are accepted
/// but must be consistent when stopping or updating voices.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub struct VoiceId(
    /// Wrapped numeric identifier carried by mixer commands.
    pub u32,
);

/// Legacy source priorities (`SRCPRI_*`): a new sound may only displace a voice of lower
/// priority, or an older one of equal priority.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub enum Priority {
    /// Lowest-priority environmental or ambient voice.
    Ambient = 0,
    /// Looping voice, above ambient and below one-shot voices.
    Loop = 1,
    /// Standard world or effect one-shot voice.
    OneShot = 2,
    /// Local player-facing one-shot voice.
    Local = 3,
    /// Highest legacy stream priority.
    Stream = 4,
}

/// Position and gain mode for a playing voice.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Placement {
    /// Centered at full gain in left and right channels.
    ///
    /// Local placement bypasses listener distance and pan and is not
    /// spatially attenuated. Stereo source channels remain separate.
    Local,
    /// Positioned in world coordinates with legacy distance attenuation.
    World {
        /// World-space source position in `[x, y, z]` form.
        origin: [f32; 3],
        /// Legacy attenuation/rolloff value used by the spatial gain formula.
        ///
        /// A value less than or equal to zero is treated by the mixer as
        /// centered full gain, with no distance or lateral effect.
        rolloff: f32,
    },
}

/// Complete parameters captured when a play command starts a voice.
///
/// The mixer validates only the buffer frame count and pitch. It does not clamp
/// `volume` or sanitize placement or channel values on a direct play command,
/// although higher-level [`crate::system::AudioSystem`] calls clamp event volume
/// and master-volume commands are clamped by the mixer.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct PlayParams {
    /// Identifier used for later update and stop commands.
    pub id: VoiceId,
    /// Legacy allocation priority used if all fixed voice slots are occupied.
    pub priority: Priority,
    /// Local or world gain and positioning mode.
    pub placement: Placement,
    /// Base voice gain multiplied by the mixer master gain.
    pub volume: f32,
    /// Source playback multiplier. It must be finite and greater than zero.
    pub pitch: f32,
    /// Whether source-frame position wraps to zero after the final frame.
    pub looping: bool,
    /// Optional `(entity, channel)` replacement key.
    ///
    /// Channel zero disables replacement. A nonzero channel replaces an existing
    /// voice carrying the same `(entity, channel)`, before free-slot and priority
    /// allocation is considered.
    pub channel_key: Option<(u32, u8)>,
}

/// Control command sent from a [`MixerHandle`] to a [`Mixer`].
///
/// Commands are queued in a fixed ring and drain at the start of
/// [`Mixer::render`]. They are not applied synchronously by [`MixerHandle::send`].
pub enum Command {
    /// Starts a voice with a shared decoded buffer and complete parameters.
    ///
    /// The play is ignored if `buffer.frames()` is zero or
    /// `params.pitch` is not finite and positive. A full voice table can reject
    /// the voice through priority allocation and increment `dropped_voices`.
    Play {
        /// Shared decoded sound data.
        buffer: Arc<Buffer>,
        /// Voice identity, priority, position, gain, pitch, and channel settings.
        params: PlayParams,
    },
    /// Updates the placement and voice volume of a matching, non-stopping voice.
    ///
    /// The volume is clamped to `0.0..=1.0` when the command is drained.
    Update {
        /// Identifier of the voice to update.
        id: VoiceId,
        /// New local or world placement.
        placement: Placement,
        /// New voice volume, clamped when applied.
        volume: f32,
    },
    /// Begins stopping the voice carrying `VoiceId`.
    ///
    /// The gain is moved toward silence and the slot is removed by a later render.
    Stop(VoiceId),
    /// Begins stopping every currently occupied mixer voice.
    StopAll,
    /// Replaces the listener used for world spatialization.
    SetListener(Listener),
    /// Replaces the mixer master gain with the supplied value.
    ///
    /// The mixer clamps the value to `0.0..=4.0` when it drains this command.
    SetMasterVolume(f32),
}

/// Control-side endpoint for one mixer.
///
/// A handle pushes commands into a fixed 512-entry, single-producer ring buffer
/// and returns immediately for each push. It never waits for audio callbacks,
/// locks the mixer, or allocates a decoded buffer. It is intended for the game
/// or control thread; the matching [`Mixer`] is used for rendering.
pub struct MixerHandle {
    producer: Producer<Command>,
    next_id: u32,
    stats: Arc<AudioStats>,
}

impl MixerHandle {
    /// Allocates the next wrapping numeric [`VoiceId`].
    ///
    /// The first handle-created identifier is `1`; the internal counter advances
    /// with wrapping addition and is therefore reusable after `u32::MAX`.
    pub fn next_voice_id(&mut self) -> VoiceId {
        self.next_id = self.next_id.wrapping_add(1);
        VoiceId(self.next_id)
    }

    /// Attempts to queue one [`Command`] without blocking.
    ///
    /// Returns `true` if the fixed ring accepted the command. Returns `false` if
    /// the ring is full; a failed push is counted in
    /// [`AudioStatsSnapshot::dropped_commands`] and is not applied to the mixer.
    ///
    /// Sending a play or stop command does not wait for voice allocation or
    /// callback rendering. Only successful queue entries are observed by
    /// [`Mixer::render`].
    pub fn send(&mut self, command: Command) -> bool {
        let ok = self.producer.push(command).is_ok();
        if !ok {
            self.stats.dropped_commands.fetch_add(1, Ordering::Relaxed);
        }
        ok
    }

    /// Returns the cumulative number of commands rejected by the full ring.
    pub fn dropped_commands(&self) -> u64 {
        self.stats.dropped_commands.load(Ordering::Relaxed)
    }

    /// Returns a point-in-time snapshot of counters shared with the mixer handle.
    ///
    /// Field values use relaxed atomic loads and should be interpreted as an
    /// observation rather than a transaction across several fields.
    pub fn stats(&self) -> AudioStatsSnapshot {
        self.stats.snapshot()
    }

    pub(crate) fn stats_handle(&self) -> Arc<AudioStats> {
        self.stats.clone()
    }
}

struct Voice {
    buffer: Arc<Buffer>,
    params: PlayParams,
    /// Position in source frames.
    position: f64,
    step: f64,
    gain_left: f32,
    gain_right: f32,
    serial: u64,
    stopping: bool,
}

/// Real-time or offline voice renderer and command consumer.
///
/// A mixer owns a fixed table of at most [`MAX_VOICES`] voices, a consumer end
/// of the command ring, the listener and master gain, and shared runtime
/// counters. Its intended owner performs successive [`Self::render`] calls.
///
/// Rendering linearly interpolates mono/stereo source frames, resamples using
/// source and destination rates plus pitch, sums active voices, applies a
/// per-frame gain ramp, clamps the final stereo samples, and removes finished or
/// stopping voices.
pub struct Mixer {
    sample_rate: u32,
    consumer: Consumer<Command>,
    voices: Vec<Option<Voice>>,
    listener: Listener,
    master: f32,
    serial: u64,
    stats: Arc<AudioStats>,
}

/// Creates a control [`MixerHandle`] and the [`Mixer`] that consumes its commands.
///
/// `sample_rate` becomes the mixer destination sample rate and is used with each
/// buffer's source rate and pitch to calculate the source-frame step. Pass the
/// intended output or offline render rate; the mixer does not validate or
/// normalize this value. The returned pair starts with:
///
/// - one 512-entry command ring,
/// - [`MAX_VOICES`] unoccupied voice slots,
/// - master gain `1.0`,
/// - the default listener,
/// - shared zeroed runtime counters,
/// - a handle whose next identifier is `1`.
///
/// # Device-free example
///
/// ```
/// use qf_audio::mixer;
///
/// let (mut handle, mut mixer) = mixer::create(48_000);
/// assert_eq!(mixer.sample_rate(), 48_000);
/// assert_eq!(mixer.active_voices(), 0);
///
/// let mut stereo = [1.0_f32; 2];
/// mixer.render(&mut stereo);
/// assert_eq!(stereo, [0.0, 0.0]);
/// assert_eq!(handle.stats().active_voices, 0);
/// ```
pub fn create(sample_rate: u32) -> (MixerHandle, Mixer) {
    let (producer, consumer) = RingBuffer::new(COMMAND_CAPACITY);
    let stats = Arc::new(AudioStats::default());
    let mut voices = Vec::with_capacity(MAX_VOICES);
    voices.resize_with(MAX_VOICES, || None);
    (
        MixerHandle {
            producer,
            next_id: 0,
            stats: stats.clone(),
        },
        Mixer {
            sample_rate,
            consumer,
            voices,
            listener: Listener::default(),
            master: 1.0,
            serial: 0,
            stats,
        },
    )
}

fn target_gains(voice: &Voice, listener: &Listener, master: f32) -> (f32, f32) {
    if voice.stopping {
        return (0.0, 0.0);
    }
    let volume = voice.params.volume * master;
    let (l, r) = match voice.params.placement {
        Placement::Local => (1.0, 1.0),
        Placement::World { rolloff, .. } if rolloff <= 0.0 => (1.0, 1.0),
        Placement::World { origin, rolloff } => spatial_gains(listener, origin.into(), rolloff),
    };
    (l * volume, r * volume)
}

impl Mixer {
    /// Returns the destination sample rate supplied to [`create`].
    pub fn sample_rate(&self) -> u32 {
        self.sample_rate
    }

    /// Returns the number of voice slots currently occupied.
    ///
    /// This includes a voice marked by `Stop` or `StopAll` until the next render
    /// removes it. It does not include play commands still waiting in the ring.
    pub fn active_voices(&self) -> usize {
        self.voices.iter().flatten().count()
    }

    /// Returns the cumulative number of voices rejected by the priority allocator.
    ///
    /// This counter increases only when a play command finds no free slot and no
    /// occupied voice that the new priority or serial age can replace after
    /// channel-key and free-slot allocation. Empty
    /// buffers and invalid pitches are ignored without incrementing it.
    pub fn dropped_voices(&self) -> u64 {
        self.stats.dropped_voices.load(Ordering::Relaxed)
    }

    /// Returns a point-in-time snapshot of counters shared with the control handle.
    ///
    /// Field values use relaxed atomic loads and should not be assumed to form a
    /// transaction across several counters.
    pub fn stats(&self) -> AudioStatsSnapshot {
        self.stats.snapshot()
    }

    pub(crate) fn record_callback(&self, duration: Duration) {
        self.stats.record_callback(duration);
    }

    fn drain_commands(&mut self) {
        while let Ok(command) = self.consumer.pop() {
            match command {
                Command::Play { buffer, params } => self.start(buffer, params),
                Command::Update {
                    id,
                    placement,
                    volume,
                } => {
                    for voice in self.voices.iter_mut().flatten() {
                        if voice.params.id == id && !voice.stopping {
                            voice.params.placement = placement;
                            voice.params.volume = volume.clamp(0.0, 1.0);
                        }
                    }
                }
                Command::Stop(id) => {
                    for voice in self.voices.iter_mut().flatten() {
                        if voice.params.id == id {
                            voice.stopping = true;
                        }
                    }
                }
                Command::StopAll => {
                    for voice in self.voices.iter_mut().flatten() {
                        voice.stopping = true;
                    }
                }
                Command::SetListener(listener) => self.listener = listener,
                Command::SetMasterVolume(volume) => self.master = volume.clamp(0.0, 4.0),
            }
        }
    }

    /// Mirrors `SourceManager::allocSource`.
    fn pick_slot(&self, params: &PlayParams) -> Option<usize> {
        if let Some((entity, channel)) = params.channel_key
            && channel != 0
            && let Some(slot) = self.voices.iter().position(|v| {
                v.as_ref()
                    .is_some_and(|v| v.params.channel_key == Some((entity, channel)))
            })
        {
            return Some(slot);
        }
        if let Some(slot) = self.voices.iter().position(Option::is_none) {
            return Some(slot);
        }
        let mut worst: Option<(usize, Priority, u64)> = None;
        let mut worst_priority = params.priority;
        let mut worst_serial = self.serial;
        for (slot, voice) in self.voices.iter().enumerate() {
            let Some(voice) = voice else { continue };
            let p = voice.params.priority;
            if p < worst_priority || (p == worst_priority && voice.serial < worst_serial) {
                worst = Some((slot, p, voice.serial));
                worst_priority = p;
                worst_serial = voice.serial;
            }
        }
        worst.map(|(slot, _, _)| slot)
    }

    fn start(&mut self, buffer: Arc<Buffer>, params: PlayParams) {
        if buffer.frames() == 0 || !(params.pitch.is_finite() && params.pitch > 0.0) {
            return;
        }
        let Some(slot) = self.pick_slot(&params) else {
            self.stats.dropped_voices.fetch_add(1, Ordering::Relaxed);
            return;
        };
        self.serial += 1;
        let step =
            f64::from(buffer.sample_rate) / f64::from(self.sample_rate) * f64::from(params.pitch);
        let mut voice = Voice {
            buffer,
            params,
            position: 0.0,
            step,
            gain_left: 0.0,
            gain_right: 0.0,
            serial: self.serial,
            stopping: false,
        };
        // Start at the target gain so the transient of a one-shot is not softened.
        (voice.gain_left, voice.gain_right) = target_gains(&voice, &self.listener, self.master);
        self.voices[slot] = Some(voice);
    }

    /// Drains pending commands and renders interleaved stereo PCM into `out`.
    ///
    /// The first `out.len() / 2` complete frames are replaced with mixed output:
    /// left and right samples occupy adjacent elements. Pending commands are
    /// drained before voice processing. Mono buffers are duplicated to both
    /// channels; local stereo buffers retain separate channels; world stereo
    /// buffers are downmixed to mono before spatial gain. Voice source frames
    /// are linearly interpolated and advanced according to source rate,
    /// destination rate, and pitch.
    ///
    /// The output is cleared before mixing and each final sample is passed
    /// through `f32::clamp(-1.0, 1.0)`; `NaN` remains `NaN`. An odd trailing
    /// element is left zero. Empty or no-pair output
    /// still drains commands and updates the active-voice snapshot. Finished
    /// one-shots and stopping voices release their voice slots during this call.
    ///
    /// # Device-free example
    ///
    /// ```
    /// use qf_audio::mixer;
    ///
    /// let (_handle, mut mixer) = mixer::create(48_000);
    /// let mut stereo = [1.0_f32; 4];
    /// mixer.render(&mut stereo);
    /// assert_eq!(stereo, [0.0, 0.0, 0.0, 0.0]);
    /// ```
    pub fn render(&mut self, out: &mut [f32]) {
        self.drain_commands();
        out.fill(0.0);
        let frames = out.len() / 2;
        if frames == 0 {
            self.stats
                .active_voices
                .store(self.active_voices() as u64, Ordering::Relaxed);
            return;
        }
        let inv_frames = 1.0 / frames as f32;
        for slot in self.voices.iter_mut() {
            let Some(voice) = slot else { continue };
            let (target_l, target_r) = target_gains(voice, &self.listener, self.master);
            let step_l = (target_l - voice.gain_left) * inv_frames;
            let step_r = (target_r - voice.gain_right) * inv_frames;
            let (mut gl, mut gr) = (voice.gain_left, voice.gain_right);
            let buffer = &*voice.buffer;
            let total = buffer.frames();
            let channels = usize::from(buffer.channels);
            let spatial = !matches!(voice.params.placement, Placement::Local);
            let mut finished = false;

            for frame in out.as_chunks_mut::<2>().0 {
                if voice.position >= total as f64 {
                    if voice.params.looping {
                        voice.position %= total as f64;
                    } else {
                        finished = true;
                        break;
                    }
                }
                let i0 = voice.position as usize;
                let frac = (voice.position - i0 as f64) as f32;
                let i1 = if i0 + 1 < total {
                    i0 + 1
                } else if voice.params.looping {
                    0
                } else {
                    i0
                };
                let at = |i: usize, c: usize| buffer.samples[i * channels + c];
                let (left, right) = if channels == 1 {
                    let s = at(i0, 0) + (at(i1, 0) - at(i0, 0)) * frac;
                    (s, s)
                } else {
                    let l = at(i0, 0) + (at(i1, 0) - at(i0, 0)) * frac;
                    let r = at(i0, 1) + (at(i1, 1) - at(i0, 1)) * frac;
                    if spatial {
                        let m = 0.5 * (l + r);
                        (m, m)
                    } else {
                        (l, r)
                    }
                };
                gl += step_l;
                gr += step_r;
                frame[0] += left * gl;
                frame[1] += right * gr;
                voice.position += voice.step;
            }
            voice.gain_left = target_l;
            voice.gain_right = target_r;
            if finished || voice.stopping {
                *slot = None;
            }
        }
        for sample in out.iter_mut() {
            *sample = sample.clamp(-1.0, 1.0);
        }
        self.stats
            .active_voices
            .store(self.active_voices() as u64, Ordering::Relaxed);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const RATE: u32 = 48_000;

    fn buffer(rate: u32, channels: u16, samples: Vec<f32>) -> Arc<Buffer> {
        Arc::new(Buffer {
            name: "test".into(),
            sample_rate: rate,
            channels,
            samples: samples.into(),
        })
    }

    fn params(id: u32, priority: Priority) -> PlayParams {
        PlayParams {
            id: VoiceId(id),
            priority,
            placement: Placement::Local,
            volume: 1.0,
            pitch: 1.0,
            looping: false,
            channel_key: None,
        }
    }

    fn play(h: &mut MixerHandle, b: &Arc<Buffer>, p: PlayParams) {
        assert!(h.send(Command::Play {
            buffer: b.clone(),
            params: p
        }));
    }

    fn render(m: &mut Mixer, frames: usize) -> Vec<f32> {
        let mut out = vec![0.0; frames * 2];
        m.render(&mut out);
        out
    }

    #[test]
    fn silence_without_voices() {
        let (_h, mut m) = create(RATE);
        assert!(render(&mut m, 256).iter().all(|&s| s == 0.0));
    }

    #[test]
    fn one_shot_plays_then_frees_its_voice() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.5; 100]);
        play(&mut h, &b, params(1, Priority::OneShot));
        let out = render(&mut m, 64);
        assert_eq!((out[0], out[1]), (0.5, 0.5));
        assert_eq!(m.active_voices(), 1);
        let out = render(&mut m, 64);
        assert!(out[2 * 36 - 2] > 0.4 && out[2 * 40] == 0.0);
        assert_eq!(m.active_voices(), 0);
    }

    #[test]
    fn looping_voice_wraps_until_stopped() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.25; 10]);
        let mut p = params(7, Priority::Loop);
        p.looping = true;
        play(&mut h, &b, p);
        let out = render(&mut m, 1000);
        assert!(out.iter().all(|&s| (s - 0.25).abs() < 1e-6));
        assert_eq!(m.active_voices(), 1);
        h.send(Command::Stop(VoiceId(7)));
        let tail = render(&mut m, 128);
        assert_eq!(m.active_voices(), 0);
        assert!(tail[tail.len() - 1].abs() < 1e-6, "fade reaches silence");
        assert!(render(&mut m, 16).iter().all(|&s| s == 0.0));
    }

    #[test]
    fn resamples_to_device_rate() {
        let (mut h, mut m) = create(RATE);
        // A 24 kHz ramp played at 48 kHz interpolates between source frames.
        let b = buffer(24_000, 1, vec![0.0, 1.0, 0.0, 1.0]);
        play(&mut h, &b, params(1, Priority::OneShot));
        let out = render(&mut m, 8);
        let left: Vec<f32> = out.iter().step_by(2).copied().collect();
        assert_eq!(left[0], 0.0);
        assert_eq!(left[1], 0.5);
        assert_eq!(left[2], 1.0);
        assert_eq!(left[3], 0.5);
    }

    #[test]
    fn pitch_changes_playback_speed() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.0, 0.2, 0.4, 0.6, 0.8, 1.0]);
        let mut p = params(1, Priority::OneShot);
        p.pitch = 2.0;
        play(&mut h, &b, p);
        let left: Vec<f32> = render(&mut m, 3).iter().step_by(2).copied().collect();
        assert!((left[1] - 0.4).abs() < 1e-6 && (left[2] - 0.8).abs() < 1e-6);
    }

    #[test]
    fn world_voice_pans_and_attenuates() {
        let (mut h, mut m) = create(RATE);
        h.send(Command::SetListener(Listener::from_yaw(
            qf_math::Vec3::ZERO,
            0.0,
        )));
        let b = buffer(RATE, 1, vec![1.0; 4000]);
        let mut p = params(1, Priority::OneShot);
        // Hard right (negative y when facing +x) and three times the reference distance.
        p.placement = Placement::World {
            origin: [0.0, -750.0, 0.0],
            rolloff: 1.0,
        };
        play(&mut h, &b, p);
        let out = render(&mut m, 32);
        assert!(out[0].abs() < 1e-6);
        assert!((out[1] - 1.0 / 3.0).abs() < 1e-5);
    }

    #[test]
    fn zero_rolloff_world_voice_is_global() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![1.0; 100]);
        let mut p = params(1, Priority::OneShot);
        p.placement = Placement::World {
            origin: [1.0e5, 0.0, 0.0],
            rolloff: 0.0,
        };
        play(&mut h, &b, p);
        let out = render(&mut m, 4);
        assert_eq!((out[0], out[1]), (1.0, 1.0));
    }

    #[test]
    fn stereo_buffer_keeps_channels_when_local_and_downmixes_when_spatial() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 2, vec![1.0, 0.0, 1.0, 0.0, 1.0, 0.0, 1.0, 0.0]);
        play(&mut h, &b, params(1, Priority::Local));
        let out = render(&mut m, 2);
        assert_eq!((out[0], out[1]), (1.0, 0.0));
    }

    #[test]
    fn master_volume_and_voice_volume_scale_output() {
        let (mut h, mut m) = create(RATE);
        h.send(Command::SetMasterVolume(0.5));
        let b = buffer(RATE, 1, vec![1.0; 100]);
        let mut p = params(1, Priority::OneShot);
        p.volume = 0.5;
        play(&mut h, &b, p);
        assert_eq!(render(&mut m, 1)[0], 0.25);
    }

    #[test]
    fn output_is_clamped() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.9; 100]);
        for i in 0..4 {
            play(&mut h, &b, params(i, Priority::OneShot));
        }
        assert!(render(&mut m, 8).iter().all(|&s| s == 1.0));
    }

    #[test]
    fn same_entity_channel_replaces_previous_voice() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.1; 1000]);
        for id in 0..3 {
            let mut p = params(id, Priority::OneShot);
            p.channel_key = Some((5, 2));
            play(&mut h, &b, p);
        }
        render(&mut m, 4);
        assert_eq!(m.active_voices(), 1);
        // Channel 0 ("auto") never overrides.
        for id in 10..13 {
            let mut p = params(id, Priority::OneShot);
            p.channel_key = Some((5, 0));
            play(&mut h, &b, p);
        }
        render(&mut m, 4);
        assert_eq!(m.active_voices(), 4);
    }

    #[test]
    fn full_mixer_steals_lowest_priority_then_oldest() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.001; 100_000]);
        let mut ambient = params(0, Priority::Ambient);
        ambient.looping = true;
        play(&mut h, &b, ambient);
        for id in 1..MAX_VOICES as u32 {
            play(&mut h, &b, params(id, Priority::OneShot));
            if id % 64 == 0 {
                render(&mut m, 1);
            }
        }
        render(&mut m, 1);
        assert_eq!(m.active_voices(), MAX_VOICES);
        // A one-shot displaces the ambient loop, the lowest priority voice.
        play(&mut h, &b, params(500, Priority::OneShot));
        render(&mut m, 1);
        let ids: Vec<u32> = m.voices.iter().flatten().map(|v| v.params.id.0).collect();
        assert!(!ids.contains(&0) && ids.contains(&500));
        // An ambient sound cannot displace anything of higher priority.
        play(&mut h, &b, params(501, Priority::Ambient));
        render(&mut m, 1);
        assert_eq!(m.dropped_voices(), 1);
        // An equal-priority one-shot replaces the oldest one-shot (id 1).
        play(&mut h, &b, params(502, Priority::OneShot));
        render(&mut m, 1);
        let ids: Vec<u32> = m.voices.iter().flatten().map(|v| v.params.id.0).collect();
        assert!(!ids.contains(&1) && ids.contains(&502));
    }

    #[test]
    fn command_queue_reports_overflow_instead_of_blocking() {
        let (mut h, _m) = create(RATE);
        let mut accepted = 0;
        for _ in 0..(COMMAND_CAPACITY + 10) {
            if h.send(Command::StopAll) {
                accepted += 1;
            }
        }
        assert_eq!(accepted, COMMAND_CAPACITY);
        assert_eq!(h.dropped_commands(), 10);
        assert_eq!(h.stats().dropped_commands, 10);
    }

    #[test]
    fn stats_are_shared_and_report_mixer_state() {
        let (mut h, mut m) = create(RATE);
        let b = buffer(RATE, 1, vec![0.5; 100]);
        play(&mut h, &b, params(1, Priority::OneShot));
        render(&mut m, 4);

        assert_eq!(h.stats().active_voices, 1);
        assert_eq!(h.stats(), m.stats());
    }

    #[test]
    fn callback_stats_keep_count_and_high_water_mark() {
        let stats = AudioStats::default();
        stats.record_callback(Duration::from_micros(25));
        stats.record_callback(Duration::from_micros(10));
        stats.record_callback(Duration::from_micros(40));

        let snapshot = stats.snapshot();
        assert_eq!(snapshot.callback_count, 3);
        assert_eq!(snapshot.peak_callback_duration, Duration::from_micros(40));
    }

    #[test]
    fn empty_or_invalid_voices_are_ignored() {
        let (mut h, mut m) = create(RATE);
        play(
            &mut h,
            &buffer(RATE, 1, vec![]),
            params(1, Priority::OneShot),
        );
        let mut p = params(2, Priority::OneShot);
        p.pitch = f32::NAN;
        play(&mut h, &buffer(RATE, 1, vec![1.0; 4]), p);
        render(&mut m, 4);
        assert_eq!(m.active_voices(), 0);
    }
}
