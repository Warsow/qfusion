//! Game-facing audio front end for [`qf_sim::sound::SoundEvent`] values.
//!
//! [`crate::system::AudioSystem`] owns a [`crate::mixer::MixerHandle`] and a [`crate::cache::SoundCache`]. Its
//! control methods send listener, master-volume, loop, and stop commands to the
//! real-time or offline mixer, while `handle_event` loads decoded assets before
//! queuing play or update commands.
//!
//! The system has two distinct content-failure behaviors:
//!
//! * An asset configured with [`crate::system::AudioSystem::add_fallback`] may substitute a
//!   fallback only when the original asset is missing. A decode failure never
//!   activates that substitution.
//! * [`crate::system::AudioSystem::take_reports`] drains human-readable diagnostics. Missing
//!   and undecodable files are reported once per name while the system is alive;
//!   successful fallback substitutions are also reported once.
//!
//! Local and world sound placement are translated according to the legacy priority
//! and channel rules. Local one-shot sounds have `Local` priority, world one-shots
//! have `OneShot`, and looping local/world sounds use `Loop`. Local one-shots on
//! named entity channels replace an existing voice on the same entity/channel.
//! Queue overflow and voice priority rejection are recorded by the mixer and are
//! not converted into load reports.
//!
//! # Device-free example
//!
//! ```
//! use qf_audio::cache::SoundSource;
//! use qf_audio::mixer;
//! use qf_audio::system::AudioSystem;
//! use qf_sim::sound::{
//!     SoundChannel, SoundEvent, SoundName, SoundPosition,
//! };
//!
//! struct EmptySource;
//! impl SoundSource for EmptySource {
//!     fn read(&self, _path: &str) -> Option<Vec<u8>> {
//!         None
//!     }
//! }
//!
//! let (handle, mut mixer) = mixer::create(48_000);
//! let mut audio = AudioSystem::new(handle, EmptySource);
//! audio.handle_event(&SoundEvent::Play {
//!     sound: SoundName::Path("sounds/missing".into()),
//!     position: SoundPosition::Local,
//!     volume: 1.0,
//!     channel: SoundChannel::Auto,
//! });
//! assert_eq!(audio.take_reports().len(), 1);
//! let mut stereo = [0.0_f32; 4];
//! mixer.render(&mut stereo);
//! assert_eq!(stereo, [0.0, 0.0, 0.0, 0.0]);
//! ```

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use qf_sim::sound::{
    PlayerSound, SOUND_JUMPPAD, SOUND_LAUNCHPAD, SOUND_TELEPORT_IN, SOUND_TELEPORT_OUT,
    SOUND_WALLJUMP_FAILED, SoundChannel, SoundEvent, SoundName, SoundPosition,
    WEAPON_AND_ITEM_SOUNDS,
};

use crate::cache::{SoundCache, SoundError, SoundSource};
use crate::mixer::{
    AudioStatsSnapshot, Buffer, Command, MixerHandle, Placement, PlayParams, Priority, VoiceId,
};
use crate::spatial::Listener;

/// Initial master volume used by [`AudioSystem::new`].
///
/// This is the legacy `s_volume` default (`0.8`). The mixer later clamps any
/// master-volume command to `0.0..=4.0`.
pub const DEFAULT_MASTER_VOLUME: f32 = 0.8;
/// Player-model directory used until [`AudioSystem::set_player_model`] replaces it.
///
/// Model-dependent names such as jump and dash sounds resolve below this stock
/// model name until a client chooses another.
pub const DEFAULT_PLAYER_MODEL: &str = "padpork";
/// Entity id used for channel replacement of the local player's sounds.
const LOCAL_PLAYER_ENTITY: u32 = u32::MAX;

fn channel_number(channel: SoundChannel) -> u8 {
    match channel {
        SoundChannel::Auto => 0,
        SoundChannel::Pain => 1,
        SoundChannel::Voice => 2,
        SoundChannel::Item => 3,
        SoundChannel::Body => 4,
        SoundChannel::MuzzleFlash => 5,
    }
}

/// Number of recorded variants for each player sound in the stock content.
fn variants(sound: PlayerSound) -> u32 {
    match sound {
        PlayerSound::Jump | PlayerSound::Dash | PlayerSound::WallJump => 2,
        PlayerSound::Fall(_) => 1,
    }
}

/// Resolves a model-dependent player sound to its stock asset path.
///
/// Jump, dash, and wall-jump sounds have two recorded variants; the supplied
/// variant wraps through `1` and `2`. Fall sounds have one recorded set and map
/// levels from zero through two to `fall_0`, `fall_1`, and `fall_2`; the
/// implementation clamps fall levels above two to `fall_2`.
///
/// # Example
///
/// ```
/// use qf_audio::system::player_sound_path;
/// use qf_sim::sound::PlayerSound;
///
/// assert_eq!(
///     player_sound_path("padpork", PlayerSound::Jump, 3),
///     "sounds/players/padpork/jump_2",
/// );
/// assert_eq!(
///     player_sound_path("padpork", PlayerSound::Fall(9), 0),
///     "sounds/players/padpork/fall_2",
/// );
/// ```
pub fn player_sound_path(model: &str, sound: PlayerSound, variant: u32) -> String {
    let n = variant % variants(sound) + 1;
    let file = match sound {
        PlayerSound::Jump => format!("jump_{n}"),
        PlayerSound::Dash => format!("dash_{n}"),
        PlayerSound::WallJump => format!("wj_{n}"),
        PlayerSound::Fall(level) => format!("fall_{}", level.min(2)),
    };
    qf_content::assets::paths::player_sound(model, &file)
}

/// Returns every stock asset requested by known built-in sounds and player events.
///
/// The list includes teleport, jump-pad and launch-pad effects, wall-jump failure,
/// both variants of jump/dash/wall-jump player sounds, fall levels zero through
/// two, and every weapon and item sound in
/// [`qf_sim::sound::WEAPON_AND_ITEM_SOUNDS`]. It is suitable for
/// [`AudioSystem::preload`], but [`AudioSystem::preload_builtin`] adds no
/// other speaker or mover assets discovered by the map or entity system.
pub fn builtin_sound_paths(model: &str) -> Vec<String> {
    let mut paths = vec![
        SOUND_TELEPORT_IN.to_string(),
        SOUND_TELEPORT_OUT.to_string(),
        SOUND_JUMPPAD.to_string(),
        SOUND_LAUNCHPAD.to_string(),
        SOUND_WALLJUMP_FAILED.to_string(),
    ];
    for sound in [PlayerSound::Jump, PlayerSound::Dash, PlayerSound::WallJump] {
        for v in 0..variants(sound) {
            paths.push(player_sound_path(model, sound, v));
        }
    }
    for level in 0..3 {
        paths.push(player_sound_path(model, PlayerSound::Fall(level), 0));
    }
    paths.extend(WEAPON_AND_ITEM_SOUNDS.iter().map(|s| (*s).to_string()));
    paths
}

/// Control-side adapter between simulation sound events and a mixer.
///
/// `AudioSystem` retains a source cache, loop-key bookkeeping, player-model
/// state, and fallback/report state. It does not own an output stream or a
/// [`crate::mixer::Mixer`]; construct those separately and pass the matching
/// [`MixerHandle`] to [`Self::new`].
///
/// The system is intended for game-thread use. `handle_event` may read and decode
/// content from `S`, and `preload` is likewise synchronous; repeated asset lookups
/// are memoized by the cache. Commands are pushed into the mixer ring rather than
/// rendered directly.
pub struct AudioSystem<S> {
    handle: MixerHandle,
    cache: SoundCache<S>,
    player_model: String,
    loops: HashMap<u32, (VoiceId, String)>,
    reported: HashSet<String>,
    reports: Vec<String>,
    fallbacks: HashMap<String, String>,
    rng: u32,
}

impl<S: SoundSource> AudioSystem<S> {
    /// Creates the control-side system around `handle` and `source`.
    ///
    /// It creates an empty [`crate::cache::SoundCache`], selects
    /// [`DEFAULT_PLAYER_MODEL`], installs an empty fallback table and loop map,
    /// and sends [`crate::mixer::Command::SetMasterVolume`] with
    /// [`DEFAULT_MASTER_VOLUME`] to the mixer. The source is retained for later
    /// cache reads. This constructor does not open a device or preload assets.
    pub fn new(mut handle: MixerHandle, source: S) -> Self {
        handle.send(Command::SetMasterVolume(DEFAULT_MASTER_VOLUME));
        Self {
            handle,
            cache: SoundCache::new(source),
            player_model: DEFAULT_PLAYER_MODEL.to_string(),
            loops: HashMap::new(),
            reported: HashSet::new(),
            reports: Vec::new(),
            fallbacks: HashMap::new(),
            rng: 0x2545_f491,
        }
    }

    /// Changes the model used to resolve [`qf_sim::sound::SoundName::Player`].
    ///
    /// The string is stored verbatim and used by [`player_sound_path`] for future
    /// resolution. It does not rewrite or restart already active voices.
    pub fn set_player_model(&mut self, model: &str) {
        self.player_model = model.to_string();
    }

    /// Sends a new master volume to the mixer.
    ///
    /// The value is passed through this command without a system-side clamp.
    /// [`crate::mixer::Mixer`] clamps it to `0.0..=4.0` when it drains the
    /// command. Queue rejection is counted on the [`MixerHandle`] and is available
    /// through [`Self::dropped_commands`] and [`Self::stats`].
    pub fn set_master_volume(&mut self, volume: f32) {
        self.handle.send(Command::SetMasterVolume(volume));
    }

    /// Sends a listener origin and yaw to the mixer.
    ///
    /// Yaw is in degrees and is converted with the listener conventions in
    /// [`crate::spatial::Listener::from_yaw`]. Pitch and roll are not inputs.
    pub fn set_listener(&mut self, origin: qf_math::Vec3, yaw_degrees: f32) {
        self.handle.send(Command::SetListener(Listener::from_yaw(
            origin,
            yaw_degrees,
        )));
    }

    /// Stops every mixer voice and forgets all tracked loop keys.
    ///
    /// This sends [`crate::mixer::Command::StopAll`]. The mixer marks active voices
    /// for stopping and removes them during the next render; this method does not
    /// wait for callback completion.
    pub fn stop_all(&mut self) {
        self.loops.clear();
        self.handle.send(Command::StopAll);
    }

    /// Returns the number of mixer commands dropped by a full control ring.
    ///
    /// This is a counter shared with the mixer handle and audio device wrapper.
    /// It does not include a missing/undecodable asset, which is reported through
    /// [`Self::take_reports`].
    pub fn dropped_commands(&self) -> u64 {
        self.handle.dropped_commands()
    }

    /// Returns a point-in-time snapshot of mixer runtime counters.
    ///
    /// The snapshot includes active, dropped-voice, and dropped-command counts,
    /// callback count, and peak callback duration. See
    /// [`crate::mixer::AudioStatsSnapshot`] for field semantics.
    pub fn stats(&self) -> AudioStatsSnapshot {
        self.handle.stats()
    }

    /// Registers an exact-name fallback for an asset that is missing.
    ///
    /// If `name` is not readable through the cache, `fallback` is loaded and used
    /// for that event or preload call. The successful substitution is reported once
    /// through [`Self::take_reports`] as a diagnostic. If `fallback` is also
    /// missing or cannot decode, it is reported as the load error instead.
    ///
    /// A fallback is considered only for [`crate::cache::SoundError::NotFound`].
    /// Readable but corrupt or unsupported content produces
    /// [`crate::cache::SoundError::Decode`] and is never replaced.
    pub fn add_fallback(&mut self, name: &str, fallback: &str) {
        self.fallbacks
            .insert(name.to_string(), fallback.to_string());
    }

    fn load(&mut self, name: &str) -> Result<Arc<Buffer>, SoundError> {
        match self.cache.get(name) {
            Err(SoundError::NotFound { .. }) if self.fallbacks.contains_key(name) => {
                let fallback = self.fallbacks[name].clone();
                let buffer = self.cache.get(&fallback)?;
                self.report(name, format!("'{name}' is missing; using '{fallback}'"));
                Ok(buffer)
            }
            other => other,
        }
    }

    /// Removes and returns pending human-readable content diagnostics.
    ///
    /// Each distinct name key is reported only once per system lifetime. Draining
    /// the queue does not reset that de-duplication set, so a later call to
    /// [`Self::take_reports`] is empty until a new, different name produces a
    /// report. Missing and decode errors are included, as is an opt-in fallback
    /// substitution. The same report text is not produced again.
    ///
    /// Taking reports never changes cache entries or mixer state.
    pub fn take_reports(&mut self) -> Vec<String> {
        std::mem::take(&mut self.reports)
    }

    fn report(&mut self, key: &str, message: String) {
        if self.reported.insert(key.to_string()) {
            self.reports.push(message);
        }
    }

    /// Loads and decodes an iterable of sound names ahead of playback.
    ///
    /// Each item is converted to `&str` through `AsRef<str>`. Successful buffers
    /// are retained by the cache, so later event handling can reuse the `Arc`
    /// without another source read or decode. Missing names and decode failures
    /// are added once to the pending report queue; fallback rules from
    /// [`Self::add_fallback`] apply during loading.
    ///
    /// Preloading is synchronous and may read or decode every new name. It does
    /// not send play or loop commands. `take_reports` should be called to collect
    /// diagnostics after preloading.
    pub fn preload<I, N>(&mut self, names: I)
    where
        I: IntoIterator<Item = N>,
        N: AsRef<str>,
    {
        profiling::scope!("qf_audio::preload");
        for name in names {
            let name = name.as_ref();
            if let Err(error) = self.load(name) {
                self.report(name, error.to_string());
            }
        }
    }

    /// Preloads the stock built-in and weapon/item asset names for the current player model.
    ///
    /// This calls [`Self::preload`] with [`builtin_sound_paths`] and therefore also
    /// collects missing or undecodable built-in assets in the report queue.
    /// Map-speaker and mover names are not included; preload those separately
    /// using [`Self::preload`] when they are known.
    pub fn preload_builtin(&mut self) {
        let paths = builtin_sound_paths(&self.player_model);
        self.preload(paths);
    }

    fn next_random(&mut self) -> u32 {
        let mut x = self.rng;
        x ^= x << 13;
        x ^= x >> 17;
        x ^= x << 5;
        self.rng = x;
        x
    }

    fn resolve(&mut self, name: &SoundName) -> String {
        match name {
            SoundName::Path(path) => path.clone(),
            SoundName::Player(sound) => {
                let variant = self.next_random() >> 8;
                player_sound_path(&self.player_model, *sound, variant)
            }
        }
    }

    /// Applies one simulation [`qf_sim::sound::SoundEvent`] to the cache and mixer.
    ///
    /// - `Play` resolves a path or player-model variant and queues a one-shot or
    ///   channel-managed voice. Local one-shots use `Local` priority; world
    ///   one-shots use `OneShot`.
    /// - `LoopStart` updates an existing voice if the loop key and resolved path
    ///   are unchanged, so position and volume change without restarting it. A
    ///   changed path stops the old loop first and starts the new one.
    /// - `LoopStop` removes the loop key and queues `Stop` for its voice.
    ///
    /// Volume on play events is clamped to `0.0..=1.0`. World placement is used
    /// only when attenuation is greater than zero; zero or negative attenuation
    /// is treated as local placement. Local named channels replace an existing
    /// local voice on the same `(entity, channel)`.
    ///
    /// Missing content without a successful opt-in fallback, and undecodable
    /// content, produce one pending diagnostic and no play command. A successful
    /// fallback instead plays the fallback and reports its substitution once.
    /// Mixer ring overflow and priority rejection are mixer counters rather than method
    /// return values: this method has no `Result` and reports no queue failure.
    ///
    /// # Example
    ///
    /// ```
    /// use qf_audio::cache::SoundSource;
    /// use qf_audio::mixer;
    /// use qf_audio::system::AudioSystem;
    /// use qf_sim::sound::{
    ///     SoundChannel, SoundEvent, SoundName, SoundPosition,
    /// };
    ///
    /// struct EmptySource;
    /// impl SoundSource for EmptySource {
    ///     fn read(&self, _path: &str) -> Option<Vec<u8>> {
    ///         None
    ///     }
    /// }
    ///
    /// let (handle, mut mixer) = mixer::create(48_000);
    /// let mut audio = AudioSystem::new(handle, EmptySource);
    /// audio.handle_event(&SoundEvent::Play {
    ///     sound: SoundName::Path("missing".into()),
    ///     position: SoundPosition::Local,
    ///     volume: 1.0,
    ///     channel: SoundChannel::Auto,
    /// });
    /// assert_eq!(audio.take_reports().len(), 1);
    ///
    /// let mut out = [0.0_f32; 2];
    /// mixer.render(&mut out);
    /// assert_eq!(out, [0.0, 0.0]);
    /// ```
    pub fn handle_event(&mut self, event: &SoundEvent) {
        match event {
            SoundEvent::Play {
                sound,
                position,
                volume,
                channel,
            } => {
                let id = self.handle.next_voice_id();
                let channel = channel_number(*channel);
                let path = self.resolve(sound);
                self.start(&path, *position, *volume, false, id, channel);
            }
            SoundEvent::LoopStart {
                key,
                sound,
                position,
                volume,
            } => {
                let path = self.resolve(sound);
                if let Some(&(id, ref active_path)) = self.loops.get(key)
                    && *active_path == path
                {
                    let (placement, _) = placement_and_priority(*position, true);
                    self.handle.send(Command::Update {
                        id,
                        placement,
                        volume: volume.clamp(0.0, 1.0),
                    });
                    return;
                }
                if let Some((old, _)) = self.loops.remove(key) {
                    self.handle.send(Command::Stop(old));
                }
                let id = self.handle.next_voice_id();
                if self.start(&path, *position, *volume, true, id, 0) {
                    self.loops.insert(*key, (id, path));
                }
            }
            SoundEvent::LoopStop { key } => {
                if let Some((id, _)) = self.loops.remove(key) {
                    self.handle.send(Command::Stop(id));
                }
            }
        }
    }

    fn start(
        &mut self,
        path: &str,
        position: SoundPosition,
        volume: f32,
        looping: bool,
        id: VoiceId,
        channel: u8,
    ) -> bool {
        let buffer = match self.load(path) {
            Ok(buffer) => buffer,
            Err(error) => {
                self.report(path, error.to_string());
                return false;
            }
        };
        let (placement, priority) = placement_and_priority(position, looping);
        let channel_key = (channel != 0 && matches!(placement, Placement::Local))
            .then_some((LOCAL_PLAYER_ENTITY, channel));
        self.handle.send(Command::Play {
            buffer,
            params: PlayParams {
                id,
                priority,
                placement,
                volume: volume.clamp(0.0, 1.0),
                pitch: 1.0,
                looping,
                channel_key,
            },
        });
        true
    }
}

fn placement_and_priority(position: SoundPosition, looping: bool) -> (Placement, Priority) {
    match position {
        SoundPosition::World {
            origin,
            attenuation,
        } if attenuation > 0.0 => (
            Placement::World {
                origin: origin.to_array(),
                rolloff: attenuation,
            },
            if looping {
                Priority::Loop
            } else {
                Priority::OneShot
            },
        ),
        _ => (
            Placement::Local,
            if looping {
                Priority::Loop
            } else {
                Priority::Local
            },
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::decode::tests::make_wav;
    use crate::mixer::{self, Mixer};
    use qf_sim::sound::{ATTN_NORM, SoundChannel};

    const RATE: u32 = 8000;

    #[derive(Default)]
    struct Files(HashMap<String, Vec<u8>>);

    impl SoundSource for Files {
        fn read(&self, path: &str) -> Option<Vec<u8>> {
            self.0.get(path).cloned()
        }
    }

    fn system(files: &[(&str, Vec<u8>)]) -> (AudioSystem<Files>, Mixer) {
        let (handle, mixer) = mixer::create(RATE);
        let mut src = Files::default();
        for (name, data) in files {
            src.0.insert(name.to_string(), data.clone());
        }
        (AudioSystem::new(handle, src), mixer)
    }

    #[test]
    fn missing_sound_uses_opt_in_fallback_and_reports_once() {
        let (mut sys, mut mixer) = system(&[("sounds/a.wav", tone())]);
        sys.add_fallback("sounds/b", "sounds/a");
        for _ in 0..2 {
            play_world(&mut sys, "sounds/b", [0.0; 3]);
        }
        render(&mut mixer, 8);
        assert_eq!(mixer.active_voices(), 2);
        let reports = sys.take_reports();
        assert_eq!(
            reports
                .iter()
                .filter(|r| r.contains("using 'sounds/a'"))
                .count(),
            1
        );
    }

    fn tone() -> Vec<u8> {
        make_wav(RATE, 1, &[16384; 800])
    }

    fn render(mixer: &mut Mixer, frames: usize) -> Vec<f32> {
        let mut out = vec![0.0; frames * 2];
        mixer.render(&mut out);
        out
    }

    fn play_world(sys: &mut AudioSystem<Files>, name: &str, origin: [f32; 3]) {
        sys.handle_event(&SoundEvent::Play {
            sound: SoundName::Path(name.into()),
            position: SoundPosition::World {
                origin: origin.into(),
                attenuation: ATTN_NORM,
            },
            volume: 1.0,
            channel: SoundChannel::Auto,
        });
    }

    #[test]
    fn player_sound_paths_follow_legacy_names() {
        assert_eq!(
            player_sound_path("padpork", PlayerSound::Jump, 0),
            "sounds/players/padpork/jump_1"
        );
        assert_eq!(
            player_sound_path("padpork", PlayerSound::WallJump, 3),
            "sounds/players/padpork/wj_2"
        );
        assert_eq!(
            player_sound_path("x", PlayerSound::Fall(2), 9),
            "sounds/players/x/fall_2"
        );
        assert!(builtin_sound_paths("padpork").contains(&"sounds/world/tele_in".to_string()));
    }

    #[test]
    fn spatial_event_is_audible_panned_and_attenuated() {
        let (mut sys, mut mixer) = system(&[("sounds/a.wav", tone())]);
        sys.set_listener(qf_math::Vec3::ZERO, 0.0);
        sys.set_master_volume(1.0);
        play_world(&mut sys, "sounds/a", [0.0, -250.0, 0.0]);
        let out = render(&mut mixer, 64);
        assert!(
            out[0].abs() < 1e-5,
            "left ear silent for a source on the right"
        );
        assert!(
            (out[1] - 0.5).abs() < 1e-4,
            "within reference distance: full gain"
        );
        assert!(sys.take_reports().is_empty());
    }

    #[test]
    fn missing_sound_is_reported_once_and_not_played() {
        let (mut sys, mut mixer) = system(&[]);
        for _ in 0..3 {
            play_world(&mut sys, "sounds/nope", [0.0; 3]);
        }
        let reports = sys.take_reports();
        assert_eq!(reports.len(), 1);
        assert!(reports[0].contains("sounds/nope"));
        assert!(render(&mut mixer, 32).iter().all(|&s| s == 0.0));
        assert_eq!(mixer.active_voices(), 0);
    }

    #[test]
    fn looping_speaker_plays_until_stopped() {
        let (mut sys, mut mixer) = system(&[("sounds/loop.wav", make_wav(RATE, 1, &[16384; 100]))]);
        sys.set_master_volume(1.0);
        sys.handle_event(&SoundEvent::LoopStart {
            key: 3,
            sound: SoundName::Path("sounds/loop".into()),
            position: SoundPosition::Local,
            volume: 1.0,
        });
        let out = render(&mut mixer, 1000);
        assert!(
            out.iter().all(|&s| (s - 0.5).abs() < 1e-5),
            "loops past its length"
        );
        // Restarting the same key does not stack voices.
        sys.handle_event(&SoundEvent::LoopStart {
            key: 3,
            sound: SoundName::Path("sounds/loop".into()),
            position: SoundPosition::Local,
            volume: 1.0,
        });
        render(&mut mixer, 256);
        assert_eq!(mixer.active_voices(), 1);
        sys.handle_event(&SoundEvent::LoopStop { key: 3 });
        render(&mut mixer, 256);
        assert_eq!(mixer.active_voices(), 0);
    }

    #[test]
    fn moving_loop_updates_placement_without_restarting() {
        // First half silent, second half loud: if LoopStart restarted from frame 0,
        // updating the position halfway through would jump back into silence.
        let mut samples = vec![0i16; 200];
        samples.extend(std::iter::repeat_n(16384i16, 200));
        let (mut sys, mut mixer) = system(&[("sounds/fly.wav", make_wav(RATE, 1, &samples))]);
        sys.set_listener(qf_math::Vec3::ZERO, 0.0);
        sys.set_master_volume(1.0);
        sys.handle_event(&SoundEvent::LoopStart {
            key: 77,
            sound: SoundName::Path("sounds/fly".into()),
            position: SoundPosition::World {
                origin: qf_math::Vec3::new(0.0, 250.0, 0.0),
                attenuation: ATTN_NORM,
            },
            volume: 1.0,
        });
        // Advance through the 200 silent frames into the loud half.
        render(&mut mixer, 210);
        // Move the flying projectile from hard-left (+Y) to hard-right (-Y).
        sys.handle_event(&SoundEvent::LoopStart {
            key: 77,
            sound: SoundName::Path("sounds/fly".into()),
            position: SoundPosition::World {
                origin: qf_math::Vec3::new(0.0, -250.0, 0.0),
                attenuation: ATTN_NORM,
            },
            volume: 1.0,
        });
        let out = render(&mut mixer, 64);
        let right_end = out[out.len() - 1];
        assert!(
            right_end > 0.2,
            "continued in loud half on right ear: {right_end}"
        );
        assert_eq!(mixer.active_voices(), 1);
    }

    #[test]
    fn player_event_picks_an_existing_variant() {
        let (mut sys, mut mixer) = system(&[
            ("sounds/players/padpork/jump_1.wav", tone()),
            ("sounds/players/padpork/jump_2.wav", tone()),
        ]);
        for _ in 0..8 {
            sys.handle_event(&SoundEvent::Play {
                sound: SoundName::Player(PlayerSound::Jump),
                position: SoundPosition::Local,
                volume: 1.0,
                channel: SoundChannel::Body,
            });
        }
        assert!(sys.take_reports().is_empty());
        render(&mut mixer, 16);
        assert_eq!(
            mixer.active_voices(),
            1,
            "same channel replaces the previous jump"
        );
    }

    #[test]
    fn preload_reports_every_missing_builtin_once() {
        let (mut sys, _mixer) = system(&[]);
        sys.preload_builtin();
        sys.preload_builtin();
        assert_eq!(
            sys.take_reports().len(),
            builtin_sound_paths("padpork").len()
        );
    }
}
