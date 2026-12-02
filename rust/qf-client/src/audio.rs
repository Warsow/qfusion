//! Client-side game audio glue.
//!
//! [`crate::audio::FrameAudio`] bundles one render/simulation frame of listener, weapon, movement, trigger,
//! projectile, pickup, and mover data.  [`crate::audio::GameSound`] owns the default audio device and runtime
//! system, preloads static and speaker/mover sounds, translates simulation events, and forwards
//! test and explosion sounds.  Construction fails when the default audio device cannot be
//! started or content initialization cannot proceed.

use std::sync::Arc;

use qf_audio::{AudioDevice, AudioError, AudioSystem};
use qf_content::assets::paths::sounds;
use qf_content::assets::{AssetKind, AssetManager, AssetReference};
use qf_sim::combat::{Inventory, Projectile, WeaponEvent};
use qf_sim::entities::{MoverPose, TriggerEvent};
use qf_sim::movement::pmove::PredictedEvent;
use qf_sim::sound::{
    ATTN_NORM, MoverSounds, SOUND_ROCKET_EXPLOSION, SOUND_TELEPORT_IN, SOUND_TELEPORT_OUT,
    SoundChannel, SoundEvent, SoundName, SoundPosition, WeaponSounds, sound_for_pmove_event,
    sounds_for_trigger_event,
};

use crate::session::AudioInitData;

const EXPLOSION_SOUND: &str = SOUND_ROCKET_EXPLOSION;
const TEST_SOUND: &str = sounds::MENU_OK;

/// One frame of data consumed by [`GameSound::update`].
pub struct FrameAudio<'a> {
    /// Listener world-space position `[x, y, z]`.
    pub eye: [f32; 3],
    /// Listener yaw angle in degrees.
    pub yaw: f32,
    /// Local session player slot.
    pub local_player: usize,
    /// Local player's inventory, if it has been created.
    pub inventory: Option<&'a Inventory>,
    /// Whether the local player is currently holding fire.
    pub fire_held: bool,
    /// Movement/prediction events produced by this frame's simulation step.
    pub movement: &'a [PredictedEvent],
    /// Trigger events that may emit positional or mover-related sounds.
    pub triggers: &'a [TriggerEvent],
    /// Weapon events that may start or stop weapon voices.
    pub weapons: &'a [WeaponEvent],
    /// Active projectiles used for looping/travel sound state.
    pub projectiles: &'a [Projectile],
    /// Pickup and direct sound events from this frame.
    pub pickups: &'a [SoundEvent],
    /// Current mover poses used to update mover sound motion.
    pub movers: &'a [MoverPose],
    /// Real frame duration in seconds.
    pub dt: f32,
}

/// Default-device-backed client audio runtime.
///
/// The held audio device and system keep the audio callback alive.  The mover and weapon
/// helpers maintain state between frames; direct simulation sounds are forwarded immediately.
pub struct GameSound {
    _device: AudioDevice,
    system: AudioSystem<Arc<AssetManager>>,
    movers: MoverSounds,
    weapons: WeaponSounds,
    last_eye: Option<[f32; 3]>,
}

impl GameSound {
    /// Start default audio and preload a session's static, speaker, mover, and test assets.
    ///
    /// Static sound references are preloaded, as are the menu test sound, rocket explosion,
    /// and teleporter fallback chain.  Initial speaker events are handled immediately after
    /// construction.  Speaker and mover warnings are reported through tracing.
    ///
    /// # Errors
    ///
    /// Returns [`AudioError`] if the default audio device or audio system initialization fails.
    pub fn from_ecs(
        assets: Arc<AssetManager>,
        static_assets: Arc<[AssetReference]>,
        speaker_sounds: &[String],
        initial_speaker_events: &[SoundEvent],
        speaker_warnings: &[qf_sim::sound::SpeakerWarning],
        mover_specs: Vec<qf_sim::sound::MoverSound>,
    ) -> Result<Self, AudioError> {
        let (device, handle) = AudioDevice::start_default()?;
        let mut system = AudioSystem::new(handle, assets);
        system.add_fallback(SOUND_TELEPORT_OUT, SOUND_TELEPORT_IN);
        system.preload(
            static_assets
                .iter()
                .filter(|asset| asset.kind == AssetKind::Sound)
                .map(|asset| asset.path.as_str()),
        );
        system.preload([TEST_SOUND, EXPLOSION_SOUND]);
        system.preload(speaker_sounds.iter().map(String::as_str));
        for warning in speaker_warnings {
            tracing::warn!(entity = warning.entity, message = %warning.message, "target_speaker warning");
        }
        for mover in &mover_specs {
            system.preload(
                [&mover.start, &mover.stop, &mover.moving]
                    .into_iter()
                    .flatten()
                    .map(String::as_str),
            );
        }
        for event in initial_speaker_events {
            system.handle_event(event);
        }
        let mut sound = Self {
            _device: device,
            system,
            movers: MoverSounds::from_specs(mover_specs),
            weapons: WeaponSounds::default(),
            last_eye: None,
        };
        sound.print_reports();
        Ok(sound)
    }

    /// Construct audio state from [`crate::session::AudioInitData`].
    ///
    /// This clones the session's asset references and mover specifications into the audio
    /// runtime.  Initial speaker events and warnings are forwarded as in [`Self::from_ecs`].
    ///
    /// # Errors
    ///
    /// Returns [`AudioError`] if default audio cannot be started or initialized.
    pub fn from_init(init: &AudioInitData) -> Result<Self, AudioError> {
        Self::from_ecs(
            Arc::clone(&init.assets),
            Arc::clone(&init.static_assets),
            &init.speaker_sounds,
            &init.initial_speaker_events,
            &init.speaker_warnings,
            init.mover_specs.clone(),
        )
    }

    /// Update listener, movers, movement, triggers, weapons, and pickups for one frame.
    ///
    /// `dt` is the frame duration in seconds.  The first listener update uses the current eye
    /// as both the previous and new position.  Runtime reports and dropped/active voice statistics
    /// are emitted to tracing after the frame.
    pub fn update(&mut self, frame: FrameAudio<'_>) {
        for event in self.movers.update(frame.movers, frame.dt) {
            self.system.handle_event(&event);
        }
        let from = self.last_eye.replace(frame.eye).unwrap_or(frame.eye);
        self.system
            .set_listener(qf_math::Vec3::from_array(frame.eye), frame.yaw);
        for &event in frame.movement {
            self.system.handle_event(&sound_for_pmove_event(event));
        }
        for trigger in frame.triggers {
            for event in sounds_for_trigger_event(
                trigger,
                qf_math::Vec3::from_array(from),
                qf_math::Vec3::from_array(frame.eye),
            ) {
                self.system.handle_event(&event);
            }
        }
        for event in self.weapons.update(
            frame.local_player,
            frame.inventory,
            frame.fire_held,
            frame.weapons,
            frame.projectiles,
            frame.dt,
        ) {
            self.system.handle_event(&event);
        }
        for event in frame.pickups {
            self.system.handle_event(event);
        }
        self.print_reports();
        let stats = self.system.stats();
        tracing::debug!(target: "qf_client::audio", active_voices = stats.active_voices, dropped_voices = stats.dropped_voices, dropped_commands = stats.dropped_commands, callback_count = stats.callback_count, peak_callback_micros = stats.peak_callback_duration.as_micros(), "audio runtime stats");
    }

    /// Forward a slice of already-converted simulation sound events immediately.
    ///
    /// Reports from the audio system are printed after dispatch.
    pub fn handle_sim_sounds(&mut self, events: &[SoundEvent]) {
        for event in events {
            self.system.handle_event(event);
        }
        self.print_reports();
    }

    /// Play the rocket-explosion sound at each world-space origin.
    ///
    /// Origins use world coordinates; volume is `1.0` and attenuation is normal.
    pub fn play_explosions(&mut self, origins: &[qf_math::Vec3]) {
        for &origin in origins {
            self.system.handle_event(&SoundEvent::Play {
                sound: SoundName::Path(EXPLOSION_SOUND.into()),
                position: SoundPosition::World {
                    origin,
                    attenuation: ATTN_NORM,
                },
                volume: 1.0,
                channel: SoundChannel::Auto,
            });
        }
        self.print_reports();
    }

    /// Play the local menu test sound.
    ///
    /// This is the sound referenced by the `B` test-sound key and menu action.
    pub fn play_test_sound(&mut self) {
        self.system.handle_event(&SoundEvent::Play {
            sound: SoundName::Path(TEST_SOUND.into()),
            position: SoundPosition::Local,
            volume: 1.0,
            channel: SoundChannel::Auto,
        });
        self.print_reports();
    }

    fn print_reports(&mut self) {
        for report in self.system.take_reports() {
            tracing::warn!(%report, "content diagnostic");
        }
    }
}
