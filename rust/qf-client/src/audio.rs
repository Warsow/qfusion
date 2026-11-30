//! Client-side game audio glue.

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

pub struct FrameAudio<'a> {
    pub eye: [f32; 3],
    pub yaw: f32,
    pub local_player: usize,
    pub inventory: Option<&'a Inventory>,
    pub fire_held: bool,
    pub movement: &'a [PredictedEvent],
    pub triggers: &'a [TriggerEvent],
    pub weapons: &'a [WeaponEvent],
    pub projectiles: &'a [Projectile],
    pub pickups: &'a [SoundEvent],
    pub movers: &'a [MoverPose],
    pub dt: f32,
}

pub struct GameSound {
    _device: AudioDevice,
    system: AudioSystem<Arc<AssetManager>>,
    movers: MoverSounds,
    weapons: WeaponSounds,
    last_eye: Option<[f32; 3]>,
}

impl GameSound {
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

    pub fn handle_sim_sounds(&mut self, events: &[SoundEvent]) {
        for event in events {
            self.system.handle_event(event);
        }
        self.print_reports();
    }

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
