use qf_content::bsp::entities::Entity;
use qf_math::Vec3;

use super::types::{ATTN_NONE, ATTN_NORM, SoundChannel, SoundEvent, SoundName, SoundPosition};

pub const SPEAKER_LOOPED_ON: u32 = 1;
pub const SPEAKER_LOOPED_OFF: u32 = 2;
pub const SPEAKER_GLOBAL: u32 = 4;
pub const SPEAKER_RELATIVE: u32 = 8;
pub const SPEAKER_ACTIVATOR: u32 = 16;

#[derive(Clone, Debug, PartialEq)]
pub struct Speaker {
    /// Index into the map entity list; stable key for loop state and triggering.
    pub entity: usize,
    pub targetname: Option<String>,
    pub origin: Vec3,
    pub noise: String,
    pub volume: f32,
    pub attenuation: f32,
    pub spawnflags: u32,
    pub looping_on: bool,
}

impl Speaker {
    pub fn from_entity(index: usize, entity: &Entity) -> Result<Option<Self>, SpeakerWarning> {
        if !entity
            .get("classname")
            .is_some_and(|c| c.eq_ignore_ascii_case("target_speaker"))
        {
            return Ok(None);
        }
        let noise = entity.get("noise").map(str::trim).unwrap_or_default();
        if noise.is_empty() {
            return Err(SpeakerWarning {
                entity: index,
                message: "target_speaker with no noise".into(),
            });
        }
        let Some(origin) = entity.get("origin").and_then(parse_origin) else {
            return Err(SpeakerWarning {
                entity: index,
                message: format!("target_speaker {noise} has no valid origin"),
            });
        };
        let spawnflags = entity
            .get("spawnflags")
            .and_then(|v| v.trim().parse::<u32>().ok())
            .unwrap_or(0);
        let attenuation = match entity.get("attenuation").map(|v| v.trim().parse::<f32>()) {
            _ if spawnflags & SPEAKER_GLOBAL != 0 => ATTN_NONE,
            Some(Ok(-1.0)) => ATTN_NONE,
            Some(Ok(a)) if a.is_finite() && a > 0.0 => a,
            _ => ATTN_NORM,
        };
        let volume = match entity.get("volume").map(|v| v.trim().parse::<f32>()) {
            Some(Ok(v)) if v.is_finite() && v > 0.0 => v.min(1.0),
            _ => 1.0,
        };
        Ok(Some(Self {
            entity: index,
            targetname: entity.get("targetname").map(str::to_string),
            origin,
            noise: noise.to_string(),
            volume,
            attenuation,
            spawnflags,
            looping_on: spawnflags & SPEAKER_LOOPED_ON != 0,
        }))
    }

    pub fn is_looping(&self) -> bool {
        self.spawnflags & (SPEAKER_LOOPED_ON | SPEAKER_LOOPED_OFF) != 0
    }

    fn position(&self) -> SoundPosition {
        if self.attenuation == ATTN_NONE {
            SoundPosition::Local
        } else {
            SoundPosition::World {
                origin: self.origin,
                attenuation: self.attenuation,
            }
        }
    }

    pub fn loop_start(&self) -> SoundEvent {
        SoundEvent::LoopStart {
            key: self.entity as u32,
            sound: SoundName::Path(self.noise.clone()),
            position: self.position(),
            volume: self.volume,
        }
    }

    pub fn loop_stop(&self) -> SoundEvent {
        SoundEvent::LoopStop {
            key: self.entity as u32,
        }
    }

    pub fn trigger(&mut self, activator_origin: Option<Vec3>) -> SoundEvent {
        if self.is_looping() {
            self.looping_on = !self.looping_on;
            return if self.looping_on {
                self.loop_start()
            } else {
                self.loop_stop()
            };
        }
        let position = if self.spawnflags & SPEAKER_RELATIVE != 0 {
            SoundPosition::World {
                origin: activator_origin.unwrap_or(self.origin),
                attenuation: self.attenuation,
            }
        } else if self.spawnflags & SPEAKER_ACTIVATOR != 0 {
            SoundPosition::Local
        } else {
            self.position()
        };
        SoundEvent::Play {
            sound: SoundName::Path(self.noise.clone()),
            position,
            volume: self.volume,
            channel: if self.spawnflags & SPEAKER_RELATIVE != 0 {
                SoundChannel::Voice
            } else {
                SoundChannel::Auto
            },
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpeakerWarning {
    pub entity: usize,
    pub message: String,
}

/// `target_speaker` entities of a map with their runtime loop state.
#[derive(Clone, Debug, Default)]
pub struct SpeakerSet {
    pub speakers: Vec<Speaker>,
    pub warnings: Vec<SpeakerWarning>,
}

fn parse_origin(value: &str) -> Option<Vec3> {
    Vec3::parse(value)
}

impl SpeakerSet {
    /// Mirrors `SP_target_speaker`: entities without a noise are skipped, attenuation `-1`
    /// or the GLOBAL flag disables distance rolloff, and an unset attenuation means
    /// `ATTN_NORM`.
    pub fn from_entities(entities: &[Entity]) -> Self {
        let mut set = Self::default();
        for (index, entity) in entities.iter().enumerate() {
            match Speaker::from_entity(index, entity) {
                Ok(Some(speaker)) => set.speakers.push(speaker),
                Ok(None) => {}
                Err(warning) => set.warnings.push(warning),
            }
        }
        set
    }
    /// Events needed at map start: every pre-started loop.
    pub fn initial_events(&self) -> Vec<SoundEvent> {
        self.speakers
            .iter()
            .filter(|s| s.looping_on)
            .map(Speaker::loop_start)
            .collect()
    }

    /// Activates every speaker with this targetname. Looping speakers toggle; others
    /// play once. `activator_origin` is used for the RELATIVE flag.
    pub fn trigger(&mut self, targetname: &str, activator_origin: Vec3) -> Vec<SoundEvent> {
        let mut events = Vec::new();
        for speaker in &mut self.speakers {
            if speaker.targetname.as_deref() != Some(targetname) {
                continue;
            }
            events.push(speaker.trigger(Some(activator_origin)));
        }
        events
    }
}
