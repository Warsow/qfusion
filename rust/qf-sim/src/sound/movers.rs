//! Device-free door, platform, and rotating-door mover sound descriptions.
//!
//! [`MoverSounds`] derives requests from consecutive
//! [`crate::entities::MoverPose`] snapshots and frame durations.  It does not
//! know about an audio backend or real-time clock; `dt` is simulation-frame
//! seconds and loop keys are derived from stable entity identities.

use qf_content::bsp::entities::Entity;
use qf_math::Vec3;

use super::types::{ATTN_STATIC, SoundChannel, SoundEvent, SoundName, SoundPosition};

/// Default asset path for a door start sound.
pub const SOUND_DOOR_START: &str = qf_content::assets::paths::sounds::DOOR_START;
/// Default asset path for a door stop sound.
pub const SOUND_DOOR_STOP: &str = qf_content::assets::paths::sounds::DOOR_STOP;
/// Default asset path for a plat moving loop.
pub const SOUND_PLAT_MOVE: &str = qf_content::assets::paths::sounds::PLAT_MOVE;

/// Loop keys of movers are tagged so they never collide with speaker keys.
const MOVER_LOOP_TAG: u32 = 0x8000_0000;
/// A mover that has not changed pose for this long counts as stopped.
const MOVER_IDLE_SECONDS: f32 = 0.1;

/// One mover's sounds; `None` means silent.
#[derive(Clone, Debug, PartialEq)]
pub struct MoverSound {
    /// Entity-lump index used as the mover identity.
    pub entity: usize,
    /// Positive BSP submodel index, for example `*2`.
    pub model: usize,
    /// Center of the brush model at rest, relative to the pose origin.
    pub center: Vec3,
    /// Optional custom or default start/transient asset path.
    pub start: Option<String>,
    /// Optional custom or default stop/transient asset path.
    pub stop: Option<String>,
    /// Optional custom or default moving-loop asset path.
    pub moving: Option<String>,
}

impl MoverSound {
    /// Builds a mover sound specification from one supported brush entity.
    ///
    /// Supported classnames are `func_door`, `func_door_rotating`, and
    /// `func_plat`.  `model_bounds` supplies the BSP submodel `(mins, maxs)` for
    /// the brush center.  Entity noise keys can override the defaults, while
    /// `silent` removes an override and `default`/missing keys restore it.
    /// Unsupported classnames, missing brush models, or entirely silent movers
    /// return `None`.
    pub fn from_entity_with_bounds(
        index: usize,
        entity: &Entity,
        model_bounds: impl FnOnce(usize) -> Option<(Vec3, Vec3)>,
    ) -> Option<Self> {
        let defaults = match entity
            .get("classname")
            .unwrap_or_default()
            .to_ascii_lowercase()
            .as_str()
        {
            "func_door" | "func_door_rotating" => {
                (Some(SOUND_DOOR_START), Some(SOUND_DOOR_STOP), None)
            }
            "func_plat" => (None, None, Some(SOUND_PLAT_MOVE)),
            _ => return None,
        };
        let model = entity
            .get("model")
            .and_then(|m| m.strip_prefix('*'))
            .and_then(|m| m.parse::<usize>().ok())
            .filter(|&m| m != 0)?;
        let center = model_bounds(model).map_or(Vec3::ZERO, |(mins, maxs)| (mins + maxs) * 0.5);
        let sound = Self {
            entity: index,
            model,
            center,
            start: mover_noise(entity, "noise_start", defaults.0),
            stop: mover_noise(entity, "noise_stop", defaults.1),
            moving: mover_noise(entity, "noise", defaults.2),
        };
        (sound.start.is_some() || sound.stop.is_some() || sound.moving.is_some()).then_some(sound)
    }
}
/// Door, plat and rotating-door sounds. Derived on the client from pose changes, so the
/// simulation stays free of audio concerns.
#[derive(Debug, Default)]
pub struct MoverSounds {
    movers: Vec<MoverSound>,
    state: Vec<MoverState>,
}

#[derive(Debug, Default, Clone)]
struct MoverState {
    last: Option<(Vec3, Vec3)>,
    moving: bool,
    idle: f32,
}

fn mover_noise(entity: &Entity, key: &str, default: Option<&str>) -> Option<String> {
    match entity.get(key) {
        Some("silent") => None,
        Some(v) if v != "default" && !v.is_empty() => Some(v.to_string()),
        _ => default.map(str::to_string),
    }
}

impl MoverSounds {
    /// Builds mover sound specifications from entity properties and BSP bounds.
    ///
    /// `bounds[model]` must contain the `(mins, maxs)` pair for a positive
    /// brush submodel index referenced by an entity.  Unsupported, non-brush,
    /// and fully silent movers are omitted.
    pub fn from_entities(entities: &[Entity], bounds: &[([f32; 3], [f32; 3])]) -> Self {
        let movers = entities
            .iter()
            .enumerate()
            .filter_map(|(index, entity)| {
                MoverSound::from_entity_with_bounds(index, entity, |model| {
                    bounds
                        .get(model)
                        .map(|(mins, maxs)| (Vec3::from_array(*mins), Vec3::from_array(*maxs)))
                })
            })
            .collect();
        Self::from_specs(movers)
    }

    /// Builds runtime mover sound state from caller-prepared specifications.
    pub fn from_specs(movers: Vec<MoverSound>) -> Self {
        let state = vec![MoverState::default(); movers.len()];
        Self { movers, state }
    }
    /// Returns the immutable mover sound specifications.
    pub fn sounds(&self) -> &[MoverSound] {
        &self.movers
    }

    /// Emits start/stop/loop requests by comparing the frame poses with the last
    /// pose seen for each mover.
    ///
    /// Missing mover poses are ignored.  A changed `(origin, angles)` pose resets
    /// idle time and starts the transient/loop state.  If the pose remains
    /// unchanged for 0.1 seconds while moving, the loop stops and the optional
    /// stop sound plays.  World positions include the brush-model rest center;
    /// mover effects use static attenuation.  `dt` is frame time in seconds.
    pub fn update(&mut self, poses: &[crate::entities::MoverPose], dt: f32) -> Vec<SoundEvent> {
        let mut events = Vec::new();
        for (mover, state) in self.movers.iter().zip(self.state.iter_mut()) {
            let Some(pose) = poses.iter().find(|p| p.entity == mover.entity) else {
                continue;
            };
            let now = (pose.origin, pose.angles);
            let changed = state.last.is_some_and(|last| last != now);
            state.last = Some(now);
            let position = SoundPosition::World {
                origin: pose.origin + mover.center,
                attenuation: ATTN_STATIC,
            };
            let play = |name: &Option<String>| {
                name.as_ref().map(|n| SoundEvent::Play {
                    sound: SoundName::Path(n.clone()),
                    position,
                    volume: 1.0,
                    channel: SoundChannel::Auto,
                })
            };
            let key = mover.entity as u32 | MOVER_LOOP_TAG;
            if changed {
                state.idle = 0.0;
                if !state.moving {
                    state.moving = true;
                    events.extend(play(&mover.start));
                    if let Some(name) = &mover.moving {
                        events.push(SoundEvent::LoopStart {
                            key,
                            sound: SoundName::Path(name.clone()),
                            position,
                            volume: 1.0,
                        });
                    }
                }
            } else if state.moving {
                state.idle += dt;
                if state.idle >= MOVER_IDLE_SECONDS {
                    state.moving = false;
                    if mover.moving.is_some() {
                        events.push(SoundEvent::LoopStop { key });
                    }
                    events.extend(play(&mover.stop));
                }
            }
        }
        events
    }
}
