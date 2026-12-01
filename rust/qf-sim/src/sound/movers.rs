use qf_content::bsp::entities::Entity;
use qf_math::Vec3;

use super::types::{ATTN_STATIC, SoundChannel, SoundEvent, SoundName, SoundPosition};

pub const SOUND_DOOR_START: &str = qf_content::assets::paths::sounds::DOOR_START;
pub const SOUND_DOOR_STOP: &str = qf_content::assets::paths::sounds::DOOR_STOP;
pub const SOUND_PLAT_MOVE: &str = qf_content::assets::paths::sounds::PLAT_MOVE;

/// Loop keys of movers are tagged so they never collide with speaker keys.
const MOVER_LOOP_TAG: u32 = 0x8000_0000;
/// A mover that has not changed pose for this long counts as stopped.
const MOVER_IDLE_SECONDS: f32 = 0.1;

/// One mover's sounds; `None` means silent.
#[derive(Clone, Debug, PartialEq)]
pub struct MoverSound {
    pub entity: usize,
    pub model: usize,
    /// Center of the brush model at rest, relative to the pose origin.
    pub center: Vec3,
    pub start: Option<String>,
    pub stop: Option<String>,
    pub moving: Option<String>,
}

impl MoverSound {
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
    /// `bounds` are the `(mins, maxs)` of each BSP submodel.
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

    pub fn from_specs(movers: Vec<MoverSound>) -> Self {
        let state = vec![MoverState::default(); movers.len()];
        Self { movers, state }
    }
    pub fn sounds(&self) -> &[MoverSound] {
        &self.movers
    }

    /// Diffs this frame's poses against the previous ones. `dt` is the frame time in seconds.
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
