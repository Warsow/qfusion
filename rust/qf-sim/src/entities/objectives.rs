use bevy_ecs::prelude::*;
use qf_content::assets::{EntityModelReference, paths::models};
use qf_math::{Bounds, Vec3};

use super::components::{DynamicModelId, EntityAssets, EntityVisible, Placement};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum BombPhase {
    #[default]
    Idle,
    Carried,
    Dropping,
    Dropped,
    Planting,
    Planted,
    Armed,
    Defused,
    Exploded,
}

impl BombPhase {
    pub const fn as_str(&self) -> &'static str {
        match self {
            Self::Idle => "idle",
            Self::Carried => "carried",
            Self::Dropping => "dropping",
            Self::Dropped => "dropped",
            Self::Planting => "planting",
            Self::Planted => "planted",
            Self::Armed => "armed",
            Self::Defused => "defused",
            Self::Exploded => "exploded",
        }
    }

    pub fn from_name(name: &str) -> Option<Self> {
        Some(match name {
            "idle" => Self::Idle,
            "carried" => Self::Carried,
            "dropping" => Self::Dropping,
            "dropped" => Self::Dropped,
            "planting" => Self::Planting,
            "planted" => Self::Planted,
            "armed" => Self::Armed,
            "defused" => Self::Defused,
            "exploded" => Self::Exploded,
            _ => return None,
        })
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct BombObjectiveState {
    pub phase: BombPhase,
    pub origin: Vec3,
    pub velocity: Vec3,
    pub carrier: Option<u8>,
    pub site: Option<u8>,
    pub since_ms: i64,
    pub explode_at_ms: i64,
    pub arm_ms: i64,
    pub defuse_ms: i64,
    pub dropper: Option<u8>,
    pub retake_at_ms: i64,
    pub hurry: bool,
}

impl Default for BombObjectiveState {
    fn default() -> Self {
        Self {
            phase: BombPhase::Idle,
            origin: Vec3::ZERO,
            velocity: Vec3::ZERO,
            carrier: None,
            site: None,
            since_ms: 0,
            explode_at_ms: 0,
            arm_ms: 0,
            defuse_ms: 0,
            dropper: None,
            retake_at_ms: 0,
            hurry: false,
        }
    }
}

pub type BombStateData = BombObjectiveState;

#[derive(Clone, Debug, PartialEq)]
pub struct SiteExplosionSpec {
    pub origin: Vec3,
    pub radius: f64,
    pub damage: f64,
    pub delay_ms: i64,
    pub mover_lump: Option<usize>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct BombSiteSpec {
    pub letter: String,
    pub indicator: Vec3,
    pub triggers: Vec<Bounds>,
    pub explosions: Vec<SiteExplosionSpec>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct ScheduledTimerSpec {
    pub id: u32,
    pub due_ms: i64,
    pub kind: String,
    pub origin: Vec3,
    pub radius: f64,
    pub damage: f64,
    pub mover_lump: Option<usize>,
}

pub type DueTimer = ScheduledTimerSpec;

#[derive(Resource, Default)]
pub(super) struct BombObjective(pub Option<BombObjectiveState>);

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct SiteIndex(pub u8);

#[derive(Component, Clone, Debug, PartialEq)]
pub(super) struct BombSiteComp(pub BombSiteSpec);

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct TimerId(pub u32);

#[derive(Component, Clone, Debug, PartialEq)]
pub(super) struct ScheduledTimerComp(pub ScheduledTimerSpec);

#[derive(Resource, Default)]
pub(super) struct TimerIds(pub u32);

#[derive(Resource, Default)]
pub(super) struct DueTimers(pub Vec<DueTimer>);

#[derive(Resource, Default)]
pub(super) struct ActiveTimerCount(pub usize);

pub(super) fn step_scheduled_timers(
    level: Res<super::components::Level>,
    mut due: ResMut<DueTimers>,
    mut active_timers: ResMut<ActiveTimerCount>,
    mut scratch: Local<Vec<(i64, u32, Entity)>>,
    mut commands: Commands,
    timers: Query<(Entity, &TimerId, &ScheduledTimerComp)>,
) {
    if timers.is_empty() {
        return;
    }
    profiling::scope!("qf-sim::schedule::timers");
    scratch.clear();
    scratch.extend(
        timers
            .iter()
            .filter(|(_, _, timer)| timer.0.due_ms <= level.time_ms)
            .map(|(entity, id, timer)| (timer.0.due_ms, id.0, entity)),
    );
    scratch.sort_unstable_by_key(|&(at, id, _)| (at, id));
    for &(_, id, entity) in scratch.iter() {
        let (_, _, timer) = timers
            .get(entity)
            .expect("scheduled timer disappeared while being stepped");
        due.0.push(DueTimer {
            id,
            ..timer.0.clone()
        });
        commands.entity(entity).despawn();
    }
    active_timers.0 -= scratch.len();
}

pub(super) fn sync_bomb_world_model(
    bomb: Res<BombObjective>,
    mut props: Query<(
        Entity,
        &DynamicModelId,
        &mut Placement,
        &mut EntityAssets,
        &mut EntityVisible,
    )>,
    mut commands: Commands,
) {
    if !bomb.is_changed() {
        return;
    }
    profiling::scope!("qf-sim::schedule::bomb_model");
    sync_bomb_world_model_query(&bomb.0, &mut props, &mut commands);
}

fn sync_bomb_world_model_query(
    bomb: &Option<BombObjectiveState>,
    props: &mut Query<(
        Entity,
        &DynamicModelId,
        &mut Placement,
        &mut EntityAssets,
        &mut EntityVisible,
    )>,
    commands: &mut Commands,
) {
    let mut existing = None;
    for (entity, id, _, _, _) in props.iter() {
        if id.0 == 0 {
            existing = Some(entity);
            break;
        }
    }
    let model = bomb.as_ref().and_then(|state| match state.phase {
        BombPhase::Dropping
        | BombPhase::Dropped
        | BombPhase::Planting
        | BombPhase::Planted
        | BombPhase::Defused => Some((models::BOMB, state.origin)),
        BombPhase::Armed => Some((models::BOMB_ACTIVE, state.origin)),
        _ => None,
    });
    match (existing, model) {
        (Some(entity), Some((model, origin))) => {
            let (_, _, mut placement, mut assets, mut visible) = props
                .get_mut(entity)
                .expect("bomb dynamic model disappeared");
            placement.origin = origin;
            placement.angles = Vec3::ZERO;
            assets.models.clear();
            assets.models.push(EntityModelReference {
                model: model.to_owned(),
                attach_to_tag: None,
                animated: false,
            });
            visible.0 = true;
        }
        (Some(entity), None) => commands.entity(entity).despawn(),
        (None, Some((model, origin))) => {
            commands.spawn((
                DynamicModelId(0),
                Placement {
                    origin,
                    angles: Vec3::ZERO,
                },
                EntityAssets {
                    models: vec![EntityModelReference {
                        model: model.to_owned(),
                        attach_to_tag: None,
                        animated: false,
                    }],
                    has_origin: true,
                },
                EntityVisible(true),
                super::components::EntitySkin(None),
            ));
        }
        (None, None) => {}
    }
}

pub(super) fn sync_bomb_world_model_immediate(world: &mut World) {
    let state = world.resource::<BombObjective>().0.clone();
    let existing = world
        .query::<(Entity, &DynamicModelId)>()
        .iter(world)
        .find_map(|(entity, id)| (id.0 == 0).then_some(entity));
    let spec = state.as_ref().and_then(|state| {
        let model = match state.phase {
            BombPhase::Dropping
            | BombPhase::Dropped
            | BombPhase::Planting
            | BombPhase::Planted
            | BombPhase::Defused => models::BOMB,
            BombPhase::Armed => models::BOMB_ACTIVE,
            _ => return None,
        };
        Some((state.origin, model))
    });
    match (existing, spec) {
        (Some(entity), Some((origin, model))) => {
            world.entity_mut(entity).insert((
                Placement {
                    origin,
                    angles: Vec3::ZERO,
                },
                EntityAssets {
                    models: vec![EntityModelReference {
                        model: model.to_owned(),
                        attach_to_tag: None,
                        animated: false,
                    }],
                    has_origin: true,
                },
                EntityVisible(true),
            ));
        }
        (Some(entity), None) => {
            world.despawn(entity);
        }
        (None, Some((origin, model))) => {
            world.spawn((
                DynamicModelId(0),
                Placement {
                    origin,
                    angles: Vec3::ZERO,
                },
                EntityAssets {
                    models: vec![EntityModelReference {
                        model: model.to_owned(),
                        attach_to_tag: None,
                        animated: false,
                    }],
                    has_origin: true,
                },
                EntityVisible(true),
                super::components::EntitySkin(None),
            ));
        }
        (None, None) => {}
    }
}
