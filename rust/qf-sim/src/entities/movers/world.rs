use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::movement::pmove::{
    CONTENTS_PLAYERCLIP, CONTENTS_SOLID, PmTrace, PmoveState, PmoveWorld,
};

use super::{BrushModels, LumpIndex, Mover, MoverPose, MoverPoseCache, pose_of};

/// Movement collision view that overlays active movers on static world geometry.
///
/// Traces use the nearest static or mover hit. A mover hit reports the mover's
/// lump index as the collision entity number, and point contents include
/// model-contact contents from active models.
pub struct MoverWorld<'a> {
    world: &'a dyn PmoveWorld,
    models: &'a dyn BrushModels,
    poses: &'a [MoverPose],
}

impl<'a> MoverWorld<'a> {
    /// Builds collision view by overlaying active mover poses onto `world`.
    ///
    /// `models` traces and checks inline brush models. Movers are examined in
    /// the order of `poses`, so callers that need stable slice order should
    /// supply the cache in lump order.
    pub fn new(
        world: &'a dyn PmoveWorld,
        models: &'a dyn BrushModels,
        poses: &'a [MoverPose],
    ) -> Self {
        Self {
            world,
            models,
            poses,
        }
    }
}

impl PmoveWorld for MoverWorld<'_> {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let mut best = self.world.trace(start, mins, maxs, end, mask);
        if best.fraction == 0.0 {
            return best;
        }
        for pose in self.poses {
            let Some(trace) =
                self.models
                    .trace_model(pose.model, &pose_of(pose), (start, end, mins, maxs), mask)
            else {
                continue;
            };
            if trace.all_solid || trace.fraction < best.fraction {
                best = PmTrace {
                    fraction: trace.fraction,
                    end_position: trace.end_position,
                    plane_normal: trace.plane.map_or(Vec3::ZERO, |plane| plane.normal),
                    surface_flags: trace.surface_flags,
                    contents: trace.contents,
                    entity: pose.entity as i32,
                    start_solid: trace.start_solid,
                    all_solid: trace.all_solid,
                };
            } else if trace.start_solid {
                best.start_solid = true;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        let mut contents = self.world.point_contents(point);
        for pose in self.poses {
            if let Some(trace) = self.models.trace_model(
                pose.model,
                &pose_of(pose),
                (point, point, Vec3::ZERO, Vec3::ZERO),
                CONTENTS_SOLID | CONTENTS_PLAYERCLIP,
            ) && trace.start_solid
            {
                contents |= trace.contents;
            }
        }
        contents
    }
}

/// A player as seen by the pushers.
pub struct PushedPlayer<'a> {
    /// Engine slot of a registered walking player, or `None` for standalone pmove state.
    pub slot: Option<u8>,
    /// Mutable movement state updated by mover collision and pushing.
    pub state: &'a mut PmoveState,
    /// Entity standing on after the last movement command.
    pub ground_entity: Option<i32>,
}

fn active_poses(movers: &[(usize, MoverPose)]) -> impl Iterator<Item = MoverPose> + '_ {
    movers.iter().map(|(_, pose)| *pose)
}

pub(in crate::entities) fn refresh_mover_poses(world: &mut World) {
    let Some(index) = world.get_resource::<super::MoverIndex>() else {
        return;
    };
    let lumps = index.mover_lumps.clone();
    let mut ordered = Vec::with_capacity(lumps.len());
    for lump in lumps {
        let entity = super::mover_entity(world, lump);
        let mover = world.get::<Mover>(entity).expect("mover component");
        if mover.active {
            ordered.push((
                lump,
                MoverPose {
                    entity: lump,
                    model: mover.model,
                    origin: mover.origin,
                    angles: mover.angles,
                },
            ));
        }
    }
    ordered.sort_unstable_by_key(|&(lump, _)| lump);
    if let Some(mut cache) = world.get_resource_mut::<MoverPoseCache>() {
        cache.poses = active_poses(&ordered).collect();
        cache.refreshed = true;
    }
}

pub(in crate::entities) fn sync_mover_poses(
    mut cache: ResMut<MoverPoseCache>,
    mut order: Local<Vec<(usize, MoverPose)>>,
    changed_check: Query<(), Changed<Mover>>,
    movers: Query<(&LumpIndex, &Mover)>,
) {
    if changed_check.is_empty() {
        return;
    }
    profiling::scope!("qf-sim::schedule::mover_poses");
    order.clear();
    order.extend(
        movers
            .iter()
            .filter(|(_, mover)| mover.active)
            .map(|(lump, mover)| {
                (
                    lump.0,
                    MoverPose {
                        entity: lump.0,
                        model: mover.model,
                        origin: mover.origin,
                        angles: mover.angles,
                    },
                )
            }),
    );
    order.sort_unstable_by_key(|&(lump, _)| lump);
    cache.poses = active_poses(&order).collect();
    cache.refreshed = true;
}
// ---------------------------------------------------------------- spawning
