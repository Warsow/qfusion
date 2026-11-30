use bevy_ecs::prelude::World;
use qf_math::Vec3;

use crate::movement::pmove::{
    CONTENTS_PLAYERCLIP, CONTENTS_SOLID, PmTrace, PmoveState, PmoveWorld,
};

use super::{BrushModels, MoverPose, Movers, pose_of};

/// Movement collision with movers added to a static world: every hit by a
/// mover reports its lump index as the entity number.
pub struct MoverWorld<'a> {
    world: &'a dyn PmoveWorld,
    models: &'a dyn BrushModels,
    poses: Vec<MoverPose>,
}

impl<'a> MoverWorld<'a> {
    pub fn new(
        world: &'a dyn PmoveWorld,
        models: &'a dyn BrushModels,
        poses: Vec<MoverPose>,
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
        for pose in &self.poses {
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
        for pose in &self.poses {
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

/// The local player as seen by the pushers.
pub struct PushedPlayer<'a> {
    pub state: &'a mut PmoveState,
    /// Entity standing on after the last movement command.
    pub ground_entity: Option<i32>,
}

pub(in crate::entities) fn poses(world: &World) -> Vec<MoverPose> {
    world
        .resource::<Movers>()
        .list
        .iter()
        .filter(|m| m.active)
        .map(|m| MoverPose {
            entity: m.lump,
            model: m.model,
            origin: m.origin,
            angles: m.angles,
        })
        .collect()
}

// ---------------------------------------------------------------- spawning
