use bevy_ecs::prelude::*;
use qf_math::Vec3;

use crate::movement::pmove::{CONTENTS_BODY, PmTrace, PmoveWorld};

use super::super::components::Alive;
use super::{Noclip, SLOT_CAPACITY, SlotOrder, Walker};
pub(crate) const PLAYER_ENTITY_BASE: i32 = 1_000_000;
pub(crate) const TRACE_EPSILON: f32 = 1.0 / 32.0;

#[derive(Clone, Copy)]
pub(crate) struct PlayerBody {
    pub(crate) entity: i32,
    pub(crate) origin: Vec3,
    pub(crate) mins: Vec3,
    pub(crate) maxs: Vec3,
}

pub(crate) struct PlayerWorld<'a> {
    pub(crate) world: &'a dyn PmoveWorld,
    pub(crate) bodies: &'a [Option<PlayerBody>; SLOT_CAPACITY],
}

impl PmoveWorld for PlayerWorld<'_> {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        let mut best = self.world.trace(start, mins, maxs, end, mask);
        if mask & CONTENTS_BODY == 0 || (best.fraction == 0.0 && best.entity == 0) {
            return best;
        }
        for body in self.bodies.iter().flatten().copied() {
            let trace = trace_player_body(body, start, mins, maxs, end);
            if trace.all_solid || trace.fraction < best.fraction {
                best = trace;
            } else if trace.start_solid {
                best.start_solid = true;
            }
        }
        best
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        let mut contents = self.world.point_contents(point);
        if self
            .bodies
            .iter()
            .flatten()
            .any(|&body| trace_player_body(body, point, Vec3::ZERO, Vec3::ZERO, point).start_solid)
        {
            contents |= CONTENTS_BODY;
        }
        contents
    }

    fn is_player_entity(&self, entity: i32) -> bool {
        entity >= PLAYER_ENTITY_BASE || self.world.is_player_entity(entity)
    }
}

pub(crate) fn player_bodies(
    world: &World,
    slots: &SlotOrder,
    exclude: Entity,
) -> [Option<PlayerBody>; SLOT_CAPACITY] {
    let mut bodies = [None; SLOT_CAPACITY];
    for (slot, entity) in slots.iter().copied().enumerate() {
        let Some(entity) = entity.filter(|entity| *entity != exclude) else {
            continue;
        };
        let (Some(walker), Some(alive)) = (world.get::<Walker>(entity), world.get::<Alive>(entity))
        else {
            continue;
        };
        if !alive.0 || world.get::<Noclip>(entity).is_some_and(|value| value.0) {
            continue;
        }
        bodies[slot] = Some(PlayerBody {
            entity: PLAYER_ENTITY_BASE + slot as i32,
            origin: walker.0.state.origin,
            mins: walker.0.state.mins,
            maxs: walker.0.state.maxs,
        });
    }
    bodies
}
#[derive(Clone, Copy)]
pub(crate) struct CollisionPlane {
    normal: Vec3,
    dist: f32,
}

pub(crate) fn trace_player_body(
    body: PlayerBody,
    start: Vec3,
    mins: Vec3,
    maxs: Vec3,
    end: Vec3,
) -> PmTrace {
    let world_start = start;
    let world_end = end;
    let offset = (body.mins + body.maxs) * 0.5;
    let low = body.mins - offset;
    let high = body.maxs - offset;
    let start = (start - offset) - body.origin;
    let end = (end - offset) - body.origin;

    let a = high.x;
    let b = high.y;
    let diagonal = (a * a + b * b).sqrt();
    let cos = b / diagonal;
    let sin = a / diagonal;
    let diagonal_dist = a * b / (a * a * cos * cos + b * b * sin * sin).sqrt();
    let planes = [
        CollisionPlane {
            normal: Vec3::X,
            dist: high.x,
        },
        CollisionPlane {
            normal: -Vec3::X,
            dist: -low.x,
        },
        CollisionPlane {
            normal: Vec3::Y,
            dist: high.y,
        },
        CollisionPlane {
            normal: -Vec3::Y,
            dist: -low.y,
        },
        CollisionPlane {
            normal: Vec3::Z,
            dist: high.z,
        },
        CollisionPlane {
            normal: -Vec3::Z,
            dist: -low.z,
        },
        CollisionPlane {
            normal: Vec3::new(cos, sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(-cos, sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(-cos, -sin, 0.0),
            dist: diagonal_dist,
        },
        CollisionPlane {
            normal: Vec3::new(cos, -sin, 0.0),
            dist: diagonal_dist,
        },
    ];

    let mut enter_fraction = -1.0;
    let mut leave_fraction = 1.0;
    let mut lead_plane = None;
    let mut get_out = false;
    let mut start_out = false;
    let start_world_support = |plane: CollisionPlane| {
        support_point(start, mins, maxs, plane.normal).dot(plane.normal) - plane.dist
    };
    let end_world_support = |plane: CollisionPlane| {
        support_point(end, mins, maxs, plane.normal).dot(plane.normal) - plane.dist
    };
    for &plane in &planes {
        let d1 = start_world_support(plane);
        let d2 = end_world_support(plane);
        if d2 > 0.0 {
            get_out = true;
        }
        if d1 > 0.0 {
            start_out = true;
        }
        if d1 > 0.0 && d2 >= d1 {
            return PmTrace::miss(world_end);
        }
        if d1 <= 0.0 && d2 <= 0.0 {
            continue;
        }
        let difference = d1 - d2;
        if difference > 0.0 {
            let fraction = (d1 - TRACE_EPSILON) * (1.0 / difference);
            if fraction > enter_fraction {
                enter_fraction = fraction;
                lead_plane = Some(plane.normal);
            }
        } else if difference < 0.0 {
            let fraction = (d1 + TRACE_EPSILON) * (1.0 / difference);
            if fraction < leave_fraction {
                leave_fraction = fraction;
            }
        }
    }

    if !start_out {
        return PmTrace {
            fraction: if get_out { 1.0 } else { 0.0 },
            end_position: if get_out { world_end } else { world_start },
            plane_normal: Vec3::ZERO,
            surface_flags: 0,
            contents: CONTENTS_BODY,
            entity: body.entity,
            start_solid: true,
            all_solid: !get_out,
        };
    }
    if enter_fraction - (1.0 / 1024.0) <= leave_fraction
        && enter_fraction > -1.0
        && enter_fraction < 1.0
    {
        let fraction = enter_fraction.max(0.0);
        return PmTrace {
            fraction,
            end_position: world_start.lerp(world_end, fraction),
            plane_normal: lead_plane.unwrap_or(Vec3::ZERO),
            surface_flags: 0,
            contents: CONTENTS_BODY,
            entity: body.entity,
            start_solid: false,
            all_solid: false,
        };
    }
    PmTrace::miss(world_end)
}

pub(crate) fn support_point(origin: Vec3, mins: Vec3, maxs: Vec3, normal: Vec3) -> Vec3 {
    Vec3::from_fn(|axis| {
        origin[axis]
            + if normal[axis] < 0.0 {
                maxs[axis]
            } else {
                mins[axis]
            }
    })
}
