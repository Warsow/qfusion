use qf_math::Vec3;

use crate::movement::pmove::{CONTENTS_BODY, PmTrace, PmoveWorld};

use super::SLOT_CAPACITY;
use super::collision::{PLAYER_ENTITY_BASE, PlayerBody, PlayerWorld, trace_player_body};

struct EmptyWorld;

impl PmoveWorld for EmptyWorld {
    fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
        PmTrace::miss(end)
    }

    fn point_contents(&self, _point: Vec3) -> u32 {
        0
    }
}

fn body() -> PlayerBody {
    PlayerBody {
        entity: PLAYER_ENTITY_BASE,
        origin: Vec3::ZERO,
        mins: Vec3::new(-16.0, -16.0, -24.0),
        maxs: Vec3::new(16.0, 16.0, 40.0),
    }
}

#[test]
fn player_body_uses_legacy_octagonal_hull() {
    let hit = trace_player_body(
        body(),
        Vec3::new(0.0, -50.0, 8.0),
        Vec3::ZERO,
        Vec3::ZERO,
        Vec3::new(0.0, 50.0, 8.0),
    );
    assert!(hit.fraction < 1.0);
    assert_eq!(hit.plane_normal, -Vec3::Y);

    let corner = trace_player_body(
        body(),
        Vec3::new(-50.0, -50.0, 8.0),
        Vec3::ZERO,
        Vec3::ZERO,
        Vec3::new(50.0, 50.0, 8.0),
    );
    assert!(corner.fraction < 1.0);
    assert!(
        corner.plane_normal.x.abs() > 0.7 && corner.plane_normal.y.abs() > 0.7,
        "{:?}",
        corner.plane_normal
    );
}

#[test]
fn player_world_blocks_other_bodies_only_for_body_masks() {
    let empty = EmptyWorld;
    let mut bodies = [None; SLOT_CAPACITY];
    bodies[0] = Some(body());
    let world = PlayerWorld {
        world: &empty,
        bodies: &bodies,
    };
    let start = Vec3::new(50.0, 0.0, 8.0);
    let end = Vec3::new(-50.0, 0.0, 8.0);
    let block = world.trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_BODY);
    assert!(block.fraction < 1.0);
    assert_eq!(block.entity, PLAYER_ENTITY_BASE);
    assert!(world.is_player_entity(block.entity));

    assert_eq!(
        world
            .trace(start, Vec3::ZERO, Vec3::ZERO, end, CONTENTS_BODY >> 1)
            .fraction,
        1.0
    );
}
