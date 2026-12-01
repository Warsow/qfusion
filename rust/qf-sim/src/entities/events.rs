use qf_math::{Angles, Pose, Vec3};

/// Where a teleporter sends the player.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Destination {
    pub origin: Vec3,
    /// Pitch (positive down), yaw, roll in the legacy convention.
    pub angles: Vec3,
}

/// Another solid player that a teleport or `func_killbox` can telefrag.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Occupant {
    pub id: u32,
    pub origin: Vec3,
    pub mins: Vec3,
    pub maxs: Vec3,
}

/// Who a telefrag kills.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Victim {
    /// A player registered in the simulation by engine slot.
    Slot(u8),
    /// The standalone local player, with no engine slot.
    Player,
    /// An [`Occupant`] by its id.
    Occupant(u32),
}

/// Something that happened because of the entities. `entity` fields are
/// positions in the map's entity lump.
#[derive(Clone, Debug, PartialEq)]
pub enum TriggerEvent {
    JumpPad {
        entity: usize,
        velocity: Vec3,
    },
    Teleport {
        entity: usize,
        destination: Destination,
        velocity: Vec3,
    },
    /// Damage to apply to the player; `kill` means lethal regardless of health.
    Hurt {
        entity: usize,
        victim: Option<u8>,
        damage: i32,
        kill: bool,
        no_protection: bool,
    },
    /// `source` fired `target` through its `target` key.
    Used {
        source: usize,
        target: usize,
    },
    /// Centre-print text from a `message` key or a counter.
    Message {
        entity: usize,
        text: String,
    },
    /// `target_kill`: the local player dies, regardless of health.
    Kill {
        entity: usize,
        victim: Option<u8>,
    },
    /// `KillBox` found `victim` inside the box of `entity`.
    Telefrag {
        entity: usize,
        victim: Victim,
    },
    /// A mover pushed against the player and deals crush damage (`MOD_CRUSH`).
    Crush {
        entity: usize,
        victim: Option<u8>,
        damage: i32,
    },
}

/// Current placement of a brush mover; model `model` is drawn and collided at
/// `origin` rotated by `angles` (pitch positive down, yaw, roll).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct MoverPose {
    /// Position in the entity lump, also the entity number of its trace hits.
    pub entity: usize,
    pub model: usize,
    pub origin: Vec3,
    pub angles: Vec3,
}

impl MoverPose {
    /// Maps a point in the model's own space to world space.
    pub fn local_to_world(&self, local: Vec3) -> Vec3 {
        let axis = Angles::from_array(self.angles.to_array()).to_axis();
        Pose {
            origin: self.origin,
            axis: Some(axis),
        }
        .local_to_world_point(local)
    }
}

/// Why an entity with a supported classname was not instantiated.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpawnWarning {
    pub entity: usize,
    pub classname: String,
    pub reason: &'static str,
}
