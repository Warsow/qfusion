use qf_math::{Angles, Pose, Vec3};

/// Where a teleporter sends the player.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Destination {
    /// World-space destination position.
    pub origin: Vec3,
    /// Pitch (positive down), yaw, roll in the legacy convention.
    pub angles: Vec3,
}

/// Another solid player that a teleport or `func_killbox` can telefrag.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Occupant {
    /// External occupant identity used to report telefrag victims.
    pub id: u32,
    /// World-space occupant origin.
    pub origin: Vec3,
    /// Minimum bound offset relative to `origin`.
    pub mins: Vec3,
    /// Maximum bound offset relative to `origin`.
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
    /// A player touched a `trigger_push` and should receive launch velocity.
    JumpPad {
        /// Stable lump index of the jump pad.
        entity: usize,
        /// Engine slot of the actor, or None when the simulation has no slot identity.
        actor: Option<u8>,
        /// Actor's true world origin at the trigger touch.
        origin: Vec3,
        /// Velocity to apply after the touch.
        velocity: Vec3,
    },
    /// A player touched a teleport volume.
    Teleport {
        /// Stable lump index of the teleporter.
        entity: usize,
        /// Engine slot of the actor, or None when the simulation has no slot identity.
        actor: Option<u8>,
        /// Actor's true world origin immediately before teleporting.
        origin: Vec3,
        /// Destination origin and view angles.
        destination: Destination,
        /// Velocity that remains after teleport processing.
        velocity: Vec3,
    },
    /// A hurt volume requests damage for a player.
    Hurt {
        /// Stable lump index of the hurt volume.
        entity: usize,
        /// Engine slot of the victim, when one was present.
        victim: Option<u8>,
        /// Damage amount in the map key's units.
        damage: i32,
        /// Whether the event is lethal regardless of remaining health.
        kill: bool,
        /// Whether protection or armor rules are intentionally bypassed.
        no_protection: bool,
    },
    /// One map entity used another entity through a `target` key.
    Used {
        /// Stable lump index of the firing source.
        source: usize,
        /// Stable lump index of the entity that was used.
        target: usize,
    },
    /// Text requested by `target_print` or a counter.
    Message {
        /// Stable lump index of the entity producing the message.
        entity: usize,
        /// Message text to present to the caller.
        text: String,
    },
    /// A `target_kill` action requested lethal effect.
    Kill {
        /// Stable lump index of the kill target.
        entity: usize,
        /// Engine slot of the victim, when one was present.
        victim: Option<u8>,
    },
    /// A `func_killbox` found a victim inside its brush box.
    Telefrag {
        /// Stable lump index of the killbox entity.
        entity: usize,
        /// Registered slot, standalone player or external occupant victim.
        victim: Victim,
    },
    /// A mover pushed against a player and requested crush damage.
    Crush {
        /// Stable lump index of the mover.
        entity: usize,
        /// Engine slot of the victim, when one was present.
        victim: Option<u8>,
        /// Crush damage amount.
        damage: i32,
    },
}

/// Current placement of a brush mover; model `model` is drawn and collided at
/// `origin` rotated by `angles` (pitch positive down, yaw, roll).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct MoverPose {
    /// Position in the entity lump, also the entity number of its trace hits.
    pub entity: usize,
    /// Inline BSP model index used for bounds and tracing.
    pub model: usize,
    /// Current world-space mover origin.
    pub origin: Vec3,
    /// Pitch (positive down), yaw and roll in the legacy angle convention.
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
    /// Zero-based position of the entity in the source lump.
    pub entity: usize,
    /// Classname reported by the spawner.
    pub classname: String,
    /// Short stable reason such as missing model or unsupported spawn state.
    pub reason: &'static str,
}
