use qf_math::{Bounds, Vec3};

/// Lifecycle phase of the public bomb objective state.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum BombPhase {
    #[default]
    /// No bomb objective is active.
    Idle,
    /// The bomb is held by a player.
    Carried,
    /// The bomb is entering the drop animation/state.
    Dropping,
    /// The bomb is lying on the map.
    Dropped,
    /// A player is in progress of planting at a site.
    Planting,
    /// The bomb is planted but not yet armed.
    Planted,
    /// The planted bomb is armed and running toward detonation.
    Armed,
    /// The bomb was successfully defused.
    Defused,
    /// The bomb detonated.
    Exploded,
}

impl BombPhase {
    /// Returns the lowercase public name for this phase.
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

    /// Converts a lowercase public phase name to a bomb phase.
    ///
    /// Unknown names return `None`; whitespace and alternate casing are not
    /// normalized by this deterministic parser.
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

/// Snapshot of the bomb objective owned by [`crate::entities::MapEntities`].
///
/// Values are public data rather than ECS components. Presentation code should
/// synchronize only the documented fields it uses; simulation scripts own the
/// phase transitions and timestamps.
#[derive(Clone, Debug, PartialEq)]
pub struct BombObjectiveState {
    /// Current lifecycle phase.
    pub phase: BombPhase,
    /// Current bomb world origin.
    pub origin: Vec3,
    /// Script-owned bomb velocity in simulation units.
    pub velocity: Vec3,
    /// Engine slot holding the bomb, if carried.
    pub carrier: Option<u8>,
    /// Registered bomb-site index, if a site is selected or planted.
    pub site: Option<u8>,
    /// Script-owned elapsed milliseconds for the current objective action.
    pub since_ms: i64,
    /// Script-owned absolute explosion time in milliseconds.
    pub explode_at_ms: i64,
    /// Script-owned absolute arm deadline or progress time in milliseconds.
    pub arm_ms: i64,
    /// Script-owned absolute defuse deadline or progress time in milliseconds.
    pub defuse_ms: i64,
    /// Engine slot that dropped or planted the bomb, if known.
    pub dropper: Option<u8>,
    /// Script-owned absolute retake time in milliseconds.
    pub retake_at_ms: i64,
    /// Whether hurry or overtime presentation is active.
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

/// Compatibility name for [`BombObjectiveState`].
pub type BombStateData = BombObjectiveState;

/// One scripted or bomb-plant explosion produced at a bomb site.
#[derive(Clone, Debug, PartialEq)]
pub struct SiteExplosionSpec {
    /// World-space explosion origin.
    pub origin: Vec3,
    /// Blast radius in simulation units.
    pub radius: f64,
    /// Explosion damage value.
    pub damage: f64,
    /// Relative delay from the timer schedule in milliseconds.
    pub delay_ms: i64,
    /// Optional mover lump associated with this site explosion.
    pub mover_lump: Option<usize>,
}

/// Public description of one bomb-plant site.
#[derive(Clone, Debug, PartialEq)]
pub struct BombSiteSpec {
    /// Display letter or identifier for the site.
    pub letter: String,
    /// Fallback indicator location used when no trigger bounds are supplied.
    pub indicator: Vec3,
    /// Player-AABB trigger bounds; an empty list uses `indicator` distance logic.
    pub triggers: Vec<Bounds>,
    /// Explosions associated with this site.
    pub explosions: Vec<SiteExplosionSpec>,
}

/// A one-shot objective timer with explosion or mover metadata.
#[derive(Clone, Debug, PartialEq)]
pub struct ScheduledTimerSpec {
    /// Stable ID assigned or overwritten by [`crate::entities::MapEntities::schedule_timer`].
    pub id: u32,
    /// Absolute level time, in milliseconds, at which the timer becomes due.
    pub due_ms: i64,
    /// Caller-defined timer kind string.
    pub kind: String,
    /// Timer or explosion origin.
    pub origin: Vec3,
    /// Optional blast radius in simulation units.
    pub radius: f64,
    /// Optional timer damage value.
    pub damage: f64,
    /// Optional mover lump associated with the timer effect.
    pub mover_lump: Option<usize>,
}

/// Alias for [`ScheduledTimerSpec`] used in due-timer queues.
pub type DueTimer = ScheduledTimerSpec;
