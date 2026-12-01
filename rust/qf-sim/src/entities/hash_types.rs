use qf_content::assets::EntityModelReference;
use qf_math::{Vec3, ViewAngles};

use super::Fnv;
use crate::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use crate::combat::pickups::{PickupEvent, PickupState};
use crate::combat::player::Team;
use crate::combat::{Inventory, WeaponState};
use crate::entities::components::*;
use crate::entities::objectives::*;
use crate::entities::players::{Cmd, LastTick, TeamC, Walker};
use crate::movement::pmove::{
    PmEvent, PmoveCommand, PmoveResult, PmoveRules, PmoveState, PmoveStats, PredictedEvent,
};
use crate::movement::walk::{TickOutcome, WalkCommand, WalkPlayer};
use crate::sound::{SoundChannel, SoundEvent, SoundName, SoundPosition};

include!("hash_components.rs");
include!("hash_players.rs");
include!("hash_events.rs");
include!("hash_objectives.rs");
