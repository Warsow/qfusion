use std::sync::{Arc, Mutex, MutexGuard};

use qf_math::{Bounds, Vec3};
use qf_sim::combat::player::Player;
use qf_sim::entities::roster::Roster;
use qf_sim::entities::{MoverWorld, TriggerEvent};
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::sim::{Sim, SimEvent};
use qf_sim::value::Value;

use super::TICK_MS;
use super::api::ScriptResult;
use super::event::GameEvent;
use super::world::{GameModels, GameWorld};

pub(super) struct Core {
    pub(super) sim: Sim,
    pub(super) models: Arc<dyn GameModels>,
    pub(super) entities: rhai::Array,
    pub(super) world: Arc<dyn GameWorld>,
    pub(super) world_bounds: Bounds,
    pub(super) events: Vec<GameEvent>,
    pub(super) sim_events: Vec<SimEvent>,
    pub(super) pending_enemy_damage: Vec<(u32, i64, f32, f32)>,
}

impl Core {
    pub(super) fn now_ms(&self) -> u64 {
        self.sim.map().tick() * TICK_MS
    }

    /// Static collision plus the map's brush movers at their current pose.
    pub(super) fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        MoverWorld::new(&*self.world, &*self.models, self.sim.map().mover_poses()).trace(
            start,
            mins,
            maxs,
            end,
            qf_sim::movement::pmove::CONTENTS_SOLID,
        )
    }

    pub(super) fn roster(&mut self) -> Roster<'_> {
        self.sim.map_mut().roster()
    }

    pub(super) fn forward_map_events(&mut self) {
        for event in self.sim.map_mut().drain_events() {
            let (kind, fields) = match event {
                TriggerEvent::Used { source, target } => (
                    "use",
                    [("source", source), ("target", target)]
                        .map(|(k, v)| (k.to_owned(), Value::Int(v as i64))),
                ),
                _ => continue,
            };
            self.events.push(GameEvent {
                kind: kind.into(),
                fields: fields.into_iter().collect(),
            });
        }
    }
}

#[derive(Clone)]
pub struct Game(pub(super) Arc<Mutex<Core>>);

impl Game {
    pub(super) fn core(&self) -> MutexGuard<'_, Core> {
        self.0.lock().expect("game state poisoned")
    }

    pub(super) fn player_mut<R>(
        &self,
        id: i64,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        let mut core = self.core();
        usize::try_from(id)
            .ok()
            .and_then(|id| core.roster().with_player_mut(id, f))
            .ok_or_else(|| format!("no such player {id}").into())
    }
}
