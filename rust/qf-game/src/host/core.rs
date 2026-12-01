use std::cell::Cell;
use std::marker::PhantomData;
use std::ops::{Deref, DerefMut};
use std::ptr::NonNull;
use std::sync::Arc;

use qf_math::{Bounds, Vec3};
use qf_sim::combat::player::DamageRequest;
use qf_sim::entities::{MoverWorld, TriggerEvent};
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::sim::{Sim, SimEvent};
use qf_sim::value::Value;

use super::TICK_MS;

use super::catalog::EntityCatalog;
use super::event::GameEvent;
use super::world::{GameModels, GameWorld};

pub(super) struct Core {
    pub(super) sim: Sim,
    pub(super) models: Arc<dyn GameModels>,
    pub(super) catalog: EntityCatalog,
    pub(super) world: Arc<dyn GameWorld>,
    pub(super) world_bounds: Bounds,
    pub(super) events: Vec<GameEvent>,
    pub(super) sim_events: Vec<SimEvent>,
    pub(super) pending_damage: Vec<DamageRequest>,
    pub(super) pending_enemy_damage: Vec<(u32, i64, f32, f32)>,
    pub(super) active_damage: Option<DamageRequest>,
    pub(super) pending_blast_damage: Vec<(usize, f32)>,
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

    pub(super) fn take_pending_blast_damage(&mut self, victim: usize, amount: f32) -> bool {
        let Some(index) = self
            .pending_blast_damage
            .iter()
            .position(|&(slot, hit)| slot == victim && hit.to_bits() == amount.to_bits())
        else {
            return false;
        };
        self.pending_blast_damage.swap_remove(index);
        true
    }
    pub(super) fn forward_map_events(&mut self) {
        for event in self.sim.map_mut().drain_events() {
            let requests = self.sim.map().damage_requests(&event);
            self.sim_events.push(SimEvent::Trigger(event.clone()));
            for request in requests {
                self.pending_damage.push(request);
                self.sim_events.push(SimEvent::Damage(request));
            }
            if let TriggerEvent::Used { source, target } = event {
                let fields = [("source", source), ("target", target)]
                    .map(|(key, value)| (key.to_owned(), Value::Int(value as i64)));
                self.events.push(GameEvent {
                    kind: "use".into(),
                    fields: fields.into_iter().collect(),
                });
            }
        }
    }
}

thread_local! {
    static HOST: (Cell<Option<NonNull<Core>>>, Cell<bool>) = const {
        (Cell::new(None), Cell::new(false))
    };
}

/// Installs this host as the Rhai handle target until the scope is dropped.
pub(super) struct HostScope {
    previous_ptr: Option<NonNull<Core>>,
    previous_borrowed: bool,
}

impl HostScope {
    pub(super) fn enter(core: &mut Core) -> Self {
        HOST.with(|(ptr, borrowed)| Self {
            previous_ptr: ptr.replace(Some(NonNull::from(core))),
            previous_borrowed: borrowed.replace(false),
        })
    }
}

impl Drop for HostScope {
    fn drop(&mut self) {
        HOST.with(|(ptr, borrowed)| {
            ptr.set(self.previous_ptr);
            borrowed.set(self.previous_borrowed);
        });
    }
}

pub(super) struct BorrowGuard;

impl BorrowGuard {
    pub(super) fn enter() -> (Self, NonNull<Core>) {
        HOST.with(|(ptr, borrowed)| {
            let ptr = ptr
                .get()
                .expect("Rhai Game used outside an active host scope");
            assert!(!borrowed.replace(true), "re-entrant Rhai core borrow");
            (Self, ptr)
        })
    }
}

impl Drop for BorrowGuard {
    fn drop(&mut self) {
        HOST.with(|(_, borrowed)| borrowed.set(false));
    }
}

pub(super) struct CoreGuard<'a> {
    pub(super) _borrow: BorrowGuard,
    pub(super) ptr: NonNull<Core>,
    pub(super) marker: PhantomData<&'a mut Core>,
}

impl Deref for CoreGuard<'_> {
    type Target = Core;

    fn deref(&self) -> &Self::Target {
        unsafe { self.ptr.as_ref() }
    }
}

impl DerefMut for CoreGuard<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.ptr.as_mut() }
    }
}
