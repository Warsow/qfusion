use std::cell::Cell;
use std::marker::PhantomData;
use std::ops::{Deref, DerefMut};
use std::ptr::NonNull;
use std::sync::Arc;

use qf_math::{Bounds, Vec3};
use qf_sim::combat::player::{DamageRequest, Player};
use qf_sim::entities::{MoverWorld, TriggerEvent};
use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
use qf_sim::sim::{Sim, SimEvent};
use qf_sim::value::Value;

use super::TICK_MS;
use super::api::ScriptResult;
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

struct BorrowGuard;

impl BorrowGuard {
    fn enter() -> (Self, NonNull<Core>) {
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
    _borrow: BorrowGuard,
    ptr: NonNull<Core>,
    marker: PhantomData<&'a mut Core>,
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
/// A validated script-facing player slot.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PlayerHandle(pub u8);

/// A validated script-facing BSP entity lump index.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct EntHandle(pub usize);

/// Lightweight script handle whose target is installed by [`HostScope`].
#[derive(Clone, Copy, Debug, Default)]
pub struct Game;

impl Game {
    pub(super) fn core(&self) -> CoreGuard<'_> {
        let (borrow, ptr) = BorrowGuard::enter();
        CoreGuard {
            _borrow: borrow,
            ptr,
            marker: PhantomData,
        }
    }
    pub(super) fn with_core<R>(&self, f: impl FnOnce(&Core) -> R) -> R {
        let (_guard, ptr) = BorrowGuard::enter();
        // The active HostScope exclusively owns this pointer. The borrow guard rejects
        // any re-entrant access until this reference's closure returns or unwinds.
        f(unsafe { ptr.as_ref() })
    }

    pub(super) fn with_core_mut<R>(&self, f: impl FnOnce(&mut Core) -> R) -> R {
        let (_guard, mut ptr) = BorrowGuard::enter();
        // The active HostScope exclusively owns this pointer. The borrow guard rejects
        // any re-entrant access until this mutable reference's closure returns or unwinds.
        f(unsafe { ptr.as_mut() })
    }

    pub(super) fn player_mut<R>(
        &self,
        id: i64,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.player_slot_mut(id, f)
    }

    pub(super) fn player_handle_mut<R>(
        &self,
        handle: PlayerHandle,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.validated_player_mut(usize::from(handle.0), f)
    }

    pub(super) fn player_slot_mut<R>(
        &self,
        id: i64,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        let id = usize::try_from(id).map_err(|_| format!("no such player {id}"))?;
        self.validated_player_mut(id, f)
    }

    fn validated_player_mut<R>(
        &self,
        id: usize,
        f: impl FnOnce(&mut Player) -> R,
    ) -> ScriptResult<R> {
        self.with_core_mut(|core| {
            core.sim
                .map_mut()
                .with_player_mut(id, f)
                .ok_or_else(|| format!("no such player {id}").into())
        })
    }

    pub(super) fn entity_index(&self, handle: EntHandle) -> ScriptResult<usize> {
        self.with_core(|core| {
            if handle.0 < core.catalog.len() {
                Ok(handle.0)
            } else {
                Err(format!("no such entity {}", handle.0).into())
            }
        })
    }
}
