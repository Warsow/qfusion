//! Generic, map-agnostic host for Rhai gametype scripts.
//!
//! The script owns rules and match state; it decides round transitions, objectives,
//! scoring, HUD data, team assignments, command handling, and damage policy. The host
//! owns the engine state and exposes deterministic primitives: map entities, static and
//! mover-aware collision traces, player state, inventories, timers, deterministic random
//! draws, a fixed 125 Hz clock, and event queues.
//!
//! # Script and host lifecycle
//!
//! A script is compiled into the sandboxed Rhai engine by a constructor, and every script
//! must define `init(g)` and `tick(g)`. Construction calls `init(g)` immediately. Each
//! [`crate::host::GameHost::tick`] advances the simulation first, forwards matching simulation events,
//! dispatches player damage callbacks, and then calls `tick(g)`. The fixed tick interval
//! is [`crate::host::TICK_MS`] milliseconds, and [`crate::host::GameHost::now_ms`] derives wall-clock-style script
//! time from the simulation tick without using a real clock.
//!
//! Optional script hooks include `start_match(g)`, `on_player_joined(g, id)`,
//! `on_team_change(g, id, team)`, `on_command(g, id, name, args)`,
//! `on_damage(g, victim, attacker, amount)`, `on_reload(g, old_version)`, and
//! `hud(g, id)`. Hook absence is non-fatal for optional-hook dispatch. Required hooks are checked during construction and
//! reload.
//!
//! Rhai receives a `Game` handle rather than raw engine pointers. Registered script
//! functions mutate or query player state, entities, bomb objective state, traces,
//! timers, movement, weapons, and emitted events. Scripts can expose values to Rust with
//! the `emit(kind, map)` function and lazy HUD maps with `hud(g, id)`.
//!
//! Script execution is operation-bounded and sized by [`crate::host::MAX_HOOK_OPERATIONS`],
//! expression depth, call depth, string size, array size, and map size. Wall clock,
//! `timestamp`, `eval`, and module imports are unavailable. A hook error aborts that
//! hook invocation, records a `script_fault` event, increments [`crate::host::GameHost::faults`],
//! and leaves earlier writes from the invocation standing. A configured fault limit
//! prevents execution of defined hooks while the fault count reaches that limit.
//! Changing the limit or reloading the script can clear that condition.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::Arc;

use qf_content::bsp::entities::Entity;
use qf_content::bsp::{Bsp, Model};
use qf_math::{Bounds, Vec3};
use qf_sim::combat::player::Player;
use qf_sim::entities::{Gametype, MapEntities, TriggerEvent};
use qf_sim::sim::{Sim, SimEvent};
use qf_sim::value::Value;
use rhai::{AST, CallFnOptions, Dynamic, Engine, FuncArgs, Map, Scope};

use self::api::register_api;
use self::catalog::EntityCatalog;
use self::core::{Core, HostScope};
use self::event::value_from_dynamic;
use self::sandbox::{sandboxed_engine, script_error};
use self::world::ModelBounds;

/// Duration of one authoritative simulation tick in milliseconds.
///
/// The host advances at 125 Hz. [`crate::host::GameHost::now_ms`] is a multiple of this constant,
/// and replay text records the same tick length for format validation.
pub const TICK_MS: u64 = 8;

mod api;
mod catalog;
mod core;
mod dispatch;
mod event;
mod handles;
mod hash;
mod lifecycle;
mod sandbox;
mod world;

#[cfg(test)]
mod tests;

pub use event::{GameError, GameEvent};
pub use handles::{EntHandle, Game, PlayerHandle, SiteHandle};
pub use sandbox::MAX_HOOK_OPERATIONS;
pub use world::{GameModels, GameWorld, OwnedBspWorld};

/// Host for one Rhai gametype script and one simulation world.
///
/// The host separates externally supplied engine/simulation operations from script-owned
/// rules. It retains Rhai private state across calls, can hot-reload a compatible script,
/// and exposes drained script and simulation event queues. Script state, the canonical
/// simulation, and the 8 ms tick clock participate in [`Self::state_hash`] and replay
/// determinism checks.
///
/// Constructing a host validates the script and immediately invokes `init(g)`. Script
/// hook calls are sandboxed; host mutation methods outside hooks are ordinary Rust
/// operations and do not run Rhai code.
pub struct GameHost {
    core: Core,
    engine: Engine,
    ast: AST,
    hooks: BTreeSet<String>,
    state: Dynamic,
    scope: Scope<'static>,
    faults: u32,
    fault_limit: Option<u32>,
    reloads: u32,
}

impl fmt::Debug for GameHost {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("GameHost")
    }
}

impl GameHost {
    /// Build a host from a parsed BSP using the built-in bomb gametype entity roster.
    ///
    /// This convenience constructor uses [`qf_sim::entities::Gametype::bomb`] and an
    /// [`crate::host::OwnedBspWorld`] backed by `bsp` for collision traces. `seed` initializes the
    /// simulation's deterministic random source.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if Rhai compilation fails, either required hook is missing,
    /// or the script's `init(g)` hook faults.
    pub fn from_bsp(script: &str, bsp: Arc<Bsp>, seed: u64) -> Result<Self, GameError> {
        Self::from_bsp_for_gametype(script, bsp, &Gametype::bomb(), seed)
    }

    /// Build a host from a parsed BSP with an explicit gametype entity roster.
    ///
    /// `gametype` controls entity spawning and map-roster behavior. The BSP supplies
    /// parsed entities, models, and the collision world; `seed` initializes deterministic
    /// simulation randomness.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] for script compilation errors, missing `init` or `tick`,
    /// or an error thrown by `init(g)`.
    pub fn from_bsp_for_gametype(
        script: &str,
        bsp: Arc<Bsp>,
        gametype: &Gametype,
        seed: u64,
    ) -> Result<Self, GameError> {
        profiling::scope!("qf-game::GameHost::from_bsp");
        let entity_count = bsp.parsed_entities.len();
        let bounds = bsp.models.first().map(|m| Bounds {
            mins: Vec3::from_array(m.mins),
            maxs: Vec3::from_array(m.maxs),
        });
        let entities = bsp.parsed_entities.clone();
        let models = bsp.models.clone();
        let host = Self::with_models_for_gametype(
            script,
            Arc::new(OwnedBspWorld(bsp.clone())),
            bsp,
            &entities,
            &models,
            bounds,
            gametype,
            seed,
        )?;
        tracing::info!(entity_count, "game host initialized from BSP");
        Ok(host)
    }

    /// Build a host for externally supplied collision, entity, and model data.
    ///
    /// This is the bomb-gametype convenience form. `world` answers movement traces,
    /// `entities` and `models` describe the map catalog and brush models, and
    /// `world_bounds` optionally caps the `in_world(point)` script query. If omitted,
    /// the host uses the 65,536-unit bounds in each direction. `seed` initializes the
    /// deterministic random source.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] for script compilation errors, missing required hooks,
    /// or a fault from `init(g)`.
    pub fn new(
        script: &str,
        world: Arc<dyn GameWorld>,
        entities: &[Entity],
        models: &[Model],
        world_bounds: Option<Bounds>,
        seed: u64,
    ) -> Result<Self, GameError> {
        Self::new_for_gametype(
            script,
            world,
            entities,
            models,
            world_bounds,
            &Gametype::bomb(),
            seed,
        )
    }

    /// Build a host for externally supplied data and an explicit gametype entity roster.
    ///
    /// `gametype` controls entity spawning and roster behavior. The host constructs
    /// model bounds from `models` for brush queries and uses `world` for collision traces.
    /// `world_bounds` is the inclusive box used by the Rhai `in_world(point)` function;
    /// it defaults to `mins = -65536` and `maxs = 65536` on every axis.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] for script compilation or validation failures and for a
    /// fault thrown by `init(g)`.
    pub fn new_for_gametype(
        script: &str,
        world: Arc<dyn GameWorld>,
        entities: &[Entity],
        models: &[Model],
        world_bounds: Option<Bounds>,
        gametype: &Gametype,
        seed: u64,
    ) -> Result<Self, GameError> {
        let brush = Arc::new(ModelBounds(
            models
                .iter()
                .map(|m| (Vec3::from_array(m.mins), Vec3::from_array(m.maxs)))
                .collect(),
        ));
        Self::with_models_for_gametype(
            script,
            world,
            brush,
            entities,
            models,
            world_bounds,
            gametype,
            seed,
        )
    }

    /// Build a bomb-gametype host with explicit collision and brush-model providers.
    ///
    /// Use this form when `world` and `brush` cannot be derived together, or when brush
    /// models come from a different source than BSP geometry. `entities` populate the
    /// Rhai entity catalog, `models` supply exported model bounds, and `world_bounds`
    /// defaults to the host-wide 65,536-unit bounds.
    pub fn with_models(
        script: &str,
        world: Arc<dyn GameWorld>,
        brush: Arc<dyn GameModels>,
        entities: &[Entity],
        models: &[Model],
        world_bounds: Option<Bounds>,
        seed: u64,
    ) -> Result<Self, GameError> {
        Self::with_models_for_gametype(
            script,
            world,
            brush,
            entities,
            models,
            world_bounds,
            &Gametype::bomb(),
            seed,
        )
    }

    #[allow(clippy::too_many_arguments)]
    /// Build a host with explicit collision and brush-model providers and a gametype.
    ///
    /// This is the lowest-level public constructor. `world` answers world traces,
    /// `brush` answers brush-model bounds/touch queries, `gametype` controls spawn rules,
    /// and `seed` seeds the deterministic simulation. The constructor compiles `script`,
    /// verifies `init(g)` and `tick(g)`, initializes the map roster, invokes `init(g)`,
    /// and returns the ready host.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if compilation or hook validation fails, the required
    /// `init(g)` or `tick(g)` hook is absent, or `init(g)` faults.
    pub fn with_models_for_gametype(
        script: &str,
        world: Arc<dyn GameWorld>,
        brush: Arc<dyn GameModels>,
        entities: &[Entity],
        models: &[Model],
        world_bounds: Option<Bounds>,
        gametype: &Gametype,
        seed: u64,
    ) -> Result<Self, GameError> {
        let mut engine = sandboxed_engine();
        register_api(&mut engine);
        let ast = engine.compile(script).map_err(script_error)?;
        let hooks = ast.iter_functions().map(|f| f.name.to_string()).collect();
        let mut sim = Sim::new(
            MapEntities::spawn_for_gametype(entities, &*brush, gametype),
            seed,
        );
        sim.map_mut().init_roster();
        let core = Core {
            sim,
            models: brush,
            catalog: EntityCatalog::new(entities, models),
            world,
            world_bounds: world_bounds.unwrap_or(Bounds {
                mins: Vec3::splat(-65536.0),
                maxs: Vec3::splat(65536.0),
            }),
            events: Vec::new(),
            sim_events: Vec::new(),
            pending_damage: Vec::new(),
            active_damage: None,
            pending_blast_damage: Vec::new(),
        };
        let mut host = Self {
            core,
            engine,
            ast,
            hooks,
            state: Dynamic::from(Map::new()),
            scope: Scope::new(),
            faults: 0,
            fault_limit: None,
            reloads: 0,
        };
        for required in ["init", "tick"] {
            if !host.hooks.contains(required) {
                return Err(script_error(format!("script lacks `{required}`")));
            }
        }
        host.call("init", (Game,)).map(drop)?;
        Ok(host)
    }
    fn call(&mut self, name: &str, args: impl FuncArgs) -> Result<Dynamic, GameError> {
        profiling::scope!("qf-game::GameHost::call");
        let result = match self.call_raw(name, args) {
            Ok(result) => result,
            Err(error) => {
                let core = &mut self.core;
                core.pending_damage.clear();
                return Err(error);
            }
        };
        self.flush_pending_dispatches()?;
        Ok(result)
    }

    fn call_raw(&mut self, name: &str, args: impl FuncArgs) -> Result<Dynamic, GameError> {
        if !self.hooks.contains(name) {
            return Ok(Dynamic::UNIT);
        }
        if self.disabled() {
            return Err(script_error(
                "gametype disabled after repeated script faults",
            ));
        }
        let options = CallFnOptions::new()
            .eval_ast(false)
            .bind_this_ptr(&mut self.state);
        self.scope.clear();
        let _host_scope = HostScope::enter(&mut self.core);
        let result = self.engine.call_fn_with_options::<Dynamic>(
            options,
            &mut self.scope,
            &self.ast,
            name,
            args,
        );
        self.core.pending_blast_damage.clear();
        let result = result.map_err(|error| {
            self.faults += 1;
            tracing::warn!(hook = name, error = %error, "gametype hook failed");
            let core = &mut self.core;
            let mut fields = BTreeMap::new();
            fields.insert("hook".into(), Value::Str(name.to_owned()));
            fields.insert("tick".into(), Value::Int((core.now_ms() / TICK_MS) as i64));
            fields.insert("message".into(), Value::Str(error.to_string()));
            core.events.push(GameEvent {
                kind: "script_fault".into(),
                fields,
            });
            script_error(error)
        })?;
        Ok(result)
    }

    /// Number of hook invocations that have errored or exceeded execution limits.
    ///
    /// A fault increments this count once, queues a `script_fault` [`crate::host::GameEvent`], and
    /// aborts only the failing invocation. Earlier writes from that invocation remain
    /// in the simulation. A fault limit configured by [`Self::set_fault_limit`] is
    /// checked against this count before executing a defined hook.
    pub fn faults(&self) -> u32 {
        self.faults
    }

    /// Sets the fault threshold for executing defined script hooks.
    ///
    /// When [`Self::faults`] reaches `limit`, defined hooks return an error
    /// without running; absent optional hooks remain successful no-ops.
    /// `None` disables the limit. Reloading resets the fault count, but a
    /// limit of zero still disables defined hooks.
    pub fn set_fault_limit(&mut self, limit: Option<u32>) {
        self.fault_limit = limit;
    }

    /// Whether the fault threshold prevents defined script hooks from running.
    ///
    /// This is true exactly when a non-`None` fault limit has been configured and
    /// [`Self::faults`] is greater than or equal to that limit. Reloading resets
    /// the fault count, but a zero limit still makes this return `true`.
    pub fn disabled(&self) -> bool {
        self.fault_limit.is_some_and(|limit| self.faults >= limit)
    }

    /// Hot reload for development. Call between ticks, never from inside a hook. The new
    /// source is compiled and checked for the required hooks first; on failure the old
    /// script keeps running and the error is returned. On success the AST is swapped,
    /// the script's private Rhai state is kept, the fault count is reset, and
    /// `on_reload(g, old_version)` runs if the new script defines it. `old_version` is
    /// the previous [`Self::reloads`] value. Swapping the AST increments `reloads` even
    /// if the optional reload hook subsequently faults, so a running
    /// [`crate::replay::Recorder`] cannot finish a replayable recording after reload.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] for compilation failure, missing
    /// required hooks, or when `on_reload(g, old_version)` faults or is
    /// rejected by the fault limit. A compile or hook-validation error leaves
    /// the old AST and hook set unchanged.
    pub fn reload_script(&mut self, script: &str) -> Result<(), GameError> {
        let ast = self.engine.compile(script).map_err(script_error)?;
        let hooks: BTreeSet<String> = ast.iter_functions().map(|f| f.name.to_string()).collect();
        for required in ["init", "tick"] {
            if !hooks.contains(required) {
                return Err(script_error(format!("script lacks `{required}`")));
            }
        }
        let old_version = self.reloads as i64;
        self.ast = ast;
        self.hooks = hooks;
        self.faults = 0;
        self.reloads += 1;
        let result = self.call("on_reload", (Game, old_version)).map(drop);
        self.core.sim.map_mut().clear_hud();
        if result.is_ok() {
            tracing::info!(version = self.reloads, "gametype script reloaded");
        }
        result
    }

    /// Number of times an AST has been swapped by [`Self::reload_script`].
    ///
    /// `0` means the host still uses the script supplied at construction. The count
    /// increments before `on_reload(g, old_version)` is invoked, so it includes a reload
    /// whose optional reload hook faults. It does not increment if compilation or
    /// required-hook validation fails.
    pub fn reloads(&self) -> u32 {
        self.reloads
    }

    /// Invoke the optional Rhai `start_match(g)` hook.
    ///
    /// The host clears the player's HUD caches after the call, whether or not the hook
    /// is defined. The hook itself controls match state and must return normally for
    /// this method to succeed.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if an invoked hook faults or is
    /// rejected by the fault limit.
    pub fn start_match(&mut self) -> Result<(), GameError> {
        let result = self.call("start_match", (Game,)).map(drop);
        self.core.sim.map_mut().clear_hud();
        result
    }

    /// Advance the authoritative simulation by one 8 ms tick and run `tick(g)`.
    ///
    /// The host first advances the simulation, drains simulation events, converts
    /// trigger `used` events into `use` [`crate::host::GameEvent`]s, and dispatches accumulated damage
    /// to the script's `on_damage(g, victim, attacker, amount)` hook. If damage
    /// dispatch succeeds, it runs `tick(g)` and clears player HUD caches, even
    /// if that hook fails. A damage-dispatch failure returns before this cache
    /// clear. `now_ms` advances by [`crate::host::TICK_MS`] once for a successful
    /// or hook-failed tick; if the lower-level simulation tick fails, no script
    /// hook runs.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] for a simulation error, a hook fault,
    /// or a hook rejected by the fault limit.
    pub fn tick(&mut self) -> Result<(), GameError> {
        profiling::scope!("qf-game::GameHost::tick");
        let damage_dispatches = {
            let core = &mut self.core;
            let world = core.world.clone();
            let models = core.models.clone();
            core.sim.tick(&*world, &*models).map_err(script_error)?;
            let mut damage_dispatches = Vec::new();
            for event in core.sim.drain_events() {
                match &event {
                    SimEvent::Damage(request) => {
                        damage_dispatches.push(*request);
                    }
                    SimEvent::Trigger(TriggerEvent::Used { source, target }) => {
                        let fields = [("source", *source), ("target", *target)]
                            .into_iter()
                            .map(|(key, value)| (key.to_owned(), Value::Int(value as i64)))
                            .collect();
                        core.events.push(GameEvent {
                            kind: "use".into(),
                            fields,
                        });
                    }
                    _ => {}
                }
                core.sim_events.push(event);
            }
            damage_dispatches
        };
        for request in damage_dispatches {
            self.dispatch_existing_player_damage(request)?;
            self.flush_pending_dispatches()?;
        }
        let result = self.call("tick", (Game,)).map(drop);
        self.core.sim.map_mut().clear_hud();
        result
    }

    /// Drain script-facing gametype events emitted by the host or Rhai hooks.
    ///
    /// `take_events` removes and returns all pending [`crate::host::GameEvent`] values. Subsequent
    /// calls return only events emitted since the previous drain. Event kinds and fields
    /// are script-defined except for host-generated kinds such as `script_fault` and
    /// trigger `use`.
    pub fn take_events(&mut self) -> Vec<GameEvent> {
        std::mem::take(&mut self.core.events)
    }

    /// Drain low-level simulation events queued by movement, triggers, damage, kills,
    /// and other engine systems.
    ///
    /// This is separate from [`Self::take_events`]. Draining removes the returned events
    /// and does not replay or re-dispatch them.
    pub fn take_sim_events(&mut self) -> Vec<SimEvent> {
        std::mem::take(&mut self.core.sim_events)
    }

    /// Whether the script or host currently has movement locked.
    ///
    /// Movement lock is simulation state and does not itself prevent direct state
    /// mutation through Rust host methods.
    pub fn movement_locked(&self) -> bool {
        self.core.sim.map().movement_locked()
    }

    /// Current deterministic simulation time in milliseconds.
    ///
    /// This is `simulation_tick * 8`; it does not read the operating-system clock.
    pub fn now_ms(&self) -> u64 {
        self.core.now_ms()
    }

    /// FNV-1a hash of the canonical simulation state and the script's private state.
    /// `GameEvent`s are outputs, not state, and are not hashed.
    pub fn state_hash(&self) -> u64 {
        let mut hash = self::hash::ScriptHash::new(self.core.sim.state_hash());
        hash.dynamic(&self.state);
        hash.finish()
    }

    /// Return a snapshot clone of one player's simulation state.
    ///
    /// The returned [`qf_sim::combat::player::Player`] is detached from the host: mutating it does not change
    /// host state. Positions and velocities are engine coordinates, while health and
    /// armor are simulation floating-point values.
    ///
    /// # Panics
    ///
    /// Panics if `id` is not a valid player slot.
    pub fn player(&self, id: usize) -> Player {
        self.core
            .sim
            .map()
            .get_player(id)
            .expect("no such player")
            .clone()
    }

    /// Number of player slots in the current simulation roster.
    ///
    /// Joining a player adds a slot and is distinct from a player being alive or
    /// spectating.
    pub fn player_count(&self) -> usize {
        self.core.sim.map().player_count()
    }

    /// Gametype-defined HUD values for one player.
    ///
    /// Values are computed lazily with `hud(g, id)` and cached until the host clears
    /// HUD caches for a tick or lifecycle/command mutation. If the script defines no
    /// `hud` hook, this returns an empty map and caches it.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if a cache miss requires a HUD hook
    /// that faults or is rejected by the fault limit.
    pub fn hud(&mut self, id: usize) -> Result<BTreeMap<String, Value>, GameError> {
        if let Some(values) = self.core.sim.map_mut().hud(id) {
            return Ok(values.clone());
        }
        if !self.hooks.contains("hud") {
            self.core.sim.map_mut().publish_hud(id, BTreeMap::new());
            return Ok(BTreeMap::new());
        }
        let values = self.compute_hud(id)?;
        self.core.sim.map_mut().publish_hud(id, values.clone());
        Ok(values)
    }

    /// Populate one player's lazy HUD cache and run `f` against it without cloning.
    ///
    /// The closure receives the cached `BTreeMap`; calling it is not itself a Rhai hook.
    ///
    /// # Errors
    ///
    /// Returns [`crate::host::GameError`] if a cache miss requires a HUD hook
    /// that faults or is rejected by the fault limit.
    pub fn with_hud<R>(
        &mut self,
        id: usize,
        f: impl FnOnce(&BTreeMap<String, Value>) -> R,
    ) -> Result<R, GameError> {
        if self.core.sim.map_mut().hud(id).is_none() {
            let values = if self.hooks.contains("hud") {
                self.compute_hud(id)?
            } else {
                BTreeMap::new()
            };
            self.core.sim.map_mut().publish_hud(id, values);
        }
        let core = &mut self.core;
        let map = core.sim.map_mut();
        Ok(f(map.hud(id).expect("HUD cache was populated")))
    }
    fn compute_hud(&mut self, id: usize) -> Result<BTreeMap<String, Value>, GameError> {
        let result = self.call("hud", (Game, id as i64))?;
        let map = result.try_cast::<Map>().unwrap_or_default();
        Ok(map
            .iter()
            .filter_map(|(key, value)| Some((key.to_string(), value_from_dynamic(value)?)))
            .collect())
    }
}
