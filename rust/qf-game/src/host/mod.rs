//! Generic, map-agnostic host for Rhai gametype scripts.
//!
//! The script owns the rules (round lifecycle, objectives, scoring, HUD data). The host
//! only provides primitives: map entities, collision traces, player state with
//! health/armor, deterministic randomness, a fixed 125 Hz clock and an event queue.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::Arc;

use qf_content::bsp::entities::Entity;
use qf_content::bsp::{Bsp, Model};
use qf_math::{Bounds, Vec3};
use qf_sim::combat::firing::WeaponEvent;
use qf_sim::combat::player::Player;
use qf_sim::entities::{Gametype, MapEntities, TriggerEvent};
use qf_sim::sim::{Sim, SimEvent};
use qf_sim::value::Value;
use rhai::{AST, CallFnOptions, Dynamic, Engine, FuncArgs, Map, Scope};

use self::api::register_api;
use self::catalog::EntityCatalog;
use self::core::{Core, HostScope};
use self::dispatch::DamageDispatch;
use self::event::value_from_dynamic;
use self::sandbox::{sandboxed_engine, script_error};
use self::world::ModelBounds;

pub const TICK_MS: u64 = 8;

mod api;
mod catalog;
mod core;
mod dispatch;
mod event;
mod handles;
mod lifecycle;
mod sandbox;
mod world;

#[cfg(test)]
mod tests;

pub use event::{GameError, GameEvent};
pub use handles::{EntHandle, Game, PlayerHandle};
pub use sandbox::MAX_HOOK_OPERATIONS;
pub use world::{GameModels, GameWorld, OwnedBspWorld};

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
    pub fn from_bsp(script: &str, bsp: Arc<Bsp>, seed: u64) -> Result<Self, GameError> {
        Self::from_bsp_for_gametype(script, bsp, &Gametype::bomb(), seed)
    }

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

    /// Like [`Self::new`] with explicit brush-model queries for the map entity world.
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
            pending_enemy_damage: Vec::new(),
            active_damage: None,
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
        host.sync_bomb_world_model();
        Ok(host)
    }
    fn call(&mut self, name: &str, args: impl FuncArgs) -> Result<Dynamic, GameError> {
        profiling::scope!("qf-game::GameHost::call");
        let result = match self.call_raw(name, args) {
            Ok(result) => result,
            Err(error) => {
                let core = &mut self.core;
                core.pending_damage.clear();
                core.pending_enemy_damage.clear();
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

    pub fn faults(&self) -> u32 {
        self.faults
    }

    /// Disables the gametype once `faults()` reaches `limit` (`None`, the default, never
    /// disables). A disabled host runs no hooks: every call returns an error until
    /// [`Self::reload_script`] succeeds, which clears the fault count.
    pub fn set_fault_limit(&mut self, limit: Option<u32>) {
        self.fault_limit = limit;
    }

    pub fn disabled(&self) -> bool {
        self.fault_limit.is_some_and(|limit| self.faults >= limit)
    }

    /// Hot reload for development. Call between ticks, never from inside a hook. The new
    /// source is compiled and checked for the required hooks first; on failure the old
    /// script keeps running and the error is returned. On success the AST is swapped,
    /// the script's `ScriptState` is kept and `on_reload(g, old_version)` runs if the new
    /// script defines it. A reload makes a running recording non-replayable (the script
    /// hash no longer matches), see [`Self::reloads`].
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
        self.sync_bomb_world_model();
        if result.is_ok() {
            tracing::info!(version = self.reloads, "gametype script reloaded");
        }
        result
    }

    /// Number of successful hot reloads; `0` means the script is the one the host was
    /// built with.
    pub fn reloads(&self) -> u32 {
        self.reloads
    }

    pub fn start_match(&mut self) -> Result<(), GameError> {
        let result = self.call("start_match", (Game,)).map(drop);
        self.core.sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        result
    }

    pub fn tick(&mut self) -> Result<(), GameError> {
        profiling::scope!("qf-game::GameHost::tick");
        let damage_dispatches = {
            let core = &mut self.core;
            let mut enemy_health: BTreeMap<u32, f32> = BTreeMap::new();
            for enemy in core.sim.map_mut().enemies() {
                if let Some(health) = core.sim.map_mut().enemy_health(enemy.id) {
                    enemy_health.insert(enemy.id, health);
                }
            }
            let world = core.world.clone();
            let models = core.models.clone();
            core.sim.tick(&*world, &*models).map_err(script_error)?;
            let mut damage_dispatches = Vec::new();
            for event in core.sim.drain_events() {
                match &event {
                    SimEvent::Damage(request) => {
                        damage_dispatches.push(DamageDispatch::Player(*request));
                    }
                    SimEvent::Weapon(WeaponEvent::EnemyDamage {
                        victim,
                        attacker,
                        amount,
                        ..
                    }) => {
                        let remaining = enemy_health
                            .entry(*victim)
                            .and_modify(|health| {
                                *health = (*health - *amount).max(0.0);
                            })
                            .or_insert(0.0);
                        damage_dispatches.push(DamageDispatch::Enemy {
                            enemy_id: *victim,
                            attacker: *attacker as i64,
                            amount: *amount,
                            remaining_health: *remaining,
                        });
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
        for dispatch in damage_dispatches {
            match dispatch {
                DamageDispatch::Player(request) => {
                    self.dispatch_player_damage(request)?;
                    self.flush_pending_dispatches()?;
                }
                DamageDispatch::Enemy {
                    enemy_id,
                    attacker,
                    amount,
                    remaining_health,
                } => {
                    self.enemy_damage_hook(enemy_id, attacker, amount, remaining_health)?;
                }
            }
        }
        let result = self.call("tick", (Game,)).map(drop);
        self.core.sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        result
    }

    pub fn take_events(&mut self) -> Vec<GameEvent> {
        std::mem::take(&mut self.core.events)
    }

    pub fn take_sim_events(&mut self) -> Vec<SimEvent> {
        std::mem::take(&mut self.core.sim_events)
    }

    pub fn movement_locked(&self) -> bool {
        self.core.sim.map().movement_locked()
    }

    pub fn now_ms(&self) -> u64 {
        self.core.now_ms()
    }

    /// FNV-1a hash of the canonical simulation state and the script's private state.
    /// `GameEvent`s are outputs, not state, and are not hashed.
    pub fn state_hash(&self) -> u64 {
        let core = &self.core;
        let mut hash = 0xcbf2_9ce4_8422_2325_u64;
        let mut feed = |bytes: &[u8]| {
            for byte in bytes {
                hash = (hash ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01b3);
            }
        };
        feed(&core.sim.state_hash().to_le_bytes());
        feed(format!("{:?}", self.state).as_bytes());
        hash
    }

    pub fn player(&self, id: usize) -> Player {
        self.core
            .sim
            .map()
            .get_player(id)
            .expect("no such player")
            .clone()
    }

    pub fn player_count(&self) -> usize {
        self.core.sim.map().player_count()
    }

    /// Gametype-defined HUD values for one player, computed and cached on first access
    /// after a tick or out-of-tick mutation (see the script's `hud` hook).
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

    /// Populates one player's lazy HUD cache and applies `f` without cloning cached
    /// values.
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
