//! Generic, map-agnostic host for Rhai gametype scripts.
//!
//! The script owns the rules (round lifecycle, objectives, scoring, HUD data). The host
//! only provides primitives: map entities, collision traces, player state with
//! health/armor, deterministic randomness, a fixed 125 Hz clock and an event queue.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::{Arc, Mutex};

use qf_content::assets::{AssetManager, AssetReference};
use qf_content::bsp::entities::Entity;
use qf_content::bsp::{Bsp, Model};
use qf_math::{Bounds, Vec3};
use qf_sim::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use qf_sim::combat::player::{DamageCause, DamageRequest, Player, Team};
use qf_sim::combat::weapons::WeaponId;
use qf_sim::entities::{Gametype, MapEntities, MoverPose, TriggerEvent, Victim};
use qf_sim::movement::player::NoclipPlayer;
use qf_sim::movement::pmove::PmTrace;
use qf_sim::movement::walk::{WalkCommand, WalkPlayer};
use qf_sim::sim::{Sim, SimEvent, SimView};
use qf_sim::value::Value;
use rhai::{AST, CallFnOptions, Dynamic, Engine, FuncArgs, Map, Scope};

use self::api::{export_entity, register_api};
use self::core::Core;
use self::event::value_from_dynamic;
use self::sandbox::{sandboxed_engine, script_error};
use self::world::ModelBounds;

pub const TICK_MS: u64 = 8;
const MAX_ENEMY_DAMAGE_DISPATCHES: usize = 4096;

mod api;
mod core;
mod event;
mod sandbox;
mod world;

pub use core::Game;
pub use event::{GameError, GameEvent};
pub use sandbox::MAX_HOOK_OPERATIONS;
pub use world::{GameModels, GameWorld, OwnedBspWorld};

enum DamageDispatch {
    Player(DamageRequest),
    Enemy {
        enemy_id: u32,
        attacker: i64,
        amount: f32,
        remaining_health: f32,
    },
}

/// A loaded gametype running against one map.
pub struct GameHost {
    game: Game,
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
        let game = Game(Arc::new(Mutex::new(Core {
            sim,
            models: brush,
            entities: entities
                .iter()
                .map(|e| Dynamic::from(export_entity(e, models)))
                .collect(),
            world,
            world_bounds: world_bounds.unwrap_or(Bounds {
                mins: Vec3::splat(-65536.0),
                maxs: Vec3::splat(65536.0),
            }),
            events: Vec::new(),
            sim_events: Vec::new(),
            pending_enemy_damage: Vec::new(),
        })));
        let mut host = Self {
            game,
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
        let g = host.game.clone();
        host.call("init", (g,)).map(drop)?;
        host.sync_bomb_world_model();
        Ok(host)
    }

    fn call(&mut self, name: &str, args: impl FuncArgs) -> Result<Dynamic, GameError> {
        profiling::scope!("qf-game::GameHost::call");
        let result = match self.call_raw(name, args) {
            Ok(result) => result,
            Err(error) => {
                self.game.core().pending_enemy_damage.clear();
                return Err(error);
            }
        };
        self.flush_pending_enemy_damage()?;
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
            let mut core = self.game.core();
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

    fn flush_pending_enemy_damage(&mut self) -> Result<(), GameError> {
        let mut dispatched = 0;
        let mut pending = std::mem::take(&mut self.game.core().pending_enemy_damage);
        while !pending.is_empty() {
            for (enemy_id, attacker, amount, remaining_health) in pending {
                dispatched += 1;
                if dispatched > MAX_ENEMY_DAMAGE_DISPATCHES {
                    self.game.core().pending_enemy_damage.clear();
                    return Err(script_error(
                        "enemy damage callbacks exceeded the per-call dispatch limit",
                    ));
                }
                if let Err(error) = self.call_raw(
                    "on_enemy_damage",
                    (
                        self.game.clone(),
                        enemy_id as i64,
                        attacker,
                        f64::from(amount),
                        f64::from(remaining_health),
                    ),
                ) {
                    self.game.core().pending_enemy_damage.clear();
                    return Err(error);
                }
                self.sync_bomb_world_model();
            }
            pending = std::mem::take(&mut self.game.core().pending_enemy_damage);
        }
        Ok(())
    }

    fn sync_bomb_world_model(&mut self) {
        let has_bomb = match self.state.read_lock::<Map>() {
            Some(state) => state.contains_key("bomb"),
            None => false,
        };
        if !has_bomb {
            return;
        }
        let spec = (|| {
            let state = self.state.read_lock::<Map>()?;
            let bomb = state.get("bomb")?.read_lock::<Map>()?;
            let bomb_state = bomb.get("state")?.clone().into_string().ok()?;
            let origin = bomb
                .get("origin")?
                .clone()
                .into_array()
                .ok()
                .and_then(|origin| api::to_vec3(&origin).ok())?;
            let model = match bomb_state.as_str() {
                "dropping" | "dropped" | "planting" | "planted" | "defused" => {
                    qf_content::assets::paths::models::BOMB
                }
                "armed" => qf_content::assets::paths::models::BOMB_ACTIVE,
                _ => return None,
            };
            Some((
                origin,
                0.0,
                vec![qf_content::assets::EntityModelReference {
                    model: model.to_owned(),
                    attach_to_tag: None,
                    animated: false,
                }],
            ))
        })();
        self.game.core().sim.set_dynamic_model(0, spec);
    }

    /// Number of hook invocations that errored or overran their budget. A hook fault
    /// aborts only that invocation; earlier writes stand and a `script_fault` event is
    /// queued. What to do after repeated faults (disable the gametype on a server) is
    /// the caller's policy.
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
        let result = self
            .call("on_reload", (self.game.clone(), old_version))
            .map(drop);
        self.game.core().sim.map_mut().clear_hud();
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
        let result = self.call("start_match", (self.game.clone(),)).map(drop);
        self.game.core().sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        result
    }

    /// Advances the simulation by one fixed 8 ms tick.
    pub fn tick(&mut self) -> Result<(), GameError> {
        profiling::scope!("qf-game::GameHost::tick");
        let damage_dispatches = {
            let mut core = self.game.core();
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
                    SimEvent::Weapon(WeaponEvent::Damage {
                        victim,
                        attacker,
                        amount,
                        ..
                    }) => {
                        damage_dispatches.push(DamageDispatch::Player(DamageRequest {
                            victim: *victim,
                            attacker: Some(*attacker),
                            amount: *amount,
                            cause: DamageCause::Weapon,
                        }));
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
                    SimEvent::Trigger(TriggerEvent::Hurt { damage, kill, .. }) => {
                        if !core
                            .sim
                            .map_mut()
                            .get_player(0)
                            .is_some_and(|player| player.team.is_spectator())
                        {
                            let amount = if *kill {
                                core.sim
                                    .map_mut()
                                    .get_player(0)
                                    .map_or(1.0, |player| player.health + player.armor + 1.0)
                            } else {
                                *damage as f32
                            };
                            damage_dispatches.push(DamageDispatch::Player(DamageRequest {
                                victim: 0,
                                attacker: None,
                                amount,
                                cause: DamageCause::Trigger,
                            }));
                        }
                    }
                    SimEvent::Trigger(TriggerEvent::Crush { damage, .. }) => {
                        if !core
                            .sim
                            .map_mut()
                            .get_player(0)
                            .is_some_and(|player| player.team.is_spectator())
                        {
                            damage_dispatches.push(DamageDispatch::Player(DamageRequest {
                                victim: 0,
                                attacker: None,
                                amount: *damage as f32,
                                cause: DamageCause::Crush,
                            }));
                        }
                    }
                    SimEvent::Trigger(TriggerEvent::Kill { .. }) => {
                        if !core
                            .sim
                            .map_mut()
                            .get_player(0)
                            .is_some_and(|player| player.team.is_spectator())
                        {
                            damage_dispatches.push(DamageDispatch::Player(DamageRequest {
                                victim: 0,
                                attacker: None,
                                amount: core
                                    .sim
                                    .map_mut()
                                    .get_player(0)
                                    .map_or(1.0, |player| player.health + player.armor + 1.0),
                                cause: DamageCause::World,
                            }));
                        }
                    }
                    SimEvent::Trigger(TriggerEvent::Telefrag { victim, .. }) => {
                        let victim = match victim {
                            Victim::Player => 0,
                            Victim::Occupant(id) => usize::try_from(*id).unwrap_or(0),
                        };
                        if !core
                            .sim
                            .map_mut()
                            .get_player(victim)
                            .is_some_and(|player| player.team.is_spectator())
                        {
                            damage_dispatches.push(DamageDispatch::Player(DamageRequest {
                                victim,
                                attacker: None,
                                amount: core
                                    .sim
                                    .map_mut()
                                    .get_player(victim)
                                    .map_or(1.0, |player| player.health + player.armor + 1.0),
                                cause: DamageCause::Telefrag,
                            }));
                        }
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
                    self.damage(request.victim, request.attacker, request.amount)?;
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
        let result = self.call("tick", (self.game.clone(),)).map(drop);
        self.game.core().sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        result
    }

    pub fn add_player(&mut self, team: Team) -> Result<usize, GameError> {
        let id = {
            let mut core = self.game.core();
            let id = core.sim.map_mut().add_roster_player(team);
            core.sim.add_player(
                u8::try_from(id).expect("maximum player slot count exceeded"),
                WalkPlayer::from_noclip(&NoclipPlayer {
                    position: Vec3::ZERO,
                    view_angles: qf_math::ViewAngles::ZERO,
                }),
            );

            let slot = u8::try_from(id).expect("maximum player slot count exceeded");
            core.sim.set_noclip(slot, team.is_spectator());
            core.sim.set_alive(slot, false);
            id
        };
        let result = self
            .call("on_player_joined", (self.game.clone(), id as i64))
            .map(drop);
        self.game.core().sim.map_mut().clear_hud();
        result?;
        Ok(id)
    }

    pub fn change_team(&mut self, id: usize, team: Team) -> Result<(), GameError> {
        let result = self
            .call(
                "on_team_change",
                (self.game.clone(), id as i64, team.index() as i64),
            )
            .map(drop);
        self.game.core().sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        result
    }

    /// Runs a player command such as `drop` or `primary rl eb`; returns whether the
    /// script handled it.
    pub fn command(&mut self, id: usize, name: &str, args: &str) -> Result<bool, GameError> {
        let result = self.call(
            "on_command",
            (
                self.game.clone(),
                id as i64,
                name.to_owned(),
                args.to_owned(),
            ),
        );
        self.game.core().sim.map_mut().clear_hud();
        self.sync_bomb_world_model();
        let handled = result?.as_bool().unwrap_or(false);
        Ok(handled)
    }

    /// Damage from another player (or the world when `attacker` is `None`).
    pub fn damage(
        &mut self,
        victim: usize,
        attacker: Option<usize>,
        amount: f32,
    ) -> Result<(), GameError> {
        let attacker = attacker.map_or(-1, |a| a as i64);
        let result = self
            .call(
                "on_damage",
                (
                    self.game.clone(),
                    victim as i64,
                    attacker,
                    f64::from(amount),
                ),
            )
            .map(drop);
        self.sync_bomb_world_model();
        result
    }

    fn enemy_damage_hook(
        &mut self,
        enemy_id: u32,
        attacker: i64,
        amount: f32,
        remaining_health: f32,
    ) -> Result<(), GameError> {
        let result = self
            .call(
                "on_enemy_damage",
                (
                    self.game.clone(),
                    enemy_id as i64,
                    attacker,
                    f64::from(amount),
                    f64::from(remaining_health),
                ),
            )
            .map(drop);
        self.sync_bomb_world_model();
        result
    }

    /// Spawns or replaces an enemy with the default Viciious model and skin.
    pub fn set_enemy_at(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw: f32,
        health: f32,
    ) -> Result<(), GameError> {
        if !origin.to_array().iter().copied().all(f32::is_finite) {
            return Err(script_error("enemy origin must be finite"));
        }
        if !yaw.is_finite() {
            return Err(script_error("enemy yaw must be finite"));
        }
        if !health.is_finite() || health <= 0.0 {
            return Err(script_error("enemy health must be finite and positive"));
        }
        if !self
            .game
            .core()
            .sim
            .map_mut()
            .set_enemy_at(id, origin, yaw, health)
        {
            return Err(script_error("invalid static enemy specification"));
        }
        Ok(())
    }

    /// Script-facing spawn or replace for Rust callers and tests.
    pub fn set_enemy(
        &mut self,
        id: u32,
        origin: Vec3,
        yaw: f32,
        health: f32,
        model: String,
        skin: Option<String>,
    ) -> Result<(), GameError> {
        if !origin.to_array().iter().copied().all(f32::is_finite) {
            return Err(script_error("enemy origin must be finite"));
        }
        if !yaw.is_finite() {
            return Err(script_error("enemy yaw must be finite"));
        }
        if !health.is_finite() || health <= 0.0 {
            return Err(script_error("enemy health must be finite and positive"));
        }
        if model.trim().is_empty() {
            return Err(script_error("enemy model path must not be empty"));
        }
        let skin = skin.filter(|skin| !skin.trim().is_empty());
        if !self.game.core().sim.map_mut().set_enemy_with_model(
            id,
            origin,
            yaw,
            health,
            qf_content::assets::EntityModelReference {
                model,
                attach_to_tag: None,
                animated: false,
            },
            skin,
        ) {
            return Err(script_error("invalid static enemy specification"));
        }
        Ok(())
    }

    pub fn clear_enemy(&mut self, id: u32) -> Result<(), GameError> {
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        self.game.core().sim.map_mut().clear_enemy(id);
        Ok(())
    }

    pub fn set_enemy_visible(&mut self, id: u32, visible: bool) -> Result<(), GameError> {
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        self.game
            .core()
            .sim
            .map_mut()
            .set_enemy_visible(id, visible);
        Ok(())
    }

    pub fn enemy_health(&self, id: u32) -> Option<f32> {
        self.game.core().sim.map_mut().enemy_health(id)
    }

    pub fn enemy_alive(&self, id: u32) -> bool {
        self.game.core().sim.map_mut().enemy_alive(id)
    }

    pub fn enemies(&self) -> Vec<qf_sim::entities::EnemyView> {
        self.game.core().sim.map_mut().enemies()
    }

    pub fn enemy_views(&self) -> Vec<qf_sim::entities::EnemyView> {
        self.enemies()
    }

    fn enemy_exists(&self, id: u32) -> bool {
        self.enemies().iter().any(|enemy| enemy.id == id)
    }

    /// Applies script-originated damage once in the simulation, then invokes
    /// `on_enemy_damage(g, id, -1, amount, remaining_health)` if it is defined.
    pub fn apply_enemy_damage(&mut self, id: u32, amount: f32) -> Result<bool, GameError> {
        if !amount.is_finite() || amount <= 0.0 {
            return Err(script_error("enemy damage must be finite and positive"));
        }
        if !self.enemy_exists(id) {
            return Err(script_error(format!("no such enemy {id}")));
        }
        if !self.enemy_alive(id) {
            return Ok(false);
        }
        let remaining = match self
            .game
            .core()
            .sim
            .map_mut()
            .apply_enemy_damage(id, amount)
        {
            Some(remaining) => remaining,
            None => return Ok(false),
        };
        self.enemy_damage_hook(id, -1, amount, remaining)?;
        Ok(true)
    }

    /// Routes the damage of the simulation's weapon events through the script's
    /// player `on_damage` or enemy `on_enemy_damage` rule; other event kinds are
    /// for rendering and audio.
    pub fn apply_weapon_events(&mut self, events: &[WeaponEvent]) -> Result<(), GameError> {
        let mut enemy_health: BTreeMap<u32, f32> = BTreeMap::new();
        {
            let mut core = self.game.core();
            for enemy in core.sim.map_mut().enemies() {
                if let Some(health) = core.sim.map_mut().enemy_health(enemy.id) {
                    enemy_health.insert(enemy.id, health);
                }
            }
        }
        for event in events {
            match event {
                WeaponEvent::Damage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => {
                    self.damage(*victim, Some(*attacker), *amount)?;
                }
                WeaponEvent::EnemyDamage {
                    victim,
                    attacker,
                    amount,
                    ..
                } => {
                    let remaining = enemy_health
                        .entry(*victim)
                        .and_modify(|health| {
                            *health = (*health - *amount).max(0.0);
                        })
                        .or_insert(0.0);
                    self.enemy_damage_hook(*victim, *attacker as i64, *amount, *remaining)?;
                }
                _ => {}
            }
        }
        Ok(())
    }

    pub fn set_player_motion(
        &mut self,
        id: usize,
        origin: Vec3,
        velocity: Vec3,
        yaw: f32,
        pitch: f32,
    ) {
        let mut core = self.game.core();
        assert!(
            core.sim.map_mut().get_player(id).is_some(),
            "no such player"
        );
        if let Ok(slot) = u8::try_from(id) {
            core.sim
                .map_mut()
                .set_player_motion(slot, origin, velocity, yaw, pitch);
        }
    }

    pub fn push_input(&mut self, id: usize, command: WalkCommand) {
        if let Ok(slot) = u8::try_from(id) {
            self.game.core().sim.push_input(slot, command);
        }
    }

    pub fn push_weapon_input(&mut self, id: usize, input: PlayerInput) {
        if let Ok(slot) = u8::try_from(id) {
            self.game.core().sim.push_weapon_input(slot, input);
        }
    }

    pub fn set_alive(&mut self, id: usize, alive: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.game.core().sim.set_alive(slot, alive);
        }
    }

    pub fn set_noclip(&mut self, id: usize, noclip: bool) {
        if let Ok(slot) = u8::try_from(id) {
            self.game.core().sim.set_noclip(slot, noclip);
        }
    }

    pub fn noclip(&self, id: usize) -> bool {
        if let Ok(slot) = u8::try_from(id) {
            let mut core = self.game.core();
            core.sim.noclip(slot)
        } else {
            false
        }
    }

    pub fn last_outcome(&self, id: usize) -> Option<qf_sim::movement::walk::TickOutcome> {
        let slot = u8::try_from(id).ok()?;
        let mut core = self.game.core();
        core.sim.map_mut().last_outcome(slot).cloned()
    }

    pub fn walk(&self, id: usize) -> Option<WalkPlayer> {
        let slot = u8::try_from(id).ok()?;
        let mut core = self.game.core();
        core.sim.map_mut().player(slot).cloned()
    }

    pub fn select_weapon(&mut self, id: usize, name: &str) -> Result<bool, GameError> {
        let weapon = WeaponId::from_name(name)
            .ok_or_else(|| script_error(format!("no such weapon {name}")))?;
        let mut core = self.game.core();
        Ok(core
            .sim
            .map_mut()
            .with_player_mut(id, |player| player.inventory.request_select(weapon))
            .unwrap_or(false))
    }
    pub fn inventory(&self, id: usize) -> Option<qf_sim::combat::inventory::Inventory> {
        let slot = u8::try_from(id).ok()?;
        let mut core = self.game.core();
        core.sim.inventory(slot).cloned()
    }

    pub fn projectiles(&self) -> Vec<Projectile> {
        let mut core = self.game.core();
        core.sim.view().projectiles
    }

    pub fn movers(&self) -> Vec<MoverPose> {
        self.game.core().sim.map().mover_poses()
    }

    pub fn set_asset_manager(&mut self, assets: Arc<AssetManager>) {
        self.game.core().sim.set_asset_manager(assets);
    }

    pub fn asset_manager(&self) -> Option<Arc<AssetManager>> {
        self.game.core().sim.asset_manager()
    }

    pub fn static_asset_references(&self) -> Option<Arc<[AssetReference]>> {
        self.game.core().sim.static_asset_references()
    }

    pub fn entity_asset_requirements(&self) -> Vec<qf_sim::entities::EntityAssetRequirements> {
        self.game.core().sim.entity_asset_requirements()
    }

    pub fn entity_visibility(&self) -> Vec<(usize, bool)> {
        self.game.core().sim.entity_visibility()
    }

    pub fn dynamic_models(&self) -> Vec<qf_sim::entities::DynamicModelView> {
        self.game.core().sim.dynamic_models()
    }

    pub fn speaker_sounds(&self) -> Vec<String> {
        self.game.core().sim.speaker_sounds()
    }

    pub fn initial_speaker_events(&self) -> Vec<qf_sim::sound::SoundEvent> {
        self.game.core().sim.initial_speaker_events()
    }

    pub fn speaker_warnings(&self) -> Vec<qf_sim::sound::SpeakerWarning> {
        self.game.core().sim.speaker_warnings().to_vec()
    }

    pub fn mover_sound_specs(&self) -> Vec<qf_sim::sound::MoverSound> {
        self.game.core().sim.mover_sound_specs()
    }

    pub fn trace_solid(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        self.game.core().trace(start, mins, maxs, end)
    }

    pub fn view(&mut self) -> SimView {
        self.game.core().sim.view()
    }

    pub fn edit_walk(&mut self, id: usize, edit: impl FnOnce(&mut WalkPlayer) -> bool) {
        let Ok(slot) = u8::try_from(id) else {
            return;
        };
        let mut core = self.game.core();
        if let Some(mut walk) = core.sim.map_mut().player(slot).cloned()
            && edit(&mut walk)
        {
            core.sim.add_player(slot, walk);
        }
    }

    pub fn take_events(&mut self) -> Vec<GameEvent> {
        std::mem::take(&mut self.game.core().events)
    }

    pub fn take_sim_events(&mut self) -> Vec<SimEvent> {
        std::mem::take(&mut self.game.core().sim_events)
    }

    pub fn movement_locked(&self) -> bool {
        self.game.core().sim.map_mut().movement_locked()
    }

    pub fn now_ms(&self) -> u64 {
        self.game.core().now_ms()
    }

    /// FNV-1a hash of the canonical simulation state and the script's private state.
    /// `GameEvent`s are outputs, not state, and are not hashed.
    pub fn state_hash(&self) -> u64 {
        let core = self.game.core();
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
        self.game
            .core()
            .sim
            .map_mut()
            .get_player(id)
            .expect("no such player")
            .clone()
    }

    pub fn player_count(&self) -> usize {
        self.game.core().sim.map_mut().player_count()
    }

    /// Gametype-defined HUD values for one player, computed and cached on first access
    /// after a tick or out-of-tick mutation (see the script's `hud` hook).
    pub fn hud(&mut self, id: usize) -> Result<BTreeMap<String, Value>, GameError> {
        if let Some(values) = self.game.core().sim.map_mut().hud(id) {
            return Ok(values.clone());
        }
        if !self.hooks.contains("hud") {
            self.game
                .core()
                .sim
                .map_mut()
                .publish_hud(id, BTreeMap::new());
            return Ok(BTreeMap::new());
        }
        let values = self.compute_hud(id)?;
        self.game
            .core()
            .sim
            .map_mut()
            .publish_hud(id, values.clone());
        Ok(values)
    }

    /// Populates one player's lazy HUD cache and applies `f` without cloning cached
    /// values.
    pub fn with_hud<R>(
        &mut self,
        id: usize,
        f: impl FnOnce(&BTreeMap<String, Value>) -> R,
    ) -> Result<R, GameError> {
        if self.game.core().sim.map_mut().hud(id).is_none() {
            let values = if self.hooks.contains("hud") {
                self.compute_hud(id)?
            } else {
                BTreeMap::new()
            };
            self.game.core().sim.map_mut().publish_hud(id, values);
        }
        let mut core = self.game.core();
        let map = core.sim.map_mut();
        Ok(f(map.hud(id).expect("HUD cache was populated")))
    }
    fn compute_hud(&mut self, id: usize) -> Result<BTreeMap<String, Value>, GameError> {
        let result = self.call("hud", (self.game.clone(), id as i64))?;
        let map = result.try_cast::<Map>().unwrap_or_default();
        Ok(map
            .iter()
            .filter_map(|(key, value)| Some((key.to_string(), value_from_dynamic(value)?)))
            .collect())
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use qf_math::Vec3;
    use qf_sim::movement::pmove::{PmTrace, PmoveWorld};
    use qf_sim::value::Value;

    use super::GameHost;

    struct EmptyWorld;

    impl PmoveWorld for EmptyWorld {
        fn trace(&self, _start: Vec3, _mins: Vec3, _maxs: Vec3, end: Vec3, _mask: u32) -> PmTrace {
            PmTrace::miss(end)
        }

        fn point_contents(&self, _point: Vec3) -> u32 {
            0
        }
    }

    #[test]
    fn hud_is_lazy_and_cached_until_game_state_changes() {
        let script = r#"
            fn init(g) {
                this.ticks = 0;
                this.commands = 0;
                this.hud_calls = 0;
            }
            fn tick(g) { this.ticks += 1; }
            fn on_command(g, id, name, args) {
                this.commands += 1;
                true
            }
            fn hud(g, id) {
                this.hud_calls += 1;
                #{ calls: this.hud_calls, ticks: this.ticks, commands: this.commands }
            }
        "#;
        let mut host = GameHost::new(script, Arc::new(EmptyWorld), &[], &[], None, 1).unwrap();
        for _ in 0..5 {
            host.tick().unwrap();
        }

        let snapshot = |host: &mut GameHost| {
            host.with_hud(0, |values| {
                (
                    values.get("calls").cloned(),
                    values.get("ticks").cloned(),
                    values.get("commands").cloned(),
                )
            })
            .unwrap()
        };
        let after_ticks = (
            Some(Value::Int(1)),
            Some(Value::Int(5)),
            Some(Value::Int(0)),
        );
        assert_eq!(snapshot(&mut host), after_ticks);
        assert_eq!(snapshot(&mut host), after_ticks);

        host.tick().unwrap();
        assert_eq!(
            snapshot(&mut host),
            (
                Some(Value::Int(2)),
                Some(Value::Int(6)),
                Some(Value::Int(0))
            )
        );

        assert!(host.command(0, "bump", "").unwrap());
        assert_eq!(
            snapshot(&mut host),
            (
                Some(Value::Int(3)),
                Some(Value::Int(6)),
                Some(Value::Int(1))
            )
        );
    }
}
