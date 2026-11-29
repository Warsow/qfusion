//! Generic, map-agnostic host for Rhai gametype scripts.
//!
//! The script owns the rules (round lifecycle, objectives, scoring, HUD data). The host
//! only provides primitives: map entities, collision traces, player state with
//! health/armor, deterministic randomness, a fixed 125 Hz clock and an event queue.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::{Arc, Mutex};

use qf_content::bsp::entities::Entity;
use qf_content::bsp::{Bsp, Model};
use qf_math::{Bounds, Vec3};
use qf_sim::combat::firing::{PlayerInput, Projectile, WeaponEvent};
use qf_sim::combat::player::{DamageCause, DamageRequest, Player, Team};
use qf_sim::entities::{Gametype, MapEntities, MoverPose, TriggerEvent, Victim};
use qf_sim::movement::player::NoclipPlayer;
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

mod api;
mod core;
mod event;
mod sandbox;
mod world;

pub use core::Game;
pub use event::{GameError, GameEvent};
pub use sandbox::MAX_HOOK_OPERATIONS;
pub use world::{GameModels, GameWorld, OwnedBspWorld};

/// A loaded gametype running against one map.
pub struct GameHost {
    game: Game,
    engine: Engine,
    ast: AST,
    hooks: BTreeSet<String>,
    state: Dynamic,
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
        let bounds = bsp.models.first().map(|m| Bounds {
            mins: Vec3::from_array(m.mins),
            maxs: Vec3::from_array(m.maxs),
        });
        let entities = bsp.parsed_entities.clone();
        let models = bsp.models.clone();
        Self::with_models(
            script,
            Arc::new(OwnedBspWorld(bsp.clone())),
            bsp,
            &entities,
            &models,
            bounds,
            seed,
        )
    }

    pub fn new(
        script: &str,
        world: Arc<dyn GameWorld>,
        entities: &[Entity],
        models: &[Model],
        world_bounds: Option<Bounds>,
        seed: u64,
    ) -> Result<Self, GameError> {
        let brush = Arc::new(ModelBounds(
            models
                .iter()
                .map(|m| (Vec3::from_array(m.mins), Vec3::from_array(m.maxs)))
                .collect(),
        ));
        Self::with_models(script, world, brush, entities, models, world_bounds, seed)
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
        let mut engine = sandboxed_engine();
        register_api(&mut engine);
        let ast = engine.compile(script).map_err(script_error)?;
        let hooks = ast.iter_functions().map(|f| f.name.to_string()).collect();
        let mut sim = Sim::new(
            MapEntities::spawn_for_gametype(entities, &*brush, &Gametype::bomb()),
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
        })));
        let mut host = Self {
            game,
            engine,
            ast,
            hooks,
            state: Dynamic::from(Map::new()),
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
        Ok(host)
    }

    fn call(&mut self, name: &str, args: impl FuncArgs) -> Result<Dynamic, GameError> {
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
        let result = self.engine.call_fn_with_options::<Dynamic>(
            options,
            &mut Scope::new(),
            &self.ast,
            name,
            args,
        );
        result.map_err(|error| {
            self.faults += 1;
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
        })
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
        self.call("on_reload", (self.game.clone(), old_version))
            .map(drop)
    }

    /// Number of successful hot reloads; `0` means the script is the one the host was
    /// built with.
    pub fn reloads(&self) -> u32 {
        self.reloads
    }

    pub fn start_match(&mut self) -> Result<(), GameError> {
        self.call("start_match", (self.game.clone(),)).map(drop)
    }

    /// Advances the simulation by one fixed 8 ms tick.
    pub fn tick(&mut self) -> Result<(), GameError> {
        let damage_requests = {
            let mut core = self.game.core();
            let world = core.world.clone();
            let models = core.models.clone();
            core.sim.tick(&*world, &*models).map_err(script_error)?;
            let mut damage_requests = Vec::new();
            for event in core.sim.drain_events() {
                match &event {
                    SimEvent::Weapon(WeaponEvent::Damage {
                        victim,
                        attacker,
                        amount,
                        ..
                    }) => damage_requests.push(DamageRequest {
                        victim: *victim,
                        attacker: Some(*attacker),
                        amount: *amount,
                        cause: DamageCause::Weapon,
                    }),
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
                        let amount = if *kill {
                            core.roster()
                                .get(0)
                                .map_or(1.0, |player| player.health + player.armor + 1.0)
                        } else {
                            *damage as f32
                        };
                        damage_requests.push(DamageRequest {
                            victim: 0,
                            attacker: None,
                            amount,
                            cause: DamageCause::Trigger,
                        });
                    }
                    SimEvent::Trigger(TriggerEvent::Crush { damage, .. }) => {
                        damage_requests.push(DamageRequest {
                            victim: 0,
                            attacker: None,
                            amount: *damage as f32,
                            cause: DamageCause::Crush,
                        });
                    }
                    SimEvent::Trigger(TriggerEvent::Kill { .. }) => {
                        damage_requests.push(DamageRequest {
                            victim: 0,
                            attacker: None,
                            amount: core
                                .roster()
                                .get(0)
                                .map_or(1.0, |player| player.health + player.armor + 1.0),
                            cause: DamageCause::World,
                        });
                    }
                    SimEvent::Trigger(TriggerEvent::Telefrag { victim, .. }) => {
                        let victim = match victim {
                            Victim::Player => 0,
                            Victim::Occupant(id) => usize::try_from(*id).unwrap_or(0),
                        };
                        damage_requests.push(DamageRequest {
                            victim,
                            attacker: None,
                            amount: core
                                .roster()
                                .get(victim)
                                .map_or(1.0, |player| player.health + player.armor + 1.0),
                            cause: DamageCause::Telefrag,
                        });
                    }
                    _ => {}
                }
                core.sim_events.push(event);
            }
            damage_requests
        };
        for request in damage_requests {
            self.damage(request.victim, request.attacker, request.amount)?;
        }
        self.call("tick", (self.game.clone(),)).map(drop)?;
        self.publish_hud()
    }

    /// Recomputes every player's HUD values once per tick; readers get the published
    /// copy so rendering never runs script code.
    fn publish_hud(&mut self) -> Result<(), GameError> {
        if !self.hooks.contains("hud") {
            return Ok(());
        }
        for id in 0..self.player_count() {
            let values = self.compute_hud(id)?;
            self.game.core().roster().publish_hud(id, values);
        }
        Ok(())
    }

    pub fn add_player(&mut self, team: Team) -> Result<usize, GameError> {
        let id = {
            let mut core = self.game.core();
            let id = core.roster().add(team);
            core.sim.add_player(
                u8::try_from(id).expect("maximum player slot count exceeded"),
                WalkPlayer::from_noclip(&NoclipPlayer {
                    position: Vec3::ZERO,
                    view_angles: qf_math::ViewAngles::ZERO,
                }),
            );
            id
        };
        self.call("on_player_joined", (self.game.clone(), id as i64))
            .map(drop)?;
        Ok(id)
    }

    pub fn change_team(&mut self, id: usize, team: Team) -> Result<(), GameError> {
        self.call(
            "on_team_change",
            (self.game.clone(), id as i64, team.index() as i64),
        )
        .map(drop)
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
        )?;
        Ok(result.as_bool().unwrap_or(false))
    }

    /// Damage from another player (or the world when `attacker` is `None`).
    pub fn damage(
        &mut self,
        victim: usize,
        attacker: Option<usize>,
        amount: f32,
    ) -> Result<(), GameError> {
        let attacker = attacker.map_or(-1, |a| a as i64);
        self.call(
            "on_damage",
            (
                self.game.clone(),
                victim as i64,
                attacker,
                f64::from(amount),
            ),
        )
        .map(drop)
    }

    /// Routes the damage of the simulation's weapon events through the script's
    /// `on_damage` rule; other event kinds are for rendering and audio.
    pub fn apply_weapon_events(&mut self, events: &[WeaponEvent]) -> Result<(), GameError> {
        for event in events {
            if let WeaponEvent::Damage {
                victim,
                attacker,
                amount,
                ..
            } = event
            {
                self.damage(*victim, Some(*attacker), *amount)?;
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
        let player = core.roster().get_mut(id).expect("no such player");
        if player.alive {
            player.origin = origin;
            player.velocity = velocity;
        }
        player.yaw = yaw;
        player.pitch = pitch;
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

    pub fn walk(&self, id: usize) -> Option<WalkPlayer> {
        let slot = u8::try_from(id).ok()?;
        let mut core = self.game.core();
        core.sim.map_mut().player(slot).cloned()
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
        self.game.core().roster().movement_locked()
    }

    pub fn now_ms(&self) -> u64 {
        self.game.core().now_ms()
    }

    /// FNV-1a hash of all simulated game state: clock, RNG, every player, the movement
    /// lock, the map entity world and the script's private state, in a canonical order
    /// (slot order; `Map` keys sort). Equal hashes mean equal games; replay checkpoints
    /// compare it. `GameEvent`s are outputs, not state, and are not hashed.
    pub fn state_hash(&self) -> u64 {
        let mut core = self.game.core();
        let mut hash = 0xcbf2_9ce4_8422_2325_u64;
        let mut feed = |bytes: &[u8]| {
            for byte in bytes {
                hash = (hash ^ u64::from(*byte)).wrapping_mul(0x0000_0100_0000_01b3);
            }
        };
        feed(&core.now_ms().to_le_bytes());
        feed(&[u8::from(core.roster().movement_locked())]);
        feed(&core.sim.state_hash().to_le_bytes());
        for slot in 0..core.roster().len() {
            if let Some(player) = core.roster().get(slot) {
                feed(format!("{player:?}").as_bytes());
            }
        }
        feed(format!("{:?}", self.state).as_bytes());
        hash
    }

    pub fn player(&self, id: usize) -> Player {
        self.game
            .core()
            .roster()
            .get(id)
            .expect("no such player")
            .clone()
    }

    pub fn player_count(&self) -> usize {
        self.game.core().roster().len()
    }

    /// Gametype-defined HUD values for one player as published at the end of the last
    /// tick (see the script's `hud` hook). Computed on demand before the first tick.
    pub fn hud(&mut self, id: usize) -> Result<BTreeMap<String, Value>, GameError> {
        if let Some(values) = self.game.core().roster().hud(id) {
            return Ok(values.clone());
        }
        self.compute_hud(id)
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
