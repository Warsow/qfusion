//! Generic, map-agnostic host for Rhai gametype scripts.
//!
//! The script owns the rules (round lifecycle, objectives, scoring, HUD data). The host
//! only provides primitives: map entities, collision traces, player state with
//! health/armor, deterministic randomness, a fixed 125 Hz clock and an event queue.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::{Arc, Mutex, MutexGuard};

use qf_math::{Bounds, Vec3};
use rhai::{
    AST, CallFnOptions, Dynamic, Engine, EvalAltResult, FuncArgs, ImmutableString, Map, Scope,
};

use crate::content::bsp::entities::Entity;
use crate::content::bsp::{Bsp, Model};

use crate::simulation::bsp_world::BspWorld;
use crate::simulation::entities::{
    BrushModels, Gametype, MapEntities, MoverPose, MoverWorld, TriggerEvent, Victim,
};
use crate::simulation::player::NoclipPlayer;
use crate::simulation::pmove::{PmTrace, PmoveWorld};
use crate::simulation::sim::{Sim, SimEvent, SimView};
use crate::simulation::walk::{WalkCommand, WalkPlayer};

use super::combat::{DamageCause, DamageRequest, Player, Team};
use super::firing::{PlayerInput, Projectile, WeaponEvent};
use super::roster::Roster;
use super::weapons::WeaponId;

pub const TICK_MS: u64 = 8;
type ScriptResult<T> = Result<T, Box<EvalAltResult>>;

pub trait GameWorld: PmoveWorld + Send + Sync {}
impl<T: PmoveWorld + Send + Sync> GameWorld for T {}

/// Brush-model queries shared with the engine's entity world.
pub trait GameModels: BrushModels + Send + Sync {}
impl<T: BrushModels + Send + Sync> GameModels for T {}

/// Inline models known only by their bounds (used when no parsed BSP is available).
struct ModelBounds(Vec<(Vec3, Vec3)>);

impl BrushModels for ModelBounds {
    fn model_bounds(&self, index: usize) -> Option<(Vec3, Vec3)> {
        self.0.get(index).copied()
    }

    fn box_touches_model(&self, index: usize, origin: Vec3, mins: Vec3, maxs: Vec3) -> bool {
        self.0.get(index).is_some_and(|(lo, hi)| {
            (0..3).all(|axis| {
                maxs[axis] > lo[axis] + origin[axis] && mins[axis] < hi[axis] + origin[axis]
            })
        })
    }
}

/// Owns a parsed BSP so scripts can trace without borrowing it.
pub struct OwnedBspWorld(pub Arc<Bsp>);

impl PmoveWorld for OwnedBspWorld {
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3, mask: u32) -> PmTrace {
        BspWorld::new(&self.0).trace(start, mins, maxs, end, mask)
    }

    fn point_contents(&self, point: Vec3) -> u32 {
        BspWorld::new(&self.0).point_contents(point)
    }
}

#[derive(Debug)]
pub enum GameError {
    Script(String),
}

impl fmt::Display for GameError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self::Script(message) = self;
        write!(f, "gametype script error: {message}")
    }
}

impl std::error::Error for GameError {}

#[derive(Clone, Debug, PartialEq)]
pub enum Value {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(String),
    Vec3(Vec3),
}

impl Value {
    fn from_dynamic(value: &Dynamic) -> Option<Self> {
        if let Ok(int) = value.as_int() {
            Some(Self::Int(int))
        } else if let Ok(float) = value.as_float() {
            Some(Self::Float(float))
        } else if let Ok(flag) = value.as_bool() {
            Some(Self::Bool(flag))
        } else if let Some(text) = value.clone().try_cast::<ImmutableString>() {
            Some(Self::Str(text.to_string()))
        } else {
            value
                .clone()
                .try_cast::<rhai::Array>()
                .and_then(|array| to_vec3(&array).ok())
                .map(Self::Vec3)
        }
    }
}

/// Something the script reported to the outside world (client, tests, server).
#[derive(Clone, Debug, PartialEq)]
pub struct GameEvent {
    pub kind: String,
    pub fields: BTreeMap<String, Value>,
}

impl GameEvent {
    pub fn int(&self, key: &str) -> Option<i64> {
        match self.fields.get(key)? {
            Value::Int(value) => Some(*value),
            _ => None,
        }
    }

    pub fn text(&self, key: &str) -> Option<&str> {
        match self.fields.get(key)? {
            Value::Str(value) => Some(value),
            _ => None,
        }
    }

    pub fn float(&self, key: &str) -> Option<f64> {
        match self.fields.get(key)? {
            Value::Float(value) => Some(*value),
            Value::Int(value) => Some(*value as f64),
            _ => None,
        }
    }

    pub fn vec3(&self, key: &str) -> Option<Vec3> {
        match self.fields.get(key)? {
            Value::Vec3(value) => Some(*value),
            _ => None,
        }
    }
}

struct Core {
    sim: Sim,
    models: Arc<dyn GameModels>,
    entities: rhai::Array,
    world: Arc<dyn GameWorld>,
    world_bounds: Bounds,
    events: Vec<GameEvent>,
    sim_events: Vec<SimEvent>,
}

impl Core {
    fn now_ms(&self) -> u64 {
        self.sim.map().tick() * TICK_MS
    }

    /// Static collision plus the map's brush movers at their current pose.
    fn trace(&self, start: Vec3, mins: Vec3, maxs: Vec3, end: Vec3) -> PmTrace {
        MoverWorld::new(&*self.world, &*self.models, self.sim.map().mover_poses()).trace(
            start,
            mins,
            maxs,
            end,
            crate::simulation::pmove::CONTENTS_SOLID,
        )
    }

    fn roster(&mut self) -> Roster<'_> {
        Roster::new(self.sim.map_mut().world_mut())
    }

    fn forward_map_events(&mut self) {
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
pub struct Game(Arc<Mutex<Core>>);

impl Game {
    fn core(&self) -> MutexGuard<'_, Core> {
        self.0.lock().expect("game state poisoned")
    }

    fn player_mut<R>(&self, id: i64, f: impl FnOnce(&mut Player) -> R) -> ScriptResult<R> {
        let mut core = self.core();
        let player = usize::try_from(id)
            .ok()
            .and_then(|id| core.roster().get_mut(id))
            .ok_or_else(|| format!("no such player {id}"))?;
        Ok(f(player))
    }
}

fn entity_index(index: i64) -> ScriptResult<usize> {
    usize::try_from(index).map_err(|_| format!("no such entity {index}").into())
}

fn number(value: &Dynamic) -> ScriptResult<f32> {
    value
        .as_float()
        .map(|f| f as f32)
        .or_else(|_| value.as_int().map(|i| i as f32))
        .map_err(|_| "expected a number".into())
}

fn to_vec3(array: &rhai::Array) -> ScriptResult<Vec3> {
    if array.len() != 3 {
        return Err("expected a 3-component vector".into());
    }
    Ok(Vec3::new(
        number(&array[0])?,
        number(&array[1])?,
        number(&array[2])?,
    ))
}

fn from_vec3(vector: Vec3) -> rhai::Array {
    vector
        .to_array()
        .iter()
        .map(|c| Dynamic::from_float(f64::from(*c)))
        .collect()
}

fn export_entity(entity: &Entity, models: &[Model]) -> Map {
    let mut map = Map::new();
    for (key, value) in &entity.properties {
        let parsed = match key.as_str() {
            "origin" | "angles" => Vec3::parse(value).map(|v| Dynamic::from(from_vec3(v))),
            _ => None,
        };
        map.insert(
            key.as_str().into(),
            parsed.unwrap_or_else(|| Dynamic::from(value.clone())),
        );
    }
    let model = entity
        .get("model")
        .and_then(|model| model.strip_prefix('*'))
        .and_then(|index| index.parse::<usize>().ok())
        .and_then(|index| models.get(index));
    if let Some(model) = model {
        let mut bounds = Map::new();
        bounds.insert(
            "mins".into(),
            Dynamic::from(from_vec3(Vec3::from_array(model.mins))),
        );
        bounds.insert(
            "maxs".into(),
            Dynamic::from(from_vec3(Vec3::from_array(model.maxs))),
        );
        map.insert("bounds".into(), Dynamic::from(bounds));
    }
    map
}

fn field_number(entity: &Map, key: &str, default: f64) -> f64 {
    entity
        .get(key)
        .and_then(|v| v.clone().into_string().ok())
        .and_then(|s| s.trim().parse::<f64>().ok())
        .filter(|v| v.is_finite())
        .unwrap_or(default)
}

/// The `target_explosion` / `func_explosive` entities named `target`, as blast
/// descriptions (`origin`, `radius`, `damage`, `delay` in ms) in map order. Defaults
/// follow the legacy `G_Spawn` rules: radius falls back to `dmg + 100`, damage is at least 1.
fn map_explosives(entities: &[Dynamic], target: &str) -> rhai::Array {
    let mut blasts = rhai::Array::new();
    for entity in entities {
        let Some(entity) = entity.read_lock::<Map>() else {
            continue;
        };
        let text = |key: &str| entity.get(key).and_then(|v| v.clone().into_string().ok());
        let (Some(name), Some(class)) = (text("targetname"), text("classname")) else {
            continue;
        };
        if name != target {
            continue;
        }
        let mut damage = field_number(&entity, "dmg", 0.0);
        let mut radius = field_number(&entity, "radius", 0.0);
        if radius <= 0.0 {
            radius = damage + 100.0;
        }
        let delay = field_number(&entity, "delay", 0.0);
        damage = damage.max(1.0);
        let origin = match class.to_ascii_lowercase().as_str() {
            "target_explosion" => entity
                .get("origin")
                .and_then(|v| v.clone().into_array().ok()),
            "func_explosive" => entity
                .get("bounds")
                .and_then(|v| v.clone().try_cast::<Map>())
                .and_then(|b| {
                    let mins = b.get("mins")?.clone().into_array().ok()?;
                    let maxs = b.get("maxs")?.clone().into_array().ok()?;
                    let centre = |i: usize| -> Option<Dynamic> {
                        let (lo, hi) =
                            (mins.get(i)?.as_float().ok()?, maxs.get(i)?.as_float().ok()?);
                        Some(Dynamic::from_float((lo + hi) * 0.5))
                    };
                    Some(vec![centre(0)?, centre(1)?, centre(2)?])
                }),
            _ => None,
        };
        let Some(origin) = origin else { continue };
        let mut blast = Map::new();
        blast.insert("origin".into(), Dynamic::from(origin));
        blast.insert("radius".into(), Dynamic::from_float(radius));
        blast.insert("damage".into(), Dynamic::from_float(damage));
        blast.insert(
            "delay".into(),
            Dynamic::from((delay * 1000.0).round() as i64),
        );
        blasts.push(Dynamic::from(blast));
    }
    blasts
}

fn register_api(engine: &mut Engine) {
    engine.register_fn("explosives", |g: &mut Game, target: &str| {
        map_explosives(&g.core().entities, target)
    });
    engine.register_type_with_name::<Game>("Game");
    engine.register_fn("now", |g: &mut Game| g.core().now_ms() as i64);
    engine.register_fn("rand", |g: &mut Game, count: i64| -> ScriptResult<i64> {
        if count <= 0 {
            return Err("rand needs a positive count".into());
        }
        Ok(g.core().sim.map_mut().script_rng_below(count as usize) as i64)
    });
    engine.register_fn("entities", |g: &mut Game| g.core().entities.clone());
    engine.register_fn(
        "trace",
        |g: &mut Game,
         start: rhai::Array,
         end: rhai::Array,
         mins: rhai::Array,
         maxs: rhai::Array|
         -> ScriptResult<Map> {
            let trace = g.core().trace(
                to_vec3(&start)?,
                to_vec3(&mins)?,
                to_vec3(&maxs)?,
                to_vec3(&end)?,
            );
            let mut map = Map::new();
            map.insert(
                "fraction".into(),
                Dynamic::from_float(f64::from(trace.fraction)),
            );
            map.insert("end".into(), Dynamic::from(from_vec3(trace.end_position)));
            map.insert(
                "normal".into(),
                Dynamic::from(from_vec3(trace.plane_normal)),
            );
            map.insert("start_solid".into(), Dynamic::from(trace.start_solid));
            Ok(map)
        },
    );
    engine.register_fn(
        "radius_damage",
        |g: &mut Game,
         origin: rhai::Array,
         radius: f64,
         damage: f64,
         falloff: bool|
         -> ScriptResult<rhai::Array> {
            let origin = to_vec3(&origin)?;
            let mut core = g.core();
            let mut hits = rhai::Array::new();
            for slot in 0..core.roster().len() {
                let Some(player) = core.roster().get(slot).filter(|p| p.alive) else {
                    continue;
                };
                let target = player.origin + Vec3::new(0.0, 0.0, 8.0);
                let dist = f64::from(origin.distance(target));
                if dist > radius
                    || core.trace(origin, Vec3::ZERO, Vec3::ZERO, target).fraction < 1.0
                {
                    continue;
                }
                let amount = if falloff {
                    (damage * (1.0 - dist / radius)).max(1.0)
                } else {
                    damage
                };
                let mut hit = Map::new();
                hit.insert("victim".into(), Dynamic::from(slot as i64));
                hit.insert("amount".into(), Dynamic::from_float(amount));
                hits.push(Dynamic::from(hit));
            }
            Ok(hits)
        },
    );
    engine.register_fn(
        "los",
        |g: &mut Game, from: rhai::Array, to: rhai::Array| -> ScriptResult<bool> {
            let trace = g
                .core()
                .trace(to_vec3(&from)?, Vec3::ZERO, Vec3::ZERO, to_vec3(&to)?);
            Ok(trace.fraction >= 1.0)
        },
    );
    engine.register_fn(
        "use_entity",
        |g: &mut Game, index: i64| -> ScriptResult<bool> {
            let mut core = g.core();
            let (index, now) = (entity_index(index)?, core.now_ms() as i64);
            let fired = core.sim.map_mut().activate(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn(
        "fire_targets",
        |g: &mut Game, index: i64| -> ScriptResult<bool> {
            let mut core = g.core();
            let (index, now) = (entity_index(index)?, core.now_ms() as i64);
            let fired = core.sim.map_mut().use_targets_of(index, now);
            core.forward_map_events();
            Ok(fired)
        },
    );
    engine.register_fn(
        "in_world",
        |g: &mut Game, point: rhai::Array| -> ScriptResult<bool> {
            Ok(g.core().world_bounds.contains(to_vec3(&point)?))
        },
    );
    engine.register_fn("player_count", |g: &mut Game| {
        g.core().roster().len() as i64
    });
    engine.register_fn("team", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.team.index() as i64)
    });
    engine.register_fn("alive", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.alive)
    });
    engine.register_fn("health", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| f64::from(p.health))
    });
    engine.register_fn("armor", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| f64::from(p.armor))
    });
    engine.register_fn("origin", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.origin))
    });
    engine.register_fn("velocity", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.velocity))
    });
    engine.register_fn("forward", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| from_vec3(p.forward()))
    });
    engine.register_fn(
        "set_team",
        |g: &mut Game, id: i64, team: i64| -> ScriptResult<()> {
            let team = Team::from_index(team).ok_or("team must be 0 or 1")?;
            g.player_mut(id, |p| p.team = team)
        },
    );
    engine.register_fn(
        "spawn_at",
        |g: &mut Game, id: i64, origin: rhai::Array, yaw: Dynamic| -> ScriptResult<()> {
            let origin = to_vec3(&origin)?;
            let yaw = number(&yaw)?;
            g.player_mut(id, |p| {
                p.alive = true;
                p.give_inventory();
                p.origin = origin;
                p.velocity = Vec3::ZERO;
                p.yaw = yaw;
                p.pitch = 0.0;
            })?;
            if let Ok(slot) = u8::try_from(id) {
                g.core()
                    .sim
                    .map_mut()
                    .set_player_motion(slot, origin, Vec3::ZERO, yaw, 0.0);
            }
            let mut fields = BTreeMap::new();
            fields.insert("player".into(), Value::Int(id));
            fields.insert("origin".into(), Value::Vec3(origin));
            fields.insert("yaw".into(), Value::Float(f64::from(yaw)));
            g.core().events.push(GameEvent {
                kind: "spawn".into(),
                fields,
            });
            Ok(())
        },
    );
    engine.register_fn("ghost", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| {
            p.alive = false;
            p.health = 0.0;
        })
    });
    engine.register_fn(
        "apply_damage",
        |g: &mut Game, id: i64, amount: Dynamic| -> ScriptResult<bool> {
            let amount = number(&amount)?;
            g.player_mut(id, |p| p.take_damage(amount))
        },
    );
    engine.register_fn(
        "set_health",
        |g: &mut Game, id: i64, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_mut(id, |p| p.health = value)
        },
    );
    engine.register_fn(
        "set_armor",
        |g: &mut Game, id: i64, value: Dynamic| -> ScriptResult<()> {
            let value = number(&value)?;
            g.player_mut(id, |p| p.armor = value)
        },
    );
    engine.register_fn("stat", |g: &mut Game, id: i64, name: &str| {
        g.player_mut(id, |p| p.stats.get(name).copied().unwrap_or(0))
    });
    engine.register_fn(
        "set_stat",
        |g: &mut Game, id: i64, name: &str, value: i64| {
            g.player_mut(id, |p| {
                p.stats.insert(name.to_owned(), value);
            })
        },
    );
    engine.register_fn("clear_weapons", |g: &mut Game, id: i64| {
        g.player_mut(id, |p| p.inventory.clear())
    });
    engine.register_fn(
        "give_weapon",
        |g: &mut Game, id: i64, name: &str, ammo: i64| -> ScriptResult<()> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| {
                p.inventory.give_weapon(weapon, ammo.max(0) as u32);
            })
        },
    );
    engine.register_fn(
        "select_weapon",
        |g: &mut Game, id: i64, name: &str| -> ScriptResult<bool> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| p.inventory.request_select(weapon))
        },
    );
    engine.register_fn("weapon", |g: &mut Game, id: i64| -> ScriptResult<String> {
        g.player_mut(id, |p| {
            p.inventory
                .selected()
                .map_or_else(String::new, |w| w.def().short_name.to_owned())
        })
    });
    engine.register_fn(
        "ammo",
        |g: &mut Game, id: i64, name: &str| -> ScriptResult<i64> {
            let weapon =
                WeaponId::from_name(name).ok_or_else(|| format!("no such weapon {name}"))?;
            g.player_mut(id, |p| i64::from(p.inventory.ammo(weapon)))
        },
    );
    engine.register_fn("set_movement_locked", |g: &mut Game, locked: bool| {
        g.core().roster().set_movement_locked(locked);
    });
    engine.register_fn("emit", |g: &mut Game, kind: &str, data: Map| {
        let fields = data
            .iter()
            .filter_map(|(key, value)| Some((key.to_string(), Value::from_dynamic(value)?)))
            .collect();
        g.core().events.push(GameEvent {
            kind: kind.to_owned(),
            fields,
        });
    });
    engine.register_fn(
        "to_num",
        |text: &str, default: Dynamic| -> ScriptResult<f64> {
            let default = number(&default)?;
            Ok(text
                .trim()
                .parse::<f64>()
                .ok()
                .filter(|v| v.is_finite())
                .unwrap_or(f64::from(default)))
        },
    );
    engine.register_fn(
        "vadd",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? + to_vec3(&b)?))
        },
    );
    engine.register_fn(
        "vsub",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? - to_vec3(&b)?))
        },
    );
    engine.register_fn(
        "vscale",
        |a: rhai::Array, s: Dynamic| -> ScriptResult<rhai::Array> {
            Ok(from_vec3(to_vec3(&a)? * number(&s)?))
        },
    );
    engine.register_fn(
        "vdot",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<f64> {
            Ok(f64::from(to_vec3(&a)?.dot(to_vec3(&b)?)))
        },
    );
    engine.register_fn("vlen", |a: rhai::Array| -> ScriptResult<f64> {
        Ok(f64::from(to_vec3(&a)?.length()))
    });
    engine.register_fn(
        "vdist",
        |a: rhai::Array, b: rhai::Array| -> ScriptResult<f64> {
            Ok(f64::from(to_vec3(&a)?.distance(to_vec3(&b)?)))
        },
    );
}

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

fn script_error(error: impl fmt::Display) -> GameError {
    GameError::Script(error.to_string())
}

/// Operation budget for one hook invocation. Counted in script operations, never wall
/// time, so overruns abort at the same point on every machine.
pub const MAX_HOOK_OPERATIONS: u64 = 2_000_000;

/// A raw engine with only deterministic packages: no `timestamp`/`Instant` (wall clock),
/// no `eval`, no module resolution, and hard limits on work and data size.
fn sandboxed_engine() -> Engine {
    use rhai::packages::{
        ArithmeticPackage, BasicArrayPackage, BasicFnPackage, BasicIteratorPackage,
        BasicMapPackage, BasicMathPackage, BasicStringPackage, CorePackage, LogicPackage,
        MoreStringPackage, Package,
    };
    let mut engine = Engine::new_raw();
    CorePackage::new().register_into_engine(&mut engine);
    ArithmeticPackage::new().register_into_engine(&mut engine);
    LogicPackage::new().register_into_engine(&mut engine);
    BasicStringPackage::new().register_into_engine(&mut engine);
    MoreStringPackage::new().register_into_engine(&mut engine);
    BasicMathPackage::new().register_into_engine(&mut engine);
    BasicArrayPackage::new().register_into_engine(&mut engine);
    BasicMapPackage::new().register_into_engine(&mut engine);
    BasicIteratorPackage::new().register_into_engine(&mut engine);
    BasicFnPackage::new().register_into_engine(&mut engine);
    engine.disable_symbol("eval");
    engine.set_max_expr_depths(128, 64);
    engine.set_max_call_levels(32);
    engine.set_max_operations(MAX_HOOK_OPERATIONS);
    engine.set_max_string_size(64 * 1024);
    engine.set_max_array_size(16 * 1024);
    engine.set_max_map_size(4 * 1024);
    engine.on_print(|_| {});
    engine.on_debug(|_, _, _| {});
    engine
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
        Roster::init(sim.map_mut().world_mut());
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

    pub fn inventory(&self, id: usize) -> Option<super::inventory::Inventory> {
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
            .filter_map(|(key, value)| Some((key.to_string(), Value::from_dynamic(value)?)))
            .collect())
    }
}
