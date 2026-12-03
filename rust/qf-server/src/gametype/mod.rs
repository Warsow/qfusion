mod api;
mod catalog;
mod hash;
mod host;

use std::collections::BTreeMap;

use qf_math::Vec3;
use qf_protocol::GametypeOptionDef;
use qf_sim::{combat::Team, combat::player::DamageCause, entities::MapSpawnFilter};

use crate::{ServerError, ServerResult};

pub const BOMB_SCRIPT: &str = include_str!("../../scripts/gametypes/bomb.rhai");
pub const FREEPLAY_SCRIPT: &str = include_str!("../../scripts/gametypes/freeplay.rhai");
pub type HudValues = std::collections::BTreeMap<String, qf_sim::value::Value>;

#[derive(Clone, Debug, PartialEq)]
pub struct ObjectiveMarker {
    pub kind: String,
    pub label: String,
    pub origin: Vec3,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ScriptHash(pub [u8; 32]);

pub struct EntityCatalog {
    inner: catalog::Impl,
}

/// Fixed required Rhai hooks: `spawn_filter() -> #{mode_tag: string,
/// team_based: bool, spawn_pickups: bool, max_players_in_team: int}`, `init(g)`,
/// and `tick(g)`. Optional hooks are `start_match(g)`,
/// `on_player_joined(g,id)`, `on_player_left(g,id)`, `on_team_change(g,id,team)`,
/// `on_command(g,id,name,args)->bool`,
/// `on_damage(g,victim,attacker,amount,cause)`, `options_schema(g)->array`,
/// `option_values(g,id)->map`, `hud(g,id)->map`,
/// `public_objectives(g,id)->array`, and `on_reload(g,old_version)`. Each HUD and
/// recipient-specific query runs with that recipient's visibility context. `spawn_filter`
/// returns `mode_tag`, `team_based`, `spawn_pickups`, and `max_players_in_team`.
/// Schema entries are `{id,label,command,kind,count,choices}`, with kind
/// `toggle|single|multi` and choices `[{value,label}]`; HUD values follow
/// `BombHudWire`/Freeplay fields, and objective entries are
/// `{kind,label,origin}`. Required `g` methods and shapes: `now()->int`,
/// `rand(n:int)->int` (`n>0`), `cvar(key)->string`,
/// `entities_by_classname(name)->array`, `entities_by_targetname(name)->array`,
/// `explosives(target)->array` (`origin,radius,damage,delay,mover`),
/// `trace(start,end,mins,maxs)->map` (`fraction,end,normal,start_solid`),
/// `los(start,end)->bool`, `in_world(point)->bool`,
/// `box_overlaps(a_mins,a_maxs,b_mins,b_maxs)->bool`,
/// `players_in_los_radius(origin,radius,team)->array` (team `-1` means any),
/// `players()->array` (`{id}`), `team(id)->int`, `alive(id)->bool`,
/// `is_spectator(id)->bool`, `origin(id)->vec`, `velocity(id)->vec`,
/// `forward(id)->vec`, `health(id)->float`, `armor(id)->float`,
/// `stat(id,key)->int`, `set_team(id,team)`, `spawn_at(id,origin,yaw)`,
/// `ghost(id)`, `set_noclip(id,bool)`, `set_health(id,float)`,
/// `set_armor(id,float)`, `apply_damage(id,amount)->bool`,
/// `radius_damage(origin,radius,damage,falloff)->array` (`{victim,amount}`),
/// `give_weapon(id,name,ammo)`, `clear_weapons(id)`,
/// `select_weapon(id,name)`, `set_infinite_ammo(id,bool)`,
/// `set_movement_locked(bool)`,
/// `set_stat(id,key,int)`,
/// `set_world_model(id,model,origin,yaw)`, `clear_world_model(id)`,
/// `schedule_timer(delay_ms,repeat_ms,tag,payload)->int`, `cancel_timer(id)->bool`,
/// `clear_timers()`, `take_due_timers()->array` (`{id,tag,payload,due_ms}`),
/// `destroy_mover(lump)->bool`, `reset_movers()`, `use_entity(lump)`,
/// `register_objective_site(label,origin)` (init hook only; origin must match a
/// static catalog entity within 1 unit, or its static ground-projection range),
/// and `emit(kind,map)`. Vectors are `[x,y,z]`; script IDs are `i64`, hook slots are
/// validated `u8<64`, absent attacker is `-1`, and teams are Alpha=0, Beta=1,
/// Spectator=2. Numbers are finite and bounded; query hooks are read-only and use
/// cached publication-boundary results. Optional-hook lookup uses actual arity and
/// propagates runtime errors; the legacy four-argument damage hook is adapted.
/// `spawn_at` updates pose and increments teleport sequence once; radius damage is a
/// query whose dispatch policy goes through `on_damage`. Timers are relative to
/// current sim time and use integer payloads as keys into script-owned records.
/// Keep helpers `vadd`, `vsub`, `vscale`, and `to_num`; no wall clock, filesystem,
/// network, eval, or imports are exposed.
pub struct GametypeContext<'a> {
    pub(crate) access: &'a mut dyn GametypeAccess,
    pub(crate) viewer_slot: Option<u8>,
    pub(crate) in_init: bool,
}

pub trait GametypeProgram {
    fn spawn_filter(&mut self) -> ServerResult<MapSpawnFilter>;
    fn init(&mut self, g: &mut GametypeContext<'_>) -> ServerResult<()>;
    fn tick(&mut self, g: &mut GametypeContext<'_>) -> ServerResult<()>;

    fn start_match(&mut self, _g: &mut GametypeContext<'_>) -> ServerResult<()> {
        Ok(())
    }

    fn on_player_joined(&mut self, _g: &mut GametypeContext<'_>, _slot: u8) -> ServerResult<()> {
        Ok(())
    }

    fn on_player_left(&mut self, _g: &mut GametypeContext<'_>, _slot: u8) -> ServerResult<()> {
        Ok(())
    }

    fn on_team_change(
        &mut self,
        _g: &mut GametypeContext<'_>,
        _slot: u8,
        _team: Team,
    ) -> ServerResult<()> {
        Ok(())
    }

    fn on_command(
        &mut self,
        _g: &mut GametypeContext<'_>,
        _slot: u8,
        _name: &str,
        _args: &str,
    ) -> ServerResult<bool> {
        Ok(false)
    }

    fn on_damage(
        &mut self,
        _g: &mut GametypeContext<'_>,
        _victim: u8,
        _attacker: Option<u8>,
        _amount: f32,
        _cause: DamageCause,
    ) -> ServerResult<()> {
        Ok(())
    }

    fn options_schema(
        &mut self,
        _g: &mut GametypeContext<'_>,
    ) -> ServerResult<Vec<GametypeOptionDef>> {
        Ok(Vec::new())
    }

    fn option_values(
        &mut self,
        _g: &mut GametypeContext<'_>,
        _slot: u8,
    ) -> ServerResult<Vec<(String, String)>> {
        Ok(Vec::new())
    }

    fn hud(&mut self, _g: &mut GametypeContext<'_>, _slot: u8) -> ServerResult<HudValues> {
        Ok(BTreeMap::new())
    }

    fn public_objectives(
        &mut self,
        _g: &mut GametypeContext<'_>,
        _slot: u8,
    ) -> ServerResult<Vec<ObjectiveMarker>> {
        Ok(Vec::new())
    }

    fn reload(&mut self, _g: &mut GametypeContext<'_>, _source: &str) -> ServerResult<()> {
        Err(ServerError::new("gametype reload is unsupported"))
    }

    fn begin_read_batch(&mut self) {}

    fn end_read_batch(&mut self) {}

    fn state_hash(&self) -> u64;
}

pub struct RhaiGametypeHost {
    inner: host::Impl,
}

impl RhaiGametypeHost {
    pub fn compile(source: &str) -> ServerResult<Self> {
        host::Impl::compile(source).map(|inner| Self { inner })
    }

    pub fn script_hash(&self) -> ScriptHash {
        self.inner.script_hash()
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum ScriptValue {
    Unit,
    Bool(bool),
    Int(i64),
    Float(f64),
    String(String),
    Array(Vec<ScriptValue>),
    Map(BTreeMap<String, ScriptValue>),
}

pub(crate) trait GametypeAccess {
    fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue>;
    fn set_in_init(&mut self, _in_init: bool) {}
}

impl<'a> GametypeContext<'a> {
    #[cfg(test)]
    pub(crate) fn new(access: &'a mut dyn GametypeAccess) -> Self {
        Self::with_viewer(access, None, false)
    }

    pub(crate) fn with_viewer(
        access: &'a mut dyn GametypeAccess,
        viewer_slot: Option<u8>,
        in_init: bool,
    ) -> Self {
        Self {
            access,
            viewer_slot,
            in_init,
        }
    }

    pub fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue> {
        debug_assert!(self.viewer_slot.is_none_or(|slot| slot < 64));
        self.access.call(name, args)
    }
}
