use std::{
    any::TypeId,
    collections::{BTreeMap, BTreeSet},
};

use qf_math::Vec3;
use qf_sim::combat::{Team, player::DamageCause};
use rhai::{CallFnOptions, Dynamic, Engine, EvalAltResult, Map, Scope};

use super::{
    GametypeAccess, GametypeContext, GametypeProgram, HudValues, ObjectiveMarker, RhaiGametypeHost,
    ScriptHash, ScriptValue,
    api::{self, dynamic_to_script_value, script_value_to_dynamic},
};
use crate::{ServerError, ServerResult};

const MAX_SOURCE_BYTES: usize = 1024 * 1024;
const MAX_HOOK_OPERATIONS: u64 = 2_000_000;

pub(crate) struct Impl {
    engine: Engine,
    ast: rhai::AST,
    source: String,
    hooks: BTreeSet<(String, usize)>,
    source_hash: ScriptHash,
    state: Dynamic,
    read_only_shadow: Option<Dynamic>,
    read_only_scope: Scope<'static>,
    readonly_nonmutating_hooks: BTreeSet<(String, usize)>,
}

impl Impl {
    pub(crate) fn compile(source: &str) -> ServerResult<Self> {
        if source.len() > MAX_SOURCE_BYTES {
            return Err(ServerError::new("gametype source exceeds 1 MiB"));
        }
        let mut engine = sandboxed_engine();
        register_api(&mut engine);
        let ast = engine
            .compile(source)
            .map_err(|error| ServerError::new(format!("gametype compile failed: {error}")))?;
        let hooks: BTreeSet<_> = ast
            .iter_functions()
            .map(|function| (function.name.to_string(), function.params.len()))
            .collect();
        for (name, arity) in [("spawn_filter", 0), ("init", 1), ("tick", 1)] {
            if !hooks.contains(&(name.to_owned(), arity)) {
                return Err(ServerError::new(format!(
                    "gametype script requires `{name}` with {arity} arguments"
                )));
            }
        }
        let source_hash = super::hash::script_hash(source);
        let readonly_nonmutating_hooks = readonly_nonmutating_hooks(&ast);
        Ok(Self {
            engine,
            ast,
            source: source.to_owned(),
            hooks,
            source_hash,
            state: Dynamic::from(Map::new()),
            read_only_shadow: None,
            read_only_scope: Scope::new(),
            readonly_nonmutating_hooks,
        })
    }

    pub(crate) fn script_hash(&self) -> ScriptHash {
        self.source_hash
    }

    fn has_hook(&self, name: &str, arity: usize) -> bool {
        self.hooks.contains(&(name.to_owned(), arity))
    }

    fn invoke(
        &mut self,
        name: &str,
        args: Vec<Dynamic>,
        access: Option<&mut dyn GametypeAccess>,
        read_only: bool,
    ) -> ServerResult<Dynamic> {
        if let Some(access) = access {
            let mut holder = AccessHolder { access };
            let api = GApi {
                access: (&mut holder as *mut AccessHolder<'_>).cast(),
                read_only,
            };
            let mut all_args = Vec::with_capacity(args.len() + 1);
            all_args.push(Dynamic::from(api));
            all_args.extend(args);
            self.invoke_with_args(name, all_args, read_only)
        } else {
            self.invoke_with_args(name, args, read_only)
        }
    }

    fn invoke_with_args(
        &mut self,
        name: &str,
        args: Vec<Dynamic>,
        read_only: bool,
    ) -> ServerResult<Dynamic> {
        if read_only {
            let check_state = !self
                .readonly_nonmutating_hooks
                .contains(&(name.to_owned(), args.len()));
            if self.read_only_shadow.is_none() {
                self.read_only_shadow = Some(self.state.clone());
            }
            let result = {
                let shadow = self
                    .read_only_shadow
                    .as_mut()
                    .expect("read-only query shadow");
                call_engine(
                    &self.engine,
                    &self.ast,
                    &self.source,
                    name,
                    args,
                    &mut self.read_only_scope,
                    shadow,
                )
            };
            if check_state
                && !self
                    .read_only_shadow
                    .as_ref()
                    .is_some_and(|shadow| dynamic_exact_eq(shadow, &self.state))
            {
                self.read_only_shadow = None;
            }
            result
        } else {
            let previous_state = self.state.clone();
            let mut scope = Scope::new();
            let result = call_engine(
                &self.engine,
                &self.ast,
                &self.source,
                name,
                args,
                &mut scope,
                &mut self.state,
            );
            if result.is_err() {
                self.state = previous_state;
            }
            self.read_only_shadow = None;
            result
        }
    }
    fn query(&mut self, name: &str, args: Vec<Dynamic>) -> ServerResult<Dynamic> {
        self.invoke(name, args, None, true)
    }

    fn call_with_access(
        &mut self,
        name: &str,
        args: Vec<Dynamic>,
        g: &mut GametypeContext<'_>,
        read_only: bool,
    ) -> ServerResult<Dynamic> {
        self.invoke(name, args, Some(g.access), read_only)
    }

    fn optional(
        &mut self,
        name: &str,
        arity: usize,
        args: Vec<Dynamic>,
        g: &mut GametypeContext<'_>,
        read_only: bool,
    ) -> ServerResult<Option<Dynamic>> {
        if !self.has_hook(name, arity) {
            return Ok(None);
        }
        self.call_with_access(name, args, g, read_only).map(Some)
    }

    fn invoke_on_reload(
        &mut self,
        old_version: &str,
        g: &mut GametypeContext<'_>,
    ) -> ServerResult<()> {
        if self.has_hook("on_reload", 2) {
            let _ = self.call_with_access(
                "on_reload",
                vec![Dynamic::from(old_version.to_owned())],
                g,
                false,
            )?;
        }
        Ok(())
    }

    fn state_hash(&self) -> u64 {
        dynamic_to_script_value(&self.state)
            .map(|state| super::hash::state_hash(&state))
            .unwrap_or_else(|_| super::hash::state_hash(&ScriptValue::Unit))
    }
}

impl GametypeProgram for RhaiGametypeHost {
    fn spawn_filter(&mut self) -> ServerResult<qf_sim::entities::MapSpawnFilter> {
        let value = self.inner.query("spawn_filter", Vec::new())?;
        api::spawn_filter(&dynamic_to_script_value_owned(value)?)
    }

    fn init(&mut self, g: &mut GametypeContext<'_>) -> ServerResult<()> {
        g.in_init = true;
        g.access.set_in_init(true);
        let result = self.inner.call_with_access("init", Vec::new(), g, false);
        g.in_init = false;
        g.access.set_in_init(false);
        let _ = result?;
        Ok(())
    }

    fn tick(&mut self, g: &mut GametypeContext<'_>) -> ServerResult<()> {
        g.in_init = false;
        g.access.set_in_init(false);
        let _ = self.inner.call_with_access("tick", Vec::new(), g, false)?;
        Ok(())
    }

    fn start_match(&mut self, g: &mut GametypeContext<'_>) -> ServerResult<()> {
        let _ = self
            .inner
            .optional("start_match", 1, Vec::new(), g, false)?;
        Ok(())
    }

    fn on_player_joined(&mut self, g: &mut GametypeContext<'_>, slot: u8) -> ServerResult<()> {
        validate_slot(slot)?;
        let _ = self.inner.optional(
            "on_player_joined",
            2,
            vec![Dynamic::from(i64::from(slot))],
            g,
            false,
        )?;
        Ok(())
    }

    fn on_player_left(&mut self, g: &mut GametypeContext<'_>, slot: u8) -> ServerResult<()> {
        validate_slot(slot)?;
        let _ = self.inner.optional(
            "on_player_left",
            2,
            vec![Dynamic::from(i64::from(slot))],
            g,
            false,
        )?;
        Ok(())
    }

    fn on_team_change(
        &mut self,
        g: &mut GametypeContext<'_>,
        slot: u8,
        team: Team,
    ) -> ServerResult<()> {
        validate_slot(slot)?;
        let _ = self.inner.optional(
            "on_team_change",
            3,
            vec![Dynamic::from(i64::from(slot)), Dynamic::from(team_id(team))],
            g,
            false,
        )?;
        Ok(())
    }

    fn on_command(
        &mut self,
        g: &mut GametypeContext<'_>,
        slot: u8,
        name: &str,
        args: &str,
    ) -> ServerResult<bool> {
        validate_slot(slot)?;
        let Some(result) = self.inner.optional(
            "on_command",
            4,
            vec![
                Dynamic::from(i64::from(slot)),
                Dynamic::from(name.to_owned()),
                Dynamic::from(args.to_owned()),
            ],
            g,
            false,
        )?
        else {
            return Ok(false);
        };
        result
            .try_cast::<bool>()
            .ok_or_else(|| ServerError::new("on_command must return a boolean"))
    }

    fn on_damage(
        &mut self,
        g: &mut GametypeContext<'_>,
        victim: u8,
        attacker: Option<u8>,
        amount: f32,
        cause: DamageCause,
    ) -> ServerResult<()> {
        validate_slot(victim)?;
        if let Some(attacker) = attacker {
            validate_slot(attacker)?;
        }
        if !amount.is_finite() || f64::from(amount).abs() > api::MAX_NUMBER {
            return Err(ServerError::new(
                "damage amount is non-finite or out of bounds",
            ));
        }
        let mut args = vec![
            Dynamic::from(i64::from(victim)),
            Dynamic::from(attacker.map_or(-1, i64::from)),
            Dynamic::from_float(f64::from(amount)),
        ];
        if self.inner.has_hook("on_damage", 5) {
            args.push(Dynamic::from(api::damage_cause_name(cause)));
            let _ = self.inner.call_with_access("on_damage", args, g, false)?;
        } else if self.inner.has_hook("on_damage", 4) {
            let _ = self.inner.call_with_access("on_damage", args, g, false)?;
        }
        Ok(())
    }

    fn options_schema(
        &mut self,
        g: &mut GametypeContext<'_>,
    ) -> ServerResult<Vec<qf_protocol::GametypeOptionDef>> {
        let Some(value) = self
            .inner
            .optional("options_schema", 1, Vec::new(), g, true)?
        else {
            return Ok(Vec::new());
        };
        api::options_schema(&dynamic_to_script_value_owned(value)?)
    }

    fn option_values(
        &mut self,
        g: &mut GametypeContext<'_>,
        slot: u8,
    ) -> ServerResult<Vec<(String, String)>> {
        validate_slot(slot)?;
        let Some(value) = self.inner.optional(
            "option_values",
            2,
            vec![Dynamic::from(i64::from(slot))],
            g,
            true,
        )?
        else {
            return Ok(Vec::new());
        };
        api::option_values(&dynamic_to_script_value_owned(value)?)
    }

    fn hud(&mut self, g: &mut GametypeContext<'_>, slot: u8) -> ServerResult<HudValues> {
        validate_slot(slot)?;
        let Some(value) =
            self.inner
                .optional("hud", 2, vec![Dynamic::from(i64::from(slot))], g, true)?
        else {
            return Ok(HudValues::new());
        };
        api::hud_values(&dynamic_to_script_value_owned(value)?)
    }

    fn public_objectives(
        &mut self,
        g: &mut GametypeContext<'_>,
        slot: u8,
    ) -> ServerResult<Vec<ObjectiveMarker>> {
        validate_slot(slot)?;
        let Some(value) = self.inner.optional(
            "public_objectives",
            2,
            vec![Dynamic::from(i64::from(slot))],
            g,
            true,
        )?
        else {
            return Ok(Vec::new());
        };
        api::objectives(&dynamic_to_script_value_owned(value)?)
    }

    fn reload(&mut self, g: &mut GametypeContext<'_>, source: &str) -> ServerResult<()> {
        let mut candidate = Impl::compile(source)?;
        candidate.state = self.inner.state.clone();
        let spawn_filter = candidate.query("spawn_filter", Vec::new())?;
        api::spawn_filter(&dynamic_to_script_value_owned(spawn_filter)?)?;
        let old_version = qf_content::sha256::format_hex(&self.inner.source_hash.0);
        candidate.invoke_on_reload(&old_version, g)?;
        self.inner = candidate;
        Ok(())
    }

    fn begin_read_batch(&mut self) {}

    fn end_read_batch(&mut self) {}

    fn state_hash(&self) -> u64 {
        self.inner.state_hash()
    }
}

fn readonly_nonmutating_hooks(ast: &rhai::AST) -> BTreeSet<(String, usize)> {
    let functions = ast
        .iter_fn_def()
        .map(|function| {
            let key = (function.name.to_string(), function.params.len());
            (key, format!("{:?}", function.body))
        })
        .collect::<BTreeMap<_, _>>();
    let mut mutating = BTreeSet::new();
    loop {
        let discovered = functions
            .iter()
            .filter(|(key, body)| {
                !mutating.contains(*key)
                    && ((body.contains("Assignment") && body.contains("ThisPtr"))
                        || (body.contains("MethodCall") && body.contains("ThisPtr"))
                        || mutating
                            .iter()
                            .any(|(name, _)| body.contains(name.as_str())))
            })
            .map(|(key, _)| key.clone())
            .collect::<Vec<_>>();
        if discovered.is_empty() {
            break;
        }
        mutating.extend(discovered);
    }
    functions
        .keys()
        .filter(|key| !mutating.contains(*key))
        .cloned()
        .collect()
}
fn call_engine(
    engine: &Engine,
    ast: &rhai::AST,
    source: &str,
    name: &str,
    args: Vec<Dynamic>,
    scope: &mut Scope,
    state: &mut Dynamic,
) -> ServerResult<Dynamic> {
    let options = CallFnOptions::new().eval_ast(false).bind_this_ptr(state);
    scope.clear();
    let result = engine.call_fn_with_options::<Dynamic>(options, scope, ast, name, args);
    scope.clear();
    result.map_err(|error| {
        let detail = error.to_string();
        if let Some(method) = unknown_gametype_api_method(&error, source) {
            ServerError::new(format!(
                "gametype hook `{name}` failed: unknown gametype API `g.{method}`: {detail}"
            ))
        } else {
            ServerError::new(format!("gametype hook `{name}` failed: {detail}"))
        }
    })
}

fn dynamic_exact_eq(left: &Dynamic, right: &Dynamic) -> bool {
    let left_type = left.type_id();
    if left_type != right.type_id() {
        return false;
    }
    if left_type == TypeId::of::<()>() {
        return true;
    }
    if left_type == TypeId::of::<bool>() {
        return left.as_bool() == right.as_bool();
    }
    if left_type == TypeId::of::<i64>() {
        return left.as_int() == right.as_int();
    }
    if left_type == TypeId::of::<f64>() {
        return left.as_float().map(f64::to_bits) == right.as_float().map(f64::to_bits);
    }
    if left_type == TypeId::of::<rhai::ImmutableString>() {
        let (Some(left), Some(right)) = (
            left.read_lock::<rhai::ImmutableString>(),
            right.read_lock::<rhai::ImmutableString>(),
        ) else {
            return false;
        };
        return left.as_str() == right.as_str();
    }
    if left_type == TypeId::of::<String>() {
        let (Some(left), Some(right)) = (left.read_lock::<String>(), right.read_lock::<String>())
        else {
            return false;
        };
        return left.as_str() == right.as_str();
    }
    if left_type == TypeId::of::<rhai::Array>() {
        let (Some(left), Some(right)) = (
            left.read_lock::<rhai::Array>(),
            right.read_lock::<rhai::Array>(),
        ) else {
            return false;
        };
        return left.len() == right.len()
            && left
                .iter()
                .zip(right.iter())
                .all(|(left, right)| dynamic_exact_eq(left, right));
    }
    if left_type == TypeId::of::<Map>() {
        let (Some(left), Some(right)) = (left.read_lock::<Map>(), right.read_lock::<Map>()) else {
            return false;
        };
        return left.len() == right.len()
            && left
                .iter()
                .zip(right.iter())
                .all(|((left_key, left), (right_key, right))| {
                    left_key == right_key && dynamic_exact_eq(left, right)
                });
    }
    false
}

fn dynamic_to_script_value_owned(value: Dynamic) -> ServerResult<ScriptValue> {
    let mut budget = api::MAX_VALUE_NODES;
    from_dynamic_owned(value, 0, &mut budget)
}

fn from_dynamic_owned(
    value: Dynamic,
    depth: usize,
    budget: &mut usize,
) -> ServerResult<ScriptValue> {
    if depth > api::MAX_VALUE_DEPTH || *budget == 0 {
        return Err(ServerError::new(
            "script value exceeds nesting or size limit",
        ));
    }
    *budget -= 1;
    if value.is_unit() {
        return Ok(ScriptValue::Unit);
    }
    if value.is::<bool>() {
        return Ok(ScriptValue::Bool(
            value.try_cast().expect("checked Rhai bool"),
        ));
    }
    if value.is::<i64>() {
        return Ok(ScriptValue::Int(
            value.try_cast().expect("checked Rhai integer"),
        ));
    }
    if value.is::<f64>() {
        let number: f64 = value.try_cast().expect("checked Rhai float");
        if !number.is_finite() || number.abs() > api::MAX_NUMBER {
            return Err(ServerError::new(
                "script number is non-finite or out of bounds",
            ));
        }
        return Ok(ScriptValue::Float(number));
    }
    if value.is::<rhai::ImmutableString>() {
        let text = value
            .try_cast::<rhai::ImmutableString>()
            .expect("checked Rhai immutable string")
            .to_string();
        check_owned_script_string(&text)?;
        return Ok(ScriptValue::String(text));
    }
    if value.is::<String>() {
        let text = value.try_cast::<String>().expect("checked Rhai string");
        check_owned_script_string(&text)?;
        return Ok(ScriptValue::String(text));
    }
    if value.is::<rhai::Array>() {
        let array = value.try_cast::<rhai::Array>().expect("checked Rhai array");
        let mut values = Vec::with_capacity(array.len());
        for value in array {
            values.push(from_dynamic_owned(value, depth + 1, budget)?);
        }
        return Ok(ScriptValue::Array(values));
    }
    if value.is::<Map>() {
        let map = value.try_cast::<Map>().expect("checked Rhai map");
        let mut values = BTreeMap::new();
        for (key, value) in map {
            let key = key.to_string();
            check_owned_script_string(&key)?;
            values.insert(key, from_dynamic_owned(value, depth + 1, budget)?);
        }
        return Ok(ScriptValue::Map(values));
    }
    Err(ServerError::new(format!(
        "unsupported Rhai value type `{}`",
        value.type_name()
    )))
}

fn check_owned_script_string(value: &str) -> ServerResult<()> {
    if value.len() > api::MAX_STRING_BYTES {
        return Err(ServerError::new("script string exceeds size limit"));
    }
    Ok(())
}
fn validate_slot(slot: u8) -> ServerResult<()> {
    if slot < 64 {
        Ok(())
    } else {
        Err(ServerError::new("script player slot must be below 64"))
    }
}

fn team_id(team: Team) -> i64 {
    match team {
        Team::Alpha => 0,
        Team::Beta => 1,
        Team::Spectator => 2,
    }
}

struct AccessHolder<'a> {
    access: &'a mut dyn GametypeAccess,
}

#[derive(Clone)]
struct GApi {
    access: *mut (),
    read_only: bool,
}

// The engine runs one hook synchronously; the opaque pointer is scoped to the call and
// is not retained in validated script state or exposed through a script return value.
unsafe impl Send for GApi {}
unsafe impl Sync for GApi {}

impl GApi {
    fn invoke<const N: usize>(
        &mut self,
        name: &'static str,
        args: [Dynamic; N],
    ) -> ScriptResult<Dynamic> {
        if self.read_only && (name == "rand" || is_mutating(name)) {
            return Err(format!("`g.{name}` is not available in a read-only hook").into());
        }
        let mut values = [
            ScriptValue::Unit,
            ScriptValue::Unit,
            ScriptValue::Unit,
            ScriptValue::Unit,
        ];
        for (index, arg) in args.into_iter().enumerate() {
            values[index] =
                dynamic_to_script_value(&arg).map_err(|error| script_error(error.to_string()))?;
        }
        let values = &values[..N];
        validate_api_arguments(name, values).map_err(|error| script_error(error.to_string()))?;
        // This holder is stack-scoped around one synchronous Rhai invocation.
        let holder = unsafe { &mut *(self.access as *mut AccessHolder<'static>) };
        let result = holder
            .access
            .call(name, values)
            .map_err(|error| script_error(error.to_string()))?;
        validate_api_result(name, values, &result)
            .map_err(|error| script_error(error.to_string()))?;
        script_value_to_dynamic(&result).map_err(|error| script_error(error.to_string()))
    }
}

fn validate_api_arguments(name: &str, args: &[ScriptValue]) -> ServerResult<()> {
    use ScriptValue::{Bool, Int, Map, String};

    let valid = match (name, args) {
        ("now" | "players" | "clear_timers" | "take_due_timers" | "reset_movers", []) => true,
        ("rand", [Int(count)]) => *count > 0,
        (
            "cvar" | "entities_by_classname" | "entities_by_targetname" | "explosives",
            [String(_)],
        ) => true,
        ("trace", [start, end, mins, maxs]) => {
            api::vector(start, "start")?;
            api::vector(end, "end")?;
            api::vector(mins, "mins")?;
            api::vector(maxs, "maxs")?;
            true
        }
        ("los", [start, end]) => {
            api::vector(start, "start")?;
            api::vector(end, "end")?;
            true
        }
        ("in_world", [point]) => {
            api::vector(point, "point")?;
            true
        }
        ("box_overlaps", [a_mins, a_maxs, b_mins, b_maxs]) => {
            api::vector(a_mins, "a_mins")?;
            api::vector(a_maxs, "a_maxs")?;
            api::vector(b_mins, "b_mins")?;
            api::vector(b_maxs, "b_maxs")?;
            true
        }
        ("players_in_los_radius", [origin, radius, Int(team)]) => {
            api::vector(origin, "origin")?;
            if api::number(radius, "radius")? < 0.0 || !(-1..=2).contains(team) {
                return Err(ServerError::new("invalid player-radius query bounds"));
            }
            true
        }
        (
            "team" | "alive" | "is_spectator" | "origin" | "velocity" | "forward" | "health"
            | "armor" | "ghost" | "clear_weapons" | "clear_world_model",
            [id],
        ) => {
            player_id(id)?;
            true
        }
        ("stat", [id, String(_)]) => {
            player_id(id)?;
            true
        }

        ("register_objective_site", [String(_), origin]) => {
            api::vector(origin, "origin")?;
            true
        }
        ("set_team", [id, Int(team)]) => {
            player_id(id)?;
            (0..=2).contains(team)
        }
        ("spawn_at", [id, origin, yaw]) => {
            player_id(id)?;
            api::vector(origin, "origin")?;
            api::number(yaw, "yaw")?;
            true
        }
        ("set_noclip" | "set_infinite_ammo", [id, Bool(_)]) => {
            player_id(id)?;
            true
        }
        ("set_health" | "set_armor" | "apply_damage", [id, amount]) => {
            player_id(id)?;
            api::number(amount, "amount")?;
            true
        }
        ("radius_damage", [origin, radius, damage, falloff]) => {
            api::vector(origin, "origin")?;
            api::number(radius, "radius")?;
            api::number(damage, "damage")?;
            api::number(falloff, "falloff")?;
            true
        }
        ("give_weapon", [id, String(_), Int(_)]) => {
            player_id(id)?;
            true
        }
        ("select_weapon", [id, String(_)]) => {
            player_id(id)?;
            true
        }
        ("set_movement_locked", [Bool(_)]) => true,
        ("set_stat", [id, String(_), Int(_)]) => {
            player_id(id)?;
            true
        }
        ("set_world_model", [id, String(_), origin, yaw]) => {
            player_id(id)?;
            api::vector(origin, "origin")?;
            api::number(yaw, "yaw")?;
            true
        }
        ("schedule_timer", [Int(delay), Int(repeat), String(_), Int(_)]) => {
            *delay >= 0 && *repeat >= 0
        }
        ("cancel_timer", [Int(id)]) => *id >= 0,
        ("destroy_mover" | "use_entity", [Int(lump)]) => *lump >= 0,
        ("emit", [String(_), Map(_)]) => true,
        _ => false,
    };
    if valid {
        Ok(())
    } else if name == "rand" {
        Err(ServerError::new("rand requires a positive integer"))
    } else {
        Err(ServerError::new(format!(
            "invalid arguments for `g.{name}`"
        )))
    }
}

fn player_id(value: &ScriptValue) -> ServerResult<u8> {
    let id = api::int(value, "id")?;
    u8::try_from(id)
        .ok()
        .filter(|id| *id < 64)
        .ok_or_else(|| ServerError::new("script player id must be in 0..64"))
}

fn validate_api_result(name: &str, args: &[ScriptValue], value: &ScriptValue) -> ServerResult<()> {
    use ScriptValue::{Array, Bool, Int, Map, String, Unit};
    let valid = match name {
        "now" | "rand" | "stat" | "schedule_timer" => matches!(value, Int(_)),
        "team" => matches!(value, Int(team) if (0..=2).contains(team)),
        "cvar" => matches!(value, String(_)),
        "entities_by_classname" | "entities_by_targetname" | "explosives" => {
            matches!(value, Array(values) if values.iter().all(|value| matches!(value, Map(_))))
        }
        "players_in_los_radius" => {
            matches!(value, Array(values) if values.iter().all(|value| player_id(value).is_ok()))
        }
        "radius_damage" => matches!(value, Array(values) if values.iter().all(|value| match value {
            Map(fields) => fields
                .get("victim")
                .is_some_and(|victim| player_id(victim).is_ok())
                && fields
                    .get("amount")
                    .is_some_and(|amount| api::number(amount, "amount").is_ok()),
            _ => false,
        })),
        "take_due_timers" => {
            matches!(value, Array(values) if values.iter().all(|value| match value {
                Map(fields) => fields
                    .get("id")
                    .is_some_and(|id| api::int(id, "id").is_ok_and(|id| id >= 0))
                    && fields
                        .get("tag")
                        .is_some_and(|tag| api::string(tag, "tag").is_ok())
                    && fields.contains_key("payload")
                    && fields
                        .get("due_ms")
                        .is_some_and(|due_ms| api::int(due_ms, "due_ms").is_ok_and(|due_ms| due_ms >= 0)),
                _ => false,
            }))
        }
        "players" => {
            matches!(value, Array(values) if values.iter().all(|value| matches!(value, Map(fields) if fields.get("id").is_some_and(|id| player_id(id).is_ok()))))
        }
        "trace" => match value {
            Map(fields) => {
                let fraction = fields.get("fraction");
                let end = fields.get("end");
                let normal = fields.get("normal");
                let start_solid = fields.get("start_solid");
                matches!(fraction, Some(fraction) if api::number(fraction, "fraction").is_ok_and(|value| (0.0..=1.0).contains(&value)))
                    && end.is_some_and(|value| api::vector(value, "end").is_ok())
                    && normal.is_some_and(|value| api::vector(value, "normal").is_ok())
                    && matches!(start_solid, Some(Bool(_)))
            }
            _ => false,
        },
        "los" | "in_world" | "box_overlaps" | "alive" | "is_spectator" | "cancel_timer"
        | "destroy_mover" => matches!(value, Bool(_)),
        "origin" | "velocity" | "forward" => api::vector(value, "vector").is_ok(),
        "health" | "armor" => api::number(value, "value").is_ok(),
        "apply_damage" => matches!(value, Bool(_)),
        "register_objective_site"
        | "set_team"
        | "spawn_at"
        | "ghost"
        | "set_noclip"
        | "set_health"
        | "set_armor"
        | "give_weapon"
        | "clear_weapons"
        | "select_weapon"
        | "set_infinite_ammo"
        | "set_movement_locked"
        | "set_stat"
        | "set_world_model"
        | "clear_world_model"
        | "clear_timers"
        | "reset_movers"
        | "use_entity"
        | "emit" => matches!(value, Unit),
        _ => return Err(ServerError::new(format!("unknown gametype API `g.{name}`"))),
    };
    if !valid {
        return Err(ServerError::new(format!(
            "invalid return value from `g.{name}`"
        )));
    }
    if name == "rand" {
        let requested = match args.first() {
            Some(Int(value)) => *value,
            _ => return Err(ServerError::new("invalid rand request")),
        };
        let returned = api::int(value, "rand result")?;
        if returned < 0 || returned >= requested {
            return Err(ServerError::new(
                "rand result is outside its requested range",
            ));
        }
    }
    Ok(())
}
type ScriptResult<T> = Result<T, Box<EvalAltResult>>;

fn script_error(message: impl Into<String>) -> Box<EvalAltResult> {
    message.into().into()
}

fn unknown_gametype_api_method(error: &EvalAltResult, source: &str) -> Option<String> {
    match error {
        EvalAltResult::ErrorFunctionNotFound(signature, _) => {
            let mut parts = signature.splitn(2, " (");
            let method = parts.next()?;
            let types = parts.next()?.strip_suffix(')')?;
            let first_arg = types.split(',').next()?.trim();

            if !matches!(first_arg, "GametypeApi" | "&mut GametypeApi" | "GApi") {
                return None;
            }
            if is_known_gametype_api_method(method)
                || !source_contains_gametype_method(source, method)
            {
                return None;
            }
            Some(method.to_owned())
        }
        EvalAltResult::ErrorInFunctionCall(_, _, inner, _) => {
            unknown_gametype_api_method(inner, source)
        }
        _ => None,
    }
}

fn source_contains_gametype_method(source: &str, method: &str) -> bool {
    let source = source.as_bytes();
    let method = method.as_bytes();

    for (index, byte) in source.iter().enumerate() {
        if *byte != b'g' {
            continue;
        }
        if index > 0 {
            let previous = source[index - 1];
            if previous.is_ascii_alphanumeric() || previous == b'_' || previous == b'.' {
                continue;
            }
        }

        let mut cursor = index + 1;
        while cursor < source.len() && source[cursor].is_ascii_whitespace() {
            cursor += 1;
        }
        if cursor >= source.len() || source[cursor] != b'.' {
            continue;
        }
        cursor += 1;
        while cursor < source.len() && source[cursor].is_ascii_whitespace() {
            cursor += 1;
        }
        if source.get(cursor..cursor + method.len()) != Some(method) {
            continue;
        }
        cursor += method.len();
        if cursor < source.len()
            && (source[cursor].is_ascii_alphanumeric() || source[cursor] == b'_')
        {
            continue;
        }
        while cursor < source.len() && source[cursor].is_ascii_whitespace() {
            cursor += 1;
        }
        if cursor < source.len() && source[cursor] == b'(' {
            return true;
        }
    }
    false
}
fn is_known_gametype_api_method(name: &str) -> bool {
    matches!(
        name,
        "now"
            | "rand"
            | "cvar"
            | "entities_by_classname"
            | "entities_by_targetname"
            | "explosives"
            | "trace"
            | "los"
            | "in_world"
            | "box_overlaps"
            | "players_in_los_radius"
            | "players"
            | "team"
            | "alive"
            | "is_spectator"
            | "origin"
            | "velocity"
            | "forward"
            | "health"
            | "armor"
            | "stat"
            | "register_objective_site"
            | "set_team"
            | "spawn_at"
            | "ghost"
            | "set_noclip"
            | "set_health"
            | "set_armor"
            | "apply_damage"
            | "radius_damage"
            | "give_weapon"
            | "clear_weapons"
            | "select_weapon"
            | "set_infinite_ammo"
            | "set_movement_locked"
            | "set_stat"
            | "set_world_model"
            | "clear_world_model"
            | "schedule_timer"
            | "cancel_timer"
            | "clear_timers"
            | "take_due_timers"
            | "destroy_mover"
            | "reset_movers"
            | "use_entity"
            | "emit"
    )
}

fn is_mutating(name: &str) -> bool {
    matches!(
        name,
        "register_objective_site"
            | "set_team"
            | "spawn_at"
            | "ghost"
            | "set_noclip"
            | "set_health"
            | "set_armor"
            | "apply_damage"
            | "give_weapon"
            | "clear_weapons"
            | "select_weapon"
            | "set_infinite_ammo"
            | "set_movement_locked"
            | "set_stat"
            | "set_world_model"
            | "clear_world_model"
            | "schedule_timer"
            | "cancel_timer"
            | "clear_timers"
            | "take_due_timers"
            | "destroy_mover"
            | "reset_movers"
            | "use_entity"
            | "emit"
    )
}

macro_rules! api_method {
    ($engine:expr, $name:literal, 0) => {{
        let name: &'static str = $name;
        $engine.register_fn(name, move |api: &mut GApi| api.invoke(name, []));
    }};
    ($engine:expr, $name:literal, 1) => {{
        let name: &'static str = $name;
        $engine.register_fn(name, move |api: &mut GApi, a: Dynamic| {
            api.invoke(name, [a])
        });
    }};
    ($engine:expr, $name:literal, 2) => {{
        let name: &'static str = $name;
        $engine.register_fn(name, move |api: &mut GApi, a: Dynamic, b: Dynamic| {
            api.invoke(name, [a, b])
        });
    }};
    ($engine:expr, $name:literal, 3) => {{
        let name: &'static str = $name;
        $engine.register_fn(
            name,
            move |api: &mut GApi, a: Dynamic, b: Dynamic, c: Dynamic| api.invoke(name, [a, b, c]),
        );
    }};
    ($engine:expr, $name:literal, 4) => {{
        let name: &'static str = $name;
        $engine.register_fn(
            name,
            move |api: &mut GApi, a: Dynamic, b: Dynamic, c: Dynamic, d: Dynamic| {
                api.invoke(name, [a, b, c, d])
            },
        );
    }};
}

fn register_api(engine: &mut Engine) {
    engine.register_type_with_name::<GApi>("GametypeApi");
    for (name, arity) in [
        ("now", 0),
        ("rand", 1),
        ("cvar", 1),
        ("entities_by_classname", 1),
        ("entities_by_targetname", 1),
        ("explosives", 1),
        ("trace", 4),
        ("los", 2),
        ("in_world", 1),
        ("box_overlaps", 4),
        ("players_in_los_radius", 3),
        ("players", 0),
        ("team", 1),
        ("alive", 1),
        ("is_spectator", 1),
        ("origin", 1),
        ("velocity", 1),
        ("forward", 1),
        ("health", 1),
        ("armor", 1),
        ("stat", 2),
        ("register_objective_site", 2),
        ("set_team", 2),
        ("spawn_at", 3),
        ("ghost", 1),
        ("set_noclip", 2),
        ("set_health", 2),
        ("set_armor", 2),
        ("apply_damage", 2),
        ("radius_damage", 4),
        ("give_weapon", 3),
        ("clear_weapons", 1),
        ("select_weapon", 2),
        ("set_infinite_ammo", 2),
        ("set_movement_locked", 1),
        ("set_stat", 3),
        ("set_world_model", 4),
        ("clear_world_model", 1),
        ("schedule_timer", 4),
        ("cancel_timer", 1),
        ("clear_timers", 0),
        ("take_due_timers", 0),
        ("destroy_mover", 1),
        ("reset_movers", 0),
        ("use_entity", 1),
        ("emit", 2),
    ] {
        match arity {
            0 => register_method_zero(engine, name),
            1 => register_method_one(engine, name),
            2 => register_method_two(engine, name),
            3 => register_method_three(engine, name),
            4 => register_method_four(engine, name),
            _ => unreachable!(),
        }
    }
    register_helpers(engine);
}

fn register_method_zero(engine: &mut Engine, name: &'static str) {
    match name {
        "now" => api_method!(engine, "now", 0),
        "players" => api_method!(engine, "players", 0),
        "clear_timers" => api_method!(engine, "clear_timers", 0),
        "take_due_timers" => api_method!(engine, "take_due_timers", 0),
        "reset_movers" => api_method!(engine, "reset_movers", 0),
        _ => unreachable!(),
    }
}

fn register_method_one(engine: &mut Engine, name: &'static str) {
    match name {
        "rand" => api_method!(engine, "rand", 1),

        "cvar" => api_method!(engine, "cvar", 1),
        "entities_by_classname" => api_method!(engine, "entities_by_classname", 1),
        "entities_by_targetname" => api_method!(engine, "entities_by_targetname", 1),
        "explosives" => api_method!(engine, "explosives", 1),
        "in_world" => api_method!(engine, "in_world", 1),
        "team" => api_method!(engine, "team", 1),
        "alive" => api_method!(engine, "alive", 1),
        "is_spectator" => api_method!(engine, "is_spectator", 1),
        "origin" => api_method!(engine, "origin", 1),
        "velocity" => api_method!(engine, "velocity", 1),
        "forward" => api_method!(engine, "forward", 1),
        "health" => api_method!(engine, "health", 1),
        "armor" => api_method!(engine, "armor", 1),
        "ghost" => api_method!(engine, "ghost", 1),
        "set_movement_locked" => api_method!(engine, "set_movement_locked", 1),
        "clear_weapons" => api_method!(engine, "clear_weapons", 1),
        "clear_world_model" => api_method!(engine, "clear_world_model", 1),
        "cancel_timer" => api_method!(engine, "cancel_timer", 1),
        "destroy_mover" => api_method!(engine, "destroy_mover", 1),
        "use_entity" => api_method!(engine, "use_entity", 1),
        _ => unreachable!(),
    }
}

fn register_method_two(engine: &mut Engine, name: &'static str) {
    match name {
        "los" => api_method!(engine, "los", 2),
        "stat" => api_method!(engine, "stat", 2),
        "register_objective_site" => api_method!(engine, "register_objective_site", 2),
        "set_team" => api_method!(engine, "set_team", 2),
        "set_noclip" => api_method!(engine, "set_noclip", 2),
        "set_health" => api_method!(engine, "set_health", 2),
        "set_armor" => api_method!(engine, "set_armor", 2),
        "apply_damage" => api_method!(engine, "apply_damage", 2),
        "select_weapon" => api_method!(engine, "select_weapon", 2),
        "set_infinite_ammo" => api_method!(engine, "set_infinite_ammo", 2),
        "emit" => api_method!(engine, "emit", 2),
        _ => unreachable!(),
    }
}

fn register_method_three(engine: &mut Engine, name: &'static str) {
    match name {
        "players_in_los_radius" => api_method!(engine, "players_in_los_radius", 3),
        "spawn_at" => api_method!(engine, "spawn_at", 3),
        "give_weapon" => api_method!(engine, "give_weapon", 3),
        "set_stat" => api_method!(engine, "set_stat", 3),
        _ => unreachable!(),
    }
}

fn register_method_four(engine: &mut Engine, name: &'static str) {
    match name {
        "trace" => api_method!(engine, "trace", 4),
        "box_overlaps" => api_method!(engine, "box_overlaps", 4),
        "radius_damage" => api_method!(engine, "radius_damage", 4),
        "set_world_model" => api_method!(engine, "set_world_model", 4),
        "schedule_timer" => api_method!(engine, "schedule_timer", 4),
        _ => unreachable!(),
    }
}

fn register_helpers(engine: &mut Engine) {
    engine.register_fn(
        "to_num",
        |value: Dynamic, default: Dynamic| -> ScriptResult<f64> {
            let default = number_dynamic(&default).unwrap_or(0.0);
            let value = match dynamic_to_script_value_owned(value).ok() {
                Some(ScriptValue::Int(value)) => Some(value as f64),
                Some(ScriptValue::Float(value)) => Some(value),
                Some(ScriptValue::String(value)) => value.trim().parse::<f64>().ok(),
                _ => None,
            }
            .filter(|value| value.is_finite() && value.abs() <= api::MAX_NUMBER)
            .unwrap_or(default);
            Ok(value)
        },
    );
    engine.register_fn(
        "vadd",
        |left: rhai::Array, right: rhai::Array| -> ScriptResult<rhai::Array> {
            let left = vector_array(left)?;
            let right = vector_array(right)?;
            vector_result(left + right)
        },
    );
    engine.register_fn(
        "vsub",
        |left: rhai::Array, right: rhai::Array| -> ScriptResult<rhai::Array> {
            let left = vector_array(left)?;
            let right = vector_array(right)?;
            vector_result(left - right)
        },
    );
    engine.register_fn(
        "vscale",
        |value: rhai::Array, scalar: Dynamic| -> ScriptResult<rhai::Array> {
            let value = vector_array(value)?;
            let scalar = number_dynamic(&scalar).ok_or_else(|| script_error("expected number"))?;
            let scalar = scalar as f32;
            if !scalar.is_finite() {
                return Err(script_error("number is out of bounds"));
            }
            vector_result(value * scalar)
        },
    );
}

fn number_dynamic(value: &Dynamic) -> Option<f64> {
    match dynamic_to_script_value(value).ok()? {
        ScriptValue::Int(value) => Some(value as f64),
        ScriptValue::Float(value) if value.is_finite() && value.abs() <= api::MAX_NUMBER => {
            Some(value)
        }
        _ => None,
    }
}

fn vector_array(value: rhai::Array) -> ScriptResult<Vec3> {
    let value = Dynamic::from(value);
    let value =
        dynamic_to_script_value_owned(value).map_err(|error| script_error(error.to_string()))?;
    api::vector(&value, "vector").map_err(|error| script_error(error.to_string()))
}

fn vector_result(value: Vec3) -> ScriptResult<rhai::Array> {
    let value = script_value_to_dynamic(&api::vec3_value(value))
        .map_err(|error| script_error(error.to_string()))?;
    value
        .try_cast::<rhai::Array>()
        .ok_or_else(|| script_error("vector conversion failed"))
}

fn sandboxed_engine() -> Engine {
    use rhai::packages::{
        ArithmeticPackage, BasicArrayPackage, BasicIteratorPackage, BasicMapPackage,
        BasicMathPackage, BasicStringPackage, CorePackage, LogicPackage, MoreStringPackage,
        Package,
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
    engine.disable_symbol("eval");
    engine.disable_symbol("import");
    engine.set_max_expr_depths(128, 64);
    engine.set_max_call_levels(32);
    engine.set_max_operations(MAX_HOOK_OPERATIONS);
    engine.set_max_string_size(api::MAX_STRING_BYTES);
    engine.set_max_array_size(api::MAX_VALUE_NODES);
    engine.set_max_map_size(4 * 1024);
    engine.on_print(|_| {});
    engine.on_debug(|_, _, _| {});
    engine
}

#[cfg(test)]
mod tests {
    use super::*;

    struct NoopAccess;

    impl GametypeAccess for NoopAccess {
        fn call(&mut self, name: &str, args: &[ScriptValue]) -> ServerResult<ScriptValue> {
            Ok(match name {
                "now" => ScriptValue::Int(123),
                "rand" => ScriptValue::Int(0),
                "set_movement_locked" => ScriptValue::Unit,
                "alive" => ScriptValue::Bool(true),
                _ => {
                    let _ = args;
                    ScriptValue::Unit
                }
            })
        }
    }

    fn host(source: &str) -> RhaiGametypeHost {
        RhaiGametypeHost::compile(source).unwrap()
    }

    #[test]
    fn api_dispatch_validates_arguments_and_results() {
        struct InvalidResultAccess {
            calls: usize,
        }

        impl GametypeAccess for InvalidResultAccess {
            fn call(&mut self, _name: &str, _args: &[ScriptValue]) -> ServerResult<ScriptValue> {
                self.calls += 1;
                Ok(ScriptValue::Int(1))
            }
        }

        let mut access = InvalidResultAccess { calls: 0 };
        {
            let mut holder = AccessHolder {
                access: &mut access,
            };
            let mut api = GApi {
                access: (&mut holder as *mut AccessHolder<'_>).cast(),
                read_only: false,
            };

            assert!(api.invoke("alive", [Dynamic::from(64_i64)]).is_err());
            assert!(
                api.invoke(
                    "set_health",
                    [Dynamic::from(1_i64), Dynamic::from_float(f64::INFINITY)],
                )
                .is_err()
            );
            assert!(api.invoke("alive", [Dynamic::from(1_i64)]).is_err());
        }
        assert_eq!(access.calls, 1);
        assert!(
            validate_api_result(
                "players_in_los_radius",
                &[],
                &ScriptValue::Array(vec![ScriptValue::Int(64)]),
            )
            .is_err()
        );
    }

    #[test]
    fn compile_requires_actual_required_hook_arities_and_hashes_source() {
        assert!(
            RhaiGametypeHost::compile("fn spawn_filter() { #{} } fn init() {} fn tick(g) {}")
                .is_err()
        );
        let source = "fn spawn_filter() { #{mode_tag: \"x\", team_based: false, spawn_pickups: true, max_players_in_team: 0} } fn init(g) {} fn tick(g) {}";
        let host = host(source);
        assert_eq!(host.script_hash(), super::super::hash::script_hash(source));
    }

    #[test]
    fn required_hooks_run_and_optional_runtime_errors_propagate() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.now = g.now(); }
            fn tick(g) { this.now = g.now(); }
            fn on_command(g, id, name, args) { throw "command failure"; }
        "#;
        let mut host = host(source);
        let mut access = NoopAccess;
        let mut context = GametypeContext::new(&mut access);
        host.init(&mut context).unwrap();
        assert!(host.on_command(&mut context, 2, "x", "").is_err());
    }

    #[test]
    fn query_hooks_use_copy_of_state_and_reject_randomness_and_mutations() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.count = 1; }
            fn tick(g) {}
            fn hud(g, id) { this.count += 1; g.set_movement_locked(true); #{count: this.count} }
            fn public_objectives(g, id) { g.rand(2); [] }
        "#;
        let mut host = host(source);
        let mut access = NoopAccess;
        let mut context = GametypeContext::new(&mut access);
        host.init(&mut context).unwrap();
        let before = host.state_hash();
        assert!(host.hud(&mut context, 1).is_err());
        assert!(host.public_objectives(&mut context, 1).is_err());
        assert_eq!(before, host.state_hash());
    }
    #[test]
    fn readonly_query_hooks_mutate_only_their_per_call_state_copy() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.count = 0; }
            fn tick(g) {}
            fn hud(g, id) { this.count += 1; #{count: this.count} }
            fn public_objectives(g, id) {
                this.count += 1;
                let label = if this.count == 1 { "first" } else { "leaked" };
                [#{kind: "test", label: label, origin: [0.0, 0.0, 0.0]}]
            }
        "#;
        let mut host = host(source);
        let mut access = NoopAccess;
        let mut context = GametypeContext::new(&mut access);
        host.init(&mut context).unwrap();
        let before = host.state_hash();

        for slot in [1, 2] {
            let hud = host.hud(&mut context, slot).unwrap();
            assert_eq!(hud.get("count"), Some(&qf_sim::value::Value::Int(1)));
            let objectives = host.public_objectives(&mut context, slot).unwrap();
            assert_eq!(objectives[0].label, "first");
        }

        assert_eq!(before, host.state_hash());
    }

    #[test]
    fn individual_hud_calls_use_the_read_only_state_shadow() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "individual", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.calls = 0; }
            fn tick(g) {}
            fn hud(g, id) { this.calls += 1; #{slot: id, calls: this.calls} }
        "#;
        let mut host = host(source);
        let mut access = NoopAccess;
        {
            let mut context = GametypeContext::new(&mut access);
            host.init(&mut context).unwrap();
        }
        let before = host.state_hash();
        for slot in [1, 2] {
            let mut context = GametypeContext::with_viewer(&mut access, Some(slot), false);
            let values = host.hud(&mut context, slot).unwrap();
            assert_eq!(values.get("calls"), Some(&qf_sim::value::Value::Int(1)));
            assert_eq!(
                values.get("slot"),
                Some(&qf_sim::value::Value::Int(i64::from(slot)))
            );
        }
        assert_eq!(host.state_hash(), before, "query calls are read-only");
    }
    #[test]
    fn option_values_observe_current_state_after_mutating_hooks_and_reload() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.value = "initial"; }
            fn tick(g) { this.value = "tick"; }
            fn option_values(g, id) { #{value: this.value} }
            fn on_command(g, id, name, args) { this.value = args; true }
            fn on_player_joined(g, id) { this.value = "joined"; }
        "#;
        let replacement = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { }
            fn tick(g) { }
            fn option_values(g, id) { #{value: this.value} }
            fn on_reload(g, old_version) { this.value = "reloaded"; }
        "#;
        let mut host = host(source);
        let mut access = NoopAccess;
        let mut context = GametypeContext::new(&mut access);
        host.init(&mut context).unwrap();

        assert_eq!(host.option_values(&mut context, 1).unwrap()[0].1, "initial");
        host.tick(&mut context).unwrap();
        assert_eq!(host.option_values(&mut context, 1).unwrap()[0].1, "tick");
        assert_eq!(host.option_values(&mut context, 2).unwrap()[0].1, "tick");

        assert!(host.on_command(&mut context, 1, "set", "command").unwrap());
        assert_eq!(host.option_values(&mut context, 1).unwrap()[0].1, "command");
        assert_eq!(host.option_values(&mut context, 2).unwrap()[0].1, "command");

        host.on_player_joined(&mut context, 3).unwrap();
        assert_eq!(host.option_values(&mut context, 1).unwrap()[0].1, "joined");

        host.reload(&mut context, replacement).unwrap();
        assert_eq!(
            host.option_values(&mut context, 1).unwrap()[0].1,
            "reloaded"
        );
    }

    #[test]
    fn failed_reload_keeps_the_active_script_and_is_bounded() {
        let source = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.generation = 1; }
            fn tick(g) {}
        "#;
        let failing_reload = r#"
            fn spawn_filter() { #{mode_tag: "dm", team_based: false, spawn_pickups: true, max_players_in_team: 0} }
            fn init(g) { this.generation = 2; }
            fn tick(g) {}
            fn on_reload(g, old_version) { throw "reject reload"; }
        "#;
        let mut host = host(source);
        let original_hash = host.script_hash();
        let mut access = NoopAccess;
        let mut context = GametypeContext::new(&mut access);
        host.init(&mut context).unwrap();
        assert!(host.reload(&mut context, failing_reload).is_err());
        assert_eq!(host.script_hash(), original_hash);
        assert!(
            host.reload(&mut context, &"x".repeat(MAX_SOURCE_BYTES + 1))
                .is_err()
        );
        assert_eq!(host.script_hash(), original_hash);
    }
}
